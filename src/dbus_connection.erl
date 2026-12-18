-module(dbus_connection).
-moduledoc """
Handles connection to a D-Bus peer.

## File descriptors

A message received with `UNIX_FDS` descriptors carries them on
`#dbus_message.fds`, and they are handed to the owner process with the message:
they are open in this OS process, they count against `RLIMIT_NOFILE`, and this
module will not close them. Consuming one -- `socket:open/2`, a port program, a
NIF -- or `dbus_fd:close/1` is the owner's job, and so is `dbus_fd:dup/1` for a
descriptor that has to outlive the message it arrived with.

The descriptors nobody takes delivery of are this module's: a message that
fails to parse, descriptors that arrive when `AGREE_UNIX_FD` was never
exchanged, and the queue left over when the connection dies. Those are closed
with `dbus_fd:close/1` and logged with a count and a reason -- a discard nobody
can see is indistinguishable from a leak.

Descriptors *sent* stay the sender's. `sendmsg(2)` gives the peer a copy of the
open file description, not the number, so the descriptors in a message passed
to `send/2` are still open here when it returns.
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-behaviour(gen_server).

-export([
    start_link/1,
    start_link/2,
    stop/1,
    get_guid/1,
    subscribe/1,
    send/2
]).
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

-record(state, {
    callers :: ets:table(),
    auth_ctx :: term() | undefined,
    transport :: dbus_transport:connection() | undefined,
    guid = <<>> :: binary(),
    agree_unix_fd = false :: boolean(),
    serial = 1 :: dbus_serial(),
    reader :: pid() | undefined,
    acc = <<>> :: binary(),
    fds = [] :: [dbus_fd:fd()],
    pubsub :: pid()
}).

-type connection() :: gen_server:server_ref().
-opaque option() ::
    {server_ref, gen_server:server_ref()}
    | {scope, atom()}
    %% Per-mechanism context, key is module name
    | {auth_ctx, map()}.

-export_type([
    connection/0,
    option/0
]).

-spec start_link(dbus_address() | [dbus_address()]) -> gen_server:start_ret().
start_link(Addresses) when is_list(Addresses) ->
    start_link(Addresses, []);
start_link(Address) ->
    start_link([Address], []).

-spec start_link(dbus_address() | [dbus_address()], [option()]) -> gen_server:start_ret().
start_link(Addresses, Options) when is_list(Addresses) ->
    StartArgs = #{
        addresses => Addresses,
        auth_ctx => proplists:get_value(auth_ctx, Options, #{})
    },
    case proplists:get_value(server_ref, Options) of
        undefined ->
            gen_server:start_link(?MODULE, StartArgs, []);
        Ref ->
            gen_server:start_link(Ref, ?MODULE, StartArgs, [])
    end.

-spec stop(connection()) ->
    ok.
stop(Connection) ->
    gen_server:stop(Connection).

-doc """
Returns peer GUID
""".
-spec get_guid(connection()) ->
    {ok, binary()}.
get_guid(Connection) ->
    gen_server:call(Connection, get_guid).

-doc """
Subscribe to connection messages

Messages are sent to subscribers as:
`{dbus, Conn, Type, Serial, Message}`
""".
-spec subscribe(connection()) -> ok.
subscribe(Connection) ->
    gen_server:cast(Connection, {subscribe, self()}).

-doc """
Send given message to the D-Bus peer.

The serial is allocated here, whatever the message type: calls, replies and
signals all count against the same sequence. A reply to a method call is
delivered to the process that sent it, as `{dbus, Conn, Type, Serial, Message}`.

`#dbus_message.fds` travel with it. On a connection that did not negotiate
`AGREE_UNIX_FD` a message carrying descriptors is `{error, unix_fd_not_negotiated}`
and nothing is written; the descriptors stay open and stay the caller's.

A message that does not marshal is `{error, {marshal, Reason}}`, `Reason` being
what `dbus_marshaller:marshal_message/1` raised: `{invalid_parameters, Types}`
for a body that does not fit its signature, `{marshaling, Type, Value}` for a
header field whose value is not of its type, `{too_many_fds, N}` for more
descriptors than a message may carry. Nothing is written for it either, no
serial is spent, and the connection goes on serving its other users.
""".
-spec send(connection(), dbus_message()) ->
    {ok, dbus_serial()} | {error, term()}.
send(Connection, Message) ->
    Type = dbus_message:get_type(Message),
    gen_server:call(Connection, {send, Type, Message}).

%%%
%%% Callbacks implementation
%%%
init(
    #{
        addresses := Addresses,
        auth_ctx := AuthCtx
    } = _StartArgs
) ->
    process_flag(trap_exit, true),
    Callers = ets:new(?MODULE, [set, private]),
    {ok, PubSub} = dbus_pubsub:start_link(),
    State = #state{auth_ctx = AuthCtx, callers = Callers, pubsub = PubSub},
    try_connect(Addresses, State).

handle_call(get_guid, _From, #state{guid = Guid} = State) ->
    {reply, {ok, Guid}, State};
%% Refused before a serial is allocated: nothing was written, so nothing was
%% spent. The transport answers `unix_fd_not_supported' for a socket that
%% cannot carry a descriptor at all; this is the other half -- one it could
%% carry, that the peer never agreed to.
handle_call(
    {send, _Type, #dbus_message{fds = [_ | _]}},
    _From,
    #state{agree_unix_fd = false} = State
) ->
    {reply, {error, unix_fd_not_negotiated}, State};
%% Every outgoing message is serialled here, replies and signals included: the
%% serial counts *our* messages and a zero one does not marshal, so it is not
%% the caller's to set. What a reply answers is `REPLY_SERIAL', a field the
%% caller does fill in, and this leaves it alone.
%%
%% The serial is spent only once the message has marshalled: one that does not
%% was never written, so the next message takes the number it would have had.
handle_call({send, Type, Message}, From, #state{transport = Conn} = State) ->
    Message1 = dbus_message:set_serial(State#state.serial, Message),
    case marshal(Message1) of
        {ok, Data} ->
            State1 = incr_serial(State),
            case dbus_transport:send(Conn, Data, Message1#dbus_message.fds) of
                ok ->
                    {reply, {ok, dbus_message:get_serial(Message1)},
                        expect_reply(Type, Message1, From, State1)};
                {error, Reason} ->
                    {reply, {error, Reason}, State1}
            end;
        {error, Reason} ->
            {reply, {error, Reason}, State}
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({subscribe, Subscriber}, State) ->
    dbus_pubsub:subscribe(self(), Subscriber),
    {noreply, State};
handle_cast(_Request, State) ->
    {noreply, State}.

%% Descriptors on a connection that never negotiated them: the peer is not
%% speaking the protocol it agreed to, so the connection stops rather than
%% carrying on with a queue it has no rule for.
handle_info(
    {data, _Data, [_ | _] = Fds, From},
    #state{reader = From, agree_unix_fd = false} = State
) ->
    discard_fds(Fds, unix_fd_not_negotiated),
    {stop, {unexpected_fds, length(Fds)}, State};
handle_info(
    {data, Data, Fds, From},
    #state{reader = From, acc = Acc, fds = Queue} = State
) ->
    Bin = <<Acc/binary, Data/binary>>,
    Queue1 = Queue ++ Fds,
    case dbus_marshaller:unmarshal_data(Bin, Queue1) of
        {ok, Messages, Rest, Queue2} ->
            dispatch_messages(Messages, State),
            {noreply, State#state{acc = Rest, fds = Queue2}};
        %% Either the bytes are short or the descriptors are: both are in
        %% flight and the next `recv' completes the message.
        more ->
            {noreply, State#state{acc = Bin, fds = Queue1}};
        {error, Reason} ->
            %% Nothing was framed, so nothing claimed a descriptor: the whole
            %% queue is undeliverable.
            discard_fds(Queue1, {unmarshal_error, Reason}),
            {stop, {unmarshal_error, Reason}, State#state{fds = []}}
    end;
handle_info({'EXIT', Reader, Reason}, #state{reader = Reader} = State) ->
    {stop, {reader_exit, Reason}, State};
handle_info({'EXIT', PubSub, Reason}, #state{pubsub = PubSub} = State) ->
    {stop, {pubsub_exit, Reason}, State};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(Reason, #state{fds = Fds}) ->
    discard_fds(Fds, {connection_terminated, Reason}),
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%
%%% Private
%%%

%% `marshal_message/1' raises for a message it cannot encode, and this runs in
%% the connection: uncaught, one caller's malformed message would stop the
%% `gen_server', and with it, under `dbus:start_link/1,2', the bus proxy and
%% every name the connection owns. So the mistake goes back to the caller that
%% made it.
%%
%% The whole `error' class, not a list of reasons: the marshaller's own `try'
%% covers the body alone and turns what it raises into
%% `{invalid_parameters, Types}'. The header fields and the signature are
%% marshalled outside it, and raise as they are -- `{marshaling, Type, Value}',
%% `{bad_signature, _}', or a `function_clause' for a field list that is not
%% one.
marshal(Message) ->
    try
        {ok, dbus_marshaller:marshal_message(Message)}
    catch
        error:Reason ->
            {error, {marshal, Reason}}
    end.

%% Only a method call is answered, and only one that asked to be: the entry is
%% what routes the reply back to this caller, and an entry nothing will ever
%% match is a leak for as long as the connection lives.
expect_reply(method_call, Message, From, #state{callers = Callers} = State) ->
    case dbus_method_call:no_reply_expected(Message) of
        true ->
            State;
        false ->
            true = ets:insert(Callers, {dbus_message:get_serial(Message), From}),
            State
    end;
expect_reply(_Type, _Message, _From, State) ->
    State.

try_connect([], _State) ->
    {stop, no_addresses};
try_connect([Address | Addresses], State) ->
    case dbus_transport:connect(Address) of
        {ok, Conn} ->
            ?LOG_INFO("Successfully connected to ~p", [Address]),
            handle_auth(State#state{transport = Conn});
        {error, Reason} ->
            ?LOG_ERROR("Failed to connect to ~p: ~p", [Address, Reason]),
            try_connect(Addresses, State)
    end.

handle_auth(#state{transport = Conn} = State) ->
    % As of spec, client must send nul byte right after connecting and before
    % authentication
    dbus_transport:send(Conn, <<0>>),

    case dbus_auth_client_mech:try_auth(State#state.auth_ctx, Conn) of
        {ok, Auth} ->
            ?LOG_INFO("Authentication successful, server guid: ~p", [Auth#dbus_auth.guid]),
            handle_begin(Auth, State);
        {error, Reason} ->
            ?LOG_ERROR("Authentication failed: ~p", [Reason]),
            {stop, {auth_error, Reason}}
    end.

handle_begin(
    #dbus_auth{guid = Guid, agree_unix_fd = AgreeUnixFd},
    #state{transport = Conn} = State
) ->
    Reader = start_reader(Conn),
    State1 = State#state{
        reader = Reader,
        guid = Guid,
        agree_unix_fd = AgreeUnixFd
    },
    {ok, State1}.

dispatch_messages(Messages, State) ->
    lists:foreach(
        fun(Message) when is_record(Message, dbus_message) ->
            case dbus_message:get_type(Message) of
                method_return ->
                    dispatch_return(method_return, Message, State);
                error ->
                    dispatch_return(error, Message, State);
                _ ->
                    publish_message(Message)
            end
        end,
        Messages
    ).

dispatch_return(Type, Message, State) ->
    case dbus_message:find_field(?FIELD_REPLY_SERIAL, Message) of
        undefined ->
            ?LOG_WARNING("Received ~p carrying no reply serial: ~p", [Type, Message]),
            State;
        Serial ->
            dispatch_return(Type, Message, Serial, State)
    end.

dispatch_return(Type, Message, Serial, #state{callers = Callers} = State) ->
    case ets:lookup(Callers, Serial) of
        [{Serial, {Pid, _Tag}}] ->
            Pid ! {dbus, self(), Type, Serial, Message},
            ets:delete(Callers, Serial),
            State;
        [] ->
            publish_message(Message)
    end.

publish_message(Message) ->
    dbus_pubsub:publish(
        self(),
        {dbus, self(), dbus_message:get_type(Message), dbus_message:get_serial(Message), Message}
    ).

%% What the owner never received, closed here. `m:dbus_fd' is a NIF because
%% OTP has no `close(2)': `socket:close/1' closes a socket, and what D-Bus
%% carries is usually a file, a pipe or a `memfd'.
discard_fds([], _Reason) ->
    ok;
discard_fds(Fds, Reason) ->
    ?LOG_WARNING("Discarding ~b unclaimed file descriptor(s): ~p", [length(Fds), Reason]),
    lists:foreach(fun close_fd/1, Fds).

close_fd(Fd) ->
    case dbus_fd:close(Fd) of
        ok ->
            ok;
        {error, Posix} ->
            ?LOG_WARNING("Failed to close file descriptor ~b: ~p", [Fd, Posix]),
            ok
    end.

incr_serial(#state{serial = Serial} = State) ->
    State#state{serial = next_serial(Serial)}.

next_serial(16#FFFFFFFF) -> 1;
next_serial(N) -> N + 1.

start_reader(Conn) ->
    Self = self(),
    spawn_link(fun() ->
        reader_loop(Conn, Self)
    end).

reader_loop(Conn, Parent) ->
    case dbus_transport:recv(Conn, infinity) of
        %% Bytes and descriptors both go on untouched: taking the descriptors
        %% a message declares off the front of the queue needs the framing,
        %% and the framing is the connection's.
        {ok, Data, Fds} ->
            Parent ! {data, Data, Fds, self()},
            reader_loop(Conn, Parent);
        {error, Reason} ->
            %% Handle error
            exit({recv_error, Reason})
    end.

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% What these pin, which is the framing contract rather than the socket:
%%%
%%%   * a `recv' is not a message in either direction -- bytes accumulate in
%%%     `#state.acc' and descriptors in `#state.fds', and a message is framed
%%%     when both are complete;
%%%   * the queue is in arrival order and a message takes what it declares off
%%%     the front, so several messages in one `recv' each get their own;
%%%   * every path where nobody takes delivery closes the descriptors.

%% `dbus_pubsub' is a `pg' scope a connection starts on demand in `init/1',
%% not something the application brings up, and every test here reaches it --
%% through `publish_message/2' on the way out, or through `negotiated_state/0'
%% subscribing on the way in -- so the group starts the scope itself.
framing_test_() ->
    {setup, fun start_pubsub/0, fun stop_pubsub/1, [
        fun descriptors_reach_the_owner/0,
        fun bytes_split_across_two_recvs/0,
        fun descriptors_still_in_flight/0,
        fun two_messages_one_recv/0,
        fun unclaimed_descriptors_stay_queued/0,
        fun unnegotiated_descriptors_stop_the_connection/0,
        fun unmarshal_failure_closes_the_queue/0,
        fun terminate_closes_the_queue/0
    ]}.

%% `start_link/0' links the scope to the setup process, which is the process
%% the tests then run in: the scope cannot outlive the group by accident.
start_pubsub() ->
    {ok, Pid} = dbus_pubsub:start_link(),
    Pid.

stop_pubsub(Pid) ->
    gen_server:stop(Pid).

%% A message whose body is a single `h' pointing at the first descriptor. Its
%% `UNIX_FDS' field is synthesised from `fds' while marshalling.
fd_message(Fds) ->
    #dbus_message{
        header = #dbus_header{type = ?TYPE_METHOD_CALL, serial = 1},
        body_sig = [unix_fd],
        body = [0],
        fds = Fds
    }.

%% The owner and the reader are both the test process: what the connection
%% sends the owner lands in the test's own mailbox. `publish_message/2' goes
%% through `dbus_pubsub', so the registry has to be up -- hence the fixture --
%% and the test has to be a member of the group the connection publishes to,
%% which, `handle_info/2' being called straight from the test, is the test
%% process itself.
%%
%% The whole fixture runs in one process, so `negotiated_state/0' subscribes
%% the same pid on every test; `dbus_pubsub:subscribe/2' is idempotent and one
%% delivery is what arrives.
negotiated_state() ->
    dbus_pubsub:subscribe(self(), self()),
    #state{reader = self(), agree_unix_fd = true}.

data(Data, Fds) ->
    {data, Data, Fds, self()}.

descriptors_reach_the_owner() ->
    Bin = dbus_marshaller:marshal_message(fd_message([3, 4])),
    {noreply, State} = handle_info(data(Bin, [7, 8]), negotiated_state()),
    ?assertMatch([#dbus_message{fds = [7, 8]}], delivered()),
    ?assertEqual({<<>>, []}, {State#state.acc, State#state.fds}).

%% The descriptors are attached to the segment they arrived on, which is not
%% the segment the message ends on.
bytes_split_across_two_recvs() ->
    Bin = dbus_marshaller:marshal_message(fd_message([3])),
    <<Head:16/binary, Tail/binary>> = Bin,
    {noreply, State1} = handle_info(data(Head, [7]), negotiated_state()),
    ?assertEqual([], delivered()),
    ?assertEqual({Head, [7]}, {State1#state.acc, State1#state.fds}),
    {noreply, State2} = handle_info(data(Tail, []), State1),
    ?assertMatch([#dbus_message{fds = [7]}], delivered()),
    ?assertEqual({<<>>, []}, {State2#state.acc, State2#state.fds}).

%% All the bytes and not all the descriptors: `unmarshal_data/2' answers
%% `more' and the message waits, rather than being framed with a short list.
descriptors_still_in_flight() ->
    Bin = dbus_marshaller:marshal_message(fd_message([3, 4])),
    {noreply, State1} = handle_info(data(Bin, [7]), negotiated_state()),
    ?assertEqual([], delivered()),
    ?assertEqual({Bin, [7]}, {State1#state.acc, State1#state.fds}),
    {noreply, State2} = handle_info(data(<<>>, [8]), State1),
    ?assertMatch([#dbus_message{fds = [7, 8]}], delivered()),
    ?assertEqual({<<>>, []}, {State2#state.acc, State2#state.fds}).

%% Two messages in one `sendmsg': the descriptors belong to the one that
%% declares them, whatever order the peer packed them in.
two_messages_one_recv() ->
    First = dbus_marshaller:marshal_message(fd_message([])),
    Second = dbus_marshaller:marshal_message(fd_message([3, 4])),
    Recv = data(<<First/binary, Second/binary>>, [7, 8]),
    {noreply, State} = handle_info(Recv, negotiated_state()),
    ?assertMatch(
        [#dbus_message{fds = []}, #dbus_message{fds = [7, 8]}],
        delivered()
    ),
    ?assertEqual({<<>>, []}, {State#state.acc, State#state.fds}).

%% A leftover descriptor is a peer's, not a bug here: it belongs to a message
%% whose bytes have not all arrived.
unclaimed_descriptors_stay_queued() ->
    Bin = dbus_marshaller:marshal_message(fd_message([3])),
    {noreply, State} = handle_info(data(Bin, [7, 8]), negotiated_state()),
    ?assertMatch([#dbus_message{fds = [7]}], delivered()),
    ?assertEqual([8], State#state.fds).

unnegotiated_descriptors_stop_the_connection() ->
    with_fds(2, fun unnegotiated_descriptors_stop_the_connection/1).

unnegotiated_descriptors_stop_the_connection(Fds) ->
    State = (negotiated_state())#state{agree_unix_fd = false},
    ?assertMatch(
        {stop, {unexpected_fds, 2}, _},
        handle_info(data(<<"anything">>, Fds), State)
    ),
    assert_closed(Fds).

%% Nothing was framed, so no message claimed a descriptor and the whole queue
%% is undeliverable.
unmarshal_failure_closes_the_queue() ->
    with_fds(1, fun unmarshal_failure_closes_the_queue/1).

unmarshal_failure_closes_the_queue(Fds) ->
    %% Sixteen bytes so the header is read rather than awaited, and a protocol
    %% version no header has.
    Bin = <<$l, ?TYPE_METHOD_CALL, 0, 99, 0:32, 1:32, 0:32>>,
    {stop, {unmarshal_error, bad_header}, State} = handle_info(
        data(Bin, Fds), negotiated_state()
    ),
    ?assertEqual([], State#state.fds),
    assert_closed(Fds).

terminate_closes_the_queue() ->
    with_fds(2, fun terminate_closes_the_queue/1).

terminate_closes_the_queue(Fds) ->
    ?assertEqual(ok, terminate(normal, (negotiated_state())#state{fds = Fds})),
    assert_closed(Fds).

%% Refused before the transport is reached -- which `transport = undefined'
%% is what asserts: a send that got as far as `dbus_transport:send/3' would
%% fail on the record.
sending_descriptors_unnegotiated_test() ->
    State = #state{agree_unix_fd = false, serial = 1},
    ?assertEqual(
        {reply, {error, unix_fd_not_negotiated}, State},
        handle_call({send, method_call, fd_message([3])}, {self(), tag}, State)
    ).

%% The two ways a message fails to marshal, each refused as above: before the
%% transport, which `transport = undefined' asserts, and with the state as it
%% was, serial included, which the equality on `State' asserts.
%%
%% A body that does not fit its signature is raised by the marshaller's own
%% `try', which names the signature.
sending_a_body_off_its_signature_test() ->
    State = #state{serial = 1},
    Message = #dbus_message{
        header = #dbus_header{type = ?TYPE_METHOD_CALL},
        body_sig = [uint32],
        body = [<<"not a number">>]
    },
    ?assertEqual(
        {reply, {error, {marshal, {invalid_parameters, [uint32]}}}, State},
        handle_call({send, method_call, Message}, {self(), tag}, State)
    ).

%% A header field is marshalled outside that `try', so its error comes back
%% as the marshaller raised it. No body, so that the field is the only thing
%% that can fail.
sending_a_header_field_of_the_wrong_type_test() ->
    State = #state{serial = 1},
    Field = {?FIELD_REPLY_SERIAL, #dbus_variant{type = uint32, value = <<"not a serial">>}},
    Message = #dbus_message{
        header = #dbus_header{type = ?TYPE_METHOD_RETURN, fields = [Field]}
    },
    ?assertEqual(
        {reply, {error, {marshal, {marshaling, uint32, <<"not a serial">>}}}, State},
        handle_call({send, method_return, Message}, {self(), tag}, State)
    ).

%%%
%%% Helpers
%%%
delivered() ->
    receive
        {dbus, _Conn, _Type, _Serial, Msg} -> [Msg | delivered()]
    after 0 -> []
    end.

%% A socket is the one way to obtain a descriptor from Erlang; the copies
%% `dbus_fd:dup/1' makes are owned by the test and may be given to code that
%% closes them.
with_fds(N, Fun) ->
    {ok, Sock} = socket:open(inet, stream, tcp),
    try
        {ok, Fd} = socket:getopt(Sock, {otp, fd}),
        Fun([dup(Fd) || _ <- lists:seq(1, N)])
    after
        _ = socket:close(Sock)
    end.

dup(Fd) ->
    {ok, Copy} = dbus_fd:dup(Fd),
    Copy.

%% Nothing here opens a descriptor between the close under test and this
%% check, so the number cannot have been handed out again in between.
assert_closed(Fds) ->
    [?assertEqual({error, ebadf}, dbus_fd:close(Fd)) || Fd <- Fds].

-endif.
