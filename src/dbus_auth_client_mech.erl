-module(dbus_auth_client_mech).
-moduledoc """
Defines the behaviour for authentication client mechanisms.
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-type state() :: term().

-callback name() -> binary().

%% Any `{error, Reason}' below gives the mechanism up, and the next one that the server
%% offered is tried.

%% Called with this mechanism's own entry of the auth context map, or
%% `undefined' when the context has none for it.
-callback init(term()) ->
    {ok, state()} | {error, term()}.

-callback initial_response(state()) ->
    {continue, binary(), state()}
    | {ok, binary(), state()}
    | {error, term()}.

-callback challenge(binary(), state()) ->
    {continue, binary(), state()}
    | {ok, binary(), state()}
    | {error, term()}.

-record(state, {
    ctx :: map(),
    transport :: dbus_transport:connection(),
    %% When the conversation is over, whatever came of it: `erlang:monotonic_time/1'.
    deadline :: integer(),
    %% Bytes read from the transport but not yet consumed as a line.
    buf = <<>> :: binary(),
    %% What the server offered, and what is left of it to try.
    offered = undefined :: [binary()] | undefined,
    supported_mechs = [] :: [binary()],
    mech :: module() | undefined,
    mech_state :: term() | undefined,
    guid :: binary() | undefined,
    agree_unix_fd = false :: boolean()
}).

%% For the whole conversation, in milliseconds. A limit on each read would be none on a
%% server that always has one more line to send. It is what `Hello', and a TCP connection,
%% have.
-define(AUTH_TIMEOUT, 5000).

%% The specification caps an authentication line at 16384 bytes, CRLF
%% included; a longer one is not a line we are still waiting to complete.
-define(MAX_LINE, 16384).

-export([try_auth/2, try_auth/3]).

-doc "Authenticate, with the 5 seconds that `try_auth/3` would be given.".
-spec try_auth(map(), dbus_transport:connection()) ->
    {ok, dbus_auth()} | {error, term()}.
try_auth(Ctx, Conn) ->
    try_auth(Ctx, Conn, ?AUTH_TIMEOUT).

-doc """
Authenticate on a connection, once the nul byte is sent.

The mechanisms that the server offers are tried in its order. The reasons are:

- `{no_valid_auth_mechanism, Offered}`: none of those the server offered is one of this
  library, or each was refused or could not be used. Why is in the log;
- `{transport_error, Reason}`: the connection is lost, or `timeout`: the conversation took
  more than `Timeout` milliseconds, all of it included;
- `{protocol_error, line_too_long}`;
- `{unexpected_response, State}`: an answer after which the specification has the client
  disconnect.

After an error the connection is of no more use, and the caller closes it.
""".
-spec try_auth(map(), dbus_transport:connection(), non_neg_integer()) ->
    {ok, dbus_auth()} | {error, term()}.
try_auth(Ctx, Conn, Timeout) ->
    State = #state{
        ctx = Ctx,
        transport = Conn,
        deadline = erlang:monotonic_time(millisecond) + Timeout
    },
    send_and_wait(dbus_sasl:command_auth(), waiting_for_reject, State).

%%%
%%% Priv
%%%

%% Before any state: a connection that is lost is no answer to what was waited for.
do_auth(_, {{transport_error, Reason}, _State}) ->
    {error, {transport_error, Reason}};
%% Not an unknown command to be answered with ERROR: the stream is no longer
%% framable, so there is nothing to resynchronise on.
do_auth(_, {{protocol_error, Reason}, _State}) ->
    {error, {protocol_error, Reason}};
do_auth(waiting_for_ok, {{ok, Response}, State}) ->
    handle_ok(Response, State);
do_auth(waiting_for_ok, {{rejected, _}, State}) ->
    handle_rejected(State);
do_auth(waiting_for_ok, {{data, _}, State}) ->
    send_and_wait(dbus_sasl:command_cancel(), waiting_for_reject, State);
do_auth(waiting_for_ok, {{error, _Msg}, State}) ->
    send_and_wait(dbus_sasl:command_cancel(), waiting_for_reject, State);
do_auth(waiting_for_data, {{data, Challenge}, State}) ->
    Mech = State#state.mech,
    MechState = State#state.mech_state,
    case Mech:challenge(Challenge, MechState) of
        {ok, Response, NewMechState} ->
            State1 = State#state{mech_state = NewMechState},
            send_and_wait(dbus_sasl:command_data(Response), waiting_for_ok, State1);
        {continue, Response, NewMechState} ->
            State1 = State#state{mech_state = NewMechState},
            send_and_wait(dbus_sasl:command_data(Response), waiting_for_data, State1);
        {error, Reason} ->
            %% "MECH(CHALL) returns ERROR: send ERROR [msg], goto WaitingForData", and the
            %% server answers with REJECTED. The reason stays here: it may say where the
            %% files of the user are.
            given_up(Mech, Reason),
            send_and_wait(dbus_sasl:command_error(), waiting_for_data, State)
    end;
do_auth(waiting_for_data, {{rejected, _}, State}) ->
    handle_rejected(State);
do_auth(waiting_for_data, {{error, _Msg}, State}) ->
    send_and_wait(dbus_sasl:command_cancel(), waiting_for_reject, State);
do_auth(waiting_for_data, {{ok, Response}, State}) ->
    handle_ok(Response, State);
do_auth(waiting_for_reject, {{rejected, Mechanisms}, State = #state{offered = undefined}}) ->
    handle_rejected(State#state{offered = Mechanisms, supported_mechs = Mechanisms});
do_auth(waiting_for_reject, {{rejected, _Mechanisms}, State}) ->
    % Server is supposed sending always same supported mechanisms
    handle_rejected(State);
do_auth(waiting_for_reject, {_Ret, _State}) ->
    {error, {unexpected_response, waiting_for_reject}};
do_auth(waiting_for_unix_fd, {agree_unix_fd, State}) ->
    handle_begin(State#state{agree_unix_fd = true});
do_auth(waiting_for_unix_fd, {{error, _}, State}) ->
    handle_begin(State#state{agree_unix_fd = false});
%% "WaitingForAgreeUnixFD. [...] Receive anything else: terminate auth conversation,
%% disconnect" -- Client states. The client is authenticated by then, and an `ERROR' would
%% leave the server to guess which of the two lines it is about.
do_auth(waiting_for_unix_fd, {_Response, _State}) ->
    {error, {unexpected_response, waiting_for_unix_fd}};
%% "Receive anything else: send ERROR", and go on waiting for the same thing. That is how a
%% server may send a command that this client does not know.
do_auth(Waiting, {_Response, State}) ->
    send_and_wait(dbus_sasl:command_error(), Waiting, State).

handle_rejected(State) ->
    case next_mechanism(State#state.supported_mechs) of
        not_found ->
            {error, {no_valid_auth_mechanism, State#state.offered}};
        {Mech, OtherMechs} ->
            State1 = State#state{mech = Mech, supported_mechs = OtherMechs},
            case Mech:init(maps:get(Mech, State#state.ctx, undefined)) of
                {ok, MechState} ->
                    handle_auth_init(State1#state{mech_state = MechState});
                {error, Reason} ->
                    %% The server has heard nothing of it, so there is nothing to cancel.
                    given_up(Mech, Reason),
                    handle_rejected(State1)
            end
    end.

handle_auth_init(State) ->
    Mech = State#state.mech,
    MechState = State#state.mech_state,
    MechName = Mech:name(),
    case Mech:initial_response(MechState) of
        {ok, Response, NewMechState} ->
            State1 = State#state{mech_state = NewMechState},
            send_and_wait(dbus_sasl:command_auth(MechName, Response), waiting_for_ok, State1);
        {continue, Response, NewMechState} ->
            State1 = State#state{mech_state = NewMechState},
            send_and_wait(dbus_sasl:command_auth(MechName, Response), waiting_for_data, State1);
        {error, Reason} ->
            given_up(Mech, Reason),
            handle_rejected(State)
    end.

given_up(Mech, Reason) ->
    ?LOG_WARNING("The authentication mechanism ~s cannot be used: ~p", [Mech:name(), Reason]).

handle_ok(<<>>, State) ->
    Conn = State#state.transport,

    case dbus_transport:support_unix_fd(Conn) of
        true ->
            send_and_wait(dbus_sasl:command_negotiate_unix_fd(), waiting_for_unix_fd, State);
        false ->
            handle_begin(State)
    end;
handle_ok(Response, State) ->
    handle_ok(<<>>, State#state{guid = Response}).

%% The one line that has no answer.
handle_begin(State) ->
    case do_send(dbus_sasl:command_begin(), State) of
        ok ->
            {ok, #dbus_auth{
                guid = State#state.guid,
                agree_unix_fd = State#state.agree_unix_fd
            }};
        {error, Reason} ->
            {error, {transport_error, Reason}}
    end.

next_mechanism([]) ->
    not_found;
next_mechanism([MechName | OtherMechs]) ->
    case lookup_mechanism(MechName) of
        undefined ->
            next_mechanism(OtherMechs);
        Mech ->
            {Mech, OtherMechs}
    end.

lookup_mechanism(<<"EXTERNAL">>) -> dbus_auth_external;
lookup_mechanism(<<"DBUS_COOKIE_SHA1">>) -> dbus_auth_cookie_sha1;
lookup_mechanism(<<"ANONYMOUS">>) -> dbus_auth_anonymous;
lookup_mechanism(_) -> undefined.

%% Send a line, and go on with the one that answers it.
send_and_wait(Line, Waiting, State) ->
    case do_send(Line, State) of
        ok -> do_auth(Waiting, do_recv(State));
        {error, Reason} -> do_auth(Waiting, {{transport_error, Reason}, State})
    end.

%% A server that does not read holds a client that writes, as one that does not write holds a
%% client that reads.
do_send(Data, State) ->
    dbus_transport:send_within(State#state.transport, Data, time_left(State)).

time_left(#state{deadline = Deadline}) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).

%% `dbus_transport:recv/2' does no framing: it hands back whatever bytes have
%% arrived, which may be half a line, exactly one, or several at once. The
%% authentication protocol is line-based -- every line ends with CRLF -- so
%% the framing is ours, and what follows the line we take stays in the buffer
%% for the next call rather than being dropped.
do_recv(#state{buf = Buf} = State) ->
    case take_line(Buf) of
        {ok, Line, Rest} ->
            {dbus_sasl:parse(Line), State#state{buf = Rest}};
        more when byte_size(Buf) >= ?MAX_LINE ->
            {{protocol_error, line_too_long}, State};
        more ->
            receive_more(time_left(State), State)
    end.

%% A read that has no time left would still take what is there, and a server that does not
%% stop writing always has something there.
receive_more(0, State) ->
    {{transport_error, timeout}, State};
receive_more(Timeout, #state{buf = Buf} = State) ->
    case dbus_transport:recv(State#state.transport, Timeout) of
        %% No descriptors here: authentication is a line protocol, and
        %% the server has not even been asked to allow them yet.
        {ok, Data, _Fds} ->
            do_recv(State#state{buf = <<Buf/binary, Data/binary>>});
        {error, Reason} ->
            {{transport_error, Reason}, State}
    end.

%% Splits off the first line, CRLF included -- `dbus_sasl:parse/1' takes a
%% whole line and rejects anything trailing it.
take_line(Buf) ->
    case binary:match(Buf, <<"\r\n">>) of
        nomatch ->
            more;
        {Pos, 2} ->
            Len = Pos + 2,
            <<Line:Len/binary, Rest/binary>> = Buf,
            {ok, Line, Rest}
    end.
