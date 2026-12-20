-module(dbus_rpc).
-moduledoc """
Calls a method of a D-Bus object, and waits for its reply.

The call is made in the process that calls these functions, which waits there
for the reply and for nothing else: what it receives meanwhile stays in its
mailbox, in order.

```erlang
Call = dbus_method_call:build(<<"GetId">>, <<"/org/freedesktop/DBus">>, [], [
    {interface, <<"org.freedesktop.DBus">>},
    {destination, <<"org.freedesktop.DBus">>}
]),
{ok, Id} = dbus_rpc:call(dbus:get_conn(session), Call).
```

## Who answers

A call made to a unique name, such as `:1.42`, or to the bus, takes the reply of the one
it was made to, or an error of the bus, and no other. One made to a well-known name takes
the reply of any client that gives the serial of the call, since only the bus knows who
owns the name. The usual system bus delivers no reply that was not asked for. The usual
session bus does, from any of its clients: there, when it matters who answers, ask the bus
for the owner with `GetNameOwner`, and call that name.

## What is left

Nothing is left behind by a call that is over. A reply that comes after
`{error, timeout}` never reaches the process, and its file descriptors are
closed.
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    call/2,
    call/3,
    call_message/2,
    call_message/3
]).

-define(DEFAULT_TIMEOUT, 5000).

-doc """
Call a method, and wait 5 seconds for its reply. See `call/3`.
""".
-spec call(dbus_connection:connection(), dbus_message()) ->
    {ok, term()}
    | ok
    | {error, term()}.
call(Conn, Call) ->
    call(Conn, Call, ?DEFAULT_TIMEOUT).

-doc """
Call a method, and wait `Timeout` milliseconds for its reply.

- `{ok, Value}`: what the method returned, as `dbus_message:get_body/1` gives it.
  It is `undefined` for a method that returns nothing, the value itself for one
  that returns a single one, and a tuple for several.
- `ok`: the call was sent with `no_reply_expected`, and nothing was waited for.
- `{error, {Name, Text}}` or `{error, Name}`: the peer, or the bus, answered with
  an error.
- `{error, timeout}`: no reply came in time. The method may have run all the same.
- `{error, {connection_down, Reason}}`: the connection ended before the reply came,
  and the method may have run; or there was none, as when `dbus:get_conn/1`
  answered `undefined` or `restarting`.
- `{error, Reason}`: the call was not sent.

The file descriptors of a reply are closed, with a warning in the log: the value
of a `unix_fd` is an index into a list that is not returned here. A method that
returns one is called with `call_message/2,3`.
""".
-spec call(dbus_connection:connection(), dbus_message(), timeout()) ->
    {ok, term()}
    | ok
    | {error, term()}.
call(Conn, Call, Timeout) ->
    case call_message(Conn, Call, Timeout) of
        {ok, Message} ->
            ok = close_fds(Message),
            {ok, dbus_method_return:cast(Message)};
        Other ->
            Other
    end.

-doc """
Call a method, and wait 5 seconds for its reply. See `call_message/3`.
""".
-spec call_message(dbus_connection:connection(), dbus_message()) ->
    {ok, dbus_message()}
    | ok
    | {error, term()}.
call_message(Conn, Call) ->
    call_message(Conn, Call, ?DEFAULT_TIMEOUT).

-doc """
Call a method, and return the whole message that answers it.

For a method that returns file descriptors. `dbus_message:get_args/1` reads the
values, and `dbus_message:fd/2` the descriptor that a `unix_fd` stands for:

```erlang
{ok, Reply} = dbus_rpc:call_message(Conn, Call),
[Index] = dbus_message:get_args(Reply),
{ok, Fd} = dbus_message:fd(Index, Reply).
```

The descriptors are then the caller's, which closes each of them with
`dbus_fd:close/1`.

Everything but `{ok, Message}` is as for `call/3`, errors included: the
descriptors of an error are closed.
""".
-spec call_message(dbus_connection:connection(), dbus_message(), timeout()) ->
    {ok, dbus_message()}
    | ok
    | {error, term()}.
call_message(Conn, Call, Timeout) ->
    case dbus_message:get_type(Call) of
        method_call ->
            do_call(Conn, Call, Timeout);
        _ ->
            {error, {invalid_call, Call}}
    end.

do_call(Ref, Call, Timeout) ->
    case resolve(Ref) of
        undefined ->
            {error, {connection_down, noproc}};
        Conn ->
            %% Before the call is sent: a connection that ends from here on is heard
            %% of, with its reason.
            Monitor = monitor(process, Conn),
            try
                do_call(Conn, Monitor, Call, Timeout)
            after
                demonitor(Monitor, [flush])
            end
    end.

do_call(Conn, Monitor, Call, Timeout) ->
    case send(Conn, Call) of
        {ok, Serial} ->
            case dbus_method_call:no_reply_expected(Call) of
                true ->
                    ok;
                false ->
                    wait_for_return(Conn, Monitor, Serial, Timeout)
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% A reply says which pid it comes from, so a name would wait for one that never
%% matches. `undefined' and `restarting' are names that no process has.
resolve(Name) when is_atom(Name) -> whereis(Name);
resolve(Conn) -> Conn.

%% The same event as in `receive_return/4', a moment earlier: it has the same answer.
%% A connection that does not answer is not one that is gone.
send(Conn, Call) ->
    try
        dbus_connection:send(Conn, Call)
    catch
        exit:{Reason, {gen_server, call, _}} when Reason =/= timeout ->
            {error, {connection_down, Reason}}
    end.

wait_for_return(Conn, Monitor, Serial, Timeout) ->
    case receive_return(Conn, Monitor, Serial, Timeout) of
        {error, timeout} ->
            %% The reply may have been delivered since. Once the connection knows
            %% that nobody waits, it is in the mailbox or it never will be: left
            %% there, it would be found by whatever this process receives next.
            ok = abandon(Conn, Serial),
            %% The time was up first, whatever became of the connection since.
            receive_return(Conn, undefined, Serial, 0);
        Answer ->
            Answer
    end.

%% Selective, because the caller's mailbox is not this call's: a proxy has
%% subscribed to the connection before it calls, and the bus emits signals of
%% its own -- `NameAcquired' arrives right behind the reply to `Hello', often
%% framed from the same `recv'. Anything that is not the answer to this call
%% is left where it is, for the caller's own `handle_info/2' to see.
receive_return(Conn, Monitor, Serial, Timeout) ->
    receive
        {dbus, Conn, method_return, Serial, Message} ->
            {ok, Message};
        {dbus, Conn, error, Serial, Message} ->
            ok = close_fds(Message),
            {error, dbus_error:cast(Message)};
        {'DOWN', Monitor, process, Conn, Reason} ->
            {error, {connection_down, Reason}}
    after Timeout ->
        {error, timeout}
    end.

%% A connection that is gone will deliver nothing more, and one that does not
%% answer is no reason to exit: the call has its result, which is the timeout.
abandon(Conn, Serial) ->
    try
        dbus_connection:abandon(Conn, Serial)
    catch
        exit:_ -> ok
    end.

close_fds(#dbus_message{fds = []}) ->
    ok;
close_fds(#dbus_message{fds = Fds}) ->
    ?LOG_WARNING(
        "Closing ~b file descriptor(s) of a reply: "
        "dbus_rpc:call_message/2,3 returns those of a method return",
        [length(Fds)]
    ),
    lists:foreach(fun dbus_fd:close/1, Fds).

%%%
%%% Tests
%%%
-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

%%% The connection is a process that takes the calls `dbus_connection' makes, and
%%% answers as each test says: what is tested is what comes between two messages,
%%% which a real connection does not let one choose. `dbus_export_SUITE' and
%%% `dbus_unix_fd_SUITE' have the same calls on a bus.

-define(SERIAL, 7).

%% The reply is delivered after the time is up, and before the connection hears
%% that nobody waits.
reply_between_the_timeout_and_the_abandon_test() ->
    Conn = fake_conn(fun(Caller) -> Caller ! {dbus, self(), method_return, ?SERIAL, reply([])} end),
    ?assertEqual({ok, <<"late">>}, call(Conn, method(), 0)),
    ?assertEqual([], mailbox()).

timeout_is_told_to_the_connection_test() ->
    Test = self(),
    Conn = fake_conn(fun(Caller) -> Test ! {abandoned_by, Caller} end),
    Test ! unrelated,
    ?assertEqual({error, timeout}, call(Conn, method(), 0)),
    ?assertEqual([unrelated, {abandoned_by, Test}], mailbox()).

connection_gone_at_the_timeout_test() ->
    Conn = fake_conn(fun(_Caller) -> exit(normal) end),
    ?assertEqual({error, timeout}, call(Conn, method(), 0)),
    ?assertEqual([], mailbox()).

connection_lost_during_the_call_test() ->
    Conn = fake_conn(fun(_Caller) -> ok end, fun() -> self() ! {'$gen_call', from, die} end),
    ?assertEqual({error, {connection_down, lost}}, call(Conn, method(), infinity)),
    ?assertEqual([], mailbox()).

%% The connection ends with the call in its mailbox.
connection_lost_while_sending_test() ->
    Conn = fake_conn(fun(_Caller) -> ok end, fun() -> exit(lost) end),
    ?assertEqual({error, {connection_down, lost}}, call(Conn, method(), infinity)),
    ?assertEqual([], mailbox()).

%% What was delivered before the connection ended is an answer.
reply_before_the_connection_ends_test() ->
    Test = self(),
    Conn = fake_conn(fun(_Caller) -> ok end, fun() ->
        Test ! {dbus, self(), method_return, ?SERIAL, reply([])},
        self() ! {'$gen_call', from, die}
    end),
    ?assertEqual({ok, <<"late">>}, call(Conn, method(), infinity)),
    ?assertEqual([], mailbox()).

no_connection_test() ->
    {Dead, Monitor} = spawn_monitor(fun() -> ok end),
    receive
        {'DOWN', Monitor, process, Dead, _} -> ok
    after 1000 -> error(timeout)
    end,
    NoReply = dbus_method_call:build(<<"M">>, <<"/a">>, [], [no_reply_expected]),
    [
        ?assertEqual({error, {connection_down, noproc}}, call(Conn, Call, infinity))
     || Conn <- [Dead, undefined, restarting], Call <- [method(), NoReply]
    ],
    ?assertEqual([], mailbox()).

connection_given_by_its_name_test() ->
    Test = self(),
    Conn = fake_conn(
        fun(_) -> ok end,
        fun() -> Test ! {dbus, self(), method_return, ?SERIAL, reply([])} end
    ),
    true = register(a_connection, Conn),
    ?assertEqual({ok, <<"late">>}, call(a_connection, method(), 1000)).

fds_of_a_reply_test_() ->
    [
        {"closed by call/3", fun() ->
            with_fd(fun(Fd) ->
                ?assertEqual({ok, <<"late">>}, call(answering(method_return, Fd), method(), 1000)),
                ?assertEqual({error, ebadf}, dbus_fd:close(Fd))
            end)
        end},
        {"given by call_message/3", fun() ->
            with_fd(fun(Fd) ->
                {ok, Reply} = call_message(answering(method_return, Fd), method(), 1000),
                ?assertEqual({ok, Fd}, dbus_message:fd(0, Reply)),
                ?assertEqual(ok, dbus_fd:close(Fd))
            end)
        end},
        {"closed when the reply is an error", fun() ->
            with_fd(fun(Fd) ->
                ?assertMatch(
                    {error, {<<"a.b.C">>, _}},
                    call_message(answering(error, Fd), method(), 1000)
                ),
                ?assertEqual({error, ebadf}, dbus_fd:close(Fd))
            end)
        end}
    ].

method() ->
    dbus_method_call:build(<<"M">>, <<"/a">>).

%% Replies as a connection delivers them, decoded: the fields are bare values.
reply(Fds) ->
    Header = #dbus_header{type = ?TYPE_METHOD_RETURN},
    #dbus_message{header = Header, body = <<"late">>, fds = Fds}.

error_reply(Fds) ->
    Header = #dbus_header{type = ?TYPE_ERROR, fields = [{?FIELD_ERROR_NAME, <<"a.b.C">>}]},
    #dbus_message{header = Header, body = <<"no">>, fds = Fds}.

%% Delivers its answer before `send/2' returns, as a connection may.
answering(Type, Fd) ->
    Message =
        case Type of
            method_return -> reply([Fd]);
            error -> error_reply([Fd])
        end,
    Test = self(),
    fake_conn(
        fun(_) -> ok end,
        fun() -> Test ! {dbus, self(), Type, ?SERIAL, Message} end
    ).

fake_conn(OnAbandon) ->
    fake_conn(OnAbandon, fun() -> ok end).

%% The mailbox is the tests' to look at, and EUnit runs other modules' tests in
%% the same process: what those left goes first.
fake_conn(OnAbandon, OnSend) ->
    _ = mailbox(),
    spawn(fun() -> fake_conn_loop(OnAbandon, OnSend) end).

fake_conn_loop(OnAbandon, OnSend) ->
    receive
        {'$gen_call', From, {send, method_call, _}} ->
            _ = OnSend(),
            gen_server:reply(From, {ok, ?SERIAL}),
            fake_conn_loop(OnAbandon, OnSend);
        {'$gen_call', from, die} ->
            exit(lost);
        {'$gen_call', {Caller, _} = From, {abandon, ?SERIAL}} ->
            _ = OnAbandon(Caller),
            gen_server:reply(From, ok)
    after 4000 -> ok
    end.

mailbox() ->
    receive
        Message -> [Message | mailbox()]
    after 0 -> []
    end.

with_fd(Fun) ->
    {ok, Sock} = socket:open(inet, stream, tcp),
    try
        {ok, Fd} = socket:getopt(Sock, {otp, fd}),
        {ok, Copy} = dbus_fd:dup(Fd),
        Fun(Copy)
    after
        _ = socket:close(Sock)
    end.

-endif.
