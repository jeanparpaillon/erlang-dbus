-module(dbus_proxy).
-moduledoc """
A process that talks to a D-Bus connection through a callback module.

The proxy subscribes to the connection, so the callback module receives its
signals in `c:handle_dbus_signal/2`. It is the client side of a remote object
in `m:dbus_bus`, which is the one callback module shipped.

## Serving an object

A callback module serves an object by exporting its path in `c:init/2`, which
runs in the proxy:

```erlang
init(Conn, Path) ->
    ok = dbus_connection:export(Conn, Path),
    {ok, #{}}.

handle_dbus_method_call(Call, State) ->
    case dbus_message:find_field(?FIELD_MEMBER, Call) of
        <<"Ping">> ->
            {reply, dbus_method_return:build(Call, [string], [<<"pong">>]), State};
        _ ->
            {reply, dbus_error:unknown_method(Call), State}
    end.
```

The calls to that path then come to `c:handle_dbus_method_call/2`, and to
nobody else. Every one of them is to be answered, the ones the object does not
take included: the connection answers only `org.freedesktop.DBus.Peer` and the
paths nobody exported.

## File descriptors

Those of a message are open while its callback runs, and the proxy closes them
when it returns. This is so for every message, the ones the callback module does
not expect included, so that nobody can leave descriptors open in it by sending
some.

A callback module that needs one for longer, or that gives it to something that
closes it, such as a socket or another process, takes a copy with
`dbus_fd:dup/1`. The copy is its own to close. It closes none of the others.

A reply is sent before they are closed, and may carry them back.

## When the connection ends

The proxy stops with it. What `c:init/2` made is gone with the connection: the
exports, the names and the match rules. So the way back is to start again, and
`c:init/2` makes them on the next connection.

The reason is `{connection_down, Reason}`, `Reason` being the connection's, or
`{shutdown, {connection_down, Reason}}` if the connection was stopped in order,
with `normal`, `shutdown` or `{shutdown, _}`.

A supervisor does the rest, if it looks the connection up at each start:

```erlang
start_link() ->
    dbus_proxy:start_link(?MODULE, [], dbus:get_conn(session), []).
```

A child specification that holds the pid of a connection starts again on one
that is gone. `m:dbus` restarts its connection itself, so being started after it
under a `rest_for_one` supervisor is not what brings the proxy back: that
supervisor sees no child end but the proxy.

Let that supervisor allow a few restarts in a row. A start that comes before
the new connection is there fails, and counts.

## Other messages

The proxy is a process of its own, and may be sent more than D-Bus messages: the
`'DOWN'` of a process the callback module monitors, a timer, the data of a port.
They go to `c:handle_info/2`, if the callback module has it.
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-behaviour(gen_server).

-doc """
Start the callback module, in the process of the proxy.

It is given the pid of the connection, to which the proxy has subscribed already, and the
`CbArgs` of `start_link/4`. This is where a module exports its paths, adds its match rules and
requests its names, in this order: a peer that sees the name can call. It may call methods, with
`dbus_rpc:call/2`. `start_link/4` returns once this does, and messages wait until then.

`{ok, State}` starts the proxy. `{error, Reason}` does not: `start_link/4` returns
`{error, {callback_init, Reason}}`.
""".
-callback init(dbus_connection:connection(), term()) -> {ok, term()} | {error, term()}.
-doc """
A method call to a path the proxy exported, with `dbus_connection:export/2,3`.
A callback module that exports nothing is never called here, unless its
connection was started with `{monitor, true}`: it is then given each call that
the connection receives, which is for somebody else, and returns
`{noreply, State}`.

`{reply, Reply, State}` answers it: `Reply` is built from the call, by
`dbus_method_return:build/3` or by `m:dbus_error`. It is sent with
`dbus_connection:reply/3`, so nothing goes out for a call flagged
`NO_REPLY_EXPECTED`. A `Reply` that cannot be sent is logged, and the caller
gets `org.freedesktop.DBus.Error.Failed` in its place.

`{noreply, State}` sends nothing now: the callback module answers later, from
any process, with `dbus_connection:reply/3` and the call, which it has to
keep. There is no return for "not mine": a call the object does not take is
answered `{reply, dbus_error:unknown_method(Call), State}`.
""".
-callback handle_dbus_method_call(dbus_message(), State) ->
    {reply, dbus_message(), State}
    | {noreply, State}.
-doc """
A reply that no `dbus_rpc:call/2` waits for.

It answers a call that this callback module sent itself, with `dbus_connection:send/2`, to go on
without waiting. `dbus_message:find_field(?FIELD_REPLY_SERIAL, Message)` is then the serial that
`send/2` returned. On a connection started with `{monitor, true}`, it may also answer a call of
another client. On any other, a reply that answers no call of the connection comes to nobody.

A module that makes its calls with `m:dbus_rpc` has nothing to do here but return
`{noreply, State}`.
""".
-callback handle_dbus_method_return(dbus_message(), State) ->
    {noreply, State}.
-doc """
An error in place of a reply, when no `dbus_rpc:call/2` waits for it.

It comes for the same calls as `c:handle_dbus_method_return/2`, and its serial is found in the same
way. `dbus_error:cast/1` gives its name and its text.
""".
-callback handle_dbus_error(dbus_message(), State) ->
    {noreply, State}.
-doc """
A signal that the connection received.

**It may be one that this module did not ask for.** A match rule belongs to the connection, so each
proxy on it gets what the rules of all the others match, and the signals of the bus itself, such as
`NameAcquired`. So it looks at the interface and the member, and at the path if it follows one
object, with `dbus_message:find_field/2`, and ignores the rest in a last clause.

`dbus_message:get_args/1` gives the arguments of the signal.
""".
-callback handle_dbus_signal(dbus_message(), State) ->
    {noreply, State}.
-doc """
A request that another process of the application made, with `call/2,3`.

`{reply, Reply, State}` answers it. With `{noreply, State}`, the answer comes later, from any
process, with `gen_server:reply/2`. `{stop, Reason, State}` stops the proxy with that reason, and
the caller exits, as it got no answer.

Nothing of D-Bus comes here: `c:handle_dbus_method_call/2` is for the calls of the peers.
""".
-callback handle_call(term(), gen_server:from(), State) ->
    {reply, term(), State}
    | {noreply, State}
    | {stop, term(), State}.
-doc """
A message that is not from the connection of the proxy.

Optional: without it, such a message is dropped. The end of the connection does
not come here: the proxy stops.
""".
-callback handle_info(term(), State) ->
    {noreply, State}
    | {stop, term(), State}.

-optional_callbacks([handle_info/2]).

-export([
    start_link/4,
    call/2,
    call/3,
    rpc_call/2,
    rpc_call/3,
    get_conn/1,
    stop/1
]).

-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2
]).

%% `outlive_connection' is for the one proxy `dbus' starts: see `monitor_conn/2'.
-doc """
An option of `start_link/4`. `{server_ref, {local, Name}}` registers the proxy, as
`gen_server:start_link/4` does with any of its names. `outlive_connection` is internal.
""".
-type server_option() :: {server_ref, gen_server:server_ref()} | outlive_connection.

-record(state, {
    conn :: dbus_connection:connection(),
    conn_monitor :: reference() | undefined,
    cb_mod = undefined :: module() | undefined,
    cb_state = undefined :: term() | undefined
}).

-doc "A proxy: the pid that `start_link/4` returned, or the name that it was registered with.".
-type proxy() :: gen_server:server_ref().
-export_type([proxy/0]).

-doc """
Start a proxy on a connection, with a callback module.

`CbMod:init(Conn, CbArgs)` is called in the new process, once it has subscribed
to the connection. `{server_ref, {local, Name}}` registers it.

The proxy is linked to the caller, and stops when the connection ends: a caller
that is not a supervisor and stops a connection stops its proxies first, or
ends with them.
""".
-spec start_link(module(), term(), dbus_connection:connection(), [server_option()]) ->
    gen_server:start_ret().
start_link(CbMod, CbArgs, Conn, Opts) ->
    Args = [CbMod, CbArgs, Conn, proplists:get_bool(outlive_connection, Opts)],
    case proplists:get_value(server_ref, Opts) of
        undefined ->
            gen_server:start_link(?MODULE, Args, []);
        Ref ->
            gen_server:start_link(Ref, ?MODULE, Args, [])
    end.

-doc """
Send a request to the callback module of a proxy, and wait 5 seconds for the answer. See `call/3`.
""".
-spec call(proxy(), term()) -> term().
call(Proxy, Request) ->
    gen_server:call(Proxy, {proxy, Request}).

-doc """
Send a request to the callback module of a proxy, and wait `Timeout` milliseconds for the answer.

`c:handle_call/3` gets the request, and what it answers is returned. This is how a process of the
application talks to one that is on a connection. It calls no method of D-Bus, which `rpc_call/2`
does.

As `gen_server:call/3`, it exits if the proxy is not there, stops before it answers, or takes too
long.
""".
-spec call(proxy(), term(), timeout()) -> term().
call(Proxy, Request, Timeout) ->
    gen_server:call(Proxy, {proxy, Request}, Timeout).

-doc """
Call a method on the connection of a proxy, and wait 5 seconds for the reply. See `rpc_call/3`.
""".
-spec rpc_call(proxy(), dbus_message()) -> term().
rpc_call(Proxy, Call) ->
    with_conn(Proxy, fun(Conn) -> dbus_rpc:call(Conn, Call) end).

-doc """
Call a method on the connection of a proxy, and wait `Timeout` milliseconds for the reply.

It is `dbus_rpc:call/3`, and returns the same, on the connection that `get_conn/1` gives. The call
is made in the process that calls this function: the proxy does not wait for the reply, and goes on
meanwhile.

It exits, as `get_conn/1` does, if the proxy is not there. **A callback module does not use it on
its own proxy**, which would wait for itself: it has the connection since `c:init/2`, and uses
`dbus_rpc:call/3`.
""".
-spec rpc_call(proxy(), dbus_message(), timeout()) -> term().
rpc_call(Proxy, Call, Timeout) ->
    with_conn(Proxy, fun(Conn) -> dbus_rpc:call(Conn, Call, Timeout) end).

-doc """
The connection that a proxy is on, to send a message with `dbus_connection:send/2` for instance.

It is always the same one for a proxy, which stops when that connection ends. It exits if the proxy
is not there, or does not answer within 5 seconds.
""".
-spec get_conn(proxy()) -> dbus_connection:connection().
get_conn(Proxy) ->
    gen_server:call(Proxy, get_conn).

-doc """
Stop a proxy, and not its connection.

The paths that it exported are exported no more. The names and the match rules stay: they are the
connection's, whoever asked for them. It exits if the proxy is not there.
""".
-spec stop(proxy()) -> ok.
stop(Proxy) ->
    gen_server:stop(Proxy).

%%%
%%% gen_server callbacks
%%%
-doc false.
init([CbMod, CbArgs, ConnRef, Outlive]) ->
    Conn = resolve(ConnRef),
    %% Before anything is asked of it: a connection that ends from here on is
    %% heard of.
    Monitor = monitor_conn(Conn, Outlive),
    ok = dbus_connection:subscribe(Conn),
    case CbMod:init(Conn, CbArgs) of
        {ok, CbState} ->
            {ok, #state{
                conn = Conn, conn_monitor = Monitor, cb_mod = CbMod, cb_state = CbState
            }};
        {error, Reason} ->
            {stop, {callback_init, Reason}}
    end.

-doc false.
handle_call({proxy, Request}, From, State) ->
    CbMod = State#state.cb_mod,
    CbState = State#state.cb_state,
    case CbMod:handle_call(Request, From, CbState) of
        {reply, Reply, CbState1} ->
            {reply, Reply, State#state{cb_state = CbState1}};
        {noreply, CbState1} ->
            {noreply, State#state{cb_state = CbState1}};
        {stop, Reason, CbState1} ->
            {stop, Reason, State#state{cb_state = CbState1}}
    end;
handle_call(get_conn, _From, State) ->
    {reply, State#state.conn, State};
%% Not `ok': a request that nobody knows was not done, and one that is misspelt in this
%% library would otherwise look as if it had been.
handle_call(_Call, _From, State) ->
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast(_Msg, State) ->
    {noreply, State}.

-doc false.
handle_info({dbus, Conn, Type, _Serial, Message}, #state{conn = Conn} = State) ->
    %% Whatever the callback does with the message, and if it fails too: anybody can
    %% send descriptors, and a callback module that expects none would leave them
    %% open.
    try
        handle_callback(Type, Message, State)
    after
        lists:foreach(fun close_fd/1, Message#dbus_message.fds)
    end;
handle_info({'DOWN', Monitor, process, _Pid, Reason}, #state{conn_monitor = Monitor} = State) ->
    {stop, connection_down(Reason), State};
handle_info(Info, #state{cb_mod = CbMod, cb_state = CbState} = State) ->
    %% The module is loaded: `init/2' was called.
    case erlang:function_exported(CbMod, handle_info, 2) of
        true ->
            case CbMod:handle_info(Info, CbState) of
                {noreply, CbState1} ->
                    {noreply, State#state{cb_state = CbState1}};
                {stop, Reason, CbState1} ->
                    {stop, Reason, State#state{cb_state = CbState1}}
            end;
        false ->
            {noreply, State}
    end.

-doc false.
terminate(_Reason, _State) ->
    ok.

%%%
%%% Priv
%%%
close_fd(Fd) ->
    case dbus_fd:close(Fd) of
        ok ->
            ok;
        {error, Reason} ->
            %% Closed by the callback module, most likely, and the number may be
            %% another file's the next time.
            ?LOG_WARNING("File descriptor ~b of a message not closed: ~p", [Fd, Reason])
    end.

resolve(Conn) when is_pid(Conn) ->
    Conn;
resolve({local, Name}) when is_atom(Name) ->
    resolve(Name);
resolve(Name) when is_atom(Name) ->
    case whereis(Name) of
        undefined -> exit({noproc, Name});
        Pid -> Pid
    end.

%% The proxy `dbus' starts for the bus does not stop by itself. It is under the
%% same supervisor as its connection, after it and `rest_for_one', so it is
%% stopped and started again anyway. And the VM does not order the exit of the
%% connection and that of a process that stops because of it: a supervisor that
%% saw the second one first would count two restarts for one, which is more than
%% it allows.
monitor_conn(_Conn, true) -> undefined;
monitor_conn(Conn, false) -> monitor(process, Conn).

%% A connection stopped in order is no crash, and its proxies are not to be
%% reported as one.
connection_down(Reason) when Reason =:= normal; Reason =:= shutdown ->
    {shutdown, {connection_down, Reason}};
connection_down({shutdown, _} = Reason) ->
    {shutdown, {connection_down, Reason}};
connection_down(Reason) ->
    {connection_down, Reason}.

% Handle message from the transport
handle_callback(signal, Signal, State) ->
    CbMod = State#state.cb_mod,
    CbState = State#state.cb_state,
    {noreply, CbState1} = CbMod:handle_dbus_signal(Signal, CbState),
    {noreply, State#state{cb_state = CbState1}};
handle_callback(method_call, Call, State) ->
    CbMod = State#state.cb_mod,
    CbState = State#state.cb_state,
    case CbMod:handle_dbus_method_call(Call, CbState) of
        {noreply, CbState1} ->
            {noreply, State#state{cb_state = CbState1}};
        {reply, Reply, CbState1} ->
            ok = reply(Call, Reply, State),
            {noreply, State#state{cb_state = CbState1}}
    end;
handle_callback(method_return, Return, State) ->
    CbMod = State#state.cb_mod,
    CbState = State#state.cb_state,
    {noreply, CbState1} = CbMod:handle_dbus_method_return(Return, CbState),
    {noreply, State#state{cb_state = CbState1}};
handle_callback(error, Error, State) ->
    CbMod = State#state.cb_mod,
    CbState = State#state.cb_state,
    {noreply, CbState1} = CbMod:handle_dbus_error(Error, CbState),
    {noreply, State#state{cb_state = CbState1}}.

%% A reply the connection refuses -- one that is no reply, or that does not
%% marshal -- is the callback module's mistake, and the caller is still owed
%% an answer: it gets `Failed', where it used to wait for its own timeout.
%% When that does not go out either the connection is the problem, and
%% whoever watches it hears of it there.
reply(Call, Reply, #state{conn = Conn}) ->
    case dbus_connection:reply(Conn, Call, Reply) of
        ok ->
            ok;
        {error, Reason} ->
            ?LOG_ERROR("Reply to ~p not sent (~p): ~p", [Call, Reason, Reply]),
            Failed = dbus_error:build(Call, ?DBUS_ERROR_FAILED, <<"The reply could not be sent.">>),
            case dbus_connection:reply(Conn, Call, Failed) of
                ok ->
                    ok;
                {error, Reason1} ->
                    ?LOG_ERROR("Error in its place not sent either: ~p", [Reason1]),
                    ok
            end
    end.

with_conn(Proxy, Fun) ->
    case gen_server:call(Proxy, get_conn) of
        Conn when is_pid(Conn) ->
            Fun(Conn);
        _ ->
            exit({noproc, Proxy})
    end.

%%%
%%% Tests
%%%
-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

%%% The connection is a process that takes every call, sends nothing, and ends when it
%%% is told: what a proxy does when its connection ends does not depend on what
%%% the connection is. `dbus_client_SUITE' has the same with a real one.

%% Only ever reached by a test that fails. Shorter than the 5 seconds EUnit gives
%% one, so that it says where.
-define(TIMEOUT, 4000).

stops_with_its_connection_test_() ->
    [
        {lists:flatten(io_lib:format("~p", [Reason])), fun() ->
            ?assertEqual(Expected, reason_after(Reason))
        end}
     || {Reason, Expected} <- [
            {killed, {connection_down, killed}},
            {{reader_exit, closed}, {connection_down, {reader_exit, closed}}},
            {normal, {shutdown, {connection_down, normal}}},
            {shutdown, {shutdown, {connection_down, shutdown}}},
            {{shutdown, bye}, {shutdown, {connection_down, {shutdown, bye}}}}
        ]
    ].

reason_after(Reason) ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(Conn, Proxy) ->
        Conn ! {exit, Reason},
        exit_reason(Proxy)
    end).

%% The bus proxy of `dbus' waits for its supervisor. The connection is seen to be
%% gone first, and the proxy answers a call after that.
outlives_its_connection_when_told_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [outlive_connection], fun(Conn, Proxy) ->
        Ref = monitor(process, Conn),
        Conn ! {exit, killed},
        receive
            {'DOWN', Ref, process, Conn, killed} -> ok
        after ?TIMEOUT -> error(timeout)
        end,
        ?assertEqual(Conn, get_conn(Proxy))
    end).

%% What is the connection's is not shown to `handle_info/2': the signal is sent
%% first, and comes out of its own callback.
handle_info_gets_the_other_messages_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(Conn, Proxy) ->
        Signal = dbus_signal:build(<<"/a">>, <<"a.b">>, <<"C">>, {[], []}),
        Proxy ! {dbus, Conn, signal, 1, Signal},
        Proxy ! hello,
        Pid = call(Proxy, spawn_monitored),
        ?assertEqual({signal, Signal}, forwarded(Proxy)),
        ?assertEqual({info, hello}, forwarded(Proxy)),
        ?assertMatch({info, {'DOWN', _, process, Pid, done}}, forwarded(Proxy))
    end).

handle_info_may_stop_the_proxy_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(_Conn, Proxy) ->
        Proxy ! {stop, enough},
        ?assertEqual(enough, exit_reason(Proxy))
    end).

%% The call comes after the messages, so its answer says they did no harm.
a_module_without_handle_info_is_not_disturbed_test() ->
    ?assertNot(lists:member({handle_info, 2}, dbus_export_object:module_info(exports))),
    with_proxy(dbus_export_object, <<"/a">>, [], fun(_Conn, Proxy) ->
        Proxy ! hello,
        Proxy ! {'DOWN', make_ref(), process, self(), done},
        ?assertEqual(ok, call(Proxy, anything))
    end).

%% A request that `call/2,3' did not wrap for the module, and that is not the proxy's own.
%% The caller is told that nobody knows it, and not that it was done. The proxy answers
%% the next one.
unknown_request_is_an_error_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(Conn, Proxy) ->
        ?assertEqual({error, unknown_request}, gen_server:call(Proxy, anything)),
        ?assertEqual(Conn, get_conn(Proxy))
    end).

%% The reason is the one the module gave, for a supervisor to show.
a_module_that_refuses_to_start_test() ->
    ?assertEqual(
        {error, {callback_init, no_hardware}},
        refused_start({refuse, no_hardware}, spawn(fun fake_conn/0))
    ).

%% As `dbus' names the one it starts.
connection_given_by_its_name_test_() ->
    [
        {lists:flatten(io_lib:format("~p", [Ref])), fun() ->
            Conn = spawn(fun fake_conn/0),
            true = register(a_connection_of_proxy, Conn),
            {ok, Proxy} = start_link(dbus_proxy_object, {forward, self()}, Ref, []),
            ?assertEqual(Conn, get_conn(Proxy)),
            ok = stop(Proxy),
            unregister(a_connection_of_proxy),
            exit(Conn, kill)
        end}
     || Ref <- [a_connection_of_proxy, {local, a_connection_of_proxy}]
    ].

connection_name_that_nobody_has_test() ->
    ?assertEqual(
        {error, {noproc, nobody_has_this_name}},
        refused_start({forward, self()}, nobody_has_this_name)
    ).

%% The proxy serves others until the answer comes, from another process.
handle_call_may_answer_later_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(Conn, Proxy) ->
        {Caller, Monitor} = spawn_monitor(fun() -> exit({answer, call(Proxy, later)}) end),
        {asked, From} = forwarded(Proxy),
        ?assertEqual(Conn, get_conn(Proxy)),
        gen_server:reply(From, 42),
        receive
            {'DOWN', Monitor, process, Caller, Reason} -> ?assertEqual({answer, 42}, Reason)
        after ?TIMEOUT -> error(timeout)
        end
    end).

%% Nobody answers, so the time is the caller's. The proxy is none the worse.
call_has_the_timeout_it_is_given_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(Conn, Proxy) ->
        ?assertExit({timeout, _}, call(Proxy, later, 10)),
        ?assertEqual(Conn, get_conn(Proxy))
    end).

handle_call_may_stop_the_proxy_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(_Conn, Proxy) ->
        ?assertExit({enough, _}, call(Proxy, {stop, enough})),
        ?assertEqual(enough, exit_reason(Proxy))
    end).

%% The connection of these tests takes the call, and no reply comes.
rpc_call_has_the_timeout_it_is_given_test() ->
    with_proxy(dbus_proxy_object, {forward, self()}, [], fun(_Conn, Proxy) ->
        Call = dbus_method_call:build(<<"M">>, <<"/a">>),
        ?assertEqual({error, timeout}, rpc_call(Proxy, Call, 10))
    end).

%% By a module that does not look at them, and whatever the type of the message.
descriptors_are_closed_after_the_callback_test_() ->
    Messages = [
        {signal, dbus_signal:build(<<"/a">>, <<"a.b">>, <<"C">>, {[], []})},
        %% No reply, which the connection of these tests would not take.
        {method_call, dbus_method_call:build(<<"M">>, <<"/a">>, [], [no_reply_expected])},
        {method_return, #dbus_message{header = #dbus_header{type = ?TYPE_METHOD_RETURN}}},
        {error, #dbus_message{header = #dbus_header{type = ?TYPE_ERROR}}}
    ],
    [
        {atom_to_list(Type), fun() ->
            with_proxy(dbus_export_object, <<"/a">>, [], fun(Conn, Proxy) ->
                with_fd(fun(Fd) ->
                    Proxy ! {dbus, Conn, Type, 1, Message#dbus_message{fds = [Fd]}},
                    ok = call(Proxy, anything),
                    ?assertEqual({error, ebadf}, dbus_fd:close(Fd))
                end)
            end)
        end}
     || {Type, Message} <- Messages
    ].

%% There is no process of that name, and the callback fails when it sends to it.
descriptors_are_closed_if_the_callback_fails_test() ->
    with_proxy(dbus_proxy_object, {forward, nobody_has_this_name}, [], fun(Conn, Proxy) ->
        with_fd(fun(Fd) ->
            Signal = dbus_signal:build(<<"/a">>, <<"a.b">>, <<"C">>, {[], []}),
            Proxy ! {dbus, Conn, signal, 1, Signal#dbus_message{fds = [Fd]}},
            ?assertMatch({badarg, _}, exit_reason(Proxy)),
            ?assertEqual({error, ebadf}, dbus_fd:close(Fd))
        end)
    end).

with_fd(Fun) ->
    {ok, Sock} = socket:open(inet, stream, tcp),
    try
        {ok, Fd} = socket:getopt(Sock, {otp, fd}),
        {ok, Copy} = dbus_fd:dup(Fd),
        Fun(Copy)
    after
        _ = socket:close(Sock)
    end.

forwarded(Proxy) ->
    receive
        {Proxy, Message} -> Message
    after ?TIMEOUT -> error(timeout)
    end.

exit_reason(Proxy) ->
    receive
        {'EXIT', Proxy, Reason} -> Reason
    after ?TIMEOUT -> error(timeout)
    end.

%% The proxy is linked to the test, which watches it end.
with_proxy(CbMod, CbArgs, Opts, Fun) ->
    Trap = process_flag(trap_exit, true),
    Conn = spawn(fun fake_conn/0),
    {ok, Proxy} = start_link(CbMod, CbArgs, Conn, Opts),
    try
        Fun(Conn, Proxy)
    after
        unlink(Proxy),
        exit(Proxy, kill),
        exit(Conn, kill),
        process_flag(trap_exit, Trap)
    end.

%% A process that does not start takes its caller with it, unless that one traps exits.
refused_start(CbArgs, Conn) ->
    Trap = process_flag(trap_exit, true),
    try
        start_link(dbus_proxy_object, CbArgs, Conn, [])
    after
        process_flag(trap_exit, Trap)
    end.

fake_conn() ->
    receive
        {'$gen_call', From, {send, _Type, _Message}} ->
            gen_server:reply(From, {ok, 1}),
            fake_conn();
        {'$gen_call', From, _Request} ->
            gen_server:reply(From, ok),
            fake_conn();
        {exit, Reason} ->
            exit(Reason);
        _ ->
            fake_conn()
    after ?TIMEOUT -> ok
    end.

-endif.
