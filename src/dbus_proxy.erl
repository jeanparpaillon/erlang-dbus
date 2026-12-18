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
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-behaviour(gen_server).

-callback init(dbus_connection:connection(), term()) -> {ok, term()} | {error, term()}.
-doc """
A method call to a path the proxy exported, with `dbus_connection:export/2,3`.
A callback module that exports nothing is never called here.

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
-callback handle_dbus_method_return(dbus_message(), State) ->
    {noreply, State}.
-callback handle_dbus_error(dbus_message(), State) ->
    {noreply, State}.
-callback handle_dbus_signal(dbus_message(), State) ->
    {noreply, State}.
-callback handle_call(term(), gen_server:from(), State) ->
    {reply, term(), State}
    | {noreply, State}
    | {stop, term(), State}.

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
    terminate/2,
    code_change/3
]).

-type server_option() :: {server_ref, gen_server:server_ref()}.

-record(state, {
    conn :: dbus_connection:connection(),
    cb_mod = undefined :: module() | undefined,
    cb_state = undefined :: term() | undefined
}).

-type proxy() :: gen_server:server_ref().
-export_type([proxy/0]).

-doc """
Start proxy
""".
-spec start_link(module(), term(), dbus_connection:connection(), [server_option()]) ->
    gen_server:start_ret().
start_link(CbMod, CbArgs, Conn, Opts) ->
    Args = [CbMod, CbArgs, Conn],
    case proplists:get_value(server_ref, Opts) of
        undefined ->
            gen_server:start_link(?MODULE, Args, []);
        Ref ->
            gen_server:start_link(Ref, ?MODULE, Args, [])
    end.

-spec call(proxy(), term()) -> term().
call(Proxy, Request) ->
    gen_server:call(Proxy, {proxy, Request}).

-spec call(proxy(), term(), timeout()) -> term().
call(Proxy, Request, Timeout) ->
    gen_server:call(Proxy, {proxy, Request}, Timeout).

-spec rpc_call(proxy(), dbus_message()) -> term().
rpc_call(Proxy, Call) ->
    with_conn(Proxy, fun(Conn) -> dbus_rpc:call(Conn, Call) end).

-spec rpc_call(proxy(), dbus_message(), timeout()) -> term().
rpc_call(Proxy, Call, Timeout) ->
    with_conn(Proxy, fun(Conn) -> dbus_rpc:call(Conn, Call, Timeout) end).

-spec get_conn(proxy()) -> dbus_connection:connection().
get_conn(Proxy) ->
    gen_server:call(Proxy, get_conn).

-spec stop(proxy()) -> ok.
stop(Proxy) ->
    gen_server:stop(Proxy).

%%%
%%% gen_server callbacks
%%%
init([CbMod, CbArgs, ConnRef]) ->
    Conn = resolve(ConnRef),
    ok = dbus_connection:subscribe(Conn),
    case CbMod:init(Conn, CbArgs) of
        {ok, CbState} ->
            {ok, #state{conn = Conn, cb_mod = CbMod, cb_state = CbState}};
        {error, Reason} ->
            {stop, {callback_init, Reason}}
    end.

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
handle_call(_Call, _From, State) ->
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({dbus, Conn, Type, _Serial, Message}, #state{conn = Conn} = State) ->
    handle_callback(Type, Message, State);
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%
%%% Priv
%%%
%%%
resolve(Conn) when is_pid(Conn) ->
    Conn;
resolve({local, Name}) when is_atom(Name) ->
    resolve(Name);
resolve(Name) when is_atom(Name) ->
    case whereis(Name) of
        undefined -> exit({noproc, Name});
        Pid -> Pid
    end.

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
