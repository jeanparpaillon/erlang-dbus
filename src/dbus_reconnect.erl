-module(dbus_reconnect).
-moduledoc """
Makes the connection of `dbus:start_link/2` again, with the option `{reconnect, true}`.

A supervisor starts a child again at once, and gives up after a few times: a bus that takes
one second to come back would end it, and then the supervisor above it. This process does it in
its place, under the same supervisor and before the connection, and waits between two attempts.

The supervisor keeps its children, and their order. But the connection and the proxy of the bus
are started through `start_child/3`, which does so once for each permit that it is given, and
otherwise answers `ignore`. So when the connection is lost:

1. the supervisor restarts the connection and what comes after it, `rest_for_one`, and finds
   nothing to start: `dbus:get_conn/1` is `undefined`;
2. this process hears of the loss too. It waits, gives the permits, and has the supervisor start
   each child, in order. If one does not start, it stops them all, and waits longer.

A child that is added to the supervisor, as ex_dbus does, is stopped and started with the
others. It has to answer `ignore` when there is no connection.

The waiting is not done in the start of the connection, which would be simpler: the supervisor
would be busy with it, and could neither be stopped nor say that there is no connection.
""".

-include_lib("kernel/include/logger.hrl").

-behaviour(gen_server).

-export([start_link/3, permits/0, start_child/3, watch/2]).
-export([init/1, handle_continue/2, handle_call/3, handle_cast/2, handle_info/2]).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
%% The handler of `a_bus_that_is_stopped_is_not_logged_test/0'.
-export([log/2]).
-endif.

%% In milliseconds. Each delay is twice the one before, up to the last, and there is always
%% another attempt: the supervisor is how an application gives up.
%%
%% A connection that lasts less than the longest delay does not bring back the first one. A bus
%% that takes connections and closes them is then not asked more than one that is away, and the
%% supervisor has at most 6 losses in 5 seconds. It counts one restart for each, or two when the
%% connection is lost before the proxy of the bus is started: see `dbus:init/1'.
-define(FIRST_DELAY, 100).
-define(LAST_DELAY, 10000).

-define(CONNECTION, dbus_connection).
-define(BUS, dbus_bus).

-type permits() :: atomics:atomics_ref().
%% `start_child/3' has it in its specification.
-export_type([mfa_args/0]).

-record(state, {
    sup :: pid(),
    permits :: permits(),
    %% The monitors of the connection and of the proxy of the bus, and since when.
    up = undefined :: undefined | {Conn :: pid(), [reference()], Since :: integer()},
    delay = ?FIRST_DELAY :: pos_integer(),
    %% By the monitor that this process has on each. The other reference is the watcher's.
    watchers = #{} :: #{reference() => {pid(), reference()}}
}).

-spec start_link(atom(), Sup :: pid(), permits()) -> gen_server:start_ret().
start_link(Name, Sup, Permits) ->
    gen_server:start_link({local, Name}, ?MODULE, {Sup, Permits}, []).

-doc "The permits of the first start, which the supervisor makes by itself.".
-spec permits() -> permits().
permits() ->
    Permits = atomics:new(2, []),
    ok = permit(Permits, 1),
    Permits.

-doc "The start of a child, which is called in the supervisor.".
-spec start_child(?CONNECTION | ?BUS, permits(), mfa_args()) ->
    supervisor:startchild_ret() | ignore.
-type mfa_args() :: {module(), atom(), [term()]}.
start_child(Id, Permits, {Module, Function, Args}) ->
    case atomics:exchange(Permits, index(Id), 0) of
        1 -> apply(Module, Function, Args);
        0 -> ignore
    end.

-doc """
Have the calling process told of each connection. `Ref` is its monitor on `Pid`.

Not a call: this process may be waiting for the supervisor, which is trying to connect.
""".
-spec watch(pid(), reference()) -> ok.
watch(Pid, Ref) ->
    gen_server:cast(Pid, {watch, self(), Ref}).

%%%
%%% gen_server callbacks
%%%
init({Sup, Permits}) ->
    {ok, #state{sup = Sup, permits = Permits}, {continue, started}}.

%% The supervisor answers once it has started all of its children. When it cannot, it stops this
%% process, which is then still waiting for the answer.
handle_continue(started, #state{sup = Sup} = State) ->
    Pids = [{Id, Pid} || {Id, Pid, _Type, _Modules} <- supervisor:which_children(Sup)],
    {noreply,
        is_up(proplists:get_value(?CONNECTION, Pids), proplists:get_value(?BUS, Pids), State)}.

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({watch, Pid, Ref}, #state{watchers = Watchers, up = Up} = State) ->
    Watcher = {Pid, Ref},
    case Up of
        {Conn, _Monitors, _Since} -> tell(Watcher, Conn);
        undefined -> ok
    end,
    {noreply, State#state{watchers = Watchers#{monitor(process, Pid) => Watcher}}};
handle_cast(_Request, State) ->
    {noreply, State}.

handle_info(connect, State) ->
    {noreply, connect(State)};
handle_info({'DOWN', Monitor, process, _Pid, Reason}, #state{watchers = Watchers, up = Up} = State) ->
    case {Watchers, Up} of
        {#{Monitor := _}, _} ->
            {noreply, State#state{watchers = maps:remove(Monitor, Watchers)}};
        {_, {_Conn, Monitors, Since}} ->
            case lists:member(Monitor, Monitors) of
                true ->
                    _ = [demonitor(M, [flush]) || M <- Monitors],
                    Lasted = erlang:monotonic_time(millisecond) - Since,
                    {noreply,
                        wait(Reason, State#state{up = undefined, delay = delay(Lasted, State)})};
                false ->
                    {noreply, State}
            end;
        _ ->
            {noreply, State}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

%%%
%%% Priv
%%%
delay(Lasted, _State) when Lasted >= ?LAST_DELAY -> ?FIRST_DELAY;
delay(_Lasted, #state{delay = Delay}) -> Delay.

wait(Reason, #state{delay = Delay} = State) ->
    log_wait(Reason, Delay),
    _ = erlang:send_after(Delay, self(), connect),
    State#state{delay = min(2 * Delay, ?LAST_DELAY)}.

%% The reason that the supervisor gives, when it ends and this process is the next to be stopped:
%% the bus is not away, and nothing is tried again.
log_wait(shutdown, _Delay) ->
    ok;
log_wait(Reason, Delay) ->
    ?LOG_WARNING("No connection to the bus, trying again in ~b ms: ~p", [Delay, Reason]).

connect(#state{sup = Sup, permits = Permits} = State) ->
    Ids = children(Sup),
    %% What is after the connection may be there still: the proxy of the bus can end alone, and
    %% the bus does not take a second `Hello' on a connection.
    stop(Sup, Ids),
    ok = permit(Permits, 1),
    case start(Sup, Ids, #{}) of
        {ok, #{?CONNECTION := Conn, ?BUS := Bus}} ->
            is_up(Conn, Bus, State);
        {error, Reason} ->
            ok = permit(Permits, 0),
            stop(Sup, Ids),
            wait(Reason, State)
    end.

%% In the order they are started: the supervisor lists the last one first.
children(Sup) ->
    Others = [
        Id
     || {Id, _Pid, _Type, _Modules} <- supervisor:which_children(Sup),
        not lists:member(Id, [?MODULE, ?CONNECTION, ?BUS])
    ],
    [?CONNECTION, ?BUS | lists:reverse(Others)].

stop(Sup, Ids) ->
    lists:foreach(fun(Id) -> supervisor:terminate_child(Sup, Id) end, lists:reverse(Ids)).

start(_Sup, [], Pids) ->
    {ok, Pids};
start(Sup, [Id | Ids], Pids) ->
    case supervisor:restart_child(Sup, Id) of
        {ok, Pid} -> start(Sup, Ids, Pids#{Id => Pid});
        {ok, Pid, _Info} -> start(Sup, Ids, Pids#{Id => Pid});
        %% A child that is `temporary' went when it was stopped.
        {error, not_found} -> start(Sup, Ids, Pids);
        {error, Reason} -> {error, {Id, Reason}}
    end.

%% A process that has ended already is heard of at once.
is_up(Conn, Bus, #state{watchers = Watchers} = State) when is_pid(Conn), is_pid(Bus) ->
    Monitors = [monitor(process, Pid) || Pid <- [Conn, Bus]],
    lists:foreach(fun(Watcher) -> tell(Watcher, Conn) end, maps:values(Watchers)),
    State#state{up = {Conn, Monitors, erlang:monotonic_time(millisecond)}};
%% This process ended, and was started again: there is no permit for the connection.
is_up(_Conn, _Bus, State) ->
    wait(not_started, State).

tell({Pid, Ref}, Conn) ->
    Pid ! {dbus_up, Ref, Conn},
    ok.

permit(Permits, Value) ->
    lists:foreach(fun(Id) -> atomics:put(Permits, index(Id), Value) end, [?CONNECTION, ?BUS]).

index(?CONNECTION) -> 1;
index(?BUS) -> 2.

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% The rest needs a bus that goes away: `dbus_client_SUITE'.

delays_test() ->
    Wait = fun(_, #state{delay = Delay} = State) -> {Delay, wait(test, State)} end,
    State = #state{sup = self(), permits = permits()},
    {Delays, Last} = lists:mapfoldl(Wait, State, lists:seq(1, 9)),
    ?assertEqual([100, 200, 400, 800, 1600, 3200, 6400, 10000, 10000], Delays),
    ?assertEqual(?LAST_DELAY, delay(?LAST_DELAY - 1, Last)),
    ?assertEqual(?FIRST_DELAY, delay(?LAST_DELAY, Last)).

%% The loss that comes second is logged, which shows that the first one would have been.
a_bus_that_is_stopped_is_not_logged_test() ->
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => self()}),
    Monitor = make_ref(),
    State = #state{sup = self(), permits = permits(), up = {self(), [Monitor], 0}},
    try
        [
            {noreply, #state{up = undefined}} =
                handle_info({'DOWN', Monitor, process, self(), Reason}, State)
         || Reason <- [shutdown, {reader_exit, closed}]
        ],
        receive
            {logged, Args} -> ?assertMatch([_Delay, {reader_exit, closed}], Args)
        after 0 ->
            error(not_logged)
        end
    after
        ok = logger:remove_handler(?MODULE)
    end.

%% It is called in the process that logs.
log(#{msg := {_Format, Args}, meta := #{mfa := {?MODULE, _, _}}}, #{config := Test}) ->
    Test ! {logged, Args};
log(_Event, _Config) ->
    ok.

%% Its end would take the connection with it: what it does not know is no reason for that.
unknown_requests_change_nothing_test() ->
    State = #state{sup = self(), permits = permits()},
    ?assertEqual({reply, {error, unknown_request}, State}, handle_call(what, {self(), tag}, State)),
    ?assertEqual({noreply, State}, handle_cast(what, State)),
    ?assertEqual({noreply, State}, handle_info(what, State)),
    Down = {'DOWN', make_ref(), process, self(), normal},
    ?assertEqual({noreply, State}, handle_info(Down, State)).

%% One start for each permit, whoever asks.
permit_is_for_one_start_test() ->
    Permits = permits(),
    Start = {erlang, list_to_tuple, [[ok, self()]]},
    ?assertEqual({ok, self()}, start_child(?CONNECTION, Permits, Start)),
    ?assertEqual(ignore, start_child(?CONNECTION, Permits, Start)),
    ?assertEqual({ok, self()}, start_child(?BUS, Permits, Start)),
    ?assertEqual(ignore, start_child(?BUS, Permits, Start)).

-endif.
