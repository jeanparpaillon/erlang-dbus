-module(dbus_proxy_object).
-moduledoc """
A `dbus_proxy` callback module with the optional `handle_info/2`, for the tests
of a proxy whose connection ends.

- `{forward, Pid}` sends what it gets to `Pid`, as `{Proxy, {signal, Message}}`
  and `{Proxy, {info, Message}}`. For the EUnit tests of `dbus_proxy`.
- `{refuse, Reason}` does not start, for `Reason`. For the same tests.
- `{serve, Bus, Path, Name}` exports `Path`, then asks for `Name`, and answers
  `Ping` with its own pid, as text. It is what the documentation of `dbus_proxy`
  has a supervised service do, and `start_link/3` looks the connection up, so
  that a restart finds the new one. For `dbus_client_SUITE`.
""".

-include_lib("dbus/include/dbus.hrl").

-behaviour(dbus_proxy).

-export([start_link/3]).

-export([
    init/2,
    handle_dbus_method_call/2,
    handle_dbus_method_return/2,
    handle_dbus_error/2,
    handle_dbus_signal/2,
    handle_call/3,
    handle_info/2
]).

start_link(Bus, Path, Name) ->
    dbus_proxy:start_link(?MODULE, {serve, Bus, Path, Name}, dbus:get_conn(Bus), []).

init(_Conn, {forward, Pid}) ->
    {ok, Pid};
init(_Conn, {refuse, Reason}) ->
    {error, Reason};
init(Conn, {serve, Bus, Path, Name}) ->
    ok = dbus_connection:export(Conn, Path),
    case dbus_bus:request_name(dbus:get_proxy(Bus), Name) of
        {ok, primary_owner} -> {ok, undefined};
        Other -> {error, Other}
    end.

handle_dbus_method_call(Call, State) ->
    case dbus_message:find_field(?FIELD_MEMBER, Call) of
        <<"Ping">> ->
            Self = list_to_binary(pid_to_list(self())),
            {reply, dbus_method_return:build(Call, [string], [Self]), State};
        _ ->
            {reply, dbus_error:unknown_method(Call), State}
    end.

handle_dbus_method_return(_Message, State) ->
    {noreply, State}.

handle_dbus_error(_Message, State) ->
    {noreply, State}.

handle_dbus_signal(_Message, undefined) ->
    {noreply, undefined};
handle_dbus_signal(Message, Pid) ->
    Pid ! {self(), {signal, Message}},
    {noreply, Pid}.

handle_call(spawn_monitored, _From, State) ->
    {Pid, _Ref} = spawn_monitor(fun() -> exit(done) end),
    {reply, Pid, State};
%% Answered by whoever gets `From', when it wants.
handle_call(later, From, Pid) ->
    Pid ! {self(), {asked, From}},
    {noreply, Pid};
handle_call({stop, Reason}, _From, State) ->
    {stop, Reason, State}.

handle_info({stop, Reason}, State) ->
    {stop, Reason, State};
handle_info(Message, Pid) when is_pid(Pid) ->
    Pid ! {self(), {info, Message}},
    {noreply, Pid};
handle_info(_Message, State) ->
    {noreply, State}.
