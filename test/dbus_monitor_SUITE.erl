-module(dbus_monitor_SUITE).
-moduledoc """
A connection started with `{monitor, true}`, against a real `dbus-daemon`: what it
receives of the calls of the others, and what it sends about them, which is nothing.

Three connections to the session bus. The caller and the one it calls are ordinary
ones: the second exports nothing, so that its connection answers `UnknownObject` and
`Ping` by itself, as the one that listens would without the option. The third is the
one that listens: with a rule that has `eavesdrop` in one case, and as a monitor of
the bus, after `BecomeMonitor`, in the other.

Non-delivery is never asserted by waiting. The bus keeps the order of what one
connection sends: once the listener has given a call to this process, it sends a
signal to the caller, and a reply that it had sent for that call would arrive before
the signal. A monitor that sends anything is closed by the bus, so that one is asked
to show a call again, and again.

The suite skips rather than fails without a `unix:` session bus.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

-export([
    caller_gets_one_reply_from_the_one_it_called/1,
    monitor_is_still_there_after_the_calls_it_saw/1,
    nothing_is_exported_on_a_monitor/1
]).

-define(RECV_TIMEOUT, 5000).

-define(PATH, <<"/org/erlang/dbus/MonitorTest">>).
-define(IFACE, <<"org.erlang.dbus.MonitorTest">>).
-define(PEER, <<"org.freedesktop.DBus.Peer">>).

-define(BUS_NAME, <<"org.freedesktop.DBus">>).
-define(BUS_PATH, <<"/org/freedesktop/DBus">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        caller_gets_one_reply_from_the_one_it_called,
        monitor_is_still_there_after_the_calls_it_saw,
        nothing_is_exported_on_a_monitor
    ].

init_per_suite(Config) ->
    case session_bus_address() of
        {ok, Address} -> [{address, Address} | Config];
        error -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_Case, Config) ->
    Address = ?config(address, Config),
    [{caller, connect(Address, [])}, {called, connect(Address, [])} | Config].

end_per_testcase(_Case, Config) ->
    disconnect(?config(called, Config)),
    disconnect(?config(caller, Config)).

%%%
%%% Cases
%%%

%% "Tools which eavesdrop on the message bus should be careful to avoid sending a
%% reply or error in response to messages intended for a different client" --
%% Eavesdropping. The two calls are those a connection answers by itself: one to a
%% path nobody exported, and one to `org.freedesktop.DBus.Peer'.
caller_gets_one_reply_from_the_one_it_called(Config) ->
    {Caller, CallerBus} = ?config(caller, Config),
    {_Called, CalledBus} = ?config(called, Config),
    {Listener, ListenerBus} = connect(?config(address, Config), [{monitor, true}]),
    try
        CalledName = dbus_bus:unique_name(CalledBus),
        ok = dbus_bus:add_match(ListenerBus, [{type, method_call}, {eavesdrop, true}]),
        {ok, _} = dbus_connection:send(Caller, frob(CalledName)),
        {ok, _} = dbus_connection:send(Caller, ping(CalledName)),
        %% The listener is given both, though neither is for it and it exports nothing.
        ?assertEqual(<<"Frob">>, member(recv_call(Listener, CalledName))),
        ?assertEqual(<<"Ping">>, member(recv_call(Listener, CalledName))),
        %% It has dealt with both: what it sent about them is before this signal.
        Mark = dbus_signal:build(?PATH, ?IFACE, <<"Mark">>, {[], []}, [
            {destination, dbus_bus:unique_name(CallerBus)}
        ]),
        {ok, _} = dbus_connection:send(Listener, Mark),
        Replies = replies_until_mark(Caller, CalledName, 2),
        ?assertEqual([{error, CalledName}, {method_return, CalledName}], Replies)
    after
        disconnect({Listener, ListenerBus})
    end.

%% "Sending messages on a monitor connection is not allowed" -- `BecomeMonitor'. The
%% bus closes a monitor that does: one that had answered the first call would not be
%% shown the next ones.
%%
%% The monitor is started as an application starts one, by `dbus:start_link/2': the
%% proxy of the bus is on that connection too, and is given each call.
monitor_is_still_there_after_the_calls_it_saw(Config) ->
    {Caller, _CallerBus} = ?config(caller, Config),
    {_Called, CalledBus} = ?config(called, Config),
    {ok, _} = dbus:start_link(session, [{name, ?MODULE}, {monitor, true}]),
    try
        Monitor = dbus:get_conn(?MODULE),
        ok = dbus_connection:subscribe(Monitor),
        Become = dbus_method_call:build(
            <<"BecomeMonitor">>, ?BUS_PATH, {[{array, string}, uint32], [[], 0]}, [
                {interface, <<"org.freedesktop.DBus.Monitoring">>},
                {destination, ?BUS_NAME}
            ]
        ),
        ?assertEqual({ok, undefined}, dbus_rpc:call(Monitor, Become)),
        CalledName = dbus_bus:unique_name(CalledBus),
        Round = fun(_) ->
            {error, {<<"org.freedesktop.DBus.Error.UnknownObject">>, _}} =
                dbus_rpc:call(Caller, frob(CalledName)),
            ?assertEqual({ok, undefined}, dbus_rpc:call(Caller, ping(CalledName))),
            ?assertEqual(<<"Frob">>, member(recv_call(Monitor, CalledName))),
            ?assertEqual(<<"Ping">>, member(recv_call(Monitor, CalledName))),
            %% Answered once the connection has dealt with both, the proxy of the bus
            %% too: what either had to send is sent.
            {ok, _} = dbus_connection:get_guid(Monitor),
            ?assertEqual({error, unknown_request}, dbus_proxy:call(dbus:get_proxy(?MODULE), sync))
        end,
        lists:foreach(Round, lists:seq(1, 5)),
        ?assertEqual(Monitor, dbus:get_conn(?MODULE))
    after
        ok = dbus:stop(?MODULE)
    end.

%% A call is given to every process that subscribed, and to none for being the one
%% that serves its path: an export there would be given nothing.
nothing_is_exported_on_a_monitor(Config) ->
    {Listener, ListenerBus} = connect(?config(address, Config), [{monitor, true}]),
    try
        ?assertEqual({error, monitor}, dbus_connection:export(Listener, ?PATH)),
        ?assertEqual({error, monitor}, dbus_connection:export(Listener, <<"/">>, [subtree])),
        ?assertEqual([], dbus_connection:children(Listener, <<"/">>))
    after
        disconnect({Listener, ListenerBus})
    end.

%%%
%%% Connections
%%%

connect(Address, Options) ->
    {ok, Conn} = dbus_connection:start_link([Address], Options),
    ok = dbus_connection:subscribe(Conn),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    {Conn, Bus}.

disconnect({Conn, Bus}) ->
    dbus_proxy:stop(Bus),
    dbus_connection:stop(Conn).

%%%
%%% Messages
%%%

%% To a path that the called connection does not export.
frob(Destination) ->
    dbus_method_call:build(<<"Frob">>, ?PATH, [], [
        {interface, ?IFACE},
        {destination, Destination}
    ]).

ping(Destination) ->
    dbus_method_call:build(<<"Ping">>, ?PATH, [], [
        {interface, ?PEER},
        {destination, Destination}
    ]).

member(Message) ->
    dbus_message:find_field(?FIELD_MEMBER, Message).

%% The next call for `Destination' that the connection publishes. A monitor is
%% shown what goes to the bus itself too, which is not what is looked for.
recv_call(Conn, Destination) ->
    receive
        {dbus, Conn, method_call, _Serial, Call} ->
            case dbus_message:find_field(?FIELD_DESTINATION, Call) of
                Destination -> Call;
                _ -> recv_call(Conn, Destination)
            end
    after ?RECV_TIMEOUT ->
        ct:fail({no_call_for, Destination})
    end.

%% Every reply that the caller is given, with its sender, until the signal `Mark' has
%% come and `Count' of them are from `From'. The replies of the one that was called
%% may come after the signal, which another connection sent: they are waited for. A
%% reply of the one that listens cannot: it would be in the list.
replies_until_mark(Conn, From, Count) ->
    replies_until_mark(Conn, From, Count, false, []).

replies_until_mark(Conn, From, Count, Marked, Replies) ->
    case Marked andalso length([R || {_, Sender} = R <- Replies, Sender =:= From]) >= Count of
        true -> lists:reverse(Replies);
        false -> next_reply_or_mark(Conn, From, Count, Marked, Replies)
    end.

next_reply_or_mark(Conn, From, Count, Marked, Replies) ->
    receive
        {dbus, Conn, signal, _Serial, Signal} ->
            IsMark = member(Signal) =:= <<"Mark">>,
            replies_until_mark(Conn, From, Count, Marked orelse IsMark, Replies);
        {dbus, Conn, Type, _Serial, Reply} when Type =:= method_return; Type =:= error ->
            Sender = dbus_message:find_field(?FIELD_SENDER, Reply),
            replies_until_mark(Conn, From, Count, Marked, [{Type, Sender} | Replies])
    after ?RECV_TIMEOUT ->
        ct:fail({replies_so_far, lists:reverse(Replies), {marked, Marked}})
    end.

%%%
%%% Buses
%%%

session_bus_address() ->
    case os:getenv("DBUS_SESSION_BUS_ADDRESS") of
        false -> error;
        Value -> address_of_scheme(<<"unix">>, iolist_to_binary(Value))
    end.

address_of_scheme(Scheme, Binary) ->
    case dbus_address:parse(Binary) of
        {ok, Addresses} ->
            case [A || #dbus_address{scheme = S} = A <- Addresses, S =:= Scheme] of
                [Address | _] -> {ok, Address};
                [] -> error
            end;
        {error, _} ->
            error
    end.
