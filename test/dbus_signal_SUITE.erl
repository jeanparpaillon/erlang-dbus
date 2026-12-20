-module(dbus_signal_SUITE).
-moduledoc """
Emitting a signal, against a real `dbus-daemon`.

`dbus_signal` has unit tests for a signal that goes through this library's
marshaller and back. They prove that the two halves agree. Whether the message
is a signal to anyone else is the bus's to say, and it does not say it with an
error: a signal it does not like closes the connection that sent it, and one
it routes nowhere is simply not seen. So the cases here emit a signal on one
connection and look at what arrives on another.

Two connections to the session bus, both owned by the case's process: an
emitter and a receiver. The emitter is a connection of its own because a
signal looping back to the connection that sent it would prove less: the bus
has to stamp its `SENDER` and route it by another connection's rules.

Non-delivery is never asserted by waiting. What must not arrive is emitted
*before* something that must, on the same connection, and the bus keeps the
order of one sender's messages: the first thing to arrive being the second one
sent is the proof.

The suite skips rather than fails without a `unix:` session bus, and one case
skips without `dbus-monitor`.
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
    broadcast_reaches_a_matching_connection/1,
    body_shapes_survive_the_bus/1,
    as_received_is_what_the_bus_delivers/1,
    unicast_reaches_its_destination_alone/1,
    invalid_text_costs_an_error_and_not_the_connection/1,
    invalid_message_costs_an_error_and_not_the_connection/1,
    list_in_a_variant_needs_its_type/1,
    subscriber_outlives_other_connections/1,
    foreign_listener_reads_the_signal/1
]).

-define(RECV_TIMEOUT, 5000).

-define(PATH, <<"/org/erlang/dbus/SignalTest">>).
-define(IFACE, <<"org.erlang.dbus.SignalTest">>).
-define(MEMBER, <<"Changed">>).
-define(PROBE, <<"Probe">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        broadcast_reaches_a_matching_connection,
        body_shapes_survive_the_bus,
        as_received_is_what_the_bus_delivers,
        unicast_reaches_its_destination_alone,
        invalid_text_costs_an_error_and_not_the_connection,
        invalid_message_costs_an_error_and_not_the_connection,
        list_in_a_variant_needs_its_type,
        subscriber_outlives_other_connections,
        foreign_listener_reads_the_signal
    ].

init_per_suite(Config) ->
    case session_bus_address() of
        {ok, Address} -> [{address, Address} | Config];
        error -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end.

end_per_suite(_Config) ->
    ok.

%% A fresh pair of connections per case: a rule lives as long as its
%% connection, so nothing a case adds can leak into the next one.
init_per_testcase(_Case, Config) ->
    Address = ?config(address, Config),
    Receiver = connect(Address),
    Emitter = connect(Address),
    [{receiver, Receiver}, {emitter, Emitter} | Config].

end_per_testcase(_Case, Config) ->
    disconnect(?config(emitter, Config)),
    disconnect(?config(receiver, Config)).

%%%
%%% Cases
%%%

%% What the builder is for: a signal emitted on one connection is the signal
%% another connection asked the bus for. Every field is read on the far side:
%% the three the emitter set, the `SENDER' the bus added, and the
%% `DESTINATION' a broadcast does not have.
broadcast_reaches_a_matching_connection(Config) ->
    {RConn, RBus, _RName} = ?config(receiver, Config),
    {EConn, _EBus, EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    Signal = dbus_signal:build(?PATH, ?IFACE, ?MEMBER, {[string], [<<"new">>]}),
    {ok, Serial} = dbus_connection:send(EConn, Signal),
    #dbus_message{header = #dbus_header{fields = Fields}} =
        Received = recv_signal(RConn, ?MEMBER),
    ?assertEqual(?PATH, dbus_message:find_field(?FIELD_PATH, Received)),
    ?assertEqual(?IFACE, dbus_message:find_field(?FIELD_INTERFACE, Received)),
    ?assertEqual(EName, dbus_message:find_field(?FIELD_SENDER, Received)),
    ?assertNot(proplists:is_defined(?FIELD_DESTINATION, Fields)),
    %% The serial is the emitter's, the one `send/2' returned: the bus
    %% forwards a message under the number its sender gave it.
    ?assertEqual(Serial, dbus_message:get_serial(Received)),
    ?assertEqual(<<"new">>, dbus_message:get_body(Received)).

%% No argument, one, and several: the three shapes of a body, read in the
%% order they were emitted.
body_shapes_survive_the_bus(Config) ->
    {RConn, RBus, _RName} = ?config(receiver, Config),
    {EConn, _EBus, _EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    Bodies = [
        {{[], []}, undefined},
        {{[string], [<<"one">>]}, <<"one">>},
        {
            {[string, uint32, {array, string}], [<<"several">>, 3, [<<"a">>, <<"b">>]]},
            {
                <<"several">>, 3, [<<"a">>, <<"b">>]
            }
        }
    ],
    lists:foreach(fun({Body, _Decoded}) -> emit(EConn, Body, []) end, Bodies),
    lists:foreach(
        fun({_Body, Decoded}) -> ?assertEqual(Decoded, next_signal(RConn)) end,
        Bodies
    ).

%% `dbus_message:as_received/2' stands for the bus in the tests of who has none, so it
%% is compared with the bus: the whole record, but for the `SENDER' that the bus adds.
%% The order of the header fields is the bus's to choose. The descriptors have a case
%% in `dbus_message', those a bus delivers being other numbers.
as_received_is_what_the_bus_delivers(Config) ->
    {RConn, RBus, _RName} = ?config(receiver, Config),
    {EConn, _EBus, EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    Variant = #dbus_variant{type = int32, value = 5},
    lists:foreach(
        fun(Body) ->
            Signal = dbus_signal:build(?PATH, ?IFACE, ?MEMBER, Body),
            {ok, Serial} = dbus_connection:send(EConn, Signal),
            {Sender, Delivered} = without_sender(recv_signal(RConn, ?MEMBER)),
            ?assertEqual(EName, Sender),
            {ok, Expected} = dbus_message:as_received(Signal, Serial),
            ?assertEqual({undefined, Delivered}, without_sender(Expected))
        end,
        [
            {[], []},
            {[string], [<<"one">>]},
            {[{struct, [string, byte]}, {array, string}], [[<<"a">>, 1], [<<"b">>]]},
            {[{dict, string, variant}, variant], [#{<<"k">> => Variant}, <<"text">>]}
        ]
    ).

%% The sender, and the message without it, its fields in an order of their own.
without_sender(#dbus_message{header = #dbus_header{fields = Fields} = Header} = Message) ->
    Others = lists:sort(proplists:delete(?FIELD_SENDER, Fields)),
    {
        dbus_message:find_field(?FIELD_SENDER, Message),
        Message#dbus_message{header = Header#dbus_header{fields = Others}}
    }.

%% `{destination, Name}' makes the signal a message to one connection
%% ("Message Bus Message Routing" in the specification). The receiver has no
%% rule and gets it; a bystander whose rule matches it does not, and that is
%% read off what the bystander gets first: the broadcast emitted after it.
unicast_reaches_its_destination_alone(Config) ->
    {RConn, _RBus, RName} = ?config(receiver, Config),
    {EConn, _EBus, _EName} = ?config(emitter, Config),
    {BConn, BBus, _BName} = Bystander = connect(?config(address, Config)),
    try
        ok = dbus_bus:add_match(BBus, [{type, signal}, {interface, ?IFACE}]),
        emit(EConn, {[string], [<<"for one">>]}, [{destination, RName}]),
        emit(EConn, {[string], [<<"for all">>]}, []),
        Unicast = recv_signal(RConn, ?MEMBER),
        ?assertEqual(RName, dbus_message:find_field(?FIELD_DESTINATION, Unicast)),
        ?assertEqual(<<"for one">>, dbus_message:get_body(Unicast)),
        ?assertEqual(<<"for all">>, next_signal(BConn))
    after
        disconnect(Bystander)
    end.

%% The bus disconnects the sender of a string or a path that is not one. Each is
%% refused before it is sent, so the emitter is still there for the last signal,
%% which is also the first to arrive.
invalid_text_costs_an_error_and_not_the_connection(Config) ->
    {RConn, RBus, _RName} = ?config(receiver, Config),
    {EConn, _EBus, _EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    lists:foreach(
        fun({Type, Value}) ->
            Signal = dbus_signal:build(?PATH, ?IFACE, ?MEMBER, {[Type], [Value]}),
            ?assertEqual(
                {error, {marshal, {invalid_parameters, [Type]}}},
                dbus_connection:send(EConn, Signal)
            )
        end,
        [{string, <<255>>}, {string, <<"a", 0, "b">>}, {object_path, <<"nope">>}]
    ),
    NoPath = dbus_signal:build(<<"nope">>, ?IFACE, ?MEMBER, {[], []}),
    ?assertEqual(
        {error, {marshal, {bad_header_field, ?FIELD_PATH}}},
        dbus_connection:send(EConn, NoPath)
    ),
    emit(EConn, {[string, object_path], [<<"hé"/utf8>>, <<"/A_1/b">>]}, []),
    ?assertEqual({<<"hé"/utf8>>, <<"/A_1/b">>}, next_signal(RConn)).

%% What is wrong here is in the header, or in how large or deep the body is. Sent one
%% at a time, each had the bus close the connection of its emitter.
invalid_message_costs_an_error_and_not_the_connection(Config) ->
    {RConn, RBus, RName} = ?config(receiver, Config),
    {EConn, _EBus, _EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    lists:foreach(
        fun({Reason, Message}) ->
            ?assertEqual({error, {marshal, Reason}}, dbus_connection:send(EConn, Message))
        end,
        invalid_headers(RName) ++ invalid_bodies()
    ),
    emit(EConn, {[string], [<<"after">>]}, []),
    ?assertEqual(<<"after">>, next_signal(RConn)).

invalid_headers(RName) ->
    Long = fun(Name) -> <<Name/binary, (binary:copy(<<"a">>, 256 - byte_size(Name)))/binary>> end,
    Signal = fun(Path, Interface, Member, Options) ->
        dbus_signal:build(Path, Interface, Member, {[], []}, Options)
    end,
    Call = dbus_method_call:build(<<"Frob">>, ?PATH, [], []),
    Error = fun(Name) ->
        Received = dbus_message:as_received(Call, 1),
        dbus_error:build(element(2, Received), Name, <<"text">>)
    end,
    #dbus_message{header = #dbus_header{fields = Fields} = Header} =
        Valid = Signal(?PATH, ?IFACE, ?MEMBER, [{destination, RName}]),
    NoInterface = lists:keydelete(?FIELD_INTERFACE, 1, Fields),
    [
        {{bad_header_field, Code}, Message}
     || {Code, Message} <- [
            {?FIELD_INTERFACE, Signal(?PATH, <<"nodot">>, ?MEMBER, [])},
            {?FIELD_INTERFACE, Signal(?PATH, Long(?IFACE), ?MEMBER, [])},
            {?FIELD_INTERFACE, Signal(?PATH, <<"org.freedesktop.DBus.Local">>, ?MEMBER, [])},
            {?FIELD_PATH, Signal(<<"/org/freedesktop/DBus/Local">>, ?IFACE, ?MEMBER, [])},
            {?FIELD_MEMBER, Signal(?PATH, ?IFACE, <<"not.a.member">>, [])},
            {?FIELD_MEMBER, Signal(?PATH, ?IFACE, Long(?MEMBER), [])},
            {?FIELD_DESTINATION, Signal(?PATH, ?IFACE, ?MEMBER, [{destination, <<"a.1b">>}])},
            {?FIELD_DESTINATION, Signal(?PATH, ?IFACE, ?MEMBER, [{destination, Long(<<"a.b">>)}])},
            {?FIELD_ERROR_NAME, Error(<<"Failed">>)},
            {?FIELD_ERROR_NAME, Error(Long(<<"a.b">>))}
        ]
    ] ++
        [
            {
                {missing_header_field, ?FIELD_INTERFACE},
                Valid#dbus_message{header = Header#dbus_header{fields = NoInterface}}
            },
            {invalid_type, Valid#dbus_message{header = Header#dbus_header{type = 0}}}
        ].

invalid_bodies() ->
    Deep = lists:foldl(
        fun(_, Value) -> #dbus_variant{type = variant, value = Value} end,
        #dbus_variant{type = byte, value = 1},
        lists:seq(2, 65)
    ),
    HalfOfAMessage = binary:copy(<<0>>, 1 bsl 26),
    [
        {{invalid_parameters, [Type]}, dbus_signal:build(?PATH, ?IFACE, ?MEMBER, {[Type], [Value]})}
     || {Type, Value} <- [
            {signature, <<"a">>},
            {signature, <<"{sv}">>},
            {variant, Deep},
            {{array, byte}, <<HalfOfAMessage/binary, 0>>}
        ]
    ] ++ [too_long(HalfOfAMessage)].

%% Two arrays of the longest, and so a message that is too long by its header and the
%% length of each: both are in the error, as the size of the whole.
too_long(Half) ->
    Bytes = {array, byte},
    Signal = fun(Value) ->
        dbus_signal:build(?PATH, ?IFACE, ?MEMBER, {[Bytes, Bytes], [Value, Value]})
    end,
    Empty = dbus_marshaller:marshal_message(dbus_message:set_serial(1, Signal(<<>>))),
    {{message_too_long, byte_size(Empty) + 2 * byte_size(Half)}, Signal(Half)}.

%% Taken for text, the first list would arrive as the string `ab'. It is refused, as
%% the others are, and the first signal to arrive is the one whose type is stated.
list_in_a_variant_needs_its_type(Config) ->
    {RConn, RBus, _RName} = ?config(receiver, Config),
    {EConn, _EBus, _EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    Types = [{dict, string, variant}],
    List = [<<"a">>, <<"b">>],
    lists:foreach(
        fun(Bare) ->
            Signal = dbus_signal:build(?PATH, ?IFACE, ?MEMBER, {Types, [#{<<"k">> => Bare}]}),
            ?assertEqual(
                {error, {marshal, {invalid_parameters, Types}}},
                dbus_connection:send(EConn, Signal)
            )
        end,
        [List, [], "abc"]
    ),
    Stated = #dbus_variant{type = {array, string}, value = List},
    emit(EConn, {Types, [#{<<"k">> => Stated}]}, []),
    ?assertEqual(#{<<"k">> => List}, next_signal(RConn)).

%% Connections of one VM have nothing in common. One that its supervisor shuts
%% down, then one that is killed, leave the receiver as it was: the same
%% process, with its rule and its subscriber. It and the emitter are linked to
%% the case, which would fail with the reason they ended for.
subscriber_outlives_other_connections(Config) ->
    {RConn, RBus, _RName} = ?config(receiver, Config),
    {EConn, _EBus, _EName} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
    lists:foreach(
        fun(Reason) ->
            ok = end_a_connection(?config(address, Config), Reason),
            Arg = atom_to_binary(Reason),
            emit(EConn, {[string], [Arg]}, []),
            ?assertEqual(Arg, next_signal(RConn))
        end,
        [shutdown, kill]
    ).

end_a_connection(Address, Reason) ->
    {ok, Conn} = dbus_connection:start_link([Address]),
    true = unlink(Conn),
    Ref = monitor(process, Conn),
    case Reason of
        kill -> exit(Conn, kill);
        _ -> gen_server:stop(Conn, Reason, ?RECV_TIMEOUT)
    end,
    receive
        {'DOWN', Ref, process, Conn, _} -> ok
    end.

%% Every other case reads the signal with this library's own unmarshaller,
%% which would accept this library's own mistake. `dbus-monitor' is libdbus:
%% it prints the signal as any other program on the bus sees it.
foreign_listener_reads_the_signal(Config) ->
    case os:find_executable("dbus-monitor") of
        false ->
            {skip, "no dbus-monitor on PATH"};
        DbusMonitor ->
            {EConn, _EBus, EName} = ?config(emitter, Config),
            Monitor = start_monitor(DbusMonitor),
            try
                ok = await_monitor(Monitor, EConn, 50),
                emit(EConn, {[string, uint32], [<<"new">>, 3]}, []),
                Header = monitor_line(Monitor, <<"member=Changed">>),
                ?assert(
                    contains(
                        Header, <<"sender=", EName/binary, " -> destination=(null destination)">>
                    )
                ),
                ?assert(
                    contains(
                        Header,
                        <<"path=", ?PATH/binary, "; interface=", ?IFACE/binary, "; member=Changed">>
                    )
                ),
                ?assert(contains(monitor_line(Monitor), <<"string \"new\"">>)),
                ?assert(contains(monitor_line(Monitor), <<"uint32 3">>))
            after
                stop_monitor(Monitor)
            end
    end.

%%%
%%% dbus-monitor
%%%

%% The bus is the one in the environment, which is where the suite took its
%% address from. The rule keeps the rest of a desktop's traffic out of the
%% output; what the bus addresses to the monitor itself is printed all the
%% same, and skipped.
start_monitor(DbusMonitor) ->
    Rule = "type='signal',interface='" ++ binary_to_list(?IFACE) ++ "'",
    open_port(
        {spawn_executable, DbusMonitor},
        [
            {args, ["--session", Rule]},
            binary,
            exit_status,
            stderr_to_stdout,
            {line, 4096}
        ]
    ).

%% Nothing `dbus-monitor' prints says, on every bus, that it listens from now
%% on. So it is asked: a probe is emitted until one is printed. The probes
%% and the signal of the case leave from one connection, so the monitor is
%% listening for every signal emitted after the probe it printed.
await_monitor(_Monitor, _EConn, 0) ->
    ct:fail(monitor_not_listening);
await_monitor(Monitor, EConn, Retries) ->
    {ok, _Serial} = dbus_connection:send(
        EConn, dbus_signal:build(?PATH, ?IFACE, ?PROBE, {[], []})
    ),
    case probe_printed(Monitor) of
        true -> ok;
        false -> await_monitor(Monitor, EConn, Retries - 1)
    end.

probe_printed(Monitor) ->
    receive
        {Monitor, {data, {eol, Line}}} ->
            contains(Line, <<"member=Probe">>) orelse probe_printed(Monitor);
        {Monitor, {exit_status, Status}} ->
            ct:fail({monitor_exited, Status})
    after 100 ->
        false
    end.

%% The next line, and the next line that contains `Text': the probes still on
%% their way are printed before the signal of the case, never inside it.
monitor_line(Monitor) ->
    receive
        {Monitor, {data, {eol, Line}}} -> Line;
        {Monitor, {exit_status, Status}} -> ct:fail({monitor_exited, Status})
    after ?RECV_TIMEOUT ->
        ct:fail(no_monitor_output)
    end.

monitor_line(Monitor, Text) ->
    Line = monitor_line(Monitor),
    case contains(Line, Text) of
        true -> Line;
        false -> monitor_line(Monitor, Text)
    end.

%% Killed, not only closed: a monitor whose pipe is gone finds out when it
%% next prints, which on a quiet bus is never.
stop_monitor(Monitor) ->
    case erlang:port_info(Monitor, os_pid) of
        {os_pid, OsPid} -> _ = os:cmd("kill " ++ integer_to_list(OsPid));
        undefined -> ok
    end,
    try
        erlang:port_close(Monitor)
    catch
        error:badarg -> ok
    end,
    ok.

contains(Haystack, Needle) ->
    binary:match(Haystack, Needle) =/= nomatch.

%%%
%%% Signals
%%%

emit(Conn, Body, Options) ->
    Signal = dbus_signal:build(?PATH, ?IFACE, ?MEMBER, Body, Options),
    {ok, _Serial} = dbus_connection:send(Conn, Signal),
    ok.

%% The body of the next test signal to arrive.
next_signal(Conn) ->
    dbus_message:get_body(recv_signal(Conn, ?MEMBER)).

%% Every connection of a case delivers into this mailbox, so `Conn' is bound
%% in the pattern. Anything that is not `Member' is skipped.
recv_signal(Conn, Member) ->
    receive
        {dbus, Conn, signal, _Serial, Msg} ->
            case dbus_message:find_field(?FIELD_MEMBER, Msg) of
                Member -> Msg;
                _ -> recv_signal(Conn, Member)
            end
    after ?RECV_TIMEOUT ->
        ct:fail({no_signal, Member})
    end.

%%%
%%% Connections
%%%

%% Subscribed before the proxy says `Hello', so the cast is handled before
%% anything the bus sends back: the connection takes its messages in order.
%% That is what makes `NameAcquired' certain to arrive here. The bus
%% addresses it to the connection it has just named, and its argument is that
%% name, which nothing else in this library gives out.
connect(Address) ->
    {ok, Conn} = dbus_connection:start_link([Address]),
    ok = dbus_connection:subscribe(Conn),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    Name = dbus_message:get_body(recv_signal(Conn, <<"NameAcquired">>)),
    {Conn, Bus, Name}.

disconnect({Conn, Bus, _Name}) ->
    dbus_proxy:stop(Bus),
    dbus_connection:stop(Conn).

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
