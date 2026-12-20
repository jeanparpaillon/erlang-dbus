-module(dbus_bus_SUITE).
-moduledoc """
`dbus_bus`, against a real `dbus-daemon`: match rules, and names.

`dbus_match` has unit tests for the string it writes, and they prove only that
the string is the one this side meant. Whether it *means* that is the bus's to
say: the daemon parses the rule, and a quoting mistake does not fail -- it
yields a rule that matches something else, or nothing. So the cases here add a
rule and then look at what arrives.

Two connections to the session bus, both owned by the case's process: a
receiver that adds the rules, and an emitter that sends the signals and owns
the names. The emitter is a connection of its own because it is what a rule
without `sender` has to match, and a signal looping back to the connection
that sent it would prove less.

Non-delivery is never asserted by waiting. A signal that must not match is
sent *before* one that must, on the same connection, and the bus keeps the
order of one sender's messages: the first thing to arrive being the second one
sent is the proof.

The same two connections serve for `RequestName`, whose four replies take two
of them to provoke: a name is owned, already owned, refused or queued for
according to who asks, and after whom.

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
    rule_selects_by_argument/1,
    quoting_survives_the_bus/1,
    wildcard_sender_matches_by_path/1,
    removed_rule_stops_delivery/1,
    rules_are_counted/1,
    signals_are_not_logged/1,
    name_owner_changes_in_a_namespace/1,
    bus_refuses_an_invalid_rule/1,
    removing_an_unknown_rule_is_an_error/1,
    unwritable_rule_is_not_sent/1,
    request_name_tells_the_replies_apart/1,
    bus_refuses_an_invalid_name/1,
    release_name_tells_the_replies_apart/1,
    released_name_goes_to_the_one_that_waits/1,
    unique_name_is_the_owner_the_bus_gives/1,
    unknown_request_is_an_error/1,
    name_is_taken_from_an_owner_that_allows_it/1,
    name_is_not_taken_from_an_owner_that_does_not/1,
    bus_proxy_is_started_with_a_name/1,
    bus_refuses_a_second_hello/1
]).

%% The callback of a logger handler.
-export([log/2]).

-define(RECV_TIMEOUT, 5000).

-define(PATH, <<"/org/erlang/dbus/MatchTest">>).
-define(IFACE, <<"org.erlang.dbus.MatchTest">>).
-define(MEMBER, <<"Changed">>).

-define(BUS_NAME, <<"org.freedesktop.DBus">>).
-define(BUS_PATH, <<"/org/freedesktop/DBus">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        rule_selects_by_argument,
        quoting_survives_the_bus,
        wildcard_sender_matches_by_path,
        removed_rule_stops_delivery,
        rules_are_counted,
        signals_are_not_logged,
        name_owner_changes_in_a_namespace,
        bus_refuses_an_invalid_rule,
        removing_an_unknown_rule_is_an_error,
        unwritable_rule_is_not_sent,
        request_name_tells_the_replies_apart,
        bus_refuses_an_invalid_name,
        release_name_tells_the_replies_apart,
        released_name_goes_to_the_one_that_waits,
        unique_name_is_the_owner_the_bus_gives,
        unknown_request_is_an_error,
        name_is_taken_from_an_owner_that_allows_it,
        name_is_not_taken_from_an_owner_that_does_not,
        bus_proxy_is_started_with_a_name,
        bus_refuses_a_second_hello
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

%% The reason the rule language exists: of two signals that differ only in
%% their first argument, the one the rule names arrives and the other does not.
rule_selects_by_argument(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, _EBus} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [
        {type, signal},
        {interface, ?IFACE},
        {member, ?MEMBER},
        {arg, {0, <<"wanted">>}}
    ]),
    emit(EConn, <<"unwanted">>),
    emit(EConn, <<"wanted">>),
    ?assertEqual(<<"wanted">>, next_signal(RConn)).

%% Every value here has to come out of the daemon's parser as the bytes that
%% went into `dbus_match'. A value that did not would not be refused: the rule
%% would simply match the decoy, or nothing.
quoting_survives_the_bus(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, _EBus} = ?config(emitter, Config),
    Values = [
        <<"'">>,
        <<"\\">>,
        <<",">>,
        <<"\\\\">>,
        <<"\\'">>,
        <<"''">>,
        <<"it's, a \\ 'value'">>,
        <<"arg1='x'">>,
        <<" leading and trailing ">>,
        <<"é‑ü"/utf8>>,
        <<>>
    ],
    lists:foreach(
        fun(Value) ->
            Rule = [{type, signal}, {interface, ?IFACE}, {arg, {0, Value}}],
            ok = dbus_bus:add_match(RBus, Rule),
            emit(EConn, <<Value/binary, "x">>),
            emit(EConn, Value),
            ?assertEqual(Value, next_signal(RConn)),
            ok = dbus_bus:remove_match(RBus, Rule)
        end,
        Values
    ).

%% The use case that opened this API: a well-known path, an interface, and no
%% idea who the sender will be.
wildcard_sender_matches_by_path(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, _EBus} = ?config(emitter, Config),
    ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}, {path, ?PATH}]),
    emit(EConn, <<?PATH/binary, "/Other">>, <<"elsewhere">>),
    emit(EConn, ?PATH, <<"here">>),
    ?assertEqual(<<"here">>, next_signal(RConn)).

removed_rule_stops_delivery(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, EBus} = ?config(emitter, Config),
    Rule = [{type, signal}, {interface, ?IFACE}],
    ok = dbus_bus:add_match(RBus, Rule),
    emit(EConn, <<"first">>),
    ?assertEqual(<<"first">>, next_signal(RConn)),

    ok = dbus_bus:remove_match(RBus, Rule),
    emit(EConn, <<"while removed">>),
    %% The order of one sender's messages is kept; the order of two senders'
    %% is not. The rule comes back on another connection than the one that
    %% emits, so the emitter's signal has to be known routed before it does.
    ok = settle(EBus),

    ok = dbus_bus:add_match(RBus, Rule),
    emit(EConn, <<"added again">>),
    ?assertEqual(<<"added again">>, next_signal(RConn)).

%% A rule added twice is two rules: removing it once leaves one, and what it
%% matches is still delivered -- once, not twice.
rules_are_counted(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, _EBus} = ?config(emitter, Config),
    Rule = [{type, signal}, {interface, ?IFACE}],
    ok = dbus_bus:add_match(RBus, Rule),
    ok = dbus_bus:add_match(RBus, Rule),
    ok = dbus_bus:remove_match(RBus, Rule),
    emit(EConn, <<"one">>),
    emit(EConn, <<"two">>),
    ?assertEqual(<<"one">>, next_signal(RConn)),
    ?assertEqual(<<"two">>, next_signal(RConn)),
    ok = dbus_bus:remove_match(RBus, Rule),
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.MatchRuleNotFound">>, _}},
        dbus_bus:remove_match(RBus, Rule)
    ).

%% The bus proxy gets every signal of its connection, and an application did not
%% ask for what it receives to be in its log. At every level, since which ones are
%% kept is the application's to set.
signals_are_not_logged(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, _EBus} = ?config(emitter, Config),
    #{level := Level} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, all),
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => self()}),
    try
        ok = dbus_bus:add_match(RBus, [{type, signal}, {interface, ?IFACE}]),
        emit(EConn, <<"in no log">>),
        ?assertEqual(<<"in no log">>, next_signal(RConn)),
        %% The connection, then the proxy, are done with the signal once they
        %% answer. A process runs the handlers itself, before it goes on.
        _ = dbus_connection:children(RConn, ?PATH),
        _ = dbus_bus:unique_name(RBus),
        logger:debug("~ts", [<<"the last event">>]),
        Events = logged_until(<<"the last event">>),
        ?assertEqual([], [E || E <- Events, string:find(E, "in no log") =/= nomatch])
    after
        ok = logger:remove_handler(?MODULE),
        ok = logger:set_primary_config(level, Level)
    end.

log(Event, #{config := Pid}) ->
    Pid ! {logged, unicode:characters_to_binary(io_lib:format("~tp", [Event]))}.

%% Signals the bus itself emits, selected by `arg0namespace': the name the
%% emitter takes inside the namespace is reported, the one outside is not.
name_owner_changes_in_a_namespace(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {_EConn, EBus} = ?config(emitter, Config),
    Namespace = <<"org.erlang.dbus.test.p", (list_to_binary(os:getpid()))/binary>>,
    Inside = <<Namespace/binary, ".inside">>,
    Outside = <<Namespace/binary, "x.outside">>,
    ok = dbus_bus:add_match(RBus, [
        {type, signal},
        {sender, ?BUS_NAME},
        {interface, ?BUS_NAME},
        {member, <<"NameOwnerChanged">>},
        {arg0_namespace, Namespace}
    ]),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Outside),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Inside),
    Msg = recv_signal(RConn, <<"NameOwnerChanged">>),
    ?assertMatch({Inside, <<>>, <<":", _/binary>>}, dbus_message:get_body(Msg)).

%% A binary rule is sent as it is, which is also how to get the bus's own
%% opinion of one.
bus_refuses_an_invalid_rule(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.MatchRuleInvalid">>, _}},
        dbus_bus:add_match(RBus, <<"type='no_such_type'">>)
    ),
    %% Not a matter of form, so not refused here: an object path does not end
    %% with a slash.
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.MatchRuleInvalid">>, _}},
        dbus_bus:add_match(RBus, [{path, <<"/not/a/path/">>}])
    ).

removing_an_unknown_rule_is_an_error(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.MatchRuleNotFound">>, _}},
        dbus_bus:remove_match(RBus, [{type, signal}, {member, <<"NeverAdded">>}])
    ).

unwritable_rule_is_not_sent(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    ?assertEqual(
        {error, {bad_match_key, {arg, {64, <<"x">>}}}},
        dbus_bus:add_match(RBus, [{arg, {64, <<"x">>}}])
    ),
    ?assertEqual(
        {error, path_and_path_namespace},
        dbus_bus:remove_match(RBus, [{path, <<"/a">>}, {path_namespace, <<"/a">>}])
    ).

%% The four replies of `RequestName', each provoked by what the specification
%% says provokes it, in the one order that needs no release in between. Two of
%% them are not ownership, and a caller that cannot tell which reply it got
%% cannot tell whether it has the name.
request_name_tells_the_replies_apart(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    {_EConn, EBus} = ?config(emitter, Config),
    Name = <<"org.erlang.dbus.test.p", (list_to_binary(os:getpid()))/binary, ".request_name">>,
    ?assertEqual({ok, primary_owner}, dbus_bus:request_name(EBus, Name)),
    ?assertEqual({ok, already_owner}, dbus_bus:request_name(EBus, Name)),
    ?assertEqual({ok, exists}, dbus_bus:request_name(RBus, Name, [do_not_queue])),
    ?assertEqual({ok, in_queue}, dbus_bus:request_name(RBus, Name)).

%% An error is the bus's, name and text, and not a fifth reply.
bus_refuses_an_invalid_name(Config) ->
    {_EConn, EBus} = ?config(emitter, Config),
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.InvalidArgs">>, _}},
        dbus_bus:request_name(EBus, <<"not a name">>)
    ).

%% `released' is also the answer to a connection that only waited.
release_name_tells_the_replies_apart(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    {_EConn, EBus} = ?config(emitter, Config),
    Name = test_name(<<"release_name">>),
    ?assertEqual({ok, non_existent}, dbus_bus:release_name(EBus, Name)),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Name),
    ?assertEqual({ok, not_owner}, dbus_bus:release_name(RBus, Name)),
    {ok, in_queue} = dbus_bus:request_name(RBus, Name),
    ?assertEqual({ok, released}, dbus_bus:release_name(RBus, Name)),
    ?assertEqual({ok, not_owner}, dbus_bus:release_name(RBus, Name)),
    ?assertEqual({ok, released}, dbus_bus:release_name(EBus, Name)),
    ?assertEqual({ok, non_existent}, dbus_bus:release_name(EBus, Name)),
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.InvalidArgs">>, _}},
        dbus_bus:release_name(EBus, dbus_bus:unique_name(EBus))
    ).

released_name_goes_to_the_one_that_waits(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, EBus} = ?config(emitter, Config),
    Name = test_name(<<"handed_over">>),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Name),
    {ok, in_queue} = dbus_bus:request_name(RBus, Name),
    {ok, released} = dbus_bus:release_name(EBus, Name),
    ?assertEqual(Name, dbus_message:get_body(recv_signal(EConn, <<"NameLost">>))),
    ?assertEqual(Name, next_acquired(RConn)),
    ?assertEqual({ok, already_owner}, dbus_bus:request_name(RBus, Name)).

unique_name_is_the_owner_the_bus_gives(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    {_EConn, EBus} = ?config(emitter, Config),
    Name = test_name(<<"unique_name">>),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Name),
    GetOwner = dbus_method_call:build(<<"GetNameOwner">>, ?BUS_PATH, {[string], [Name]}, [
        {interface, ?BUS_NAME},
        {destination, ?BUS_NAME}
    ]),
    ?assertEqual({ok, dbus_bus:unique_name(EBus)}, dbus_proxy:rpc_call(RBus, GetOwner)),
    ?assertNotEqual(dbus_bus:unique_name(EBus), dbus_bus:unique_name(RBus)).

%% `dbus_bus' has one request of its own, behind `unique_name/1'. Any other is told that
%% nobody knows it: answered `ok', a request that is misspelt would look done. The proxy
%% answers the next one.
unknown_request_is_an_error(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    Name = dbus_bus:unique_name(RBus),
    ?assertEqual({error, unknown_request}, dbus_proxy:call(RBus, unique_nam)),
    ?assertEqual({error, unknown_request}, dbus_proxy:call(RBus, {anything, at, all})),
    ?assertEqual(Name, dbus_bus:unique_name(RBus)).

%% It takes the option of each side: without `replace_existing' the name stays where it is,
%% here, and without `allow_replacement' too, in the next case.
name_is_taken_from_an_owner_that_allows_it(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    {EConn, EBus} = ?config(emitter, Config),
    Name = test_name(<<"replaced">>),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Name, [allow_replacement]),
    ?assertEqual({ok, exists}, dbus_bus:request_name(RBus, Name, [do_not_queue])),
    ?assertEqual({ok, primary_owner}, dbus_bus:request_name(RBus, Name, [replace_existing])),
    ?assertEqual(Name, dbus_message:get_body(recv_signal(EConn, <<"NameLost">>))),
    ?assertEqual(Name, next_acquired(RConn)).

name_is_not_taken_from_an_owner_that_does_not(Config) ->
    {_RConn, RBus} = ?config(receiver, Config),
    {_EConn, EBus} = ?config(emitter, Config),
    Name = test_name(<<"kept">>),
    {ok, primary_owner} = dbus_bus:request_name(EBus, Name),
    ?assertEqual({ok, exists}, dbus_bus:request_name(RBus, Name, [replace_existing, do_not_queue])),
    ?assertEqual({ok, already_owner}, dbus_bus:request_name(EBus, Name)).

%% What `dbus' does, for an application that starts its connection itself.
bus_proxy_is_started_with_a_name(Config) ->
    {ok, Conn} = dbus_connection:start_link(?config(address, Config)),
    {ok, Bus} = dbus_bus:start_link(Conn, {local, ?MODULE}),
    ?assertEqual(Bus, whereis(?MODULE)),
    GetId = dbus_method_call:build(<<"GetId">>, ?BUS_PATH, [
        {interface, ?BUS_NAME}, {destination, ?BUS_NAME}
    ]),
    ?assertMatch({ok, Id} when is_binary(Id), dbus_proxy:rpc_call(?MODULE, GetId, ?RECV_TIMEOUT)),
    ?assertMatch(<<":", _/binary>>, dbus_bus:unique_name(?MODULE)),
    disconnect({Conn, Bus}).

%% The one way to have a real bus refuse `Hello': the connection has said it already. The
%% proxy does not start, with the bus's reason, and the connection is still of use.
bus_refuses_a_second_hello(Config) ->
    {RConn, RBus} = ?config(receiver, Config),
    Trap = process_flag(trap_exit, true),
    ?assertMatch(
        {error, {callback_init, {<<"org.freedesktop.DBus.Error.", _/binary>>, _Text}}},
        dbus_bus:start_link(RConn, {local, ?MODULE})
    ),
    process_flag(trap_exit, Trap),
    ok = settle(RBus).

test_name(Suffix) ->
    <<"org.erlang.dbus.test.p", (list_to_binary(os:getpid()))/binary, ".", Suffix/binary>>.

%%%
%%% Connections
%%%

%% Subscribed before the proxy says `Hello', so the cast is handled before
%% anything a case does: the connection takes its messages in order.
connect(Address) ->
    {ok, Conn} = dbus_connection:start_link([Address]),
    ok = dbus_connection:subscribe(Conn),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    {Conn, Bus}.

disconnect({Conn, Bus}) ->
    dbus_proxy:stop(Bus),
    dbus_connection:stop(Conn).

%% A round trip to the bus. Its reply follows, in the bus's own handling of
%% this connection, everything the connection sent before it.
settle(Bus) ->
    Call = dbus_method_call:build(<<"GetId">>, ?BUS_PATH, [], [
        {interface, ?BUS_NAME},
        {destination, ?BUS_NAME}
    ]),
    {ok, Id} = dbus_proxy:rpc_call(Bus, Call),
    ?assert(is_binary(Id)),
    ok.

%%%
%%% Signals
%%%

emit(Conn, Arg) ->
    emit(Conn, ?PATH, Arg).

%% A broadcast, so no `DESTINATION': the rules are all that route it.
emit(Conn, Path, Arg) ->
    Signal = dbus_signal:build(Path, ?IFACE, ?MEMBER, {[string], [Arg]}),
    {ok, _Serial} = dbus_connection:send(Conn, Signal),
    ok.

%% The events of the log up to the one that has `Text', without it.
logged_until(Text) ->
    receive
        {logged, Event} ->
            case string:find(Event, Text) of
                nomatch -> [Event | logged_until(Text)];
                _ -> []
            end
    after ?RECV_TIMEOUT ->
        ct:fail({not_logged, Text})
    end.

%% The argument of the next test signal to arrive.
next_signal(Conn) ->
    dbus_message:get_body(recv_signal(Conn, ?MEMBER)).

%% The first `NameAcquired' of a connection is for its unique name.
next_acquired(Conn) ->
    case dbus_message:get_body(recv_signal(Conn, <<"NameAcquired">>)) of
        <<":", _/binary>> -> next_acquired(Conn);
        Name -> Name
    end.

%% Both connections deliver into this mailbox, so `Conn' is bound in the
%% pattern. `NameAcquired' is addressed to its connection and arrives whatever
%% the rules say; it is skipped, as is anything else that is not `Member'.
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
