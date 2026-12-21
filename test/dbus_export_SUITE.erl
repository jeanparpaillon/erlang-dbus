-module(dbus_export_SUITE).
-moduledoc """
Serving an object, against a real `dbus-daemon`.

`dbus_connection` has unit tests for where a call is routed, and
`dbus_method_return` and `dbus_error` for replies that go through this
library's marshaller and back. They prove that the halves agree. Whether a
reply is one a bus forwards and a caller matches to its call is the daemon's
to say: a header it does not like is not refused, the connection is closed.
And the reply to a call nobody serves is sent by the connection itself, which
takes a transport to see.

Two connections to the session bus, both owned by the case's process: a caller,
and a callee that owns a well-known name. The name is the case's own, so that
a case never waits for the bus to release the one before it. The callee is a
connection of its own because a call a connection makes to itself would prove
less: the bus has to route the call one way and the reply the other.

The process that answers is not the case's. A reply is delivered to the process
that made the call, so the case's process is the one waiting in
`dbus_rpc:call/3`, and it cannot also be the one the call is delivered to.

Non-delivery is never asserted by waiting. What must not arrive is provoked
before something that must, on the same connection, and the first thing to
arrive being the second is the proof.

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
    built_return_reaches_the_caller/1,
    built_error_reaches_the_caller/1,
    large_string_comes_in_time/1,
    large_bytes_come_in_time/1,
    large_array_of_numbers_comes_in_time/1,
    args_are_a_list/1,
    call_reaches_the_exporting_process/1,
    unknown_path_gets_unknown_object/1,
    unknown_member_gets_unknown_method/1,
    no_reply_expected_gets_no_error/1,
    interactive_authorization_reaches_the_exporting_process/1,
    late_reply_reaches_nobody/1,
    exports_go_with_the_process/1,
    second_export_is_refused/1,
    subtree_serves_the_paths_below/1,
    children_of_a_path/1,
    foreign_caller_reads_the_error/1,
    peer_ping_is_answered_on_any_path/1,
    peer_machine_id_is_the_one_the_bus_gives/1,
    peer_unknown_member_gets_unknown_method/1,
    peer_no_reply_expected_gets_no_reply/1,
    foreign_caller_reads_the_peer_replies/1,
    proxy_answers_its_path/1,
    proxy_declines_with_unknown_method/1,
    proxy_keeps_quiet_for_no_reply_expected/1,
    proxy_answers_failed_for_what_is_no_reply/1
]).

-define(CALL_TIMEOUT, 5000).

-define(PATH, <<"/org/erlang/dbus/ExportTest">>).
-define(OTHER_PATH, <<"/org/erlang/dbus/ExportTest/Other">>).
-define(NOWHERE, <<"/org/erlang/dbus/Nowhere">>).
-define(IFACE, <<"org.erlang.dbus.ExportTest">>).
-define(PEER, <<"org.freedesktop.DBus.Peer">>).

-define(UNKNOWN_NOWHERE,
    {error, {?DBUS_ERROR_UNKNOWN_OBJECT, <<"Unknown object '/org/erlang/dbus/Nowhere'.">>}}
).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        built_return_reaches_the_caller,
        built_error_reaches_the_caller,
        large_string_comes_in_time,
        large_bytes_come_in_time,
        large_array_of_numbers_comes_in_time,
        args_are_a_list,
        call_reaches_the_exporting_process,
        unknown_path_gets_unknown_object,
        unknown_member_gets_unknown_method,
        no_reply_expected_gets_no_error,
        interactive_authorization_reaches_the_exporting_process,
        late_reply_reaches_nobody,
        exports_go_with_the_process,
        second_export_is_refused,
        subtree_serves_the_paths_below,
        children_of_a_path,
        foreign_caller_reads_the_error,
        peer_ping_is_answered_on_any_path,
        peer_machine_id_is_the_one_the_bus_gives,
        peer_unknown_member_gets_unknown_method,
        peer_no_reply_expected_gets_no_reply,
        foreign_caller_reads_the_peer_replies,
        proxy_answers_its_path,
        proxy_declines_with_unknown_method,
        proxy_keeps_quiet_for_no_reply_expected,
        proxy_answers_failed_for_what_is_no_reply
    ].

init_per_suite(Config) ->
    case session_bus_address() of
        {ok, Address} -> [{address, Address} | Config];
        error -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end.

end_per_suite(_Config) ->
    ok.

%% A fresh pair of connections per case, and a name per case: a name goes with
%% its connection, but when the bus has noticed that is the bus's business.
init_per_testcase(Case, Config) ->
    Address = ?config(address, Config),
    Caller = connect(Address),
    {_Conn, Bus} = Callee = connect(Address),
    Name = bus_name(Case),
    {ok, primary_owner} = dbus_bus:request_name(Bus, Name),
    [{caller, Caller}, {callee, Callee}, {name, Name} | Config].

end_per_testcase(_Case, Config) ->
    disconnect(?config(callee, Config)),
    disconnect(?config(caller, Config)).

%%%
%%% Cases
%%%

%% One argument, several, and none: the three shapes of a body, and the last
%% is the reply a method with nothing to return still owes its caller.
built_return_reaches_the_caller(Config) ->
    serve(Config, fun(Call) ->
        case member(Call) of
            <<"Echo">> ->
                dbus_method_return:build(Call, [string], [dbus_message:get_body(Call)]);
            <<"Pair">> ->
                dbus_method_return:build(Call, [string, uint32], [<<"pong">>, 3]);
            <<"Nothing">> ->
                dbus_method_return:build(Call, [], [])
        end
    end),
    ?assertEqual({ok, <<"ping">>}, call(Config, <<"Echo">>, {[string], [<<"ping">>]})),
    ?assertEqual({ok, {<<"pong">>, 3}}, call(Config, <<"Pair">>)),
    ?assertEqual({ok, undefined}, call(Config, <<"Nothing">>)).

%% An error is a reply like another: the caller reads its name and its text,
%% and the connection that sent it goes on answering. That last call is the
%% point -- a bus that does not like a message closes the connection it came
%% from, and the caller of *that* message is told nothing of the kind.
built_error_reaches_the_caller(Config) ->
    Custom = <<"org.erlang.dbus.ExportTest.Error.OutOfPaper">>,
    serve(Config, fun(Call) ->
        case member(Call) of
            <<"Print">> -> dbus_error:build(Call, Custom, <<"Tray 2 is empty">>);
            <<"Ping">> -> dbus_method_return:build(Call, [string], [<<"pong">>]);
            _ -> dbus_error:unknown_method(Call)
        end
    end),
    ?assertEqual({error, {Custom, <<"Tray 2 is empty">>}}, call(Config, <<"Print">>)),
    ?assertEqual(
        {error, {
            ?DBUS_ERROR_UNKNOWN_METHOD,
            <<"Unknown method 'Frob' on interface 'org.erlang.dbus.ExportTest'.">>
        }},
        call(Config, <<"Frob">>)
    ),
    ?assertEqual({ok, <<"pong">>}, call(Config, <<"Ping">>)).

%% `dbus_rpc:call/2' waits 5 seconds. The time to receive a message grew with the square of
%% its size, and one of 32 MiB took half a minute. It takes a fraction of a second, so that
%% this says nothing of how fast the machine is.
large_string_comes_in_time(Config) ->
    comes_in_time(Config, string, binary:copy(<<"a">>, 32 * 1024 * 1024)).

%% Each byte was decoded on its own: these took 9 seconds.
large_bytes_come_in_time(Config) ->
    comes_in_time(Config, {array, byte}, binary:copy(<<0, 255>>, 8 * 1024 * 1024)).

%% Not 32 MiB as above: lists of that size take 3 of the 5 seconds, so that a slower machine
%% would fail. That the numbers are read in one pass is for
%% `dbus_marshaller:array_of_numbers_takes_one_pass_test/0' to say.
large_array_of_numbers_comes_in_time(Config) ->
    comes_in_time(Config, {array, uint32}, lists:seq(1, 2 * 1024 * 1024)).

%% Not with `?assertEqual', which would print them.
comes_in_time(Config, Type, Value) ->
    serve(Config, fun(Call) -> dbus_method_return:build(Call, [Type], [Value]) end),
    {Conn, _Bus} = ?config(caller, Config),
    Call = dbus_method_call:build(<<"Read">>, ?PATH, [], [{destination, ?config(name, Config)}]),
    {ok, Received} = dbus_rpc:call(Conn, Call),
    ?assert(Received =:= Value).

%% Two strings, then one structure of two strings: the same body once decoded,
%% and the signature the bus forwarded is all that tells the serving process
%% which it got. It answers with the number of arguments it read.
args_are_a_list(Config) ->
    serve(Config, fun(Call) ->
        dbus_method_return:build(Call, [uint32], [length(dbus_message:get_args(Call))])
    end),
    Struct = {struct, [string, string]},
    ?assertEqual({ok, 2}, call(Config, <<"Count">>, {[string, string], [<<"a">>, <<"b">>]})),
    ?assertEqual({ok, 1}, call(Config, <<"Count">>, {[Struct], [{<<"a">>, <<"b">>}]})),
    ?assertEqual({ok, 0}, call(Config, <<"Count">>)).

%% Two processes export two paths of one connection, and a third only
%% subscribes to it. Each exporter answers with its own mark, so a call that
%% went to the wrong one says so. The subscriber is asked what it saw once the
%% replies are back: the connection hands a call out before anybody can answer
%% it, so a call it had published would be in that mailbox by then.
call_reaches_the_exporting_process(Config) ->
    Listener = listen(Config),
    serve(Config, ?PATH, fun(Call) -> dbus_method_return:build(Call, [string], [<<"one">>]) end),
    serve(Config, ?OTHER_PATH, fun(Call) ->
        dbus_method_return:build(Call, [string], [<<"other">>])
    end),
    ?assertEqual({ok, <<"one">>}, call_path(Config, ?PATH, <<"Who">>)),
    ?assertEqual({ok, <<"other">>}, call_path(Config, ?OTHER_PATH, <<"Who">>)),
    ?assertEqual({ok, <<"one">>}, call_path(Config, ?PATH, <<"Who">>)),
    ?assertEqual([], method_calls_heard(Listener)).

%% The flag crosses the bus as the caller set it, and the serving process reads
%% it there: here it refuses a call that cannot wait for the user, as a service
%% behind polkit would ("Message Format").
interactive_authorization_reaches_the_exporting_process(Config) ->
    serve(Config, fun(Call) ->
        case dbus_method_call:allow_interactive_authorization(Call) of
            true ->
                dbus_method_return:build(Call, [], []);
            false ->
                dbus_error:build(
                    Call, ?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED, <<"Ask the user">>
                )
        end
    end),
    ?assertEqual(
        {error, {?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED, <<"Ask the user">>}},
        authorized_call(Config, [])
    ),
    ?assertEqual({ok, undefined}, authorized_call(Config, [allow_interactive_authorization])),
    ?assertEqual(
        {error, {?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED, <<"Ask the user">>}},
        authorized_call(Config, [{allow_interactive_authorization, false}])
    ).

authorized_call(Config, Options) ->
    {Conn, _Bus} = ?config(caller, Config),
    Call = dbus_method_call:build(<<"Change">>, ?PATH, [], [
        {interface, ?IFACE},
        {destination, ?config(name, Config)}
        | Options
    ]),
    dbus_rpc:call(Conn, Call, ?CALL_TIMEOUT).

%% Nobody exported the path, so nobody is there to answer: the connection
%% does. Before and after an export, so that serving one path is not serving
%% its neighbours.
unknown_path_gets_unknown_object(Config) ->
    ?assertEqual(?UNKNOWN_NOWHERE, call_path(Config, ?NOWHERE, <<"Frob">>)),
    serve(Config, ?PATH, fun(Call) -> dbus_method_return:build(Call, [], []) end),
    ?assertEqual(?UNKNOWN_NOWHERE, call_path(Config, ?NOWHERE, <<"Frob">>)),
    ?assertMatch(
        {error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}},
        call_path(Config, <<?PATH/binary, "/Child">>, <<"Frob">>)
    ),
    ?assertEqual({ok, undefined}, call_path(Config, ?PATH, <<"Frob">>)).

%% On an exported path the connection answers nothing: a member the object
%% does not have is the object's to refuse.
unknown_member_gets_unknown_method(Config) ->
    serve(Config, ?PATH, fun(Call) ->
        case member(Call) of
            <<"Ping">> -> dbus_method_return:build(Call, [string], [<<"pong">>]);
            _ -> dbus_error:unknown_method(Call)
        end
    end),
    ?assertEqual(
        {error, {
            ?DBUS_ERROR_UNKNOWN_METHOD,
            <<"Unknown method 'Frob' on interface 'org.erlang.dbus.ExportTest'.">>
        }},
        call(Config, <<"Frob">>)
    ),
    ?assertEqual({ok, <<"pong">>}, call(Config, <<"Ping">>)).

%% Two calls to a path nobody serves, the first flagged `NO_REPLY_EXPECTED'.
%% The caller's connection records nothing for a flagged call, so an error
%% answering it would be published to the subscribers of that connection --
%% and the case's process is one. Both errors would reach this mailbox, in
%% the order the callee sent them, which is the order of the calls: the first
%% error to arrive answering the second call is the proof the first got none.
no_reply_expected_gets_no_error(Config) ->
    {Conn, _Bus} = ?config(caller, Config),
    ok = dbus_connection:subscribe(Conn),
    Options = [{interface, ?IFACE}, {destination, ?config(name, Config)}],
    Flagged = dbus_method_call:build(<<"Frob">>, ?NOWHERE, [], [no_reply_expected | Options]),
    {ok, _FlaggedSerial} = dbus_connection:send(Conn, Flagged),
    {ok, Serial} = dbus_connection:send(
        Conn, dbus_method_call:build(<<"Frob">>, ?NOWHERE, [], Options)
    ),
    receive
        {dbus, Conn, error, _, Error} ->
            ?assertEqual(Serial, dbus_message:find_field(?FIELD_REPLY_SERIAL, Error)),
            ?assertMatch({?DBUS_ERROR_UNKNOWN_OBJECT, _}, dbus_error:cast(Error))
    after ?CALL_TIMEOUT ->
        ct:fail(no_error_reply)
    end.

%% An export is the process's: when it exits, the path is nobody's again and
%% the connection answers for it. The connection is told of the exit when
%% this process is, and the call that follows goes through the bus and back.
exports_go_with_the_process(Config) ->
    Server = serve(Config, ?PATH, fun(Call) ->
        dbus_method_return:build(Call, [string], [<<"here">>])
    end),
    ?assertEqual({ok, <<"here">>}, call(Config, <<"Where">>)),
    unlink(Server),
    Ref = monitor(process, Server),
    exit(Server, kill),
    receive
        {'DOWN', Ref, process, Server, killed} -> ok
    end,
    ?assertMatch({error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}}, call(Config, <<"Where">>)).

%% A path has one process. The second is told who holds it, and the first
%% goes on serving.
second_export_is_refused(Config) ->
    {Conn, _Bus} = ?config(callee, Config),
    Server = serve(Config, ?PATH, fun(Call) ->
        dbus_method_return:build(Call, [string], [<<"first">>])
    end),
    ?assertEqual({error, {already_exported, Server}}, dbus_connection:export(Conn, ?PATH)),
    ?assertEqual({error, not_exported}, dbus_connection:unexport(Conn, ?PATH)),
    ?assertEqual(
        {error, {invalid_path, <<"not/a/path">>}}, dbus_connection:export(Conn, <<"not/a/path">>)
    ),
    ?assertEqual({ok, <<"first">>}, call(Config, <<"Who">>)).

%% One process serves a path and what is below it, another an object inside.
%% Each answers with its mark and the path it was called on. The object takes
%% its own calls; the subtree takes its own path, and the paths below at any
%% depth; a path that only starts with the same letters is nobody's.
subtree_serves_the_paths_below(Config) ->
    Mark = fun(Who) ->
        fun(Call) ->
            Path = dbus_message:find_field(?FIELD_PATH, Call),
            dbus_method_return:build(Call, [string, object_path], [Who, Path])
        end
    end,
    serve(Config, ?PATH, [subtree], Mark(<<"tree">>)),
    serve(Config, ?OTHER_PATH, [], Mark(<<"object">>)),
    Deep = <<?PATH/binary, "/Some/Where/Below">>,
    ?assertEqual({ok, {<<"tree">>, ?PATH}}, call_path(Config, ?PATH, <<"Who">>)),
    ?assertEqual({ok, {<<"tree">>, Deep}}, call_path(Config, Deep, <<"Who">>)),
    ?assertEqual({ok, {<<"object">>, ?OTHER_PATH}}, call_path(Config, ?OTHER_PATH, <<"Who">>)),
    ?assertEqual(
        {ok, {<<"tree">>, <<?OTHER_PATH/binary, "/Child">>}},
        call_path(Config, <<?OTHER_PATH/binary, "/Child">>, <<"Who">>)
    ),
    ?assertMatch(
        {error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}},
        call_path(Config, <<?PATH/binary, "X">>, <<"Who">>)
    ),
    ?assertMatch(
        {error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}},
        call_path(Config, <<"/org/erlang/dbus">>, <<"Who">>)
    ).

%% The names below a path are those of every process, and go with the process
%% that exported them. The process that asks has exported nothing.
%%
%% Nothing says that the connection has heard of the exit when this process has.
%% It has once it answers `UnknownObject' for the path, so that is read first.
children_of_a_path(Config) ->
    {Conn, _Bus} = ?config(callee, Config),
    Answer = fun(Call) -> dbus_method_return:build(Call, [], []) end,
    Near = <<?PATH/binary, "/Near">>,
    Far = <<?PATH/binary, "/Some/Where">>,
    _ = serve(Config, Near, Answer),
    Leaving = serve(Config, Far, [subtree], Answer),
    ?assertEqual([<<"org">>], dbus_connection:children(Conn, <<"/">>)),
    ?assertEqual([<<"Near">>, <<"Some">>], dbus_connection:children(Conn, ?PATH)),
    ?assertEqual([<<"Where">>], dbus_connection:children(Conn, <<?PATH/binary, "/Some">>)),
    ?assertEqual([], dbus_connection:children(Conn, Near)),
    unlink(Leaving),
    Ref = monitor(process, Leaving),
    exit(Leaving, kill),
    receive
        {'DOWN', Ref, process, Leaving, killed} -> ok
    end,
    ?assertMatch({error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}}, call_path(Config, Far, <<"Who">>)),
    ?assertEqual([<<"Near">>], dbus_connection:children(Conn, ?PATH)),
    ?assertEqual([], dbus_connection:children(Conn, <<?PATH/binary, "/Some">>)).

%% Every other case reads the replies with this library's own unmarshaller,
%% which would accept this library's own mistake. `dbus-send' is libdbus: it
%% reads the error the connection builds, and a return a process builds.
foreign_caller_reads_the_error(Config) ->
    case os:find_executable("dbus-send") of
        false ->
            {skip, "no dbus-send on PATH"};
        DbusSend ->
            serve(Config, ?PATH, fun(Call) ->
                dbus_method_return:build(Call, [string], [<<"pong">>])
            end),
            Error = dbus_send(DbusSend, Config, ?NOWHERE, <<?IFACE/binary, ".Ping">>),
            ?assertMatch(
                {match, _}, re:run(Error, "org\\.freedesktop\\.DBus\\.Error\\.UnknownObject")
            ),
            ?assertMatch({match, _}, re:run(Error, "Unknown object '/org/erlang/dbus/Nowhere'")),
            Return = dbus_send(DbusSend, Config, ?PATH, <<?IFACE/binary, ".Ping">>),
            ?assertMatch({match, _}, re:run(Return, "string \"pong\""))
    end.

%% The bus is the one in the environment, which is where the suite took its
%% address from. The arguments are this suite's constants and a name made of
%% a case name and digits: nothing in them for a shell to read.
dbus_send(DbusSend, Config, Path, Method) ->
    os:cmd(
        lists:flatten(
            io_lib:format(
                "~ts --session --print-reply --reply-timeout=~b --dest=~ts ~ts ~ts 2>&1",
                [DbusSend, ?CALL_TIMEOUT, ?config(name, Config), Path, Method]
            )
        )
    ).

%%%
%%% `org.freedesktop.DBus.Peer', which the connection answers
%%%

%% "It does not matter which object path a ping is sent to": a path that is
%% exported, one below a subtree, the root, and one nobody serves. The
%% processes that serve answer everything with a mark, so an empty reply is
%% the connection's; and the member alone, with another interface, is still
%% theirs.
peer_ping_is_answered_on_any_path(Config) ->
    Mark = fun(Call) -> dbus_method_return:build(Call, [string], [<<"the object">>]) end,
    serve(Config, ?PATH, [], Mark),
    serve(Config, ?OTHER_PATH, [subtree], Mark),
    Below = <<?OTHER_PATH/binary, "/Below">>,
    lists:foreach(
        fun(Path) ->
            ?assertEqual({Path, {ok, undefined}}, {Path, peer_call(Config, Path, <<"Ping">>)})
        end,
        [?PATH, Below, <<"/">>, ?NOWHERE]
    ),
    ?assertEqual({ok, <<"the object">>}, call(Config, <<"Ping">>)),
    ?assertEqual({ok, <<"the object">>}, call_path(Config, Below, <<"Ping">>)).

%% One machine, one ID: "This UUID must be the same for all processes on a
%% single system". The bus is another process on this one, and the reference
%% implementation, so what it answers is what this connection must.
peer_machine_id_is_the_one_the_bus_gives(Config) ->
    {Conn, _Bus} = ?config(caller, Config),
    {ok, Id} = dbus_rpc:call(
        Conn,
        dbus_method_call:build(<<"GetMachineId">>, <<"/org/freedesktop/DBus">>, [], [
            {interface, ?PEER}, {destination, <<"org.freedesktop.DBus">>}
        ]),
        ?CALL_TIMEOUT
    ),
    ?assertEqual({ok, Id}, peer_call(Config, ?NOWHERE, <<"GetMachineId">>)).

%% `UnknownMethod' and not `UnknownObject', on a path nobody serves: the
%% interface is there.
peer_unknown_member_gets_unknown_method(Config) ->
    ?assertEqual(
        {error, {
            ?DBUS_ERROR_UNKNOWN_METHOD,
            <<"Unknown method 'Frob' on interface 'org.freedesktop.DBus.Peer'.">>
        }},
        peer_call(Config, ?NOWHERE, <<"Frob">>)
    ).

%% As `no_reply_expected_gets_no_error/1', with two pings: a return for the
%% flagged one would be published here, ahead of the other.
peer_no_reply_expected_gets_no_reply(Config) ->
    {Conn, _Bus} = ?config(caller, Config),
    ok = dbus_connection:subscribe(Conn),
    Options = [{interface, ?PEER}, {destination, ?config(name, Config)}],
    Flagged = dbus_method_call:build(<<"Ping">>, ?PATH, [], [no_reply_expected | Options]),
    {ok, _FlaggedSerial} = dbus_connection:send(Conn, Flagged),
    {ok, Serial} = dbus_connection:send(
        Conn, dbus_method_call:build(<<"Ping">>, ?PATH, [], Options)
    ),
    receive
        {dbus, Conn, method_return, _, Return} ->
            ?assertEqual(Serial, dbus_message:find_field(?FIELD_REPLY_SERIAL, Return))
    after ?CALL_TIMEOUT ->
        ct:fail(no_ping_reply)
    end.

%% What a tool that probes a service sees.
foreign_caller_reads_the_peer_replies(Config) ->
    case os:find_executable("dbus-send") of
        false ->
            {skip, "no dbus-send on PATH"};
        DbusSend ->
            Ping = dbus_send(DbusSend, Config, <<"/">>, <<?PEER/binary, ".Ping">>),
            ?assertMatch({match, _}, re:run(Ping, "^method return .*\\n$")),
            Id = dbus_send(DbusSend, Config, <<"/">>, <<?PEER/binary, ".GetMachineId">>),
            ?assertMatch(
                {match, _}, re:run(Id, "^method return .*\\n +string \"[0-9a-fA-F]{32}\"\\n$")
            )
    end.

%%%
%%% An object served by a `dbus_proxy'
%%%
%%% `dbus_export_object' is the callback module, and its documentation says
%%% which member answers how.

%% At once, with `{reply, _, _}', and later, with `{noreply, _}' and
%% `dbus_connection:reply/3' from another process. Its neighbours are still
%% nobody's.
proxy_answers_its_path(Config) ->
    start_object(Config),
    ?assertEqual({ok, <<"pong">>}, call(Config, <<"Ping">>)),
    ?assertEqual({ok, <<"later">>}, call(Config, <<"Later">>)),
    ?assertEqual(?UNKNOWN_NOWHERE, call_path(Config, ?NOWHERE, <<"Ping">>)).

%% There is no "not mine" for a callback module to return: the object says so
%% itself, with an error like any other, and goes on answering.
proxy_declines_with_unknown_method(Config) ->
    start_object(Config),
    ?assertEqual(
        {error, {
            ?DBUS_ERROR_UNKNOWN_METHOD,
            <<"Unknown method 'Frob' on interface 'org.erlang.dbus.ExportTest'.">>
        }},
        call(Config, <<"Frob">>)
    ),
    ?assertEqual({ok, <<"pong">>}, call(Config, <<"Ping">>)).

%% A flagged call to a member the object answers, then `Count'. As in
%% `no_reply_expected_gets_no_error/1', a reply to the flagged call would be
%% published to this process, ahead of the other: the first return to arrive
%% answering `Count' is the proof there was none. And its body is the proof
%% the flagged call was not simply lost: the object counted two calls.
proxy_keeps_quiet_for_no_reply_expected(Config) ->
    start_object(Config),
    {Conn, _Bus} = ?config(caller, Config),
    ok = dbus_connection:subscribe(Conn),
    Options = [{interface, ?IFACE}, {destination, ?config(name, Config)}],
    Flagged = dbus_method_call:build(<<"Ping">>, ?PATH, [], [no_reply_expected | Options]),
    {ok, _FlaggedSerial} = dbus_connection:send(Conn, Flagged),
    {ok, Serial} = dbus_connection:send(
        Conn, dbus_method_call:build(<<"Count">>, ?PATH, [], Options)
    ),
    receive
        {dbus, Conn, method_return, _, Return} ->
            ?assertEqual(Serial, dbus_message:find_field(?FIELD_REPLY_SERIAL, Return)),
            ?assertEqual(2, dbus_message:get_body(Return))
    after ?CALL_TIMEOUT ->
        ct:fail(no_reply)
    end.

%% The callback module hands back a method call where a reply was due. The
%% caller is owed an answer all the same, and gets the error that says the
%% fault is not its own; the proxy is still there for the next call.
proxy_answers_failed_for_what_is_no_reply(Config) ->
    start_object(Config),
    ?assertMatch({error, {?DBUS_ERROR_FAILED, _}}, call(Config, <<"NotAReply">>)),
    ?assertEqual({ok, <<"pong">>}, call(Config, <<"Ping">>)).

%% Not linked to the case: it stops with its connection, which
%% `end_per_testcase/2' stops, and would take that process with it.
start_object(Config) ->
    {Conn, _Bus} = ?config(callee, Config),
    {ok, Proxy} = dbus_proxy:start_link(dbus_export_object, ?PATH, Conn, []),
    true = unlink(Proxy),
    Proxy.

%% The object keeps the first call until the second one comes, and answers them in
%% order: the first caller cannot but time out, and the bus delivers its reply
%% ahead of the one that ends the second call. The case is the caller and a
%% subscriber of the connection, so the late reply is looked for in both places.
late_reply_reaches_nobody(Config) ->
    {Caller, _} = ?config(caller, Config),
    ok = dbus_connection:subscribe(Caller),
    serve_in_pairs(Config),
    ?assertEqual({error, timeout}, call_path(Config, ?PATH, <<"First">>, [], 100)),
    ?assertEqual({ok, <<"Second">>}, call(Config, <<"Second">>)),
    ?assertEqual([], [Type || Type <- heard(Caller), Type =/= signal]).

serve_in_pairs(Config) ->
    {Conn, _Bus} = ?config(callee, Config),
    Case = self(),
    Server = spawn_link(fun() ->
        ok = dbus_connection:export(Conn, ?PATH),
        Case ! {serving, self()},
        Calls = [
            receive
                {dbus, Conn, method_call, _Serial, Call} -> Call
            end
         || _ <- [first, second]
        ],
        [
            ok = dbus_connection:reply(
                Conn, Call, dbus_method_return:build(Call, [string], [member(Call)])
            )
         || Call <- Calls
        ]
    end),
    receive
        {serving, Server} -> Server
    end.

%%%
%%% Calling
%%%

call(Config, Member) ->
    call(Config, Member, []).

call(Config, Member, Args) ->
    call_path(Config, ?PATH, Member, Args).

call_path(Config, Path, Member) ->
    call_path(Config, Path, Member, []).

call_path(Config, Path, Member, Args) ->
    call_path(Config, Path, Member, Args, ?CALL_TIMEOUT).

call_path(Config, Path, Member, Args, Timeout) ->
    {Conn, _Bus} = ?config(caller, Config),
    Call = dbus_method_call:build(Member, Path, Args, [
        {interface, ?IFACE},
        {destination, ?config(name, Config)}
    ]),
    dbus_rpc:call(Conn, Call, Timeout).

peer_call(Config, Path, Member) ->
    {Conn, _Bus} = ?config(caller, Config),
    Call = dbus_method_call:build(Member, Path, [], [
        {interface, ?PEER},
        {destination, ?config(name, Config)}
    ]),
    dbus_rpc:call(Conn, Call, ?CALL_TIMEOUT).

%%%
%%% Serving
%%%

serve(Config, Handler) ->
    serve(Config, ?PATH, Handler).

%% A process that exports `Path' on the callee and answers every call to it
%% with what `Handler' builds. It is linked, so a handler that crashes fails
%% the case there and then, where the caller would only have timed out.
%%
%% `export/3' is a call: the path is served when it returns, so no method call
%% can come in ahead of it.
serve(Config, Path, Handler) ->
    serve(Config, Path, [], Handler).

serve(Config, Path, Options, Handler) ->
    {Conn, _Bus} = ?config(callee, Config),
    Case = self(),
    Server = spawn_link(fun() ->
        ok = dbus_connection:export(Conn, Path, Options),
        Case ! {serving, self()},
        serve_loop(Conn, Handler)
    end),
    receive
        {serving, Server} -> Server
    end.

serve_loop(Conn, Handler) ->
    receive
        {dbus, Conn, method_call, _Serial, Call} ->
            ok = dbus_connection:reply(Conn, Call, Handler(Call)),
            serve_loop(Conn, Handler)
    end.

%% A subscriber of the callee, which keeps what it is sent until asked.
%% `subscribe/1' is a cast, and a call the same process makes after it is
%% handled after it: when `get_guid/1' returns, the subscription is in place.
listen(Config) ->
    {Conn, _Bus} = ?config(callee, Config),
    Case = self(),
    Listener = spawn_link(fun() ->
        ok = dbus_connection:subscribe(Conn),
        {ok, _Guid} = dbus_connection:get_guid(Conn),
        Case ! {listening, self()},
        receive
            {heard, Case} -> Case ! {heard, self(), heard(Conn)}
        end
    end),
    receive
        {listening, Listener} -> Listener
    end.

heard(Conn) ->
    receive
        {dbus, Conn, Type, _Serial, _Message} -> [Type | heard(Conn)]
    after 0 -> []
    end.

method_calls_heard(Listener) ->
    Listener ! {heard, self()},
    receive
        {heard, Listener, Types} -> [Type || Type <- Types, Type =:= method_call]
    end.

member(Call) ->
    dbus_message:find_field(?FIELD_MEMBER, Call).

%%%
%%% Connections
%%%

connect(Address) ->
    {ok, Conn} = dbus_connection:start_link([Address]),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    {Conn, Bus}.

disconnect({Conn, Bus}) ->
    dbus_proxy:stop(Bus),
    dbus_connection:stop(Conn).

%% Unique to the case and to this run. The elements of a bus name take the
%% characters of an Erlang function name, and may not start with a digit.
bus_name(Case) ->
    iolist_to_binary([
        <<"org.erlang.dbus.test.p">>, os:getpid(), $., atom_to_binary(Case)
    ]).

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
