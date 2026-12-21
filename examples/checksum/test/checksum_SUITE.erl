-module(checksum_SUITE).
-moduledoc """
The service and the client on a real bus, each in a VM of its own, as for a user.

The client is in this one, and its connection is also the one a case makes its own
calls on. There is a new service for each case, which `busctl` calls too.

Both VMs find the bus in their environment. There has to be one:

```sh
dbus-run-session -- rebar3 ct
```

Without it the suite fails. It does not skip: to run on a bus is all it is for.

One case is about the example itself: it has to show every public function of
`dbus`, or to say why it does not. See `exceptions/0`.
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
    client_asks_for_a_file/1,
    client_gives_up_and_asks_again/1,
    client_watches_the_jobs_of_others/1,
    client_collects_nothing_else/1,
    client_watches_the_service_only/1,
    client_hears_of_a_missing_service/1,
    client_comes_back_on_a_new_connection/1,
    client_leaves_no_descriptor_open/1,
    busctl_submits_a_file/1,
    result_waits_for_the_end/1,
    finished_is_announced/1,
    forget_waits_for_the_end/1,
    what_is_unknown_is_refused/1,
    submit_takes_one_descriptor/1,
    unreadable_descriptor_fails_its_job/1,
    no_descriptor_is_left_open/1,
    second_service_does_not_start/1,
    service_comes_back_on_a_new_connection/1,
    service_comes_back_on_the_same_connection/1,
    every_public_function_is_shown/1
]).

%% Called in the VM of the service too.
-export([descriptors/0, kill_connection/0, kill_service/0]).

-define(NAME, <<"org.example.Checksum">>).
-define(PATH, <<"/org/example/Checksum">>).
-define(TIMEOUT, 5000).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        client_asks_for_a_file,
        client_gives_up_and_asks_again,
        client_watches_the_jobs_of_others,
        client_collects_nothing_else,
        client_watches_the_service_only,
        client_hears_of_a_missing_service,
        client_comes_back_on_a_new_connection,
        client_leaves_no_descriptor_open,
        busctl_submits_a_file,
        result_waits_for_the_end,
        finished_is_announced,
        forget_waits_for_the_end,
        what_is_unknown_is_refused,
        submit_takes_one_descriptor,
        unreadable_descriptor_fails_its_job,
        no_descriptor_is_left_open,
        second_service_does_not_start,
        service_comes_back_on_a_new_connection,
        service_comes_back_on_the_same_connection,
        every_public_function_is_shown
    ].

%% Without the variable, `dbus' would look for the bus of the user's desktop.
init_per_suite(Config) ->
    case os:getenv("DBUS_SESSION_BUS_ADDRESS") of
        false -> ct:fail("no session bus: run `dbus-run-session -- rebar3 ct'");
        _ -> ok
    end,
    %% An older one refuses the argument of `Submit'.
    case busctl_version() of
        {ok, Version} when Version >= 257 -> Config;
        Other -> ct:fail("busctl of systemd 257 or later is needed: ~p", [Other])
    end.

end_per_suite(_Config) ->
    ok.

init_per_testcase(client_hears_of_a_missing_service, Config) ->
    {ok, _} = application:ensure_all_started(checksum_client),
    Config;
init_per_testcase(_Case, Config) ->
    {ok, _} = application:ensure_all_started(checksum_client),
    Vm = start_vm(),
    {ok, _} = start_service(Vm),
    [{vm, Vm} | Config].

end_per_testcase(_Case, Config) ->
    case ?config(vm, Config) of
        undefined -> ok;
        Vm -> ok = peer:stop(Vm)
    end,
    ok = application:stop(checksum_client).

%%%
%%% Cases: the client
%%%

%% More than a socket holds, so that it is written while it is read.
client_asks_for_a_file(Config) ->
    ?assert(checksum_client:running()),
    {File, Content} = a_file(Config),
    ?assertEqual({ok, sha256(Content)}, checksum_client:file(File)),
    %% The job was forgotten.
    ?assertMatch(
        {error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}},
        checksum_client:result(<<?PATH/binary, "/jobs/1">>, ?TIMEOUT)
    ),
    ?assertEqual({error, enoent}, checksum_client:file(File ++ ".missing")).

%% The job cannot have ended, so the timeout may be as short as one likes. The last
%% `result/2' is a round trip: the reply to the first one was sent before its own.
client_gives_up_and_asks_again(_Config) ->
    {Job, Writer} = submit_open(),
    ?assertEqual({error, timeout}, checksum_client:result(Job, 1)),
    ok = socket:send(Writer, <<"content">>),
    ok = socket:close(Writer),
    ?assertEqual({ok, sha256(<<"content">>)}, checksum_client:result(Job, ?TIMEOUT)),
    ?assertEqual({ok, sha256(<<"content">>)}, checksum_client:result(Job, ?TIMEOUT)),
    ?assertEqual({messages, []}, process_info(self(), messages)).

%% `busctl' submits. See `ended/1' for why nothing is waited for.
client_watches_the_jobs_of_others(Config) ->
    {File, Content} = a_file(Config),
    ok = checksum_client:watch(),
    "o \"/org/example/Checksum/jobs/1\"" = busctl(?PATH, "Submit h 3 3<" ++ File),
    First = ended(<<?PATH/binary, "/jobs/1">>),
    ?assertEqual([{First, sha256(Content)}], checksum_client:finished()),
    ok = checksum_client:unwatch(),
    "o \"/org/example/Checksum/jobs/2\"" = busctl(?PATH, "Submit h 3 3<" ++ File),
    _ = ended(<<?PATH/binary, "/jobs/2">>),
    ?assertEqual([], checksum_client:finished()).

%% Another user of the same connection asks for more. The bus sends a connection its
%% own signals too, and in order: they are all here when it answers `running/0'.
client_collects_nothing_else(_Config) ->
    Conn = dbus:get_conn(session),
    ok = dbus_bus:add_match(dbus:get_proxy(session), [{type, signal}, {path, ?PATH}]),
    ok = dbus_connection:subscribe(Conn),
    Signals = [
        {<<"org.example.Other">>, <<"Finished">>, {[string], [<<"interface">>]}},
        {?NAME, <<"Started">>, {[string], [<<"member">>]}},
        {?NAME, <<"Finished">>, {[], []}},
        {?NAME, <<"Finished">>, {[string], [<<"first">>]}},
        {?NAME, <<"Finished">>, {[string], [<<"second">>]}}
    ],
    [
        {ok, _} = dbus_connection:send(Conn, dbus_signal:build(?PATH, Interface, Member, Args))
     || {Interface, Member, Args} <- Signals
    ],
    true = checksum_client:running(),
    ?assertEqual([{?PATH, <<"first">>}, {?PATH, <<"second">>}], checksum_client:finished()),
    %% All of them did reach this connection.
    [
        receive
            {dbus, Conn, signal, _, _} -> ok
        after 0 -> ct:fail(no_signal)
        end
     || _ <- Signals
    ].

%% A `Finished' that the service did not send, on the path of a job. The bus would have
%% sent it back before it answers `running/0'.
client_watches_the_service_only(_Config) ->
    ok = checksum_client:watch(),
    Forged = dbus_signal:build(
        <<?PATH/binary, "/jobs/1">>, ?NAME, <<"Finished">>, {[string], [<<"forged">>]}
    ),
    {ok, _} = dbus_connection:send(dbus:get_conn(session), Forged),
    true = checksum_client:running(),
    ?assertEqual([], checksum_client:finished()).

client_hears_of_a_missing_service(Config) ->
    {File, _Content} = a_file(Config),
    ?assertNot(checksum_client:running()),
    ?assertMatch(
        {error, {<<"org.freedesktop.DBus.Error.ServiceUnknown">>, _}}, checksum_client:file(File)
    ).

client_comes_back_on_a_new_connection(Config) ->
    {File, Content} = a_file(Config),
    Client = whereis(checksum_client),
    ok = kill_connection(),
    ok = restarted(checksum_client_sup, client, Client),
    ?assertEqual({ok, sha256(Content)}, checksum_client:file(File)).

%% The first one is not counted: it opens what is opened once.
client_leaves_no_descriptor_open(Config) ->
    {File, Content} = a_file(Config),
    {ok, _} = checksum_client:file(File),
    Before = descriptors(),
    Expected = {ok, sha256(Content)},
    [Expected = checksum_client:file(File) || _ <- lists:seq(1, 20)],
    ?assertEqual(Before, descriptors()).

%%%
%%% Cases: the service
%%%

busctl_submits_a_file(Config) ->
    {File, Content} = a_file(Config),
    "o \"/org/example/Checksum/jobs/1\"" = busctl(?PATH, "Submit h 3 3<" ++ File),
    Result = busctl("/org/example/Checksum/jobs/1", "Result"),
    ?assertEqual("s \"" ++ binary_to_list(sha256(Content)) ++ "\"", Result).

%% The writing end is open, so the job cannot have ended: whatever the service
%% answers meanwhile, it is not this. No time is waited for.
result_waits_for_the_end(_Config) ->
    {Job, Writer} = submit_open(),
    Conn = dbus:get_conn(session),
    {ok, Serial} = dbus_connection:send(Conn, method_call(Job, <<"Result">>, [])),
    ?assertMatch({error, {?DBUS_ERROR_UNKNOWN_METHOD, _}}, call(Job, <<"Nope">>)),
    ?assertEqual(
        nothing,
        receive
            {dbus, Conn, _, Serial, _} = Early -> Early
        after 0 -> nothing
        end
    ),
    ok = socket:send(Writer, <<"content">>),
    ok = socket:close(Writer),
    receive
        {dbus, Conn, method_return, Serial, Reply} ->
            ?assertEqual([sha256(<<"content">>)], dbus_message:get_args(Reply))
    after ?TIMEOUT -> ct:fail(no_result)
    end.

%% Two callers are answered, and then everybody is told: here, a subscriber.
finished_is_announced(_Config) ->
    Conn = dbus:get_conn(session),
    ok = dbus_connection:subscribe(Conn),
    ok = dbus_bus:add_match(dbus:get_proxy(session), [
        {type, signal}, {interface, ?NAME}, {path_namespace, ?PATH}
    ]),
    {Job, Writer} = submit_open(),
    {ok, First} = dbus_connection:send(Conn, method_call(Job, <<"Result">>, [])),
    {ok, Second} = dbus_connection:send(Conn, method_call(Job, <<"Result">>, [])),
    ok = socket:close(Writer),
    Signal = await_finished(Conn),
    ?assertEqual(Job, dbus_message:find_field(?FIELD_PATH, Signal)),
    ?assertEqual([sha256(<<>>)], dbus_message:get_args(Signal)),
    %% The bus keeps the order of one sender, so both are here already.
    [
        receive
            {dbus, Conn, method_return, Serial, Reply} ->
                ?assertEqual([sha256(<<>>)], dbus_message:get_args(Reply))
        after 0 -> ct:fail(no_result)
        end
     || Serial <- [First, Second]
    ].

forget_waits_for_the_end(_Config) ->
    {Job, Writer} = submit_open(),
    ?assertMatch(
        {error, {<<"org.example.Checksum.Error.StillRunning">>, _}}, call(Job, <<"Forget">>)
    ),
    ok = socket:close(Writer),
    {ok, _} = call(Job, <<"Result">>),
    ?assertEqual({ok, undefined}, call(Job, <<"Forget">>)),
    ?assertMatch({error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}}, call(Job, <<"Result">>)).

what_is_unknown_is_refused(_Config) ->
    Job = submit(<<"content">>),
    Elsewhere = fun(Path) ->
        dbus_method_call:build(<<"Submit">>, Path, [], [
            {interface, <<"org.example.Other">>}, {destination, ?NAME}
        ])
    end,
    [
        ?assertMatch({error, {Error, _}}, Answer)
     || {Error, Answer} <- [
            {?DBUS_ERROR_UNKNOWN_OBJECT, call(<<?PATH/binary, "/jobs">>, <<"Result">>)},
            {?DBUS_ERROR_UNKNOWN_OBJECT, call(<<?PATH/binary, "/jobs/2">>, <<"Result">>)},
            {?DBUS_ERROR_UNKNOWN_OBJECT, call(<<?PATH/binary, "/other">>, <<"Submit">>)},
            {?DBUS_ERROR_UNKNOWN_INTERFACE, rpc(Elsewhere(?PATH))},
            {?DBUS_ERROR_UNKNOWN_INTERFACE, rpc(Elsewhere(Job))},
            {?DBUS_ERROR_UNKNOWN_METHOD, call(?PATH, <<"Result">>)},
            {?DBUS_ERROR_UNKNOWN_METHOD, call(Job, <<"Submit">>)}
        ]
    ].

%% An index that stands for no descriptor is not one, and the service is there for
%% the next call.
submit_takes_one_descriptor(_Config) ->
    [
        ?assertMatch(
            {error, {<<"org.freedesktop.DBus.Error.InvalidArgs">>, _}},
            rpc(method_call(?PATH, <<"Submit">>, Args))
        )
     || Args <- [[], {[string], [<<"file">>]}, {[uint32], [0]}, {[unix_fd], [0]}]
    ],
    ?assertEqual({ok, sha256(<<"content">>)}, call(submit(<<"content">>), <<"Result">>)).

%% A directory is opened, and not read.
unreadable_descriptor_fails_its_job(Config) ->
    Directory = ?config(priv_dir, Config),
    "o \"/org/example/Checksum/jobs/1\"" = busctl(?PATH, "Submit h 3 3<" ++ Directory),
    ?assertMatch(
        {error, {?DBUS_ERROR_FAILED, _}}, call(<<?PATH/binary, "/jobs/1">>, <<"Result">>)
    ),
    ?assertEqual({ok, sha256(<<"content">>)}, call(submit(<<"content">>), <<"Result">>)).

%% A job has closed its descriptor when it answers, and the service takes a call once
%% what the one before it carried is closed: nothing has to settle. The first job is
%% not counted: it opens what is opened once.
no_descriptor_is_left_open(Config) ->
    Vm = ?config(vm, Config),
    Job = submit(<<"first">>),
    {ok, _} = call(Job, <<"Result">>),
    Before = peer:call(Vm, ?MODULE, descriptors, []),
    "o " ++ _ = busctl(?PATH, "Submit h 3 3<" ++ ?config(priv_dir, Config)),
    {error, _} = call(<<?PATH/binary, "/jobs/2">>, <<"Result">>),
    [{ok, _} = call(submit(<<"content">>), <<"Result">>) || _ <- lists:seq(1, 19)],
    %% Refused, with a descriptor all the same.
    "Call failed: Unknown method" ++ _ = busctl(?PATH, "Nope h 3 3</dev/null"),
    "Call failed: Unknown object" ++ _ = busctl(
        "/org/example/Checksum/other", "Nope h 3 3</dev/null"
    ),
    {error, _} = call(?PATH, <<"Nope">>),
    ?assertEqual(Before, peer:call(Vm, ?MODULE, descriptors, [])).

second_service_does_not_start(_Config) ->
    Vm = start_vm(),
    {error, {checksum_service, Reason}} = start_service(Vm),
    ok = peer:stop(Vm),
    ct:pal("~p", [Reason]),
    ?assertMatch(
        {{shutdown, {failed_to_start_child, service, {callback_init, {name_taken, ?NAME}}}}, _},
        Reason
    ).

%% The name goes with the connection, and the bus says when it has an owner again.
%% The job that was running is gone.
service_comes_back_on_a_new_connection(Config) ->
    Conn = dbus:get_conn(session),
    ok = dbus_connection:subscribe(Conn),
    ok = dbus_bus:add_match(dbus:get_proxy(session), [
        {type, signal}, {member, <<"NameOwnerChanged">>}, {arg, {0, ?NAME}}
    ]),
    {Job, Writer} = submit_open(),
    ok = peer:call(?config(vm, Config), ?MODULE, kill_connection, []),
    ok = await_owner(Conn),
    %% The reader has noticed, and closed its end.
    ?assertEqual({error, closed}, socket:recv(Writer, 0, ?TIMEOUT)),
    ok = socket:close(Writer),
    ?assertMatch({error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}}, call(Job, <<"Result">>)),
    "o \"/org/example/Checksum/jobs/1\"" = busctl(?PATH, "Submit h 3 3</dev/null").

%% The connection is still there, and still has the name.
service_comes_back_on_the_same_connection(Config) ->
    {Job, Writer} = submit_open(),
    ok = peer:call(?config(vm, Config), ?MODULE, kill_service, []),
    ?assertEqual({error, closed}, socket:recv(Writer, 0, ?TIMEOUT)),
    ok = socket:close(Writer),
    ?assertMatch({error, {?DBUS_ERROR_UNKNOWN_OBJECT, _}}, call(Job, <<"Result">>)),
    ?assertEqual({ok, sha256(<<"content">>)}, call(submit(<<"content">>), <<"Result">>)).

%%%
%%% Cases: the example
%%%

%% A function added to `dbus' is shown by one of the two applications, or explained
%% in `exceptions/0'. An exception that has become wrong fails too.
every_public_function_is_shown(_Config) ->
    Exports = [{M, F, A} || M <- public_modules(), {F, A} <- exports(M)],
    Called = called_by([checksum_service, checksum_client]),
    Excused = [{M, F, A} || {M, FAs, _Reason} <- exceptions(), {F, A} <- FAs],
    ?assertEqual([], (Exports -- Called) -- Excused, "neither called nor explained"),
    ?assertEqual([], [E || E <- Excused, lists:member(E, Called)], "explained, and called"),
    ?assertEqual([], Excused -- Exports, "explained, and not exported").

%% Those of `docs/public-api.md' in the repository of `dbus'.
public_modules() ->
    [
        dbus,
        dbus_bus,
        dbus_connection,
        dbus_proxy,
        dbus_rpc,
        dbus_method_call,
        dbus_method_return,
        dbus_error,
        dbus_signal,
        dbus_message,
        dbus_match,
        dbus_fd,
        dbus_address
    ].

%% What the example does not call, and why.
exceptions() ->
    [
        {dbus, [{start_link, 1}], "called by the supervisors, from a child specification"},
        {dbus, [{start_link, 2}], "start_link/1, with options that are not needed here"},
        {dbus, [{stop, 1}], "the supervisors stop it"},
        {dbus, [{watch, 1}], "for the option reconnect, that is not needed here"},
        {dbus_bus, [{start_link, 2}], "dbus starts it"},
        {dbus_bus, [{request_name, 2}], "request_name/3, without options"},
        {dbus_bus, [{release_name, 2}], "the name goes with the connection"},
        {dbus_bus, [{unique_name, 1}], "for a service without a name"},
        {dbus_connection, [{start_link, 1}, {start_link, 2}, {stop, 1}, {get_guid, 1}],
            "for a connection that dbus did not start"},
        {dbus_connection, [{subscribe, 1}], "dbus_proxy does it"},
        {dbus_connection, [{unexport, 2}], "an export ends with its process"},
        {dbus_connection, [{children, 2}], "for introspection"},
        {dbus_connection, [{abandon, 2}], "internal"},
        {dbus_proxy, [{call, 3}], "call/2, with a timeout"},
        {dbus_proxy, [{get_conn, 1}], "rpc_call/2,3 does it"},
        {dbus_proxy, [{stop, 1}], "the supervisors stop it"},
        {dbus_rpc, [{call, 3}], "used through dbus_proxy:rpc_call/3"},
        {dbus_rpc, [{call_message, 2}, {call_message, 3}], "no method here returns a descriptor"},
        {dbus_method_call, [{build, 2}, {build, 3}], "build/4, with less to say"},
        {dbus_method_call, [{no_reply_expected, 1}], "dbus_connection:reply/3 reads it"},
        {dbus_method_call, [{allow_interactive_authorization, 1}],
            "the example asks no authorization of the user"},
        {dbus_method_return, [{cast, 1}], "dbus_rpc does it"},
        {dbus_error, [{cast, 1}], "dbus_rpc does it"},
        {dbus_signal, [{build, 5}], "for a signal to one destination"},
        {dbus_message, [{find_field, 3}], "find_field/2, with a default"},
        {dbus_message, [{get_body, 1}], "get_args/1 always gives a list"},
        {dbus_message, [{get_typed_args, 1}], "no method here takes a variant"},
        {dbus_message, [{get_type, 1}, {get_serial, 1}], "the callbacks of dbus_proxy tell them"},
        {dbus_message, [{as_received, 2}], "for a test without a bus, and those here have one"},
        {dbus_message, [{parse_signature, 1}], "the types are written as terms"},
        {dbus_message, [{set_serial, 2}, {reply_fields, 1}], "internal"},
        {dbus_match, [{to_binary, 1}], "dbus_bus does it"},
        {dbus_address, [{parse, 1}, {escape, 1}, {unescape, 1}],
            "for a connection that dbus did not start"},
        {dbus_address, [{scheme, 1}], "internal"}
    ].

%% The callbacks a module exports are for the behaviour it implements.
exports(Module) ->
    Behaviours = lists:append([Bs || {behaviour, Bs} <- Module:module_info(attributes)]),
    Callbacks = lists:append([B:behaviour_info(callbacks) || B <- Behaviours]),
    Generated = [{module_info, 0}, {module_info, 1}, {behaviour_info, 1}],
    Module:module_info(exports) -- (Generated ++ Callbacks).

%% `XC' is every call to another module.
called_by(Applications) ->
    {ok, Xref} = xref:start([]),
    ok = xref:set_default(Xref, [{warnings, false}]),
    [
        {ok, [_ | _]} = xref:add_directory(Xref, filename:join(code:lib_dir(App), "ebin"))
     || App <- Applications
    ],
    {ok, Calls} = xref:q(Xref, "XC"),
    stopped = xref:stop(Xref),
    lists:usort([Callee || {_Caller, Callee} <- Calls]).

%%%
%%% The VM of the service
%%%

start_vm() ->
    {ok, Vm, _Node} = peer:start_link(#{
        connection => standard_io, args => ["-pa" | code:get_path()]
    }),
    Vm.

start_service(Vm) ->
    peer:call(Vm, application, ensure_all_started, [checksum_service]).

descriptors() ->
    {ok, Names} = file:list_dir("/proc/self/fd"),
    length(Names).

kill_connection() ->
    true = exit(dbus:get_conn(session), kill),
    ok.

%% Returns when the supervisor has started it again.
kill_service() ->
    Pid = whereis(checksum_service),
    true = exit(Pid, kill),
    restarted(checksum_service_sup, service, Pid).

%% The supervisor answers between two restarts, and not during one.
restarted(Sup, Id, Pid) ->
    case lists:keyfind(Id, 1, supervisor:which_children(Sup)) of
        {Id, New, _, _} when is_pid(New), New =/= Pid -> ok;
        _ -> restarted(Sup, Id, Pid)
    end.

%%%
%%% Calls
%%%

a_file(Config) ->
    File = filename:join(?config(priv_dir, Config), "file"),
    Content = crypto:strong_rand_bytes(1_000_000),
    ok = file:write_file(File, Content),
    {File, Content}.

%% Returns once the `Finished' of the job would be here. The first `Result' is
%% answered just before the signal is sent, and the second one after. The bus keeps
%% the order of a sender.
ended(Job) ->
    {ok, _} = checksum_client:result(Job, ?TIMEOUT),
    {ok, _} = checksum_client:result(Job, ?TIMEOUT),
    Job.

%% The first line is `systemd 259 (259.9)'.
busctl_version() ->
    case os:cmd("busctl --version") of
        "systemd " ++ Version ->
            {Major, _} = string:to_integer(Version),
            {ok, Major};
        Other ->
            {error, Other}
    end.

busctl(Path, Args) ->
    Command = io_lib:format("busctl --user call ~s ~s ~s ~s 2>&1", [?NAME, Path, ?NAME, Args]),
    string:trim(os:cmd(lists:flatten(Command))).

call(Path, Member) ->
    rpc(method_call(Path, Member, [])).

rpc(Call) ->
    dbus_rpc:call(dbus:get_conn(session), Call, ?TIMEOUT).

method_call(Path, Member, Args) ->
    dbus_method_call:build(Member, Path, Args, [{interface, ?NAME}, {destination, ?NAME}]).

submit(Content) ->
    {Job, Writer} = submit_open(),
    ok = socket:send(Writer, Content),
    ok = socket:close(Writer),
    Job.

%% A job whose end is the caller's to decide: it comes when `Writer' is closed.
submit_open() ->
    {Writer, Reader} = checksum_pipe:open(),
    {ok, Job} = checksum_client:submit(Reader),
    {Job, Writer}.

await_finished(Conn) ->
    receive
        {dbus, Conn, signal, _Serial, Signal} ->
            case dbus_message:find_field(?FIELD_MEMBER, Signal) of
                <<"Finished">> -> Signal;
                _ -> await_finished(Conn)
            end
    after ?TIMEOUT -> ct:fail(no_signal)
    end.

%% The new owner is empty when the name is given up.
await_owner(Conn) ->
    receive
        {dbus, Conn, signal, _Serial, Signal} ->
            case dbus_message:get_args(Signal) of
                [?NAME, _Old, <<":", _/binary>>] -> ok;
                _ -> await_owner(Conn)
            end
    after ?TIMEOUT -> ct:fail(no_owner)
    end.

sha256(Content) ->
    binary:encode_hex(crypto:hash(sha256, Content), lowercase).
