-module(checksum_SUITE).
-moduledoc """
The service on a real bus, called from outside.

The service runs in a VM of its own, as it does for a user, and there is one per
case. The case calls it over the session bus, with `busctl` or with `dbus`.

Both VMs find the bus in their environment. There has to be one:

```sh
dbus-run-session -- rebar3 ct
```

Without it the suite fails. It does not skip: to run on a bus is all it is for.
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
    service_comes_back_on_the_same_connection/1
]).

%% Called in the VM of the service.
-export([descriptors/0, kill_connection/0, kill_service/0]).

-define(NAME, <<"org.example.Checksum">>).
-define(PATH, <<"/org/example/Checksum">>).
-define(TIMEOUT, 5000).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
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
        service_comes_back_on_the_same_connection
    ].

%% Without the variable, `dbus' would look for the bus of the user's desktop.
init_per_suite(Config) ->
    case os:getenv("DBUS_SESSION_BUS_ADDRESS") of
        false -> ct:fail("no session bus: run `dbus-run-session -- rebar3 ct'");
        _ -> Config
    end.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_Case, Config) ->
    {ok, _} = dbus:start_link(session),
    Vm = start_vm(),
    {ok, _} = start_service(Vm),
    [{vm, Vm} | Config].

end_per_testcase(_Case, Config) ->
    ok = peer:stop(?config(vm, Config)),
    ok = dbus:stop(session).

%%%
%%% Cases
%%%

%% More than one read's worth, so that the checksum is of all of them.
busctl_submits_a_file(Config) ->
    File = filename:join(?config(priv_dir, Config), "file"),
    Content = crypto:strong_rand_bytes(1_000_000),
    ok = file:write_file(File, Content),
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

%% A job has closed its descriptor when it answers, and a call is answered once
%% what it carried is closed: nothing has to settle. The first job is not counted:
%% it opens what is opened once.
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
    restarted(Pid).

restarted(Pid) ->
    case lists:keyfind(service, 1, supervisor:which_children(checksum_service_sup)) of
        {service, New, _, _} when is_pid(New), New =/= Pid -> ok;
        _ -> restarted(Pid)
    end.

%%%
%%% Calls
%%%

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

%% A job whose end is the caller's to decide: it comes when `Writer' is closed. The
%% reading end is closed here once it is sent, the service having its own copy.
submit_open() ->
    {Writer, Reader} = socket_pair(),
    {ok, Fd} = socket:getopt(Reader, {otp, fd}),
    Call = method_call(?PATH, <<"Submit">>, {[unix_fd], [0]}),
    {ok, Job} = rpc(Call#dbus_message{fds = [Fd]}),
    ok = socket:close(Reader),
    {Job, Writer}.

%% The name is abstract, so that no file is left behind.
socket_pair() ->
    Name = io_lib:format("checksum-~s-~b", [os:getpid(), erlang:unique_integer([positive])]),
    Address = #{family => local, path => iolist_to_binary([0, Name])},
    {ok, Listener} = socket:open(local, stream),
    ok = socket:bind(Listener, Address),
    ok = socket:listen(Listener),
    {ok, Writer} = socket:open(local, stream),
    ok = socket:connect(Writer, Address),
    {ok, Reader} = socket:accept(Listener, ?TIMEOUT),
    ok = socket:close(Listener),
    {Writer, Reader}.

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
