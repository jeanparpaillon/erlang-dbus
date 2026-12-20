-module(dbus_client_SUITE).
-moduledoc """
The entry point, against a real `dbus-daemon`.

`dbus:start_link/1,2` is the call the README opens with, and the other suites
do not go through it: they parse the address themselves and start a
`dbus_connection` on the result. What `session` and `system` resolve to is
therefore theirs to miss, and the commonest case -- the address is in the
environment -- is the one that did not connect.

A case starts the supervisor under the name a user gives it and uses it as the
README does: `dbus:get_proxy/1` for the bus, `dbus:get_conn/1` for a call of
its own. The call asks the bus about what the proxy has just done, so the two
are seen to talk to the same bus.

No system bus is needed, and none is touched: the `system` case points
`DBUS_SYSTEM_BUS_ADDRESS` at the session bus for its duration. The daemon is
the session's, and the code that finds it is the `system` clause.

The suite skips rather than fails without a `unix:` session bus.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    init_per_suite/1,
    end_per_suite/1
]).

-export([
    session_bus_from_the_environment/1,
    system_bus_from_the_environment/1,
    stopping_one_bus_leaves_the_other/1,
    two_applications_on_one_bus/1,
    a_name_is_started_once/1,
    bus_that_comes_back_is_found_again/1,
    connection_lost_again_and_again_is_made_again/1,
    waiting_for_a_bus_can_be_stopped/1,
    first_connection_is_not_waited_for/1,
    one_lost_connection_is_one_restart/1,
    supervised_service_comes_back/1,
    unknown_addresses_leave_the_next_one/1,
    unusable_server_leaves_the_next_address/1,
    no_bus_gives_the_reason/1,
    reply_to_no_call_is_not_the_answer_to_the_next_one/1,
    call_is_answered_by_the_one_it_was_made_to/1,
    bus_and_the_owner_of_a_name_answer/1
]).

%% `supervisor': the one a service is under in `supervised_service_comes_back/1', and that of
%% each application of `two_applications_on_one_bus/1'.
-export([init/1]).

%% `application': those of `two_applications_on_one_bus/1'.
-export([start/2, stop/1]).

%% A child that `bus_that_comes_back_is_found_again/1' adds to the supervisor of `dbus'.
-export([start_dependent/3]).

-define(CALL_TIMEOUT, 5000).

-define(SESSION_VAR, "DBUS_SESSION_BUS_ADDRESS").
-define(SYSTEM_VAR, "DBUS_SYSTEM_BUS_ADDRESS").

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        session_bus_from_the_environment,
        system_bus_from_the_environment,
        stopping_one_bus_leaves_the_other,
        two_applications_on_one_bus,
        a_name_is_started_once,
        bus_that_comes_back_is_found_again,
        connection_lost_again_and_again_is_made_again,
        waiting_for_a_bus_can_be_stopped,
        first_connection_is_not_waited_for,
        one_lost_connection_is_one_restart,
        supervised_service_comes_back,
        unknown_addresses_leave_the_next_one,
        unusable_server_leaves_the_next_address,
        no_bus_gives_the_reason,
        reply_to_no_call_is_not_the_answer_to_the_next_one,
        call_is_answered_by_the_one_it_was_made_to,
        bus_and_the_owner_of_a_name_answer
    ].

%% The variable has to be set for the cases to mean anything: unset,
%% `dbus:start_link(session)' falls back to the user's own bus, which is not
%% the code under test and not a bus a suite should be claiming names on.
init_per_suite(Config) ->
    case session_bus_address() of
        {ok, _Address} -> Config;
        error -> {skip, "no unix: address in " ?SESSION_VAR}
    end.

end_per_suite(_Config) ->
    ok.

%%%
%%% Cases
%%%

session_bus_from_the_environment(_Config) ->
    through(session).

%% The value is handed over as `os:getenv/1' gave it, which is how a user's
%% environment holds it.
system_bus_from_the_environment(_Config) ->
    with_env(?SYSTEM_VAR, os:getenv(?SESSION_VAR), fun() -> through(system) end).

%% An application on two buses that leaves one keeps the other: the same
%% processes, and the name it owned. The second bus is the session's again,
%% under its address, which is another name to `dbus'.
stopping_one_bus_leaves_the_other(_Config) ->
    Other = iolist_to_binary(os:getenv(?SESSION_VAR)),
    {ok, _} = dbus:start_link(session),
    {ok, _} = dbus:start_link(Other),
    try
        Conn = dbus:get_conn(Other),
        Proxy = dbus:get_proxy(Other),
        Name = bus_name(other),
        ?assertEqual({ok, primary_owner}, dbus_bus:request_name(Proxy, Name)),
        ok = dbus:stop(session),
        ?assertEqual({ok, already_owner}, dbus_bus:request_name(Proxy, Name)),
        ?assertEqual({Conn, Proxy}, {dbus:get_conn(Other), dbus:get_proxy(Other)})
    after
        ok = dbus:stop(Other)
    end.

%% Two applications that know nothing of each other, each with `dbus' in its own supervision
%% tree, and a third user of the session bus that gives no name. Each has a connection to
%% itself, so that what one loses or gives up, the others keep: the same processes, and the
%% name they own.
two_applications_on_one_bus(_Config) ->
    Apps = [A, B] = [dbus_client_test_a, dbus_client_test_b],
    ok = lists:foreach(fun load_application/1, Apps),
    {ok, _} = dbus:start_link(session),
    try
        [ok, ok] = [application:start(App) || App <- Apps],
        Users = [session | Apps],
        [?assertEqual({ok, primary_owner}, request_own_name(User)) || User <- Users],
        ?assertEqual(3, length(lists:usort([unique_name(User) || User <- Users]))),

        Kept = [instance(User) || User <- [session, B]],
        Lost = dbus:get_conn(A),
        [killed] = kill_and_wait(Lost, [Lost]),
        ?assertEqual({ok, primary_owner}, request_own_name(A)),
        ?assertNotEqual(Lost, dbus:get_conn(A)),
        ok = application:stop(A),
        ?assertEqual({undefined, undefined}, instance(A)),

        ?assertEqual(Kept, [instance(User) || User <- [session, B]]),
        [?assertEqual({ok, already_owner}, request_own_name(User)) || User <- [session, B]],

        %% And the one that stopped is at home again, next to the others.
        ok = application:start(A),
        ?assertEqual({ok, primary_owner}, request_own_name(A)),
        ok = dbus:stop(session),
        ?assertEqual({ok, already_owner}, request_own_name(B))
    after
        [_ = application:stop(App) || App <- Apps],
        [ok = application:unload(App) || App <- Apps]
    end.

load_application(App) ->
    application:load(
        {application, App, [{mod, {?MODULE, App}}, {applications, [kernel, stdlib]}]}
    ).

start(_Type, App) ->
    supervisor:start_link(?MODULE, {application, App}).

stop(_State) ->
    ok.

instance(User) ->
    {dbus:get_conn(User), dbus:get_proxy(User)}.

unique_name(User) ->
    dbus_bus:unique_name(dbus:get_proxy(User)).

request_own_name(User) ->
    dbus_bus:request_name(dbus:get_proxy(User), bus_name(User)).

%% The name is what is started, whatever the address: the second start leaves the first as it
%% was. Without a name it is the address, as before there were names.
a_name_is_started_once(_Config) ->
    Address = iolist_to_binary(os:getenv(?SESSION_VAR)),
    lists:foreach(
        fun({Instance, First, Second}) ->
            {ok, Sup} = apply(dbus, start_link, First),
            try
                Conn = dbus:get_conn(Instance),
                ?assertEqual({error, {already_started, Sup}}, apply(dbus, start_link, Second)),
                ?assertEqual(Conn, dbus:get_conn(Instance))
            after
                ok = dbus:stop(Instance)
            end
        end,
        [
            {mine, [session, [{name, mine}]], [Address, [{name, mine}]]},
            {session, [session], [session, []]}
        ]
    ).

%% The bus is stopped, and started again at the same address once the connection has been
%% looked for in vain. The supervisor above `dbus' allows no restart: it would have ended.
%%
%% ex_dbus adds children to the supervisor of `dbus'. They go and come back with the connection,
%% after it.
bus_that_comes_back_is_found_again(Config) ->
    with_private_bus(Config, fun(Address, Stop, Start) ->
        {ok, Above} = supervisor:start_link(?MODULE, {reconnect, Address}),
        [{bus, Sup, _, _}] = supervisor:which_children(Above),
        {ok, Ref} = dbus:watch(waiting),
        First = next_connection(Ref),
        ?assertEqual({First, dbus:get_proxy(waiting)}, instance(waiting)),
        {registered_name, ConnName} = process_info(First, registered_name),
        Added = [added_first, added_second],
        lists:foreach(
            fun(Id) ->
                Start1 = {?MODULE, start_dependent, [self(), Id, ConnName]},
                {ok, _} = supervisor:start_child(Sup, #{id => Id, start => Start1})
            end,
            Added
        ),
        ?assertEqual([{Id, First} || Id <- Added], next_dependents(Added)),
        ?assertEqual({ok, primary_owner}, request_own_name(waiting)),

        Monitor = monitor(process, First),
        Stop(),
        receive
            {'DOWN', Monitor, process, First, _} -> ok
        end,
        %% The supervisor's own restart, which starts nothing.
        ?assertEqual([{Id, undefined} || Id <- Added], next_dependents(Added)),
        ?assertEqual({undefined, undefined}, instance(waiting)),
        {error, {already_started, Sup}} = dbus:start_link(Address, [{name, waiting}]),

        Start(),
        Second = next_connection(Ref),
        ?assertNotEqual(First, Second),
        ?assertEqual([{Id, Second} || Id <- Added], next_dependents(Added)),
        ?assertEqual({Second, dbus:get_proxy(waiting)}, instance(waiting)),
        ?assertEqual({ok, primary_owner}, request_own_name(waiting)),
        ?assertMatch([{bus, Sup, _, _}], supervisor:which_children(Above)),
        ok = gen_server:stop(Above)
    end).

%% The bus is there, and the connection does not last. More losses than the supervisor of `dbus'
%% allows without the option, and one is that of the proxy of the bus alone: the bus takes one
%% `Hello' for each connection, so there is a new one.
connection_lost_again_and_again_is_made_again(_Config) ->
    {ok, Above} = supervisor:start_link(
        ?MODULE, {reconnect, iolist_to_binary(os:getenv(?SESSION_VAR))}
    ),
    {ok, Ref} = dbus:watch(waiting),
    Conns = lists:map(
        fun(Lost) ->
            Conn = next_connection(Ref),
            Pid =
                case Lost of
                    connection -> Conn;
                    proxy -> dbus:get_proxy(waiting)
                end,
            [killed] = kill_and_wait(Pid, [Pid]),
            Conn
        end,
        [connection, proxy, connection, connection]
    ),
    Last = next_connection(Ref),
    ?assertEqual(5, length(lists:usort([Last | Conns]))),
    ?assertMatch(<<":", _/binary>>, unique_name(waiting)),
    ?assertEqual(Last, dbus:get_conn(waiting)),
    ok = gen_server:stop(Above).

%% Nothing holds the supervisor while the bus is away, and who watches is told.
waiting_for_a_bus_can_be_stopped(Config) ->
    with_private_bus(Config, fun(Address, Stop, _Start) ->
        {ok, _} = dbus:start_link(Address, [{name, waiting}, {reconnect, true}]),
        {ok, Ref} = dbus:watch(waiting),
        Conn = next_connection(Ref),
        Monitor = monitor(process, Conn),
        Stop(),
        receive
            {'DOWN', Monitor, process, Conn, _} -> ok
        end,
        ok = dbus:stop(waiting),
        receive
            {'DOWN', Ref, process, _, _} -> ok
        end,
        ?assertEqual({error, no_reconnect}, dbus:watch(waiting))
    end).

first_connection_is_not_waited_for(_Config) ->
    Nowhere = <<"unix:path=/nonexistent/erlang-dbus.sock">>,
    Trap = process_flag(trap_exit, true),
    Start = fun(Reconnect) ->
        {error, {shutdown, {failed_to_start_child, dbus_connection, Reason}}} =
            dbus:start_link(Nowhere, [{name, waiting}, {reconnect, Reconnect}]),
        Reason
    end,
    ?assertEqual(Start(false), Start(true)),
    process_flag(trap_exit, Trap),
    {ok, _} = dbus:start_link(session, [{name, waiting}, {reconnect, false}]),
    ?assertEqual({error, no_reconnect}, dbus:watch(waiting)),
    ok = dbus:stop(waiting).

next_connection(Ref) ->
    receive
        {dbus_up, Ref, Conn} -> Conn
    end.

%% It is called in the supervisor.
start_dependent(Test, Id, ConnName) ->
    Conn = whereis(ConnName),
    Test ! {dependent, {Id, Conn}},
    case Conn of
        undefined ->
            ignore;
        _ ->
            {ok, spawn_link(fun() -> receive
                after infinity -> ok
                end end)}
    end.

%% As many as there are, in the order they were started.
next_dependents(Added) ->
    [
        receive
            {dependent, Start} -> Start
        end
     || _ <- Added
    ].

%% A bus of the case's own, that it can stop, and start again at the same address. The path of a
%% socket has 107 bytes at most, which the directory of a case may have already.
with_private_bus(Config, Fun) ->
    Exe = os:find_executable("dbus-daemon"),
    case Exe of
        false ->
            {skip, "dbus-daemon not found in PATH"};
        _ ->
            Socket = "/tmp/erlang-dbus-" ++ os:getpid() ++ ".sock",
            File = filename:join(?config(priv_dir, Config), "private-bus.conf"),
            ok = file:write_file(File, private_bus_config(Socket)),
            Start = fun() -> put(private_bus, start_daemon(Exe, File)) end,
            Stop = fun() -> stop_daemon(erase(private_bus)) end,
            Start(),
            try
                Fun(iolist_to_binary(["unix:path=", Socket]), Stop, Start),
                ok
            after
                Stop(),
                file:delete(Socket)
            end
    end.

%% It listens once it has printed its address.
start_daemon(Exe, File) ->
    Port = open_port({spawn_executable, Exe}, [
        {args, ["--config-file=" ++ File, "--print-address", "--nofork"]},
        binary,
        exit_status,
        stderr_to_stdout,
        {line, 4096}
    ]),
    {os_pid, OsPid} = erlang:port_info(Port, os_pid),
    receive
        {Port, {data, {eol, <<"unix:", _/binary>>}}} -> {Port, OsPid}
    end.

stop_daemon(undefined) ->
    ok;
stop_daemon({Port, OsPid}) ->
    _ = os:cmd("kill " ++ integer_to_list(OsPid)),
    receive
        {Port, {exit_status, _}} -> ok
    end.

private_bus_config(Socket) ->
    [
        "<!DOCTYPE busconfig PUBLIC \"-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN\"\n",
        " \"http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd\">\n",
        "<busconfig><type>session</type><listen>unix:path=",
        Socket,
        "</listen><apparmor mode=\"disabled\"/><policy context=\"default\">",
        "<allow send_destination=\"*\" eavesdrop=\"true\"/><allow eavesdrop=\"true\"/>",
        "<allow own=\"*\"/></policy></busconfig>\n"
    ].

%% The supervisor of `dbus' allows one restart in 5 seconds. A bus proxy that
%% stopped by itself with its connection could be counted as a second one, and the
%% bus be lost for good, if the supervisor heard of it first. That order is the
%% VM's, and no test provokes the bad one: what is looked at is that the proxy
%% waits for its supervisor, and is stopped by it, whose reason is `shutdown'. The
%% supervisor is suspended meanwhile, or it would always be the first.
%%
%% A hundred times, each on a supervisor of its own.
one_lost_connection_is_one_restart(_Config) ->
    Trap = process_flag(trap_exit, true),
    lists:foreach(fun(_) -> lose_the_connection_once() end, lists:seq(1, 100)),
    process_flag(trap_exit, Trap),
    ok.

lose_the_connection_once() ->
    {ok, Sup} = dbus:start_link(session),
    Conn = dbus:get_conn(session),
    Bus = dbus:get_proxy(session),
    Ref = monitor(process, Bus),
    ok = sys:suspend(Sup),
    [killed] = kill_and_wait(Conn, [Conn]),
    ?assertEqual(Conn, dbus_proxy:get_conn(Bus)),
    ok = sys:resume(Sup),
    receive
        {'DOWN', Ref, process, Bus, Reason} -> ?assertEqual(shutdown, Reason)
    end,
    %% The bus proxy has ended, so the supervisor is already at it: this waits
    %% for what it does.
    Conn1 = dbus:get_conn(session),
    Bus1 = dbus:get_proxy(session),
    ?assert(is_process_alive(Sup)),
    ?assert(is_pid(Conn1) andalso Conn1 =/= Conn),
    ?assert(is_pid(Bus1) andalso Bus1 =/= Bus),
    ok = dbus:stop(session),
    receive
        {'EXIT', Sup, _} -> ok
    end.

%% A service is found again under its name, at its path, after its connection is
%% lost, and nobody but its supervisor did anything. The caller is on a
%% connection of its own, the session's under its address, and hears from the
%% bus when the name has an owner again.
supervised_service_comes_back(_Config) ->
    Caller = iolist_to_binary(os:getenv(?SESSION_VAR)),
    Name = bus_name(service),
    Path = <<"/org/erlang/dbus/ClientTest">>,
    Ping = dbus_method_call:build(<<"Ping">>, Path, [], [{destination, Name}]),
    {ok, _} = dbus:start_link(Caller),
    {ok, _} = dbus:start_link(session),
    Conn = dbus:get_conn(Caller),
    ok = dbus_connection:subscribe(Conn),
    ok = dbus_bus:add_match(dbus:get_proxy(Caller), [
        {type, signal}, {member, <<"NameOwnerChanged">>}, {arg, {0, Name}}
    ]),
    {ok, Sup} = supervisor:start_link(?MODULE, {session, Path, Name}),
    try
        ok = wait_for_an_owner(Conn, Name),
        {ok, First} = dbus_rpc:call(Conn, Ping, ?CALL_TIMEOUT),
        Lost = dbus:get_conn(session),
        [killed] = kill_and_wait(Lost, [Lost]),
        ok = wait_for_an_owner(Conn, Name),
        {ok, Second} = dbus_rpc:call(Conn, Ping, ?CALL_TIMEOUT),
        ?assertNotEqual(First, Second)
    after
        ok = gen_server:stop(Sup),
        ok = dbus:stop(session),
        ok = dbus:stop(Caller)
    end.

%% The address of the bus comes after one that this library cannot connect to: a transport of
%% the future, one of the specification that it does not have, and a key that it does not know.
unknown_addresses_leave_the_next_one(_Config) ->
    Bus = iolist_to_binary(os:getenv(?SESSION_VAR)),
    lists:foreach(
        fun(First) ->
            connects(<<First/binary, ";", Bus/binary>>)
        end,
        [<<"vsock:cid=3">>, <<"unixexec:path=/bin/false,argv7=a">>, <<"unix:path=/x,a-new-key=1">>]
    ).

%% It is there, and cannot be used. The one that stalls is left after the time that an
%% application gives it, 5 seconds: the server fails if it has to wait much longer.
unusable_server_leaves_the_next_address(_Config) ->
    Bus = iolist_to_binary(os:getenv(?SESSION_VAR)),
    Asked = {expect, <<"AUTH">>},
    [
        dbus_auth_server:with_server(Script, fun(#dbus_address{options = [{path, Path}]}) ->
            connects(<<"unix:path=", (dbus_address:escape(Path))/binary, ";", Bus/binary>>)
        end)
     || Script <- [
            [Asked, {send, <<"REJECTED">>}, closed],
            [Asked, close],
            [Asked, closed]
        ]
    ].

%% As the documentation of `dbus:start_link/2' has it.
no_bus_gives_the_reason(_Config) ->
    process_flag(trap_exit, true),
    {error, {shutdown, {failed_to_start_child, dbus_connection, Error}}} =
        dbus:start_link(<<"unix:path=/nonexistent/bus;vsock:cid=3">>),
    ?assertMatch(
        {connect_failed, [
            {#dbus_address{scheme = <<"unix">>}, enoent},
            {#dbus_address{scheme = <<"vsock">>}, {invalid_transport, _}}
        ]},
        Error
    ).

%% No restart is allowed.
init({reconnect, Address}) ->
    Bus = #{
        id => bus,
        type => supervisor,
        start => {dbus, start_link, [Address, [{name, waiting}, {reconnect, true}]]}
    },
    {ok, {#{intensity => 0}, [Bus]}};
init({application, App}) ->
    Bus = #{
        id => bus,
        type => supervisor,
        start => {dbus, start_link, [session, [{name, App}]]}
    },
    {ok, {#{}, [Bus]}};
init({Bus, Path, Name}) ->
    Service = #{
        id => service,
        start => {dbus_proxy_object, start_link, [Bus, Path, Name]}
    },
    {ok, {#{intensity => 5, period => 5}, [Service]}}.

%% Any client of a bus may send a reply to a call that was never made, and gives it the
%% serial that it likes: here that of the next call of this process, which subscribed to
%% its connection. The call gets the answer of the one it was made to, all the same.
reply_to_no_call_is_not_the_answer_to_the_next_one(_Config) ->
    {ok, Address} = session_bus_address(),
    {Caller, CallerBus} = subscribed_connection(Address),
    {Stranger, StrangerBus} = subscribed_connection(Address),
    try
        CallerName = dbus_bus:unique_name(CallerBus),
        %% Neither connection sent it.
        NoCall = dbus_message:set_serial(4242, dbus_method_call:build(<<"M">>, <<"/a">>)),
        Return = dbus_method_return:build(NoCall, [string], [<<"not the answer">>]),
        Error = dbus_error:build(NoCall, <<"org.example.NotTheAnswer">>, <<"nor this">>),
        lists:foreach(
            fun(Reply) ->
                Serial = same_next_serial(Caller, Stranger),
                ?assertEqual({ok, Serial}, dbus_connection:send(Stranger, for(CallerName, Reply))),
                %% From the same connection, so behind the reply: that one has come.
                {ok, _} = dbus_connection:send(Stranger, for(CallerName, filler(<<"Mark">>))),
                ok = receive_mark(Caller),
                ?assertEqual({ok, CallerName}, dbus_rpc:call(Caller, get_owner(CallerName)))
            end,
            [Return, Error]
        )
    after
        lists:foreach(fun dbus_proxy:stop/1, [CallerBus, StrangerBus]),
        lists:foreach(fun dbus_connection:stop/1, [Caller, Stranger])
    end.

%% While a call waits, a third client sends the caller a reply to it, then an error: it has
%% the serial, and answers first. The call goes on waiting for the one it was made to.
call_is_answered_by_the_one_it_was_made_to(_Config) ->
    {ok, Address} = session_bus_address(),
    {Caller, CallerBus} = subscribed_connection(Address),
    {Called, CalledBus} = subscribed_connection(Address),
    {Stranger, StrangerBus} = subscribed_connection(Address),
    try
        CallerName = dbus_bus:unique_name(CallerBus),
        ok = dbus_connection:export(Called, <<"/a">>),
        {ok, Serial} = dbus_connection:send(Caller, frob(dbus_bus:unique_name(CalledBus))),
        Call = receive_call(Called),
        Forged = [
            dbus_method_return:build(Call, [string], [<<"not the answer">>]),
            dbus_error:build(Call, <<"org.example.NotTheAnswer">>, <<"nor this">>)
        ],
        [{ok, _} = dbus_connection:send(Stranger, Reply) || Reply <- Forged],
        {ok, _} = dbus_connection:send(Stranger, for(CallerName, filler(<<"Mark">>))),
        ok = receive_mark(Caller),
        Answer = dbus_method_return:build(Call, [string], [<<"the answer">>]),
        ok = dbus_connection:reply(Called, Call, Answer),
        ?assertEqual({method_return, <<"the answer">>}, receive_reply(Caller, Serial))
    after
        lists:foreach(fun dbus_proxy:stop/1, [CallerBus, CalledBus, StrangerBus]),
        lists:foreach(fun dbus_connection:stop/1, [Caller, Called, Stranger])
    end.

%% The two that answer a call and do not have the name that it was made to: the bus, for a
%% name that nobody has, unique or not, and the owner of a well-known name, whose reply
%% has its unique one.
bus_and_the_owner_of_a_name_answer(_Config) ->
    {ok, Address} = session_bus_address(),
    {Caller, CallerBus} = subscribed_connection(Address),
    {Called, CalledBus} = subscribed_connection(Address),
    try
        Name = <<"org.erlang.dbus.ClientTest.Owned">>,
        ok = dbus_connection:export(Called, <<"/a">>),
        {ok, primary_owner} = dbus_bus:request_name(CalledBus, Name),
        {ok, Serial} = dbus_connection:send(Caller, frob(Name)),
        Call = receive_call(Called),
        Answer = dbus_method_return:build(Call, [string], [<<"the answer">>]),
        ok = dbus_connection:reply(Called, Call, Answer),
        ?assertEqual({method_return, <<"the answer">>}, receive_reply(Caller, Serial)),
        [
            ?assertMatch(
                {error, {<<"org.freedesktop.DBus.Error.", _/binary>>, _}},
                dbus_rpc:call(Caller, frob(Nobody))
            )
         || Nobody <- [<<":1.999999">>, <<"org.erlang.dbus.ClientTest.Nobody">>]
        ]
    after
        lists:foreach(fun dbus_proxy:stop/1, [CallerBus, CalledBus]),
        lists:foreach(fun dbus_connection:stop/1, [Caller, Called])
    end.

%%%
%%% Helpers
%%%

frob(Destination) ->
    dbus_method_call:build(<<"Frob">>, <<"/a">>, [], [
        {interface, <<"org.example.I">>},
        {destination, Destination}
    ]).

receive_call(Conn) ->
    receive
        {dbus, Conn, method_call, _Serial, Call} -> Call
    after ?CALL_TIMEOUT ->
        ct:fail(no_call)
    end.

%% The first reply that the call of this serial gets.
receive_reply(Conn, Serial) ->
    receive
        {dbus, Conn, Type, Serial, Reply} when Type =:= method_return; Type =:= error ->
            {Type, dbus_message:get_body(Reply)}
    after ?CALL_TIMEOUT ->
        ct:fail(no_reply)
    end.

subscribed_connection(Address) ->
    {ok, Conn} = dbus_connection:start_link(Address),
    ok = dbus_connection:subscribe(Conn),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    {Conn, Bus}.

%% Has each connection send signals, until the next message of both has the serial that
%% is returned.
same_next_serial(A, B) ->
    same_next_serial(A, send_filler(A), B, send_filler(B)).

same_next_serial(_A, Serial, _B, Serial) ->
    Serial + 1;
same_next_serial(A, SerialA, B, SerialB) when SerialA < SerialB ->
    same_next_serial(A, send_filler(A), B, SerialB);
same_next_serial(A, SerialA, B, _SerialB) ->
    same_next_serial(A, SerialA, B, send_filler(B)).

%% No rule matches it: nobody gets it.
send_filler(Conn) ->
    {ok, Serial} = dbus_connection:send(Conn, filler(<<"Filler">>)),
    Serial.

filler(Member) ->
    dbus_signal:build(<<"/a">>, <<"org.example.I">>, Member, {[], []}).

for(Name, #dbus_message{header = #dbus_header{fields = Fields} = Header} = Message) ->
    Destination = {?FIELD_DESTINATION, #dbus_variant{type = string, value = Name}},
    Message#dbus_message{header = Header#dbus_header{fields = [Destination | Fields]}}.

receive_mark(Conn) ->
    receive
        {dbus, Conn, signal, _Serial, Signal} ->
            case dbus_message:find_field(?FIELD_MEMBER, Signal) of
                <<"Mark">> -> ok;
                _ -> receive_mark(Conn)
            end
    after ?CALL_TIMEOUT ->
        ct:fail(no_mark)
    end.

get_owner(Name) ->
    dbus_method_call:build(<<"GetNameOwner">>, <<"/org/freedesktop/DBus">>, {[string], [Name]}, [
        {interface, <<"org.freedesktop.DBus">>},
        {destination, <<"org.freedesktop.DBus">>}
    ]).

%% The reasons `Pids' ended with, once `Pid' is killed.
kill_and_wait(Pid, Pids) ->
    Refs = [monitor(process, P) || P <- Pids],
    exit(Pid, kill),
    [
        receive
            {'DOWN', Ref, process, _, Reason} -> Reason
        end
     || Ref <- Refs
    ].

%% `NameOwnerChanged' has the name, its old owner and its new one, which is empty
%% when the name is given up.
wait_for_an_owner(Conn, Name) ->
    receive
        {dbus, Conn, signal, _Serial, Signal} ->
            case dbus_message:get_args(Signal) of
                [Name, _Old, <<":", _/binary>>] -> ok;
                _ -> wait_for_an_owner(Conn, Name)
            end
    end.

%% The bus answers `Hello' on it, so it is not the server of a case.
connects(Address) ->
    {ok, _} = dbus:start_link(Address),
    try
        ?assertMatch(<<":", _/binary>>, dbus_bus:unique_name(dbus:get_proxy(Address)))
    after
        ok = dbus:stop(Address)
    end.

%% The supervisor is linked to the case's process, so a case that fails takes
%% it down; one that passes stops it, and with it gives the name back.
through(Bus) ->
    {ok, _Sup} = dbus:start_link(Bus),
    try
        Proxy = dbus:get_proxy(Bus),
        Conn = dbus:get_conn(Bus),
        ?assert(is_pid(Proxy)),
        ?assert(is_pid(Conn)),
        Name = bus_name(Bus),
        ?assertEqual({ok, primary_owner}, dbus_bus:request_name(Proxy, Name)),
        ?assertEqual({ok, true}, dbus_rpc:call(Conn, name_has_owner(Name), ?CALL_TIMEOUT))
    after
        ok = dbus:stop(Bus)
    end.

name_has_owner(Name) ->
    dbus_method_call:build(
        <<"NameHasOwner">>,
        <<"/org/freedesktop/DBus">>,
        {[string], [Name]},
        [
            {interface, <<"org.freedesktop.DBus">>},
            {destination, <<"org.freedesktop.DBus">>}
        ]
    ).

%% Unique to the case and to this run. The elements of a bus name take the
%% characters of an Erlang function name, and may not start with a digit.
bus_name(Bus) ->
    iolist_to_binary([
        <<"org.erlang.dbus.test.p">>, os:getpid(), <<".client.">>, atom_to_binary(Bus)
    ]).

%% The environment is the VM's, not the case's: what was there is put back,
%% whatever the case did.
with_env(Name, Value, Fun) ->
    Was = os:getenv(Name),
    true = os:putenv(Name, Value),
    try
        Fun()
    after
        case Was of
            false -> os:unsetenv(Name);
            _ -> os:putenv(Name, Was)
        end
    end.

%%%
%%% Buses
%%%

session_bus_address() ->
    case os:getenv(?SESSION_VAR) of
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
