-module(dbus_usage_rules_SUITE).
-moduledoc """
The code of `usage-rules.md`, as a coding agent copies it.

The file ends with three modules: a supervisor, a service and its client. ex_doc
checks the names in the text around them (`make docs-check`), and reads no block of code.
Here they are taken out of the file, compiled, and run on a real bus.

The bus is `session`, and the name the one in the file: that is what it tells to
write. The `bus` group skips rather than fails without a `unix:` session bus. The
other cases need none.
""".

-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2
]).

-export([
    code_compiles_without_a_warning/1,
    code_calls_what_exists/1,
    client_gets_the_answer_of_the_service/1,
    service_refuses_what_it_does_not_have/1
]).

-define(MODULES, [greeter, greeter_client, greeter_sup]).
-define(NAME, <<"com.example.Greeter">>).
-define(PATH, <<"/com/example/Greeter">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        code_compiles_without_a_warning,
        code_calls_what_exists,
        {group, bus}
    ].

groups() ->
    [
        {bus, [], [
            client_gets_the_answer_of_the_service,
            service_refuses_what_it_does_not_have
        ]}
    ].

init_per_suite(Config) ->
    Config.

end_per_suite(_Config) ->
    lists:foreach(
        fun(Module) ->
            _ = code:purge(Module),
            _ = code:delete(Module)
        end,
        ?MODULES
    ).

init_per_group(bus, Config) ->
    case session_bus() of
        true -> Config;
        false -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end.

end_per_group(bus, _Config) ->
    ok.

%%%
%%% Cases
%%%

code_compiles_without_a_warning(Config) ->
    ?assertEqual(?MODULES, lists:sort([Module || {Module, _Beam} <- compile_rules(Config)])).

%% The compiler does not look at the functions of other modules, and the group
%% `bus' only sees those that it goes through.
code_calls_what_exists(Config) ->
    Beams = compile_rules(Config),
    lists:foreach(
        fun({Module, Beam}) ->
            {ok, {Module, [{imports, Calls}]}} = beam_lib:chunks(Beam, [imports]),
            ?assertEqual([], [Call || Call <- Calls, not is_exported(Call)], Module)
        end,
        Beams
    ).

client_gets_the_answer_of_the_service(Config) ->
    with_the_service(Config, fun() ->
        ?assertEqual({ok, <<"Hello, Ada">>}, greeter_client:hello(<<"Ada">>))
    end).

%% The file says to answer every call, and its service is the example of it.
service_refuses_what_it_does_not_have(Config) ->
    Ada = {[string], [<<"Ada">>]},
    with_the_service(Config, fun() ->
        ?assertEqual(?DBUS_ERROR_UNKNOWN_METHOD, refusal(<<"Goodbye">>, Ada, ?NAME)),
        ?assertEqual(
            ?DBUS_ERROR_UNKNOWN_INTERFACE, refusal(<<"Hello">>, Ada, <<"com.example.Other">>)
        ),
        ?assertEqual(
            <<"org.freedesktop.DBus.Error.InvalidArgs">>,
            refusal(<<"Hello">>, {[int32], [1]}, ?NAME)
        ),
        %% None of them stopped it.
        ?assertEqual({ok, <<"Hello, Ada">>}, greeter_client:hello(<<"Ada">>))
    end).

%%%
%%% Helpers
%%%

with_the_service(Config, Fun) ->
    lists:foreach(
        fun({Module, Beam}) ->
            {module, Module} = code:load_binary(Module, "usage-rules.md", Beam)
        end,
        compile_rules(Config)
    ),
    {ok, Sup} = greeter_sup:start_link(),
    try
        Fun()
    after
        ok = gen_server:stop(Sup)
    end.

refusal(Member, Args, Interface) ->
    Call = dbus_method_call:build(Member, ?PATH, Args, [
        {interface, Interface}, {destination, ?NAME}
    ]),
    {error, {Error, _Text}} = dbus_rpc:call(dbus:get_conn(session), Call),
    Error.

is_exported({Module, Function, Arity}) ->
    {module, Module} =:= code:ensure_loaded(Module) andalso
        lists:member({Function, Arity}, Module:module_info(exports)).

compile_rules(Config) ->
    [compile_block(Block, Config) || Block <- blocks()].

%% A block of the file is a whole module: one that is not does not compile.
compile_block(Block, Config) ->
    {match, [Name]} = re:run(Block, "^-module\\((\\w+)\\)", [{capture, all_but_first, list}]),
    File = filename:join(proplists:get_value(priv_dir, Config), Name ++ ".erl"),
    ok = file:write_file(File, Block),
    {ok, Module, Beam} = compile:file(File, [binary, report, warnings_as_errors]),
    {Module, Beam}.

%% rebar3 builds the application in `_build', where `src' is a link to that of the
%% repository: the file is beside it. Left to the system to resolve, `..' is the parent
%% of what the link leads to.
blocks() ->
    File = filename:join([code:lib_dir(dbus), "src", "..", "usage-rules.md"]),
    {ok, Rules} = file:read_file(File),
    {match, Blocks} = re:run(Rules, "^```erlang\\n(.*?)^```$", [
        global, multiline, dotall, {capture, all_but_first, binary}
    ]),
    lists:append(Blocks).

session_bus() ->
    case os:getenv("DBUS_SESSION_BUS_ADDRESS") of
        false ->
            false;
        Value ->
            {ok, Addresses} = dbus_address:parse(iolist_to_binary(Value)),
            lists:any(fun(#dbus_address{scheme = Scheme}) -> Scheme =:= <<"unix">> end, Addresses)
    end.
