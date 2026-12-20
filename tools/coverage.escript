#!/usr/bin/env escript
%% Fails when a function of `src/' is reached by no test, and names it: `make coverage-check',
%% after `make tests'. A percentage does not say it. One function is a tenth of a percent, and
%% the EUnit tests that are inside `src/' count as covered lines.

%% What `rebar3 eunit', `rebar3 proper' and `rebar3 ct' write with `--cover'. Without one of
%% them, what only those tests reach would be blamed on the code.
-define(DIR, "_build/test/cover").
-define(KINDS, ["eunit", "proper", "ct"]).

%% What no test can reach, and why. A line that is no longer true fails too.
exceptions() ->
    [
        {dbus_bus, [{handle_dbus_method_call, 2}],
            "asked for by the behaviour: this proxy exports no path"},
        {dbus_bus, [{handle_dbus_method_return, 2}, {handle_dbus_error, 2}],
            "asked for by the behaviour: the replies go to the process that calls"},
        {dbus_proxy, [{handle_cast, 2}], "asked for by gen_server: nothing casts to a proxy"},
        {dbus_fd, [{close, 1}, {dup, 1}], "replaced by the NIF when the module is loaded"}
    ].

main([]) ->
    ok = file:set_cwd(filename:join(filename:dirname(escript:script_name()), "..")),
    Files = [filename:join(?DIR, Kind ++ ".coverdata") || Kind <- ?KINDS],
    case [File || File <- Files, not filelib:is_regular(File)] of
        [] -> check(Files);
        Missing -> fail([["no ", File, ": run `make tests' first"] || File <- Missing])
    end.

check(Files) ->
    ok = import(Files),
    Modules = [list_to_atom(filename:basename(F, ".erl")) || F <- filelib:wildcard("src/*.erl")],
    Calls = lists:append([calls(Module) || Module <- Modules]),
    Functions = [MFA || {MFA, _} <- Calls],
    Unreached = [MFA || {MFA, 0} <- Calls],
    Excused = [{M, F, A} || {M, FAs, _Reason} <- exceptions(), {F, A} <- FAs],
    Problems =
        [[name(MFA), " is reached by no test"] || MFA <- Unreached -- Excused] ++
            [
                [name(MFA), " is reached: take it out of exceptions/0"]
             || MFA <- Excused -- Unreached, lists:member(MFA, Functions)
            ] ++
            [
                [name(MFA), " does not exist: take it out of exceptions/0"]
             || MFA <- Excused -- Functions
            ],
    case Problems of
        [] ->
            io:format("~b functions are reached by a test, and ~b are explained.~n", [
                length(Functions) - length(Unreached), length(Excused)
            ]);
        _ ->
            fail(Problems)
    end.

%% `cover' writes a paragraph for each module it analyses, where the process that started it
%% writes. That is nobody's to read here.
import(Files) ->
    {ok, Cover} = cover:start(),
    {ok, Null} = file:open("/dev/null", [write]),
    true = group_leader(Null, Cover),
    lists:foreach(fun(File) -> ok = cover:import(File) end, Files).

%% A module that was not measured has been added since the tests ran.
calls(Module) ->
    case cover:analyse(Module, calls, function) of
        {ok, Calls} ->
            %% EUnit adds `test/0' to each module, and rebar3 does not go through it.
            [Call || {{_, F, A}, _} = Call <- Calls, {F, A} =/= {test, 0}];
        {error, _} ->
            fail([[atom_to_list(Module), " was not measured: run `make tests' again"]])
    end.

name({M, F, A}) ->
    io_lib:format("~s:~s/~b", [M, F, A]).

fail(Lines) ->
    [io:format(standard_error, "~ts~n", [Line]) || Line <- Lines],
    halt(1).
