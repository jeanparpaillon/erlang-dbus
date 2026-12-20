#!/usr/bin/env escript
%% Fails when `docs/public-api.md' and the modules it names do not have the same functions, and
%% when a page of HexDocs would show something without a documentation: `make docs-check', after
%% ex_doc has compiled the modules. What it reads is what the compiler wrote for ex_doc.

-define(PAGE, "docs/public-api.md").
%% Where `rebar3 ex_doc' compiles: it has a profile of its own. What is in `_build/default' may be
%% older, or not be there.
-define(EBIN, "_build/docs/lib/dbus/ebin").

main([]) ->
    ok = file:set_cwd(filename:join(filename:dirname(escript:script_name()), "..")),
    true = code:add_patha(?EBIN),
    {ok, Page} = file:read_file(?PAGE),
    case [Row || Line <- binary:split(Page, <<"\n">>, [global]), {_, _, _} = Row <- [row(Line)]] of
        [] ->
            fail(["no module is found in " ?PAGE]);
        Rows ->
            case lists:append([check(Row) || Row <- Rows]) of
                [] ->
                    Public = lists:append([Functions || {_, Functions, _} <- Rows]),
                    io:format("~b functions are public, and all that is shown is documented.~n", [
                        length(Public)
                    ]);
                Problems ->
                    fail(Problems)
            end
    end.

%% A row of the table of the modules: the module, what it is for, its public functions, and its
%% internal ones.
row(<<"| `dbus", _/binary>> = Line) ->
    case binary:split(Line, <<"|">>, [global]) of
        [<<>>, Module, _For, Public, Internal, <<>>] ->
            [[Name]] = names(Module, "`(dbus[a-z0-9_]*)`"),
            {binary_to_atom(Name), functions(Public), functions(Internal)};
        _ ->
            none
    end;
row(_Line) ->
    none.

functions(Cell) ->
    [
        {binary_to_atom(Name), binary_to_integer(Arity)}
     || [Name, Arity] <- names(Cell, "`([a-z0-9_]+)/([0-9]+)`")
    ].

names(Cell, Pattern) ->
    case re:run(Cell, Pattern, [global, {capture, all_but_first, binary}]) of
        {match, Names} -> Names;
        nomatch -> []
    end.

check({Module, Public, Internal}) ->
    {module, Module} = code:ensure_loaded(Module),
    {ModuleDoc, Entries} = docs(Module),
    %% The last one is in a module that has callbacks.
    Compiler = [{module_info, 0}, {module_info, 1}, {behaviour_info, 1}],
    Exported = Module:module_info(exports) -- Compiler,
    Callbacks = lists:append([callbacks(B) || {behaviour, Bs} <- attributes(Module), B <- Bs]),
    Shown = [{F, A} || {{function, F, A}, Doc} <- Entries, Doc =/= hidden],
    Function = fun(FA) -> name(Module, FA) end,
    lists:append([
        [[atom_to_list(Module), " has no documentation"] || not is_text(ModuleDoc)],
        [
            [Function(FA), " is in " ?PAGE ", and does not exist"]
         || FA <- (Public ++ Internal) -- Exported
        ],
        [
            [Function(FA), " is exported, and " ?PAGE " does not name it"]
         || FA <- ((Exported -- Public) -- Internal) -- Callbacks
        ],
        %% What has no documentation is shown all the same: only `-doc false' hides it.
        [
            [Function(FA), " is internal, and is shown: it has no `-doc false'"]
         || FA <- Shown -- Public, lists:member(FA, Internal ++ Callbacks)
        ],
        [
            [Function(FA), " is public, and has `-doc false'"]
         || FA <- Public, lists:member(FA, Exported -- Shown)
        ],
        [
            [atom_to_list(Kind), " ", Function({N, A}), " has no documentation"]
         || {{Kind, N, A}, Doc} <- Entries,
            Doc =/= hidden,
            not is_text(Doc),
            Kind =/= function orelse lists:member({N, A}, Public)
        ],
        %% The compiler would warn of it in the modules of the users, for a type of `dbus.hrl'.
        [
            [atom_to_list(Kind), " ", Function({N, A}), " is hidden"]
         || {{Kind, N, A}, hidden} <- Entries, Kind =/= function
        ]
    ]).

attributes(Module) ->
    Module:module_info(attributes).

callbacks(Behaviour) ->
    Behaviour:behaviour_info(callbacks).

docs(Module) ->
    {ok, {docs_v1, _, _, _, ModuleDoc, _, Entries}} = code:get_doc(Module),
    {ModuleDoc, [{Id, Doc} || {Id, _, _, Doc, _} <- Entries]}.

is_text(#{<<"en">> := Text}) -> string:trim(Text) =/= <<>>;
is_text(_) -> false.

name(Module, {Name, Arity}) ->
    io_lib:format("~s:~s/~b", [Module, Name, Arity]).

fail(Lines) ->
    [io:format(standard_error, "~ts~n", [Line]) || Line <- Lines],
    halt(1).
