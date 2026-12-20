#!/usr/bin/env escript
%% Fails when a document that git tracks links to a file of this repository that is not there:
%% `make docs-check'.
%%
%% Two kinds of link are looked at: a relative one, and one to this repository on GitHub, on
%% `master', wherever it is written. Those to other sites are not followed: this would fail for a
%% site that is down. ex_doc looks at the pages of HexDocs alone, and at no link to GitHub.

-define(REPOSITORY, "https://github\\.com/jeanparpaillon/erlang-dbus/(?:blob|tree|raw)/master/").

main([]) ->
    ok = file:set_cwd(filename:join(filename:dirname(escript:script_name()), "..")),
    Links = lists:append([links(File) || File <- tracked()]),
    %% On GitHub, what is not in git is not there, whatever is on this disk.
    Exists = sets:from_list(lists:append([[File | parents(File)] || File <- tracked()])),
    case {Links, [Link || {_, _, _, Path} = Link <- Links, not sets:is_element(Path, Exists)]} of
        {[], _} ->
            fail(["no link is found in any document"]);
        {_, []} ->
            io:format("The ~b links to files of this repository lead to one.~n", [length(Links)]);
        {_, Dead} ->
            fail([
                io_lib:format("~ts:~b: ~ts leads to no file", [File, Line, Target])
             || {File, Line, Target, _} <- Dead
            ])
    end.

tracked() ->
    string:lexemes(os:cmd("git ls-files -z"), [0]).

parents(File) ->
    case filename:dirname(File) of
        "." -> ["."];
        Dir -> [Dir | parents(Dir)]
    end.

%% Each link, with its line and the path of the file that it leads to.
links(File) ->
    case file:read_file(File) of
        {ok, Text} ->
            Lines = lists:enumerate(binary:split(Text, <<"\n">>, [global])),
            [
                {File, Line, Target, Path}
             || {Line, Content} <- Lines,
                {Target, Path} <- on_github(Content) ++ relative(File, Content)
            ];
        %% `_checkouts/dbus' is a link to this directory.
        {error, eisdir} ->
            []
    end.

on_github(Line) ->
    [{Url, path(Path)} || [Url, Path] <- matches(Line, "(" ?REPOSITORY "([^\\s)>\"`'#,]+))")].

%% A link of Markdown, whose target has no scheme and is not a title of the same page.
relative(File, Line) ->
    case filename:extension(File) of
        ".md" ->
            [
                {Target, path(filename:join(filename:dirname(File), Target))}
             || [Target] <- matches(Line, "\\]\\((?![a-z]+:|#)([^\\s)#]+)[^)]*\\)")
            ];
        _ ->
            []
    end.

matches(Line, Pattern) ->
    case re:run(Line, Pattern, [global, {capture, all_but_first, list}]) of
        {match, Found} -> Found;
        nomatch -> []
    end.

%% Without its `..', as git names it.
path(Path) ->
    case lists:foldl(fun step/2, [], filename:split(Path)) of
        [] -> ".";
        Names -> filename:join(lists:reverse(Names))
    end.

step(".", Names) -> Names;
step("..", [Name | Names]) when Name =/= ".." -> Names;
step(Name, Names) -> [Name | Names].

fail(Lines) ->
    [io:format(standard_error, "~ts~n", [Line]) || Line <- Lines],
    halt(1).
