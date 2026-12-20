#!/usr/bin/env escript
%% Fails when a block of Erlang of the README, of the guide or of the page on upgrading is not in the
%% example, line for line: `make docs-check'.
%%
%% The suite of the example runs that code, and nothing runs these pages. A block is looked for in all
%% the sources of the example, so that neither they nor the pages need a mark. Its indentation as a
%% whole does not count: what is quoted may be inside of a function.
%%
%% The code of 0.8, which the page on upgrading shows beside that of now, is in blocks of `erl' and not
%% of `erlang': they are coloured the same, and are not looked at here.

-define(PAGES, ["README.md", "guides/guide.md", "guides/upgrading.md"]).
-define(SOURCES, ["examples/checksum/rebar.config", "examples/checksum/apps/*/src/*.erl"]).

main([]) ->
    ok = file:set_cwd(filename:join(filename:dirname(escript:script_name()), "..")),
    Sources = [{File, lines(File)} || Files <- ?SOURCES, File <- filelib:wildcard(Files)],
    Blocks = [Block || Page <- ?PAGES, Block <- blocks(Page, lists:enumerate(lines(Page)))],
    case {Blocks, lists:append([check(Block, Sources) || Block <- Blocks])} of
        {[], _} ->
            fail([["no block of Erlang is found in ", lists:join(", ", ?PAGES)]]);
        {_, []} ->
            io:format(
                "The ~b blocks of Erlang of the README and the guides are in the example.~n", [
                    length(Blocks)
                ]
            );
        {_, Problems} ->
            fail(Problems)
    end.

lines(File) ->
    {ok, Text} = file:read_file(File),
    [string:trim(Line, trailing) || Line <- binary:split(Text, <<"\n">>, [global])].

%% Each block, with its page and the number of its first line.
blocks(Page, Lines) ->
    case lists:dropwhile(fun({_, Line}) -> string:trim(Line) =/= <<"```erlang">> end, Lines) of
        [] ->
            [];
        [{Fence, _} | After] ->
            case lists:splitwith(fun({_, Line}) -> string:trim(Line) =/= <<"```">> end, After) of
                {[_ | _] = Block, [_End | Rest]} ->
                    [{Page, Fence + 1, [Line || {_, Line} <- Block]} | blocks(Page, Rest)];
                _ ->
                    fail([
                        io_lib:format("~s:~b: a block that is empty, or has no end", [Page, Fence])
                    ])
            end
    end.

%% A block that is not found is most often that of a function which was changed in the example. So it
%% is compared with what is the most like it there, and who changed it is told of the first line that
%% differs.
check({Page, At, Block}, Sources) ->
    {Same, File, From} = lists:max([
        {same(relative(Block), relative(lists:nthtail(N, Lines))), File, N + 1}
     || {File, Lines} <- Sources, N <- lists:seq(0, length(Lines) - 1)
    ]),
    case Same =:= length(Block) of
        true ->
            [];
        false when Same =:= 0 ->
            [
                io_lib:format("~s:~b: no source of the example has this line:", [Page, At]),
                hd(Block)
            ];
        false ->
            {File, Lines} = lists:keyfind(File, 1, Sources),
            [
                io_lib:format("~s:~b: this line of the page", [Page, At + Same]),
                lists:nth(Same + 1, Block),
                io_lib:format("is not that of the example, at ~s:~b", [File, From + Same]),
                %% There is none where the file ends before the block does.
                lists:sublist(Lines, From + Same, 1)
            ]
    end.

%% The lines with their indentation from that of the first one.
relative([First | _] = Lines) ->
    [{indentation(Line) - indentation(First), string:trim(Line)} || Line <- Lines].

indentation(Line) ->
    byte_size(Line) - byte_size(string:trim(Line, leading)).

same([{_, <<>>} | As], [{_, <<>>} | Bs]) -> 1 + same(As, Bs);
same([Line | As], [Line | Bs]) -> 1 + same(As, Bs);
same(_, _) -> 0.

fail(Lines) ->
    [io:format(standard_error, "~ts~n", [Line]) || Line <- Lines],
    halt(1).
