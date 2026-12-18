-module(prop_dbus_export).
-moduledoc """
Which process a method call belongs to, and what is exported below a path.

`dbus_connection` routes a call from its object path and from what was
exported, and `docs/serving-objects.md`, "Routing a call", says how: the
process that exported exactly this path, else the owner of the longest subtree
that contains it, else nobody. A subtree contains its own path and the paths
below it, by whole elements: `/a/b` is not above `/a/bc`.

The oracle below is that paragraph, written over lists of elements. It is not
the connection's lookup turned around: the connection walks from the path up
to the root and takes the first subtree it meets, and the oracle takes every
subtree that is a prefix of the path and keeps the longest. Do not replace it
with a call into `dbus_connection`.

"What is exported below a path", in the same document, has its oracle too: it
splits every exported path into its elements and takes the one that follows
those of the path, where the connection compares the bytes of the two paths.

The paths are drawn from four element names, two of which share a prefix, and
are at most four elements deep, so that a path meets its own exports, their
parents, and names that only look alike, far more often than random strings
would.
""".

-include_lib("proper/include/proper.hrl").

-export([
    prop_route_picks_the_most_specific_export/0,
    prop_children_are_the_next_elements/0
]).

prop_route_picks_the_most_specific_export() ->
    ?FORALL(
        {Exports, Path},
        {exports(), path()},
        begin
            Expected = expected(Path, Exports),
            Actual = dbus_connection:exporter_of(Path, Exports),
            ?WHENFAIL(
                io:format("path ~ts~nexports ~p~nexpected ~p, got ~p~n", [
                    Path, Exports, Expected, Actual
                ]),
                collect(outcome(Path, Exports), Expected =:= Actual)
            )
        end
    ).

prop_children_are_the_next_elements() ->
    ?FORALL(
        {Exports, Path},
        {exports(), path()},
        begin
            Expected = expected_children(Path, Exports),
            Actual = dbus_connection:exported_below(Path, Exports),
            ?WHENFAIL(
                io:format("path ~ts~nexports ~p~nexpected ~p, got ~p~n", [
                    Path, Exports, Expected, Actual
                ]),
                collect({children, length(Expected)}, Expected =:= Actual)
            )
        end
    ).

%%%
%%% The oracles
%%%

expected(Path, Exports) ->
    case [Owner || {exact, Exported, Owner} <- Exports, Exported =:= Path] of
        [Owner] ->
            {ok, Owner};
        [] ->
            Containing = [
                {length(path_elements(Subtree)), Owner}
             || {subtree, Subtree, Owner} <- Exports,
                lists:prefix(path_elements(Subtree), path_elements(Path))
            ],
            case lists:sort(Containing) of
                [] -> error;
                Sorted -> {ok, element(2, lists:last(Sorted))}
            end
    end.

expected_children(Path, Exports) ->
    Above = path_elements(Path),
    lists:usort([
        lists:nth(length(Above) + 1, Elements)
     || {_Kind, Exported, _Owner} <- Exports,
        Elements <- [path_elements(Exported)],
        length(Elements) > length(Above),
        lists:prefix(Above, Elements)
    ]).

path_elements(<<"/">>) ->
    [];
path_elements(<<"/", Elements/binary>>) ->
    binary:split(Elements, <<"/">>, [global]).

%% Which of the three answers a run exercised, for `collect/2': a generator
%% that only ever missed would pass for the wrong reason.
outcome(Path, Exports) ->
    case expected(Path, Exports) of
        error ->
            nobody;
        {ok, Owner} ->
            case lists:keyfind(Owner, 3, Exports) of
                {exact, _, _} -> exact;
                {subtree, _, _} -> subtree
            end
    end.

%%%
%%% Generators
%%%

path() ->
    ?LET(
        Elements,
        resize(4, list(oneof([<<"a">>, <<"ab">>, <<"b">>, <<"c">>]))),
        case Elements of
            [] -> <<"/">>;
            _ -> iolist_to_binary([[$/, Element] || Element <- Elements])
        end
    ).

%% One owner per export, so that the answer names the export. A path is
%% exported at most once in each kind, as the connection allows.
exports() ->
    ?LET(
        Keys,
        list({oneof([exact, subtree]), path()}),
        [
            {Kind, Path, Owner}
         || {Owner, {Kind, Path}} <- lists:enumerate(lists:usort(Keys))
        ]
    ).
