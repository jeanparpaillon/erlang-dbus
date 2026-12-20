-module(dbus_match).
-moduledoc """
Match rules, as the message bus takes them in `AddMatch` and `RemoveMatch`
(`docs/specifications.html`, "Match Rules").

A rule is a list of `t:dbus_match_rule/0` entries, every one of them a
restriction: a key left out is a wildcard, and the empty list matches
everything.

```erlang
[
    {type, signal},
    {interface, <<"org.freedesktop.DBus.Properties">>},
    {member, <<"PropertiesChanged">>},
    {path, <<"/org/mpris/MediaPlayer2">>}
]
```

A rule may also be given as a binary, which is sent as it is: the format is
the bus's to extend, and a key this module does not know yet should not need a
release to be usable.

This module only writes the rule. What is checked here is what the
specification states about its *form* -- the keys, the range of an argument
index, a key given twice, `path` together with `path_namespace`. Whether a
value is a valid bus name or object path, and anything a particular bus adds
on top, is the bus's to refuse: it answers
`org.freedesktop.DBus.Error.MatchRuleInvalid`.
""".
-include("dbus.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([to_binary/1]).

-export_type([rule/0, error/0]).

-doc """
A match rule: its restrictions, all of which a message has to fit, or the string that the bus takes,
already written.
""".
-type rule() :: [dbus_match_rule()] | binary().

-doc """
Why a rule cannot be written:

- `{bad_match_rule, Rule}`: it is neither a list nor a binary;
- `{bad_match_key, Entry}`: the entry is not a `t:dbus_match_rule/0`, or its value is not of the
  right type, or the index of its argument is over 63;
- `{duplicate_match_key, Key}`: the key is there twice;
- `path_and_path_namespace`: both are there, which the specification forbids.
""".
-type error() ::
    {bad_match_rule, term()}
    | {bad_match_key, term()}
    | {duplicate_match_key, binary()}
    | path_and_path_namespace.

%% "Only argument indexes from 0 to 63 should be accepted."
-define(MAX_ARG_INDEX, 63).

-doc """
The rule as the string the bus expects.

Entries keep the order they were given in. The bus does not care, but the same
rule then always yields the same string, which is what a caller comparing two
of them needs.
""".
-spec to_binary(rule()) -> {ok, binary()} | {error, error()}.
to_binary(Rule) when is_binary(Rule) ->
    {ok, Rule};
to_binary(Rule) when is_list(Rule) ->
    encode(Rule, []);
to_binary(Rule) ->
    {error, {bad_match_rule, Rule}}.

%%%
%%% Priv
%%%
encode([], Acc) ->
    Pairs = lists:reverse(Acc),
    case check(Pairs) of
        ok ->
            {ok, iolist_to_binary(lists:join($,, [[K, $=, quote(V)] || {K, V} <- Pairs]))};
        {error, _} = Err ->
            Err
    end;
encode([Entry | Rest], Acc) ->
    case pair(Entry) of
        {ok, Pair} -> encode(Rest, [Pair | Acc]);
        error -> {error, {bad_match_key, Entry}}
    end;
%% An improper list.
encode(Tail, _Acc) ->
    {error, {bad_match_key, Tail}}.

%% `invalid' is a message type and not one a rule can ask for: the
%% specification lists the four below and no other.
pair({type, Type}) when
    Type =:= signal; Type =:= method_call; Type =:= method_return; Type =:= error
->
    {ok, {<<"type">>, atom_to_binary(Type)}};
pair({sender, V}) when is_binary(V) ->
    {ok, {<<"sender">>, V}};
pair({interface, V}) when is_binary(V) ->
    {ok, {<<"interface">>, V}};
pair({member, V}) when is_binary(V) ->
    {ok, {<<"member">>, V}};
pair({path, V}) when is_binary(V) ->
    {ok, {<<"path">>, V}};
pair({path_namespace, V}) when is_binary(V) ->
    {ok, {<<"path_namespace">>, V}};
pair({destination, V}) when is_binary(V) ->
    {ok, {<<"destination">>, V}};
pair({arg, {N, V}}) when is_integer(N), N >= 0, N =< ?MAX_ARG_INDEX, is_binary(V) ->
    {ok, {<<"arg", (integer_to_binary(N))/binary>>, V}};
pair({arg_path, {N, V}}) when is_integer(N), N >= 0, N =< ?MAX_ARG_INDEX, is_binary(V) ->
    {ok, {<<"arg", (integer_to_binary(N))/binary, "path">>, V}};
pair({arg0_namespace, V}) when is_binary(V) ->
    {ok, {<<"arg0namespace">>, V}};
pair({eavesdrop, V}) when is_boolean(V) ->
    {ok, {<<"eavesdrop">>, atom_to_binary(V)}};
pair(_Entry) ->
    error.

%% A key given twice has no meaning to pick: the entries are ANDed, so two
%% different values match nothing and two equal ones say nothing more.
check(Pairs) ->
    Keys = [K || {K, _} <- Pairs],
    case Keys -- lists:uniq(Keys) of
        [Key | _] ->
            {error, {duplicate_match_key, Key}};
        [] ->
            case lists:member(<<"path">>, Keys) andalso lists:member(<<"path_namespace">>, Keys) of
                true -> {error, path_and_path_namespace};
                false -> ok
            end
    end.

%% "Within single quotes, a backslash represents itself, and an apostrophe ends
%% the quoted section. Outside single quotes, \' represents an apostrophe."
%% So every value is quoted -- which makes a comma, a backslash and an `='
%% ordinary characters -- and an apostrophe is written by leaving the quotes,
%% escaping it, and entering them again.
quote(Value) ->
    [$', binary:replace(Value, <<"'">>, <<"'\\''">>, [global]), $'].

%%%
%%% Tests
%%%
-ifdef(TEST).

%% The complete rule the specification gives as its example, byte for byte.
spec_example_test() ->
    Rule = [
        {type, signal},
        {sender, <<"org.freedesktop.DBus">>},
        {interface, <<"org.freedesktop.DBus">>},
        {member, <<"Foo">>},
        {path, <<"/bar/foo">>},
        {destination, <<":452345.34">>},
        {arg, {2, <<"bar">>}}
    ],
    ?assertEqual(
        {ok, <<
            "type='signal',sender='org.freedesktop.DBus',"
            "interface='org.freedesktop.DBus',member='Foo',path='/bar/foo',"
            "destination=':452345.34',arg2='bar'"
        >>},
        to_binary(Rule)
    ).

%% The specification's quoting figure, in the first of the two spellings it
%% prints: an apostrophe, a backslash, a comma and two backslashes.
spec_quoting_test() ->
    Rule = [
        {arg, {0, <<"'">>}},
        {arg, {1, <<"\\">>}},
        {arg, {2, <<",">>}},
        {arg, {3, <<"\\\\">>}}
    ],
    ?assertEqual(
        {ok, <<"arg0=''\\''',arg1='\\',arg2=',',arg3='\\\\'">>},
        to_binary(Rule)
    ).

every_key_test_() ->
    [
        ?_assertEqual({ok, Expected}, to_binary([Entry]))
     || {Entry, Expected} <- [
            {{type, method_call}, <<"type='method_call'">>},
            {{type, method_return}, <<"type='method_return'">>},
            {{type, error}, <<"type='error'">>},
            {{path_namespace, <<"/com/example/foo">>}, <<"path_namespace='/com/example/foo'">>},
            {{arg, {0, <<>>}}, <<"arg0=''">>},
            {{arg, {63, <<"x">>}}, <<"arg63='x'">>},
            {{arg_path, {0, <<"/aa/bb/">>}}, <<"arg0path='/aa/bb/'">>},
            {{arg_path, {63, <<"/">>}}, <<"arg63path='/'">>},
            {{arg0_namespace, <<"com.example.backend1">>}, <<
                "arg0namespace='com.example.backend1'"
            >>},
            {{eavesdrop, true}, <<"eavesdrop='true'">>},
            {{eavesdrop, false}, <<"eavesdrop='false'">>}
        ]
    ].

empty_rule_matches_everything_test() ->
    ?assertEqual({ok, <<>>}, to_binary([])).

binary_is_sent_as_it_is_test() ->
    ?assertEqual(
        {ok, <<"type='signal',future_key='x'">>}, to_binary(<<"type='signal',future_key='x'">>)
    ).

order_is_kept_test() ->
    ?assertEqual(
        {ok, <<"member='M',type='signal'">>},
        to_binary([{member, <<"M">>}, {type, signal}])
    ).

bad_key_test_() ->
    [
        ?_assertEqual({error, {bad_match_key, Entry}}, to_binary([{type, signal}, Entry]))
     || Entry <- [
            {type, invalid},
            {type, <<"signal">>},
            {member, 'NameOwnerChanged'},
            {member, "NameOwnerChanged"},
            {arg, {64, <<"x">>}},
            {arg, {-1, <<"x">>}},
            {arg_path, {64, <<"/">>}},
            {arg, <<"x">>},
            {eavesdrop, <<"true">>},
            {unknown, <<"x">>},
            member
        ]
    ].

bad_rule_test_() ->
    [
        ?_assertEqual({error, {bad_match_rule, signal}}, to_binary(signal)),
        ?_assertEqual(
            {error, {bad_match_key, {member, <<"M">>}}},
            to_binary([{type, signal} | {member, <<"M">>}])
        )
    ].

%% `arg0' and `arg0path' are different keys as far as the specification goes;
%% a bus that will not have both says so itself.
duplicate_key_test_() ->
    [
        ?_assertEqual(
            {error, {duplicate_match_key, <<"member">>}},
            to_binary([{member, <<"A">>}, {type, signal}, {member, <<"B">>}])
        ),
        ?_assertEqual(
            {error, {duplicate_match_key, <<"arg1">>}},
            to_binary([{arg, {1, <<"a">>}}, {arg, {1, <<"a">>}}])
        ),
        ?_assertMatch(
            {ok, _},
            to_binary([{arg, {0, <<"a">>}}, {arg, {1, <<"a">>}}, {arg_path, {2, <<"/">>}}])
        )
    ].

path_and_path_namespace_test() ->
    ?assertEqual(
        {error, path_and_path_namespace},
        to_binary([{path, <<"/a">>}, {path_namespace, <<"/a">>}])
    ).

-endif.
