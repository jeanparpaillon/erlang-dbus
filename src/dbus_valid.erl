-module(dbus_valid).
-moduledoc """
What the D-Bus specification calls valid: strings, paths, signatures, names, and the
fields of a header.

Each rule is written here once, for what is sent and for what is received. A predicate
takes any term, and is false for one that is not a binary.

What is only forbidden to *send* is not here: the path and the interface
`org.freedesktop.DBus.Local`, which `m:dbus_marshaller` refuses when it encodes a message.
""".

-include("dbus.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    string/1,
    object_path/1,
    signature/1,
    interface/1,
    member/1,
    bus_name/1,
    error_name/1,
    header/2,
    has_rule/1
]).

%% "There is a maximum name length of 255 which applies to bus names, interfaces, and
%% members" -- Valid Names. An object path has none.
-define(MAX_NAME_LENGTH, 255).

%% Every code that `field/1' has a rule for.
-define(KNOWN_FIELDS, [
    ?FIELD_PATH,
    ?FIELD_INTERFACE,
    ?FIELD_MEMBER,
    ?FIELD_ERROR_NAME,
    ?FIELD_REPLY_SERIAL,
    ?FIELD_DESTINATION,
    ?FIELD_SENDER,
    ?FIELD_SIGNATURE,
    ?FIELD_UNIX_FDS
]).

-type header_error() ::
    {bad_header_field, Code :: byte()}
    | {missing_header_field, Code :: byte()}.

%% A header field with the type of its value.
-type typed_field() :: {Code :: byte(), #dbus_variant{}}.

-export_type([header_error/0, typed_field/0]).

%%%
%%% Values
%%%

-doc """
"Valid UTF-8" and no "nul bytes" ("Summary of types").

The noncharacters of Unicode are allowed since 0.21 of the specification, and `m:unicode`
takes them.
""".
-spec string(term()) -> boolean().
string(Value) when is_binary(Value) ->
    is_binary(unicode:characters_to_binary(Value)) andalso
        binary:match(Value, <<0>>) =:= nomatch;
string(_Value) ->
    false.

-doc """
The rules of "Valid Object Paths". `/` alone is the root, and the only path that ends with
a slash.
""".
-spec object_path(term()) -> boolean().
object_path(<<"/">>) ->
    true;
object_path(<<"/", Rest/binary>>) ->
    path_elements(Rest, 0);
object_path(_Value) ->
    false.

%% `Length' is that of the element being read: none is empty.
path_elements(<<>>, Length) ->
    Length > 0;
path_elements(<<"/", Rest/binary>>, Length) ->
    Length > 0 andalso path_elements(Rest, 0);
path_elements(<<C, Rest/binary>>, Length) when
    C >= $a, C =< $z; C >= $A, C =< $Z; C >= $0, C =< $9; C =:= $_
->
    path_elements(Rest, Length + 1);
path_elements(_Other, _Length) ->
    false.

-doc """
The rules of "Valid Signatures": any number of complete types, none included.

A signature cut short is no signature.
""".
-spec signature(term()) -> boolean().
signature(Value) when is_binary(Value) ->
    case dbus_marshaller:unmarshal_signature(Value) of
        {ok, _Types} -> true;
        _Other -> false
    end;
signature(_Value) ->
    false.

%%%
%%% Names
%%%

-doc "\"Interface names\": at least two elements, and none begins with a digit.".
-spec interface(term()) -> boolean().
interface(Name) ->
    elements(Name, strict) >= 2.

-doc "\"Member names\": one element of an interface name, and so no period.".
-spec member(term()) -> boolean().
member(Name) ->
    elements(Name, strict) =:= 1.

-doc "\"Error names have the same restrictions as interface names.\"".
-spec error_name(term()) -> boolean().
error_name(Name) ->
    interface(Name).

-doc """
"Bus names", well-known or unique: at least two elements, which may have a hyphen.

Those of a unique name, which begins with a colon, may also begin with a digit.
""".
-spec bus_name(term()) -> boolean().
bus_name(<<":", Name/binary>> = Unique) when byte_size(Unique) =< ?MAX_NAME_LENGTH ->
    elements(Name, unique) >= 2;
bus_name(Name) ->
    elements(Name, well_known) >= 2.

%% How many elements the name has, and 0 when one of them is not valid.
elements(Name, Kind) when is_binary(Name), byte_size(Name) =< ?MAX_NAME_LENGTH ->
    elements(Name, Kind, start, 1);
elements(_Name, _Kind) ->
    0.

%% At the `start' of an element nothing has been read of it: a period there, or the end,
%% is that of an empty one.
elements(<<>>, _Kind, start, _Count) ->
    0;
elements(<<>>, _Kind, inside, Count) ->
    Count;
elements(<<".", Rest/binary>>, Kind, inside, Count) ->
    elements(Rest, Kind, start, Count + 1);
elements(<<C, Rest/binary>>, Kind, Where, Count) ->
    case name_char(C, Kind, Where) of
        true -> elements(Rest, Kind, inside, Count);
        false -> 0
    end.

name_char(C, _Kind, _Where) when C >= $a, C =< $z; C >= $A, C =< $Z; C =:= $_ -> true;
name_char(C, Kind, Where) when C >= $0, C =< $9 -> Where =:= inside orelse Kind =:= unique;
name_char($-, Kind, _Where) -> Kind =/= strict;
name_char(_C, _Kind, _Where) -> false.

%%%
%%% Header
%%%

-doc """
The fields of the header of a message of this type ("Header Fields").

Each is given with the type it is written with. A field whose code the specification does
not define passes, and so does a known one that the type of the message has no use for:
both "must be ignored". A known one has the type and the value that the table gives it,
and is there once.
""".
-spec header(Type :: byte(), [typed_field()]) -> ok | {error, header_error()}.
header(Type, Fields) ->
    case known_codes(Fields, []) of
        {ok, Codes} -> required_fields(required_codes(Type) -- Codes);
        {error, _} = Error -> Error
    end.

-doc """
Whether `header/2` has a rule for the fields of this code.

Once `header/2` has answered `ok`, the value of such a field is what the table gives it: there
is nothing left to check of it. The value of a field of any other code was not looked at.
""".
-spec has_rule(Code :: term()) -> boolean().
has_rule(Code) ->
    field(Code) =/= unknown.

required_fields([]) -> ok;
required_fields([Code | _]) -> {error, {missing_header_field, Code}}.

known_codes([], Codes) ->
    {ok, Codes};
known_codes([{Code, Variant} | Fields], Codes) ->
    case field(Code) of
        unknown ->
            known_codes(Fields, Codes);
        Rule ->
            case is_field(Rule, Variant) andalso not lists:member(Code, Codes) of
                true -> known_codes(Fields, [Code | Codes]);
                false -> {error, {bad_header_field, Code}}
            end
    end.

is_field({Type, IsValid, _RequiredIn}, #dbus_variant{type = Type, value = Value}) ->
    IsValid(Value);
is_field(_Rule, _Variant) ->
    false.

required_codes(Type) ->
    [Code || Code <- ?KNOWN_FIELDS, lists:member(Type, element(3, field(Code)))].

%% The table of "Header Fields": the type of the field, what its value has to be, and the
%% types of message that require it.
field(?FIELD_INVALID) ->
    not_allowed;
field(?FIELD_PATH) ->
    {object_path, fun object_path/1, [?TYPE_METHOD_CALL, ?TYPE_SIGNAL]};
field(?FIELD_INTERFACE) ->
    {string, fun interface/1, [?TYPE_SIGNAL]};
field(?FIELD_MEMBER) ->
    {string, fun member/1, [?TYPE_METHOD_CALL, ?TYPE_SIGNAL]};
field(?FIELD_ERROR_NAME) ->
    {string, fun error_name/1, [?TYPE_ERROR]};
field(?FIELD_REPLY_SERIAL) ->
    {uint32, fun serial/1, [?TYPE_ERROR, ?TYPE_METHOD_RETURN]};
field(?FIELD_DESTINATION) ->
    {string, fun bus_name/1, []};
%% The bus is a sender too, and its name is not a unique one.
field(?FIELD_SENDER) ->
    {string, fun bus_name/1, []};
field(?FIELD_SIGNATURE) ->
    {signature, fun signature/1, []};
field(?FIELD_UNIX_FDS) ->
    {uint32, fun uint32/1, []};
field(_Code) ->
    unknown.

%% Zero is the serial of no message ("Message Format"), so nothing replies to it.
serial(Value) ->
    uint32(Value) andalso Value > 0.

uint32(Value) ->
    is_integer(Value) andalso Value >= 0 andalso Value =< 16#FFFFFFFF.

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% The values are written from the specification. The properties of
%%% `prop_dbus_marshaller' hold the rest of the language, from generators that do not call
%%% this module.

name_of(Length) ->
    <<"a.", (binary:copy(<<"b">>, Length - 2))/binary>>.

length_of_a_name_test_() ->
    [
        ?_assertEqual({true, false}, {IsValid(Make(255)), IsValid(Make(256))})
     || {IsValid, Make} <- [
            {fun interface/1, fun name_of/1},
            {fun error_name/1, fun name_of/1},
            {fun bus_name/1, fun name_of/1},
            %% The colon counts.
            {fun bus_name/1, fun(Length) -> <<":", (name_of(Length - 1))/binary>> end},
            {fun member/1, fun(Length) -> binary:copy(<<"a">>, Length) end}
        ]
    ].

digit_at_the_start_of_an_element_test_() ->
    [
        ?_assert(bus_name(<<":1.42">>)),
        ?_assert(bus_name(<<":a.1b">>)),
        ?_assertNot(bus_name(<<"a.1b">>)),
        ?_assertNot(bus_name(<<"1a.b">>)),
        ?_assertNot(interface(<<"a.1b">>)),
        ?_assertNot(interface(<<"1a.b">>)),
        ?_assertNot(error_name(<<"a.1b">>)),
        ?_assertNot(member(<<"1a">>)),
        %% Further in it is as good as a letter.
        ?_assert(bus_name(<<"a1.b2">>)),
        ?_assert(interface(<<"a1.b2">>)),
        ?_assert(member(<<"a1">>))
    ].

hyphen_is_for_bus_names_test_() ->
    [
        ?_assert(bus_name(<<"a-b.c">>)),
        ?_assert(bus_name(<<"-a.b">>)),
        ?_assert(bus_name(<<":1-2.c">>)),
        ?_assertNot(interface(<<"a-b.c">>)),
        ?_assertNot(error_name(<<"a-b.c">>)),
        ?_assertNot(member(<<"a-b">>))
    ].

elements_of_a_name_test_() ->
    [
        ?_assert(interface(<<"_a._1">>)),
        ?_assert(member(<<"_">>)),
        [
            ?_assertEqual({Name, false}, {Name, IsValid(Name)})
         || IsValid <- [fun interface/1, fun error_name/1, fun bus_name/1],
            Name <- [<<>>, <<"a">>, <<".">>, <<".a.b">>, <<"a..b">>, <<"a.b.">>, <<"a.b c">>]
        ],
        [?_assertNot(bus_name(Name)) || Name <- [<<":">>, <<":1">>, <<":.1">>, <<":1.">>]],
        [?_assertNot(interface(Name)) || Name <- [<<":1.42">>, <<"a.é"/utf8>>, <<"a.b", 0>>]],
        [?_assertNot(member(Name)) || Name <- [<<>>, <<"a.b">>, <<"a b">>, <<"é"/utf8>>]]
    ].

object_path_test_() ->
    [
        [?_assert(object_path(Path)) || Path <- [<<"/">>, <<"/a">>, <<"/_1/B2">>]],
        [
            ?_assertNot(object_path(Path))
         || Path <- [<<>>, <<"a">>, <<"//">>, <<"/a/">>, <<"/a//b">>, <<"/a-b">>, <<"/é"/utf8>>]
        ]
    ].

signature_test_() ->
    [
        [?_assert(signature(Signature)) || Signature <- [<<>>, <<"a{sv}(ih)">>]],
        [?_assertNot(signature(Signature)) || Signature <- [<<"a">>, <<"z">>, <<"()">>, <<"{sv}">>]]
    ].

not_a_binary_test_() ->
    [
        ?_assertEqual(false, IsValid(Value))
     || IsValid <- [
            fun string/1,
            fun object_path/1,
            fun signature/1,
            fun interface/1,
            fun member/1,
            fun bus_name/1,
            fun error_name/1
        ],
        Value <- ['/a', "/a", undefined, 1]
    ].

%% The nine codes of "Header Fields" are written here again, from 1 to 9, and not taken from
%% `?KNOWN_FIELDS': the marshaller leaves the text of these fields to `header/2', and of no
%% other. 0 has a rule too, which is that no field has it.
has_rule_test_() ->
    [
        [?_assert(has_rule(Code)) || Code <- lists:seq(0, 9)],
        [?_assertNot(has_rule(Code)) || Code <- [10, 11, 200, 255]]
    ].

%% The marshaller does not ask `string/1' of the text of a field that has a rule here: the
%% rule allows nothing that "Valid Strings" does not. Each byte is tried in a name that is
%% valid without it. The rules of a path and of a signature are those of the values.
rules_allow_only_strings_test_() ->
    [
        ?_assertEqual([], [
            Text
         || Byte <- lists:seq(0, 255),
            Text <- [<<Before/binary, Byte, After/binary>>, <<Byte, After/binary>>],
            Rule(Text),
            not string(Text)
        ])
     || {Rule, Before, After} <- [
            {fun interface/1, <<"a.b">>, <<"c">>},
            {fun member/1, <<"a">>, <<"b">>},
            {fun error_name/1, <<"a.b">>, <<"c">>},
            {fun bus_name/1, <<"a.b">>, <<"c">>},
            {fun bus_name/1, <<":1.">>, <<"2">>}
        ]
    ].

%% One field of each code, as "Header Fields" has it.
field_of(?FIELD_PATH) -> #dbus_variant{type = object_path, value = <<"/a">>};
field_of(?FIELD_INTERFACE) -> #dbus_variant{type = string, value = <<"a.b">>};
field_of(?FIELD_MEMBER) -> #dbus_variant{type = string, value = <<"C">>};
field_of(?FIELD_ERROR_NAME) -> #dbus_variant{type = string, value = <<"a.b.Failed">>};
field_of(?FIELD_REPLY_SERIAL) -> #dbus_variant{type = uint32, value = 1};
field_of(?FIELD_DESTINATION) -> #dbus_variant{type = string, value = <<":1.42">>};
field_of(?FIELD_SENDER) -> #dbus_variant{type = string, value = <<"org.freedesktop.DBus">>};
field_of(?FIELD_SIGNATURE) -> #dbus_variant{type = signature, value = <<"s">>};
field_of(?FIELD_UNIX_FDS) -> #dbus_variant{type = uint32, value = 0}.

fields_of(Codes) ->
    [{Code, field_of(Code)} || Code <- Codes].

%% The column "Required In", and each of its fields left out.
required_fields_test_() ->
    [
        [
            ?_assertEqual(ok, header(Type, fields_of(Codes))),
            [
                ?_assertEqual(
                    {error, {missing_header_field, Code}},
                    header(Type, fields_of(lists:delete(Code, Codes)))
                )
             || Code <- Codes
            ]
        ]
     || {Type, Codes} <- [
            {?TYPE_METHOD_CALL, [?FIELD_PATH, ?FIELD_MEMBER]},
            {?TYPE_METHOD_RETURN, [?FIELD_REPLY_SERIAL]},
            {?TYPE_ERROR, [?FIELD_ERROR_NAME, ?FIELD_REPLY_SERIAL]},
            {?TYPE_SIGNAL, [?FIELD_PATH, ?FIELD_INTERFACE, ?FIELD_MEMBER]},
            %% Nothing is known of what this one requires.
            {5, []}
        ]
    ].

%% Type 5 requires nothing, so that the field is all there is to refuse.
known_field_test_() ->
    Codes = ?KNOWN_FIELDS,
    [
        ?_assertEqual(ok, header(5, fields_of(Codes))),
        [
            [
                ?_assertEqual({error, {bad_header_field, Code}}, header(5, Fields))
             || Fields <- [
                    fields_of([Code, Code]),
                    %% No field is a variant of a byte, nor a value without its type.
                    [{Code, #dbus_variant{type = byte, value = 1}}],
                    [{Code, (field_of(Code))#dbus_variant.value}]
                ]
            ]
         || Code <- Codes
        ]
    ].

value_of_a_field_test_() ->
    [
        ?_assertEqual({error, {bad_header_field, Code}}, header(5, [{Code, Variant}]))
     || {Code, Value} <- [
            {?FIELD_PATH, <<"a">>},
            {?FIELD_INTERFACE, <<"a">>},
            {?FIELD_MEMBER, <<"a.b">>},
            {?FIELD_ERROR_NAME, <<"a">>},
            {?FIELD_REPLY_SERIAL, 0},
            {?FIELD_REPLY_SERIAL, 16#100000000},
            {?FIELD_DESTINATION, <<"a">>},
            {?FIELD_SENDER, <<":1">>},
            {?FIELD_SIGNATURE, <<"a">>},
            {?FIELD_UNIX_FDS, -1}
        ],
        Variant <- [(field_of(Code))#dbus_variant{value = Value}]
    ].

field_code_test_() ->
    Byte = #dbus_variant{type = byte, value = 1},
    [
        ?_assertEqual(
            {error, {bad_header_field, ?FIELD_INVALID}}, header(5, [{?FIELD_INVALID, Byte}])
        ),
        %% What is not known has no rule, not even that of being there once.
        ?_assertEqual(ok, header(5, [{10, Byte}, {255, Byte}, {255, Byte}]))
    ].

-endif.
