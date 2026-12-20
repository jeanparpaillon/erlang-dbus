-module(dbus_marshaller_gen).
-moduledoc """
PropEr generators for the D-Bus type language.

The generators are the substance of the property suite; the properties
themselves are one-liners on top of them. Four things live here:

- generators for `dbus_type()`, `dbus_signature()` and, dependently, for a value
  of a given type;
- `canon/2`, which maps a marshalling *input* to the value unmarshalling gives
  back. Encode and decode are not inverses on the nose -- decode is onto a
  canonical subset -- so a round-trip property is not statable without it;
- `lax/2`, which turns a canonical value into an equivalent non-canonical one,
  so the permissive input clauses of `marshal/3` get exercised too;
- `corrupted/1`, which damages valid bytes, since the robustness properties get
  nowhere feeding a decoder random ones.

Beside them are four oracles transcribed from the specification rather than
derived from `dbus_marshaller`: `fixed_width/1`, `alignment/1`, `spec_figure/0`
and, on top of the first two, `encoded/3`, which writes both byte orders. The
duplication is the point -- a law checked against the implementation's own
opinion of where a boundary is holds however wrong that opinion is.

The messages are valid ones, with the fields that the specification requires of
their type, so that a property about what is accepted does not stand on what has
to be refused.

A generator that draws less than the D-Bus specification allows does it for the
size of what it builds, and says so where it does. None is narrowed around a
defect: a property that fails on a valid value has found something to fix.
""".

-include_lib("proper/include/proper.hrl").
-include_lib("dbus/include/dbus.hrl").

%% "Use of variants must not cause a total message depth to be larger than 64,
%% including other container types such as structures" -- Marshalling containers.
-define(MAX_DEPTH, 64).

%% "There is a maximum name length of 255" -- Valid Names.
-define(MAX_NAME_LENGTH, 255).

-export([
    any_type/0,
    basic_type/0,
    type/0,
    signature/0,
    value/1,
    values/1,
    sig_and_values/0,
    variant_sig_and_values/0,
    typed_value/0,
    dict_typed_value/0,
    fixed_width_typed_value/0,
    array_typed_value/0,
    alignment_probe/0,
    bare_variant_value/0,
    invalid_object_path/0,
    invalid_string/0,
    invalid_signature/0,
    invalid_interface_name/0,
    invalid_member_name/0,
    invalid_bus_name/0,
    lax/2,
    canon/2,
    canon_list/2,
    interface_name/0,
    member_name/0,
    error_name/0,
    bus_name/0,
    message/0,
    message/1,
    messages/0,
    broken_message/0,
    overrun_array/0,
    decoded/2,
    encoded/3,
    encoded_message/2,
    encoded_signal/3,
    body_size/2,
    fixed_width/1,
    integer_range/1,
    numbers/0,
    integer_around_range/0,
    alignment/1,
    align/2,
    spec_figure/0,
    corrupted/1,
    overwritten/2
]).

%%%
%%% Types and signatures
%%%

-doc "The D-Bus basic types, i.e. everything that may be a dict key.".
basic_type() ->
    union([
        byte,
        boolean,
        int16,
        uint16,
        int32,
        uint32,
        int64,
        uint64,
        double,
        unix_fd,
        string,
        object_path,
        signature
    ]).

-doc """
A single complete type.

`empty' is in `dbus_type()' but has no `marshal_signature/1' clause, so it is
not part of the generated language.
""".
type() ->
    ?SIZED(Size, type(erlang:min(Size, 6))).

type(0) ->
    %% Flattened rather than `union([variant, basic_type()])': `union/1' picks
    %% uniformly over its list elements, so a nested union counts once. Written
    %% that way `variant' is half of every leaf type, and since a variant's
    %% value draws a fresh full-size `type()', the recursion is supercritical --
    %% a single draw grows without bound and exhausts memory before the property
    %% runs. Listing the basic types here makes `variant' one leaf in fourteen.
    union([
        variant,
        byte,
        boolean,
        int16,
        uint16,
        int32,
        uint32,
        int64,
        uint64,
        double,
        unix_fd,
        string,
        object_path,
        signature
    ]);
type(Size) ->
    ?LAZY(
        union([
            type(0),
            ?LET(T, type(Size div 2), {array, T}),
            ?LET(Ts, sub_types(Size), {struct, Ts}),
            ?LET({K, V}, {basic_type(), type(Size div 2)}, {dict, K, V})
        ])
    ).

sub_types(Size) ->
    ?LET(N, integer(1, 3), vector(N, type(Size div 2))).

-doc """
A type term, which may be one the specification forbids: a struct with no field,
or a dict whose key is a container or a variant.
""".
any_type() ->
    ?SIZED(Size, any_type(erlang:min(Size, 6))).

any_type(0) ->
    weighted_union([{8, type(0)}, {1, {struct, []}}]);
any_type(Size) ->
    ?LAZY(
        union([
            any_type(0),
            ?LET(T, any_type(Size div 2), {array, T}),
            ?LET(N, integer(0, 3), ?LET(Ts, vector(N, any_type(Size div 2)), {struct, Ts})),
            ?LET(
                {K, V},
                {
                    weighted_union([{2, basic_type()}, {1, any_type(Size div 2)}]),
                    any_type(Size div 2)
                },
                {dict, K, V}
            )
        ])
    ).

-doc """
A complete signature, the empty one included.

Bounded by the specification's 255-byte limit on the encoded form, which is also
what makes a signature marshallable: its length is written as a single byte.
`marshal_signature/1' raises on a longer one rather than returning it, so the
filter has to ask the encoder rather than measure its result.
""".
signature() ->
    ?SUCHTHAT(
        Sig,
        ?LET(N, integer(0, 4), vector(N, type())),
        is_marshallable(Sig)
    ).

is_marshallable(Sig) ->
    case catch dbus_marshaller:marshal_signature(Sig) of
        Bin when is_binary(Bin) -> byte_size(Bin) =< 255;
        _Error -> false
    end.

sig_bin(Sig) ->
    dbus_marshaller:marshal_signature(Sig).

%%%
%%% Values
%%%

-doc """
A canonical value of the given type.

Canonical means: the shape `unmarshal/4' produces, modulo the shape changes
`canon/2' describes. Binaries for the string-like types, floats for `double', or
the atom of a value that Erlang has no float for, tuples for structs, maps for dicts, `#dbus_variant{}' for variants.

Its containers are nested at most 64 deep, those that a variant holds included.
""".
value(Type) ->
    value(Type, ?MAX_DEPTH).

%% `Depth' is how many containers may still be nested, and is at least the
%% `depth/1' of the type.
value({array, byte}, _Depth) ->
    %% `marshal/3' has a dedicated binary clause for byte arrays; generating a
    %% binary is what reaches `marshal_byte_array/2'.
    binary();
value({array, SubType}, Depth) ->
    short_list(value(SubType, Depth - 1));
value({struct, SubTypes}, Depth) ->
    ?LET(Vs, [value(T, Depth - 1) || T <- SubTypes], list_to_tuple(Vs));
value({dict, KeyType, ValueType}, Depth) ->
    ?LET(
        KVs,
        short_list({value(KeyType, Depth - 2), value(ValueType, Depth - 2)}),
        maps:from_list(KVs)
    );
value(variant, Depth) ->
    ?LET(
        T,
        ?SUCHTHAT(T, type(), depth(T) < Depth),
        ?LET(V, value(T, Depth - 1), #dbus_variant{type = T, value = V})
    );
value(Basic, _Depth) ->
    basic_value(Basic).

-doc """
How deep the containers of a type are nested.

A dict is two of them, an array and its entries. A variant is one, and what it
holds comes on top: the type does not say it.
""".
depth({array, Type}) -> 1 + depth(Type);
depth({struct, Types}) -> 1 + lists:max([depth(T) || T <- Types]);
depth({dict, _KeyType, ValueType}) -> 2 + depth(ValueType);
depth(variant) -> 1;
depth(_Basic) -> 0.

basic_value(byte) ->
    in_range(byte);
basic_value(boolean) ->
    boolean();
basic_value(int16) ->
    in_range(int16);
basic_value(uint16) ->
    in_range(uint16);
basic_value(int32) ->
    in_range(int32);
basic_value(uint32) ->
    in_range(uint32);
basic_value(int64) ->
    in_range(int64);
basic_value(uint64) ->
    in_range(uint64);
basic_value(double) ->
    weighted_union([{5, float()}, {1, nan}, {1, infinity}, {1, neg_infinity}]);
basic_value(unix_fd) ->
    %% An index into the message's descriptor array, encoded as a `uint32'. No
    %% descriptor is involved, so the whole range is generated.
    in_range(unix_fd);
basic_value(string) ->
    text();
basic_value(object_path) ->
    object_path();
basic_value(signature) ->
    ?LET(Sig, signature(), sig_bin(Sig)).

%% The ends are drawn on their own: one value in four billion is never drawn by
%% chance, and the ends are where a bound is wrong.
in_range(Type) ->
    {Min, Max} = integer_range(Type),
    weighted_union([{8, integer(Min, Max)}, {1, Min}, {1, Max}]).

-doc """
A type whose values all have one width, and a list of its values, some given with their type.
""".
numbers() ->
    ?LET(
        Type,
        union([byte, boolean, int16, uint16, int32, uint32, int64, uint64, double, unix_fd]),
        {Type,
            list(
                weighted_union([
                    {9, basic_value(Type)},
                    {1, ?LET(V, basic_value(Type), #dbus_variant{type = Type, value = V})}
                ])
            )}
    ).

-doc """
The least and the greatest value of an integer type.

Transcribed from the specification's "Summary of types", and not read from the
guards of `dbus_marshaller:marshal/3', which are under test.
""".
integer_range(byte) -> {0, 255};
integer_range(int16) -> {-32768, 32767};
integer_range(uint16) -> {0, 65535};
integer_range(int32) -> {-2147483648, 2147483647};
integer_range(uint32) -> {0, 4294967295};
integer_range(int64) -> {-9223372036854775808, 9223372036854775807};
integer_range(uint64) -> {0, 18446744073709551615};
integer_range(unix_fd) -> {0, 4294967295}.

-doc """
An integer type, and an integer that may be out of its range.

Drawn around both ends, where a bound off by one shows, and as far beyond them
as a value twice as wide as the widest type.
""".
integer_around_range() ->
    ?LET(
        Type,
        union([byte, int16, uint16, int32, uint32, int64, uint64, unix_fd]),
        begin
            {Min, Max} = integer_range(Type),
            Far = integer(1, 1 bsl 128),
            {Type,
                union([
                    Min - 1,
                    Min,
                    Max,
                    Max + 1,
                    integer(Min, Max),
                    ?LET(N, Far, Min - N),
                    ?LET(N, Far, Max + N)
                ])}
        end
    ).

%% Collections are kept short deliberately. `list/1' at PropEr's default size
%% draws around forty elements, and a value of a three-deep nested type is then
%% built from tens of thousands of leaves -- enough to exhaust memory before the
%% property is ever checked.
short_list(Gen) ->
    ?LET(N, integer(0, 4), vector(N, Gen)).

-doc "One value per type of a signature.".
values(Sig) ->
    [value(T) || T <- Sig].

-doc "A signature and a matching value list.".
sig_and_values() ->
    ?LET(Sig, signature(), ?LET(Vs, values(Sig), {Sig, Vs})).

-doc """
A signature that has a variant, and a matching value list.

`variant' is one leaf type in fourteen, so most of `sig_and_values/0' has none.
""".
variant_sig_and_values() ->
    ?LET(
        {Before, Type, After},
        {type(2), variant_holder(), type(2)},
        ?LET(
            Sig,
            union([[Type], [Before, Type], [Type, After], [Before, Type, After]]),
            ?LET(Vs, values(Sig), {Sig, Vs})
        )
    ).

variant_holder() ->
    union([
        variant,
        {array, variant},
        ?LET(Ts, sub_types(2), {struct, Ts ++ [variant]}),
        ?LET(K, basic_type(), {dict, K, variant}),
        {array, {dict, string, {struct, [byte, variant]}}}
    ]).

-doc "A type, a value of it, and a starting position to encode it at.".
typed_value() ->
    ?LET(T, type(), ?LET(V, value(T), {T, V, integer(0, 64)})).

-doc "A dict type, a map value of it, and a starting position.".
dict_typed_value() ->
    ?LET(
        {KeyType, ValueType},
        {basic_type(), type()},
        ?LET(
            V,
            value({dict, KeyType, ValueType}),
            {{dict, KeyType, ValueType}, V, integer(0, 64)}
        )
    ).

-doc "A type of fixed width, and a value of it.".
fixed_width_typed_value() ->
    ?LET(
        T,
        union([byte, boolean, int16, uint16, int32, uint32, int64, uint64, double, unix_fd]),
        ?LET(V, value(T), {T, V})
    ).

-doc """
An array type, a value of it, and a starting position.

The four element types `prop_array_length_excludes_padding' is stated over are
drawn explicitly beside a general one: `byte' and `int64' are the extremes of
element padding after the length word -- none and four bytes --, a struct is the
case where the element's alignment is stricter than anything it contains, and a
dict is the one aligned to 4 whose own content is aligned to 8.
""".
array_typed_value() ->
    ?LET(
        SubType,
        array_element_type(),
        ?LET(V, value({array, SubType}), {{array, SubType}, V, integer(0, 64)})
    ).

array_element_type() ->
    union([
        byte,
        int64,
        ?LET(Ts, sub_types(4), {struct, Ts}),
        ?LET({K, V}, {basic_type(), type(2)}, {dict, K, V}),
        type()
    ]).

-doc """
A type, a value of it whose first encoded byte is not zero, and a starting
position.

That guarantee is what makes the alignment law statable for every type rather
than only the fixed-width ones: the padding a marshalling emitted is then
exactly the count of leading zero bytes in its output, and nothing has to be
recovered from a position delta.

It is met differently per type. A string-like type, an array and a dict all
start with their length word, so a short non-empty one starts non-zero; a
variant starts with the length byte of its signature, which is never zero; an
integer is filtered on its least significant byte, which little-endian puts
first; a struct is given a non-zero `byte' as its first field.
""".
alignment_probe() ->
    ?LET(
        Type,
        probe_type(),
        ?LET(V, probe_value(Type), {Type, V, integer(0, 64)})
    ).

probe_type() ->
    union([
        byte,
        boolean,
        int16,
        uint16,
        int32,
        uint32,
        int64,
        uint64,
        double,
        unix_fd,
        string,
        object_path,
        signature,
        variant,
        {array, byte},
        {array, uint64},
        ?LET(Ts, sub_types(4), {struct, [byte | Ts]}),
        {dict, byte, byte}
    ]).

probe_value(byte) ->
    integer(1, 255);
probe_value(boolean) ->
    %% `false' encodes as four zero bytes, which no count of leading zeros can
    %% tell from padding.
    exactly(true);
probe_value(double) ->
    ?SUCHTHAT(V, value(double), first_byte(ordered($l, double_bits(V))) =/= 0);
probe_value(Type) when
    Type =:= int16;
    Type =:= uint16;
    Type =:= int32;
    Type =:= uint32;
    Type =:= int64;
    Type =:= uint64;
    Type =:= unix_fd
->
    ?SUCHTHAT(V, value(Type), V band 255 =/= 0);
probe_value(Type) when Type =:= string; Type =:= object_path ->
    %% The length is a `uint32'; one that is a multiple of 256 would put a zero
    %% in its first byte.
    ?SUCHTHAT(V, value(Type), byte_size(V) > 0 andalso byte_size(V) rem 256 =/= 0);
probe_value(signature) ->
    %% Its length is one byte, which is zero for the empty one only.
    non_empty(value(signature));
probe_value(variant) ->
    value(variant);
probe_value({array, byte}) ->
    ?LET(N, integer(1, 32), binary(N));
probe_value({array, uint64}) ->
    %% n is 8 per element, so one to four elements keep it clear of 256.
    ?LET(N, integer(1, 4), vector(N, value(uint64)));
probe_value({struct, [byte | SubTypes]}) ->
    ?LET(
        {B, Vs},
        {integer(1, 255), [value(T) || T <- SubTypes]},
        list_to_tuple([B | Vs])
    );
probe_value({dict, byte, byte}) ->
    %% One entry, so n is 2 whatever the key and the value are.
    ?LET({K, V}, {value(byte), value(byte)}, #{K => V}).

first_byte(<<B:8, _/binary>>) -> B.

-doc "Byte width of a fixed-width type, padding excluded.".
fixed_width(byte) -> 1;
fixed_width(boolean) -> 4;
fixed_width(int16) -> 2;
fixed_width(uint16) -> 2;
fixed_width(int32) -> 4;
fixed_width(uint32) -> 4;
fixed_width(int64) -> 8;
fixed_width(uint64) -> 8;
fixed_width(double) -> 8;
fixed_width(unix_fd) -> 4.

-doc """
Alignment boundary of a type, in bytes.

Read off the specification's "Summary of D-Bus marshalling" table, and duplicated
here for the reason `fixed_width/1' is: `dbus_marshaller:padding/1' is a function
under test, so a law stated against it is checked against the implementation's
own opinion of where the boundaries are.

`{dict, K, V}' is this library's spelling of `a{kv}' -- an array of dict
entries, not the entry itself -- so it aligns as an array, to 4. The 8-byte
alignment the specification gives a dict entry belongs to the
`{struct, [K, V]}' the marshaller builds from it.
""".
alignment(byte) -> 1;
alignment(boolean) -> 4;
alignment(int16) -> 2;
alignment(uint16) -> 2;
alignment(int32) -> 4;
alignment(uint32) -> 4;
alignment(int64) -> 8;
alignment(uint64) -> 8;
alignment(double) -> 8;
alignment(string) -> 4;
alignment(object_path) -> 4;
alignment(signature) -> 1;
alignment(variant) -> 1;
alignment({array, _SubType}) -> 4;
alignment({struct, _SubTypes}) -> 8;
alignment({dict, _KeyType, _ValueType}) -> 4;
alignment(unix_fd) -> 4.

-doc "The first position at or after `Pos' on a `Type' boundary.".
align(Type, Pos) ->
    A = alignment(Type),
    Pos + (A - Pos rem A) rem A.

-doc """
A value marshalled as a variant *without* a `#dbus_variant{}' wrapper.

This is the `infer_type/1' path: the encoder picks a type from the value alone.
The type it picks is not recoverable, so only the value survives the round trip.
""".
bare_variant_value() ->
    union([
        boolean(),
        float(),
        text(),
        %% Every integer some type holds, and the first one past each change of
        %% the type inferred.
        in_range(int16),
        in_range(int32),
        in_range(int64),
        in_range(uint64),
        union([-32769, -2147483649, 32768, 4294967296])
    ]).

text() ->
    ?LET(
        Cs,
        list(
            union([
                integer($a, $z),
                integer($A, $Z),
                integer($0, $9),
                $_,
                $-,
                $.,
                $\s,
                %% Two multi-byte code points, so the byte length of a string is
                %% not its character count.
                16#00E9,
                16#4E2D
            ])
        ),
        unicode:characters_to_binary(Cs)
    ).

object_path() ->
    ?LET(
        Elems,
        list(path_element()),
        case Elems of
            [] -> <<"/">>;
            _ -> list_to_binary([[$/, E] || E <- Elems])
        end
    ).

path_element() ->
    non_empty(list(union([integer($a, $z), integer($A, $Z), integer($0, $9), $_]))).

-doc """
An interface name: "2 or more elements separated by a period", none of which
begins with a digit ("Valid Names").
""".
interface_name() ->
    up_to_the_limit(dotted(name_element(name_start(), name_char()))).

-doc "A member name: one element of an interface name, and so no period.".
member_name() ->
    up_to_the_limit(
        ?LET(Element, name_element(name_start(), name_char()), list_to_binary(Element))
    ).

-doc "Error names have the same restrictions as interface names.".
error_name() ->
    interface_name().

-doc """
A bus name, well-known or unique. Both may have a hyphen, and the elements of a
unique one may begin with a digit.
""".
bus_name() ->
    up_to_the_limit(union([well_known_name(), unique_name()])).

well_known_name() ->
    dotted(name_element(union([name_start(), $-]), union([name_char(), $-]))).

unique_name() ->
    Any = union([name_char(), $-]),
    ?LET(Name, dotted(name_element(Any, Any)), <<":", Name/binary>>).

name_start() ->
    union([integer($a, $z), integer($A, $Z), $_]).

name_char() ->
    union([name_start(), integer($0, $9)]).

%% Short, so that four of them are well under the limit.
name_element(Start, Char) ->
    ?LET({First, Others}, {Start, resize(12, list(Char))}, [First | Others]).

dotted(Element) ->
    ?LET(
        N,
        integer(2, 4),
        ?LET(Elements, vector(N, Element), iolist_to_binary(lists:join($., Elements)))
    ).

%% The longest name is drawn on its own, as the ends of the integers are.
up_to_the_limit(Name) ->
    weighted_union([
        {9, Name},
        {1,
            ?LET(
                Short,
                Name,
                <<Short/binary, (binary:copy(<<"a">>, ?MAX_NAME_LENGTH - byte_size(Short)))/binary>>
            )}
    ]).

-doc """
A path that breaks one rule of the specification's "Valid Object Paths", each
made from a valid one.
""".
invalid_object_path() ->
    ?LET(
        {Before, Element, After, Bad},
        {
            object_path(),
            path_element(),
            object_path(),
            union([$-, $., $\s, $:, 0, 16#7F, 16#C3, 255])
        },
        union([
            <<>>,
            %% It does not begin with a slash.
            iolist_to_binary([Element, After]),
            %% An empty element.
            iolist_to_binary([$/, $/, Element]),
            iolist_to_binary([$/, Element, $/, After]),
            %% A slash at the end.
            iolist_to_binary([$/, Element, $/]),
            %% A byte that no element has.
            iolist_to_binary([Before, $/, Element, Bad]),
            iolist_to_binary([$/, Bad, Element])
        ])
    ).

-doc """
Bytes that are no D-Bus string: a nul byte, or what is not UTF-8, among valid
text.
""".
invalid_string() ->
    ?LET(
        {Before, Bad, After},
        {
            text(),
            union([
                <<0>>,
                %% A byte that begins no character, and one that only continues one.
                <<255>>,
                <<16#80>>,
                %% Cut short: what follows is text, and never a continuation.
                <<16#C3>>,
                <<16#E4, 16#B8>>,
                %% A surrogate, an overlong form, and past U+10FFFF.
                <<16#ED, 16#A0, 16#80>>,
                <<16#C0, 16#80>>,
                <<16#F4, 16#90, 16#80, 16#80>>
            ]),
            text()
        },
        <<Before/binary, Bad/binary, After/binary>>
    ).

-doc """
Bytes that are no signature: a valid one, and what breaks one rule of "Valid Signatures"
after it.
""".
invalid_signature() ->
    ?LET(
        {Sig, Bad},
        {
            signature(),
            union([
                %% No type code, and the two that stand for a struct and a dict entry
                %% outside of a signature.
                <<0>>,
                <<"m">>,
                <<"r">>,
                <<"e">>,
                %% Cut short.
                <<"a">>,
                <<"(s">>,
                <<"a{s">>,
                <<"a{sv">>,
                %% A bracket that closes nothing, and a struct with no field.
                <<")">>,
                <<"}">>,
                <<"()">>,
                %% A dict entry outside of an array, with a key that is not basic, or
                %% without two fields.
                <<"{sv}">>,
                <<"a{vs}">>,
                <<"a{(y)s}">>,
                <<"a{s}">>,
                <<"a{sss}">>,
                %% 33 arrays, 33 structs, and more than 255 bytes.
                <<(binary:copy(<<"a">>, 33))/binary, "y">>,
                <<(binary:copy(<<"(">>, 33))/binary, "y", (binary:copy(<<")">>, 33))/binary>>,
                binary:copy(<<"y">>, 256)
            ])
        },
        <<(sig_bin(Sig))/binary, Bad/binary>>
    ).

-doc """
An interface name, or an error name, that breaks one rule of "Interface names", made from
a valid one.
""".
invalid_interface_name() ->
    ?LET(
        {Name, Element, Digit},
        {interface_name(), member_name(), integer($0, $9)},
        union([
            Element,
            <<Digit, Name/binary>>,
            <<"a.", Digit, Name/binary>>,
            broken_name(dotted(name_element(name_start(), name_char())), [$-, $:])
        ])
    ).

-doc "A member name that breaks one rule of \"Member names\", made from a valid one.".
invalid_member_name() ->
    Element = ?LET(E, name_element(name_start(), name_char()), list_to_binary(E)),
    ?LET(
        {Short, Digit},
        {Element, integer($0, $9)},
        union([
            interface_name(),
            <<Digit, Short/binary>>,
            broken_name(Element, [$-, $:])
        ])
    ).

-doc "A bus name that breaks one rule of \"Bus names\", made from a valid one.".
invalid_bus_name() ->
    ?LET(
        {Element, WellKnown, Digit},
        {member_name(), well_known_name(), integer($0, $9)},
        union([
            Element,
            <<":", Digit>>,
            %% Only a unique name has an element that begins with a digit.
            <<Digit, WellKnown/binary>>,
            <<"a.", Digit, WellKnown/binary>>,
            broken_name(well_known_name(), [$:]),
            broken_name(unique_name(), [$:])
        ])
    ).

%% What no name has: an empty element, a character of no name or one of `Others', and
%% more than 255 bytes. `Short' is under the limit, so that each breaks one rule.
broken_name(Short, Others) ->
    ?LET(
        {Name, Bad, Over},
        {Short, union([0, $/, $\s, 16#7F, 16#C3 | Others]), integer(1, 16)},
        union([
            <<>>,
            <<".", Name/binary>>,
            <<Name/binary, ".">>,
            <<"a..", Name/binary>>,
            <<Name/binary, Bad>>,
            <<Name/binary, Bad, "a">>,
            <<Name/binary,
                (binary:copy(<<"a">>, ?MAX_NAME_LENGTH - byte_size(Name) + Over))/binary>>
        ])
    ).

%%%
%%% Lax inputs
%%%

-doc """
A non-canonical but equivalent input for `marshal/3'.

`marshal/3' accepts atoms and iolists where it produces binaries, lists where it
produces tuples, and proplists where it produces maps. Those clauses are only
reached by feeding them something a round-trip generator would never produce.
What a container holds is given in another form too, at any depth.

Two accepted inputs are deliberately absent, because they are not byte-for-byte
equivalent and so belong to properties of their own: an atom in place of a
string (generating one per test would grow the atom table without bound -- see
`prop_dbus_marshaller:prop_atom_string_input/0'), and a legacy `dict:dict()' in
place of a map, whose `to_list/1' order is unrelated to `maps:to_list/1''s and
so yields the same entries in a different order -- see
`prop_dbus_marshaller:prop_legacy_dict_input/0'.
""".
lax(string, V) when is_binary(V) ->
    union([V, binary_to_list(V)]);
lax(object_path, V) when is_binary(V) ->
    union([V, binary_to_list(V)]);
lax({array, byte}, V) when is_binary(V) ->
    union([V, binary_to_list(V)]);
lax({array, Type}, Vs) ->
    [lax(Type, V) || V <- Vs];
lax({struct, Types}, V) when is_tuple(V) ->
    ?LET(
        Vs,
        lists:zipwith(fun lax/2, Types, tuple_to_list(V)),
        union([exactly(Vs), exactly(list_to_tuple(Vs))])
    );
lax({dict, KeyType, ValueType}, V) when is_map(V) ->
    %% The keys of a map keep their form: another one could change the order of the
    %% entries, and the bytes with it.
    ?LET(
        KVs,
        [{K, lax(KeyType, K), lax(ValueType, Val)} || {K, Val} <- maps:to_list(V)],
        union([
            exactly(#{K => Val || {K, _, Val} <- KVs}),
            exactly([{K, Val} || {_, K, Val} <- KVs])
        ])
    );
lax(variant, #dbus_variant{type = Type, value = V}) ->
    ?LET(Lax, lax(Type, V), #dbus_variant{type = Type, value = Lax});
lax(_Type, V) ->
    exactly(V).

%%%
%%% Canonicalisation
%%%

-doc """
The value `unmarshal/4' returns for a value `marshal/3' was given.

Every clause here is an asymmetry between the two directions, read off
`dbus_marshaller':

- the string-like types accept atoms and iolists, and return binaries;
- a byte array accepts a list of bytes, and returns a binary;
- a struct accepts a list or a tuple, and returns a tuple;
- a dict accepts a map, a proplist or a legacy `dict:dict()', and returns a map,
  so duplicate keys collapse;
- a variant returns the bare value: the wrapper and its declared type are lost;
- `double' accepts an integer and returns a float.
""".
canon(string, V) ->
    to_binary(V);
canon(object_path, V) ->
    to_binary(V);
canon(signature, V) ->
    to_binary(V);
canon(double, V) when is_integer(V) ->
    float(V);
canon({array, byte}, V) when is_binary(V) ->
    V;
canon({array, byte}, V) when is_list(V) ->
    list_to_binary([canon(byte, E) || E <- V]);
canon({array, SubType}, V) when is_list(V) ->
    [canon(SubType, E) || E <- V];
canon({struct, SubTypes}, V) when is_tuple(V) ->
    canon({struct, SubTypes}, tuple_to_list(V));
canon({struct, SubTypes}, V) when is_list(V) ->
    list_to_tuple(lists:zipwith(fun canon/2, SubTypes, V));
canon({dict, KeyType, ValueType}, V) when is_map(V) ->
    canon({dict, KeyType, ValueType}, maps:to_list(V));
canon({dict, KeyType, ValueType}, V) when is_list(V) ->
    maps:from_list([{canon(KeyType, K), canon(ValueType, Val)} || {K, Val} <- V]);
canon({dict, KeyType, ValueType}, V) when element(1, V) =:= dict ->
    canon({dict, KeyType, ValueType}, dict:to_list(V));
canon(variant, #dbus_variant{type = Type, value = V}) ->
    canon(Type, V);
canon(_Type, V) ->
    V.

-doc "`canon/2' over a signature and its value list.".
canon_list(Sig, Vs) ->
    lists:zipwith(fun canon/2, Sig, Vs).

to_binary(V) when is_binary(V) -> V;
to_binary(V) when is_atom(V) -> atom_to_binary(V, utf8);
to_binary(V) when is_list(V) -> list_to_binary(V).

%%%
%%% Messages
%%%

-doc """
A valid message, paired with the message decoding it must give back.

It has the header fields that its type requires ("Header Fields"), and any of the
others. One in four has no body, as most method calls have none, and no
`SIGNATURE' field then.

The generator must *not* set `SIGNATURE' itself: `marshal_message/1' prepends
its own unconditionally, so a caller-supplied one is emitted twice.
""".
message() ->
    %% A type that the specification does not define is for the tests of
    %% `dbus_connection': there is no body to state a law on.
    message([?TYPE_METHOD_CALL, ?TYPE_METHOD_RETURN, ?TYPE_ERROR, ?TYPE_SIGNAL]).

-doc "The same, of one of these types.".
message(Types) ->
    ?LET(
        Type,
        union(Types),
        ?LET(
            {Flags, Serial, Fields, {Sig, Vs}},
            {integer(0, 255), serial(), fields(Type), body()},
            begin
                Message = #dbus_message{
                    header = #dbus_header{
                        type = Type,
                        flags = Flags,
                        serial = Serial,
                        fields = Fields
                    },
                    body_sig = Sig,
                    body = Vs
                },
                {Message, decoded($l, Message)}
            end
        )
    ).

body() ->
    weighted_union([{1, {undefined, undefined}}, {3, sig_and_values()}]).

-doc """
What a message of `message/0' is once it is read, from bytes in this byte order.

It is built from the values that went in: recomputing it by decoding would make
the property compare the decoder against itself.

The decoded message differs from the encoded one in five fixed ways -- `size' is
filled in, the `SIGNATURE' field `marshal_message/1' synthesises from the body
signature is there, first, header field values lose their `#dbus_variant{}'
wrapper, and the body is a single value or a tuple of them rather than the value
list that was encoded, with `body_sig' left `undefined' -- the signature that went
in is only readable back off the `SIGNATURE' header field. Those last two mean
`marshal_message/1' cannot consume the output of `unmarshal_data/1'. The fifth is
`body_bin', the bytes of the body, which is there when the signature has a
variant.
""".
decoded(Endian, #dbus_message{header = Header, body_sig = Sig, body = Vs}) ->
    SigFields =
        case Sig of
            undefined -> [];
            _ -> [{?FIELD_SIGNATURE, sig_bin(Sig)}]
        end,
    Fields = [{Code, canon(variant, V)} || {Code, V} <- Header#dbus_header.fields],
    #dbus_message{
        header = Header#dbus_header{
            endian = Endian,
            size = body_size(Sig, Vs),
            fields = SigFields ++ Fields
        },
        body = decoded_body(Sig, Vs),
        body_bin = kept_body(Endian, Sig, Vs)
    }.

-doc """
The number of bytes `marshal_message/1' writes for a body, i.e. the `size' the
decoded header carries.

`marshal_list/2' encodes from position 0, so the position it ends at is the
length of what it emitted.
""".
body_size(undefined, undefined) ->
    0;
body_size(Sig, Vs) ->
    {_Io, Pos} = dbus_marshaller:marshal_list(Sig, Vs),
    Pos.

%% `unmarshal_body/4' returns the values without the signature that was decoded
%% with them, and unwraps a one-value body out of its tuple.
decoded_body(undefined, undefined) ->
    undefined;
decoded_body(Sig, Vs) ->
    case canon_list(Sig, Vs) of
        [] -> undefined;
        [One] -> One;
        Many -> list_to_tuple(Many)
    end.

kept_body(_Endian, undefined, undefined) ->
    undefined;
kept_body(Endian, Sig, Vs) ->
    case lists:any(fun has_variant/1, Sig) of
        true -> encoded(Endian, Sig, Vs);
        false -> undefined
    end.

has_variant(variant) -> true;
has_variant({array, Type}) -> has_variant(Type);
has_variant({struct, Types}) -> lists:any(fun has_variant/1, Types);
has_variant({dict, _KeyType, ValueType}) -> has_variant(ValueType);
has_variant(_Basic) -> false.

-doc "A short stream of messages, paired with what they must decode to.".
messages() ->
    ?LET(N, integer(1, 4), vector(N, message())).

-doc """
A valid message with one rule of the specification broken, and the name of the rule.

It is for `encoded_message/2', which writes whatever it is given: the marshaller refuses
to.
""".
broken_message() ->
    ?LET(
        {{Message, _Decoded}, Rule},
        {
            message(),
            union([
                type,
                serial,
                name,
                value,
                depth,
                missing_field,
                repeated_field,
                field_type,
                field_code
            ])
        },
        {Rule, broken(Rule, Message)}
    ).

-doc """
The bytes of a signal with an array that gives a length shorter than its items are, and
by how many bytes its last item goes past that length.

An array is "a UINT32 n giving the length of the array data in bytes, [...] followed by
the n bytes of the array elements" (Marshalling containers): an item that ends after
them is in no array. Nothing here asks the marshaller where that is. The length is
lowered by less than what the last item takes, the padding before it included: lowered
by all of it, the array is a valid one with an item less.

The array is among other arguments, so that its length is not always the first word of
the body, nor its items the last bytes.
""".
overrun_array() ->
    ?LET(
        {Endian, Sig, Vs, LengthAt, Last},
        ?SUCHTHAT({_Endian, _Sig, _Vs, _LengthAt, Last}, array_among_values(), Last > 1),
        ?LET(
            Bytes,
            integer(1, Last - 1),
            {shortened(Endian, Sig, Vs, LengthAt, Bytes), Bytes}
        )
    ).

%% Where the length of the array is in the body, and how many bytes its last item takes.
%% An array of bytes is left out: no part of a byte can be cut off.
array_among_values() ->
    ?LET(
        {{Before, BeforeVs}, Type, {After, AfterVs}, Endian},
        {
            sig_and_values(),
            ?SUCHTHAT(Type, array_element_type(), Type =/= byte),
            sig_and_values(),
            union([$l, $B])
        },
        ?LET(
            Items,
            non_empty(value({array, Type})),
            begin
                UpTo = Before ++ [{array, Type}],
                Whole = encoded(Endian, UpTo, BeforeVs ++ [Items]),
                Short = encoded(Endian, UpTo, BeforeVs ++ [lists:droplast(Items)]),
                {
                    Endian,
                    UpTo ++ After,
                    BeforeVs ++ [Items] ++ AfterVs,
                    align(uint32, byte_size(encoded(Endian, Before, BeforeVs))),
                    byte_size(Whole) - byte_size(Short)
                }
            end
        )
    ).

%% The signal, with the length that is `LengthAt' bytes into its body lowered.
shortened(Endian, Sig, Vs, LengthAt, Bytes) ->
    Bin = encoded_signal(Endian, Sig, Vs),
    Before = byte_size(Bin) - byte_size(encoded(Endian, Sig, Vs)) + LengthAt,
    <<Head:Before/binary, LengthBin:4/binary, Tail/binary>> = Bin,
    <<Length:32/big>> = ordered(Endian, LengthBin),
    <<Head/binary, (ordered(Endian, <<(Length - Bytes):32/big>>))/binary, Tail/binary>>.

broken(type, Message) ->
    in_header(Message, fun(Header) -> Header#dbus_header{type = ?TYPE_INVALID} end);
broken(serial, Message) ->
    in_header(Message, fun(Header) -> Header#dbus_header{serial = 0} end);
broken(name, Message) ->
    ?LET(
        {Code, Name},
        union([
            {?FIELD_INTERFACE, invalid_interface_name()},
            {?FIELD_ERROR_NAME, invalid_interface_name()},
            {?FIELD_MEMBER, invalid_member_name()},
            {?FIELD_DESTINATION, invalid_bus_name()},
            {?FIELD_SENDER, invalid_bus_name()}
        ]),
        with_field({Code, #dbus_variant{type = string, value = Name}}, Message)
    );
broken(value, Message) ->
    ?LET(
        {Type, Value},
        union([
            {string, invalid_string()},
            {object_path, invalid_object_path()},
            %% Its length is one byte.
            {signature, ?SUCHTHAT(Sig, invalid_signature(), byte_size(Sig) < 256)}
        ]),
        union([
            with_body(Type, Value, Message),
            with_body(variant, #dbus_variant{type = Type, value = Value}, Message),
            with_body({array, {struct, [byte, Type]}}, [{1, Value}], Message),
            with_body({dict, Type, byte}, #{Value => 1}, Message),
            with_body({dict, byte, Type}, #{1 => Value}, Message),
            with_field({255, #dbus_variant{type = Type, value = Value}}, Message)
        ])
    );
broken(depth, Message) ->
    ?LET(
        Count,
        integer(?MAX_DEPTH + 1, ?MAX_DEPTH + 8),
        with_body(
            variant,
            lists:foldl(
                fun(_, Value) -> #dbus_variant{type = variant, value = Value} end,
                #dbus_variant{type = byte, value = 1},
                lists:seq(2, Count)
            ),
            Message
        )
    );
broken(missing_field, #dbus_message{header = #dbus_header{type = Type}} = Message) ->
    ?LET(
        Code,
        union(required_fields(Type)),
        in_fields(Message, fun(Fields) -> lists:keydelete(Code, 1, Fields) end)
    );
broken(repeated_field, #dbus_message{header = #dbus_header{type = Type}} = Message) ->
    ?LET(
        Code,
        union(required_fields(Type)),
        ?LET(Field, field(Code), in_fields(Message, fun(Fields) -> Fields ++ [Field] end))
    );
broken(field_type, Message) ->
    %% No field is a double.
    ?LET(
        Code,
        integer(?FIELD_PATH, ?FIELD_SENDER),
        with_field({Code, #dbus_variant{type = double, value = 1.0}}, Message)
    );
broken(field_code, Message) ->
    with_field({?FIELD_INVALID, #dbus_variant{type = byte, value = 1}}, Message).

in_header(#dbus_message{header = Header} = Message, Change) ->
    Message#dbus_message{header = Change(Header)}.

in_fields(Message, Change) ->
    in_header(Message, fun(#dbus_header{fields = Fields} = Header) ->
        Header#dbus_header{fields = Change(Fields)}
    end).

with_field({Code, _Value} = Field, Message) ->
    in_fields(Message, fun(Fields) -> lists:keystore(Code, 1, Fields, Field) end).

with_body(Type, Value, Message) ->
    Message#dbus_message{body_sig = [Type], body = [Value]}.

%% The fields that the type requires, some of the others, and unknown ones.
fields(Type) ->
    Required = required_fields(Type),
    Others = lists:seq(?FIELD_PATH, ?FIELD_SENDER) -- Required,
    ?LET(
        Drawn,
        [{Code, boolean()} || Code <- Others],
        ?LET(
            {Unknown, Known},
            {
                unknown_fields(),
                [field(Code) || Code <- Required ++ [Code || {Code, true} <- Drawn]]
            },
            Unknown ++ Known
        )
    ).

%% The column "Required In" of "Header Fields".
required_fields(?TYPE_METHOD_CALL) -> [?FIELD_PATH, ?FIELD_MEMBER];
required_fields(?TYPE_SIGNAL) -> [?FIELD_PATH, ?FIELD_INTERFACE, ?FIELD_MEMBER];
required_fields(?TYPE_ERROR) -> [?FIELD_ERROR_NAME, ?FIELD_REPLY_SERIAL];
required_fields(?TYPE_METHOD_RETURN) -> [?FIELD_REPLY_SERIAL].

%% "Header fields with an unknown or unexpected field code must be ignored,
%% though again they must still be well-formed" -- Invalid Protocol and Spec
%% Extensions. They are also the only fields with padding *inside* them: every
%% known one holds a value aligned to 4 or less, which is where the signature
%% of its variant ends. An 8-byte value has four bytes of padding before it, and
%% a stream may be cut there.
%%
%% Code 10 is left out: the specification does not define it, and libdbus has taken it
%% for an object path (`DBUS_HEADER_FIELD_CONTAINER_INSTANCE').
unknown_fields() ->
    ?LET(
        N,
        integer(0, 2),
        vector(
            N,
            ?LET(
                {Code, Type},
                {integer(?FIELD_UNIX_FDS + 2, 255), union([uint64, double, byte, string])},
                {Code, ?LET(V, value(Type), #dbus_variant{type = Type, value = V})}
            )
        )
    ).

%% The type and the values of each field, from the table of "Header Fields".
%% `SIGNATURE' and `UNIX_FDS' are not here: the marshaller writes both.
field(?FIELD_PATH) -> field(?FIELD_PATH, object_path, object_path());
field(?FIELD_INTERFACE) -> field(?FIELD_INTERFACE, string, interface_name());
field(?FIELD_MEMBER) -> field(?FIELD_MEMBER, string, member_name());
field(?FIELD_ERROR_NAME) -> field(?FIELD_ERROR_NAME, string, error_name());
%% Zero is the serial of no message ("Message Format").
field(?FIELD_REPLY_SERIAL) -> field(?FIELD_REPLY_SERIAL, uint32, serial());
field(?FIELD_DESTINATION) -> field(?FIELD_DESTINATION, string, bus_name());
field(?FIELD_SENDER) -> field(?FIELD_SENDER, string, bus_name()).

field(Code, Type, Value) ->
    ?LET(V, Value, {Code, #dbus_variant{type = Type, value = V}}).

serial() ->
    integer(1, 4294967295).

%%%
%%% An encoder in both byte orders
%%%

-doc """
The bytes of a list of canonical values, in the byte order given.

`dbus_marshaller' only writes `$l', and what it reads in `$B' has to come from
somewhere. Written from the specification's "Marshalling basic types" and
"Marshalling containers" on top of `alignment/1' and `fixed_width/1', so that it
is an oracle of the little-endian bytes too. Of the marshaller it takes the text
of a signature, which has no byte order.
""".
encoded(Endian, Sig, Vs) ->
    encode_list(Endian, Sig, Vs, <<>>).

-doc "A whole signal with these arguments, and the fields that a signal requires.".
encoded_signal(Endian, Sig, Vs) ->
    Fields = [
        {?FIELD_PATH, #dbus_variant{type = object_path, value = <<"/a">>}},
        {?FIELD_INTERFACE, #dbus_variant{type = string, value = <<"a.b">>}},
        {?FIELD_MEMBER, #dbus_variant{type = string, value = <<"C">>}}
    ],
    encoded_message(Endian, #dbus_message{
        header = #dbus_header{type = ?TYPE_SIGNAL, serial = 1, fields = Fields},
        body_sig = Sig,
        body = Vs
    }).

-doc """
The bytes of a message of `message/0', in the byte order given.

The `SIGNATURE' field comes first, where `marshal_message/1' puts it, and is left
out with the body.
""".
encoded_message(Endian, #dbus_message{header = Header, body_sig = Sig, body = Vs}) ->
    #dbus_header{type = Type, flags = Flags, serial = Serial, fields = Fields} = Header,
    {SigFields, Body} =
        case Sig of
            undefined ->
                {[], <<>>};
            _ ->
                SigVariant = #dbus_variant{type = signature, value = sig_bin(Sig)},
                {[{?FIELD_SIGNATURE, SigVariant}], encoded(Endian, Sig, Vs)}
        end,
    HeaderBin = encoded(
        Endian,
        [byte, byte, byte, byte, uint32, uint32, {array, {struct, [byte, variant]}}],
        [
            Endian,
            Type,
            Flags,
            ?DBUS_VERSION_MAJOR,
            byte_size(Body),
            Serial,
            SigFields ++ Fields
        ]
    ),
    %% "The length of the header must be a multiple of 8", as a struct starts.
    <<(padded({struct, []}, HeaderBin))/binary, Body/binary>>.

%% `Acc' is everything written so far, so that its size is the position.
encode_list(Endian, Types, Vs, Acc) ->
    lists:foldl(
        fun({Type, V}, Acc1) -> encode(Endian, Type, V, Acc1) end, Acc, lists:zip(Types, Vs)
    ).

encode(Endian, boolean, true, Acc) ->
    encode(Endian, uint32, 1, Acc);
encode(Endian, boolean, false, Acc) ->
    encode(Endian, uint32, 0, Acc);
encode(Endian, Type, V, Acc) when Type =:= string; Type =:= object_path ->
    <<(encode(Endian, uint32, byte_size(V), Acc))/binary, V/binary, 0>>;
encode(_Endian, signature, V, Acc) ->
    <<Acc/binary, (byte_size(V)):8, V/binary, 0>>;
encode(Endian, variant, #dbus_variant{type = Type, value = V}, Acc) ->
    encode(Endian, Type, V, encode(Endian, signature, sig_bin(Type), Acc));
encode(Endian, {struct, Types}, V, Acc) ->
    encode_list(Endian, Types, tuple_to_list(V), padded({struct, Types}, Acc));
encode(Endian, {dict, KeyType, ValueType}, V, Acc) ->
    encode(Endian, {array, {struct, [KeyType, ValueType]}}, maps:to_list(V), Acc);
encode(Endian, {array, byte}, V, Acc) when is_binary(V) ->
    encode(Endian, {array, byte}, binary_to_list(V), Acc);
encode(Endian, {array, Type}, Vs, Acc) ->
    %% The length does not count the padding before the first element, which is
    %% there in an empty array too.
    Before = padded(uint32, Acc),
    First = padded(Type, <<Before/binary, 0:32>>),
    All = encode_list(Endian, [Type || _ <- Vs], Vs, First),
    LengthAt = byte_size(Before),
    <<_:LengthAt/binary, _:32, Rest/binary>> = All,
    <<(encode(Endian, uint32, byte_size(All) - byte_size(First), Before))/binary, Rest/binary>>;
encode(Endian, double, V, Acc) ->
    <<(padded(double, Acc))/binary, (ordered(Endian, double_bits(V)))/binary>>;
encode(Endian, Integer, V, Acc) ->
    Bits = fixed_width(Integer) * 8,
    <<(padded(Integer, Acc))/binary, (ordered(Endian, <<V:Bits/big>>))/binary>>.

%% IEEE 754, in big-endian: the sign, 11 bits of exponent and 52 of fraction. An exponent
%% of ones is an infinity with a fraction of zero, and a NaN with any other. The first bit
%% of the fraction makes a NaN quiet.
double_bits(nan) -> <<0:1, 2047:11, 1:1, 0:51>>;
double_bits(infinity) -> <<0:1, 2047:11, 0:52>>;
double_bits(neg_infinity) -> <<1:1, 2047:11, 0:52>>;
double_bits(V) -> <<V:64/float-big>>.

padded(Type, Acc) ->
    Size = byte_size(Acc),
    <<Acc/binary, 0:((align(Type, Size) - Size) * 8)>>.

ordered($B, Bin) -> Bin;
ordered($l, Bin) -> list_to_binary(lists:reverse(binary_to_list(Bin))).

%%%
%%% Spec figures
%%%

-doc """
A worked example from the specification: `{Signature, Values, Endian, Bytes}'.

`Bytes' is the encoding the D-Bus authors wrote down, so it is an oracle by
definition -- the only one in this suite that no part of `dbus_marshaller'
contributed to. `Values' is what `marshal_list/2' is given; what unmarshalling
gives back is `canon_list/2' of it.

The two big-endian figures are the specification's own; the little-endian
transcription beside each is the same figure with the byte order of every
numeric field reversed, since `dbus_marshaller' only ever writes `$l' and the
encoding direction could not be checked otherwise.
""".
spec_figure() ->
    union([
        %% Marshalling basic types: the strings `foo', `+' and `bar' in
        %% sequence from a multiple of 8, little-endian, with two bytes of
        %% padding before the third length word.
        {[string, string, string], [<<"foo">>, <<"+">>, <<"bar">>], $l, <<
            16#03,
            16#00,
            16#00,
            16#00,
            $f,
            $o,
            $o,
            16#00,
            16#01,
            16#00,
            16#00,
            16#00,
            $+,
            16#00,
            16#00,
            16#00,
            16#03,
            16#00,
            16#00,
            16#00,
            $b,
            $a,
            $r,
            16#00
        >>},
        %% Marshalling containers: an array holding only the 64-bit integer 5,
        %% big-endian, from a multiple of 8. Four bytes of padding between the
        %% length word and the element, which n does not count.
        {[{array, int64}], [[5]], $B, <<
            16#00,
            16#00,
            16#00,
            16#08,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#05
        >>},
        {[{array, int64}], [[5]], $l, <<
            16#08,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#05,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00
        >>},
        %% Marshalling containers: a variant holding the 64-bit integer 5,
        %% big-endian, from a multiple of 8. The variant itself needs no
        %% padding; the value inside it needs five bytes.
        {[variant], [#dbus_variant{type = uint64, value = 5}], $B, <<
            16#01,
            $t,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#05
        >>},
        {[variant], [#dbus_variant{type = uint64, value = 5}], $l, <<
            16#01,
            $t,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#05,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00,
            16#00
        >>}
    ]).

%%%
%%% Corruption
%%%

-doc """
A binary with bytes overwritten and its tail cut off at an arbitrary point.

The shapes a real peer produces when it is buggy or hostile, and the ones a
`binary()' almost never reaches: random bytes are rejected by the first length
or type code they meet, so nothing past that is ever exercised without starting
from something valid.

`Bin' must be non-empty.
""".
corrupted(Bin) ->
    ?LET(
        {Damaged, Cut},
        {overwritten(Bin, 0), integer(0, byte_size(Bin))},
        binary:part(Damaged, 0, Cut)
    ).

-doc """
A binary of the same length, with bytes overwritten at `From' and after it.

`Bin' must be longer than `From'.
""".
overwritten(Bin, From) ->
    ?LET(
        Overwrites,
        list({integer(From, byte_size(Bin) - 1), integer(0, 255)}),
        lists:foldl(fun overwrite/2, Bin, Overwrites)
    ).

overwrite({Index, Byte}, Bin) ->
    <<Head:Index/binary, _:8, Tail/binary>> = Bin,
    <<Head/binary, Byte:8, Tail/binary>>.
