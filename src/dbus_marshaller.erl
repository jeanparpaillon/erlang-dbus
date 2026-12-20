-module(dbus_marshaller).
-moduledoc """
D-Bus binary format (un)marshaling.

See [D-Bus
Specification](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-marshaling).
""".

-include("dbus.hrl").

-elvis([
    {elvis_style, export_used_types, #{ignore => [dbus_marshaller]}},
    {elvis_style, dont_repeat_yourself, #{
        ignore => [
            {dbus_marshaller, marshal_byte_array, 2},
            {dbus_marshaller, marshal_array, 4},
            {dbus_marshaller, unmarshal_dict_test, 0},
            {dbus_marshaller, marshall_string_test_, 0}
        ]
    }}
]).

%% `marshal_dict/5' also accepts a legacy `dict:dict()', recognised by its tag
%% because that is all a guard can test. That narrows the argument to `tuple()',
%% never to the opaque `dict:dict()', so the `dict:to_list/1' call is reported as an
%% opacity violation that no rewriting of the clause can avoid.
-dialyzer({no_opaque, [marshal_dict/5]}).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

%% The public API always encodes a whole message from position 0 and offers no
%% way to encode or decode a bare value list, so the signature, alignment and
%% offset laws cannot be stated through it. These exports let
%% `test/prop_dbus_marshaller.erl' and `test/dbus_marshaller_gen.erl' reach the
%% functions those laws are about.
-export([
    marshal/3,
    marshal_list/2,
    marshal_signature/1,
    unmarshal/4,
    unmarshal_tuple/3
]).
-endif.

%% api
-export([
    marshal_message/1,
    message_size/1,
    unmarshal_data/1,
    unmarshal_data/2,
    unmarshal_signature/1,
    unmarshal_typed_args/3,
    signature_bytes/1
]).

%% What a header starts with: its endianness, the type of the message, its flags, the
%% version of the protocol, the length of the body and the serial. The fields come next,
%% an array of `(yv)' whose length is at 12 and whose first item is at
%% `?FIXED_HEADER_SIZE', a multiple of 8 as the alignment of a struct wants.
-define(HEADER_SIGNATURE, [byte, byte, byte, byte, uint32, uint32]).
-define(HEADER_FIELDS_TYPE, {array, {struct, [byte, variant]}}).
-define(HEADER_FIELDS_LENGTH, 12).

%% The limits the specification's "Valid Signatures" section puts on the
%% signature language. The length is not a decorative one: a signature is
%% marshalled with its length in a single byte, so a 256-byte signature could
%% not be read back.
-define(SIGNATURE_MAX_LENGTH, 255).
-define(SIGNATURE_MAX_ARRAY_DEPTH, 32).
-define(SIGNATURE_MAX_STRUCT_DEPTH, 32).
-define(SIGNATURE_MAX_DEPTH, 64).

%% "Use of variants must not cause a total message depth to be larger than 64,
%% including other container types such as structures", and an array is at most "2 to
%% the 26th power" bytes long -- Marshalling containers.
-define(MAX_DEPTH, 64).
-define(MAX_ARRAY_LENGTH, 67108864).

%% "2 to the 27th power", header included -- Message Format.
-define(MAX_MESSAGE_LENGTH, 134217728).

%% What comes before the header fields, their length included, and says how long the message
%% is -- Message Format.
-define(FIXED_HEADER_SIZE, 16).

%% How much of a value that is not valid is in the reason of the error.
-define(EXCERPT_LENGTH, 64).

%% "Implementations should not send messages with this path", nor with this interface
%% -- Header Fields. They are for what a library tells its own process.
-define(RESERVED_PATH, <<"/org/freedesktop/DBus/Local">>).
-define(RESERVED_INTERFACE, <<"org.freedesktop.DBus.Local">>).

%% The bits of the doubles that are no Erlang float: an exponent of ones, and a
%% fraction that is zero for an infinity. The NaN is the quiet one.
-define(DOUBLE_NAN, 16#7FF8000000000000).
-define(DOUBLE_INFINITY, 16#7FF0000000000000).
-define(DOUBLE_NEG_INFINITY, 16#FFF0000000000000).

-type signature_error() ::
    too_long
    | {too_deep, array | struct | total}
    | {bad_type_code, byte()}
    %% The type code read from a signature, or the type given to encode.
    | {bad_dict_key, byte() | dbus_type()}
    | {unbalanced, byte()}
    | {trailing, binary()}
    | empty_struct
    | dict_entry_outside_array
    | {dict_entry_arity, byte()}.

-type error() ::
    invalid_serial
    | invalid_type
    | dbus_valid:header_error()
    | {message_too_long, pos_integer()}
    | {marshaling, dbus_type(), term()}
    | {unmarshaling, dbus_type(), binary()}
    | {array_too_long, pos_integer()}
    | {array_overrun, pos_integer()}
    | too_deep
    | {bad_signature, signature_error()}
    | {too_many_fds, non_neg_integer()}
    | dbus_parse_error
    | body_parse_error
    | bad_header
    | term().

-export_type([error/0]).

%%%
%%% API
%%%

-doc """
Encode a message.

Encodes a `dbus_message:t()` into an iolist, including any padding that may be
required. Such a marshalled message is ready to send through a socket onto D-Bus.

The `SIGNATURE` and `UNIX_FDS` header fields are synthesised here, from the body
signature and from `#dbus_message.fds`; a caller sets neither. The descriptors
themselves stay on the record -- what is returned is bytes, and it is
`m:dbus_connection` that hands both to the transport.

What the specification forbids to send is refused: the bus would close the
connection for it. It is raised as an `error`, whose reason is one of these:

- `invalid_type` and `invalid_serial`: the type of the message, or its serial, is 0.
- `{bad_header_field, Code}`: a field that has the wrong type or a value that is not
  valid, is given twice, or is not for a caller to set. A name over 255 bytes is one, and
  so are the code 0 and the reserved path and interface `org.freedesktop.DBus.Local`.
- `{missing_header_field, Code}`: a field that the type of the message requires.
- `{bad_signature, _}`: the types of the body make no valid signature.
- `{invalid_parameters, Types}`: a value of the body is not of its type. This is also for a
  string that is not UTF-8 or that holds a nul byte, an object path or a signature that is
  not one, an array over 64 MiB, and containers nested deeper than 64, variants included.
- `{too_many_fds, N}`: more descriptors than a message may carry.
- `{message_too_long, Size}`: more than 128 MiB, header included.
- `{marshaling, Type, Value}`: a value of the header that is in none of the above.

A header field whose code the specification does not define is sent as it is.

The message is written in little-endian, and in version 1 of the protocol, whatever its
header says of the two. The header of a message that was received says how *that* message
came, which may be in big-endian.

A variant carries its type with it. It is stated with
`#dbus_variant{type = Type, value = Value}`, or chosen from a bare value:

| Value | Type |
|---|---|
| `true`, `false` | `boolean` |
| any other atom, a binary | `string` |
| a float | `double` |
| a negative integer | the first of `int16`, `int32` and `int64` that holds it |
| any other integer | `uint16` below 32768, then `uint32`, then `uint64` |
| a tuple | a struct, each field typed by this table |
| a `#dbus_variant{}` inside of a tuple | `variant` |

Bytes that are not text need their type, `{array, byte}`: without it they are
refused, or sent as a string when they happen to be a valid one.

```erlang
#dbus_variant{type = {array, byte}, value = <<255, 0>>}
```

A map and a list have no type of their own. That of the keys of a map would be a
guess, and a list may be text or an array: `[]` is both. They are refused, and so
is the empty tuple, a struct having at least one field. State the type of a map or
of a list, and write text as a binary:

```erlang
#dbus_variant{type = {dict, string, variant}, value = #{<<"k">> => 1}}
#dbus_variant{type = {array, string}, value = [<<"a">>, <<"b">>]}
```

A `double` is a float, an integer, or one of the atoms `nan`, `infinity` and
`neg_infinity`, for the values Erlang has no float for. They need their type in a
variant, where a bare atom is a string:

```erlang
#dbus_variant{type = double, value = nan}
```
""".
-spec marshal_message(dbus_message()) -> binary().
marshal_message(#dbus_message{header = #dbus_header{type = ?TYPE_INVALID}}) ->
    error(invalid_type);
marshal_message(#dbus_message{header = #dbus_header{serial = 0}}) ->
    error(invalid_serial);
marshal_message(#dbus_message{fds = Fds}) when length(Fds) > ?MAX_UNIX_FDS ->
    error({too_many_fds, length(Fds)});
marshal_message(#dbus_message{header = Header, body = undefined, fds = Fds}) ->
    Header1 = unix_fds_field(sent_header(Header), Fds),
    whole_message(Header1#dbus_header{size = 0}, []);
marshal_message(#dbus_message{header = Header, body_sig = Types, body = Content, fds = Fds}) ->
    Header1 = unix_fds_field(sent_header(Header), Fds),
    try marshal_list(Types, Content) of
        {Data, Pos} ->
            Signature = #dbus_variant{
                type = signature,
                value = marshal_signature(Types)
            },
            Header2 = Header1#dbus_header{
                fields = [{?FIELD_SIGNATURE, Signature} | Header1#dbus_header.fields],
                size = Pos
            },
            whole_message(Header2, Data)
    catch
        error:_Err ->
            error({invalid_parameters, Types})
    end.

-doc """
How many bytes there must be before it is of any use to decode `Data`.

`Data` starts where a message does, and `unmarshal_data/1,2` answered `more` for it. It is
the size of that message, or that of the fixed part of its header, which says it, when not
even that is there.
""".
-spec message_size(binary()) -> pos_integer().
message_size(Data) when byte_size(Data) < ?FIXED_HEADER_SIZE ->
    ?FIXED_HEADER_SIZE;
message_size(Data) ->
    {Header, Len} = fixed_header(Data),
    total_size(Header, Len).

-doc """
Decode messages, from a stream carrying no file descriptors.

Returns:

- `{ok, [dbus_message()], binary()}`: the messages that are complete, and the
  bytes after them, which may be the start of another one.
- `more`: not one message is complete yet. The length of a message is in its
  first 16 bytes, so this is said of bytes that are missing from it, and never of
  a message that is all here.
- `{error, error()}`: the first message is not valid, or does not decode. Waiting
  for more bytes would not mend it.

When valid messages come before one that is not, they are returned, and the bytes
after them start with the one that is not. Decoding those gives the error.

What the specification does not allow in a message is refused, as it is by
`marshal_message/1`: a type or a serial of 0, a string, a path, a signature or a name
that is not valid, a header field missing, given twice or of the wrong type, containers
nested deeper than 64, an array over 64 MiB and a message over 128 MiB. The sizes of the
message are read in its first 16 bytes, so that one too long is never waited for. An array
whose last item ends after the length that it gives is `{array_overrun, Bytes}`.

Two things are accepted that are not sent: the path and the interface
`org.freedesktop.DBus.Local`, and a key given twice in a dict, whose last value is kept.
""".
-spec unmarshal_data(binary()) ->
    {ok, Msgs :: [dbus_message()], Rest :: binary()}
    | {error, error()}
    | more.
unmarshal_data(Data) ->
    case unmarshal_data(Data, []) of
        {ok, Msgs, Rest, _Fds} -> {ok, Msgs, Rest};
        Other -> Other
    end.

-doc """
Decode messages, taking descriptors off a queue as they are framed.

`Fds` is the descriptors received so far and not yet claimed by a message, in
arrival order; the fourth element of the answer is what is left of it. Each
message takes the `UNIX_FDS` it declares off the front, into
`#dbus_message.fds`.

The extra answer over `unmarshal_data/1` is `more` for a message whose bytes are
all here but whose descriptors are not: they are in flight, and the next `recv`
completes it.

A message declaring more than 16 descriptors -- the per-message limit
`dbus-daemon` publishes as `max_message_unix_fds` -- is
`{error, {too_many_fds, N}}`, refused on the header before anything is taken off
the queue for it.
""".
-spec unmarshal_data(binary(), [non_neg_integer()]) ->
    {ok, Msgs :: [dbus_message()], Rest :: binary(), Fds :: [non_neg_integer()]}
    | {error, error()}
    | more.
unmarshal_data(Data, Fds) ->
    unmarshal_data(Data, Fds, []).

-doc """
Decode the arguments of a body a second time, with the type of each variant.

`BodyBin` is `#dbus_message.body_bin`: bytes `unmarshal_data/1,2` decoded
already, so that they are known to fit `Signature`. `dbus_message:get_typed_args/1`
is the function to call.
""".
-spec unmarshal_typed_args(Signature :: binary(), BodyBin :: binary(), endianness()) -> [term()].
unmarshal_typed_args(Signature, BodyBin, Endian) ->
    {ok, Types} = unmarshal_signature(Signature),
    {ok, Args, <<>>, _Pos} = unmarshal_tuple(Types, BodyBin, Endian, typed),
    tuple_to_list(Args).

%%%
%%% Priv
%%%
-doc """
Encode a signature.

Raises `{bad_signature, Reason}` for what a type may be that the specification
forbids on the wire: longer than 255 bytes once encoded, nested deeper than 32
arrays, 32 open parentheses or 64 in total, a struct with no field, or a dict
whose key is a container or a variant.
`unmarshal_signature/1` rejects the same language from the other side, so a
signature this function produces always parses back.
""".
-spec marshal_signature(dbus_type() | dbus_signature()) -> binary().
marshal_signature(Type) ->
    case check_signature(Type, 0, 0) of
        {error, Err} ->
            error(Err);
        ok ->
            Sig = iolist_to_binary(signature_bytes(Type)),
            case byte_size(Sig) > ?SIGNATURE_MAX_LENGTH of
                true -> error({bad_signature, too_long});
                false -> Sig
            end
    end.

-doc "Encode objects, given a signature.".
-spec marshal_list(dbus_signature(), term()) -> {iolist(), integer()}.
marshal_list(Types, Value) ->
    marshal_list(Types, Value, 0, []).

-doc """
Decode a signature.

The three answers are the ones `unmarshal_data/1` gives, and for the same
reason: the argument comes off a socket, so it is arbitrary bytes.

- `{ok, dbus_signature()}`: the whole binary is a list of single complete
  types.
- `more`: a well-formed signature, cut short.
- `{error, {bad_signature, Reason}}`: a shape the specification's
  "Valid Signatures" section forbids -- a byte that is not a type code, the
  `r` and `e` type codes that stand for STRUCT and DICT_ENTRY outside a
  signature, an unbalanced bracket, a dict entry outside an array or with the
  wrong number of fields, an empty struct, or a signature over 255 bytes or
  nested past 32 arrays, 32 parentheses or 64 in total.
""".
-spec unmarshal_signature(binary()) -> {ok, dbus_signature()} | {error, error()} | more.
unmarshal_signature(<<>>) ->
    {ok, []};
unmarshal_signature(Bin) when is_binary(Bin), byte_size(Bin) > ?SIGNATURE_MAX_LENGTH ->
    {error, {bad_signature, too_long}};
unmarshal_signature(Bin) when is_binary(Bin) ->
    case parse_types(Bin, 0, 0, []) of
        {ok, Signature, <<>>} -> {ok, Signature};
        {ok, _Signature, Rest} -> {error, {bad_signature, {trailing, Rest}}};
        more -> more;
        {error, _} = Err -> Err
    end.

%% The header with its fields as they are written, each of them valid.
%%
%% The fields are given their type and their form first, so that what is checked is
%% what is sent: a name may come as an atom or as a string, and a field without its
%% type.
sent_header(#dbus_header{type = Type, fields = Fields} = Header) ->
    Sent = [sent_field(Field) || Field <- Fields],
    case dbus_valid:header(Type, Sent) of
        ok -> Header#dbus_header{fields = Sent};
        {error, Reason} -> error(Reason)
    end.

%% `SIGNATURE' and `UNIX_FDS' say what comes with the header, which is written here:
%% those of a caller would be there twice, or announce what does not come.
sent_field({Code, _Value}) when Code =:= ?FIELD_SIGNATURE; Code =:= ?FIELD_UNIX_FDS ->
    error({bad_header_field, Code});
sent_field({Code, #dbus_variant{type = Type, value = Value} = Variant}) when
    Type =:= string; Type =:= object_path
->
    case text(Value) of
        Reserved when
            Code =:= ?FIELD_PATH, Reserved =:= ?RESERVED_PATH;
            Code =:= ?FIELD_INTERFACE, Reserved =:= ?RESERVED_INTERFACE
        ->
            error({bad_header_field, Code});
        Text ->
            {Code, Variant#dbus_variant{value = Text}}
    end;
sent_field({_Code, #dbus_variant{}} = Field) ->
    Field;
sent_field({Code, Value}) ->
    sent_field({Code, #dbus_variant{type = infer_type(Value), value = Value}}).

%% The forms that `marshal/3' takes a string in. A list that is no string is left as
%% it is, to be refused with its field.
text(Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
text(Value) when is_list(Value) ->
    try
        list_to_binary(Value)
    catch
        error:badarg -> Value
    end;
text(Value) ->
    Value.

%% The size is known before the body is copied behind the header.
whole_message(#dbus_header{size = BodySize} = Header, Body) ->
    HeaderBin = marshal_header(Header),
    case byte_size(HeaderBin) + BodySize of
        Size when Size > ?MAX_MESSAGE_LENGTH -> error({message_too_long, Size});
        _Size -> iolist_to_binary([HeaderBin, Body])
    end.

%% The header of `sent_header/1', with the two fields that are written here.
%%
%% The byte order and the version are those of what this module writes, and not the
%% record's, as the length of the body is not. The record may be the header of a message
%% that came in big-endian, given other fields and sent on: written as it is, the message
%% said `B' before bytes in the other order, and whoever read it closed the connection.
-spec marshal_header(dbus_header()) -> binary().
marshal_header(#dbus_header{fields = Fields} = Header) ->
    Start = [
        $l,
        Header#dbus_header.type,
        Header#dbus_header.flags,
        ?DBUS_VERSION_MAJOR,
        Header#dbus_header.size,
        Header#dbus_header.serial
    ],
    {Value, ?HEADER_FIELDS_LENGTH} = marshal_list(?HEADER_SIGNATURE, Start),
    {Items, Pos} = marshal_header_fields(Fields, ?FIXED_HEADER_SIZE, []),
    Length = Pos - ?FIXED_HEADER_SIZE,
    case Length > ?MAX_ARRAY_LENGTH of
        true -> error({marshaling, ?HEADER_FIELDS_TYPE, Fields});
        false -> ok
    end,
    Pad = pad(8, Pos),
    iolist_to_binary([Value, <<Length:32/little>>, Items, <<0:Pad>>]).

%% The array of the fields, item after item: what `marshal/3' writes for `a(yv)', by
%% another way.
%%
%% It is not written by `marshal/3' because of what a field holds. `dbus_valid:header/2'
%% has checked the text of each field that it has a rule for, with a rule that allows
%% less than "Valid Strings" does, and `marshal_basic/3' would check that text again. For
%% a signal with one string, that and the way through an array, a struct and a variant
%% were a third of the time `marshal_message/1' takes.
marshal_header_fields([], Pos, Res) ->
    {Res, Pos};
marshal_header_fields([{Code, Variant} | Fields], Pos, Res) ->
    Pad = pad(8, Pos),
    {Code1, Pos1} = marshal_basic(byte, Code, Pos + Pad div 8),
    {Value, Pos2} = marshal_header_field(Code, Variant, Pos1),
    marshal_header_fields(Fields, Pos2, [Res, <<0:Pad>>, Code1, Value]).

%% The text of a field is written as it is when a rule says what it is: the rule has
%% been applied, or the field is the `SIGNATURE' that `marshal_signature/1' made. A field
%% of a code that nobody knows has no rule, and may hold anything: it is checked as any
%% value is. Got wrong, a string that is not valid is sent, and the bus closes the
%% connection.
marshal_header_field(Code, #dbus_variant{type = Type, value = Value} = Variant, Pos) ->
    case header_text(Type) andalso dbus_valid:has_rule(Code) of
        true ->
            %% The signature of the variant takes three bytes: its length, the code of
            %% the type, and a nul.
            {Text, Pos1} = marshal_string(text_length(Type), Value, Pos + 3),
            {[1, text_code(Type), 0, Text], Pos1};
        false ->
            %% In an array and in a struct: two containers.
            marshal(variant, Variant, Pos, 2)
    end.

header_text(Type) ->
    Type =:= string orelse Type =:= object_path orelse Type =:= signature.

text_code(string) -> $s;
text_code(object_path) -> $o;
text_code(signature) -> $g.

%% The type of the length of a text: "Summary of types".
text_length(signature) -> byte;
text_length(_StringOrPath) -> uint32.

marshal_list([], [], Pos, Res) ->
    {Res, Pos};
marshal_list([Type | T], [Value | V], Pos, Res) ->
    {Res1, Pos1} = marshal(Type, Value, Pos),
    marshal_list(T, V, Pos1, [Res, Res1]).

-doc "Encode a value of a type, at a position of the message.".
-spec marshal(dbus_type(), term(), non_neg_integer()) -> {iodata(), non_neg_integer()}.
marshal(Type, Value, Pos) ->
    marshal(Type, Value, Pos, 0).

%% `Depth' is how many containers the value is in. The limits of a signature hold
%% within one, and each variant begins another: without a limit on their sum, a message
%% nests without end. An array, a struct and a variant count for one, and a dict for
%% two: it is an array of entries, and an entry nests as a struct does.
marshal({array, {struct, [_KeyType, _ValueType]} = SubType}, Value, Pos, Depth) when
    is_map(Value)
->
    marshal_array(SubType, maps:to_list(Value), Pos, Depth);
marshal({array, byte}, Value, Pos, Depth) when is_binary(Value), Depth < ?MAX_DEPTH ->
    marshal_byte_array(Value, Pos);
marshal({array, SubType}, Value, Pos, Depth) when is_list(Value) ->
    marshal_array(SubType, Value, Pos, Depth);
marshal({struct, _SubTypes} = Type, Value, Pos, Depth) when is_tuple(Value) ->
    marshal(Type, tuple_to_list(Value), Pos, Depth);
marshal({struct, SubTypes}, Value, Pos, Depth) when is_list(Value), Depth < ?MAX_DEPTH ->
    marshal_struct(SubTypes, Value, Pos, Depth + 1);
marshal({dict, KeyType, ValueType}, Value, Pos, Depth) ->
    marshal_dict(KeyType, ValueType, Value, Pos, Depth);
marshal(variant, Value, Pos, Depth) when Depth < ?MAX_DEPTH ->
    marshal_variant(Value, Pos, Depth + 1);
marshal(Type, #dbus_variant{type = Type, value = Value}, Pos, Depth) ->
    marshal(Type, Value, Pos, Depth);
marshal(Type, Value, Pos, _Depth) ->
    marshal_basic(Type, Value, Pos).

marshal_basic(string, Value, Pos) when is_atom(Value) ->
    marshal_basic(string, atom_to_binary(Value, utf8), Pos);
%% The bus disconnects whoever sends a string or a path it finds invalid, and the
%% names and the exports of the connection go with it. Refused here, it costs its
%% caller an error.
marshal_basic(string, Value, Pos) when is_binary(Value) ->
    case dbus_valid:string(Value) of
        true -> marshal_string(uint32, Value, Pos);
        false -> error({marshaling, string, Value})
    end;
marshal_basic(string, Value, Pos) when is_list(Value) ->
    marshal_basic(string, list_to_binary(Value), Pos);
marshal_basic(object_path, Value, Pos) when is_atom(Value) ->
    marshal_basic(object_path, atom_to_binary(Value, utf8), Pos);
marshal_basic(object_path, Value, Pos) when is_binary(Value) ->
    case dbus_valid:object_path(Value) of
        true -> marshal_string(uint32, Value, Pos);
        false -> error({marshaling, object_path, Value})
    end;
marshal_basic(object_path, Value, Pos) when is_list(Value) ->
    marshal_basic(object_path, list_to_binary(Value), Pos);
marshal_basic(signature, Value, Pos) when is_binary(Value) ->
    case dbus_valid:signature(Value) of
        true -> marshal_string(byte, Value, Pos);
        false -> error({marshaling, signature, Value})
    end;
marshal_basic(signature, Value, Pos) when is_list(Value) ->
    marshal_basic(signature, list_to_binary(Value), Pos);
marshal_basic(Type, Value, Pos) ->
    Written = written(Type, Value),
    Size = padding(Type),
    Pad = pad(Size, Pos),
    {<<0:Pad, Written:(Size * 8)/little>>, Pos + Pad div 8 + Size}.

%% What is written of a value whose type has one width, as an integer of that width: for
%% one value alone and for each item of an array.
%%
%% Each integer type takes the range "Summary of types" gives it, and nothing
%% else: the bit syntax that writes a value keeps its low bits without a word, so
%% one out of range would be sent as another number.
written(byte, Value) when is_integer(Value), Value >= 0, Value =< 255 ->
    Value;
written(boolean, true) ->
    1;
written(boolean, false) ->
    0;
written(int16, Value) when is_integer(Value), Value >= -32768, Value =< 32767 ->
    Value;
written(uint16, Value) when is_integer(Value), Value >= 0, Value =< 65535 ->
    Value;
written(int32, Value) when is_integer(Value), Value >= -2147483648, Value =< 2147483647 ->
    Value;
written(uint32, Value) when is_integer(Value), Value >= 0, Value =< 4294967295 ->
    Value;
written(int64, Value) when
    is_integer(Value), Value >= -9223372036854775808, Value =< 9223372036854775807
->
    Value;
written(uint64, Value) when is_integer(Value), Value >= 0, Value =< 18446744073709551615 ->
    Value;
%% An integer is made a float.
written(double, Value) when is_number(Value) ->
    <<Bits:64>> = <<Value:64/float>>,
    Bits;
%% IEEE 754 values that the bit syntax does not write. `unmarshal_double/1' is the
%% other direction.
written(double, nan) ->
    ?DOUBLE_NAN;
written(double, infinity) ->
    ?DOUBLE_INFINITY;
written(double, neg_infinity) ->
    ?DOUBLE_NEG_INFINITY;
%% "32-bit unsigned integer ... the index to the file descriptor in the array of
%% file descriptors that accompany the message" -- Summary of types. It is an
%% index and not a descriptor, which is what lets `marshal/3' stay stateless:
%% the descriptors ride on `#dbus_message.fds'.
written(unix_fd, Value) when is_integer(Value), Value >= 0, Value =< 4294967295 ->
    Value;
%% An item of an array may say its type.
written(Type, #dbus_variant{type = Type, value = Value}) ->
    written(Type, Value);
written(Type, Value) ->
    error({marshaling, Type, Value}).

%% The type a peer sees of a value given without one. The table is in the
%% documentation of `marshal_message/1'.
%%
%% A binary is a string, as it is in the rest of the API. Whether it is a valid one is
%% for `marshal/3' to say: choosing `{array, byte}' for the others would have the
%% type depend on the content.
infer_type(Value) when is_binary(Value) ->
    string;
infer_type(true) ->
    boolean;
infer_type(false) ->
    boolean;
infer_type(Value) when is_integer(Value), Value < 0 ->
    infer_int(Value);
infer_type(Value) when is_integer(Value), Value >= 0 ->
    infer_uint(Value);
infer_type(Value) when is_float(Value) ->
    double;
%% A tuple as well, so before the structs: its type is stated already.
infer_type(#dbus_variant{}) ->
    variant;
infer_type(Value) when is_tuple(Value) ->
    infer_struct(tuple_to_list(Value));
infer_type(Value) when is_atom(Value) ->
    string;
%% A map is one of these. The type of its keys would be a guess, and `a{vv}',
%% which says nothing of them, is no valid signature.
%%
%% So is a list. Taken for text, one of strings is joined into a string that nobody
%% wrote. Nothing in the value tells the two apart: `[]' is no string and no array
%% more than the other, and `[1, 2]' is text as well.
infer_type(Value) ->
    error({marshaling, variant, Value}).

infer_struct(Values) ->
    {struct, infer_struct(Values, [])}.

infer_struct([], Res) ->
    lists:reverse(Res);
infer_struct([Value | R], Res) ->
    infer_struct(R, [infer_type(Value) | Res]).

%% The first signed type that holds the value. The last clause of each function
%% has no bound: what no type holds is refused by `marshal/3'.
infer_int(Value) when Value >= -32768 ->
    int16;
infer_int(Value) when Value >= -2147483648 ->
    int32;
infer_int(_Value) ->
    int64.

%% `uint16' could hold twice as much. The type is what a peer sees of a bare
%% integer, so the choice is kept.
infer_uint(Value) when Value < 32768 ->
    uint16;
infer_uint(Value) when Value < 4294967296 ->
    uint32;
infer_uint(_Value) ->
    uint64.

marshal_variant(#dbus_variant{type = Type, value = Value}, Pos, Depth) ->
    {Value1, Pos1} = marshal_string(byte, marshal_signature(Type), Pos),
    {Value2, Pos2} = marshal(Type, Value, Pos1, Depth),
    {[Value1, Value2], Pos2};
marshal_variant(Value, Pos, Depth) ->
    marshal_variant(#dbus_variant{type = infer_type(Value), value = Value}, Pos, Depth).

marshal_string(LenType, Value, Pos) when is_binary(Value) ->
    Length = byte_size(Value),
    {Value1, Pos1} = marshal(LenType, Length, Pos),
    {[Value1, Value, 0], Pos1 + Length + 1}.

marshal_byte_array(Value, _Pos) when byte_size(Value) > ?MAX_ARRAY_LENGTH ->
    error({marshaling, {array, byte}, Value});
marshal_byte_array(Value, Pos) ->
    Pad = pad(uint32, Pos),
    Pos0 = Pos + Pad div 8,
    Pos1 = Pos0 + 4,
    Pad1 = pad(byte, Pos1),
    Pos1b = Pos1 + Pad1 div 8,
    Length = byte_size(Value),
    Pos2 = Pos1b + Length,
    {Value1, Pos1} = marshal(uint32, Length, Pos0),
    {[<<0:Pad>>, Value1, <<0:Pad1>>, Value], Pos2}.

marshal_array(SubType, Value, Pos, Depth) when Depth < ?MAX_DEPTH ->
    Pad = pad(uint32, Pos),
    Pos0 = Pos + Pad div 8,
    Pos1 = Pos0 + 4,
    Pad1 = pad(SubType, Pos1),
    Pos1b = Pos1 + Pad1 div 8,
    {Value2, Pos2} =
        case is_fixed_width(SubType) of
            true -> marshal_numbers(SubType, Value, Pos1b);
            false -> marshal_array_items(SubType, Value, Pos1b, Depth + 1, [])
        end,
    Length = Pos2 - Pos1b,
    case Length > ?MAX_ARRAY_LENGTH of
        true -> error({marshaling, {array, SubType}, Value});
        false -> ok
    end,
    {Value1, Pos1} = marshal(uint32, Length, Pos0),
    {[<<0:Pad>>, Value1, <<0:Pad1>>, Value2], Pos2};
marshal_array(SubType, Value, _Pos, _Depth) ->
    error({marshaling, {array, SubType}, Value}).

%% The first item is aligned, and so is each that follows: there is no padding between
%% items that are as wide as they are aligned.
marshal_numbers(Type, Values, Pos) ->
    Bits = padding(Type) * 8,
    Bin = <<<<(written(Type, Value)):Bits/little>> || Value <- Values>>,
    {Bin, Pos + byte_size(Bin)}.

marshal_array_items(_SubType, [], Pos, _Depth, Res) ->
    {Res, Pos};
marshal_array_items(SubType, [Value | R], Pos, Depth, Res) ->
    {Value1, Pos1} = marshal(SubType, Value, Pos, Depth),
    marshal_array_items(SubType, R, Pos1, Depth, [Res, Value1]).

marshal_dict(KeyType, ValueType, Value, Pos, Depth) when is_map(Value) ->
    marshal_array({struct, [KeyType, ValueType]}, maps:to_list(Value), Pos, Depth);
marshal_dict(KeyType, ValueType, Value, Pos, Depth) when is_list(Value) ->
    marshal_array({struct, [KeyType, ValueType]}, Value, Pos, Depth);
marshal_dict(KeyType, ValueType, Value, Pos, Depth) when element(1, Value) == dict ->
    marshal_array({struct, [KeyType, ValueType]}, dict:to_list(Value), Pos, Depth).

marshal_struct(SubTypes, Values, Pos, Depth) ->
    Pad = pad(8, Pos),
    {Values1, Pos1} = marshal_fields(SubTypes, Values, Pos + Pad div 8, Depth, []),
    case Pad of
        0 ->
            {Values1, Pos1};
        _ when Pad > 0 ->
            {[<<0:Pad>>, Values1], Pos1}
    end.

marshal_fields([], [], Pos, _Depth, Res) ->
    {Res, Pos};
marshal_fields([SubType | R], [Value | V], Pos, Depth, Res) ->
    {Value1, Pos1} = marshal(SubType, Value, Pos, Depth),
    marshal_fields(R, V, Pos1, Depth, [Res, Value1]).

marshal_struct_signature([], Res) ->
    Res;
marshal_struct_signature([SubType | R], Res) ->
    marshal_struct_signature(R, [Res, signature_bytes(SubType)]).

%% The encoding proper. `marshal_signature/1' is the checked entry point;
%% everything below it, and every recursive call, goes through here so that the
%% length and depth of a signature are checked once, at the top.
%%
%% Exported for `dbus_message:get_signature/1', which reads a message that may never
%% be sent: what is wrong with its signature is for `marshal_signature/1' to say.
-spec signature_bytes(dbus_type() | dbus_signature()) -> iolist().
signature_bytes(byte) ->
    "y";
signature_bytes(boolean) ->
    "b";
signature_bytes(int16) ->
    "n";
signature_bytes(uint16) ->
    "q";
signature_bytes(int32) ->
    "i";
signature_bytes(uint32) ->
    "u";
signature_bytes(int64) ->
    "x";
signature_bytes(uint64) ->
    "t";
signature_bytes(double) ->
    "d";
signature_bytes(unix_fd) ->
    "h";
signature_bytes(string) ->
    "s";
signature_bytes(object_path) ->
    "o";
signature_bytes(signature) ->
    "g";
signature_bytes({array, Type}) ->
    [$a, signature_bytes(Type)];
signature_bytes({struct, SubTypes}) ->
    ["(", marshal_struct_signature(SubTypes, []), ")"];
signature_bytes(variant) ->
    "v";
signature_bytes({dict, KeyType, ValueType}) ->
    KeySig = signature_bytes(KeyType),
    ValueSig = signature_bytes(ValueType),
    ["a{", KeySig, ValueSig, "}"];
signature_bytes([]) ->
    "";
signature_bytes([Type | R]) ->
    [signature_bytes(Type), signature_bytes(R)].

%% The rules of "Valid Signatures", walked over a type term before any of it is
%% written: the nesting limits, a struct has a field, the key of a dict is a
%% basic type. The parser holds the same rules, with the same reasons and the
%% same `check_depth/2', which is what makes the two directions agree on one
%% language. A bus closes the connection of whoever sends it another one.
check_signature([], _ADepth, _PDepth) ->
    ok;
check_signature([Type | R], ADepth, PDepth) ->
    case check_signature(Type, ADepth, PDepth) of
        ok -> check_signature(R, ADepth, PDepth);
        {error, _} = Err -> Err
    end;
check_signature({array, Type}, ADepth, PDepth) ->
    check_nested(ADepth + 1, PDepth, Type);
check_signature({struct, []}, _ADepth, _PDepth) ->
    {error, {bad_signature, empty_struct}};
check_signature({struct, SubTypes}, ADepth, PDepth) ->
    check_nested(ADepth, PDepth + 1, SubTypes);
check_signature({dict, KeyType, ValueType}, ADepth, PDepth) ->
    case is_basic_type(KeyType) of
        %% `a{kv}': one array code and one bracket pair.
        true -> check_nested(ADepth + 1, PDepth + 1, ValueType);
        false -> {error, {bad_signature, {bad_dict_key, KeyType}}}
    end;
check_signature(_Basic, _ADepth, _PDepth) ->
    ok.

check_nested(ADepth, PDepth, Sub) ->
    case check_depth(ADepth, PDepth) of
        ok -> check_signature(Sub, ADepth, PDepth);
        {error, _} = Err -> Err
    end.

%% The containers are tuples, and of the types written as an atom only the
%% variant is not basic.
is_basic_type(variant) -> false;
is_basic_type(Type) -> is_atom(Type).

check_depth(ADepth, _PDepth) when ADepth > ?SIGNATURE_MAX_ARRAY_DEPTH ->
    {error, {bad_signature, {too_deep, array}}};
check_depth(_ADepth, PDepth) when PDepth > ?SIGNATURE_MAX_STRUCT_DEPTH ->
    {error, {bad_signature, {too_deep, struct}}};
check_depth(ADepth, PDepth) when ADepth + PDepth > ?SIGNATURE_MAX_DEPTH ->
    %% Implied by the two caps above rather than reachable past them. It is
    %% stated because the specification states it separately: the total is the
    %% limit that matters if the two ever move apart.
    {error, {bad_signature, {too_deep, total}}};
check_depth(_ADepth, _PDepth) ->
    ok.

%%%
%%% Private unmarshaling
%%%
%% What comes before an invalid message is delivered: it was valid when it was sent, and
%% nothing after it changes that. So the invalid one is left in the rest, to be the error
%% of the next call.
unmarshal_data(Data, Fds, Acc) ->
    try unmarshal_message(Data, Fds) of
        {ok, #dbus_message{} = Msg, Rest, Fds1} ->
            unmarshal_data(Rest, Fds1, [Msg | Acc]);
        more when Acc =:= [] ->
            more;
        more ->
            {ok, lists:reverse(Acc), Data, Fds}
    catch
        error:Reason when Acc =:= [] ->
            {error, parse_error(Reason)};
        error:_Reason ->
            {ok, lists:reverse(Acc), Data, Fds}
    end.

%% Padding that is not zero, or a string without its nul byte, is a match that fails, and
%% its reason has all the bytes that are left. It is logged when the connection stops,
%% where a few megabytes take all the memory there is: a peer must not choose that.
parse_error({Failed, _Data}) when Failed =:= badmatch; Failed =:= case_clause ->
    dbus_parse_error;
parse_error(Reason) ->
    Reason.

unmarshal_message(<<>>, _Fds) ->
    more;
unmarshal_message(Data, Fds) when is_binary(Data) ->
    case unmarshal_header(Data) of
        more ->
            more;
        {ok, #dbus_header{endian = Endian} = Header, BodyBin, Rest} ->
            case take_fds(Header, Fds) of
                more ->
                    more;
                {MsgFds, Fds1} ->
                    Msg = #dbus_message{header = Header, fds = MsgFds},
                    unmarshal_message_body(Msg, BodyBin, Endian, Rest, Fds1)
            end
    end.

unmarshal_message_body(#dbus_message{header = Header} = Msg, BodyBin, Endian, Rest, Fds) ->
    case dbus_message:find_field(?FIELD_SIGNATURE, Header) of
        undefined ->
            case BodyBin of
                <<>> -> {ok, Msg, Rest, Fds};
                _ -> error(body_parse_error)
            end;
        Signature ->
            Body = unmarshal_body(Signature, BodyBin, Endian),
            BodyBin1 = typed_bytes(Body, Signature, BodyBin),
            {ok, Msg#dbus_message{body = Body, body_bin = BodyBin1}, Rest, Fds}
    end.

%% The bytes to keep for `unmarshal_typed_args/3'. `v' is the type code of a
%% variant and nothing else, so a signature without one has nothing in its body
%% that the decoded one does not say. Nor has a body that is not decoded.
typed_bytes(undefined, _Signature, _BodyBin) ->
    undefined;
typed_bytes(_Body, Signature, BodyBin) ->
    case binary:match(Signature, <<"v">>) of
        nomatch -> undefined;
        _Found -> BodyBin
    end.

%% The descriptors a message claims, taken off the front of the queue. The
%% count is checked against the per-message limit first, so a header claiming
%% more descriptors than may exist is refused rather than measured against the
%% queue.
take_fds(Header, Fds) ->
    case dbus_message:find_field(?FIELD_UNIX_FDS, Header) of
        undefined ->
            {[], Fds};
        N when N > ?MAX_UNIX_FDS ->
            error({too_many_fds, N});
        N ->
            case length(Fds) >= N of
                true -> lists:split(N, Fds);
                %% Byte-complete, descriptors still in flight.
                false -> more
            end
    end.

%% `UNIX_FDS' is synthesised from `#dbus_message.fds', the way `SIGNATURE' is
%% synthesised from the body signature: the count is a property of the message,
%% not something a caller states.
unix_fds_field(Header, []) ->
    Header;
unix_fds_field(#dbus_header{fields = Fields} = Header, Fds) ->
    Field = {?FIELD_UNIX_FDS, #dbus_variant{type = uint32, value = length(Fds)}},
    Header#dbus_header{fields = [Field | Fields]}.

%% `BodyBin' is the whole body, so `more' is not the caller's to see: a value that wants
%% more bytes than the body has does not fit it. The signature is that of a header which
%% was checked.
unmarshal_body(SigBin, BodyBin, Endian) ->
    {ok, Sig} = unmarshal_signature(SigBin),
    case unmarshal_tuple(Sig, BodyBin, Endian) of
        {ok, {}, <<>>, _Pos} -> undefined;
        {ok, {Body}, <<>>, _Pos} -> Body;
        {ok, Body, <<>>, _Pos} -> Body;
        _ShortOrLong -> error(body_parse_error)
    end.

%% Whether a message is complete is decided here and nowhere else, from its
%% first 16 bytes: the length of the body is at offset 4 and the length of the
%% header fields at offset 12 ("Message Format").
%%
%% Below here `more' only says that a value wants bytes its slice does not have.
%% That is an error, because the slice is all there will ever be: passed up as
%% `more', it would have the connection wait for bytes nobody is to send.
unmarshal_header(Bin) when byte_size(Bin) < ?FIXED_HEADER_SIZE ->
    more;
unmarshal_header(Bin) ->
    {Header, Len} = fixed_header(Bin),
    case total_size(Header, Len) of
        Total when byte_size(Bin) < Total -> more;
        _Total -> unmarshal_header_fields(Bin, Len, Header)
    end.

fixed_header(
    <<
        $l,
        Type,
        Flags,
        ?DBUS_VERSION_MAJOR,
        Size:32/little,
        Serial:32/little,
        Len:32/little,
        _/binary
    >>
) ->
    {#dbus_header{endian = $l, type = Type, flags = Flags, size = Size, serial = Serial}, Len};
fixed_header(
    <<$B, Type, Flags, ?DBUS_VERSION_MAJOR, Size:32/big, Serial:32/big, Len:32/big, _/binary>>
) ->
    {#dbus_header{endian = $B, type = Type, flags = Flags, size = Size, serial = Serial}, Len};
fixed_header(_Data) ->
    error(bad_header).

%% `Len' is the length of the header fields. It does not count the padding that takes the
%% header to a multiple of 8.
total_size(#dbus_header{type = ?TYPE_INVALID}, _Len) ->
    error(invalid_type);
total_size(#dbus_header{serial = 0}, _Len) ->
    error(invalid_serial);
total_size(_Header, Len) when Len > ?MAX_ARRAY_LENGTH ->
    error({array_too_long, Len});
total_size(#dbus_header{size = Size}, Len) ->
    case ?FIXED_HEADER_SIZE + Len + pad(8, ?FIXED_HEADER_SIZE + Len) div 8 + Size of
        Total when Total > ?MAX_MESSAGE_LENGTH -> error({message_too_long, Total});
        Total -> Total
    end.

%% The fields are cut out with their length word, which is where their array
%% starts: at 12, the position their alignment is counted from.
unmarshal_header_fields(Bin, Len, #dbus_header{endian = Endian, size = Size} = Header) ->
    Pad = pad(8, ?FIXED_HEADER_SIZE + Len),
    case Bin of
        <<_:?HEADER_FIELDS_LENGTH/binary, Array:(4 + Len)/binary, 0:Pad, Body:Size/binary,
            Rest/binary>> ->
            Fields = received_fields(Header#dbus_header.type, Array, Endian),
            {ok, Header#dbus_header{fields = Fields}, Body, Rest};
        _ ->
            error(bad_header)
    end.

%% The fields as the rest of the library reads them, without the types that they were
%% checked with.
%%
%% `valid_fields/3' reads them first, and leaves the text of a field that has a rule to
%% `dbus_valid:header/2': of a valid header it gives what `unmarshal_any_fields/3' gives,
%% in less time, and it fails on any other. That one is read again by the second, which
%% checks every value in the order of the bytes, and so says what is wrong as it did when
%% it was alone. The second reading costs nothing until a peer sends what is not valid, and
%% the connection is closed for it.
received_fields(Type, Array, Endian) ->
    try
        valid_fields(Type, Array, Endian)
    catch
        error:_ -> unmarshal_any_fields(Type, Array, Endian)
    end.

%% The fields of a header that is valid. Anything else fails a match here or below: what
%% the fault is called is not said by this reading.
valid_fields(Type, <<_Length:4/binary, Items/binary>>, Endian) ->
    Fields = unmarshal_valid_fields(Items, ?FIXED_HEADER_SIZE, Endian, []),
    ok = dbus_valid:header(Type, Fields),
    bare_fields(Fields).

%% Every value is checked as it is read, as any value of a body is, and the fields
%% afterwards.
unmarshal_any_fields(Type, Array, Endian) ->
    Fields =
        case unmarshal(?HEADER_FIELDS_TYPE, Array, ?HEADER_FIELDS_LENGTH, Endian, outer, 0) of
            {ok, Read, <<>>, _Pos} -> Read;
            more -> error(bad_header)
        end,
    case dbus_valid:header(Type, Fields) of
        ok -> bare_fields(Fields);
        {error, Reason} -> error(Reason)
    end.

bare_fields(Fields) ->
    [{Code, Value} || {Code, #dbus_variant{value = Value}} <- Fields].

%% The items of the array, read as `unmarshal/6' reads an `a(yv)' but for the text of a
%% field that `dbus_valid:header/2' has a rule for. It is taken as it is: "Valid Strings"
%% allows whatever the rule allows, so that the rule is the one check that it needs.
unmarshal_valid_fields(<<>>, _Pos, _Endian, Acc) ->
    lists:reverse(Acc);
unmarshal_valid_fields(Data, Pos, Endian, Acc) ->
    Pad = pad(8, Pos),
    <<0:Pad, Code, Data1/binary>> = Data,
    {ok, Variant, Data2, Pos2} = unmarshal_valid_field(Code, Data1, Pos + Pad div 8 + 1, Endian),
    unmarshal_valid_fields(Data2, Pos2, Endian, [{Code, Variant} | Acc]).

%% A variant whose signature is one of the three types of text, in a field that has a
%% rule. Any other is read as a variant is, at the depth of one that is in an array and
%% in a struct.
unmarshal_valid_field(Code, <<1, TypeCode, 0, Data/binary>> = Variant, Pos, Endian) when
    TypeCode =:= $s; TypeCode =:= $o; TypeCode =:= $g
->
    case dbus_valid:has_rule(Code) of
        true ->
            Type = text_type(TypeCode),
            {ok, Text, Data1, Pos1} = unmarshal_string(text_length(Type), Data, Pos + 3, Endian),
            {ok, #dbus_variant{type = Type, value = Text}, Data1, Pos1};
        false ->
            unmarshal(variant, Variant, Pos, Endian, outer, 2)
    end;
unmarshal_valid_field(_Code, Variant, Pos, Endian) ->
    unmarshal(variant, Variant, Pos, Endian, outer, 2).

text_type($s) -> string;
text_type($o) -> object_path;
text_type($g) -> signature.

%% The signature of a variant, which the specification restricts to a single
%% complete type. Only `unmarshal/4' calls this, off a signature already read
%% from the wire, so a bad one raises and `unmarshal_data/1' turns it into
%% `{error, _}' like any other malformed body.
unmarshal_single_type(<<>>) ->
    empty;
unmarshal_single_type(Bin) when is_binary(Bin) ->
    case parse_type(Bin, 0, 0) of
        {ok, Type, <<>>} -> {ok, Type};
        {ok, _Type, _Rest} -> error({unmarshaling, signature, Bin});
        more -> more;
        {error, Err} -> error(Err)
    end.

%% `Variants' is what a variant decodes to: its `bare' value, or the `#dbus_variant{}'
%% that says its type too when they are `typed'. With `outer' only those that are in no
%% other are typed: the fields of a header are checked with their types, and what they
%% hold is given as it is in a body.
%%
%% `Depth' is how many containers the value is in, as it is for `marshal/4'. Only the
%% containers pass the two on.
unmarshal(Type, Data, Pos, Endian) ->
    unmarshal(Type, Data, Pos, Endian, bare, 0).

unmarshal(_, <<>>, _, _, _Variants, _Depth) ->
    more;
unmarshal(byte, Data, Pos, _, _Variants, _Depth) ->
    <<Value:8, Data1/binary>> = Data,
    {ok, Value, Data1, Pos + 1};
unmarshal(boolean, Data, Pos, Endian, _Variants, _Depth) ->
    case unmarshal(uint32, Data, Pos, Endian) of
        more -> more;
        {ok, 1, Data1, Pos1} -> {ok, true, Data1, Pos1};
        {ok, 0, Data1, Pos1} -> {ok, false, Data1, Pos1};
        {ok, _, _, _} -> error({unmarshaling, boolean, excerpt(Data)})
    end;
unmarshal(uint16, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_uint(2, Data, Pos, Endian);
unmarshal(uint32, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_uint(4, Data, Pos, Endian);
unmarshal(uint64, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_uint(8, Data, Pos, Endian);
unmarshal(int16, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_int(2, Data, Pos, Endian);
unmarshal(int32, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_int(4, Data, Pos, Endian);
unmarshal(int64, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_int(8, Data, Pos, Endian);
unmarshal(double, Data, Pos, Endian, _Variants, _Depth) ->
    case unmarshal_uint(8, Data, Pos, Endian) of
        more -> more;
        {ok, Bits, Data1, Pos1} -> {ok, unmarshal_double(Bits), Data1, Pos1}
    end;
unmarshal(unix_fd, Data, Pos, Endian, _Variants, _Depth) ->
    unmarshal_uint(4, Data, Pos, Endian);
unmarshal(signature, Data, Pos, Endian, _Variants, _Depth) ->
    valid(signature, unmarshal_string(byte, Data, Pos, Endian));
unmarshal(string, Data, Pos, Endian, _Variants, _Depth) ->
    valid(string, unmarshal_string(uint32, Data, Pos, Endian));
unmarshal(object_path, Data, Pos, Endian, _Variants, _Depth) ->
    valid(object_path, unmarshal_string(uint32, Data, Pos, Endian));
unmarshal({array, SubType}, Data, Pos, Endian, Variants, Depth) ->
    case unmarshal(uint32, Data, Pos, Endian) of
        more ->
            more;
        {ok, Length, Rest, NewPos} ->
            unmarshal_array(SubType, Length, Rest, NewPos, Endian, Variants, Depth)
    end;
%% Aligned to 8, which says where a struct starts and not how long it is: one
%% byte is a whole `(y)'.
unmarshal({struct, SubTypes}, Data, Pos, Endian, Variants, Depth) ->
    Pad = pad(8, Pos),
    case Data of
        _ when byte_size(Data) < Pad div 8 ->
            more;
        <<0:Pad, Data1/binary>> ->
            Pos1 = Pos + Pad div 8,
            case unmarshal_struct(SubTypes, Data1, [], Pos1, Endian, Variants, inside(Depth)) of
                more ->
                    more;
                {ok, Res, Data2, Pos2} ->
                    {ok, list_to_tuple(Res), Data2, Pos2}
            end
    end;
%% An array of entries, which nest as structs do. The last value of a key given twice is
%% kept: an implementation is "not required to reject" it.
unmarshal({dict, KeyType, ValueType}, Data, Pos, Endian, Variants, Depth) ->
    Entries = {array, {struct, [KeyType, ValueType]}},
    case unmarshal(Entries, Data, Pos, Endian, Variants, Depth) of
        more -> more;
        {ok, KVs, Data1, Pos1} -> {ok, maps:from_list(KVs), Data1, Pos1}
    end;
unmarshal(variant, Data, Pos, Endian, Variants, Depth) ->
    %% Not checked as a value of type `signature' is: this one is a single type.
    case unmarshal_string(byte, Data, Pos, Endian) of
        more ->
            more;
        {ok, _, <<>>, _} ->
            more;
        {ok, Signature, Data1, Pos1} ->
            case unmarshal_single_type(Signature) of
                more ->
                    more;
                {ok, Type} ->
                    case unmarshal(Type, Data1, Pos1, Endian, inner(Variants), inside(Depth)) of
                        more ->
                            more;
                        {ok, Value, Data2, Pos2} ->
                            {ok, variant(Variants, Type, Value), Data2, Pos2}
                    end
            end
    end.

variant(bare, _Type, Value) -> Value;
variant(_Typed, Type, Value) -> #dbus_variant{type = Type, value = Value}.

inner(outer) -> bare;
inner(Variants) -> Variants.

%% One container more, for the values that are in it. A value may be in 64 ("Marshalling
%% containers"), and is refused in one more.
inside(Depth) when Depth < ?MAX_DEPTH -> Depth + 1;
inside(_Depth) -> error(too_deep).

%% An array that is empty, or whose items are all of one width, is not counted, though
%% `marshal/4' counts it: libdbus does not look into it, so a bus lets such a message
%% through, and to refuse it would close the connection of whoever the bus sends it to.
inside_array(_SubType, 0, Depth) ->
    Depth;
inside_array(SubType, _Length, Depth) ->
    case is_fixed_width(SubType) of
        true -> Depth;
        false -> inside(Depth)
    end.

%% The reason has the start of the value only: the connection stops with it, which is
%% logged, and the peer chooses how long the value is.
valid(Type, {ok, Value, _Data, _Pos} = Decoded) ->
    case is_valid(Type, Value) of
        true -> Decoded;
        false -> error({unmarshaling, Type, excerpt(Value)})
    end;
valid(_Type, more) ->
    more.

excerpt(Value) ->
    binary:copy(binary:part(Value, 0, min(byte_size(Value), ?EXCERPT_LENGTH))).

is_valid(string, Value) -> dbus_valid:string(Value);
is_valid(object_path, Value) -> dbus_valid:object_path(Value);
is_valid(signature, Value) -> dbus_valid:signature(Value).

unmarshal_uint(Len, Data, _, _) when byte_size(Data) < Len ->
    more;
unmarshal_uint(Len, Data, Pos, Endian) ->
    Bitlen = Len * 8,
    Pad = pad(Len, Pos),
    {Value, Data1} =
        case Endian of
            $l ->
                <<0:Pad, V:Bitlen/little-unsigned, D/binary>> = Data,
                {V, D};
            $B ->
                <<0:Pad, V:Bitlen/big-unsigned, D/binary>> = Data,
                {V, D}
        end,
    Pos1 = Pos + Pad div 8 + Len,
    {ok, Value, Data1, Pos1}.

%% `float' matches neither a NaN nor an infinity. Both are valid, so that an error here
%% would let any process of the bus stop the connection. A NaN has many encodings: the
%% sign and the payload are not kept.
unmarshal_double(?DOUBLE_INFINITY) ->
    infinity;
unmarshal_double(?DOUBLE_NEG_INFINITY) ->
    neg_infinity;
unmarshal_double(Bits) ->
    case <<Bits:64>> of
        <<Value:64/float>> -> Value;
        _ -> nan
    end.

unmarshal_int(Len, Data, _, _) when byte_size(Data) < Len ->
    more;
unmarshal_int(Len, Data, Pos, Endian) ->
    Bitlen = Len * 8,
    Pad = pad(Len, Pos),
    {Value, Data1} =
        case Endian of
            $l ->
                <<0:Pad, V:Bitlen/little-signed, D/binary>> = Data,
                {V, D};
            $B ->
                <<0:Pad, V:Bitlen/big-signed, D/binary>> = Data,
                {V, D}
        end,
    Pos1 = Pos + Pad div 8 + Len,
    {ok, Value, Data1, Pos1}.

%%%
%%% Signature parsing
%%%
%%% The signature language of the specification's "Valid Signatures" section,
%%% parsed by descent. Three properties are the point of it:
%%%
%%% - it is total. The bytes come from a peer, so anything the language
%%%   forbids is `{error, _}' and a well-formed signature cut short is `more';
%%%   neither raises.
%%% - it accepts nothing the encoder cannot produce. That is what excludes the
%%%   `r' and `e' type codes -- reserved for STRUCT and DICT_ENTRY inside an
%%%   implementation, and forbidden in a signature, where the brackets are used
%%%   instead -- along with unbalanced brackets, empty structs, dict entries
%%%   outside an array and dict entries with a container key.
%%% - depth is counted down the descent and checked with `check_depth/2', the
%%%   function the encoder walks a type term with, so both directions cap
%%%   nesting at the same place.
%%%
%%% `ADepth' counts array type codes, `PDepth' open parentheses and open curly
%%% brackets.

%% A list of single complete types, to the end of the input. A closing bracket
%% reaching here has no opening one -- a container consumes its own -- and
%% `parse_type/3' rejects it as unbalanced.
parse_types(<<>>, _ADepth, _PDepth, Acc) ->
    {ok, lists:reverse(Acc), <<>>};
parse_types(Bin, ADepth, PDepth, Acc) ->
    case parse_type(Bin, ADepth, PDepth) of
        {ok, Type, Rest} -> parse_types(Rest, ADepth, PDepth, [Type | Acc]);
        more -> more;
        {error, _} = Err -> Err
    end.

%% One single complete type. The depth a container adds is charged before its
%% contents are parsed, so a signature that is too deep is rejected as such
%% rather than by whatever it nests.
parse_type(<<>>, _ADepth, _PDepth) ->
    more;
parse_type(<<$a, ${, Rest/bits>>, ADepth, PDepth) ->
    %% A dict entry is only ever an array element, so this is the one place it
    %% can appear; `${' anywhere else is rejected below.
    case check_depth(ADepth + 1, PDepth + 1) of
        ok -> parse_dict(Rest, ADepth, PDepth);
        {error, _} = Err -> Err
    end;
parse_type(<<$a, Rest/bits>>, ADepth, PDepth) ->
    case check_depth(ADepth + 1, PDepth) of
        ok -> parse_array(Rest, ADepth, PDepth);
        {error, _} = Err -> Err
    end;
parse_type(<<$(, Rest/bits>>, ADepth, PDepth) ->
    case check_depth(ADepth, PDepth + 1) of
        ok -> parse_struct(Rest, ADepth, PDepth, []);
        {error, _} = Err -> Err
    end;
parse_type(<<$), _/bits>>, _ADepth, _PDepth) ->
    {error, {bad_signature, {unbalanced, $)}}};
parse_type(<<$}, _/bits>>, _ADepth, _PDepth) ->
    {error, {bad_signature, {unbalanced, $}}}};
parse_type(<<${, _/bits>>, _ADepth, _PDepth) ->
    {error, {bad_signature, dict_entry_outside_array}};
parse_type(<<C, Rest/bits>>, _ADepth, _PDepth) ->
    case type_code(C) of
        {ok, Type} -> {ok, Type, Rest};
        error -> {error, {bad_signature, {bad_type_code, C}}}
    end.

%% The element type of an array: exactly one single complete type. Parsing the
%% rest of the signature here instead is what made `aav' decode to
%% `{array, [{array, variant}]}', an element type that is a list.
parse_array(Bin, ADepth, PDepth) ->
    case parse_type(Bin, ADepth + 1, PDepth) of
        {ok, Type, Rest} -> {ok, {array, Type}, Rest};
        more -> more;
        {error, _} = Err -> Err
    end.

%% The body of a struct: one or more single complete types, then `)'.
parse_struct(<<>>, _ADepth, _PDepth, _Acc) ->
    more;
parse_struct(<<$), _Rest/bits>>, _ADepth, _PDepth, []) ->
    {error, {bad_signature, empty_struct}};
parse_struct(<<$), Rest/bits>>, _ADepth, _PDepth, Acc) ->
    {ok, {struct, lists:reverse(Acc)}, Rest};
parse_struct(<<$}, _/bits>>, _ADepth, _PDepth, _Acc) ->
    {error, {bad_signature, {unbalanced, $}}}};
parse_struct(Bin, ADepth, PDepth, Acc) ->
    case parse_type(Bin, ADepth, PDepth + 1) of
        {ok, Type, Rest} -> parse_struct(Rest, ADepth, PDepth, [Type | Acc]);
        more -> more;
        {error, _} = Err -> Err
    end.

%% The body of a dict entry, `a{' already consumed: a basic key, one value
%% type, then `}'. The key may not be a container, and there may not be a
%% third field.
parse_dict(<<>>, _ADepth, _PDepth) ->
    more;
parse_dict(<<C, Rest/bits>>, ADepth, PDepth) ->
    case basic_type_code(C) of
        {ok, KeyType} -> parse_dict_value(Rest, KeyType, ADepth, PDepth);
        error -> {error, {bad_signature, {bad_dict_key, C}}}
    end.

parse_dict_value(Bin, KeyType, ADepth, PDepth) ->
    case parse_type(Bin, ADepth + 1, PDepth + 1) of
        {ok, ValueType, Rest} -> parse_dict_end(Rest, KeyType, ValueType);
        more -> more;
        {error, _} = Err -> Err
    end.

parse_dict_end(<<>>, _KeyType, _ValueType) ->
    more;
parse_dict_end(<<$}, Rest/bits>>, KeyType, ValueType) ->
    {ok, {dict, KeyType, ValueType}, Rest};
parse_dict_end(<<C, _/bits>>, _KeyType, _ValueType) ->
    {error, {bad_signature, {dict_entry_arity, C}}}.

%% The type codes that stand for a complete type on their own. `a', `(' and
%% `{' are containers and handled above; `r' and `e' are not signature type
%% codes at all.
type_code($y) -> {ok, byte};
type_code($b) -> {ok, boolean};
type_code($n) -> {ok, int16};
type_code($q) -> {ok, uint16};
type_code($i) -> {ok, int32};
type_code($u) -> {ok, uint32};
type_code($x) -> {ok, int64};
type_code($t) -> {ok, uint64};
type_code($d) -> {ok, double};
type_code($h) -> {ok, unix_fd};
type_code($s) -> {ok, string};
type_code($o) -> {ok, object_path};
type_code($g) -> {ok, signature};
type_code($v) -> {ok, variant};
type_code(_C) -> error.

%% A dict key must be basic, which among the codes above means anything but a
%% variant.
basic_type_code($v) -> error;
basic_type_code(C) -> type_code(C).

unmarshal_struct([], Data, Acc, Pos, _, _, _) ->
    {ok, lists:reverse(Acc), Data, Pos};
unmarshal_struct([SubType | S], Data, Acc, Pos, Endian, Variants, Depth) ->
    case unmarshal(SubType, Data, Pos, Endian, Variants, Depth) of
        more ->
            more;
        {ok, Value, Data1, Pos1} ->
            unmarshal_struct(S, Data1, [Value | Acc], Pos1, Endian, Variants, Depth)
    end.

unmarshal_array(_SubType, Length, _Data, _Pos, _, _, _) when Length > ?MAX_ARRAY_LENGTH ->
    error({array_too_long, Length});
%% Bytes are what a large message most often holds: they are a part of it, and not a list of
%% integers, each 16 times the size of what it says.
unmarshal_array(byte, Length, Data, Pos, _Endian, _Variants, _Depth) ->
    case Data of
        <<Bytes:Length/binary, Rest/binary>> -> {ok, Bytes, Rest, Pos + Length};
        _ -> more
    end;
unmarshal_array(SubType, Length, Data, Pos, Endian, Variants, Depth) ->
    Pad = pad(padding(SubType), Pos),
    case byte_size(Data) < Pad / 8 of
        true ->
            more;
        false ->
            <<0:Pad, Rest/binary>> = Data,
            First = Pos + Pad div 8,
            case is_array_of_numbers(SubType, Length, Rest, Endian) of
                true ->
                    <<Array:Length/binary, Rest1/binary>> = Rest,
                    {ok, unmarshal_numbers(SubType, Array, Endian), Rest1, First + Length};
                false ->
                    Depth1 = inside_array(SubType, Length, Depth),
                    unmarshal_items(SubType, Length, Rest, [], First, Endian, Variants, Depth1)
            end
    end.

%% Whether the items can be read without looking at each for what may be wrong with it. Of
%% an array that is not valid, `unmarshal_items/8' says why, as it does of any other.
is_array_of_numbers(boolean, Length, Data, Endian) ->
    is_array_of_numbers(uint32, Length, Data, Endian) andalso
        [] =:= [V || V <- unsigned(32, binary:part(Data, 0, Length), Endian), V > 1];
is_array_of_numbers(Type, Length, Data, _Endian) ->
    is_fixed_width(Type) andalso
        Length rem padding(Type) =:= 0 andalso
        byte_size(Data) >= Length.

%% Each item has the type, the width and the byte order of the one before it, and no padding
%% ahead of it. Read by `unmarshal/6', it takes 20 times as long.
unmarshal_numbers(boolean, Bin, Endian) ->
    [V =:= 1 || V <- unsigned(32, Bin, Endian)];
unmarshal_numbers(double, Bin, Endian) ->
    [unmarshal_double(V) || V <- unsigned(64, Bin, Endian)];
unmarshal_numbers(Type, Bin, Endian) when Type =:= int16; Type =:= int32; Type =:= int64 ->
    signed(padding(Type) * 8, Bin, Endian);
unmarshal_numbers(Type, Bin, Endian) ->
    unsigned(padding(Type) * 8, Bin, Endian).

unsigned(Bits, Bin, $l) -> [V || <<V:Bits/little-unsigned>> <= Bin];
unsigned(Bits, Bin, $B) -> [V || <<V:Bits/big-unsigned>> <= Bin].

signed(Bits, Bin, $l) -> [V || <<V:Bits/little-signed>> <= Bin];
signed(Bits, Bin, $B) -> [V || <<V:Bits/big-signed>> <= Bin].

%% `Length' is what is left of "the n bytes of the array elements" -- Marshalling
%% containers. An item that ends after them is in no array, and what follows it would be
%% read from the wrong place. It is refused by name, and at once: left to a guard, the
%% reason was `function_clause', which reads as a fault of this module.
unmarshal_items(_SubType, 0, Data, Acc, Pos, _, _, _) ->
    {ok, lists:reverse(Acc), Data, Pos};
unmarshal_items(_SubType, Length, _Data, _Acc, _Pos, _, _, _) when Length < 0 ->
    error({array_overrun, -Length});
unmarshal_items(SubType, Length, Data, Acc, Pos, Endian, Variants, Depth) ->
    case unmarshal(SubType, Data, Pos, Endian, Variants, Depth) of
        more ->
            more;
        {ok, Value, Data1, Pos1} ->
            Left = Length - (Pos1 - Pos),
            unmarshal_items(SubType, Left, Data1, [Value | Acc], Pos1, Endian, Variants, Depth)
    end.

unmarshal_tuple(Types, Data, Endian) ->
    unmarshal_tuple(Types, Data, Endian, bare).

unmarshal_tuple(Types, Data, Endian, Variants) when is_list(Types), is_binary(Data) ->
    unmarshal_tuple(Types, Data, [], 0, Endian, Variants).

unmarshal_tuple([], Rest, Acc, Pos, _, _) ->
    {ok, list_to_tuple(lists:reverse(Acc)), Rest, Pos};
unmarshal_tuple([Type | T], Data, Acc, Pos, Endian, Variants) ->
    case unmarshal(Type, Data, Pos, Endian, Variants, 0) of
        more ->
            more;
        {ok, Value, Rest, Pos1} ->
            unmarshal_tuple(T, Rest, [Value | Acc], Pos1, Endian, Variants)
    end.

unmarshal_string(LenType, Data, Pos, Endian) ->
    case unmarshal(LenType, Data, Pos, Endian) of
        more ->
            more;
        %% `Length' counts the characters; the NUL terminator is on the wire
        %% too, so `Length' bytes present is still a truncated string.
        {ok, Length, Data1, _} when byte_size(Data1) =< Length ->
            more;
        {ok, Length, Data1, Pos1} ->
            <<String:Length/binary, 0, Data2/binary>> = Data1,
            Pos2 = Pos1 + Length + 1,
            {ok, String, Data2, Pos2}
    end.

%%%
%%% Priv common
%%%
%% The types whose values all have one width, which is also what they are aligned to: see
%% `padding/1', and the table of "Marshalling basic types".
is_fixed_width(byte) -> true;
is_fixed_width(boolean) -> true;
is_fixed_width(int16) -> true;
is_fixed_width(uint16) -> true;
is_fixed_width(int32) -> true;
is_fixed_width(uint32) -> true;
is_fixed_width(int64) -> true;
is_fixed_width(uint64) -> true;
is_fixed_width(double) -> true;
is_fixed_width(unix_fd) -> true;
is_fixed_width(_Type) -> false.

padding(byte) -> 1;
padding(boolean) -> 4;
padding(int16) -> 2;
padding(uint16) -> 2;
padding(int32) -> 4;
padding(uint32) -> 4;
padding(int64) -> 8;
padding(uint64) -> 8;
padding(double) -> 8;
padding(unix_fd) -> 4;
padding(string) -> 4;
padding(object_path) -> 4;
padding(signature) -> 1;
padding({array, _Type}) -> 4;
padding({struct, _Types}) -> 8;
padding(variant) -> 1;
%% `a{kv}' is an array: it is its entries that are aligned to 8, as structs are
%% ("Marshalling containers").
padding({dict, _KeyType, _ValueType}) -> 4.

-spec pad(Size :: dbus_type() | integer(), MessagePos :: integer()) ->
    PaddingBits :: integer().
% Size: the size of the binary alignment in bytes
% Pos: the length of the formatted message in bytes
%
% Pos rem Size gives how many bytes beyond padding boundary
% the current data sits.
% (Size - (Pos rem Size)) gives the number of bytes of
% padding except in the case where Pos rem Size is 0,
% which will yeild Size instead of 0.
% There are several ways of dealing with this case, the
% method chosen here is to do another rem.
% Finally, the padding should be represented in bits (not
% bytes) so multiply by 8.
pad(Size, Pos) when is_integer(Size) ->
    ((Size - (Pos rem Size)) rem Size) * 8;
pad(Type, Pos) when
    is_atom(Type);
    array =:= element(1, Type);
    struct =:= element(1, Type);
    dict =:= element(1, Type)
->
    pad(padding(Type), Pos).

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% The messages below are valid, but for what the test is about.

path_field(Path) ->
    {?FIELD_PATH, #dbus_variant{type = object_path, value = Path}}.

string_field(Code, Value) ->
    {Code, #dbus_variant{type = string, value = Value}}.

%% What "Header Fields" requires of a method call and of a signal.
call_header() ->
    #dbus_header{
        type = ?TYPE_METHOD_CALL,
        serial = 1,
        fields = [path_field(<<"/a">>), string_field(?FIELD_MEMBER, <<"C">>)]
    }.

signal_header() ->
    #dbus_header{
        type = ?TYPE_SIGNAL,
        serial = 1,
        fields = [
            path_field(<<"/a">>),
            string_field(?FIELD_INTERFACE, <<"a.b">>),
            string_field(?FIELD_MEMBER, <<"C">>)
        ]
    }.

%%% What "must not be sent": the bus disconnects the sender of any of these. The
%%% properties hold the rest of the language.

invalid_string_is_refused_test_() ->
    [
        ?_assertError({marshaling, string, Value}, marshal(string, Value, 0))
     || Value <- [
            <<255>>,
            <<"a", 0, "b">>,
            %% Cut inside of a character, a surrogate, and an overlong `/'.
            <<"h", 16#C3>>,
            <<16#ED, 16#A0, 16#80>>,
            <<16#C0, 16#AF>>
        ]
    ].

%% U+FFFF is a noncharacter, which Corrigendum #9 of Unicode has let through.
valid_string_is_written_test_() ->
    [
        ?_assertMatch({_, _}, marshal(string, Value, 0))
     || Value <- [<<>>, <<"hé"/utf8>>, <<16#FFFF/utf8>>, <<16#10FFFF/utf8>>]
    ].

%% Wherever the value is: in a variant, as a key, in a header field.
invalid_string_inside_of_a_message_is_refused_test_() ->
    #dbus_header{fields = [_Path | Fields]} = Header = signal_header(),
    BadPath = Header#dbus_header{fields = [path_field(<<"nope">>) | Fields]},
    [
        ?_assertError(
            {invalid_parameters, [variant]},
            marshal_message(#dbus_message{
                header = Header,
                body_sig = [variant],
                body = [#dbus_variant{type = string, value = <<255>>}]
            })
        ),
        ?_assertError(
            {invalid_parameters, [{dict, string, byte}]},
            marshal_message(#dbus_message{
                header = Header, body_sig = [{dict, string, byte}], body = [#{<<255>> => 1}]
            })
        ),
        ?_assertError(
            {bad_header_field, ?FIELD_PATH},
            marshal_message(#dbus_message{header = BadPath})
        )
    ].

%%% The rules of each header field are in the tests of `dbus_valid'. These are about the
%%% header of a message that is sent.

type_zero_is_not_sent_test() ->
    Header = signal_header(),
    ?assertError(
        invalid_type,
        marshal_message(#dbus_message{header = Header#dbus_header{type = ?TYPE_INVALID}})
    ).

header_that_is_not_sent_test_() ->
    #dbus_header{fields = [Path, Interface, Member] = Fields} = Header = signal_header(),
    Sent = fun(SentFields) ->
        marshal_message(#dbus_message{header = Header#dbus_header{fields = SentFields}})
    end,
    Signature = #dbus_variant{type = signature, value = <<"s">>},
    [
        ?_assertError({missing_header_field, ?FIELD_MEMBER}, Sent([Path, Interface])),
        ?_assertError({bad_header_field, ?FIELD_MEMBER}, Sent([Member | Fields])),
        ?_assertError(
            {bad_header_field, ?FIELD_PATH},
            Sent([path_field(<<"/org/freedesktop/DBus/Local">>), Interface, Member])
        ),
        ?_assertError(
            {bad_header_field, ?FIELD_INTERFACE},
            Sent([Path, string_field(?FIELD_INTERFACE, "org.freedesktop.DBus.Local"), Member])
        ),
        %% Written here, whatever the caller says.
        ?_assertError({bad_header_field, ?FIELD_SIGNATURE}, Sent([{?FIELD_SIGNATURE, Signature}])),
        ?_assertError(
            {bad_header_field, ?FIELD_UNIX_FDS},
            Sent([{?FIELD_UNIX_FDS, #dbus_variant{type = uint32, value = 1}}])
        ),
        %% A list that is no string, and a path whose type is not stated.
        ?_assertError(
            {bad_header_field, ?FIELD_MEMBER},
            Sent([Path, Interface, string_field(?FIELD_MEMBER, [16#4E2D])])
        ),
        ?_assertError({bad_header_field, ?FIELD_PATH}, Sent([{?FIELD_PATH, <<"/a">>}]))
    ].

%% The forms that a value of the body is taken in are those of a header field.
header_field_as_an_atom_or_a_string_test() ->
    #dbus_header{fields = Fields} = Header = signal_header(),
    Lax = Header#dbus_header{
        fields = [
            path_field("/a"), string_field(?FIELD_INTERFACE, 'a.b'), {?FIELD_MEMBER, <<"C">>}
        ]
    },
    ?assertEqual(
        marshal_message(#dbus_message{header = Header#dbus_header{fields = Fields}}),
        marshal_message(#dbus_message{header = Lax})
    ).

invalid_signature_is_refused_test_() ->
    [
        ?_assertError({marshaling, signature, Value}, marshal(signature, Value, 0))
     || Value <- [<<"a">>, <<"z">>, <<"()">>, <<"{sv}">>, binary:copy(<<"s">>, 256)]
    ].

%% "Use of variants must not cause a total message depth to be larger than 64,
%% including other container types". libdbus draws the line at the same variant.
nesting_test_() ->
    Variant = fun(Type, Value) -> #dbus_variant{type = Type, value = Value} end,
    Nested = fun(Count, Innermost) ->
        lists:foldl(
            fun(_, Value) -> Variant(variant, Value) end, Innermost, lists:seq(2, Count)
        )
    end,
    [
        {Name, [
            ?_assertMatch({_, _}, marshal(variant, Nested(64 - Depth, Innermost), 0)),
            ?_assertError({marshaling, _, _}, marshal(variant, Nested(65 - Depth, Innermost), 0))
        ]}
     || {Name, Depth, Innermost} <- [
            {"variants alone", 0, Variant(byte, 1)},
            {"a list of bytes", 1, Variant({array, byte}, [1])},
            {"a binary", 1, Variant({array, byte}, <<1>>)},
            {"a struct", 1, Variant({struct, [byte]}, {1})},
            {"a dict and its entries", 2, Variant({dict, byte, byte}, #{1 => 1})},
            {"a variant in an array", 2, Variant({array, variant}, [1])}
        ]
    ].

%% What the header says of how the message is written is not the caller's: it is the
%% byte order and the version that a received message came in. Every value is written in
%% little-endian and in version 1, and the header says so.
byte_order_and_version_are_those_that_are_written_test_() ->
    Header = signal_header(),
    Message = fun(Said) -> #dbus_message{header = Said, body_sig = [uint32], body = [1]} end,
    Written = marshal_message(Message(Header)),
    [
        ?_assertMatch(<<$l, ?TYPE_SIGNAL, 0, ?DBUS_VERSION_MAJOR, _/binary>>, Written),
        ?_assertEqual(Written, marshal_message(Message(Header#dbus_header{endian = $B}))),
        ?_assertEqual(Written, marshal_message(Message(Header#dbus_header{version = 2}))),
        ?_assertMatch(
            {ok, [#dbus_message{header = #dbus_header{endian = $l, version = 1}, body = 1}], <<>>},
            unmarshal_data(marshal_message(Message(Header#dbus_header{endian = $B, version = 0})))
        )
    ].

%% The value of a header field is in an array and in a struct already, which are two of
%% the 64. The field has a code that nobody knows, so that it may hold a variant.
field_nesting_test_() ->
    Nested = fun(Count) ->
        lists:foldl(
            fun(_, Value) -> #dbus_variant{type = variant, value = Value} end,
            #dbus_variant{type = byte, value = 1},
            lists:seq(2, Count)
        )
    end,
    Sent = fun(Count) -> outcome(fun() -> marshal_message(with_field(200, Nested(Count))) end) end,
    [
        ?_assertMatch({sent, _}, Sent(62)),
        ?_assertEqual({refused, variant}, Sent(63))
    ].

%% "Header Fields" says what the text of its fields is, and `dbus_valid:header/2' checks
%% it. It says nothing of a field of another code, whose text is checked as a value of a
%% body is: a bus closes the connection of whoever sends one that is not valid.
text_of_an_unknown_field_test_() ->
    Sent = fun(Type, Value) ->
        marshal_message(with_field(200, #dbus_variant{type = Type, value = Value}))
    end,
    [
        ?_assertMatch({ok, [_], <<>>}, unmarshal_data(Sent(string, <<"any text">>))),
        ?_assertError({marshaling, string, <<255>>}, Sent(string, <<255>>)),
        ?_assertError({marshaling, string, <<0>>}, Sent(string, <<0>>)),
        ?_assertError({marshaling, object_path, <<"a">>}, Sent(object_path, <<"a">>)),
        ?_assertError({marshaling, signature, <<"(">>}, Sent(signature, <<"(">>))
    ].

%% A signal with a field more, after those that it requires.
with_field(Code, Variant) ->
    #dbus_header{fields = Fields} = Header = signal_header(),
    #dbus_message{header = Header#dbus_header{fields = Fields ++ [{Code, Variant}]}}.

%% What became of a value of many megabytes. The value is in neither answer: EUnit writes
%% an unexpected one as text, which takes a hundred times its size in memory.
outcome(Marshal) ->
    try Marshal() of
        Bin when is_binary(Bin) -> {sent, byte_size(Bin)};
        {_Data, Pos} -> {sent, Pos}
    catch
        error:{marshaling, Type, _Value} -> {refused, Type};
        error:Reason -> {refused, Reason}
    end.

%% The length is that of the items, as it is written: neither itself nor the padding
%% after it counts.
array_length_test_() ->
    Max = 1 bsl 26,
    Bytes = {array, byte},
    Zeros = fun(Length) -> binary:copy(<<0>>, Length) end,
    OfBytes = fun(Length) ->
        outcome(fun() -> marshal(Bytes, Zeros(Length), 0) end)
    end,
    %% Two items: 4 bytes of length in each, and none of padding between them.
    OfArrays = fun(Length) ->
        outcome(fun() -> marshal({array, Bytes}, [Zeros(Max - 12), Zeros(Length)], 0) end)
    end,
    InAMessage = fun(Length) ->
        outcome(fun() ->
            marshal_message(#dbus_message{
                header = signal_header(), body_sig = [Bytes], body = [Zeros(Length)]
            })
        end)
    end,
    {timeout, 60, [
        ?_assertEqual({sent, Max + 4}, OfBytes(Max)),
        ?_assertEqual({refused, Bytes}, OfBytes(Max + 1)),
        ?_assertEqual({sent, Max + 4}, OfArrays(4)),
        ?_assertEqual({refused, {array, Bytes}}, OfArrays(5)),
        ?_assertMatch({sent, _}, InAMessage(Max)),
        ?_assertEqual({refused, {invalid_parameters, [Bytes]}}, InAMessage(Max + 1))
    ]}.

message_length_test_() ->
    Max = 1 bsl 27,
    Half = 1 bsl 26,
    Zeros = binary:copy(<<0>>, Half),
    Signal = fun(Length) ->
        outcome(fun() ->
            marshal_message(#dbus_message{
                header = signal_header(),
                body_sig = [{array, byte}, {array, byte}],
                body = [Zeros, binary:part(Zeros, 0, Length)]
            })
        end)
    end,
    {timeout, 60, fun() ->
        {sent, Size} = Signal(0),
        Length = Max - Size,
        ?assertEqual({sent, Max}, Signal(Length)),
        ?assertEqual({refused, {message_too_long, Max + 1}}, Signal(Length + 1))
    end}.

%%% What `h' and the `UNIX_FDS' header field owe the specification's "Summary of
%%% types" and "Header Fields" sections:
%%%
%%%   * `h' is a basic fixed type, so it is a legal dict key, and on the wire it
%%%     is a `UINT32' on a 4-byte boundary -- byte for byte a `u';
%%%   * its value is an index into the array of descriptors that accompany the
%%%     message, never a descriptor, so nothing here touches one;
%%%   * `UNIX_FDS' is field 9, a `UINT32' counting those descriptors, and it is
%%%     synthesised from `#dbus_message.fds' rather than taken from a caller;
%%%   * a count over `?MAX_UNIX_FDS' is refused in both directions, and while
%%%     decoding it is refused on the header, before anything is taken off the
%%%     descriptor queue for it.

h_signature_test() ->
    ?assertEqual(<<"h">>, marshal_signature([unix_fd])),
    ?assertEqual({ok, [unix_fd]}, unmarshal_signature(<<"h">>)).

h_is_a_dict_key_test() ->
    Type = {dict, unix_fd, string},
    ?assertEqual(<<"a{hs}">>, marshal_signature([Type])),
    ?assertEqual({ok, [Type]}, unmarshal_signature(<<"a{hs}">>)).

h_encodes_as_uint32_test_() ->
    [
        {"offset " ++ integer_to_list(Pos), fun() ->
            {Io, Pos1} = marshal(unix_fd, 3, Pos),
            {UIo, UPos1} = marshal(uint32, 3, Pos),
            ?assertEqual({iolist_to_binary(UIo), UPos1}, {iolist_to_binary(Io), Pos1})
        end}
     || Pos <- lists:seq(0, 7)
    ].

h_decodes_as_uint32_test_() ->
    %% Three leading zeros, so the same buffer serves every offset: the padding
    %% a 4-aligned type skips has to be zero for either decoder to match it.
    Bin = <<0, 0, 0, 1, 2, 3, 4, 0, 0, 0, 0, 0>>,
    [
        {"offset " ++ integer_to_list(Pos), fun() ->
            ?assertEqual(unmarshal(uint32, Bin, Pos, $l), unmarshal(unix_fd, Bin, Pos, $l))
        end}
     || Pos <- lists:seq(0, 7)
    ].

%% A message whose body is a single `h' pointing at the first descriptor.
fd_message(Fds) ->
    #dbus_message{
        header = call_header(),
        body_sig = [unix_fd],
        body = [0],
        fds = Fds
    }.

unix_fds_field_is_synthesised_test() ->
    Bin = marshal_message(fd_message([3, 4])),
    {ok, [#dbus_message{header = Header}], <<>>, []} = unmarshal_data(Bin, [3, 4]),
    ?assertEqual(2, dbus_message:find_field(?FIELD_UNIX_FDS, Header)).

unix_fds_field_on_a_bodyless_message_test() ->
    Msg = #dbus_message{header = signal_header(), fds = [7]},
    ?assertMatch(
        {ok, [#dbus_message{body = undefined, fds = [7]}], <<>>, []},
        unmarshal_data(marshal_message(Msg), [7])
    ).

no_fds_no_field_test() ->
    Bin = marshal_message(fd_message([])),
    {ok, [#dbus_message{header = Header, fds = []}], <<>>} = unmarshal_data(Bin),
    ?assertEqual(undefined, dbus_message:find_field(?FIELD_UNIX_FDS, Header)).

descriptors_are_taken_off_the_queue_test_() ->
    Bin = marshal_message(fd_message([3, 4])),
    [
        ?_assertMatch({ok, [#dbus_message{fds = [3, 4]}], <<>>, []}, unmarshal_data(Bin, [3, 4])),
        %% What the message does not claim is left for the next one.
        ?_assertMatch(
            {ok, [#dbus_message{fds = [3, 4]}], <<>>, [5]},
            unmarshal_data(Bin, [3, 4, 5])
        ),
        %% All the bytes are here and one descriptor is not: still in flight.
        ?_assertEqual(more, unmarshal_data(Bin, [3]))
    ].

too_many_fds_to_marshal_test() ->
    Msg = fd_message(lists:seq(3, 3 + ?MAX_UNIX_FDS)),
    ?assertError({too_many_fds, 17}, marshal_message(Msg)).

too_many_fds_on_the_wire_test() ->
    Count = <<?FIELD_UNIX_FDS, 1, "u", 0, (?MAX_UNIX_FDS + 1):32/little>>,
    Bin = wire_message(<<>>, <<>>, Count),
    ?assertEqual({error, {too_many_fds, 17}}, unmarshal_data(Bin, [])).

%%% When a message is complete. Its length is in its first 16 bytes ("Message
%%% Format"), so `more' is for what is missing from that length, and for nothing
%%% a value wants beyond it.
%%%
%%% The messages are laid out here from the specification, and not by the
%%% encoder: it cannot write a body that does not fit its signature.

%% A signal with the fields it requires and `SIGNATURE', then `Fields' already
%% encoded.
wire_message(SigBin, Body, Fields) ->
    Required = <<
        (pad8(<<?FIELD_PATH, 1, "o", 0, 2:32/little, "/a", 0>>))/binary,
        (pad8(<<?FIELD_INTERFACE, 1, "s", 0, 3:32/little, "a.b", 0>>))/binary,
        (pad8(<<?FIELD_MEMBER, 1, "s", 0, 1:32/little, "C", 0>>))/binary,
        (<<?FIELD_SIGNATURE, 1, "g", 0, (byte_size(SigBin)), SigBin/binary, 0>>)/binary
    >>,
    AllFields =
        case Fields of
            <<>> -> Required;
            _ -> <<(pad8(Required))/binary, Fields/binary>>
        end,
    Header = <<
        $l,
        ?TYPE_SIGNAL,
        0,
        ?DBUS_VERSION_MAJOR,
        (byte_size(Body)):32/little,
        1:32/little,
        (byte_size(AllFields)):32/little,
        AllFields/binary
    >>,
    <<(pad8(Header))/binary, Body/binary>>.

pad8(Bin) ->
    <<Bin/binary, 0:((8 - byte_size(Bin) rem 8) rem 8 * 8)>>.

%% A struct is aligned to 8 bytes, and is as long as its fields.
body_ending_in_a_short_struct_test_() ->
    Decoded = fun(SigBin, Body) ->
        {ok, [#dbus_message{body = Value}], <<>>} =
            unmarshal_data(wire_message(SigBin, Body, <<>>)),
        Value
    end,
    [
        ?_assertEqual({7}, Decoded(<<"(y)">>, <<7>>)),
        ?_assertEqual({1, {7}}, Decoded(<<"y(y)">>, <<1, 0:56, 7>>)),
        ?_assertEqual([{1}, {2}], Decoded(<<"a(y)">>, <<9:32/little, 0:32, 1, 0:56, 2>>)),
        %% The entry is at 8, its key ends at 14 and its value is at 16.
        ?_assertEqual(
            #{<<"k">> => {7}},
            Decoded(<<"a{s(y)}">>, <<9:32/little, 0:32, 1:32/little, "k", 0, 0:16, 7>>)
        )
    ].

%% Waiting would not help: all the bytes of the message are here.
body_off_its_signature_test_() ->
    [
        {
            Name,
            ?_assertEqual(
                {error, body_parse_error}, unmarshal_data(wire_message(SigBin, Body, <<>>))
            )
        }
     || {Name, SigBin, Body} <- [
            {"a short integer", <<"u">>, <<1, 2>>},
            {"no byte for the second argument", <<"uu">>, <<1:32/little>>},
            {"a string longer than the body", <<"s">>, <<100:32/little, "abc", 0>>},
            {"an array longer than the body", <<"ay">>, <<100:32/little, 1, 2>>},
            {"padding and no struct", <<"y(y)">>, <<1, 0:8>>},
            {"a variant whose signature is cut short", <<"v">>, <<1, "a", 0, 0:8, 0:32>>},
            {"bytes left over", <<"y">>, <<1, 2>>}
        ]
    ].

%% "The n bytes of the array elements": each array gives a length that its last item
%% goes one byte past. The bytes are all there, so that it is neither `more' nor a body
%% that is too short, and the item itself is a valid one.
array_shorter_than_its_items_test_() ->
    [
        {
            Name,
            ?_assertEqual(
                {error, {array_overrun, 1}}, unmarshal_data(wire_message(SigBin, Body, <<>>))
            )
        }
     || {Name, SigBin, Body} <- [
            {"an array", <<"aq">>, <<3:32/little, 1:16/little, 2:16/little>>},
            %% The second struct is at 16, after 6 bytes of padding that count.
            {"an array of structs", <<"a(yy)">>, <<9:32/little, 0:32, 1, 2, 0:48, 3, 4>>},
            {"a dict", <<"a{yy}">>, <<9:32/little, 0:32, 1, 2, 0:48, 3, 4>>},
            {"an array in a variant", <<"v">>,
                <<2, "aq", 0, 3:32/little, 1:16/little, 2:16/little>>},
            {"an array before another argument", <<"aqy">>,
                <<3:32/little, 1:16/little, 2:16/little, 7>>},
            {"an array of one item", <<"au">>, <<3:32/little, 1:32/little>>}
        ]
    ].

%% Its neighbours: the same items with their true length, and with one that leaves the
%% last of them out, whose bytes then belong to nothing.
array_as_long_as_its_items_test_() ->
    Decoded = fun(SigBin, Body) -> unmarshal_data(wire_message(SigBin, Body, <<>>)) end,
    [
        ?_assertMatch(
            {ok, [#dbus_message{body = [1, 2]}], <<>>},
            Decoded(<<"aq">>, <<4:32/little, 1:16/little, 2:16/little>>)
        ),
        ?_assertEqual(
            {error, body_parse_error},
            Decoded(<<"aq">>, <<2:32/little, 1:16/little, 2:16/little>>)
        )
    ].

%% The length of a string in the header fields reaches past them, into bytes
%% that are the body's.
header_field_longer_than_the_header_test() ->
    Field = <<?FIELD_DESTINATION, 1, "s", 0, 100:32/little, "abc", 0>>,
    Body = binary:copy(<<"x">>, 200),
    ?assertEqual(
        {error, bad_header},
        unmarshal_data(wire_message(<<"ay">>, <<196:32/little, Body/binary>>, Field))
    ).

%% The padding that ends the header is "nul-initialized".
header_padding_is_zero_test() ->
    %% One byte of it, then the one byte of the body.
    Bin = wire_message(<<"y">>, <<1>>, <<>>),
    Before = byte_size(Bin) - 2,
    <<Header:Before/binary, 0:8, Body/binary>> = Bin,
    ?assertEqual({error, bad_header}, unmarshal_data(<<Header/binary, 1:8, Body/binary>>)).

bad_fixed_header_test_() ->
    <<_, Type, Flags, Version, Rest/binary>> = wire_message(<<"y">>, <<1>>, <<>>),
    [
        {"byte order",
            ?_assertEqual(
                {error, bad_header}, unmarshal_data(<<$x, Type, Flags, Version, Rest/binary>>)
            )},
        {"version",
            ?_assertEqual(
                {error, bad_header}, unmarshal_data(<<$l, Type, Flags, (Version + 1), Rest/binary>>)
            )}
    ].

%% A field of a code nobody knows yet, holding a `UINT64': its signature ends
%% at 4 and its value is at 8. Every cut is `more', those inside of that padding
%% too, and the second message of a stream waits without holding the first.
every_cut_is_more_test_() ->
    Field = <<200, 1, "t", 0, 0:32, 5:64/little>>,
    Bin = wire_message(<<"s(y)">>, <<1:32/little, "a", 0, 0:16, 7>>, Field),
    {ok, [#dbus_message{body = {<<"a">>, {7}}} = Msg], <<>>} = unmarshal_data(Bin),
    [
        {"cut at " ++ integer_to_list(N), fun() ->
            Cut = binary:part(Bin, 0, N),
            ?assertEqual(more, unmarshal_data(Cut)),
            ?assertEqual({ok, [Msg], Cut}, unmarshal_data(<<Bin/binary, Cut/binary>>))
        end}
     || N <- lists:seq(1, byte_size(Bin) - 1)
    ].

%% `aa{sv}', laid out by hand from "Marshalling containers": a dict is aligned to
%% 4 by its length word and its entries to 8. The padding between the two is in
%% the length of the outer array, and not in that of the dict.
received_bytes_test_() ->
    Bytes = {array, byte},
    %% The key of the dict, and the padding before its value.
    Dict = fun(U) -> [U(13), <<0:32>>, U(1), "k", 0, <<0:16>>, U(1), 9] end,
    Cases = [
        {[Bytes], fun(U) -> [U(2), 1, 255] end, {<<1, 255>>}},
        {[Bytes], fun(U) -> [U(0)] end, {<<>>}},
        {[Bytes, byte], fun(U) -> [U(1), 1, 2] end, {<<1>>, 2}},
        {[{array, Bytes}], fun(U) -> [U(13), U(1), 1, <<0:24>>, U(1), 2] end, {[<<1>>, <<2>>]}},
        {[{struct, [Bytes]}], fun(U) -> [U(1), 1] end, {{<<1>>}}},
        {[{dict, string, Bytes}], Dict, {#{<<"k">> => <<9>>}}},
        {[variant], fun(U) -> [2, "ay", 0, U(1), 9] end, {<<9>>}}
    ],
    Orders = [
        {$l, fun(N) -> <<N:32/little>> end},
        {$B, fun(N) -> <<N:32/big>> end}
    ],
    [
        ?_assertMatch(
            {ok, Values, <<>>, _}, unmarshal_tuple(Types, iolist_to_binary(Write(UInt32)), Endian)
        )
     || {Types, Write, Values} <- Cases, {Endian, UInt32} <- Orders
    ].

array_of_dicts_test_() ->
    Type = {array, {dict, string, variant}},
    Seven = #{<<"a">> => #dbus_variant{type = byte, value = 7}},
    Two = #{<<"b">> => #dbus_variant{type = uint32, value = 2}},
    [
        {Name, [
            ?_assertEqual(Bytes, iolist_to_binary(element(1, marshal_list([Type], [Dicts])))),
            ?_assertEqual(
                {ok, {Decoded}, <<>>, byte_size(Bytes)}, unmarshal_tuple([Type], Bytes, $l)
            )
        ]}
     || {Name, Dicts, Decoded, Bytes} <- [
            {"none", [], [], <<0:32>>},
            {"an empty one", [#{}], [#{}], <<4:32/little, 0:32>>},
            %% The second length word ends at 12, and is padded to 16 although no
            %% entry follows.
            {"two empty ones", [#{}, #{}], [#{}, #{}], <<12:32/little, 0:32, 0:32, 0:32>>},
            %% The entries start at 8 and at 24. The first dict ends at 18, and the
            %% length word of the second is at 20.
            {"two", [Seven, Two], [#{<<"a">> => 7}, #{<<"b">> => 2}], <<
                36:32/little,
                10:32/little,
                (<<1:32/little, "a", 0, 1, "y", 0, 7>>)/binary,
                0:16,
                16:32/little,
                (<<1:32/little, "b", 0, 1, "u", 0, 0:24, 2:32/little>>)/binary
            >>}
        ]
    ].

%% The ranges of "Summary of types".
integer_range_test_() ->
    [
        {atom_to_list(Type), [
            [
                ?_assertEqual({ok, {V}, <<>>, Size}, through([Type], [V]))
             || V <- [Min, Max]
            ],
            [
                [
                    ?_assertError({marshaling, Type, V}, marshal(Type, V, 0)),
                    ?_assertError(
                        {marshaling, Type, V},
                        marshal(variant, #dbus_variant{type = Type, value = V}, 0)
                    )
                ]
             || V <- [Min - 1, Max + 1]
            ]
        ]}
     || {Type, Size, Min, Max} <- [
            {byte, 1, 0, 255},
            {int16, 2, -32768, 32767},
            {uint16, 2, 0, 65535},
            {int32, 4, -2147483648, 2147483647},
            {uint32, 4, 0, 4294967295},
            {int64, 8, -9223372036854775808, 9223372036854775807},
            {uint64, 8, 0, 18446744073709551615},
            {unix_fd, 4, 0, 4294967295}
        ]
    ].

%% A bare integer in a variant, on both sides of each change of type.
inferred_integer_test_() ->
    [
        {integer_to_list(V), [
            ?_assertMatch(
                <<1, Code, 0, _/binary>>, iolist_to_binary(element(1, marshal(variant, V, 0)))
            ),
            ?_assertMatch({ok, {V}, <<>>, _}, through([variant], [V])),
            %% A struct infers the type of its fields on its own path.
            ?_assertEqual({struct, [infer_type(V)]}, infer_type({V})),
            ?_assertMatch({ok, {{V}}, <<>>, _}, through([variant], [{V}]))
        ]}
     || {V, Code} <- [
            {-9223372036854775808, $x},
            {-2147483649, $x},
            {-2147483648, $i},
            {-32769, $i},
            {-32768, $n},
            {-1, $n},
            {0, $q},
            {32767, $q},
            {32768, $u},
            {4294967295, $u},
            {4294967296, $t},
            {18446744073709551615, $t}
        ]
    ].

%% The bits are those of IEEE 754, written out: the sign, the exponent and the fraction.
special_double_test_() ->
    [
        {Name, [
            ?_assertEqual({ok, {Value}, <<>>, 8}, unmarshal_tuple([double], Big, $B)),
            ?_assertEqual({ok, {Value}, <<>>, 8}, unmarshal_tuple([double], reversed(Big), $l)),
            ?_assertMatch(
                {ok, [#dbus_message{body = Value}], <<>>},
                unmarshal_data(wire_message(<<"d">>, reversed(Big), <<>>))
            )
        ]}
     || {Name, Value, Big} <- [
            {"quiet NaN", nan, <<0:1, 2047:11, 1:1, 0:51>>},
            {"signalling NaN", nan, <<0:1, 2047:11, 1:52>>},
            {"NaN with a sign and a payload", nan, <<1:1, 2047:11, 1:1, 16#ABCDEF:51>>},
            {"infinity", infinity, <<0:1, 2047:11, 0:52>>},
            {"negative infinity", neg_infinity, <<1:1, 2047:11, 0:52>>},
            %% The neighbours of the infinities are floats.
            {"the greatest", 1.7976931348623157e308, <<0:1, 2046:11, -1:52>>},
            {"the least", -1.7976931348623157e308, <<1:1, 2046:11, -1:52>>}
        ]
    ].

special_double_is_written_test_() ->
    [
        ?_assertEqual(reversed(Big), iolist_to_binary(element(1, marshal_list([double], [Value]))))
     || {Value, Big} <- [
            {nan, <<16#7FF8000000000000:64>>},
            {infinity, <<16#7FF0000000000000:64>>},
            {neg_infinity, <<16#FFF0000000000000:64>>}
        ]
    ].

%% An atom that is none of the three is no double, and a bare one is a string.
atom_as_a_double_test_() ->
    [
        ?_assertError({marshaling, double, inf}, marshal(double, inf, 0)),
        ?_assertEqual(
            <<"d">>, variant_signature(#dbus_variant{type = double, value = nan})
        ),
        ?_assertEqual({ok, {<<"nan">>}, <<>>, 12}, through([variant], [nan]))
    ].

reversed(Bin) ->
    list_to_binary(lists:reverse(binary_to_list(Bin))).

%% No type of the specification holds these.
integer_beyond_every_type_test_() ->
    [
        ?_assertError({marshaling, int64, _}, marshal(variant, -9223372036854775809, 0)),
        ?_assertError({marshaling, uint64, _}, marshal(variant, 18446744073709551616, 0))
    ].

through(Types, Values) ->
    {Io, _Pos} = marshal_list(Types, Values),
    unmarshal_tuple(Types, iolist_to_binary(Io), $l).

%% The table in the documentation of `marshal_message/1'.
inferred_type_test_() ->
    [
        ?_assertEqual(Sig, variant_signature(Value))
     || {Value, Sig} <- [
            {true, <<"b">>},
            {'a.B', <<"s">>},
            {1.5, <<"d">>},
            {-1, <<"n">>},
            {1, <<"q">>},
            {<<"abc">>, <<"s">>},
            {{true, 'a.B', 1.5, -1, 1, <<"abc">>, {1}}, <<"(bsdnqs(q))">>},
            {{#dbus_variant{type = uint32, value = 1}}, <<"(v)">>}
        ]
    ].

%% Bytes are sent when their type says so, and never guessed from what they hold.
bytes_in_a_variant_test_() ->
    [
        [
            ?_assertError({marshaling, string, Bytes}, marshal(variant, Bytes, 0)),
            ?_assertError({marshaling, string, Bytes}, marshal(variant, {Bytes}, 0)),
            ?_assertEqual(
                <<"ay">>, variant_signature(#dbus_variant{type = {array, byte}, value = Bytes})
            )
        ]
     || Bytes <- [<<255>>, <<"a", 0>>]
    ].

variant_signature(Value) ->
    {Io, _Pos} = marshal(variant, Value, 0),
    <<Len, Sig:Len/binary, 0, _/binary>> = iolist_to_binary(Io),
    Sig.

%% A type that is stated inside of a struct is the one that is sent.
stated_type_in_a_struct_test() ->
    Value = {1.5, #dbus_variant{type = int64, value = 7}},
    ?assertEqual({ok, {{1.5, 7}}, <<>>, 32}, through([variant], [Value])).

no_type_to_infer_test_() ->
    [
        ?_assertError({marshaling, variant, #{a := 1}}, marshal(variant, #{a => 1}, 0)),
        ?_assertError({marshaling, variant, #{}}, marshal(variant, {1, #{}}, 0)),
        ?_assertError({bad_signature, empty_struct}, marshal(variant, {}, 0)),
        ?_assertError({bad_signature, empty_struct}, marshal(variant, {1, {}}, 0)),
        [
            [
                ?_assertError({marshaling, variant, List}, marshal(variant, List, 0)),
                ?_assertError({marshaling, variant, List}, marshal(variant, {1, List}, 0))
            ]
         || List <- ["abc", [<<"a">>, <<"b">>], [1, 2], []]
        ]
    ].

list_of_a_stated_type_test_() ->
    [
        ?_assertMatch(
            {ok, {List}, <<>>, _},
            through([variant], [#dbus_variant{type = {array, Type}, value = List}])
        )
     || {Type, List} <- [
            {string, [<<"a">>, <<"b">>]},
            {string, []},
            {uint32, [1, 2]}
        ]
    ].

map_of_a_stated_type_test() ->
    Value = #dbus_variant{type = {dict, string, variant}, value = #{<<"k">> => 1}},
    ?assertMatch({ok, {#{<<"k">> := 1}}, <<>>, _}, through([variant], [Value])).

%% The reasons are the parser's, with the type in place of its code.
forbidden_type_test_() ->
    [
        ?_assertError({bad_signature, Reason}, marshal_signature(Type))
     || {Type, Reason} <- [
            {{struct, []}, empty_struct},
            {[string, {array, {struct, []}}], empty_struct},
            {{dict, string, {struct, []}}, empty_struct},
            {{dict, variant, string}, {bad_dict_key, variant}},
            {{dict, {array, byte}, string}, {bad_dict_key, {array, byte}}},
            {{struct, [{dict, {struct, [byte]}, byte}]}, {bad_dict_key, {struct, [byte]}}}
        ]
    ].

%%% What is not accepted.
%%%
%%% The messages were made from the specification, one rule broken in each, and the
%%% verdict is that of `dbus_message_demarshal' of libdbus 1.16, the reference
%%% implementation. It is not needed to run the tests.

%% Where the answer is another one, on purpose.
%%
%% The reserved path and interface are not to be sent, which says nothing of who
%% receives them. And "bus names must contain at least one '.'", the unique ones too:
%% GLib and sd-bus refuse `:1' as well.
-define(UNLIKE_LIBDBUS, [
    {"the reserved path", accepted},
    {"the reserved interface", accepted},
    {"destination: :1", refused}
]).

verdict_of_libdbus_test_() ->
    [
        {Name, fun() ->
            Bin = iolist_to_binary([piece(Piece) || Piece <- Pieces]),
            Expected = proplists:get_value(Name, ?UNLIKE_LIBDBUS, Verdict),
            ?assertEqual(Expected, verdict(unmarshal_data(Bin))),
            %% Alone or not, it is never waited for, and takes nothing from the others.
            Before = wire_message(<<>>, <<>>, <<>>),
            case {Expected, unmarshal_data(<<Before/binary, Bin/binary>>)} of
                {accepted, Answer} -> ?assertMatch({ok, [_, _], <<>>}, Answer);
                {refused, Answer} -> ?assertMatch({ok, [_], Bin}, Answer)
            end
        end}
     || {Name, Verdict, Pieces} <- libdbus_messages()
    ].

verdict({ok, [_], <<>>}) -> accepted;
verdict({error, _Reason}) -> refused.

piece({Times, Hex}) -> binary:copy(binary:decode_hex(Hex), Times);
piece(Hex) -> binary:decode_hex(Hex).

%% A header that is valid is read once. One that fails the first reading is read again,
%% and the answer is the same: no other test would say that every header is read twice.
%% The headers are those that libdbus accepts and this library too, with fields of every
%% kind, and those that GLib wrote in the two byte orders.
valid_header_is_read_once_test_() ->
    [
        ?_assertMatch([_ | _], first_reading(Bin))
     || Bin <-
            [
                iolist_to_binary([piece(Piece) || Piece <- Pieces])
             || {Name, accepted, [Start | _] = Pieces} <- libdbus_messages(),
                proplists:get_value(Name, ?UNLIKE_LIBDBUS, accepted) =:= accepted,
                is_binary(Start),
                byte_size(Start) > 32
            ] ++
                [
                    binary:decode_hex(Hex)
                 || {_Sig, _Body, Little, Big} <- glib_messages(), Hex <- [Little, Big]
                ]
    ].

first_reading(<<Endian, Type, _:10/binary, Length:4/binary, _/binary>> = Bin) ->
    Order =
        case Endian of
            $l -> little;
            $B -> big
        end,
    Array = binary:part(Bin, ?HEADER_FIELDS_LENGTH, 4 + binary:decode_unsigned(Length, Order)),
    valid_fields(Type, Array, Endian).

%% The sizes are read in the first 16 bytes, which are all there is here. libdbus says the
%% same of the size of a message (`dbus_message_demarshal_bytes_needed'), and waits for
%% the fields.
size_of_a_message_test_() ->
    MaxFields = 1 bsl 26,
    MaxTotal = 1 bsl 27,
    Fixed = fun
        ($l, Fields, Body) ->
            <<$l, 4, 0, 1, Body:32/little, 1:32/little, Fields:32/little>>;
        ($B, Fields, Body) ->
            <<$B, 4, 0, 1, Body:32/big, 1:32/big, Fields:32/big>>
    end,
    [
        [
            ?_assertEqual(more, unmarshal_data(Fixed(Endian, MaxFields, 0))),
            ?_assertEqual(
                {error, {array_too_long, MaxFields + 1}},
                unmarshal_data(Fixed(Endian, MaxFields + 1, 0))
            ),
            ?_assertEqual(more, unmarshal_data(Fixed(Endian, 0, MaxTotal - 16))),
            ?_assertEqual(
                {error, {message_too_long, MaxTotal + 1}},
                unmarshal_data(Fixed(Endian, 0, MaxTotal - 15))
            ),
            ?_assertMatch(
                {error, {message_too_long, _}}, unmarshal_data(Fixed(Endian, 0, MaxTotal))
            ),
            %% The padding after the fields is of the header, and counts.
            ?_assertEqual(more, unmarshal_data(Fixed(Endian, 1, MaxTotal - 24))),
            ?_assertEqual(
                {error, {message_too_long, MaxTotal + 1}},
                unmarshal_data(Fixed(Endian, 1, MaxTotal - 23))
            )
        ]
     || Endian <- [$l, $B]
    ].

%% Neither is worth waiting for either.
fixed_header_that_is_not_valid_test_() ->
    [
        ?_assertEqual({error, invalid_type}, unmarshal_data(<<$l, 0, 0, 1, 0:32, 1:32, 8:32>>)),
        ?_assertEqual({error, invalid_serial}, unmarshal_data(<<$l, 4, 0, 1, 0:32, 0:32, 8:32>>))
    ].

%% An array says how long it is before its items, and is refused there.
length_of_an_array_test_() ->
    Max = 1 bsl 26,
    [
        ?_assertEqual(
            {error, Reason}, unmarshal_data(wire_message(<<"ay">>, <<Length:32/little, 1>>, <<>>))
        )
     || {Length, Reason} <- [{Max, body_parse_error}, {Max + 1, {array_too_long, Max + 1}}]
    ].

%% An array of numbers is read and written in one pass. The values are the same when it is not,
%% so what is looked at is the work, which the VM counts in reductions: about one for each call
%% of a function. An item on its own takes 8 in each direction, and one of an array 2 to be
%% read and 3 to be written, however fast the machine is.
array_of_numbers_takes_one_pass_test() ->
    Count = 100000,
    Values = lists:seq(1, Count),
    {{Io, _}, Written} = reductions(fun() -> marshal_list([{array, uint32}], [Values]) end),
    Bin = iolist_to_binary(Io),
    {{ok, {Read}, <<>>, _}, Taken} =
        reductions(fun() -> unmarshal_tuple([{array, uint32}], Bin, $l) end),
    ?assert(Read =:= Values),
    ?assertMatch({true, _}, {Taken < 4 * Count, Taken}),
    ?assertMatch({true, _}, {Written < 5 * Count, Written}).

reductions(Fun) ->
    {reductions, Before} = process_info(self(), reductions),
    Result = Fun(),
    {reductions, After} = process_info(self(), reductions),
    {Result, After - Before}.

%% The peer chooses how long a message is, and the reason of the error is logged. With the
%% bytes that are left in it, 4 MiB took the VM down.
reason_is_short_test_() ->
    Long = binary:copy(<<255>>, 10000),
    [
        {Name, fun() ->
            {error, Reason} = unmarshal_data(wire_message(SigBin, Body, <<>>)),
            ?assertEqual(Expected, Reason)
        end}
     || {Name, SigBin, Body, Expected} <- [
            {"a string that is not valid", <<"s">>, <<10000:32/little, Long/binary, 0>>,
                {unmarshaling, string, binary:part(Long, 0, ?EXCERPT_LENGTH)}},
            {"one in an array", <<"ab">>, <<12:32/little, 1:32/little, 2:32/little, 0:32>>,
                {unmarshaling, boolean, <<2:32/little, 0:32>>}},
            {"a boolean that is not one", <<"bay">>, <<2:32/little, Long/binary>>,
                {unmarshaling, boolean, <<2:32/little, (binary:part(Long, 4, 60))/binary>>}},
            {"a string without its nul byte", <<"say">>, <<1:32/little, "a", Long/binary>>,
                dbus_parse_error},
            {"padding before an integer", <<"yu">>, <<1, Long/binary>>, dbus_parse_error},
            {"padding before a struct", <<"y(y)">>, <<1, Long/binary>>, dbus_parse_error}
        ]
    ].

%% What a field holds is the same in a header as in a body: `find_field/2' gives no type,
%% however deep.
variant_in_a_header_field_test() ->
    Field = <<200, 1, "v", 0, 1, "v", 0, 1, "y", 0, 7>>,
    {ok, [Msg], <<>>} = unmarshal_data(wire_message(<<>>, <<>>, Field)),
    ?assertEqual(7, dbus_message:find_field(200, Msg)).

%% The name, the verdict, and the bytes. `{N, Bytes}' is N times the same ones.
libdbus_messages() ->
    [
        {"a signal", accepted, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000"
            >>
        ]},
        {"type 0", refused, [
            <<
                "6c00000100000000010000002a00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000"
            >>
        ]},
        {"an unknown type, without a field", accepted, [<<"6c050001000000000100000000000000">>]},
        {"the last unknown type", accepted, [<<"6cff0001000000000100000000000000">>]},
        {"serial 0", refused, [
            <<
                "6c04000100000000000000002a00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000"
            >>
        ]},
        {"string: empty", accepted, [
            <<
                "6c04000105000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000000000000"
                "00"
            >>
        ]},
        {"string: two-byte character", accepted, [
            <<
                "6c04000108000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000003000000"
                "68c3a900"
            >>
        ]},
        {"string: noncharacter", accepted, [
            <<
                "6c04000108000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000003000000"
                "efbfbf00"
            >>
        ]},
        {"string: nul byte", refused, [
            <<
                "6c04000108000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000003000000"
                "61006200"
            >>
        ]},
        {"string: byte that begins no character", refused, [
            <<
                "6c04000106000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000001000000"
                "ff00"
            >>
        ]},
        {"string: character cut short", refused, [
            <<
                "6c04000107000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000002000000"
                "68c300"
            >>
        ]},
        {"string: surrogate", refused, [
            <<
                "6c04000108000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000003000000"
                "eda08000"
            >>
        ]},
        {"string: overlong form", refused, [
            <<
                "6c04000107000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000173000002000000"
                "c0af00"
            >>
        ]},
        {"path: /", accepted, [
            <<
                "6c04000106000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000001000000"
                "2f00"
            >>
        ]},
        {"path: /a_1/B", accepted, [
            <<
                "6c0400010b000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000006000000"
                "2f615f312f4200"
            >>
        ]},
        {"path: ", refused, [
            <<
                "6c04000105000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000000000000"
                "00"
            >>
        ]},
        {"path: a", refused, [
            <<
                "6c04000106000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000001000000"
                "6100"
            >>
        ]},
        {"path: /a/", refused, [
            <<
                "6c04000108000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000003000000"
                "2f612f00"
            >>
        ]},
        {"path: //a", refused, [
            <<
                "6c04000108000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000003000000"
                "2f2f6100"
            >>
        ]},
        {"path: /a-b", refused, [
            <<
                "6c04000109000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016f000004000000"
                "2f612d6200"
            >>
        ]},
        {"signature: ", accepted, [
            <<
                "6c04000102000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700016700000000"
            >>
        ]},
        {"signature: a{sv}(ih)", accepted, [
            <<
                "6c0400010b000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000167000009617b73"
                "767d2869682900"
            >>
        ]},
        {"signature: a", refused, [
            <<
                "6c04000103000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000801670001670000016100"
            >>
        ]},
        {"signature: ()", refused, [
            <<
                "6c04000104000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000167000002282900"
            >>
        ]},
        {"signature: {sv}", refused, [
            <<
                "6c04000106000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000801670001670000047b7376"
                "7d00"
            >>
        ]},
        {"signature: z", refused, [
            <<
                "6c04000103000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000801670001670000017a00"
            >>
        ]},
        {"a string that is not valid in a variant", refused, [
            <<
                "6c0400010a000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000176000001730000"
                "01000000ff00"
            >>
        ]},
        {"a string that is not valid as a key", refused, [
            <<
                "6c0400010f000000010000003b00000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000801670005617b73797d0000"
                "00000000070000000000000001000000ff0001"
            >>
        ]},
        {"a key given twice", accepted, [
            <<
                "6c04000112000000010000003b00000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000801670005617b79797d0000"
                "000000000a0000000000000001010000000000000102"
            >>
        ]},
        {"field code 0", refused, [
            <<
                "6c04000100000000010000003500000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000001790001000000"
            >>
        ]},
        {"an unknown field, twice", accepted, [
            <<
                "6c04000100000000010000003d00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000c801790001000000c8017900"
                "01000000"
            >>
        ]},
        {"an unknown field that is not valid", refused, [
            <<
                "6c04000100000000010000003a00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000c801730001000000ff000000"
                "00000000"
            >>
        ]},
        {"a field with no use for the type", accepted, [
            <<
                "6c04000100000000010000003800000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000501750001000000"
            >>
        ]},
        {"a path of type STRING", refused, [
            <<
                "6c04000100000000010000002a00000001017300020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000"
            >>
        ]},
        {"an interface of type UINT32", refused, [
            <<
                "6c04000100000000010000002200000001016f00020000002f61000000000000020175000100"
                "000003017300010000004300000000000000"
            >>
        ]},
        {"a reply serial of type STRING", refused, [
            <<"6c02000100000000010000000a00000005017300010000003100000000000000">>
        ]},
        {"a reply serial of type INT32", refused, [
            <<"6c0200010000000001000000080000000501690001000000">>
        ]},
        {"a signature of type STRING", refused, [
            <<
                "6c04000100000000010000003900000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080173000000000000000000"
                "00000000"
            >>
        ]},
        {"a number of descriptors of type BYTE", refused, [
            <<
                "6c04000100000000010000003500000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000901790000000000"
            >>
        ]},
        {"a member twice", refused, [
            <<
                "6c04000100000000010000003a00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000030173000100000043000000"
                "00000000"
            >>
        ]},
        {"a destination twice", refused, [
            <<
                "6c04000100000000010000004d00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000006017300040000003a312e31"
                "0000000006017300040000003a312e3100000000"
            >>
        ]},
        {"a call", accepted, [
            <<
                "6c01000100000000010000001a00000001016f00020000002f61000000000000030173000100"
                "00004300000000000000"
            >>
        ]},
        {"a call without a path", refused, [
            <<"6c01000100000000010000000a00000003017300010000004300000000000000">>
        ]},
        {"a call without a member", refused, [
            <<"6c01000100000000010000000b00000001016f00020000002f61000000000000">>
        ]},
        {"a signal without a path", refused, [
            <<
                "6c04000100000000010000001a0000000201730003000000612e620000000000030173000100"
                "00004300000000000000"
            >>
        ]},
        {"a signal without an interface", refused, [
            <<
                "6c04000100000000010000001a00000001016f00020000002f61000000000000030173000100"
                "00004300000000000000"
            >>
        ]},
        {"a signal without a member", refused, [
            <<
                "6c04000100000000010000001c00000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000"
            >>
        ]},
        {"an error", accepted, [
            <<
                "6c0300010000000001000000180000000401730003000000612e620000000000050175000100"
                "0000"
            >>
        ]},
        {"an error without a name", refused, [
            <<"6c0300010000000001000000080000000501750001000000">>
        ]},
        {"an error without a reply serial", refused, [
            <<"6c03000100000000010000000c0000000401730003000000612e620000000000">>
        ]},
        {"a return", accepted, [<<"6c0200010000000001000000080000000501750001000000">>]},
        {"a return without a reply serial", refused, [<<"6c020001000000000100000000000000">>]},
        {"a reply to serial 0", refused, [<<"6c0200010000000001000000080000000501750000000000">>]},
        {"a body without a signature", refused, [
            <<
                "6c04000101000000010000002a00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000001"
            >>
        ]},
        {"a signature without a body", refused, [
            <<
                "6c04000100000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000801670001790000"
            >>
        ]},
        {"a signature that is not valid", refused, [
            <<
                "6c04000104000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000080167000161000000000000"
            >>
        ]},
        {"path of the header", refused, [
            <<
                "6c04000100000000010000002a00000001016f00030000002f612f0000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000"
            >>
        ]},
        {"interface: a_1.B", accepted, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000500"
                "0000615f312e4200000003017300010000004300000000000000"
            >>
        ]},
        {"interface: a", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000100"
                "0000610000000000000003017300010000004300000000000000"
            >>
        ]},
        {"interface: a.1b", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000400"
                "0000612e31620000000003017300010000004300000000000000"
            >>
        ]},
        {"interface: a-b.c", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000500"
                "0000612d622e6300000003017300010000004300000000000000"
            >>
        ]},
        {"interface: a..b", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000400"
                "0000612e2e620000000003017300010000004300000000000000"
            >>
        ]},
        {"interface: .a.b", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000400"
                "00002e612e620000000003017300010000004300000000000000"
            >>
        ]},
        {"interface: a.b.", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000400"
                "0000612e622e0000000003017300010000004300000000000000"
            >>
        ]},
        {"interface: ", refused, [
            <<
                "6c04000100000000010000002a00000001016f00020000002f61000000000000020173000000"
                "0000000000000000000003017300010000004300000000000000"
            >>
        ]},
        {"member: a_1", accepted, [
            <<
                "6c04000100000000010000002c00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730003000000615f310000000000"
            >>
        ]},
        {"member: 1a", refused, [
            <<
                "6c04000100000000010000002b00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300020000003161000000000000"
            >>
        ]},
        {"member: a.b", refused, [
            <<
                "6c04000100000000010000002c00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730003000000612e620000000000"
            >>
        ]},
        {"member: a-b", refused, [
            <<
                "6c04000100000000010000002c00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730003000000612d620000000000"
            >>
        ]},
        {"member: ", refused, [
            <<
                "6c04000100000000010000002900000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300000000000000000000000000"
            >>
        ]},
        {"error name: a.b_1", accepted, [
            <<
                "6c0300010000000001000000180000000401730005000000612e625f31000000050175000100"
                "0000"
            >>
        ]},
        {"error name: a", refused, [
            <<
                "6c03000100000000010000001800000004017300010000006100000000000000050175000100"
                "0000"
            >>
        ]},
        {"error name: a.1b", refused, [
            <<
                "6c0300010000000001000000180000000401730004000000612e316200000000050175000100"
                "0000"
            >>
        ]},
        {"error name: a-b.c", refused, [
            <<
                "6c0300010000000001000000180000000401730005000000612d622e63000000050175000100"
                "0000"
            >>
        ]},
        {"destination: a-b.c", accepted, [
            <<
                "6c04000100000000010000003e00000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000601730005000000612d622e"
                "63000000"
            >>
        ]},
        {"destination: :1.2", accepted, [
            <<
                "6c04000100000000010000003d00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000006017300040000003a312e32"
                "00000000"
            >>
        ]},
        {"destination: :a.1b", accepted, [
            <<
                "6c04000100000000010000003e00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000006017300050000003a612e31"
                "62000000"
            >>
        ]},
        {"destination: a", refused, [
            <<
                "6c04000100000000010000003a00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000060173000100000061000000"
                "00000000"
            >>
        ]},
        {"destination: a.1b", refused, [
            <<
                "6c04000100000000010000003d00000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000601730004000000612e3162"
                "00000000"
            >>
        ]},
        {"destination: :1.", refused, [
            <<
                "6c04000100000000010000003c00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000006017300030000003a312e00"
                "00000000"
            >>
        ]},
        {"destination: ", refused, [
            <<
                "6c04000100000000010000003900000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000060173000000000000000000"
                "00000000"
            >>
        ]},
        {"destination: :1", accepted, [
            <<
                "6c04000100000000010000003b00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000006017300020000003a310000"
                "00000000"
            >>
        ]},
        {"sender: org.freedesktop.DBus", accepted, [
            <<
                "6c04000100000000010000004d00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000007017300140000006f72672e"
                "667265656465736b746f702e4442757300000000"
            >>
        ]},
        {"sender: a b.c", refused, [
            <<
                "6c04000100000000010000003e00000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000007017300050000006120622e"
                "63000000"
            >>
        ]},
        {"an interface of 255 bytes", accepted, [
            <<
                "6c04000100000000010000002201000001016f00020000002f6100000000000002017300ff00"
                "0000612e"
            >>,
            {253, <<"62">>},
            <<"0003017300010000004300000000000000">>
        ]},
        {"a member of 255 bytes", accepted, [
            <<
                "6c04000100000000010000002801000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300ff000000"
            >>,
            {255, <<"61">>},
            <<"00">>
        ]},
        {"an error name of 255 bytes", accepted, [
            <<"6c03000100000000010000001001000004017300ff000000612e">>,
            {253, <<"62">>},
            <<"000501750001000000">>
        ]},
        {"a destination of 255 bytes", accepted, [
            <<
                "6c04000100000000010000003801000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000006017300ff000000612e"
            >>,
            {253, <<"62">>},
            <<"00">>
        ]},
        {"an interface of 256 bytes", refused, [
            <<
                "6c04000100000000010000002a01000001016f00020000002f61000000000000020173000001"
                "0000612e"
            >>,
            {254, <<"62">>},
            <<"000000000000000003017300010000004300000000000000">>
        ]},
        {"a member of 256 bytes", refused, [
            <<
                "6c04000100000000010000002901000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730000010000"
            >>,
            {256, <<"61">>},
            <<"0000000000000000">>
        ]},
        {"an error name of 256 bytes", refused, [
            <<"6c0300010000000001000000180100000401730000010000612e">>,
            {254, <<"62">>},
            <<"00000000000000000501750001000000">>
        ]},
        {"a destination of 256 bytes", refused, [
            <<
                "6c04000100000000010000003901000001016f00020000002f61000000000000020173000300"
                "0000612e620000000000030173000100000043000000000000000601730000010000612e"
            >>,
            {254, <<"62">>},
            <<"0000000000000000">>
        ]},
        {"the reserved path", refused, [
            <<
                "6c04000100000000010000004200000001016f001b0000002f6f72672f667265656465736b74"
                "6f702f444275732f4c6f63616c00000000000201730003000000612e62000000000003017300"
                "010000004300000000000000"
            >>
        ]},
        {"the reserved interface", refused, [
            <<
                "6c04000100000000010000004200000001016f00020000002f61000000000000020173001a00"
                "00006f72672e667265656465736b746f702e444275732e4c6f63616c00000000000003017300"
                "010000004300000000000000"
            >>
        ]},
        {"64 variants", accepted, [
            <<
                "6c040001c1000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {63, <<"000176">>},
            <<"0001790001">>
        ]},
        {"an empty array in 64 variants", accepted, [
            <<
                "6c040001c8000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {63, <<"000176">>},
            <<"000261730000000000000000">>
        ]},
        {"an array of bytes in 64 variants", accepted, [
            <<
                "6c040001c9000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {63, <<"000176">>},
            <<"00026179000000000100000001">>
        ]},
        {"65 variants", refused, [
            <<
                "6c040001c4000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {64, <<"000176">>},
            <<"0001790001">>
        ]},
        {"an empty array in 65 variants", refused, [
            <<
                "6c040001c8000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {64, <<"000176">>},
            <<"000261730000000000">>
        ]},
        {"an array of bytes in 65 variants", refused, [
            <<
                "6c040001c9000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {64, <<"000176">>},
            <<"00026179000100000001">>
        ]},
        {"an array of strings in 63 variants", accepted, [
            <<
                "6c040001c9000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {62, <<"000176">>},
            <<"00026173000000050000000000000000">>
        ]},
        {"a struct in 63 variants", accepted, [
            <<
                "6c040001c1000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {62, <<"000176">>},
            <<"0003287929000001">>
        ]},
        {"an array of strings in 64 variants", refused, [
            <<
                "6c040001cd000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {63, <<"000176">>},
            <<"0002617300000000050000000000000000">>
        ]},
        {"a struct in 64 variants", refused, [
            <<
                "6c040001c9000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {63, <<"000176">>},
            <<"00032879290000000000000001">>
        ]},
        {"a dict in 62 variants", accepted, [
            <<
                "6c040001ca000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {61, <<"000176">>},
            <<"0005617b79797d00000002000000000000000101">>
        ]},
        {"a header field of 62 variants", accepted, [
            <<
                "6c0400010000000001000000ec00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000c8"
            >>,
            {61, <<"017600">>},
            <<"0179000100000000">>
        ]},
        {"a dict in 63 variants", refused, [
            <<
                "6c040001ca000000010000003700000001016f00020000002f61000000000000020173000300"
                "0000612e6200000000000301730001000000430000000000000008016700017600"
            >>,
            {62, <<"000176">>},
            <<"0005617b79797d00000000020000000101">>
        ]},
        {"a header field of 63 variants", refused, [
            <<
                "6c0400010000000001000000ef00000001016f00020000002f61000000000000020173000300"
                "0000612e62000000000003017300010000004300000000000000c8"
            >>,
            {62, <<"017600">>},
            <<"0179000100">>
        ]}
    ].

%%% Messages that GLib wrote, kept as bytes: the one oracle of whole messages that
%%% this library did not write, and its only ones in big-endian. GLib is not needed
%%% to run the tests. Each was made in Python, once per byte order, as
%%%
%%%     m = Gio.DBusMessage.new_signal('/a', 'a.b', 'C')
%%%     m.set_serial(1)
%%%     m.set_byte_order(Gio.DBusMessageByteOrder.BIG_ENDIAN)
%%%     m.set_body(GLib.Variant('((y))', ((7,),)))
%%%     bytes(m.to_blob(Gio.DBusCapabilityFlags.NONE)).hex()
%%%
%%% The body that is expected is what GLib was given, written by hand.

glib_message_test_() ->
    [
        {binary_to_list(Sig) ++ " " ++ [Endian], fun() ->
            {ok, [Msg], <<>>} = unmarshal_data(binary:decode_hex(Hex)),
            #dbus_message{header = Header, body = Decoded} = Msg,
            ?assertEqual(Body, Decoded),
            ?assertMatch(
                #dbus_header{endian = Endian, type = ?TYPE_SIGNAL, serial = 1}, Header
            ),
            ?assertEqual(<<"/a">>, dbus_message:find_field(?FIELD_PATH, Msg)),
            ?assertEqual(<<"a.b">>, dbus_message:find_field(?FIELD_INTERFACE, Msg)),
            ?assertEqual(<<"C">>, dbus_message:find_field(?FIELD_MEMBER, Msg))
        end}
     || {Sig, Body, Little, Big} <- glib_messages(),
        {Endian, Hex} <- [{$l, Little}, {$B, Big}]
    ].

%% The signature, the body, and the message in little-endian and in big-endian.
glib_messages() ->
    [
        {<<"(y)">>, {7},
            <<
                "6c04010101000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670003287929000000000000000003017300010000004300000000000000"
                "07"
            >>,
            <<
                "4204010100000001000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670003287929000000000000000003017300000000014300000000000000"
                "07"
            >>},
        {<<"aa{sv}">>, [#{<<"a">> => 1}, #{}, #{<<"b">> => <<"x">>, <<"c">> => 2}],
            <<
                "6c04010150000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e620000000000080167000661617b73767d000000000003017300010000004300000000000000"
                "4c0000000a0000000100000061000179000100000000000030000000000000000100000062000173"
                "00000000010000007800000000000000010000006300017400000000000000000200000000000000"
            >>,
            <<
                "4204010100000050000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e620000000000080167000661617b73767d000000000003017300000000014300000000000000"
                "0000004c0000000a0000000161000179000100000000000000000030000000000000000162000173"
                "00000000000000017800000000000000000000016300017400000000000000000000000000000002"
            >>},
        {<<"a{s(y)}">>, #{<<"k">> => {7}},
            <<
                "6c04010111000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670007617b732879297d0000000003017300010000004300000000000000"
                "0900000000000000010000006b00000007"
            >>,
            <<
                "4204010100000011000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670007617b732879297d0000000003017300000000014300000000000000"
                "0000000900000000000000016b00000007"
            >>},
        {<<"ynqiuxt">>, {0, -32768, 0, -2147483648, 0, -9223372036854775808, 0},
            <<
                "6c04010120000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670007796e71697578740000000003017300010000004300000000000000"
                "0000008000000000000000800000000000000000000000800000000000000000"
            >>,
            <<
                "4204010100000020000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670007796e71697578740000000003017300000000014300000000000000"
                "0000800000000000800000000000000080000000000000000000000000000000"
            >>},
        {<<"ynqiuxt">>,
            {255, 32767, 65535, 2147483647, 4294967295, 9223372036854775807, 18446744073709551615},
            <<
                "6c04010120000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670007796e71697578740000000003017300010000004300000000000000"
                "ff00ff7fffff0000ffffff7fffffffffffffffffffffff7fffffffffffffffff"
            >>,
            <<
                "4204010100000020000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670007796e71697578740000000003017300000000014300000000000000"
                "ff007fffffff00007fffffffffffffff7fffffffffffffffffffffffffffffff"
            >>},
        {<<"v">>, {1, -2},
            <<
                "6c04010118000000010000003200000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670001760000030173000100000043000000000000000176000428797629"
                "000000000000000001016900feffffff"
            >>,
            <<
                "4204010100000018000000010000003201016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670001760000030173000000000143000000000000000176000428797629"
                "000000000000000001016900fffffffe"
            >>},
        {<<"a(ii)y">>, {[], 5},
            <<
                "6c04010109000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670006612869692979000000000003017300010000004300000000000000"
                "000000000000000005"
            >>,
            <<
                "4204010100000009000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670006612869692979000000000003017300000000014300000000000000"
                "000000000000000005"
            >>},
        {<<"s">>, <<"hé, 中"/utf8>>,
            <<
                "6c0401010d000000010000003200000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670001730000030173000100000043000000000000000800000068c3a92c"
                "20e4b8ad00"
            >>,
            <<
                "420401010000000d000000010000003201016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670001730000030173000000000143000000000000000000000868c3a92c"
                "20e4b8ad00"
            >>},
        {<<"dbog">>, {1.5, true, <<"/a/b">>, <<"a{sv}">>},
            <<
                "6c0401011c000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e620000000000080167000464626f670000000000000003017300010000004300000000000000"
                "000000000000f83f01000000040000002f612f620005617b73767d00"
            >>,
            <<
                "420401010000001c000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e620000000000080167000464626f670000000000000003017300000000014300000000000000"
                "3ff800000000000000000001000000042f612f620005617b73767d00"
            >>},
        {<<"yaxay">>, {1, [-1, 2], <<3, 4, 5>>},
            <<
                "6c0401011f000000010000003a00000001016f00020000002f610000000000000201730003000000"
                "612e6200000000000801670005796178617900000000000003017300010000004300000000000000"
                "0100000010000000ffffffffffffffff020000000000000003000000030405"
            >>,
            <<
                "420401010000001f000000010000003a01016f00000000022f610000000000000201730000000003"
                "612e6200000000000801670005796178617900000000000003017300000000014300000000000000"
                "0100000000000010ffffffffffffffff000000000000000200000003030405"
            >>},
        {<<"a{y(sa{sv})}aas">>,
            {#{9 => {<<"n">>, #{<<"l">> => [<<"p">>, <<"q">>]}}}, [[<<"r">>], []]},
            <<
                "6c04010154000000010000004200000001016f00020000002f610000000000000201730003000000"
                "612e620000000000080167000f617b792873617b73767d297d616173000000000301730001000000"
                "430000000000000036000000000000000900000000000000010000006e0000001e00000000000000"
                "010000006c000261730000000e000000010000007000000001000000710000001000000006000000"
                "010000007200000000000000"
            >>,
            <<
                "4204010100000054000000010000004201016f00000000022f610000000000000201730000000003"
                "612e620000000000080167000f617b792873617b73767d297d616173000000000301730000000001"
                "430000000000000000000036000000000900000000000000000000016e0000000000001e00000000"
                "000000016c000261730000000000000e000000017000000000000001710000000000001000000006"
                "000000017200000000000000"
            >>},
        {<<"">>, undefined,
            <<
                "6c04010100000000010000002a00000001016f00020000002f610000000000000201730003000000"
                "612e62000000000003017300010000004300000000000000"
            >>,
            <<
                "4204010100000000000000010000002a01016f00000000022f610000000000000201730000000003"
                "612e62000000000003017300000000014300000000000000"
            >>}
    ].

%%% `guides/types.md' says which Erlang value is which type, and nothing else does for who
%%% uses this library. Each row of its tables is tried here, as the reader would: a message
%%% is built, and read as its receiver reads it. A row that does not read is an error, and
%%% not a row less.

-define(TYPES_HEADER, "| D-Bus type | Signature | Type | Sent | Received |").

types_page_has_each_type_test() ->
    [Table | _] = types_tables(?TYPES_HEADER),
    Shown = [type_name(Type) || [_Name, _Signature, Type | _] <- Table],
    ?assertEqual([], (dbus_types() -- [empty]) -- Shown, "types without a line in guides/types.md").

types_page_values_test_() ->
    [
        {title(Row), fun() ->
            Call = received_args([term(Type)], [term(Sent)]),
            ?assertEqual(
                {unquoted(Signature), [term(Received)]},
                {dbus_message:get_signature(Call), dbus_message:get_args(Call)}
            ),
            ?assertEqual({ok, [term(Type)]}, dbus_message:parse_signature(unquoted(Signature)))
        end}
     || Table <- types_tables(?TYPES_HEADER),
        [_Name, Signature, Type, Sent, Received] = Row <- Table
    ].

types_page_ranges_test_() ->
    [Table] = types_tables("| Type | From | To |"),
    [
        {title(Row), fun() ->
            [Min, Max] = [term(From), term(To)],
            Received = [received_args([term(Type)], [N]) || N <- [Min - 1, Min, Max, Max + 1]],
            ?assertMatch([refused, #dbus_message{}, #dbus_message{}, refused], Received),
            [_, First, Last, _] = Received,
            ?assertEqual([Min, Max], lists:append([dbus_message:get_args(M) || M <- [First, Last]]))
        end}
     || [Type, From, To] = Row <- Table
    ].

types_page_guesses_test_() ->
    [Table] = types_tables("| Sent | Type that is guessed | Received |"),
    [
        {title(Row), fun() ->
            Call = received_args([variant], [term(Sent)]),
            ?assertEqual([term(Received)], dbus_message:get_args(Call)),
            ?assertEqual(
                [#dbus_variant{type = term(Type), value = term(Received)}],
                dbus_message:get_typed_args(Call)
            )
        end}
     || [Sent, Type, Received] = Row <- Table
    ].

types_page_refusals_test_() ->
    [Table] = types_tables("| Refused | What to write |"),
    [
        {title(Row), fun() ->
            ?assertEqual(refused, received_args([variant], [term(Refused)])),
            ?assertNotEqual(refused, received_args([variant], [term(Written)]))
        end}
     || [Refused, Written] = Row <- Table
    ].

types_page_arguments_test_() ->
    [Table] = types_tables("| Types | Values | `dbus_message:get_args/1` | `dbus_rpc:call/2` |"),
    [
        {title(Row), fun() ->
            Call = received_args(term(Types), term(Values)),
            ?assertEqual(
                {term(Args), term(Returned)},
                %% The second is what `dbus_rpc:call/2' returns of a reply.
                {dbus_message:get_args(Call), dbus_method_return:cast(Call)}
            )
        end}
     || [Types, Values, Args, Returned] = Row <- Table
    ].

received_args(Types, Values) ->
    Call = dbus_method_call:build(<<"C">>, <<"/a">>, {Types, Values}, []),
    case dbus_message:as_received(Call, 1) of
        {ok, Received} -> Received;
        {error, {marshal, {invalid_parameters, Types}}} -> refused
    end.

%% The types of `dbus.hrl', read there so that one that is added wants its line.
dbus_types() ->
    {ok, Forms} = epp:parse_file(repository_file("include/dbus.hrl"), []),
    [Union] = [T || {attribute, _, type, {dbus_type, {type, _, union, T}, []}} <- Forms],
    [
        case Type of
            {atom, _, Name} -> Name;
            {type, _, tuple, [{atom, _, Name} | _]} -> Name
        end
     || Type <- Union
    ].

type_name(Cell) ->
    case term(Cell) of
        Type when is_atom(Type) -> Type;
        Type -> element(1, Type)
    end.

%% The rows of each table that has this header, as lists of cells. There is one at least.
types_tables(Header) ->
    {ok, Page} = file:read_file(repository_file("guides/types.md")),
    [_ | Tables] = binary:split(Page, iolist_to_binary([Header, "\n"]), [global]),
    ?assertNotEqual([], Tables, Header),
    [table_rows(Table) || Table <- Tables].

table_rows(Table) ->
    [_Separator | Lines] = binary:split(Table, <<"\n">>, [global]),
    Rows = lists:takewhile(fun(Line) -> binary:first(<<Line/binary, " ">>) =:= $| end, Lines),
    ?assertNotEqual([], Rows),
    [table_cells(Row) || Row <- Rows].

table_cells(Row) ->
    [<<>> | Cells] = binary:split(Row, <<"|">>, [global]),
    [string:trim(Cell) || Cell <- lists:droplast(Cells)].

title(Cells) ->
    binary_to_list(iolist_to_binary(lists:join(" | ", Cells))).

unquoted(Cell) ->
    [<<>>, Text, <<>>] = binary:split(Cell, <<"`">>, [global]),
    Text.

%% The value of a cell, in which a record may be.
term(Cell) ->
    {ok, Tokens, _} = erl_scan:string(binary_to_list(unquoted(Cell)) ++ "."),
    {ok, [Expr]} = erl_parse:parse_exprs(Tokens),
    {value, Term, _} = erl_eval:expr(variants_as_tuples(Expr), []),
    Term.

%% `erl_eval' knows of no record.
variants_as_tuples({record, Anno, dbus_variant, Fields}) ->
    [Type, Value] = [
        variants_as_tuples(Field)
     || Name <- [type, value], {record_field, _, {atom, _, N}, Field} <- Fields, N =:= Name
    ],
    {tuple, Anno, [{atom, Anno, dbus_variant}, Type, Value]};
variants_as_tuples(Expr) when is_tuple(Expr) ->
    list_to_tuple(variants_as_tuples(tuple_to_list(Expr)));
variants_as_tuples(Exprs) when is_list(Exprs) ->
    [variants_as_tuples(Expr) || Expr <- Exprs];
variants_as_tuples(Other) ->
    Other.

%% `src' is a link to that of the repository, where rebar3 builds.
repository_file(Name) ->
    filename:join([code:lib_dir(dbus), "src", "..", Name]).

-endif.
