# D-Bus types and Erlang values

Each argument of a D-Bus message has a type. This page says how the type is written in Erlang, which
value a builder takes for it, and which value is in a message that is received.

The types and the values are two lists of the same length. For a method that takes a string and a
dictionary, which D-Bus writes `sa{sv}`:

```erlang
Types = [string, {dict, string, variant}],
Values = [<<"report.pdf">>, #{<<"copies">> => #dbus_variant{type = uint32, value = 2}}],
Call = dbus_method_call:build(<<"Print">>, <<"/com/example/Printer">>, {Types, Values}, [
    {interface, <<"com.example.Printer">>},
    {destination, <<"com.example.Printer">>}
]).
```

`dbus_method_return:build/3` and `dbus_signal:build/4` take the same two lists.
`dbus_message:parse_signature/1` gives the types of a signature, as in the documentation of a service
or in what `busctl introspect` shows. The record `#dbus_variant{}` is in `dbus.hrl`:

```erlang
-include_lib("dbus/include/dbus.hrl").
```

## Each type

| D-Bus type | Signature | Type | Sent | Received |
|---|---|---|---|---|
| `BYTE` | `y` | `byte` | `255` | `255` |
| `BOOLEAN` | `b` | `boolean` | `true` | `true` |
| `INT16` | `n` | `int16` | `-5` | `-5` |
| `UINT16` | `q` | `uint16` | `5` | `5` |
| `INT32` | `i` | `int32` | `-5` | `-5` |
| `UINT32` | `u` | `uint32` | `5` | `5` |
| `INT64` | `x` | `int64` | `-5` | `-5` |
| `UINT64` | `t` | `uint64` | `5` | `5` |
| `DOUBLE` | `d` | `double` | `1.5` | `1.5` |
| `STRING` | `s` | `string` | `<<"text">>` | `<<"text">>` |
| `OBJECT_PATH` | `o` | `object_path` | `<<"/com/example">>` | `<<"/com/example">>` |
| `SIGNATURE` | `g` | `signature` | `<<"a{sv}">>` | `<<"a{sv}">>` |
| `UNIX_FD` | `h` | `unix_fd` | `0` | `0` |
| `ARRAY` | `as` | `{array, string}` | `[<<"a">>, <<"b">>]` | `[<<"a">>, <<"b">>]` |
| `ARRAY` of `BYTE` | `ay` | `{array, byte}` | `<<1, 2, 3>>` | `<<1, 2, 3>>` |
| `STRUCT` | `(si)` | `{struct, [string, int32]}` | `{<<"a">>, -5}` | `{<<"a">>, -5}` |
| `ARRAY` of `DICT_ENTRY` | `a{su}` | `{dict, string, uint32}` | `#{<<"a">> => 5}` | `#{<<"a">> => 5}` |
| `VARIANT` | `v` | `variant` | `#dbus_variant{type = uint32, value = 5}` | `5` |

- **A string is a binary**, in UTF-8 and without a nul byte: `<<"é"/utf8>>`, and not `<<"é">>`, which
  is one byte of Latin-1.
- **An array of bytes is a binary**, and any other array is a list.
- A dictionary is a map. Its keys are of a type that holds no other, and not variants.
- The types nest: `{array, {struct, [string, {dict, string, variant}]}}` is `a(sa{sv})`.
- The value of a `unix_fd` is not a descriptor: see [below](#file-descriptors).

### What else is taken

A builder takes these too. They are not received as they are sent:

| D-Bus type | Signature | Type | Sent | Received |
|---|---|---|---|---|
| `DOUBLE` | `d` | `double` | `1` | `1.0` |
| `STRING` | `s` | `string` | `"text"` | `<<"text">>` |
| `STRING` | `s` | `string` | `text` | `<<"text">>` |
| `OBJECT_PATH` | `o` | `object_path` | `"/com/example"` | `<<"/com/example">>` |
| `SIGNATURE` | `g` | `signature` | `"a{sv}"` | `<<"a{sv}">>` |
| `ARRAY` of `BYTE` | `ay` | `{array, byte}` | `[1, 2, 3]` | `<<1, 2, 3>>` |
| `STRUCT` | `(si)` | `{struct, [string, int32]}` | `[<<"a">>, -5]` | `{<<"a">>, -5}` |
| `ARRAY` of `DICT_ENTRY` | `a{su}` | `{dict, string, uint32}` | `[{<<"a">>, 5}]` | `#{<<"a">> => 5}` |

A list that is sent as a string is a list of bytes, and not of characters: `"é"` is refused.

## Integers

An integer that its type does not hold is refused. It is never cut to fit.

| Type | From | To |
|---|---|---|
| `byte` | `0` | `255` |
| `int16` | `-32768` | `32767` |
| `uint16` | `0` | `65535` |
| `int32` | `-2147483648` | `2147483647` |
| `uint32` | `0` | `4294967295` |
| `int64` | `-9223372036854775808` | `9223372036854775807` |
| `uint64` | `0` | `18446744073709551615` |

## Doubles that are atoms

D-Bus allows three values that no Erlang float has. They are atoms, sent and received:

| D-Bus type | Signature | Type | Sent | Received |
|---|---|---|---|---|
| Not a number | `d` | `double` | `nan` | `nan` |
| Positive infinity | `d` | `double` | `infinity` | `infinity` |
| Negative infinity | `d` | `double` | `neg_infinity` | `neg_infinity` |

**Any peer may send one**, so a `double` that is received may be an atom: check it with `is_float/1`
before any arithmetic.

## Variants

A variant is a value that says its own type. `a{sv}`, a dictionary of variants, is how most services
take options and give properties.

**To send one, say its type** with `#dbus_variant{}`. A peer may refuse a `uint16` where it expects a
`uint32`, and nothing in the value `5` says which one it is.

**A variant that is received is its bare value**, at any depth. `dbus_message:get_args/1` gives `5`
for an `int32` and for a `uint32`, and a binary for a string, for an object path and for an array of
bytes. `dbus_message:get_typed_args/1` gives each variant as a `#dbus_variant{}`, with its type. It is
also the one to use for a value that is to be sent back: the types are then those that came.

### A type that is not said

Without `#dbus_variant{}`, the type of a variant is guessed from its value:

| Sent | Type that is guessed | Received |
|---|---|---|
| `true` | `boolean` | `true` |
| `<<"text">>` | `string` | `<<"text">>` |
| `text` | `string` | `<<"text">>` |
| `nan` | `string` | `<<"nan">>` |
| `1.5` | `double` | `1.5` |
| `0` | `uint16` | `0` |
| `32767` | `uint16` | `32767` |
| `32768` | `uint32` | `32768` |
| `4294967295` | `uint32` | `4294967295` |
| `4294967296` | `uint64` | `4294967296` |
| `-1` | `int16` | `-1` |
| `-32768` | `int16` | `-32768` |
| `-32769` | `int32` | `-32769` |
| `-2147483648` | `int32` | `-2147483648` |
| `-2147483649` | `int64` | `-2147483649` |
| `{<<"a">>, 5}` | `{struct, [string, uint16]}` | `{<<"a">>, 5}` |

A positive integer is never guessed to be signed, and a service that expects an `int32` may refuse it.
Bytes are guessed to be a string, and refused when they are not valid UTF-8.

A map and a list are refused, since nothing says the type of what they hold. So are bytes that are
not text, and the empty tuple: D-Bus has no structure without a field.

| Refused | What to write |
|---|---|
| `#{<<"a">> => 5}` | `#dbus_variant{type = {dict, string, uint32}, value = #{<<"a">> => 5}}` |
| `[<<"a">>, <<"b">>]` | `#dbus_variant{type = {array, string}, value = [<<"a">>, <<"b">>]}` |
| `[]` | `#dbus_variant{type = {array, string}, value = []}` |
| `"text"` | `<<"text">>` |
| `<<255, 0>>` | `#dbus_variant{type = {array, byte}, value = <<255, 0>>}` |

## The arguments of a message

A builder takes a list of values, with one argument as with several. What is received depends on the
function that reads it:

| Types | Values | `dbus_message:get_args/1` | `dbus_rpc:call/2` |
|---|---|---|---|
| `[]` | `[]` | `[]` | `undefined` |
| `[string]` | `[<<"a">>]` | `[<<"a">>]` | `<<"a">>` |
| `[string, uint32]` | `[<<"a">>, 5]` | `[<<"a">>, 5]` | `{<<"a">>, 5}` |
| `[{struct, [string, uint32]}]` | `[{<<"a">>, 5}]` | `[{<<"a">>, 5}]` | `{<<"a">>, 5}` |
| `[{array, string}]` | `[[<<"a">>]]` | `[[<<"a">>]]` | `[<<"a">>]` |

- `dbus_message:get_args/1` always gives a list, with one value for each argument. It reads any
  message: a call, a reply or a signal.
- `dbus_rpc:call/2` returns `{ok, Value}`, where `Value` is that of the last column: the bare value
  of one argument, and a tuple for several. Two arguments and one structure of two fields are then the
  same. `dbus_rpc:call_message/2` returns the message, for `dbus_message:get_args/1`.

## File descriptors

The value of a `unix_fd` is an index, from 0, in the descriptors that go with the message. They are in
its field `fds`:

```erlang
Call = dbus_method_call:build(<<"Print">>, <<"/com/example/Printer">>, {[unix_fd], [0]}, Options),
dbus_rpc:call(Conn, Call#dbus_message{fds = [Fd]}).
```

In a message that is received, `dbus_message:fd/2` gives the descriptor of an index:

```erlang
[Index] = dbus_message:get_args(Message),
{ok, Fd} = dbus_message:fd(Index, Message).
```

## What is refused

Nothing is checked when the message is built. `dbus_connection:send/2` and `dbus_rpc:call/2` return
`{error, {marshal, {invalid_parameters, Types}}}` when a value is not of its type, when there are not
as many values as types, and for what D-Bus does not allow: a string that is not UTF-8, a path that is
not one, an array over 64 MiB, or containers that are nested more than 64 deep. Nothing is sent then,
and the connection goes on.

`dbus_message:as_received/2` gives the same error, and needs no bus: it shows what a message would be
for who receives it.
