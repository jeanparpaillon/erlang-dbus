# Wire format: every valid message is decoded, and a complete one never waits

**Feature:** [#80](https://github.com/jeanparpaillon/erlang-dbus/issues/80),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** agreed; tasks 6.13 to 6.18 are
[#87](https://github.com/jeanparpaillon/erlang-dbus/issues/87) to [#92](https://github.com/jeanparpaillon/erlang-dbus/issues/92)

This is the design of how `dbus_marshaller` decides that a message is
complete, of which values it takes, and of what the connection does with a
message whose type it does not know.

## 1. Goal

- Any message the specification allows is decoded and delivered, whatever the
  types in its body and whatever its byte order.
- Any value a D-Bus type allows can be sent. A value it does not allow is
  refused by `send/2`, and is neither altered nor sent.
- No valid message from a peer stops or freezes the connection.

Out of scope: refusing what is *invalid* in content, which is
[#83](https://github.com/jeanparpaillon/erlang-dbus/issues/83) (size limits,
names, the type `INVALID`, a zero serial, and object paths and UTF-8 in what is
received). Sending them is §3.5.

## 2. What is wrong today

Checked at `60202ac`, on a private session bus or on the decoder alone.

| # | Case | What happens |
|---|---|---|
| 1 | Received: a body that ends in a struct shorter than 8 bytes, `(y)` | The connection freezes: nothing more is delivered, calls time out |
| 2 | Received: an array of dicts, `aa{sv}` | The connection process stops. Sending one is refused |
| 3 | Received: a valid message with an unknown header field holding a `uint64`, cut by the socket inside the padding before that value | An error instead of `more`, which stops the connection |
| 4 | Received: a complete message whose body is shorter than its signature says | The connection freezes, as in 1 |
| 5 | Received: a message of an unknown type | The connection process stops |
| 6 | Sent: a bare map, or `{}`, as the value of a variant | Signatures `a{vv}` and `()`, which the specification forbids: the bus closes the connection |
| 7 | Sent: -32768 or -32767 as `int16`, -2147483648 as `int32`, and some negative integers in a variant | Refused, though valid |
| 8 | Sent: a value out of the range of `int64`, `uint64` or `byte` | Truncated: -1 as a `byte` arrives as 255 |

To know whether the list was complete, 3000 random bodies were written by
GLib's `GDBusMessage` in both byte orders and decoded here. **876 of the 6000
messages failed (15%)**: 208 froze, 668 were errors. Cases 1 and 2 account for
all of them: with the design below, prototyped outside the repository, the 6000
decode to the values GLib was given.

The property suite does not see cases 1, 2 and 7 because its generators avoid
them, under the marks `BUG-1` to `BUG-5`.

## 3. Design

### 3.1 Completeness is decided once, from the fixed header

Cases 1, 3 and 4 have one cause. `more` means "the bytes are not all here", but
it is answered by every level of the decoder, each from its own guess of how
many bytes it needs. A guess too high freezes the connection; one too low
raises.

The specification gives the length of a message in its first 16 bytes
("Message Format"): the length of the header fields array is the `UINT32` at
offset 12, and the length of the body is the one at offset 4.

```text
total = 16 + fields + padding to 8 + body
```

So `unmarshal_header/1` reads those 16 bytes and then:

| Bytes received | Answer |
|---|---|
| fewer than 16 | `more` |
| 16 or more, with a wrong version or byte order mark | `{error, bad_header}` |
| fewer than `total` | `more` |
| `total` or more | the header fields, the body and the rest are cut out, and each is decoded on its own |

**Once a message is cut out, `more` is no longer an answer.** A value that
wants bytes beyond its slice does not fit its signature: it is
`{error, bad_header}` in the header, and `{error, body_parse_error}` in the body.
A signature cut short (`a`) is the same error.

- `unmarshal_data/1,2` keep their answers and their types. `more` has two
  causes left: bytes missing from `total`, and descriptors still in flight.
- `unmarshal/4` keeps `more` internally, for "this slice is short". The struct
  clause loses its test on 8 bytes: a struct is aligned to 8, not 8 bytes long.
- The fields are decoded once per message, where today they are decoded again
  at each `recv` until the body is complete.
- The limits of #83 become comparisons on `fields` and `total`, at the one
  place where nothing has been buffered for them yet.

### 3.2 A dict is an array

`{dict, K, V}` is this library's spelling of `a{kv}`: it is aligned to 4, as an
array, and its entries to 8. `padding/1` has a clause for the atom `dict`, which
no type is, and none for the tuple; `pad/2` has none either. Both take
`{dict, _, _}`. Nothing else is needed for an array of dicts, in either
direction.

### 3.3 Integers

- Every integer type accepts exactly its range and refuses the rest. The error
  is the one `send/2` gives today for a body off its signature:
  `{error, {marshal, {invalid_parameters, Types}}}`.
- A bare integer in a variant gets the first type that holds it, among
  `int16`, `int32` and `int64` for a negative one. The choice for the others
  does not change, since it is visible to peers: `uint16` below 32768, then
  `uint32`, then `uint64`.

### 3.4 The encoder writes only signatures the decoder accepts

`marshal_signature/1` documents that what it produces "always parses back". It
does not for a struct with no field or for a dict whose key is not a basic type.
Both are refused there, with the reasons the parser already has: `empty_struct`
and `bad_dict_key`.

A bare map in a variant is therefore refused, because the type inferred for it
is `a{vv}`. The caller states the type:

```erlang
#dbus_variant{type = {dict, string, variant}, value = #{<<"k">> => 1}}
```

**Decided on review, 2026-12-18:** refused. Inferring `a{sv}` would guess the type
of the keys, and an error can become a success later without breaking anyone,
where the contrary cannot.

A bare binary in a variant is a `string`, at any depth. Bytes need their type,
`{array, byte}`: without it, those that are not a valid string are refused (§3.5),
and the others are sent as one.

**Decided on 2026-12-19 (task 6.20):** it was `{array, byte}`, which a peer that
expects a string refuses or ignores, with no error here. A binary is a string
everywhere else in the API, and a bare atom was already sent as one. So it is not
refused, as a map is: its type is not a guess.

A bare list in a variant is refused, at any depth. The caller states its type,
`{array, string}` for one of strings, and writes text as a binary.

**Decided on 2026-12-19 (task 6.21):** a list was taken for text, so that
`[<<"a">>, <<"b">>]` was sent as the string `ab`. Accepting flat text alone would
leave `[]` and `[1, 2]`, which are text too, and a type chosen from the elements
would change with them. As for a map, the error can become a success later.

### 3.5 The encoder writes only strings and paths the bus accepts

The bus disconnects the sender of a `string` that is not UTF-8 or that holds a nul
byte, and of an `object_path` that breaks "Valid Object Paths". The connection has
one sender for every object it serves, so a method that returned one such string
took them all down. `marshal/3` refuses both, with the error of a value of another
type, wherever the value is: an argument, a variant, the key of a dict, the `PATH`
of the header.

**On sending only.** What is read is left to #83, and so are the names of the
header fields, the values of type `signature`, and the limits on sizes.

### 3.6 A message of an unknown type is ignored by the connection

"Unknown types must be ignored" (Message Format), and they "must still be
well-formed" (Invalid Protocol and Spec Extensions). So the decoder treats it as
any other message, and `dbus_connection` drops it when dispatching, before it
asks for its type:

- the descriptors it carries are closed, as for any message nobody takes
  delivery of;
- nobody receives it, so `dbus_message:get_type/1` keeps its five answers;
- the type of `#dbus_header.type` widens from the five known codes to `byte()`,
  which is what the wire holds.

Type 0, `INVALID`, is not unknown but forbidden: it is left to #83.

In a check on a session bus, a message of type 5 sent to another connection did
not reach it. The case is mostly that of a peer connected without a bus.

## 4. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | **Decided:** erlang-dbus, the wire format, and one clause of the connection for §3.6. |
| 2 | Specification | **Decided:** "Message Format", "Marshalling containers", "Valid Signatures", and "Invalid Protocol and Spec Extensions", which has an invalid message drop the connection: the errors of §3.1 stop it, as decoding errors already do. |
| 3 | Public API | **Decided:** no export changes. Breaking before 1.0.0, only for what was wrong: an integer out of range and a variant holding a bare map or `{}` are errors of `send/2`. The type `signature_error()` takes a D-Bus type beside a byte in `bad_dict_key`. |
| 4 | Processes and delivery | **Decided:** unchanged. A message refused on sending costs its caller an error, not the connection to everyone. |
| 5 | Wire | **Decided:** §3. Variants keep decoding to their bare value. Descriptors are still claimed after the bytes are complete. |
| 6 | The chain | **Decided:** ex_dbus needs no change. It gets the fixes with `mix deps.update dbus`; properties ([ex_dbus#4](https://github.com/jeanparpaillon/ex_dbus/issues/4)) are where `a{sv}` and variants become common. |
| 7 | Failure | **Decided:** §3.1 and §3.6. **Left to #83:** whether the valid messages that precede an invalid one in the same read are delivered; today they are lost with the connection. |
| 8 | Tests and docs | **Decided:** §5. |

## 5. Tests and checks

Each fix removes the `BUG-n` workaround that hid it, in the same task: the
properties are then the test that was missing.

- **PropEr**: the generators draw whole integer ranges and arrays of dicts, and
  `?SLACK` and the guard element go. `prop_incremental_decode` draws header
  fields of unknown codes with 8-byte values, which is what reaches case 3. A
  new property: a complete message never answers `more`, however its bytes are
  damaged after the fixed header.
- **EUnit**: in `dbus_marshaller`, a dozen messages written by GLib, in both byte
  orders, kept as bytes. They are an oracle this library did not write, and the
  only whole big-endian messages of the suite; GLib itself is not a
  dependency. In `dbus_connection`, beside the framing tests, a message of an
  unknown type with descriptors.
- **Common Test**, a new `test/dbus_wire_SUITE.erl`, on a session bus: `busctl`
  emits `(y)`, `aa{sv}` and a nested mix towards a subscriber, and a plain signal
  after each proves that the connection goes on. The same shapes are then sent by
  this library, since the bus closes the connection of whoever sends an invalid
  message. The first half skips without `busctl`, which the CI runner has: the
  `ubuntu-24.04` image comes with systemd 255.
- The checks are `make checks`, `make tests` and
  `dbus-run-session -- rebar3 ct`. The suite skips without a bus, so the output
  has to show that it ran.

The prototype passed EUnit, the properties at `-n 1000` without the workarounds,
Common Test and Dialyzer. It is not in the repository.

## 6. Effect on the drafts 6.6 to 6.8

They belong to #83 and are to be read again when it is planned:

- [6.6](issues/6_6.md): the dead clause of `unmarshal_header_fields/2` is gone
  already. The rest stands.
- [6.7](issues/6_7.md): the limits on arrays and messages apply in the framing
  of §3.1.
- [6.8](issues/6_8.md): its first item is about the guard element, which is gone.

## 7. Tasks

In workstream 6, which holds the earlier fixes of the marshaller and of the
connection.

| Task | Outcome | Requires |
|---|---|---|
| 6.13 | A message is complete or not from its fixed header, and a complete one is decoded or refused, never waited for (cases 1, 3, 4; `BUG-4`) | – |
| 6.14 | An array of dicts is sent and received (case 2; `BUG-5`) | – |
| 6.15 | Every integer type takes its whole range and refuses the rest, in a variant too (cases 7, 8; `BUG-1` to `BUG-3`) | – |
| 6.16 | A signature the specification forbids is refused before it is sent (case 6) | – |
| 6.17 | A message of an unknown type is ignored, and its descriptors are closed (case 5) | – |
| 6.18 | The shapes of §2 cross a real bus in both directions in CI, and no comment cites the missing triage document | 6.13 to 6.16 |
| 6.19 | A string or an object path that the bus would refuse is refused by `send/2`, and the connection goes on (§3.5) | – |

6.13 comes first: it is the one that freezes a connection silently. 6.13 to 6.16
all change `dbus_marshaller`, so they are better done one after the other; 6.17
is apart.
