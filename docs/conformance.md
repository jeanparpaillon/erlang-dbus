# Conformance: what the library covers of the specification, and what it refuses

**Feature:** [#83](https://github.com/jeanparpaillon/erlang-dbus/issues/83),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** agreed; tasks 6.6, 6.7 and 6.23 to 6.26 are
[#120](https://github.com/jeanparpaillon/erlang-dbus/issues/120) to [#125](https://github.com/jeanparpaillon/erlang-dbus/issues/125)

This is the design of the checklist of what is covered, and of the gaps to close
before it can be written. [wire-format.md](wire-format.md) is the design of how valid
messages are decoded; this one is about the invalid ones.

## 1. Goal

- A developer reads on one page what is covered, what is not, and why.
- `send/2` refuses what the specification forbids to send. Today the bus answers it by
  closing the connection.
- What must not be accepted is not delivered.

Out of scope, and listed as such on the page: what only a message bus implements, and
`Introspectable`, `Properties`, `ObjectManager` and the introspection format, which are
ex_dbus's. The failures of authentication are
[#84](https://github.com/jeanparpaillon/erlang-dbus/issues/84)'s, except for §3.5.

## 2. What is wrong today

Checked at `873cb2f`. 60 messages, most of them made by hand to break one rule each,
were given to `dbus_marshaller:unmarshal_data/1` and to libdbus, the reference
implementation. What is sent was checked on a private session bus, with a call to the
bus after each message.

### 2.1 A valid message stops the connection

A `double` that is a NaN or an infinity is valid ("Basic types": IEEE 754). It does not
match `float` in the bit syntax, so that the message is an error, and an error stops the
connection. Any process of the bus can do it to whoever has a rule for the signal:

```sh
dbus-send --session --type=signal /a a.b.M double:nan
```

### 2.2 Each invalid message sent costs the connection

`send/2` accepted all of these, and the bus then closed the connection, with the names
and the exports of every process that uses it:

| Sent | Clause |
|---|---|
| An interface, member, error name or destination that is not valid, or is over 255 bytes | "Valid Names" |
| A value of type `signature` that is not one | "Valid Signatures" |
| The path or the interface `org.freedesktop.DBus.Local` | "Header Fields" |
| A variant nested deeper than 64 | "Marshalling containers" |
| An array over 64 MiB | "Marshalling containers" |

### 2.3 What must not be accepted is delivered

libdbus refuses all of these, and they are accepted here:

- type 0, and a zero serial;
- a string that is not UTF-8 or that holds a nul byte, an invalid object path, an
  invalid value of type `signature`;
- field code 0, a known field of the wrong type, a known field given twice, a field
  missing that the type of the message requires;
- an invalid name, in any header field;
- variants nested deeper than 64.

Nothing is refused for its size. A header that announces 128 MiB or more is waited for.

The bus refuses them all before they reach a client, so this half matters mostly on a
connection without a bus.

### 2.4 An address of an unknown transport hides the next one

`vsock:cid=3;unix:path=/run/bus` is an error, and the second address is not tried: a key
has to be an atom that exists already. The format "supports new kinds of transport"
("Invalid Protocol and Spec Extensions").

## 3. Design

### 3.1 Doubles

A `double` is decoded to a float, or to one of the atoms `nan`, `infinity` and
`neg_infinity`, which Erlang has no float for. The encoder takes the same atoms where the
type is stated. A bare atom in a variant stays a string. The payload of a NaN is not kept.

### 3.2 One set of checks, for both directions

An internal module, `dbus_valid`, has one predicate per rule: string, object path,
signature, interface, member, bus name, error name. It replaces the two checks of an object
path, in `dbus_marshaller` and in `dbus_connection`.

The header is checked by one function for both directions, from a table of the known fields:
type, predicate, and the message types that require it.

### 3.3 Sending

`marshal_message/1` refuses everything in §2.2, a message without a required field, and one
over 128 MiB. `send/2` returns `{error, {marshal, Reason}}`, as it does for an invalid string,
and writes nothing.

### 3.4 Receiving

**An invalid message closes the connection**, as an undecodable one does today.

- The specification asks for it: a violation "should result in immediately dropping the
  connection".
- GLib does it. sd-bus drops the message and goes on.
- After a violation, nothing says that the rest of the stream can be trusted.

The valid messages that came before it, in the same read, are delivered first: today they are
lost. `unmarshal_data/2` returns them with the rest, and the connection decodes again until it
is told `more` or an error.

**Everything is checked**, since the cost is small. The time to decode one message, the
best of 30 runs, with a prototype of these checks:

| Message | Before | After |
|---|---|---|
| A signal with no argument | 1.0 µs | 2.0 µs |
| `NameOwnerChanged`, three strings | 1.3 µs | 3.1 µs |
| `PropertiesChanged`, ten properties | 5.5 µs | 8.5 µs |
| 1000 strings of 40 bytes | 94 µs | 198 µs |
| One string of 1 MiB | 1.2 µs | 179 µs |

The limits on sizes are compared in `unmarshal_header/1`, before anything is buffered for the
message.

The depth is counted as libdbus does: an array that is empty, or whose items are all of one
width, is not a level. A bus lets such a message through, and refusing it would close the
connection of whoever it is for.

A unique name of one element, as `:1`, is refused, as GLib and sd-bus do. libdbus takes it.

Two things are accepted, on purpose:

- the reserved path and interface `org.freedesktop.DBus.Local`: the specification says that
  they should not be *sent*. libdbus refuses them;
- a key given twice in a dict, which implementations "are not required to reject". The last
  one wins.

### 3.5 Addresses and authentication

- A key that is not known is kept as a binary, and makes its own address unusable, not the
  list. The connection goes to the next one.
- Two transitions of `dbus_auth_client_mech` leave the diagram of "Client states". An unknown
  command while waiting for `DATA` goes to the state that waits for `OK`; and after
  `NEGOTIATE_UNIX_FD`, any answer but `AGREE_UNIX_FD` and `ERROR` has to disconnect.

### 3.6 The page

`docs/specification.md`, a page of HexDocs that the README links to.

- At its top: this is a client library, and what only a bus implements is not covered, on
  purpose.
- Then a table per chapter, with a line for each section of the specification: *covered*,
  *partly*, with what is missing, *not covered* or *out of scope*.
- The last column names the test that proves a covered line. It is on the same page: two lists
  would drift apart.
- `tools/check-specification.sh`, run by CI as `make specification`, fails when a heading of
  `docs/specifications.html` has no line, or when a covered line names no test that exists.
  It does not prove that the test is the right one: that is for the review.

## 4. The sections, as they will be listed

| Section | Today | After |
|---|---|---|
| Type System | Partly: §2.1, §2.3 | Covered |
| Marshaling | Partly: §2.2, no limit on sizes | Covered |
| Message Format, Header Fields | Partly: §2.3 | Covered, except for the flag `ALLOW_INTERACTIVE_AUTHORIZATION` |
| Valid Names | Not covered | Covered |
| Message Types | Covered | Covered |
| Invalid Protocol and Spec Extensions | Partly: §2.3, §2.4 | Covered |
| Authentication Protocol, client side | Partly: §3.5 | Covered. The server side is out of scope |
| `EXTERNAL`, `DBUS_COOKIE_SHA1`, `ANONYMOUS` | Covered | Covered |
| Server Addresses | Partly: §2.4 | Covered. The `guid` of an address is read, and not compared |
| `unix:`, `tcp:`, `nonce-tcp:` | Covered | Covered, to connect |
| `launchd:`, `unixexec:`, `autolaunch:` | Not covered | Not covered: the next address is tried |
| `systemd:`, and every listening address | Out of scope | Out of scope |
| UUIDs, `Peer` | Covered | Covered, except for the machine ID on Windows |
| `Introspectable`, `Properties`, `ObjectManager`, Introspection Data Format | Out of scope | Out of scope: ex_dbus |
| Match Rules | Covered | Covered |
| Message routing, eavesdropping policy, activation | Out of scope | Out of scope |
| Login session bus | Partly | Partly: the variable, then `/run/user/<uid>/bus`. No X11 property |
| System bus | Covered | Covered |
| `Hello`, `RequestName`, `ReleaseName`, `AddMatch`, `RemoveMatch` | Covered, in `dbus_bus` | Covered |
| The other methods of the bus, and `Monitoring`, `Stats`, `Verbose` | Called with `dbus_rpc` | The same: no function of their own |

## 5. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | **Decided:** erlang-dbus: the wire format, and one loop of the connection. §3.5 is in the address and authentication layers. |
| 2 | Specification | **Decided:** §2 cites each clause. |
| 3 | Public API | **Decided:** no new function. A `double` may be one of three atoms. `send/2` refuses more, and `dbus_address:parse/1` less. To do before 1.0.0. |
| 4 | Processes and delivery | **Decided:** an invalid message sent costs its caller an error, and no longer the connection to everyone. |
| 5 | Wire | **Decided:** the bytes of a valid message do not change. |
| 6 | The chain | **Decided:** ex_dbus needs no change to go on. Its type for a `double` result, `float()`, has to take the three atoms. |
| 7 | Failure | **Decided:** §3.4. The supervisor of `dbus` connects again, as for any lost connection. |
| 8 | Tests and docs | **Decided:** §6. `usage-rules.md` and `public-api.md` get the atoms of §3.1. |

## 6. Tests and checks

- **EUnit:** the 60 messages, kept as bytes with the verdict of libdbus, as those of GLib are.
  libdbus is not a dependency.
- **PropEr:** what `send/2` accepts is accepted back, and a message with one rule broken is
  refused in both directions. The oracles are written from the specification, and do not call
  `dbus_valid`.
- **Common Test:** each line of §2.2 is sent, then a call proves that the connection goes on.
  `dbus-send` emits a NaN and both infinities.
- `make checks`, `make tests`, and `dbus-run-session -- rebar3 ct`, whose output has to show
  that nothing was skipped.

**The fixtures come first.** With the prototype, the 69 cases of Common Test pass, but EUnit and
three properties fail, because their messages are not valid: a reply without `REPLY_SERIAL`, an
empty interface, variants nested without a limit. With valid messages, two expected reasons are
left to change.

**The numbers of descriptors in the EUnit tests of `dbus_connection` are made up.** When such a
message is refused, the connection closes them: closing 8 closed a pipe of the VM, and aborted
it. Those tests need descriptors of their own, from `with_fds/2`.

The prototype has the checks of §3.1 and §3.4. It has neither §3.3 nor the delivery of the
messages that precede an invalid one. It agrees with libdbus on 59 of the 60 messages: it
refuses at once a header whose fields are over 64 MiB, where libdbus waits. It also refuses the
reserved path and interface, which §3.4 accepts. It is not in the repository.

## 7. Effect on the former drafts

- 6.6 and 6.8 are one task, [6.6](https://github.com/jeanparpaillon/erlang-dbus/issues/121): both were about what the generators draw.
  There is no 6.8.
- [6.7](https://github.com/jeanparpaillon/erlang-dbus/issues/122) is written again for the sending side. Its paths were done in 6.19, and
  its limits on what is received are in [6.24](https://github.com/jeanparpaillon/erlang-dbus/issues/123).

## 8. Decided on review, 2026-12-19

- **An invalid message received closes the connection** (§3.4). sd-bus drops it and goes on.
- **`nan`, `infinity` and `neg_infinity`** (§3.1). They are in the API for good.
- **The names of the tests are on the page that users read** (§3.6).
- **`ALLOW_INTERACTIVE_AUTHORIZATION` is not covered in 1.0.0.** An option of
  `dbus_method_call:build/4` can come in a minor version.

## 9. Tasks

In workstream 6.

| Task | Outcome | Requires |
|---|---|---|
| [6.23](https://github.com/jeanparpaillon/erlang-dbus/issues/120) | A NaN or an infinity is received and sent, and the connection goes on (§3.1) | – |
| [6.6](https://github.com/jeanparpaillon/erlang-dbus/issues/121) | The tests are made of valid messages, and reach those without a body, and those in big-endian (§6) | – |
| [6.7](https://github.com/jeanparpaillon/erlang-dbus/issues/122) | What must not be sent is refused by `send/2`, and the connection goes on (§3.2, §3.3) | 6.6 |
| [6.24](https://github.com/jeanparpaillon/erlang-dbus/issues/123) | What must not be accepted closes the connection, after the valid messages before it are delivered (§3.4) | 6.7 |
| [6.25](https://github.com/jeanparpaillon/erlang-dbus/issues/124) | An address of an unknown transport leaves the next one to try, and authentication follows the diagram of the specification (§3.5) | – |
| [6.26](https://github.com/jeanparpaillon/erlang-dbus/issues/125) | The page is on HexDocs, with a line for each section, and CI checks it (§3.6) | 6.23, 6.7, 6.24, 6.25 |

6.23 comes first: any process of the bus can stop a connection until it is done. 6.25 is apart.
