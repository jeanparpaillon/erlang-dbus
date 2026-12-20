# Conformance: what the library refuses, and how what it covers is written down

**Feature:** [#83](https://github.com/jeanparpaillon/erlang-dbus/issues/83),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only

This is the design of how an invalid message is refused, when it is sent and when it is
received, and of the page that says what is covered: [specification.md](specification.md).
[wire-format.md](wire-format.md) is the design of how valid messages are decoded.

## 1. Goal

- A developer reads on one page what is covered, what is not, and why.
- `send/2` refuses what the specification forbids to send. The bus answers it by closing the
  connection, with the names and the exports of every process that uses it.
- What must not be accepted is not delivered.

Out of scope, and listed as such on the page: what only a message bus implements, and
`Introspectable`, `Properties`, `ObjectManager` and the introspection format, which are
ex_dbus's. The failures of authentication are in [failure-paths.md](failure-paths.md), except for
§2.5.

## 2. Design

### 2.1 Doubles

A `double` is decoded to a float, or to one of the atoms `nan`, `infinity` and
`neg_infinity`, which Erlang has no float for. They are valid ("Basic types": IEEE 754), so that
to refuse one would let any process of the bus close the connection. The encoder takes the same
atoms where the type is stated. A bare atom in a variant is a string. The payload of a NaN is not
kept.

### 2.2 One set of checks, for both directions

An internal module, `dbus_valid`, has one predicate per rule: string, object path,
signature, interface, member, bus name, error name.

The header is checked by one function for both directions, from a table of the known fields:
type, predicate, and the message types that require it.

### 2.3 Sending

`marshal_message/1` refuses what the specification forbids to send: an invalid string, path,
signature or name, a header field missing, given twice or of the wrong type, the path and the
interface `org.freedesktop.DBus.Local`, containers nested deeper than 64, an array over 64 MiB, a
message over 128 MiB, the type 0. `send/2` returns `{error, {marshal, Reason}}`, and writes
nothing.

### 2.4 Receiving

**An invalid message closes the connection.**

- The specification asks for it: a violation "should result in immediately dropping the
  connection".
- GLib does it. sd-bus drops the message and goes on.
- After a violation, nothing says that the rest of the stream can be trusted.

The valid messages that came before it, in the same read, are delivered first.
`unmarshal_data/2` returns them with the rest, and the connection decodes again until it is told
`more` or an error.

**Everything is checked**, since the cost is small. The bus refuses an invalid message before it
reaches a client, so this matters mostly on a connection without a bus. The time to decode one
message, the best of 30 runs, with the prototype of these checks:

| Message | Without them | With them |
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

### 2.5 Addresses and authentication

- A key that is not known is kept as a binary, and makes its own address unusable, not the
  list. The connection goes to the next one: the format "supports new kinds of transport".
- `dbus_auth_client_mech` follows the diagram of "Client states". An unknown command is answered
  with `ERROR`, and the client goes on waiting for the same thing. After `NEGOTIATE_UNIX_FD`, any
  answer but `AGREE_UNIX_FD` and `ERROR` disconnects.

### 2.6 The page

[`docs/specification.md`](specification.md), a page of HexDocs that the README links to.

- At its top: this is a client library, and what only a bus implements is not covered, on
  purpose.
- Then a table per chapter, with a line for each section of the specification: *covered*,
  *partly*, with what is missing, *not covered* or *out of scope*.
- The last column names the tests that prove a covered line. It is on the same page: two lists
  would drift apart.
- Its links to the specification are absolute, and lead to the published one: the copy of this
  repository is not on HexDocs. The anchors are the same for version 0.43. Some are numbers, as
  `id-1.4.3`, that another version may give to another section.

`tools/check-specification.sh`, run by CI as `make specification`, fails when a section of
`docs/specifications.html` has no line, when a line is for none, and when a covered line names no
test, or one that none of the three kinds of test runs. It does not prove that the test is the
right one: that is for the review.

A gap that is found is written on the page, and filed.

### 2.7 Watching a bus

**This library may be used to watch a bus, on a connection that is started for it.** Decided on
2026-12-20, where [serving-objects.md](serving-objects.md) had left it for the day a tool needs
it.

A connection answers by itself a call to a path that nobody exported, and one to `Peer`, and it
does not look at whom a call is for. That is right as long as the bus gives it only what is for
it. With a match rule that has `eavesdrop`, or after `BecomeMonitor`, it is given the calls of the
others. Tried on a session bus:

- the caller gets a second reply, from the connection that listens. Which of the two comes first
  is not decided, and the first is the answer for `dbus_rpc`;
- the bus closes a monitor at the first call it answers: "Monitoring connection :1.2 is not
  allowed to send messages; closing it".

With the option `{monitor, true}` of `dbus_connection:start_link/2`, which `dbus:start_link/2`
takes too, a method call goes where a signal goes: to every subscriber. The connection answers
none and routes none, and `export/2,3` is `{error, monitor}`.

- **An option, and not the names of the connection.** `DESTINATION` says whose a call is, and a
  connection could follow its names in `NameAcquired` and `NameLost`. A monitor has none left,
  the calls that it sees still have to reach a process, and a call without `DESTINATION` would
  still be answered.
- **Every call, one for the connection itself too.** Nothing tells them apart without the names.
  A connection that watches does not serve: an application that does both has two.
- **Nothing is asked of the bus.** The rule, or the call to `BecomeMonitor`, is the application's
  to send. Nothing here sends by itself afterwards, `dbus_bus` included.
- **Without the option, nothing changes.** `dbus_match` does not refuse `eavesdrop`: with signals
  nothing is answered, and a rule given as a binary is not read. The documentation says which
  connection such a rule is for.
- **A process that is given a call there can still answer it**, with `reply/3`. That is its
  mistake, as answering a signal would be.

### 2.8 A reply that answers no call

**It is dropped**, and its descriptors are closed. Until 2026-12-20 it was published, as a signal
is.

A bus may deliver such a reply, whoever sends it: the default `session.conf` of dbus-daemon lets
any client send any, and its `system.conf` only those that were requested. Its sender chooses its
serial and its `REPLY_SERIAL`. A process waits for the answer to a call by its serial, in `dbus_rpc` and after
`send/2` alike. One that had also subscribed, as each `dbus_proxy` does, took a published reply
for the answer to a call that it made later: any client of the bus could answer in place of
another, the bus itself included.

- **Nothing is marked instead.** In another shape, or with another serial, the reply would be told
  apart by `dbus_rpc`. The callbacks of `dbus_proxy` are given the message alone, with a
  `REPLY_SERIAL` that may be that of a call they make before they handle it.
- **Nobody needs it.** It answers a call that asked for no reply, or none.
- **A connection that watches a bus (§2.7) publishes it**: it is the reply to a call of another
  client. There, one that comes from the peer that was called, with the serial of that call, is
  still taken for its reply, so that such a connection makes its calls before it listens.

### 2.9 Who answers a call

**A call to a unique name, or to the bus, is answered by the one it was made to, or by the bus.**
A reply to it from another client answers no call (§2.8), and the call goes on waiting: if it
ended there, any client could make it fail. Until 2026-12-20, `REPLY_SERIAL` alone was compared,
and a third client of a session bus that gave the right number was taken for the one that was
called.

The bus writes `SENDER`, always a unique name or its own, and no client can write another.

- **The bus may answer any call**: it does for a name that nobody has, and for a peer that ends.
- **A reply without `SENDER` is taken.** There is none without a bus. With one, it is
  xdg-dbus-proxy, between the bus and a sandbox, that refuses a call by itself. A client cannot
  send such a reply, since the bus adds the field.
- **A call to a well-known name is not protected.** The owner would have to be asked of the bus for
  each call, or followed for each name, and it may change while the call waits. The documentation
  of `dbus_rpc` says so, and what to do: call the owner by its unique name.
- **This is more than the others do.** libdbus, GLib and sd-bus match a reply by its serial, and
  do not compare `SENDER` (read in their source, 2026-12-20).

## 3. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | erlang-dbus: the wire format, and one loop of the connection. §2.5 is in the address and authentication layers. |
| 2 | Specification | [The page](specification.md) goes through its sections. |
| 3 | Public API | No function of its own. A `double` may be one of three atoms. |
| 4 | Processes and delivery | An invalid message sent costs its caller an error, and not the connection to everyone. |
| 5 | Wire | The bytes of a valid message do not depend on the checks. |
| 6 | The chain | The type of ex_dbus for a `double` has the three atoms. |
| 7 | Failure | §2.4. The connection is made again as any lost connection is. |
| 8 | Tests and docs | §4. `usage-rules.md` has the atoms of §2.1. |

## 4. Tests and checks

- **EUnit:** messages made by hand to break one rule each, kept as bytes with the verdict of
  libdbus, the reference implementation, as those of GLib are. libdbus is not a dependency.
- **PropEr:** what `send/2` accepts is accepted back, and a message with one rule broken is
  refused in both directions. The oracles are written from the specification, and do not call
  `dbus_valid`.
- **Common Test:** what must not be sent is given to `send/2`, then a call proves that the
  connection goes on. `dbus-send` emits a NaN and both infinities. `dbus_monitor_SUITE` has a
  connection listen to the calls between two others, with a rule and then as a monitor.
- `make checks`, `make tests`, and `CI=1 dbus-run-session -- rebar3 ct`, where a skip is a failure.

**The descriptors in the EUnit tests of `dbus_connection` are real ones**, from `with_fds/2`. The
connection closes those of a message it refuses: with a number that was made up, it would close a
pipe of the VM, and abort it.
