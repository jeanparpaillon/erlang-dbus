---
name: server-api
description: Use when working on a workstream 8 task (ex_dbus server API) in ex_dbus - declaring an interface with DBus.Interface (method, arg, property and its emits_changed policy), serving an object with DBus.Server (handle_method/4, DBus.Call, DBus.Server.Dispatch, DBus.Server.Testing, deferred replies with reply/2 and reply_error/3), publishing objects under a name with DBus.Service (object, start order, name request, when_taken, notify, NameAcquired and NameLost, a service without a name), DBus.Error, introspection (DBus.Introspection, DBus.Interface.to_xml/1, annotation, DBus.Interfaces.Introspectable and Peer, DBus.Tree, busctl introspect and busctl tree), properties (handle_get/3, handle_set/4, Get, Set and GetAll, DBus.Interfaces.Properties, the EmitsChangedSignal annotation, UnknownProperty, PropertyReadOnly, DBus.Message.typed_args/1), the wrappers DBus, DBus.Connection, DBus.Bus and DBus.Message over erlang-dbus, the DBus.BusCase test harness, moving the erlang-dbus pin in mix.lock - and for the tasks of features ex_dbus#2 to ex_dbus#7, which take their numbers in the same workstream.
---

# Workstream 8: ex_dbus: server API

The server side of ex_dbus: an interface declared once, implemented in a
server process, published under a path and a name. It is the story
[ex_dbus#1](https://github.com/jeanparpaillon/ex_dbus/issues/1). Its features
ex_dbus#2 to ex_dbus#7 take their tasks here; the first one is
[ex_dbus#2](https://github.com/jeanparpaillon/ex_dbus/issues/2), method calls
and errors.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/ex_dbus`, then the
   `draft-issue` skill, §5, to assign it and to close it. The code is in
   `../ex_dbus`, on branch `next`.
2. The design:

   | Repository | Doc | Tasks |
   |---|---|---|
   | ex_dbus | `docs/method-calls.md` | 8.1 to 8.7, for ex_dbus#2 |
   | ex_dbus | `docs/introspection.md` | 8.8 to 8.10, for ex_dbus#3 |
   | ex_dbus | `docs/properties.md` | 8.11 to 8.14, for ex_dbus#4 |
   | ex_dbus | `docs/signals.md` | 8.15 to 8.18, for ex_dbus#5 |
   | ex_dbus | `docs/names.md` | 8.19 to 8.22, for ex_dbus#6 |
   | ex_dbus | `docs/api-design.md` | the whole story, and its decisions |
   | erlang-dbus | `docs/serving-objects.md` | 7.7, which 8.2 needs; 7.8 (§2.7), which 8.9 needs; 7.9 (§2.8), which 8.13 needs; 7.10 (§2.9), which 8.19 needs |
   | erlang-dbus | `docs/wire-format.md` | 6.19 (§3.5), which 8.16 needs |

3. erlang-dbus's `CLAUDE.md`, "How a message reaches a process" and "File
   descriptors".

**The code wins over the design** once a task is merged: read `lib/` before
relying on a section of a doc, and correct the doc where they differ.

Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/ex_dbus --state all \
  --search "\"8.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

From `docs/api-design.md` ("Decisions"), `docs/method-calls.md` (§7, §8),
`docs/introspection.md` (§7, §8), `docs/properties.md` (§7, §8),
`docs/signals.md` (§7, §8) and `docs/names.md` (§7, §8).

- One process per exported object. It exports its own path, and the
  connection delivers each call to it. The service dispatches nothing: it
  supervises the servers and owns the name.
- Objects are exported first, the name is requested last.
- The base callback is the generic `handle_method/4`. Generated callbacks
  come later, as macros on top of it.
- No compatibility layer: `DBus.Schema`, `DBus.Router`, `DBus.DOM.*` and the
  old `DBus.Service` are removed. The tray-icon example stays uncompiled
  until ex_dbus#7.
- `DBus.Message` wraps erlang-dbus's builders. A protocol mechanism that is
  missing is added to erlang-dbus first.
- The arguments of a message as a list are `dbus_message:get_args/1`, in
  erlang-dbus.
- A handler that raises keeps its object alive, with the state it had before
  the call. The caller gets `Failed` and a fixed text.
- A call with no `INTERFACE` is handled when exactly one declared interface
  has the member, and gets `UnknownMethod` otherwise.
- `when_taken:` says what a service does while another program has its name, at its
  start and later: `:stop` is `do_not_queue`, and `:wait` the queue of the bus.
- The application is told by a message to the process of `notify:`, and not by a
  callback of the service.
- A service that lost its name stops with `{:shutdown, _}` and is not started again:
  it is `:transient`. A lost connection stops it with `{:connection_down, reason}`,
  without `:shutdown`, and its supervisor starts it again.
- A service releases its name before it stops its objects.
- A bus that takes time to come back is not waited for in ex_dbus:
  jeanparpaillon/erlang-dbus#105.
- A deferred call that is never answered, or answered twice, is not tracked.
- An object answers `Introspect` in its own process. The paths above the
  objects are answered by one process per connection, `DBus.Tree`, which
  `DBus.start_link/2` starts: not by a service, two of which may share a
  connection, and not by erlang-dbus. It holds the subtree at `/`.
- The children of a path are asked of the connection at each call. ex_dbus
  keeps no list of them.
- A server that declares a contract named like a standard interface the library
  answers does not start.
- The introspection XML says what a contract can declare. ex_dbus#4 adds the
  properties and ex_dbus#5 the signals, each with its macro.
- The value of a `Set` is checked against the declared type exactly. Its type is
  read with `dbus_message:get_typed_args/1`, in erlang-dbus, and never guessed
  from the value.
- `GetAll` gives what `Get` would answer and leaves the rest out: a getter that
  fails does not fail it.
- A getter and a setter answer at once: there is no `{:noreply, state}`.
- A server that lacks a callback its contracts need does not start.
- A property type with an `h` does not compile.
- `DBus.Server.emit/3,4` and `properties_changed/2` return `{:error, reason}` for
  what does not fit the contract, and do not raise. They send at once, from a
  callback of the server only.
- `properties_changed/2` takes the new values, and does not run the getter. After a
  `Set`, the library announces what the getter gives, before the reply. A getter
  that fails then fails the `Set`.
- A string that is not UTF-8, and an object path that is none, are refused on
  sending by erlang-dbus, and not checked in ex_dbus.

## Rules that are easy to break

- **No application code in the service process.** It is shared by every
  object of the service.
- **Every reply goes through `DBus.Connection.reply/3`**, which sends nothing
  for a call flagged `NO_REPLY_EXPECTED`. `DBus.Connection.send/2` does not
  look at the flag.
- **A message built by hand can close the connection.** `dbus-daemon`
  disconnects a peer that sends an `ERROR` without `REPLY_SERIAL`, and the
  objects and the name go with the connection. Build through
  `DBus.Message`.
- **Arguments are read with `DBus.Message.args/1`**, never `body/1`: two
  strings and one structure of two strings have the same body.
- **A header field of a built message is a `dbus_variant` record**, and that
  of a received one is the bare value. Test on messages that were marshalled
  and read back.
- **The descriptors of a call belong to the server that received it.** It
  closes those that no handler is given.
- **`DBus.get_conn/1` returns a pid of the present connection.** It is not
  kept across a restart: the service and the servers stop with the
  connection, and look it up again when they start.
- **Non-delivery is never shown by waiting.** A test sends what must not be
  answered before something that must, and looks at what arrives first.
- **`DBus.Tree` cannot call `DBus.get_conn/1`** when it starts: that calls the
  supervisor that is starting it. It is given the registered name of the
  connection.
- **`call.interface` of a getter or a setter is the interface of the property**,
  not `org.freedesktop.DBus.Properties`.
- **`DBus.Tree` answers through `DBus.Server.Dispatch`.** A standard interface is
  added there, and gets no rule of its own in `DBus.Tree`.
- **Any program can send a `NameLost`.** Only its sender, which the bus writes, tells
  it from that of the bus.
- **A process that subscribes to a connection gets the descriptors of its signals**,
  and closes them.
- **Every value written in the XML is escaped.** Names are not checked, and may
  hold anything, but for that of a signal and of its interface: the bus closes the
  connection that sends a wrong one.
- **Nothing is pushed to ex_dbus's `main`**, and the pull request from `next`
  is the user's to open.

## Order and checks

7.7 (erlang-dbus) and 8.1 first, in any order, then 8.2 to 8.7 one after the
other. 8.2 needs 7.7 pushed on erlang-dbus `master`, and takes it with
`mix deps.update dbus`. From 8.1 to 8.6, ex_dbus `next` serves no object.

7.8 (erlang-dbus) and 8.8 in any order, then 8.9 and 8.10. 8.9 needs 7.8 pushed
on erlang-dbus `master`, and takes it the same way.

8.11, then 8.12, 8.13 and 8.14. 8.13 needs 7.9 pushed on erlang-dbus `master`, and
takes it the same way; 8.11 and 8.12 do not wait for it.

8.15, then 8.16, 8.17 and 8.18. 8.16 needs 6.19 pushed on erlang-dbus `master`, and
takes it the same way; 8.15 does not wait for it.

8.19 to 8.22 one after the other. 8.19 needs 7.10 pushed on erlang-dbus `master`, and
takes it the same way.

Before a task is done, in ex_dbus:

```sh
mix compile --warnings-as-errors
mix format --check-formatted
dbus-run-session -- mix test
mix credo --strict
mix dialyzer
mix docs --warnings-as-errors
```

Without a session bus, the tests tagged `:bus` are excluded with a warning:
read the output for excluded tests. With `CI` set, the run fails instead.

The commit says `Part of #NN`, and the issue is
closed by hand once it is pushed (`draft-issue`, §5).

## When the workstream is done

- `docs/method-calls.md`, `docs/introspection.md`, `docs/properties.md`,
  `docs/signals.md`, `docs/names.md` and `docs/api-design.md` stay in ex_dbus, as the
  design, corrected with the code.
- The row of workstream 8 stays in the `draft-issue` skill: its numbers are
  used.
- This skill is removed once ex_dbus#2 to ex_dbus#7 are closed.
