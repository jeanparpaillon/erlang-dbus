# An Elixir server answers method calls, and returns errors

**Repositories:** erlang-dbus, ex_dbus
**Feature:** [ex_dbus#2](https://github.com/jeanparpaillon/ex_dbus/issues/2)
**State:** agreed on 2026-12-18

This plan says which repository does what, and in which order. The design is
in each repository's own document (§3). It is removed once every task is
closed.

## 1. Goal

An Elixir developer declares an interface with its methods in one module,
implements it in a server module, and lists that server under an object path
and a well-known name. Any D-Bus client then gets a reply to a call, and an
error reply to a call that fails or that nothing serves.

Out of scope: properties (ex_dbus#4), introspection (ex_dbus#3), signals (ex_dbus#5, on #49),
name flags and name loss (ex_dbus#6), `Peer` (#51), the tray-icon example (ex_dbus#7).

## 2. Model

1. **Repository and layer.** **Decided:** the contract (`DBus.Interface`),
   the server (`DBus.Server`) and the service (`DBus.Service`) are ex_dbus's.
   Routing a call to the process that exported its path, building a reply,
   requesting a name and reading a message are erlang-dbus's, and ex_dbus
   only calls them.
2. **Specification.** **Decided:** "Method Calls" governs: a reply carries
   `REPLY_SERIAL`, a method that returns nothing is still answered, a call
   flagged `NO_REPLY_EXPECTED` is not. A call with no `INTERFACE` and two
   candidate methods is answered with an error, which the section allows.
3. **Public API.** **Decided:** erlang-dbus gains one export,
   `dbus_message:get_args/1`, and changes nothing. ex_dbus gains
   `DBus.Interface`, `DBus.Server`, `DBus.Call` and `DBus.Service`; changes
   `DBus.Message`, `DBus.Bus` and `DBus.Error`; and loses `DBus.Schema`,
   `DBus.Router`, `DBus.DOM.*` and the current `DBus.Service`, with no
   compatibility layer.
4. **Processes and delivery.** **Decided:** one process per exported object,
   which exports its own path. The connection delivers each call to it, so
   the service dispatches nothing: it supervises the servers and owns the
   name. A handler blocks its own object only.
5. **Wire.** **Decided:** a contract writes signatures in D-Bus notation;
   values are erlang-dbus's terms, not converted. A server closes the file
   descriptors of a call that it refuses or whose contract takes none.
6. **The chain.** **Decided:** ex_dbus needs erlang-dbus at `f91b1dc` or
   later: routing by path (#50) and the four replies of `RequestName` (#68)
   are there. One thing is missing and comes first: task 7.7.
7. **Failure.** **Decided:** without a bus, with a name that is taken or a
   path already exported, the service does not start. A handler that raises
   yields `org.freedesktop.DBus.Error.Failed` and its object goes on
   serving. A lost connection stops the service, and its supervisor starts
   it again.
8. **Tests and docs.** **Decided:** ex_dbus gets a test harness on a session
   bus, run by CI under `dbus-run-session`, where a missing bus is a
   failure and not a skip. The *Done when* of ex_dbus#2 is four tests of it.

## 3. Per repository

### erlang-dbus

`dbus_message:get_args/1`: the arguments of a message as a list, whatever
their number. Today a serving process cannot tell two strings from one
structure of two strings without reading the `SIGNATURE` field itself.

- Design: [docs/serving-objects.md](../serving-objects.md), §2.6.
- Task: 7.7.

### ex_dbus

Everything else: the pin, the wrappers, `DBus.Message` on erlang-dbus's
builders, the test harness, the three layers and their documentation.

- Design: [docs/method-calls.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/method-calls.md).
- Tasks: 8.1 to 8.7, in a new workstream, `8 — ex_dbus: server API`.

## 4. Order

```text
7.7 (erlang-dbus) ──┐
8.1 ────────────────┴─ 8.2 ─ 8.3 ─ 8.4 ─ 8.5 ─ 8.6 ─ 8.7
```

- 7.7 and 8.1 have no requirement and can be done at the same time.
- 7.7 is pushed on erlang-dbus `next` before 8.2, which takes it with
  `mix deps.update dbus`.
- 8.1 moves the pin from `98370cc` to the head of `next`. From that commit
  until 8.6, ex_dbus `next` serves nothing: the old service is removed in
  8.1, because it cannot work on the new delivery, and the new one arrives
  in 8.6. Before 8.1 it serves calls and breaks on the first error reply.

## 5. Open questions

None. Those of the plan were answered on 2026-12-18, and are recorded in §8
of
[docs/method-calls.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/method-calls.md).
Two concern erlang-dbus:

1. `get_args/1` is erlang-dbus's: task 7.7.
2. `dbus_bus:release_name/2` does not exist, so a service that stops while
   its connection stays leaves its name owned. It is left to ex_dbus#6.
