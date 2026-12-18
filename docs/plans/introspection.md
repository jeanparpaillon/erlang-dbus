# An Elixir service is introspected, from `/` down to each object

**Repositories:** erlang-dbus, ex_dbus
**Feature:** [ex_dbus#3](https://github.com/jeanparpaillon/ex_dbus/issues/3)
**State:** agreed on 2026-12-18

This plan says which repository does what, and in which order. The design is
in each repository's own document (§3). It is removed once every task is
closed.

## 1. Goal

`busctl introspect`, D-Feet or a binding that introspects before it calls sees
the interfaces of every object an Elixir service exports, generated from their
contracts, and finds the objects by walking down from `/`.

Out of scope: properties (ex_dbus#4) and signals (ex_dbus#5) in the XML, which
come with their declarations; `ObjectManager`; a contract read from XML.

## 2. Model

1. **Repository and layer.** **Decided:** `Introspectable` is ex_dbus's, the
   paths above an object included. erlang-dbus says which paths are exported,
   and knows nothing of what is served there.
2. **Specification.** **Decided:** "org.freedesktop.DBus.Introspectable" and
   "Introspection Data Format". The root node has no name, and a child is one
   path element with no content.
3. **Public API.** **Decided:** erlang-dbus gains one export,
   `dbus_connection:children/2`, and changes nothing. ex_dbus's is in its
   document, §4.
4. **Processes and delivery.** **Decided:** an object answers for
   itself, and one process per connection answers above them, from the subtree
   at `/`.
5. **Wire.** **Decided:** one string; nothing new.
6. **The chain.** **Decided:** 7.8 is pushed on `next` before 8.9 takes it.
7. **Failure.** **Decided:** the list of children is read at each call, so a
   process that exits leaves it at once. A connection that serves nothing
   answers as it does today.
8. **Tests and docs.** **Decided:** erlang-dbus: EUnit, a property against an
   oracle, and one Common Test case. ex_dbus: the XML parsed and compared with
   the contract, and `busctl`, under `dbus-run-session`.

## 3. Per repository

### erlang-dbus

`dbus_connection:children/2`: the names of the elements directly below a path
that lead to an exported one.

- Design: [docs/serving-objects.md](../serving-objects.md), §2.7.
- Task: 7.8.

### ex_dbus

The XML, the answer of each object, and the process that answers above them.

- Design: [docs/introspection.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/introspection.md).
- Tasks: 8.8 to 8.10.

## 4. Order

```text
7.8 (erlang-dbus) ──┐
8.8 ────────────────┴─ 8.9 ─ 8.10
```

- 7.8 and 8.8 have no requirement and can be done at the same time.
- 7.8 is pushed on erlang-dbus `next` before 8.9, which takes it with
  `mix deps.update dbus`.
- 7.8 changes `src/dbus_connection.erl`, as 6.17 (#91) may: they are not done
  in one checkout at the same time.

## 5. Open questions

None. Those of the plan were answered on 2026-12-18, and are recorded in §8 of
[docs/introspection.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/introspection.md).
One concerns erlang-dbus:

1. The connection could answer `Introspect` above the exported paths by itself,
   as GDBus and libdbus do. It does not: the connection answers `Peer` because
   it is about the connection, and `Introspectable` describes objects, of which
   erlang-dbus knows nothing.
