# An Elixir service exposes readable and writable properties

**Repositories:** erlang-dbus, ex_dbus
**Feature:** [ex_dbus#4](https://github.com/jeanparpaillon/ex_dbus/issues/4)
**State:** agreed on 2026-12-19

This plan says which repository does what, and in which order. The design is
in each repository's own document (§3). It is removed once every task is
closed.

## 1. Goal

A developer declares properties in a contract and writes a getter and a setter.
Clients read and write them through `org.freedesktop.DBus.Properties`, with the
declared access and the declared type enforced, and `busctl introspect` shows them.

Out of scope: the `PropertiesChanged` signal (ex_dbus#5), and reading the
properties of another program (ex_dbus#8).

## 2. Model

1. **Repository and layer.** **Decided:** properties need a contract and are
   ex_dbus's. erlang-dbus gives the type of a received variant, which is the wire's
   and which ex_dbus needs to check a `Set`. It learns nothing of properties.
2. **Specification.** **Decided:** "org.freedesktop.DBus.Properties" and
   "Introspection Data Format". The error names are libdbus's.
3. **Public API.** **Decided:** erlang-dbus gains one export,
   `dbus_message:get_typed_args/1`, and one field with a default in
   `#dbus_message{}`. `get_body/1`, `get_args/1` and what they return do not change.
   ex_dbus's is in its document, §4.
4. **Processes and delivery.** **Decided:** no new process. Getters and setters run in
   the process of their object.
5. **Wire.** **Decided:** nothing new on the wire. Variants keep decoding to their
   bare value ([wire format](../wire-format.md), §4).
6. **The chain.** **Decided:** 7.9 is pushed on `next` before 8.13 takes it.
7. **Failure.** **Decided:** in ex_dbus's document, §3.3 to §3.5.
8. **Tests and docs.** **Decided:** erlang-dbus: EUnit and a property. ex_dbus:
   `dbus-send` and `busctl` against a served object, under `dbus-run-session`.

## 3. Per repository

### erlang-dbus

`dbus_message:get_typed_args/1`: the arguments of a message, where each variant says
its type.

- Design: [docs/serving-objects.md](../serving-objects.md), §2.8.
- Task: 7.9.

### ex_dbus

The declaration, its XML, the callbacks, and `Get`, `Set` and `GetAll` on every object.

- Design: [docs/properties.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/properties.md).
- Tasks: 8.11 to 8.14.

## 4. Order

```text
7.9 (erlang-dbus) ──────┐
8.11 ─ 8.12 ────────────┴─ 8.13 ─ 8.14
```

- 7.9 and 8.11 have no requirement. 8.11 and 8.12 do not wait for 7.9.
- 7.9 is pushed on erlang-dbus `next` before 8.13, which takes it with
  `mix deps.update dbus`.
- 7.9 adds to the public API of 1.0.0, whose list is the subject of 9.1
  ([example application](../example-application.md), §5). Whichever comes second
  adds the function to the list.

## 5. Open questions

None. Those of the plan were answered on 2026-12-19, and are recorded in §8 of
[docs/properties.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/properties.md).
One concerns erlang-dbus: the type of a received variant is read here (7.9), and
ex_dbus does not guess it from the value.
