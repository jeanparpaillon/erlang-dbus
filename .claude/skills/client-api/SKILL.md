---
name: client-api
description: Use when working on a workstream 11 task (ex_dbus client API) in ex_dbus - calling a remote object through its contract with DBus.RemoteObject (new/4, call/4, get/3, set/4, get_all/2, bus/1), receiving its signals and the changes of its properties (subscribe/3, watch/2, unsubscribe/2, DBus.Signals, the messages dbus_signal and dbus_properties), the functions that use DBus.Interface generates for the methods and properties of a contract (say_hello/2, greeting/1, set_greeting/2) and the rule that names them, the reasons of a failed call (DBus.Error, :timeout, connection_down, bad_reply, unknown_method, unknown_property, invalid_destination, unix_fd, bad_fd_index), the file descriptors that a method takes or returns and who closes them (the type h, DBus.Descriptors, :dbus_fd.dup/1), on the side of the server too, DBus.RPC.call_message/2,3, the contract of the bus DBus.Interfaces.Bus - and for the tasks of features ex_dbus#8, ex_dbus#9 and ex_dbus#41.
---

# Workstream 11: ex_dbus: client API

The client side of ex_dbus: the contract that a server implements is also what
a client calls it with. It is the last milestone of the story
[ex_dbus#1](https://github.com/jeanparpaillon/ex_dbus/issues/1). Its features
are [ex_dbus#8](https://github.com/jeanparpaillon/ex_dbus/issues/8), calls and
properties, [ex_dbus#9](https://github.com/jeanparpaillon/ex_dbus/issues/9),
signals, and [ex_dbus#41](https://github.com/jeanparpaillon/ex_dbus/issues/41),
file descriptors.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/ex_dbus`, then the
   `draft-issue` skill, §5, to assign it and to close it. The code is in
   `../ex_dbus`, on branch `next`.
2. The design:

   | Repository | Doc | Tasks |
   |---|---|---|
   | ex_dbus | `docs/client.md` | 11.1 to 11.5, for ex_dbus#8 |
   | ex_dbus | `docs/file-descriptors.md` | 11.6 to 11.8, for ex_dbus#41 |
   | ex_dbus | `docs/receiving-signals.md` | 11.11 to 11.13, for ex_dbus#9 |
   | ex_dbus | `docs/client.md` §2, and the task itself | 11.9 and 11.10, a bare string and a list in a variant |
   | ex_dbus | `docs/api-design.md` | the whole story, and its decisions |

3. erlang-dbus's `CLAUDE.md`, "How a message reaches a process", and
   `src/dbus_rpc.erl`.
4. In ex_dbus, `lib/dbus/interface.ex` for the contract, and
   `test/support/bus_case.ex` for the test harness.

**The code wins over the design** once a task is merged: read `lib/` before
relying on a section of a doc, and correct the doc where they differ.

Whether a task is open or done is asked of `gh`, never read here.

## Decided, not to reopen

From `docs/client.md` (§3, §8) and `docs/receiving-signals.md` (§3, §8).

- `DBus.RemoteObject` is a struct, and no process. The connection is looked up
  at each call. `DBus.Proxy` is another thing, and stays.
- The functions are generated in the module of the contract, and not in one
  beside it.
- The generic form comes first, and the generated functions stand on it.
- A getter has the bare name, and a setter `set_`. No `get_`: NetworkManager has
  `Devices` and `GetDevices`.
- When a method and a property want one function, the method has it, and the
  contract compiles.
- The timeout is a field of the remote object, and no option of a function.
- A timeout and a lost connection are not given the name of a D-Bus error.
- `get_all/2` leaves out what the contract does not declare.
- No cache of the properties.
- The value of an `h` is the descriptor, never its index, for a handler too.
- A handler closes no descriptor: the library closes those that it was given and
  those that it returned. A client closes those that it receives.
- `DBus.Bus` stays the way to ask for a name or to add a match rule.
- One process per connection, `DBus.Signals`, holds the match rules and passes each
  signal to whom it is for. It runs no code of the application. A signal may so be
  received after the reply of the call that caused it.
- A subscription ends with its connection, and the subscriber is told with `:DOWN`.
  Nothing subscribes again for it.
- The application is not told that a service came or went: `NameOwnerChanged` of
  `DBus.Interfaces.Bus` is a signal as the others.
- No function is generated for a signal.

## Rules that are easy to break

- **The call is made in the process that calls**: the reply goes there. Never
  inside a proxy or a service.
- **A name that is not valid closes the connection**: destination, interface or
  member. All that the application serves goes with it. Check before sending.
- **The type of a property is read with `DBus.Message.typed_args/1`**: the value
  of `args/1` has lost it.
- **A bare value in a variant has a type chosen from the value**: a string is
  `s`, and an integer the first type that fits. Another one, bytes included, is
  stated with `dbus_variant`. So is that of a list or a map, which is refused
  without it: a caller gets `{:marshal, _}`, and the client of a handler `Failed`.
- **An `h` that the walk of `DBus.Descriptors` misses is sent as an index**, and
  may stand for another file. A shape that the marshaller learns to take is
  added there.
- **A descriptor is closed once.** Its number is soon that of another file.
- **The descriptors of a reply belong to who receives it**: `call_message/3`
  closes none of them.
- **`DBus.get_conn/1` returns `nil` without a connection**, and `dbus_rpc` then
  answers `{:connection_down, :noproc}`.
- **Any program can send any signal to a connection**, without a match rule. Only the
  sender, which the bus writes, tells the one of the service: it is compared with the
  owner of the name, which `DBus.Signals` follows.
- **The bus counts match rules, and so does `DBus.Signals`**: one for the same signal of
  the same object, removed with its last subscription.
- **Non-delivery is never shown by waiting.** A test sends what must not arrive
  before something that must, and looks at what arrives first.
- **Nothing is pushed to ex_dbus's `main`**, and the pull request from `next`
  is the user's to open.

## Order and checks

11.1 to 11.5, one after the other. 11.5 also waits for 8.24, which edits the same
documents. 11.11 to 11.13 in their order, after 6.22 of erlang-dbus.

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
read the output for excluded tests.

The commit says `Part of #NN`, and the issue is closed by hand once it is pushed
(`draft-issue`, §5).

## When the workstream is done

- `docs/client.md`, `docs/file-descriptors.md` and `docs/receiving-signals.md` stay in
  ex_dbus, as the design, corrected with the code.
- The row of workstream 11 stays in the `draft-issue` skill: its numbers are used.
- This skill is removed once ex_dbus#8, ex_dbus#9 and ex_dbus#41 are closed.
