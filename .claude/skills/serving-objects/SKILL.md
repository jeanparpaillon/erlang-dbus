---
name: serving-objects
description: Use when working on a workstream 7 task (Serving objects) in erlang-dbus - routing an incoming METHOD_CALL to the process that exported its object path, dbus_connection:export/2,3, unexport/2 and reply/3, the UnknownObject reply of the connection, subtree exports, the reply builders dbus_error:build/3 and dbus_method_return:build/3, dbus_error:unknown_object/1, unknown_interface/1 and unknown_method/1, the handle_dbus_method_call/2 callback of dbus_proxy, the arguments of a call with dbus_message:get_args/1, the types of the variants of a received message with dbus_message:get_typed_args/1, the names exported below a path with dbus_connection:children/2, dbus_export_SUITE and prop_dbus_export, the flag ALLOW_INTERACTIVE_AUTHORIZATION of a call (the option allow_interactive_authorization of dbus_method_call:build/4, dbus_method_call:allow_interactive_authorization/1, ?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED, task 7.11) - and for the tasks of #49 (signals) and #51 (Peer), which take their numbers in the same workstream.
---

# Workstream 7: Serving objects

The feature is
[#50](https://github.com/jeanparpaillon/erlang-dbus/issues/50): one method
call, one process, one reply. It is a prerequisite of ex_dbus's server side
(story ex_dbus#1, feature ex_dbus#2), and touches erlang-dbus only.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/erlang-dbus`, then
   `the-loop:draft-issue`, "Taking a task, closing it", to assign it and to
   close it (`CONTRIBUTING.md` without The Loop).
2. The design:

   | Repository | Doc | Tasks |
   |---|---|---|
   | erlang-dbus | `docs/serving-objects.md` | 7.1 to 7.6, for #50; 7.7 (§2.6), for ex_dbus#2; 7.8 (§2.7), for ex_dbus#3; 7.9 (§2.8), for ex_dbus#4; 7.10 (§2.9), for ex_dbus#6 |
   | erlang-dbus | `docs/plans/interactive-authorization.md`, and `docs/serving-objects.md` §2.10 | 7.11 (#153), for feature #152, before ex_dbus's 11.18 |
   | ex_dbus | `docs/interactive-authorization.md` | 8.25 (ex_dbus#58), 11.18 (ex_dbus#59) |

3. `CLAUDE.md`, "How a message reaches a process" and "File descriptors".

**The code wins over the design** once a task is merged: read `src/` before
relying on a section of the doc, and correct the doc where they differ.

Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/erlang-dbus --state all \
  --search "\"7.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

From `docs/serving-objects.md`, §2 and §6.

- Exports are held by the connection, per process. The calling process is the
  one exported; there is no pid argument.
- Routing reads `PATH` and nothing else, `Peer` excepted, which is told by its
  `INTERFACE`. The connection knows nothing of the interfaces, members or
  signatures of an object.
- The order is: `Peer` (#51), the exact export, the longest subtree, nobody.
- The connection answers only `Peer` (`dbus_peer`), and for a path nobody
  exported, with `UnknownObject`. Everything else on an exported path is
  answered by its process.
- No reply of either kind under `NO_REPLY_EXPECTED`.
- A method call is not published to subscribers, except on a connection started with
  `{monitor, true}`.
- A second process exporting the same entry is refused.
- The name is `export`.
- The `{error, Reason}` return of `handle_dbus_method_call/2` is removed, not
  declared.
- A call in flight when its process exits is not answered for it.
- A connection that eavesdrops is started with `{monitor, true}`: it answers no call, and nothing
  is exported on it (`docs/conformance.md` §2.7).
- `Introspect` on a path above an exported object is ex_dbus's, through a
  subtree export. erlang-dbus answers none of these nodes. It lists the names
  exported below a path, with `children/2` (7.8), and nothing of what is
  served there.
- A variant decodes to its bare value, in `get_body/1`, `get_args/1` and
  `dbus_rpc:call/2,3`. `get_typed_args/1` (7.9) is how to ask for its type.

## Rules that are easy to break

- **A caller never sets `SIGNATURE` or `UNIX_FDS`.** `marshal_message/1`
  writes both. A builder that sets one builds a message that does not
  marshal.
- **A body is a list of arguments** on the way out, even for one argument.
  It is on the way in that a one-argument body decodes to the bare value.
- **Every outgoing message takes a serial from the connection's state**, the
  connection's own `UnknownObject` included. A dispatch function that drops
  the state reuses a serial.
- **A call nobody takes delivery of still carries descriptors.** They are
  closed with `discard_fds/2`, as for every undelivered message.
- **A subtree matches on whole elements.** `/a/b` does not contain `/a/bc`.
- **The oracle of `prop_dbus_export` is written from the doc**, not by
  calling the routing function, as the oracles of `dbus_marshaller_gen` are
  written from the specification.
- **Non-delivery is never asserted by waiting.** The suites send the message
  that must not arrive before one that must, and look at what arrives first
  (`dbus_bus_SUITE`'s moduledoc).
- **The error names are not in the specification.** They come from the
  reference implementation's `dbus-protocol.h`; do not cite a section for
  them.
- **ex_dbus is not touched by this workstream.** Its own are workstreams 8
  and 11. It takes erlang-dbus from Hex, so what is done here reaches it once
  a version is published, by the maintainer.
- **7.11 sets a flag and changes nothing else.** The connection neither reads
  nor sets `ALLOW_INTERACTIVE_AUTHORIZATION`, and nothing sets it by default.
  `busctl call` does set it by default: a test with `busctl` gives both values.
- **7.11 makes the version 1.1.0**, in every place `make check-version` reads:
  an option that `build/4` does not know is ignored, so ex_dbus asks for
  `"~> 1.1"` and must not get 1.0.0.

## Order and checks

The tasks of #50 are 7.1 to 7.6, 7.7 is what ex_dbus#2 needs here, 7.8 what
ex_dbus#3 needs, 7.9 what ex_dbus#4 needs, 7.10 what
ex_dbus#6 needs, 7.11 what ex_dbus's 11.18 needs, and those of #49 and #51 take the numbers after them: the next one is asked of the tracker
(`CONTRIBUTING.md`, "How a task is numbered").

Before a task is done:

```sh
make checks
CI=1 dbus-run-session -- make tests
```

The suites skip without a session bus. With `CI` set, a skip is a failure.

## When the workstream is done

- `docs/serving-objects.md` stays, as the design: it says what the code
  does, and is corrected with the code.
- The row of workstream 7 stays in the table of `CONTRIBUTING.md`: its
  numbers are used.
- `docs/plans/interactive-authorization.md` is removed once 7.11, 8.25 and
  11.18 are closed, `docs/serving-objects.md` §2.10 and ex_dbus's doc saying
  what lasts.
- This skill is removed once #49, #50, #51, 7.7, 7.8 and 7.11 are closed. Until then, the
  rules above serve the tasks of #49 and #51.
