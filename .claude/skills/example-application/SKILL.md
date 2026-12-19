---
name: example-application
description: Use when working on a workstream 9 task (Example application) in erlang-dbus, for feature #81 - the project in examples/checksum (checksum_service, checksum_client, checksum_SUITE, its _checkouts link and its run in CI), the list of the public API of 1.0.0 (docs/public-api.md) and the xref case that checks it, a dbus_proxy that stops with its connection and its optional handle_info/2 callback, dbus_rpc calls that time out or whose reply carries descriptors, dbus_rpc:call_message/2,3, the types of dbus:get_conn/1 and get_proxy/1.
---

# Workstream 9: Example application

A service and its client, written as a user would, that show the whole public
API on a real bus. Writing them also settles what the API lacks before 1.0.0
freezes it. It touches erlang-dbus only.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/erlang-dbus`, or
   `docs/issues/9_<n>.md` before it is filed; then the `draft-issue` skill, §5,
   to assign it and to close it.
2. The design:

   | Repository | Doc | Tasks |
   |---|---|---|
   | erlang-dbus | `docs/example-application.md` | 9.1 to 9.7, for [#81](https://github.com/jeanparpaillon/erlang-dbus/issues/81) |

3. `CLAUDE.md`, "How a message reaches a process" and "File descriptors".

**The code wins over the design** once a task is merged: correct the doc where
they differ. Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/erlang-dbus --state all \
  --search "\"9.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

From `docs/example-application.md`.

- The subject is a checksum service that reads a file descriptor. Its interface
  is in §2.
- One project, two OTP applications. `dbus` is a dependency, found through
  `_checkouts`.
- The library is fixed first (9.2, 9.3): the example holds no workaround for
  either.
- A connection that is lost is not repaired: the proxy stops, and its
  supervisor starts it again.
- `dbus_rpc:call/2,3` keeps its result. Descriptors are returned by
  `call_message/2,3`.
- The list of §5 is the promise of 1.0.0. `dbus_bus` gets no new function.
- Out of scope: the guide (#85), the package from Hex (#82), introspection and
  properties (ex_dbus).

## Rules that are easy to break

- **A proxy that stops with its connection races its supervisor.** The bus proxy
  that `dbus` starts must not stop by itself (9.2).
- **A reply with no entry in `callers` is published** to every subscriber. An
  abandoned call keeps a mark until its reply comes (9.3).
- **A port is closed before its descriptor**, and by the same process: the number
  may already be another file's.
- **`after` does not run in a process killed by an exit signal.** The reader of a
  job is not linked to the service; it monitors it.
- **The service never blocks.** Reading is the reader's, and a call that must wait
  is kept and answered with `reply/3`.
- **No call in a callback of a proxy.** The functions of the client run in the
  process of their caller. `init/2` may call, as `dbus_bus` does.
- **A signal callback checks the interface and the member.**
- **The suite of the example fails without a bus**; those of the library skip.
- **`busctl` refuses descriptor 0**: `Submit h 3 3< file`.
- **A match rule is a list**, not a map.
- **`_checkouts/dbus` leads back to the repository.** A glob that follows it does
  not end: name `apps` and `test`.

## Order and checks

9.1, 9.2 and 9.3 are independent. 9.4 once 9.2 is merged, 9.5 once 9.3 and 9.4
are, 9.6 once 9.1 and 9.5 are, then 9.7.

Before a task is done: `make checks`, `make tests` and
`dbus-run-session -- rebar3 ct`, whose output has to show that no suite was
skipped. From 9.4 on, also `dbus-run-session -- rebar3 ct` in
`examples/checksum`.

While writing 9.4 and 9.5, note what is awkward: it is the input of 9.7.

## When the workstream is done

- `docs/example-application.md` stays, in the present tense, without its list of
  tasks. `docs/public-api.md` stays, and is kept with the code.
- This skill is removed once no task of the workstream is open.
