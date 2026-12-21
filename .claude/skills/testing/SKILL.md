---
name: testing
description: Use when working on a workstream 6 task (Testing) in erlang-dbus - the fixes of the wire format in dbus_marshaller (6.13 to 6.18, feature #80), when unmarshal_data/1,2 answers more or an error, framing a message from its fixed header, structs, arrays of dicts (aa{sv}), integer ranges, the type inferred for a bare value in a variant (6.20 for a bare string, 6.21 for a list), marshal_signature/1 and forbidden signatures, a message of an unknown type in dbus_connection, the BUG-n workarounds, ?SLACK and the generators and oracles of dbus_marshaller_gen, prop_dbus_marshaller, prop_dbus_marshaller_wire, dbus_wire_SUITE - and for the conformance to the specification, feature #83 (6.6, 6.7 and 6.23 to 6.26): NaN and infinity in a double, invalid names, paths, strings, signatures, header fields, sizes and nesting refused by send/2 or closing the connection on reception, dbus_valid, an unknown transport in an address list, the client states of dbus_auth_client_mech, dbus_auth_SUITE, the page docs/specification.md and make specification - and for the failure paths and the coverage, feature #84 (6.27 to 6.31): a server that refuses, stalls or closes during authentication, the next mechanism, the next address, connect_failed, ct.coverdata, a skip refused in CI, dbus_cth_no_skip, tools/coverage.escript and make coverage-check - and for what the janitoring audit found, feature #131 (6.32 to 6.36): an array whose items go past its length, array_overrun, guards and clauses that nothing reaches, too_many_fds in dbus_transport, a request that a proxy does not know, unknown_request, the sending tests of dbus_connection, the text of a header checked twice - and for the gaps that docs/specification.md lists (6.37 to 6.40): a message sent in another byte order than its header says, a connection that eavesdrops or monitors and answers the calls of others, a TCP host looked up in IPv4 only, windows_sid_test.
---

# Workstream 6: Testing

It holds the property suite of the marshaller and the defects the tests found
or should have found. It touches erlang-dbus only.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/erlang-dbus`, or
   `docs/issues/6_<n>.md` before it is filed; then `the-loop:draft-issue`,
   "Taking a task, closing it", to assign it and to close it
   (`CONTRIBUTING.md` without The Loop).
2. The design:

   | Repository | Doc | Tasks |
   |---|---|---|
   | erlang-dbus | `docs/wire-format.md` | 6.13 to 6.18, for [#80](https://github.com/jeanparpaillon/erlang-dbus/issues/80) |
   | erlang-dbus | `docs/wire-format.md` §3.4, and the task itself | 6.20 and 6.21, for [#86](https://github.com/jeanparpaillon/erlang-dbus/issues/86) |
   | erlang-dbus | `docs/conformance.md` | 6.6, 6.7 and 6.23 to 6.26, for [#83](https://github.com/jeanparpaillon/erlang-dbus/issues/83) |
   | erlang-dbus | `docs/specification.md`, and the task itself | 6.37 to 6.42: what that page was found to miss |
   | erlang-dbus | `docs/failure-paths.md` | 6.27 to 6.31, for [#84](https://github.com/jeanparpaillon/erlang-dbus/issues/84) |

3. `CLAUDE.md`, "Tests", and the moduledocs of `prop_dbus_marshaller` and
   `dbus_marshaller_gen`.
4. `docs/specifications.html`, "Marshaling (Wire Format)" and "Message Format".

**The code wins over the design** once a task is merged: correct the doc where
they differ. Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/erlang-dbus --state all \
  --search "\"6.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

From `docs/wire-format.md`, §3.

- Whether a message is complete is decided once, from its 16 fixed bytes. Past
  that, a value that is too short is an error, never `more`.
- An integer out of the range of its type is refused, not truncated.
- The type a bare non-negative integer gets in a variant does not change: peers
  see it.
- A bare binary in a variant is a `string`. Bytes state `{array, byte}`.
- A bare map or list in a variant is refused, `"abc"` included. No type is guessed
  for it.
- A message of an unknown type is dropped by the connection, not by the
  decoder, and `get_type/1` gets no new answer.
- What is *invalid* in content (sizes, paths, names, UTF-8, type 0, serial 0)
  is #83's, not #80's.

From `docs/conformance.md`, §2.

- An invalid message received closes the connection. It is not dropped.
- Everything is checked on reception: the cost was measured.
- A NaN and the infinities are `nan`, `infinity` and `neg_infinity`. A bare atom in a variant
  stays a string.
- The reserved path and interface `org.freedesktop.DBus.Local` are refused on sending only. A key
  given twice in a dict is accepted.
- `ALLOW_INTERACTIVE_AUTHORIZATION` is not covered in 1.0.0. An option of `dbus_method_call:build/4`
  can come in a minor version.
- The names of the tests are on the page that users read, `docs/specification.md`.

From `docs/failure-paths.md`, §2.

- The next address is tried after any failure, a refused authentication included.
- When all fail, the error is `{connect_failed, [{Address, Reason}]}`, and is documented.
- The whole authentication has 5 seconds, not each read.
- A skip fails when `CI` is set, on every OTP release, and nowhere else.
- What CI refuses is a function that no test reaches, by name. The percentage is a floor, not a
  goal.

From the janitoring audit, [#131](https://github.com/jeanparpaillon/erlang-dbus/issues/131),
whose tasks were 6.32 to 6.36. The `janitoring` skill has the method.

- `too_many_fds` is the marshaller's to refuse, and not `dbus_transport:send/3`'s.
- The three helpers that close descriptors stay apart: their logs differ on purpose.

From 6.37.

- The byte order and the version that a message is written in are the marshaller's, as the
  length of its body is: `l` and 1, whatever `#dbus_header{}` says. Another value is not
  refused: the header of a received message says `$B` when its peer is big-endian.
- A received message is not sent again as it is: its fields have no types, and `SIGNATURE` is
  among them. It is rebuilt, with `dbus_message:get_typed_args/1` for its body.

From 6.38, in `docs/conformance.md` §2.7.

- A bus is watched on a connection started with `{monitor, true}`. It is an option, and the
  connection does not follow its own names. `dbus_match` does not refuse `eavesdrop`.

From 6.41, in `docs/conformance.md` §2.8.

- A reply that answers no call is dropped, and not published in another shape. Only a connection
  started with `{monitor, true}` publishes it.

From 6.42, in `docs/conformance.md` §2.9.

- `SENDER` is compared for a call to a unique name and to the bus, and for no other: the owner of a
  well-known name is not asked for. A reply without `SENDER` is taken. One that is refused leaves
  the call waiting.

## Rules that are easy to break

- **`more` has two causes**: bytes missing from the message, and descriptors
  still in flight. A third one freezes a connection without an error.
- **The oracles never call the marshaller.** `alignment/1`, `fixed_width/1`,
  `spec_figure/0` and the integer ranges are transcribed from the
  specification.
- **A fix takes its `BUG-n` workaround out** in the same commit: the property is
  the test that was missing. Grep for the number in `test/`.
- **`{dict, K, V}` is an array**, aligned to 4. Its entries are structs, aligned
  to 8.
- **A round trip proves nothing alone**: both halves can be wrong together. Add
  bytes from the specification, from GLib, or a case that crosses a bus.
- **The bus does not answer an invalid message**: it closes the connection of
  its sender. A test of what is sent makes a call afterwards.
- **`unmarshal_body/4` raises or returns an error; `unmarshal_data/1,2` only
  return.** An error there stops the connection, which is wanted.
- **A refused message has its descriptors closed.** A test that makes up their numbers has the
  connection close those of the VM, which aborts: take them from `with_fds/2`.
- **The oracles do not call `dbus_valid`** either.
- **The bus hides what is received**: it refuses an invalid message before this library sees it. A
  test of reception gives the bytes to `unmarshal_data/1` or to the connection.
- **The reason a mechanism fails is not sent to the server**: it may hold a path of the user.
- **`rebar3 ct` without a bus writes an empty `ct.coverdata`** over the good one. Measure the
  coverage after a full run.
- **PropEr stays in the `test` profile.**
- **A check that the tests do not miss is not proven dead**: the old and the new code are given
  what it was for, through `unmarshal_data/1` or `send/2` and not only the function itself.
- **The array of the header fields is cut out at its length**: an item cannot go past it, and
  `array_overrun` is for a body.
- **The text of a header field that has a rule is checked by the rule alone**
  (`dbus_valid:has_rule/1`), sent or received. A rule added to `dbus_valid:field/1` allows only
  what "Valid Strings" allows, and a field without one is still checked as a value.
- **`valid_fields/3` failing is no error**: the header is read again by the code that says why.
  A fault there makes every header read twice, and no answer changes: the test is
  `valid_header_is_read_once_test_`.

## Order and checks

6.13 first. 6.13 to 6.16 all change `dbus_marshaller`: one after the other. 6.17
is apart. 6.18 once 6.13 to 6.16 are merged. 6.20, then 6.21, before
1.0.0: they change what peers receive, or what is refused.

For #83: 6.23 first, since any process of a bus can stop a connection until it is done. Then 6.6,
6.7 and 6.24, one after the other. 6.25 is apart. 6.26 last. All before 1.0.0.

For #84: 6.27 and 6.30 at any time. 6.25, then 6.28, then 6.29: they change the same module, or
need the scripted server, `dbus_auth_server`. 6.31 last. 6.29 before 1.0.0: it changes an error.

Before a task is done: `make checks`, and
`CI=1 dbus-run-session -- make tests PROPS_ITER=1000`, where a skip is a failure. Then
`make coverage-check`, which names each function that none of those tests reached, and
`make specification`: a test that is renamed or removed may be one that `docs/specification.md`
names.

## When the workstream is done

- `docs/wire-format.md` stays, in the present tense: its §2, §6 and §7 go. `docs/conformance.md` is
  so already.
- `docs/failure-paths.md` stays too, as it is.
- The `janitoring` skill stays. Its plan went with #131: nothing in it lasted.
- This skill is removed once no task of the workstream is open.
