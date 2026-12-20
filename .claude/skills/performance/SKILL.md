---
name: performance
description: Use when working on a workstream 15 task (Performance) in erlang-dbus - a large message that is slow to receive or that times out, the bytes that dbus_connection leaves alone until the message is whole, accumulate/3, acc and needed, dbus_marshaller:message_size/1, the size of a read ({otp, rcvbuf}), a received ay as a binary and no longer a list, arrays of numbers decoded and encoded in one pass, unmarshal_items and marshal_array_items, measuring the time or the memory of a message - and for task 11.15 of ex_dbus, the type of received bytes.
---

# Workstream 15: Performance

A message of a few megabytes takes milliseconds, and not seconds. It touches
erlang-dbus, and ex_dbus for task 11.15.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/erlang-dbus` (11.15 is in
   `jeanparpaillon/ex_dbus`), or `docs/issues/15_<n>.md` before it is filed; then the
   `draft-issue` skill, §5, to assign it and to close it.
2. The design: `docs/large-messages.md`.
3. `docs/wire-format.md` §3.1, on what decides that a message is complete, and
   `docs/conformance.md` §2.4, on the limits.

**The code wins over the design** once a task is merged: correct the doc where they
differ. Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/erlang-dbus --state all \
  --search "\"15.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

- A received `ay` is a binary, at any depth. Every other array is a list.
- All of it is for 1.0.0.
- Reads are of 64 KiB. 256 gave nothing that could be told from noise.
- The transport does not frame: the size of a message is the marshaller's to say.
- Out of scope: arrays of strings, structs and variants; a limit on what a peer has in
  flight.

## Rules that are easy to break

- **Nothing is allocated from a size that a peer announces**, and a size over its limit is
  refused at the 16th byte.
- **Matching a binary makes the next append copy it.** That was the whole defect: an
  accumulator that is looked at between two reads is quadratic again.
- **The state and the reason are logged when the connection stops.** Neither has the bytes
  of a message: a few megabytes took all the memory of the VM.
- **No test compares two durations.** It proves an outcome, within the 5 seconds of
  `dbus_rpc:call/2`, that the code before misses by far.
- **Measure in a new process each time, and nothing else running.** Give the figures before
  and after from the same run, small messages included.
- **A test that fails on a large value prints it.** Compare sizes, or hashes, and run under
  a limit of memory: `systemd-run --user --scope -p MemoryMax=8G -p MemorySwapMax=0`.

## Order and checks

15.1, 15.2, then 15.3. 15.2 after 6.33, which changes the same module, and before 14.3, which
writes the received values down. 11.15 once 15.2 is on `master`.

Before a task is done: `make checks`, `CI=1 dbus-run-session -- make tests PROPS_ITER=1000`,
where a skip is a failure, then `make coverage-check`.

## When the workstream is done

- `docs/large-messages.md` stays, in the present tense, without its §2 and §6.
- The row of workstream 15 stays in the `draft-issue` skill: its numbers are used.
- This skill goes: what lasts is in `CLAUDE.md`.
