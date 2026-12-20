---
name: documentation
description: Use when working on a workstream 14 task (Documentation) in erlang-dbus - what HexDocs shows (the ex_doc options of rebar.config, filter_modules, groups_for_modules, extras), the -moduledoc and -doc of the public modules and of the types of dbus.hrl, -doc false on internal functions, the guide in guides/guide.md and its code taken from examples/checksum, the page of the D-Bus types and their Erlang values in guides/types.md, the README as the short way in, make docs-check with tools/check-api.escript and tools/check-guide.escript, broken links, TODO.md and the module list of docs/arch.md - and for the tasks of feature 85.
---

# Workstream 14: Documentation

The feature is [#85](https://github.com/jeanparpaillon/erlang-dbus/issues/85): a
developer learns the library from HexDocs alone. It touches erlang-dbus only.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/erlang-dbus`, or
   `docs/issues/14_<n>.md` before it is filed; then the `draft-issue` skill, §5,
   to assign it and to close it.
2. The design: `docs/documentation.md`, tasks 14.1 to 14.5.
3. `docs/public-api.md`: which modules, functions and types are public.

**The code wins over the design** once a task is merged: correct the doc where
they differ. Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/erlang-dbus --state all \
  --search "\"14.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

- HexDocs shows the public modules only, with `filter_modules`. The internal ones
  keep their `-moduledoc`.
- One page for the guide, one for the types. The design documents are not
  published, but for `docs/public-api.md`.
- The code of the guide is that of `examples/checksum`, and of no second example.
- What the README says of signals, of serving and of file descriptors moves to the
  guide.
- CI does not follow the links to other sites.
- Out of scope: the page on the specification (#125), the upgrade notes and the
  promise of 1.0.0 (#86).

## Rules that are easy to break

- **`rebar3 ex_doc` exits with 0 whatever it warns of.** Read what it prints.
- **No `-doc hidden` nor `-doc false` on a type of `dbus.hrl`.** The compiler warns
  of it in the modules of the users, whose specifications name that type.
- **ex_doc does not check an anchor**, nor the code in a block.
- **A link of the README works on GitHub and on HexDocs**: relative, to the `.md`
  file. On HexDocs, an absolute one may lead to another version.
- **No published page names ex_dbus**, nor sends to a module that is filtered out.
- **A function that moves from internal to public, or back**, changes
  `docs/public-api.md` in the same commit.
- **Behaviour is read in `src/`, and tried**, before it is written: the README and
  the documents of `docs/` have been wrong.

## Order and checks

14.1 first. 14.2 and 14.3 are independent once it is merged. 14.4 once 14.1 and
14.3 are, 14.5 last.

Before a task is done: `make checks`, `CI=1 dbus-run-session -- make tests`, where
a skip is a failure, and `make package`. From 14.1, `make docs-check` too. Open the
pages that changed in `doc/`, and read them.

## When the workstream is done

- `docs/documentation.md` stays, in the present tense, without its §2, §4, §5 and §6.
- The row of workstream 14 stays in the `draft-issue` skill: its numbers are used.
- This skill goes: what lasts is in `CLAUDE.md`.
