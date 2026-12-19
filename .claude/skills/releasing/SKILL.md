---
name: releasing
description: Use when working on a workstream 10 task (Releasing) in erlang-dbus, or when cutting, rehearsing or repairing a release of the Hex package dbus - release.yml and ci.yml called by it, publishing to Hex without a key (Workload Identity, id-token, the GitHub environment hex), the version in dbus.app.src against the tag and the ChangeLog, the contents and metadata of the package (exclude_patterns, include_paths, minimum_otp_vsn), make package, make installed and make check-version, the check profile with warnings_as_errors, running the example on the package - and for the tasks of feature 82.
---

# Workstream 10: Releasing

The feature is [#82](https://github.com/jeanparpaillon/erlang-dbus/issues/82): a
release candidate of 1.0.0 installs from Hex. It touches erlang-dbus only.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/erlang-dbus`, or
   `docs/issues/10_<n>.md` before it is filed; then the `draft-issue` skill, §5,
   to assign it and to close it.
2. The design: `docs/releasing.md`, tasks 10.1 to 10.5.
3. `.github/workflows/`, `rebar.config` and `src/dbus.app.src`.

**The code wins over the design** once a task is merged: correct the doc where
they differ. Whether a task is open or done is asked of `gh`, never read here:

```sh
gh issue list -R jeanparpaillon/erlang-dbus --state all \
  --search "\"10.\" in:title" --json number,title,state \
  --jq '.[] | "#\(.number) [\(.state)] \(.title)"'
```

## Decided, not to reopen

- The version is written in `dbus.app.src`, not taken from git.
- A warning fails CI, in the profile `check`, and never a user's build.
- CI runs the example on the package, not on the repository.
- A release runs `ci.yml` itself, not a copy of its steps.
- Publishing uses no stored key, and nobody approves after the tag.
- A run started by hand is a rehearsal: it never publishes.
- Out of scope: the API freeze and 1.0.0 (#86), the guide (#85), publishing ex_dbus.

## Rules that are easy to break

- **The maintainer pushes the tag**, and makes the settings on hex.pm. A session does
  neither, whatever the task says is left to do.
- **A published version can be replaced for one hour.** After that it is retired, and the
  next one is published.
- **`warnings_as_errors` in the default `erl_opts` reaches whoever depends on `dbus`.**
- **The names match exactly** between hex.pm and the workflow: `release.yml` and the
  environment `hex`. Renaming either breaks the next release, and no rehearsal shows
  it.
- **A rehearsal stops before it authenticates.** It passed, and the tag failed, with a
  rebar3 older than 3.27.1.
- **A run uses the workflow of the tagged commit.** A fix of the workflow needs the tag
  moved, not the job run again.
- **`id-token: write` is the `publish` job's alone.** `ci` runs code of many
  dependencies.
- **`HEX_API_KEY` set in the job wins** over the exchange: it must not come back.
- **`dbus` alone, or `~> 1.0`, never finds a candidate.** A test that installs one names
  it in full.
- **`_checkouts` wins over a version**: a test of the version on Hex removes it first, or
  it proves nothing.
- **The suite of the example fails without a session bus**, or with a `busctl` older
  than systemd 257: hence `ubuntu-26.04`.

## Order and checks

10.1 and 10.2 are independent. 10.3 once 10.1 is merged, 10.4 once 10.3 is, 10.5 last.

Before a task is done: `make checks`, `make tests`, and
`dbus-run-session -- rebar3 ct`, whose output has to show that no suite was skipped.
From 10.3, `make package` too. From 10.4, a rehearsal on the commit.

## When the workstream is done

- `docs/releasing.md` stays, and is corrected with the workflow. Its §3.8 is the way to
  publish a version.
- The row of workstream 10 stays in the `draft-issue` skill: its numbers are used.
- This skill stays until 1.0.0 is published (#86), which takes the same way.
