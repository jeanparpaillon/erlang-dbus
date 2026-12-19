# Releasing: a package from Hex, published by a tag

**Feature:** [#82](https://github.com/jeanparpaillon/erlang-dbus/issues/82),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** planned, in tasks 10.1 to 10.5
([#107](https://github.com/jeanparpaillon/erlang-dbus/issues/107) to [#111](https://github.com/jeanparpaillon/erlang-dbus/issues/111))

This is the design of how a version of `dbus` reaches Hex, and of what is checked
before and after. The first version to take this way is `1.0.0-rc.1`.

## 1. Goal

- An Erlang developer adds `{dbus, "1.0.0-rc.1"}` to their project and builds it,
  without a git dependency.
- The maintainer publishes by pushing a tag, and does nothing else by hand.
- A commit whose tests fail, or whose package does not work, is not published.

Out of scope: the review of the API and 1.0.0 itself
([#86](https://github.com/jeanparpaillon/erlang-dbus/issues/86)); the guide and
the pages of HexDocs
([#85](https://github.com/jeanparpaillon/erlang-dbus/issues/85)); publishing
ex_dbus.

## 2. What was found

Each was tried on a package built from a clean clone of `320ce9e`, with OTP 28 and
29 and rebar3 3.27.0. The package was installed from a registry on the local machine.

**What works already.** The package compiles as the only dependency of a project,
builds its NIF and loads it, and all 20 cases of the example pass on it. mix
builds it too.

**What does not:**

| Found | Consequence |
|---|---|
| `release.yml` runs no test, and compares the tag with nothing | a broken commit, or the wrong version, is published |
| The package holds `c_src/dbus_fd.d`, written by the C compiler | a build product, with the dependencies of one machine |
| `sasl` and `xmerl` are listed as applications, and nothing in `src/` uses them | a release of the user's carries and starts both for nothing |
| The licence is `Apache`, and the ChangeLog is not in the package | not an SPDX identifier; a user cannot read what changed |
| Nothing says that OTP 27 is required | a user with an older one gets no explanation from the compiler |
| `warning_as_error` in `rebar.config` is not an option of the compiler, which ignores it | a warning fails nothing, while `CLAUDE.md` says it does |
| CI does not run `rebar3 fmt --check` | `make checks` does, when someone runs it |
| `HEX_API_KEY` is a secret of the repository that has published nothing yet | a key that lasts, and that any workflow of the repository can read |

**What decides the design:**

- A published version can be replaced or reverted for **one hour** (24 hours for a
  new package, which `dbus` is not). After that it can only be retired.
- The package is **the same to the byte** from one clone to another, and from OTP 28
  to 29. What CI tried is therefore what a later build of the same commit
  publishes.
- A version without a requirement never resolves to a candidate. With a candidate
  and an older version in the registry, `{deps, [dbus]}` takes the older one, and
  `"~> 1.0"` finds nothing. `"1.0.0-rc.1"` and `"~> 1.0.0-rc.1"` find it.
- `_checkouts` wins over a version, even one that is not on Hex: the example can name
  the version before it is published.

## 3. Design

### 3.1 The package

In `src/dbus.app.src`:

- `{applications, [kernel, stdlib, crypto]}`, and `xmerl` leaves `plt_extra_apps`
  in `rebar.config`. EUnit and Dialyzer pass without them.
- `{licenses, ["Apache-2.0"]}`, and the link is named `GitHub`.
- `{exclude_patterns, ["\\.d$"]}` and `{exclude_paths, ["priv"]}` keep build products
  out, and `{include_paths, ["ChangeLog"]}` adds the ChangeLog, whose name is not one that
  rebar3_hex looks for.

In `rebar.config`, `{minimum_otp_vsn, "27"}`. rebar3 reads it from a dependency
too, and stops with `OTP release 27 or later is required by dbus`.

**Decided: the version is written in `dbus.app.src`**, not taken from git. The file
is read by people and by a project that depends on a branch, and a package is built
without its repository.

### 3.2 Warnings

**Decided: a warning fails CI and never a user's build.** `warnings_as_errors` in the
default `erl_opts` applies when `dbus` is a dependency: a warning that a later OTP
adds would then stop the users of a version already published. This was tried, and it
does.

The option goes in a profile of its own, `check`, and CI compiles with
`rebar3 as check compile`. The default keeps `debug_info` alone. The code of
`src/` has no warning today on 28 and 29. The `test` profile does not take the option:
the test modules use `catch`, which OTP 29 warns of.

CI also runs `rebar3 fmt --check`.

### 3.3 Trying the package before it exists on Hex

`make package` builds the package, then checks it in a temporary directory:

1. **Contents.** Every file of the package is tracked by git, and every tracked file
   of `src/`, `c_src/` and `include/` is in the package. No list of files has to be
   kept, and today's package fails on `dbus_fd.d`.
2. **Use.** A copy of the example, with the unpacked package in place of the link in
   `_checkouts`, passes its suite. The example is then built on what a user gets, not
   on the repository.

**Decided: CI runs it on each OTP release, in place of its step "Run the example".**
It covers what that step does, and a package that stops working is found by the commit
that broke it, not on the day of the release. `make example` stays, for work on the
library and the example together.

### 3.4 The workflow of a release

`ci.yml` can be called by another workflow (`workflow_call`), so that a release runs
the same jobs and not a copy of them. `release.yml` has four jobs, each needing the
one before:

```text
ci (27, 28, 29)  →  prepare (29)  →  publish (29)  →  installed (27, 28, 29)
└───── any run ──────────────────┘  └───── the push of a tag `v*` only ──────┘
```

- **`ci`** is `ci.yml`, without the upload to Codecov: an outage there must not stop
  a release. It is given no secret.
- **`prepare`** checks the version (below), builds the documentation, and runs
  `rebar3 hex publish --dry-run --yes`.
- **`publish`** runs `rebar3 hex publish --yes`, and is the only job that can obtain a
  credential (§3.5).
- **`installed`** runs `make installed`: a new project whose only
  dependency is that version compiles, and the example passes on it, without
  `_checkouts`. It waits for the version to be in the registry, with a limit.

**The version.** The first line of the ChangeLog starts with `vsn`, the README and the
example depend on it, and the tag is `v` followed by `vsn`. `make check-version`
compares them, the tag with `TAG=v1.0.0-rc.1`, for the workflow and for the maintainer
before they push. HexDocs links to the source by that same tag.

**Decided: a run started by hand is a rehearsal.** `workflow_dispatch` goes through
`ci` and `prepare` on any branch, or on a tag, and stops there. On a branch with a failing test,
`prepare` is seen not to run; `publish` needs it, so it would not either.
What a rehearsal cannot show is the exchange of §3.5, which only a tag can make. It
comes before anything is sent: if Hex refuses it, nothing is published, and the job is
run again once the setting is corrected.

The jobs run on `ubuntu-26.04`, for the `busctl` of the example. `rebar3_hex`
(`~> 7.5.1`, which can publish without a key) and `rebar3_ex_doc` get a version in
`rebar.config`: without one, a release takes whatever was published that morning.

### 3.5 Publishing without a key

**Decided: no key is stored.** Hex calls it
[Workload Identity](https://hex.pm/docs/workload-identity). GitHub signs a token that
says which repository, workflow and environment a job runs in, and Hex exchanges it for
one that lasts 15 minutes and publishes `dbus` and its documentation, nothing else. The
page of the release on Hex then shows the commit and the run it comes from.

In the workflow, the `publish` job alone has `id-token: write`, with
`environment: hex`. `rebar3_hex` makes the exchange by itself, on OTP 27 and rebar3 3.27.1
or later, when no
other credential is set: `HEX_API_KEY` leaves the workflow. The actions of that job are
pinned to a commit, since they run beside the token.

Four settings go with it, all the maintainer's:

| Where | What |
|---|---|
| GitHub, Environments | `hex`, with deployments limited to tags `v*`, and no reviewer. Hex requires an environment when the repository is public |
| hex.pm, the package, Workload identities | owner `jeanparpaillon`, repository `erlang-dbus`, workflow `release.yml`, environment `hex`. It takes a full owner of the package, with two-factor authentication |
| hex.pm, the package, Staged publishing | off. When it is on, Hex holds each release until a person approves it, and `installed` finds nothing |
| The secret `HEX_API_KEY` | deleted, and the key revoked on hex.pm |

**Decided: nobody approves after the tag.** Pushing it is the decision. The limit on
the environment means that a run on a branch, whatever its workflow file says, gets no
token.

### 3.6 When a release goes wrong

| What | Then |
|---|---|
| `ci` or `prepare` fails | nothing is published. Delete the tag, fix, tag again |
| Hex refuses the exchange | nothing is published. Correct the setting, run the job again |
| The package is published and its documentation is not | `rebar3 hex publish docs`, from the tag |
| `installed` fails within the hour | `rebar3 hex publish --revert <version>`, if the package is at fault |
| A defect is found later | `rebar3 hex retire`, and the next version |

The last three are done by the maintainer, with their own account on Hex: the workflow
only publishes. A version that anyone may have downloaded is not published again with other
contents: the next candidate is `rc.2`.

### 3.7 What the user reads

- **The README** gets a section "Installation", before the example: the dependency to
  write, OTP 27, and a C compiler. Without a compiler the build stops on `cc: not found`.
  It says that a candidate is named in full, since `dbus` alone gives 0.8.0, another API.
- **The example** names the version in its `rebar.config`. Who starts from it
  removes `_checkouts`, and its README no longer gives a git dependency.
- **The ChangeLog**'s top entry is titled by the version: `1.0.0-rc.1`, then
  renamed by each candidate, and by 1.0.0.
- **`CLAUDE.md`**, "Planning files and releases", points here.

## 4. Checked against the model

- **Layer, wire, processes:** none is touched. No module of `src/` changes but
  `dbus.app.src`.
- **Public API:** nothing changes. Leaving `sasl` and `xmerl` out means that an
  application which uses either has to list it itself, which the ChangeLog says.
- **ex_dbus:** it depends on a branch of this repository and not on Hex. It lists
  `xmerl` itself, for its tests. Nothing is needed there.

## 5. Open

Nothing is left to decide. Two things are to confirm on a runner, as there was no OTP
27 here: that `src/` compiles on 27 with no warning, and that the package builds with
rebar3 3.25.1, which CI has on 27 and 28.

## 6. Tasks

Workstream **10, Releasing**, in erlang-dbus. Each passes `make checks`,
`make tests` and `dbus-run-session -- rebar3 ct`.

| Task | Outcome | Requires |
|---|---|---|
| 10.1 | The package is `1.0.0-rc.1`, says what it is, and holds only sources (§3.1) | none |
| 10.2 | A compiler warning or a badly formatted file fails CI, and never a user's build (§3.2) | none |
| 10.3 | CI runs the example on the package, on the three OTP releases (§3.3) | 10.1 |
| 10.4 | A tag publishes what CI passed, without a key, and a rehearsal publishes nothing (§3.4, §3.5) | 10.1, 10.3 |
| 10.5 | `1.0.0-rc.1` is on Hex, and a new project builds on it (§3.7) | 10.2, 10.4 |

10.1 and 10.2 are independent. 10.4 is proved by two rehearsals: one on
`master`, which reaches the end of `prepare`, and one on a branch with a failing test,
where `prepare` does not run. The settings of §3.5 are made by the maintainer before
10.5. 10.5 holds the README and the example; its tag is pushed by the maintainer, and
`installed` is its proof.
