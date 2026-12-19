# Releasing: a package from Hex, published by a tag

**Feature:** [#82](https://github.com/jeanparpaillon/erlang-dbus/issues/82),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** done, in tasks 10.1 to 10.5
([#107](https://github.com/jeanparpaillon/erlang-dbus/issues/107) to [#111](https://github.com/jeanparpaillon/erlang-dbus/issues/111))

This is the design of how a version of `dbus` reaches Hex, and of what is checked
before and after. `1.0.0-rc.1` was the first to take this way, on 2026-12-19.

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

## 2. What decides the design

- A published version can be replaced or reverted for **one hour** (24 hours for a
  new package, which `dbus` is not). After that it can only be retired.
- The package is **the same to the byte** from one clone to another, and from OTP 28
  to 29. What CI tried is therefore what a later build of the same commit
  publishes.
- A version without a requirement never resolves to a candidate. With a candidate
  and an older version in the registry, `{deps, [dbus]}` takes the older one, and
  `"~> 1.0"` finds nothing. `"1.0.0-rc.1"` and `"~> 1.0.0-rc.1"` find it.
- `_checkouts` wins over a version, even one that is not on Hex: the example names
  the version before it is published.

## 3. Design

### 3.1 The package

In `src/dbus.app.src`:

- `{applications, [kernel, stdlib, crypto]}`: what `src/` uses, and nothing else. A
  release of the user's carries and starts whatever is listed there.
- `{licenses, ["Apache-2.0"]}`, and the link is named `GitHub`.
- `{exclude_patterns, ["\\.d$"]}` and `{exclude_paths, ["priv"]}` keep build products
  out. A pattern is matched with the absolute path of a file. `include_paths` adds the
  ChangeLog, whose name is not one that rebar3_hex looks for, and `usage-rules.md`.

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

The option is in a profile of its own, `check`, and CI compiles with
`rebar3 as check compile` on each OTP release. The default has `debug_info` alone. The
`test` profile does not take the option:
the test modules use `catch`, which OTP 29 warns of.

CI also runs `rebar3 fmt --check`.

### 3.3 Trying the package before it exists on Hex

`make package` builds the package, then checks it in a temporary directory:

1. **Contents.** Every file of the package is tracked by git, and every tracked file
   of `src/`, `c_src/` and `include/` is in the package, `usage-rules.md` too. No list
   of files has to be kept.
2. **Use.** A copy of the example, with the unpacked package in place of the link in
   `_checkouts`, passes its suite. The example is then built on what a user gets, not
   on the repository.

**Decided: CI runs it on each OTP release**, and not the example on the repository. A
package that stops working is found by the commit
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
`ci` and `prepare` on any branch, or on a tag, and stops there. On a branch with a
failing test `prepare` does not run, and `publish` needs it.

**A rehearsal does not show that publishing works.** The dry run stops before it
authenticates, so the exchange of §3.5 is tried by a tag only. It comes before anything is
sent: when it fails, nothing is published. The first tag of `1.0.0-rc.1` failed there,
after a rehearsal that passed: rebar3 3.27.0 does not give rebar3_hex what it
authenticates with, and 3.27.1 does. After a change of rebar3, of rebar3_hex or of the
`publish` job, expect the next tag to be the test.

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
or later, when no other credential is set: `HEX_API_KEY` would be used instead. The
actions of that job are pinned to a commit, since they run beside the token.

Four settings go with it, all the maintainer's:

| Where | What |
|---|---|
| GitHub, Environments | `hex`, with deployments limited to tags `v*`, and no reviewer. Hex requires an environment when the repository is public |
| hex.pm, the package, Workload identities | owner `jeanparpaillon`, repository `erlang-dbus`, workflow `release.yml`, environment `hex`. It takes a full owner of the package, with two-factor authentication |
| hex.pm, the package, Staged publishing | off. When it is on, Hex holds each release until a person approves it, and `installed` finds nothing |
| The secret `HEX_API_KEY` | absent |

**Decided: nobody approves after the tag.** Pushing it is the decision. The limit on
the environment means that a run on a branch, whatever its workflow file says, gets no
token.

### 3.6 When a release goes wrong

| What | Then |
|---|---|
| `ci`, `prepare` or `publish` fails for something in the repository, the workflow included | nothing is published. Fix it, rehearse, then move the tag: a run uses the workflow of the commit that is tagged |
| Hex refuses the exchange | nothing is published. Correct the setting, run the job again |
| The package is published and its documentation is not | `rebar3 hex publish docs`, from the tag |
| `installed` fails within the hour | `rebar3 hex publish --revert <version>`, if the package is at fault |
| A defect is found later | `rebar3 hex retire`, and the next version |

The last three are done by the maintainer, with their own account on Hex: the workflow
only publishes. A version that anyone may have downloaded is not published again with other
contents: the next candidate is `rc.2`.

### 3.7 What the user reads

- **The README**, "Installation": the dependency to write, OTP 27, and a C compiler. Without
  a compiler the build stops on `cc: not found`. It says that a candidate is named in
  full, since `dbus` alone gives 0.8.0, another API. That paragraph goes with 1.0.0.
- **The example** names the version in its `rebar.config`. Who starts from it removes
  `_checkouts`, and gets that version from Hex.
- **The ChangeLog**'s top entry is titled by the version. Each candidate renames it, and
  so does 1.0.0.

### 3.8 Publishing a version

1. Change `vsn`, the title of the top entry of the ChangeLog, the README and the example.
   `make check-version` names the one that was forgotten.
2. Push, and rehearse on that commit: `gh workflow run release.yml --ref master`.
3. The maintainer tags the commit that was rehearsed, by its hash, as `v<version>`, and
   pushes the tag.
4. Follow the run to the end of `installed`: the hour of §2 has started.

## 4. Checked against the model

- **Layer, wire, processes:** none is touched. Only `dbus.app.src` changed in
  `src/`.
- **Public API:** nothing changes. Leaving `sasl` and `xmerl` out means that an
  application which uses either has to list it itself, which the ChangeLog says.
- **ex_dbus:** it depends on a branch of this repository and not on Hex. It lists
  `xmerl` itself, for its tests. Nothing is needed there.
