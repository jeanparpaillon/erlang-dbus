# Rules for coding agents, shipped with the package

**Feature:** [#112](https://github.com/jeanparpaillon/erlang-dbus/issues/112)
**Repository:** erlang-dbus. The part of ex_dbus is in
[its own document](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/coding-agents.md),
and the order of the two in [the plan](plans/usage-rules.md)
**State:** agreed on 2026-12-19, in tasks 12.1 to 12.3
([#113](https://github.com/jeanparpaillon/erlang-dbus/issues/113) to [#115](https://github.com/jeanparpaillon/erlang-dbus/issues/115))
**Baseline:** `master` at `30cd13d`, usage_rules 1.3.1, rebar3 3.27.0, Elixir 1.20.2, OTP 29

A package may ship a file, `usage-rules.md`, that tells a coding agent how to use it.
[usage_rules](https://usage-rules.hexdocs.pm/readme.html), a tool for mix, gathers
those of the dependencies of a project into its `AGENTS.md` or `CLAUDE.md`. This is the
design of that file for `dbus`, and of what keeps it true.

## 1. Goal

A developer whose agent writes code on `dbus` gives it the rules of the version they
depend on: with one entry in `mix.exs`, or one line in their `CLAUDE.md` when they use
rebar3. The agent then writes for this API, and not for that of 0.8.

It matters here more than for most packages. 0.8.0 is on Hex since 2021, and 1.0.0
keeps some of its module names (`dbus_proxy`, `dbus_message`, `dbus_connection`) with
another API behind them.

Out of scope:

- a dependency on usage_rules. It is a tool of mix, and shipping the file needs none of it;
- the guide for people ([#85](https://github.com/jeanparpaillon/erlang-dbus/issues/85)).
  The rules link to the documentation, and do not replace it;
- `CLAUDE.md` and `.claude/skills/`, which are for work on this library, not with it.

## 2. What was found

Read in the source of usage_rules 1.3.1, then tried with copies of both repositories and
new projects that depend on them.

| Tried | Result |
|---|---|
| A mix project that depends on `dbus`, a rebar3 package, and runs `mix usage_rules.sync` | The rules are in its `AGENTS.md`. Nothing has to be an Elixir project |
| The same, where `dbus` comes through ex_dbus | **They are not there.** Only the dependencies that a project lists itself are read |
| A rebar3 project that depends on `dbus` | The file is at `_build/default/lib/dbus/usage-rules.md` |
| `rebar3 hex build` | Leaves the file out, unless `include_paths` names it |
| `rebar3 ex_doc`, with the file among its `extras` | Warns of a function, a type or a callback that does not exist, and of a function that is hidden. **It exits with 0 all the same** |
| The same, for a function of a module that does not exist | No warning, unless the module is also written `m:module` |
| The same, for a function of an internal module | No warning as long as the module is not hidden, which is for #85 |
| `mix usage_rules.validate` on the file | Does not see `dbus_connection:send/2`: it reads the Elixir form only. It does report a relative link |
| `extras` in a profile of `rebar.config`, to check the file without publishing it | Does not work: ex_doc is given both lists, and takes the first |

Neither ex_doc nor usage_rules checks a fenced block of code.

## 3. Design

### 3.1 One file

`usage-rules.md`, at the root of the repository.

- **Decided: no sub-rules** (`usage-rules/*.md`). A project that takes the rules of all its
  dependencies gets every sub-rule in its `AGENTS.md`, so cutting the file saves it nothing.
- **Decided: no skill in the package.** usage_rules makes one from the file, `use-dbus`,
  for who asks: `skills: [deps: [:dbus]]`.
- **At most 150 lines.** Whoever takes it pays for it in each session. A line stays if an agent
  gets it wrong without it, or cannot find it in the documentation of the function it
  is about to call.
- **In Erlang**, for mix users too: it is the form that ex_doc checks here.
- **No relative link**: the file is read from another project. Links go to HexDocs.
- It does not name ex_dbus, as nothing in this repository that is shipped does.

### 3.2 What it says

Each was checked against `src/` at the baseline.

| Subject | The rule |
|---|---|
| Version | The modules of 0.8 are gone: `gen_dbus`, `dbus_introspect`, `dbus_remote_service`, `dbus_service`, `dbus_bus_connection`. Code or an answer that uses one is about another API |
| What is public | `docs/public-api.md` lists it. Everything else is internal, exported or not |
| Starting | The application starts nothing. `dbus:start_link/1,2` is a supervisor, and goes in the tree of the user. `dbus:get_conn/1` and `get_proxy/1` find its processes, and may answer `undefined` or `restarting` |
| Values | Names, paths, interfaces and members are binaries |
| Builders | The order of the arguments differs: a method call takes the member, then the path; a signal takes the path, the interface, the member. Arguments are always a list, beside the list of their types |
| Replies | `dbus_rpc:call/2,3` gives a bare value for one, a tuple for several, `undefined` for none. `dbus_message:get_args/1` always gives a list |
| Variants | A `#dbus_variant{}` states the type. A bare binary in a variant goes as a string, so bytes need their type, and a bare map or list is refused |
| Calls | The call is made in the process that waits for the reply. A callback of `dbus_proxy` never calls `dbus_proxy:rpc_call/2,3` on its own proxy: it would wait for itself |
| Signals | Two steps, `dbus_connection:subscribe/1` and `dbus_bus:add_match/2`. Every subscriber gets what any rule of the connection matches, so the receiver filters |
| Serving | Export first, request the name last. `{ok, in_queue}` and `{ok, exists}` are not ownership |
| Answers | The process that exported a path answers every call to it, with `unknown_interface/1` and `unknown_method/1` too. The connection answers `Peer` and the paths nobody exported |
| Not there | `Introspectable`, `Properties` and `ObjectManager` are not answered. Nothing listens: it is not a bus |
| A lost connection | Exports, names and match rules go with it, and the proxy stops. Look the connection up in `start_link`, make them again in `init/2`, and allow the supervisor several restarts |
| File descriptors | An `h` is an index in `fds`, read with `dbus_message:fd/2`. Who receives a message closes its descriptors, but for a `dbus_proxy`, which closes them itself |

Then three modules, which are the example of the file: a supervisor, a `dbus_proxy` that
serves one method, and a function that calls it.

### 3.3 Where it goes

- **The package:** `usage-rules.md` joins the ChangeLog in `include_paths`, in
  `src/dbus.app.src`. `tools/package.sh` adds it to the files that the package must hold, so that
  losing it fails CI.
- **HexDocs:** it is a page, in `extras`. **Decided**, because being a page is what has it
  checked, and the only way found to have the one without the other is a
  `rebar.config.script`, which would run in the build of each user.

### 3.4 What keeps it true

- **The names.** `make rules` runs `rebar3 ex_doc`, and fails if a warning is about
  `usage-rules.md`. It looks for the name of the file because three modules of `src/` have
  warnings today. Once #85 has removed them and fails CI on any, this is one case
  of that, and `make rules` goes.
  The file writes each module of `dbus` as `m:module` at least once (§2).
- **The code.** `dbus_usage_rules_SUITE` takes the three modules out of the file, compiles
  them, starts the supervisor on the session bus and makes the call. It skips without a bus, as
  the other suites do, and CI has one.
- **The rest is prose**, which no test reads. `docs/public-api.md` already changes with the API:
  `CLAUDE.md` says the same of this file, under "Conventions".

### 3.5 What the user reads

The README gets a section, "With a coding agent", with both ways:

```elixir
# mix.exs, with {:usage_rules, "~> 1.3", only: :dev}. Then `mix usage_rules.sync`.
usage_rules: [file: "AGENTS.md", usage_rules: [:dbus]]
```

```markdown
<!-- CLAUDE.md of a rebar3 project -->
@_build/default/lib/dbus/usage-rules.md
```

The second works once `rebar3 get-deps` has run. Agents that do not read `@` are told the path in
words.

## 4. Checked against the model

1. **Repository and layer.** A file of the package. No module of `src/` changes but `dbus.app.src`.
2. **Specification.** Nothing: the rules repeat what this library does, and cite no clause.
3. **Public API.** No change. **The text of the rules is not part of what 1.0.0 promises**:
   it may be corrected in a patch release.
4. **Processes, wire, failure.** None is touched. The rules on them are those of §3.2.
5. **The chain.** ex_dbus needs nothing from here: its users do not get this file (§2), and its own
   rules stand alone.
6. **Tests and docs.** §3.4.

## 5. Tasks

A new workstream, **12 — Usage rules**. Each task passes `make checks`, `make tests`,
`dbus-run-session -- rebar3 ct` and `make package`.

| Task | Outcome | Requires |
|---|---|---|
| 12.1 | The package and HexDocs hold `usage-rules.md`, and CI fails when it names a function that does not exist (§3.1 to §3.4) | none |
| 12.2 | The code of the rules runs on a real bus, in CI (§3.4) | 12.1 |
| 12.3 | The README says how to give the rules to an agent, from rebar3 and from mix (§3.5) | 12.1, and 10.5, which adds the section on installing |

`1.0.0-rc.1` does not wait for them: the rules are in the first version tagged after 12.1.
They are to be there for 1.0.0.
