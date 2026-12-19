---
name: usage-rules
description: Use when working on a workstream 12 task (Usage rules) in erlang-dbus or a workstream 13 task (ex_dbus usage rules) in ex_dbus - the file usage-rules.md that each package ships for coding agents, read by the mix tool usage_rules (mix usage_rules.sync, AGENTS.md) or from a CLAUDE.md, what it says and leaves out, its place in include_paths and package.sh or in the files of mix.exs, its page on HexDocs (extras), make rules, dbus_usage_rules_SUITE, mix docs --warnings-as-errors in CI - and when a change of the public API of either library has to change its rules.
---

# Workstream 12: Usage rules, and Workstream 13: ex_dbus: usage rules

Each package ships one `usage-rules.md`, which tells a coding agent how to use the
version that a project depends on. One skill for the two workstreams: they have one
plan and the same rules.

## Read first

1. The task: `gh issue view <n> -R jeanparpaillon/<repository>`, or
   `docs/issues/12_<n>.md` and `13_<n>.md` before it is filed; then the `draft-issue`
   skill, §5, to assign it and to close it.
2. The design:

   | Repository | Doc | Tasks |
   |---|---|---|
   | both | `docs/plans/usage-rules.md` (erlang-dbus) | the order, and what was decided |
   | erlang-dbus | `docs/coding-agents.md` | 12.1 to 12.3 |
   | ex_dbus | `docs/coding-agents.md` | 13.1, 13.2 |

3. The code that a rule is about. **The code wins over the table of §3.2**: it was checked
   on 2026-12-19, and both APIs move.

## Decided, not to reopen

- One file in each package: no sub-rules, no skill shipped.
- At most 150 lines. A line stays if an agent gets it wrong without it.
- Neither repository depends on usage_rules.
- The file is a page of HexDocs: that is what has it checked.
- The two files stand alone. That of `dbus` does not name ex_dbus.
- The text of the rules is not part of what 1.0.0 promises.

## Rules that are easy to break

- **`rebar3 ex_doc` exits with 0 on a warning.** Only `make rules` fails.
- **ex_doc says nothing of `module:function/1` when it does not know the module.** It does
  for `m:module`. Nor does it say that a module is internal, if it is not hidden: compare
  with `docs/public-api.md`.
- **Neither ex_doc nor usage_rules reads a block of code.** A test has to.
- **`mix usage_rules.validate` does not see `module:function/1`**: that it passes proves
  nothing for `dbus`.
- **No relative link**: the file is read from another project.
- **No `extras` in a profile of `rebar.config`**: ex_doc takes the first list. And no
  `rebar.config.script`: it would run in the build of each user.
- **rebar3_hex leaves the file out** unless `include_paths` names it.
- **usage_rules reads only the dependencies that a project lists itself.** A trial of the
  rules of `dbus` through ex_dbus finds nothing, and that is not a defect.
- To try the file in a project, commit it first: a git dependency takes the commit.

## Order and checks

12.1 and 13.1 are independent. 12.2 once 12.1 is merged; 12.3 once 12.1 and 10.5 are.
13.2 once 13.1, 8.24 and 11.5 are.

Before a task is done:

- in erlang-dbus, `make checks`, `make tests`, `dbus-run-session -- rebar3 ct` with no
  suite skipped, `make package`, and `make rules` from 12.1;
- in ex_dbus, `mix compile --warnings-as-errors`, `mix format --check-formatted`,
  `dbus-run-session -- mix test` with no test excluded, `mix credo --strict`,
  `mix dialyzer` and `mix docs --warnings-as-errors`.

## When the workstreams are done

- `docs/coding-agents.md` stays in each repository, in the present tense.
- `docs/plans/usage-rules.md` goes, and what links to it is corrected.
- The rows of the two workstreams stay in the `draft-issue` skill: their numbers are used.
- This skill goes. "A change of the public API changes the rules" is in `CLAUDE.md` by then,
  from 12.1.
