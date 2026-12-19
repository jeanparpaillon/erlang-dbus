# A coding agent writes for the version of dbus or ex_dbus that a project depends on

**Repositories:** erlang-dbus, ex_dbus
**Feature:** [erlang-dbus#112](https://github.com/jeanparpaillon/erlang-dbus/issues/112)
**State:** agreed on 2026-12-19

## 1. Goal

A developer gives their coding agent the rules of the version they depend on, with
[usage_rules](https://usage-rules.hexdocs.pm/readme.html) or by hand. Both packages have an
older version on Hex with another API, which is the one an agent knows.

Out of scope: a dependency on usage_rules in either repository (§5), and publishing
ex_dbus.

## 2. Model

- **Decided: each package ships one `usage-rules.md`**, without sub-rules nor skills.
- **Decided: the two files stand alone.** usage_rules reads only the dependencies that a project
  lists itself, so who depends on ex_dbus alone does not get the rules of `dbus`. Those of ex_dbus
  say what their reader needs to know of values and types, and do not send them to the other file.
  Those of `dbus` do not name ex_dbus.
- **Decided: the file is a page of HexDocs**, in both. It is then checked by ex_doc, as the
  documentation is.
- **Decided: its code is run or compared by a test**, in both: neither ex_doc nor usage_rules reads
  a block of code.
- **Public API, processes, wire:** nothing changes, in either.

## 3. Per repository

| Repository | Does | Design | Tasks |
|---|---|---|---|
| erlang-dbus | The rules of `dbus`, in the package that rebar3 builds; a check, since `rebar3 ex_doc` does not fail on a warning | [coding-agents.md](../coding-agents.md) | 12.1 to 12.3 |
| ex_dbus | The rules of the three layers and of the client; `mix docs --warnings-as-errors` in CI | [coding-agents.md](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/coding-agents.md) | 13.1, 13.2 |

## 4. Order

There is no chain: nothing in ex_dbus waits for erlang-dbus, and its `mix.lock` does not move.

```text
erlang-dbus   12.1 → 12.2
              12.1 + 10.5 → 12.3
ex_dbus       13.1
              8.24 + 11.5 → 13.2
```

12.1 and 13.1 can start now, and in parallel. 12.1 comes first if one has to: it is the one that a
release waits for, 1.0.0.

## 5. Decided on review

On 2026-12-19:

1. **ex_dbus does not use usage_rules for itself.** `dbus` is its only dependency at run time, so one
   line in a `CLAUDE.md`, `@deps/dbus/usage-rules.md`, does the same without igniter, req and what
   they bring.
2. **One feature in erlang-dbus is the parent of the tasks of both trackers**, under neither story:
   that of 1.0.0 does not wait for ex_dbus. The tasks 12.1 to 12.3 take the milestone
   `release-1.0 2: stable`.
