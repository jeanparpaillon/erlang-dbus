---
name: plan-feature
description: Use when asked to plan, design or scope a feature of erlang-dbus (the Erlang D-Bus library, Hex package dbus) or ex_dbus (the Elixir layer on top of it: DBus.Interface, DBus.Server, DBus.Service, proxies) before any task is drafted, especially one that may touch both. Gives the layers, the delivery model and the decisions to check the feature against, where its plan goes (each repository's docs/, erlang-dbus docs/plans/ when it spans both), and how the plan hands over to draft-issue.
---

# Planning a feature

Kept in erlang-dbus, the hub of the two repositories. ex_dbus holds no copy
and no link: from there, read this file in
`../erlang-dbus/.claude/skills/plan-feature/`. Paths below are from the root
of the repository the session runs in; the other checkout is beside it
(`../ex_dbus`, `../erlang-dbus`).

| Step | Skill | From → to |
|---|---|---|
| 1 | `user-story` | a story → features, ordered, in milestones |
| **2** | **`plan-feature`** | **one feature → its design and task list** |
| 3 | `draft-issue` | one task → one issue |

Planning is **phase one**: it decides what the feature is, which repository
and layer carry it, what changes in the public API, and in which order. It
writes design, never code and never issue drafts. **Phase two** is the
`draft-issue` skill, one draft per task of the plan. Do not start phase two
until the user has reviewed the plan.

## 1. The project, as a planner must see it

Read the current text before relying on any of this: it summarises, the
sources below decide.

### Two repositories

```text
erlang-dbus  ←  ex_dbus
```

- **erlang-dbus**: the D-Bus protocol in Erlang, Hex package and OTP
  application `dbus`, built with rebar3. Default branch `master`, a rewrite
  whose first version is 1.0.0. Its guide is its `CLAUDE.md`. It knows nothing of ex_dbus
  or of Elixir.
- **ex_dbus**: the Elixir layer, modules `DBus.*`, built with mix. Work is on
  branch `next`; `main` is the old code, and `next` reaches it through a pull
  request that the user opens. It depends
  on `dbus` from Hex, `{:dbus, "~> 1.0"}`: what is on erlang-dbus `master`
  reaches it once it is published. It is a fork: `mix.exs` still names the upstream as source and
  maintainer, and publishing it is undecided.
- Both are public.

### The layers

erlang-dbus, bottom up, each knowing only the one below (`CLAUDE.md`,
"Architecture"): address, transport (client only: nothing listens),
authentication, wire format, connection, proxy, and `dbus:start_link/1,2` as
the entry point.

ex_dbus, on top: Elixir wrappers of those modules (`DBus`, `DBus.Connection`,
`DBus.Proxy`, `DBus.RPC`), the message builder (`DBus.Message`), the bus proxy
(`DBus.Bus`), and the server side, whose target is three layers
(`../ex_dbus/docs/api-design.md`):

| Layer | Module | Holds |
|---|---|---|
| Contract | `DBus.Interface` | methods, properties, signals; no path, no handler |
| Server | `DBus.Server` | handlers and state of one exported object |
| Service | `DBus.Service` | bus, well-known name, object tree |

### How a message reaches a process

From erlang-dbus's `CLAUDE.md`; most designs that fail, fail here.

- A **reply** goes to the process that called `dbus_connection:send/2`. An RPC
  therefore runs in the process that waits for the answer, never inside a
  proxy.
- **Everything else** (signals, incoming calls) goes to every process that
  subscribed to the connection, with no filtering by path, interface or
  member.
- Names, paths, interfaces and members are binaries. A body with one argument
  decodes to the bare value, not a 1-tuple.

### Decided, not to reopen

- erlang-dbus is a client of a bus: no listening transport, no `unixexec:`
  (`docs/arch.md`, Transport).
- PropEr stays in the `test` profile: it is GPL-3.0, the application is
  Apache-2.0.
- ex_dbus's server-side API (`../ex_dbus/docs/api-design.md`, "Decisions"):
  generic `handle_method/4` first, generated callbacks later as macros on top
  of it; one process per exported object; the contract is `DBus.Interface`,
  and `DBus.Schema` and `DBus.Router` are removed with no compatibility layer.
- **The boundary** (`../ex_dbus/docs/api-design.md`, "Scope of the two
  repositories"): erlang-dbus is the protocol and its surface API for
  developers writing a proxy, and knows nothing of what an interface contains.
  ex_dbus is the Elixir wrappers of that API and the DSL on top, and has no
  protocol mechanics of its own.
- **Standard interfaces**: `Introspectable`, `Properties` and `ObjectManager`
  need a contract and are ex_dbus's. `Peer` needs none and is erlang-dbus's.
- **Protocol mechanics first**: a mechanism the DSL needs and erlang-dbus
  lacks (routing a call to one object, building a signal) is added to
  erlang-dbus, and ex_dbus waits for it. ex_dbus keeps no dispatcher or
  message builder of its own: `DBus.Message` wraps erlang-dbus's builders.

### What is not there

erlang-dbus's `CLAUDE.md` lists what it does not implement, each with its
issue. Read that list rather than a copy here, and check `src/`: when a
document and the code disagree, the code is right, and the difference is
reported to the user.

## 2. Load context

Before proposing anything:

- `CLAUDE.md` of erlang-dbus, and in the repository the feature reaches: its
  `docs/` for the area, whole sections.
- `../ex_dbus/docs/api-design.md` when the feature is one of its features
  (F1.1…): the plan implements the design, and says so where it departs.
- **The code, not only the docs**: the modules the feature reaches, their
  exports and callbacks, and their tests.
- **The specification**: the section that governs the feature, in
  `docs/specifications.html` (erlang-dbus), cited by section name.
- **Open work**: each repository has its own tracker. With the `the-loop`
  MCP server (the maintainer's, project `dbus`), ask it first:
  `workstreams(project: "dbus")` for the workstreams with open tasks and the
  skill of each, `tasks(project: "dbus", query: "<keywords>", state: "all")`
  for the issues of both trackers whose title has those words. Then, or
  without it, search both:

  ```sh
  for r in erlang-dbus ex_dbus; do
    gh issue list -R jeanparpaillon/$r --state all --limit 50 \
      --search "<keywords>" --json number,title,state \
      --jq ".[] | \"$r#\(.number) [\(.state)] \(.title)\""
  done
  ls ../erlang-dbus/docs/issues ../erlang-dbus/docs/plans 2>/dev/null
  ```

  A feature overlapping an open workstream is planned as an extension of it,
  with that workstream's numbers.
- **Prior art**, when the feature is an API: how two or three other
  implementations do it (sd-bus, GDBus, zbus, dbus-fast, python-sdbus, rebus).
  Look it up in their current documentation or source; do not answer from
  memory. `../ex_dbus/docs/api-design.md` ends with a first survey.

Ask the user about scope only where the code and docs cannot answer, in one
round, before writing.

## 3. Check the feature against the model

Answer each, in the plan, with a decision or an open question:

1. **Repository and layer.** Protocol mechanics (messages, marshalling,
   connection, delivery, routing, `Peer`) are erlang-dbus's. The contract DSL,
   servers, services, the contract-based standard interfaces and typed proxies
   are ex_dbus's. Which layer of which repository, and does it stay within
   what that layer may know?
2. **Specification.** What the specification requires, allows and forbids
   here; what peers in the field do that it does not say (Qt and KDE
   services: #43, #44).
3. **Public API.** New or changed exports, callbacks, options, and the shapes
   of the messages a process receives. In erlang-dbus, is it breaking, before
   or after 1.0.0? In ex_dbus, what is removed outright?
4. **Processes and delivery.** Which process sends, which one receives the
   reply, what blocks while it waits, who supervises whom. What a slow or
   crashing handler does to its neighbours.
5. **Wire.** Signatures and types on each side of the boundary, variants,
   file descriptors (`guides/guide.md`, "File descriptors").
6. **The chain.** Does ex_dbus need something erlang-dbus lacks? Then the
   erlang-dbus task comes first, **a version with it is published on Hex**
   (`docs/releasing.md` §3.8, the maintainer's), and the ex_dbus task that
   needs it asks for that version in `mix.exs`. On an older one, an option
   that `dbus` does not know is ignored without a word.
7. **Failure.** No bus, a refused name, a name lost, a peer that never
   replies, an error reply, a call flagged `NO_REPLY_EXPECTED`, a connection
   that dies with calls pending.
8. **Tests and docs.** Which kind of test proves it. erlang-dbus: inline
   EUnit, PropEr properties, Common Test against a real `dbus-daemon`
   (`CLAUDE.md`, "Tests"). ex_dbus: ExUnit, with a private `dbus-daemon` for
   anything that crosses the bus. Documentation is `-doc` and `@doc`, and CI's
   checks pass (§5).

Reject or flag a design that breaks §1 (erlang-dbus naming ex_dbus, a
listening transport, an RPC made inside a proxy's loop, application code run in
the service process, a contract-based standard interface put in erlang-dbus,
a protocol mechanism put in ex_dbus) rather than planning around it silently.

## 4. Write the plans

### One repository: `docs/<topic>.md`

The design of the feature in the repository that carries it: a new doc, or a
new section in the existing doc of the area.

- The *why* and *how*: modules, functions, callbacks, processes, tests.
- A link to the other repository, or to a line of code, is a GitHub URL on
  branch `master` for erlang-dbus and `next` for ex_dbus
  (`https://github.com/jeanparpaillon/erlang-dbus/blob/master/docs/arch.md`),
  never a relative link out of the repository.
- **Ends with a task list**: dotted numbers in the feature's workstream
  (`draft-issue` §2, "Workstreams and numbers"), one line each, an outcome,
  and what it requires. This list is the input of phase two; it is not a set
  of drafts.

### Both repositories: erlang-dbus `docs/plans/<slug>.md`

Only when the feature needs tasks in both. Each repository still gets its own
doc for its part, as above. Fixed outline:

```markdown
# <Feature, as an outcome>

**Repositories:** erlang-dbus, ex_dbus
**Feature:** <repository>#<feature issue>
**State:** proposed

## 1. Goal

What a developer can do afterwards; what is out of scope.

## 2. Model

The answers of the check in §3 of the skill, each as **Decided:** or **Open:**.

## 3. Per repository

One subsection per repository: what it does, a link to its doc (GitHub URL),
its tasks by number once known.

## 4. Order

The chain (erlang-dbus on `master`, then a version on Hex, then the requirement
in ex_dbus's `mix.exs`),
and what can run in parallel.

## 5. Open questions
```

When every task is closed, the repositories' docs say everything that lasts:
the plan is removed.

## 5. Verify and hand over

- Every relative link in the docs written resolves inside its repository, and
  every link to the other repository is a GitHub URL.
- The plan names the checks a task must pass: in erlang-dbus `make checks` and
  `make tests`, with `dbus-run-session -- rebar3 ct` for the suites that need
  a bus; in ex_dbus `mix compile --warnings-as-errors`, `mix test`,
  `mix credo --strict` and `mix dialyzer`.
- Report: the repositories touched, the decisions made, the open questions,
  the files written, and the ordered task list.
- **Do not commit unless asked.**
- Phase two, once the user agrees: for each task, in the order of the plan,
  the `draft-issue` skill. A draft's `**Context:**` cites the plan doc; the
  tasks it depends on are in its `Requires:`. File them in that order, so each
  requirement exists.
