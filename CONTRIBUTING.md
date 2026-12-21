# Contributing

How the work of erlang-dbus and of ex_dbus, its Elixir layer, is filed,
numbered, taken and closed. Both repositories are public, and this page is
for whoever works on them: a contributor, or a coding agent in their
session. The maintainer's sessions follow it too.

The code's own rules are in [CLAUDE.md](CLAUDE.md): the layers, the tests,
the commands, the conventions of the code.

## Where an issue goes

**An issue is filed in the tracker of the repository that does the work:**
[jeanparpaillon/erlang-dbus](https://github.com/jeanparpaillon/erlang-dbus/issues)
for the protocol library,
[jeanparpaillon/ex_dbus](https://github.com/jeanparpaillon/ex_dbus/issues)
for the Elixir layer.

- ex_dbus is a fork, and `gh` run inside it has no default repository: it
  may offer the upstream, `mpotra/ex_dbus`. Nothing is filed there: every
  `gh` call names `-R jeanparpaillon/<repository>`.
- A number alone is ambiguous across the two. Outside its own tracker, an
  issue is written `jeanparpaillon/ex_dbus#2`. Parent and blocked-by links
  cross the two repositories.
- The issues of ex_dbus were moved from erlang-dbus on 2026-12-18 and took
  new numbers. The old URLs redirect; `gh` does not find the old numbers.
- Every issue is on the maintainer's board `v1` (number 14 of
  `jeanparpaillon`), whatever its type. The board is private: a contributor
  who cannot add to it leaves that to the maintainer.
- Write for a reader who was not there: no link to a private page.

Work comes as a **story**, cut into **features**, each cut into **tasks**;
a **bug** is beside them ([A bug](#a-bug)). A story and a feature have no
number. A feature closes when its *Done when* holds, not when its tasks are
closed.

## How a task is numbered

A task is `<workstream>.<n>`, and its number starts the title of its issue:
`7.11 — A caller allows interactive authorization, and a service reads it`.
A workstream belongs to one repository; the two are numbered together.

| Workstream | Repository |
|---|---|
| 6 — Testing | erlang-dbus |
| 7 — Serving objects | erlang-dbus |
| 8 — ex_dbus: server API | ex_dbus |
| 9 — Example application | erlang-dbus |
| 10 — Releasing | erlang-dbus |
| 11 — ex_dbus: client API | ex_dbus |
| 12 — Usage rules | erlang-dbus |
| 13 — ex_dbus: usage rules | ex_dbus |
| 14 — Documentation | erlang-dbus |
| 15 — Performance | erlang-dbus |

- Numbers 1 to 5 were used before this table and are recorded nowhere: they
  are not reused.
- A new workstream takes the next free number and a row here. An ex_dbus
  workstream is named `ex_dbus: <subject>`.
- The next task of a workstream is one above the highest in use, among the
  issues of its repository and the drafts of `docs/issues/`.

## The draft of a task

A task is written as a draft before it is filed: `docs/issues/<number>.md`
in erlang-dbus, the number with underscores (`docs/issues/7_11.md`),
whichever repository does the work. It links to its design document and
does not repeat it. It is removed once filed: the issue is the record.

```markdown
# 7.11 — <title, phrased as the outcome>

**Workstream:** 7 — Serving objects
**Context:** [docs/serving-objects.md](https://github.com/jeanparpaillon/erlang-dbus/blob/master/docs/serving-objects.md) §2
**Requires:** [7.10] [ex_dbus:8.25]
**State:** draft
**Repository:** ex_dbus
**Labels:** <label>
**Milestone:** <milestone title>
**Parent:** <the URL of the feature's issue>

## What

The problem, why it matters, what is deliberately out of scope.

## Checklist

- [ ] Concrete steps, naming modules and functions.

## Acceptance

- [ ] Observable results that prove the task is done.
```

- The first line, less `# `, is the title of the issue.
- `Workstream:` and `Context:` are required. A header line is
  `**<Key>:** <value>`, each on its own line, before the first `## ` line;
  a key that is not one of these is a mistake, not a comment: `**Label:**`
  would file an issue without its label.
- `Context:` is copied into the issue as written: cite a document by its
  GitHub URL, on `master` for erlang-dbus and `dev` for ex_dbus
  (`https://github.com/jeanparpaillon/ex_dbus/blob/dev/docs/api-design.md`).
  The D-Bus specification is cited by section name, as the code comments do
  (`docs/specifications.html` §Header Fields).
- `Requires:` lists what must be done first, in brackets: a task, `[7.10]`
  in either repository, `[ex_dbus:8.25]` with its repository; or an issue
  without a number, a bug for one, by its reference, `[#117]`,
  `[ex_dbus#59]` or `[jeanparpaillon/ex_dbus#59]`. Each becomes a blocked-by
  link. `none — <reason>` when there are none.
- The optional lines, each at most once:
  - `Type:` is `Task` or `Bug`; without it, `Task` ([A bug](#a-bug)).
  - `Repository: ex_dbus` for a task that ex_dbus does; without it, the
    issue is filed in erlang-dbus.
  - `Labels:` is a list separated by commas, and `Milestone:` a title: both
    must exist in the repository the issue goes to.
  - `Parent:` is the feature the task belongs to.
  - There is no `Board:` line: every issue goes to the board v1.
- The issue's body is `## Workstream: <value>`, `## Context: <value>`, an
  empty line, then the draft from its first `## ` line. The other header
  lines are not copied: they are set on the issue.
- A line of code is cited by a permalink, with the commit's hash: a link on
  a branch moves with the next commit.

### What Acceptance names

The check that proves the task done, as a command that someone else can run:

- in erlang-dbus, a Common Test case, a PropEr property at a given `-n`,
  an EUnit test. The suites that need a bus **skip** without one, unless
  `CI` is set: write the run as `CI=1 dbus-run-session -- rebar3 ct --suite …`
  ([CLAUDE.md](CLAUDE.md), "Commands");
- in ex_dbus, an ExUnit test, with a private `dbus-daemon` for anything
  that crosses the bus;
- a check that needs the maintainer (a real desktop, an approval) says so:
  the task is closed after their yes.

## A bug

A bug is an issue of the type `Bug`, with the label `bug`: what the code
does that it should not. Its draft is a task draft with a `**Type:** Bug`
line, in one of two forms:

- **Numbered**, when it is planned work of a workstream, as 6.9 to 6.12:
  found while planning, or fixed as a step of a workstream's plan. Its
  draft is a task draft in all else: `docs/issues/<number>.md`, its
  number, its `Workstream:` and its `Context:`.
- **Without a number**, when it is filed as it was found, as #117. Its first
  line is `# <title>`, it has no `Workstream:` line, and its `Context:` is
  optional. Its file is `docs/issues/bug_<words>.md`, a few words of its
  title in lower case, joined by `_`; `Repository: ex_dbus` for a bug of
  ex_dbus, as for a task.

```markdown
# <what goes wrong, as it is seen>

**Type:** Bug
**Context:** <the design document of the code, by its GitHub URL, if there is one>
**Requires:** <none — or the task or issue it waits for>
**Labels:** bug

## What

What happens, and why it matters: the code that does it, by a permalink.

## To reproduce

The steps, and the version or the commit they were seen on.

## Expected

What should happen instead, and what is out of reach of a fix.

## Acceptance

- [ ] The test that fails before the fix and passes after it, by its name.
- [ ] The checks of the repository.

Found while <the task, the review or the use that found it>.
```

- A *Checklist* goes before *Acceptance* when the fix is known.
- A bug found while doing a task, and fixed in that task's commits, has no
  issue: the message of the commit says what was wrong. One that is not
  fixed there gets its issue, filed before the task is closed.
- A bug without a number is filed once: look for its title before filing
  it. One that comes back after its fix is filed again under a title of its
  own, which names the first.
- The issue's body of a bug without a number has no `## Workstream:` line,
  and a `## Context:` line only when it has a context.

## Filing a draft

A draft is filed when the maintainer asks, in dependency order: a task is
filed after the tasks it requires.

The maintainer's sessions file it with their tool, which checks the draft
first. By hand, with `gh`:

1. `gh issue create -R jeanparpaillon/<repository> --type Task`, or
   `--type Bug` for a bug, with the draft's title; a body of the
   `## Workstream:` and `## Context:` lines, an empty line, then the draft
   from its first `## ` line (a bug without a number: [A bug](#a-bug)); and
   `--label`, `--milestone`, `--parent` and `--blocked-by` for the optional
   lines and `Requires:`. Each label and milestone must exist first.
2. `gh project item-add 14 --owner jeanparpaillon --url <the issue's URL>`.
3. `git rm` of the draft, committed.

## Taking a task, closing it

**When you start on an issue, assign it**, and move its card to *In
progress* on the board v1, before the first change. The maintainer's
sessions take it with their tool, which does both and refuses an issue that
someone holds already. By hand:

```sh
gh issue edit <n> -R jeanparpaillon/<repository> --add-assignee @me
```

If it is already assigned, someone else may hold it: ask first.

**The commit that finishes the task closes the issue.**

- **erlang-dbus**: `Closes #NN` on a line of its own at the end of the
  commit message. GitHub closes the issue once the commit reaches `master`.
- **ex_dbus**: the work is on `dev`, which reaches `main` through a pull
  request that the maintainer opens. A closing keyword acts only from
  `main`, so it would wait for that merge: write `Part of #NN`, push, then
  close by hand,
  `gh issue close NN -R jeanparpaillon/ex_dbus --comment "Done in <commit URL>"`.
- Only the commit that completes the task closes it. An earlier commit of
  the same task says `Part of #NN`, so that a push does not close it half
  done.
- **A bug is closed by the commit that fixes it**, as a task is. A task
  planned to fix a bug names it in its *What*, and its commit closes both:
  `Closes #NN` once for each.
