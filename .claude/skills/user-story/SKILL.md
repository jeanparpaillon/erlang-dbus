---
name: user-story
description: Use when given a user story, use case, developer need or idea for erlang-dbus or ex_dbus ("as an Elixir developer exposing a service, I want…", "an application should be able to…", an epic, a roadmap item) to break down into features, before any feature is planned. Looks up what is built, in progress, planned or missing in the docs, the code and the issues of both repositories; finds the shortest path to an MVP, then the milestones after it; and files the result as GitHub issues, in the tracker of the repository whose outcome each is - one story, its features as sub-issues with blocked-by links, labels and milestones - each a high-level plan that plan-feature and draft-issue later split into technical tasks. Not for a single feature (plan-feature) or a single task (draft-issue).
---

# Breaking a user story into features

Kept in erlang-dbus, the hub of the two repositories. ex_dbus holds no copy
and no link: from there, read this file in
`../erlang-dbus/.claude/skills/user-story/`. Paths below are from the root of
the repository the session runs in; the other checkout is beside it
(`../ex_dbus`, `../erlang-dbus`).

| Step | Skill | From → to |
|---|---|---|
| **1** | **`user-story`** | **a story → features, ordered, in milestones (issues)** |
| 2 | `plan-feature` | one feature → its design and task list (each repository's `docs/`) |
| 3 | `draft-issue` | one task → one issue |

This step decides **what** and **in which order**. It names no module, chooses
no callback, and gives no workstream or task number: those are steps 2 and 3.
Nothing is created on GitHub before the user agrees to the breakdown (§5).

## 1. Pin the story down

Write it in one sentence, then as a path:

> As a **\<persona\>**, I want **\<capability\>**, so that **\<outcome\>**.

- **Persona:** who writes the code that gets the outcome.

  | Persona | Uses |
  |---|---|
  | The Elixir developer exposing a service | ex_dbus, server side |
  | The Elixir developer calling a service | ex_dbus, client side |
  | The Erlang developer | erlang-dbus directly |
  | The maintainer | both repositories: releases, CI, contributors |

  A story with two personas has one who gets the outcome; the other is a step
  in the path.
- **Vocabulary**, as `../ex_dbus/docs/api-design.md` uses it: a *service* is
  what is on the bus (a name and its objects); a *server* is the process that
  answers for one object; a *contract* is an interface description; a *proxy*
  is the client's side of a remote object.
- **Path:** the 4 to 8 steps the persona goes through, from the trigger to the
  outcome, each with where it happens: the application's code, ex_dbus,
  erlang-dbus, the bus and its peers (`dbus-daemon`, a desktop service,
  `busctl`), or outside (Hex, CI). Every feature is found by walking this
  path, so it comes first.
- **Done:** what one real application will have managed to do. It becomes the
  MVP's test.

Ask the user only what changes the breakdown and what the docs do not answer,
in one round: usually who it is for first, and what is out.

## 2. Look up what exists

For **each step of the path**, find what already carries it. Start with the
docs, then check in the code whatever the breakdown will rely on.

| Source | Tells |
|---|---|
| `../erlang-dbus/CLAUDE.md` | the layers, the delivery model, and "Not implemented" with its issues |
| `../erlang-dbus/docs/*.md` | design rationale; `arch.md`'s module list is out of date, its Transport section is not |
| `../ex_dbus/docs/api-design.md` | the server-side design: its decisions, its features (F1.1…), its prior art |
| `../erlang-dbus/docs/plans/*.md`, `docs/issues/*.md` | designed work and drafts not yet filed |
| `.claude/skills/*/SKILL.md`, "Decided, not to reopen" | decisions the story must live with |
| Both trackers, open **and closed** | work under way, done or dropped, in each repository |
| `../erlang-dbus/docs/specifications.html` | what the protocol requires of the step |

```sh
for r in erlang-dbus ex_dbus; do
  gh issue list -R jeanparpaillon/$r --state all --limit 50 \
    --search "<keywords>" --json number,title,state \
    --jq ".[] | \"$r#\(.number) [\(.state)] \(.title)\""
done
```

Give each step one status, with its evidence (a doc section, an issue, a
file):

- **Built**: works in the code today, on `master` of erlang-dbus or `next` of
  ex_dbus. Confirm it there; a doc or a closed issue alone is not proof, and
  neither is the code of `main` in ex_dbus.
- **In progress**: open issues cover it. They are linked, never filed again.
- **Planned**: designed in a doc, with no issue yet. The feature cites the
  design and does not redo it.
- **Missing**: nothing. Say what you searched for.
- **Refused**: a decision rules it out. Tell the user; do not plan around it.

A doc the code contradicts is reported to the user, not trusted.

## 3. Cut into features

A feature is **a gap in the path turned into something a developer can write
and run**.

- **Vertical.** "A server answers a method call from `busctl`", across the
  contract, the server and the service. Never "the contract DSL", "the
  dispatcher": a layer is a task, not a feature. A design doc may list its
  work by layer (the stages of `api-design.md` do); the features of a story
  are cut again, by outcome.
- **Sized for one `plan-feature` run**: roughly 3 to 10 tasks. Bigger, cut it
  by outcome; a single task is a line in another feature.
- **Dependent only where it must be.** B is blocked by A when B cannot be
  *used or tested* without A, not because A comes first on the path. Draw the
  graph; a straight chain usually means layers in disguise. No cycles.
- **Enablers are the exception.** Work with no visible outcome (a test harness
  on a private `dbus-daemon`, a missing builder in erlang-dbus) is its own
  feature only when several features need it. Otherwise it belongs to the
  first feature that needs it.
- A story that yields one feature is a feature: say so and go to
  `plan-feature`.

## 4. Shortest path to the MVP, then milestones

**The MVP is the smallest set of features with which one real application
reaches the outcome once, from end to end**, against a real bus. For each
feature, ask: *without it, can they still get there, even awkwardly?* If yes,
it is not in the MVP.

Ways to shorten the path, cheapest first:

1. Use what is built, even if it fits imperfectly.
2. Let the application do a step by hand: build a message with `DBus.Message`,
   write the introspection XML itself, call `RequestName` directly.
3. Serve one bus (the session bus), one transport (`unix:`), one side (server
   **or** client), one object at a fixed path.
4. Leave out `ObjectManager`, subtrees, generated callbacks, name queueing and
   anything that only saves typing.

What is **not** cut to go faster, because it costs more later or breaks a rule
of the project (`plan-feature` §1):

- **the wire**: what is sent conforms to the specification, and an unhandled
  call gets an error reply rather than silence;
- **the delivery model**: no application code in a process that dispatches for
  others, no RPC inside a proxy's loop;
- **the layer boundary** (`../ex_dbus/docs/api-design.md`, "Scope of the two
  repositories"): erlang-dbus never names ex_dbus and knows no contract;
  ex_dbus has no protocol mechanics of its own, and waits for erlang-dbus
  rather than working around it;
- **a test against a real `dbus-daemon`** for every outcome, run by CI;
- **names that are published**: an export of erlang-dbus that 1.0.0 will
  freeze is designed, not improvised.

List the shortcuts taken: each one is a candidate for a later milestone.

**After the MVP**, each milestone adds **one outcome** that can be stated in a
sentence and released alone. Order them by what the persona gains, and bring
forward whatever could prove the story wrong. Two or three are enough;
anything vaguer goes in the story's *Later* list, with no issue.

These milestones are the story's own. A release (`1.0.0` of erlang-dbus) is a
tag, not a story milestone: say if the MVP competes with one under way.

## 5. Show the breakdown, and stop

In the conversation, before writing any issue:

1. the story and its path, one line per step with its status and evidence;
2. the features: name, repositories reached, blocked by, milestone;
3. the dependency graph (Mermaid or indented text), the MVP marked;
4. what was left out of the MVP, and the shortcut that replaces it;
5. the labels and milestones to create, and the open questions.

The user cuts, moves and renames here. Go on once they agree.

## 6. Write the drafts

In `../erlang-dbus/docs/issues/<slug>/`: `00-story.md`, then one file per
feature in dependency order (`01-<name>.md`…). It is a staging area: never
committed, removed once filed. The first line is the title, the rest is the
issue's body.

**The story**, `# Story: <capability, from the persona's side>`:

```markdown
As a <persona>, I want <capability>, so that <outcome>.

## Path

| Step | Where | Status | Evidence |
|---|---|---|---|

## MVP

Done when: <one real application has…>.
Shortcuts: <what is done by hand or left out, and which milestone lifts it>.

## Milestones

1. **<slug> 1: MVP**: <outcome>
2. **<slug> 2: <name>**: <outcome>

## Later, and out of scope

## Open questions
```

**A feature**, `# <what the persona can do afterwards>`, with no number in
front (dotted numbers are tasks):

```markdown
## Outcome

Who can do what that they could not do before, and which step of the path it
carries.

## Today

What exists to build on, with links; what is missing.

## Scope

In: … Out: … (and the feature or milestone that takes it)

## High-level plan

- [ ] 3 to 8 steps in order, each an intermediate result with the repository
      that carries it. Each becomes one or more technical tasks.

## Constraints and open questions

The specification's requirements, the delivery model, what erlang-dbus lacks,
public names; what `plan-feature` has to decide.

## Done when

- [ ] What someone can be shown, without reading the code: a `busctl` call
      answered, an icon in a tray, a test under `dbus-run-session`.

## Next

Plan with `plan-feature`, then file the tasks with `draft-issue`, each with
this issue as its parent. This issue closes when *Done when* holds, not when
its tasks are closed.
```

- A reader who was not in the conversation must be able to start
  `plan-feature` from the issue alone. Both repositories are public: nothing
  private, in the text or behind a link.
- A story that already has a design doc (`api-design.md` is one) cites it and
  does not copy it.
- Links are full GitHub URLs, on branch `master` for erlang-dbus and `next` for ex_dbus
  (`https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/api-design.md`):
  relative ones do not resolve in an issue.
- Dependencies, milestone and labels are GitHub fields (§7), not repeated in
  the body, where they would go stale.

## 7. File the issues

**Each in the tracker of the repository whose outcome it is** (`draft-issue`
§1): `jeanparpaillon/ex_dbus` for a story or a feature of the Elixir layer,
`jeanparpaillon/erlang-dbus` for one of the protocol library. A feature that
both carry goes where its outcome shows. Parent and blocked-by links cross the
two repositories. Labels and milestones do not: each belongs to one
repository, and is created in every one that has a feature of the story.

| Field | Story | Feature |
|---|---|---|
| Label `user story` | yes | no |
| Label `story:<slug>` | yes | yes |
| Type | none | `Feature` |
| Milestone | none: it spans them all | `<slug> 1: MVP`, `<slug> 2: <name>`… |
| Parent | none | the story |
| Blocked by | none | features, and open issues |

Labels and milestones must exist first. List them, and create only what is
missing:

```sh
R=jeanparpaillon/ex_dbus   # or erlang-dbus: run it for each one concerned
gh label list -R $R --limit 100
gh api "repos/$R/milestones?state=all&per_page=100" --jq '.[].title'

gh label create "user story" -R $R --color 0E8A16 --description "A story, parent of its features"
gh label create "story:<slug>" -R $R --color C5DEF5 --description "<the story, in a few words>"
gh api "repos/$R/milestones" -f title="<slug> 1: MVP" -f description="<its outcome>"
```

Then the story, and the features **in dependency order**, keeping each URL
that `gh` prints for the next ones. Set `R` before each `$new`, to the
repository that issue goes to, and name an issue of the other one by its URL in
`--parent` and `--blocked-by`. Do not look an issue up by search right
after filing it: the index lags and the link is missed.

```sh
D=../erlang-dbus/docs/issues/<slug>
new="gh issue create --body-file -"
title() { sed -n '1s/^# //p' "$f"; }   # the draft's first line
body() { tail -n +2 "$f"; }            # the rest of it

f=$D/00-story.md
story=$(body | $new -R $R --title "$(title)" --label "user story,story:<slug>")

f=$D/01-<name>.md
f1=$(body | $new -R $R --title "$(title)" --type Feature --parent "$story" \
  --label "story:<slug>" --milestone "<slug> 1: MVP")

f=$D/02-<name>.md
f2=$(body | $new -R $R --title "$(title)" --type Feature --parent "$story" \
  --label "story:<slug>" --milestone "<slug> 1: MVP" \
  --blocked-by "$f1,https://github.com/jeanparpaillon/erlang-dbus/issues/50")

# Every issue filed goes into the project v1 (`draft-issue` §1).
for u in "$story" "$f1" "$f2"; do
  gh project item-add 14 --owner jeanparpaillon --url "$u"
done
```

- Keep it in one shell call, or write the URLs down: variables do not survive
  to the next one. If a call fails halfway, carry on from the first issue not
  filed; running it all again makes duplicates.
- The commands of `draft-issue` §4 are not used here: they read task drafts
  (workstream, dotted numbers). Its notes on the project do apply: what `14`
  is, the `project` scope of the token, and the status the project sets by
  itself.
- The commands above use no positional shell parameters, and none must be
  added: when this skill is run with arguments, they are replaced by the
  arguments' words.

## 8. Verify and hand over

- `gh issue view <story URL>` shows every feature as a sub-issue; each feature
  has its milestone, labels and blockers.
- Remove `../erlang-dbus/docs/issues/<slug>/`, from a shell that is not inside
  it.
- Report: the story's URL, the features by milestone with their URLs, the ones
  that can start now (nothing blocks them), the open questions, and any doc
  found out of date.
- Next is `plan-feature` on the first unblocked feature of the MVP. **Plan one
  milestone at a time**: what the MVP teaches changes the next one.

**When a story comes back** (a milestone is done, or the user changes it): run
§2 again on the remaining steps, then edit the existing issues. Do not file a
second story.
