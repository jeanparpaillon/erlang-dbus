---
name: draft-issue
description: Use when planning a task for erlang-dbus or ex_dbus, writing an issue draft in erlang-dbus docs/issues/, or filing one as a GitHub issue with gh - and when starting work on a filed issue or closing it from the commit that finishes it (Closes #NN, Part of #NN). Gives where issues go (the tracker of the repository that does the work, jeanparpaillon/erlang-dbus or jeanparpaillon/ex_dbus), the draft's fixed format, the workstream numbers, the workstream skill to create or update once the drafts are written, the submit steps, and the steps when a task is taken and when it is done.
---

# Drafting, filing, taking and closing a task

Kept in erlang-dbus, the hub of the two repositories. ex_dbus holds no copy
and no link: from there, read this file in
`../erlang-dbus/.claude/skills/draft-issue/`. Commands below run from the root
of erlang-dbus.

| Step | Skill | From → to |
|---|---|---|
| 1 | `user-story` | a story → features, ordered, in milestones |
| 2 | `plan-feature` | one feature → its design and task list |
| **3** | **`draft-issue`** | **one task → one issue** |

## 1. One tracker per repository

**An issue is filed in the repository that does the work:
`jeanparpaillon/erlang-dbus` or `jeanparpaillon/ex_dbus`.**

- ex_dbus is a fork, and `gh` run inside it has no default repository: it may
  offer the upstream, `mpotra/ex_dbus`. **Every `gh` call names its repository
  with `-R jeanparpaillon/<repository>`**, and nothing is ever filed in the
  upstream.
- A task done in ex_dbus belongs to a workstream whose name starts with
  `ex_dbus:` (§2).
- **A number alone is ambiguous across the two.** Outside its own tracker, an
  issue is written `jeanparpaillon/ex_dbus#2` in an issue or a commit, and
  linked in a doc. Parent and blocked-by links cross the two repositories; an
  issue of the other one is named by its URL.
- The issues of ex_dbus were moved from erlang-dbus on 2026-12-18 and took new
  numbers. The old URLs redirect; `gh` does not find the old numbers.
- **Every issue filed is added to the project `v1`** of the owner of both
  trackers, whatever its type and whichever skill files it (§4 has the command).
- Both repositories are public: code, docs, commit messages, issues and their
  comments. Write a draft for a reader who was not in the session and knows
  nothing outside the two repositories. No link to a private page.

These are settings, and settings change: ask `gh repo view <repo> --json
hasIssuesEnabled,defaultBranchRef` before relying on them.

## 2. Draft

A draft is `docs/issues/<number>.md` in erlang-dbus, named after the task's
dotted number with underscores (`docs/issues/6_6.md` for task 6.6), whichever
repository does the work. It links to its design doc and does not repeat it.
The directory is tracked; a draft is removed once filed, the issue being the
record.

The commands of §4 read the draft line by line, so the format is fixed:

```markdown
# 6.6 — <title, phrased as the outcome>

**Workstream:** 6 — Testing
**Context:** [docs/arch.md](https://github.com/jeanparpaillon/erlang-dbus/blob/master/docs/arch.md) §Transport
**Requires:** [6.5]
**State:** draft
**Labels:** <label>
**Milestone:** <milestone title>
**Parent:** <feature issue's URL>

## What

The problem, why it matters, what is deliberately out of scope.

## Checklist

- [ ] Concrete steps, naming modules and functions.

## Acceptance

- [ ] Observable results that prove the task is done.
```

- The first line is `# <number> — <title>`. That line, minus `# `, becomes the
  issue title, so the number ends up in the title.
- The header lines must start with exactly `**Workstream:** `, `**Context:** `,
  `**Requires:** ` and `**State:** `, each on its own line.
- `**Context:**` is copied into the issue as written, and a relative link does
  not resolve there: cite a doc by its GitHub URL, on branch `master` for
  erlang-dbus and `next` for ex_dbus
  (`https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/api-design.md`).
  The D-Bus specification is cited by section name, as the code comments do
  (`docs/specifications.html` §Header Fields).
- `**Requires:**` lists task numbers in brackets (`[6.5]`). Each becomes a
  blocked-by link to the issue whose title holds that number. Write
  `none — <reason>` when there are none. An issue filed without a number
  (#49, #50, #51) cannot be named there: link it in the body, and add the
  relation after filing (`gh issue edit <n> -R <tracker> --add-blocked-by 50`).
- `**Labels:**`, `**Milestone:**` and `**Parent:**` are optional, each at most
  once, after `State:`. They are not copied into the issue's body: they say
  which flags to pass when the issue is filed (§4). Labels and milestones must
  exist on GitHub. `Parent:` is the feature issue the task belongs to
  (`user-story`).
- Everything from the first `## ` line onward becomes the issue body, with
  Workstream and Context added above it. The other header lines are not
  copied.
- A line of code is cited by a permalink (with the commit's hash), as #49 to
  #51 do: a link on a branch moves with the next commit.
- **Acceptance names the test that proves it**: a Common Test case run under
  `dbus-run-session`, a property at a given `-n`, an ExUnit test. In
  erlang-dbus the suites that need a bus *skip* without one, unless `CI` is set:
  name the run as `CI=1 dbus-run-session -- …` (CLAUDE.md, "Commands").
- Iterate on the draft as much as needed: nothing is filed until it is
  submitted.

### Workstreams and numbers

A task number is `<workstream>.<n>`. A workstream belongs to one repository.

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

- Numbers 1 to 5 were used before this table and are recorded nowhere in the
  repository or the tracker: do not reuse them without asking the user.
- A new workstream takes the next free number, from 7, and a row here. An
  ex_dbus workstream is named `ex_dbus: <subject>`.
- The next task number in a workstream is one above the highest in use, in the
  drafts and in the tracker. The drafts are in `ls docs/issues`. The tracker:

  - **With the `the-loop` MCP server** (the maintainer's, project `dbus`):
    `workstreams(project: "dbus", include_done: true)`, whose column `last` is
    the highest number filed in each workstream, both repositories together.
    It does not know the drafts.
  - **Without it**, a search of the workstream's repository; read the titles,
    the search is loose:

    ```sh
    gh issue list -R jeanparpaillon/<the workstream's repository> --state all --limit 200 \
      --search "6. in:title" --json number,title --jq '.[] | "#\(.number) \(.title)"'
    ```

## 3. Workstream skill

Once the drafts of a batch are written, the workstream gets a skill, so that a
session picking up any of its tasks starts with the context the planning
session had.

- **New workstream:** create `.claude/skills/<name>/SKILL.md` in erlang-dbus,
  `<name>` being the workstream's subject in kebab case, not its number. An
  ex_dbus workstream's skill is kept here too, and is not linked from
  ex_dbus.
- **Tasks added to an existing workstream:** find its skill
  (`grep -l "Workstream <n>" .claude/skills/*/SKILL.md`) and update it. Do not
  create a second skill for the same workstream.

What the skill holds, and what it does not:

- `description:` (frontmatter) says *when* to use it: "a workstream <n> task
  (<name>) in <repository>", then the concepts, modules and functions a
  request would mention. It decides whether the skill loads; make it specific.
- **Read first:** the task (`task("<n>", project: "dbus")` with the
  `the-loop` MCP server, what comes next
  `tasks(project: "dbus", workstream: "<n>", state: "unblocked")`; without it
  `gh issue view <n> -R jeanparpaillon/<repository>`, or
  `docs/issues/<n>_*.md` before it is filed; then §5), the plan and each
  repository's doc, as a table of repository, doc and task numbers. **The code
  wins over a plan** once a task is merged.
- **Never a task's state.** A skill names tasks; whether one is open or done
  is asked when it matters, of `task` with the `the-loop` server and of `gh`
  without it, never written. Rules that depend on a task
  ("7.4 once 7.2 is merged") are not states and stay.
- **Decided, not to reopen:** the plan's settled items and its out of scope,
  one line each.
- **Rules that are easy to break**, per task or per topic. Check them against
  the code while writing; a list the code contradicts is written as "grep for
  it, do not trust the list".
- The order, and the checks before a task is done.
- **When the workstream is done:** what is kept, moved and removed, including
  this skill.
- Pointers, not copies: the skill links the plan and the docs.

## 4. Submit

Submitting is the user's decision: file a draft when they ask, not when it is
written. There is no script: the issue is filed with `gh`, from the root of
erlang-dbus.

```sh
R=jeanparpaillon/erlang-dbus   # or ex_dbus: the workstream's repository (§2)
f=docs/issues/7_1.md
title=$(sed -n '1s/^# //p' "$f")
ws=$(sed -n 's/^\*\*Workstream:\*\* //p' "$f")
ctx=$(sed -n 's/^\*\*Context:\*\* //p' "$f")

# The issue of each Requires: number. Read the titles: the search is loose.
for n in $(sed -n 's/^\*\*Requires:\*\* //p' "$f" | grep -o '\[[0-9.]*\]' | tr -d '[]'); do
  for r in erlang-dbus ex_dbus; do
    gh issue list -R jeanparpaillon/$r --state all --search "\"$n\" in:title" \
      --json url,title --jq ".[] | \"$n: \(.url) \(.title)\""
  done
done

{ printf '## Workstream: %s\n## Context: %s\n\n' "$ws" "$ctx"; sed -n '/^## /,$p' "$f"; } |
  gh issue create -R $R --title "$title" --body-file - --type Task \
    --label "<label>" --milestone "<title>" --parent <feature URL> --blocked-by <URL>,<URL>

# Then add it to the project v1, with the URL the command above printed.
gh project item-add 14 --owner jeanparpaillon --url <issue URL>
```

- `--label`, `--milestone` and `--parent` come from the draft's optional
  lines; leave out the flags it has no line for. The issue types of the
  tracker are `Task`, `Bug` and `Feature`.
- `--blocked-by` takes the issue URLs the loop printed, one per `Requires:`
  entry. A number with no issue stops here: **file dependencies before the
  tasks that need them.**
- Create a missing label or milestone first, and say so:
  `gh label create "<label>" -R $R --description "<what it marks>"`. Each
  repository has its own.
- Keep the URL `gh` prints. Do not look the issue up by search right after
  filing it: the index lags.
- `14` is the number of the project `v1` among its owner's projects, not in
  the repository: `gh project list --owner jeanparpaillon` gives it if it is
  in doubt. The command needs the `project` scope on the token
  (`gh auth refresh -s project`). The project sets the status of the new item
  itself, `Backlog` for an open issue: there is nothing to set.
- Then `git rm` the draft, and commit the removal.
- The commands use no positional shell parameter, and none must be added: when
  this skill is run with arguments, they are replaced by the arguments' words.

## 5. Taking a task, closing it

**When you start on an issue, assign it**, before the first change:

```sh
gh issue edit <n> -R jeanparpaillon/<repository> --add-assignee @me
```

If it is already assigned, another session may hold it: ask before working on
it too.

**The commit that finishes the task closes the issue.**

- **In erlang-dbus:** `Closes #NN` on a line of its own at the end of the
  message, before the `Co-Authored-By:` line. GitHub closes the issue once the
  commit reaches the default branch, `master`.
- **In ex_dbus:** the work is on `next`, which reaches `main` through a pull
  request that the user opens: never push to `main`, and do not open that
  pull request. A closing keyword acts only from the default branch, `main`,
  so it would wait for that merge. Write
  `Part of #NN`, push, then close by hand:
  `gh issue close NN -R jeanparpaillon/ex_dbus --comment "Done in <commit URL>"`.
- Only the commit that completes the task. An earlier commit of the same task
  says `Part of #NN`, so that a push does not close it half done.
- A task whose Acceptance needs the user (a check on a real desktop, an
  approval) is closed after the user's yes, not before.
- A feature or a story (`user-story`) closes when its *Done when* holds, not
  when its tasks are closed.
