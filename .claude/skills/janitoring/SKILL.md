---
name: janitoring
description: Use when asked to clean up, simplify, tidy, audit or refactor erlang-dbus as a whole or one of its modules, rather than to review a diff - to find over-defensive code (a guard, a catch-all clause, a try/catch or a validation that another layer already did), dead code and unused exports, duplicated helpers and refactoring opportunities, or over-tested code (several tests that fail for the same fault, tests of unreachable clauses). Gives what each layer is trusted with, how to prove that a check or a test is redundant before touching it, the strategies to choose from with their cost in speed and in safety, what looks redundant here and is not, and the report to write. It reports first, and changes code only once the user has chosen.
---

# Janitoring

Less code for the same guarantees. The objective is a **balance of speed and safety**, and
neither wins by default:

- **Safety first where bytes or callers are not trusted.** A check there goes only if another
  one, on every path, refuses the same input.
- **Speed counts where every message passes**: `dbus_marshaller`, and the `send` and `data`
  clauses of `dbus_connection`. Elsewhere, argue from clarity and not from speed.
- A check that costs nothing and protects nothing is still removed for the reader's sake, as
  low priority. Say that it is not a gain in speed.

## 1. Report first

**Do not edit the code until the user has chosen what to change.** The audit ends with the
report of §6.

1. `git status` and `gh issue list -R jeanparpaillon/erlang-dbus`. Code that is modified and not
   committed, or that an open task will change, is work in progress: report on it, and leave it.
   A check can be there for the task that comes next. Look again before the report: another
   session may hold that task, and the tree moves under an audit.
2. Read the comment above the code, then `git log -S'<the code>' -- <file>`. Comments here say
   which failure a line prevents. A reason that still holds ends the matter.
3. Read what is decided: `docs/conformance.md`, `docs/failure-paths.md`, `docs/wire-format.md`
   and the "Decided, not to reopen" of the other skills.

## 2. Who is trusted with what

A check belongs where its data enters, once. Further in, it is a candidate.

| Boundary | Trusted? | Where the check belongs |
|---|---|---|
| Bytes and descriptors of a peer | Never | `dbus_marshaller`, with the rules of `dbus_valid` |
| What a server says before `BEGIN` | Never | `dbus_sasl`, `dbus_auth_client_mech` and the mechanisms |
| Address, environment, files of the user | No | `dbus_address`, the `dbus_transport_*` modules, the mechanisms |
| Arguments of a public function (`docs/public-api.md`) | No | That function, or the marshaller for what is sent |
| Callback module of a `dbus_proxy` | It may crash, its proxy with it | `dbus_proxy`, which still closes the descriptors |
| One internal module calling another | Yes | Nowhere: let it crash |

"Let it crash" has a price here: a crash of `dbus_connection` takes the names, the exports and
the calls of **every** process that uses it. So what one caller gets wrong comes back to it as
an error. What a peer gets wrong closes the connection, on purpose.

## 3. Find the candidates

A match is a place to look, not a finding.

```sh
# Guards, catch-all clauses, handlers. Skip what is under -ifdef(TEST).
grep -nE 'when .*is_[a-z]+\(' src/*.erl
grep -nE '^ *_[A-Za-z]* ->|^[a-z_]+\((_[A-Za-z]*(, )?)+\) ->' src/*.erl
grep -nE '\b(try|catch)\b' src/*.erl

# Exports that no other module calls. Take out the public ones (docs/public-api.md) and the
# callbacks. Calls through a variable, as Mod:connect(_), are not seen.
rebar3 compile && erl -noshell -eval '{ok,_} = xref:start(x),
  xref:set_default(x, [{warnings,false},{verbose,false}]),
  {ok,_} = xref:add_directory(x, "_build/default/lib/dbus/ebin"),
  {ok,L} = xref:analyze(x, exports_not_used),
  [io:format("~s:~s/~b~n", [M,F,A]) || {M,F,A} <- L], halt().'

# Lines of tests for 100 lines of code, in each module.
for f in src/*.erl; do n=$(grep -n '^-ifdef(TEST)' "$f" | tail -1 | cut -d: -f1)
  [ -n "$n" ] && echo "$(( ($(wc -l < "$f") - n) * 100 / n ))% $f"; done | sort -rn
```

**Over-defensive:**

- the same predicate twice on one path, or a guard on a value that the caller has just built;
- a `catch` for a class or a pattern that nothing below raises;
- a clause for a value that the type, the earlier clauses or the caller exclude;
- the opposite of safe: a catch-all that answers `ok` or says nothing, and hides a bug.

**To refactor:** the same helper in several modules; clauses that differ by one name; a function
that does two things; a module that knows a layer other than the one below it. Two pieces of code
that look alike and change for different reasons stay apart. `dont_repeat_yourself` is off in
`elvis.config`, deliberately: duplication alone is no defect.

**Over-tested:** several tests that fail for exactly the same faults; a test of one layer that
lists again the cases of the layer below; a test of a clause that only the test can reach; a test
that pins how the code is written, and breaks when it is refactored. The ratio above only says
where to look: a parser of hostile input deserves more tests than code.

## 4. Prove it

Never in the working tree: copy the repository, uncommitted work included, to a temporary
directory. Use one copy per mutant, three at a time at most: some tests have time limits.

**A check is redundant** when all three hold:

1. The callers are read, all of them, and name the check that already covers it.
2. It is taken out of the copy, and `rebar3 eunit`, `rebar3 proper -n 300`, then
   `CI=1 dbus-run-session -- rebar3 ct` pass.
3. Old and new code **answer the same to the input the check is for**, given hostile values:
   wrong type, both ends of the range, a length that lies, data cut short. Ask the function
   itself, then the one that the outside calls: `unmarshal/4` answers `more` where
   `unmarshal_data/1`, which turns it into an error, answers the same as before.

Step 2 alone proves nothing: a mutant that survives is a dead check *or a missing test*. When
step 3 shows a difference, the finding is the test to add.

**A test is redundant** when every fault that it catches is caught by another test *of the same
layer*. Break the code it covers in two or three ways, and write down which tests fail for each.
Keep the one that says most: a property before an example for a range of values, and an example
with bytes of the specification or of GLib before both. Then `make tests coverage-check` must
still pass without the others.

**A gain in speed is measured**, old against new, or is not claimed. Build both in the default
profile, not `test`. Take the best of 30 runs, repeat three times in turn, with nothing else
running. Under 5 %, it is clarity and not speed.

## 5. Strategies

Give the options that apply with their price, and recommend one.

| Strategy | When | Price |
|---|---|---|
| **Keep, and say why** in a comment | It protects something, and nobody can tell | None. Often the right answer |
| **Keep, and add the test** | A mutant survived, and the answers differ | One test |
| **Move to the boundary** | Several layers check the same thing | An internal call with a bad value now crashes |
| **Check once, pass the proof**: a tagged value, or an internal function for what is valid already | A check is repeated on the path of every message | Two entry points, and the second can be misused |
| **Let it crash** | Only a bug of this library leads there | The error is less clear. Not in `dbus_connection` for what a caller controls |
| **Remove** | Proven dead (§4) | None |
| **Merge the tests** into a table, or a property | They fail for the same faults | The name of a failure says less: keep a title per case |

An error reason named in the documentation or in `docs/public-api.md` is API: a cleaning that
changes it is a change of the API, and says so.

## 6. Report

Findings first, sorted by value, at most ten. Then the candidates that were checked and stay,
one line each, so that nobody looks again.

| # | Where | Finding | Proof | Strategy | Speed | Safety | Size |
|---|---|---|---|---|---|---|---|

- *Proof* is what was run and what it answered. A candidate that was not proven is marked so.
- *Speed* is a measure, or "none". *Safety* says what is lost, or "same".
- End with what you would do first, and ask which to take.

Then, for what the user chose: one commit per finding, with no change of behaviour mixed in, and
`make checks` and `CI=1 dbus-run-session -- make tests`, then `make coverage-check`. A function
that goes may have a line in `exceptions/0` of `tools/coverage.escript`. What is too large for a
commit becomes a task: `draft-issue`.

## 7. Looks redundant, and is not

- **Oracles of `dbus_marshaller_gen` and `prop_dbus_export`**, which repeat what the code knows.
  They are the point: never have them call the code.
- **Bytes of the specification and of GLib beside a round trip.** Both halves can be wrong
  together.
- **The same case in EUnit and across a bus**: one tests this code, the other that a bus agrees.
  Cut the list of values in the suite, not the case.
- **The whole `error` class caught in `dbus_connection:marshal/1`** and in
  `dbus_message:as_received/2`: the marshaller raises several shapes.
- **The `total` clause of `check_depth/2`**: unreachable, and kept on purpose, as its comment says.
- **The callbacks in `exceptions/0`**, which a behaviour asks for.
- **A `close` before an error is returned**: nothing else frees a descriptor or a socket.

## 8. Worked examples

Run on 2026-12-20, at `55f2049`, and again once 6.24 was merged. They show the method: check
again before acting on one, and take its line out once it is dealt with. `docs/janitoring.md` is
their plan, and has the figures.

| Where | What was found | Verdict |
|---|---|---|
| `unmarshal_items/8`: `is_integer(Length), Length > 0` | Every test passes without either half, across a bus too. Without `is_integer`, the answers are the same. Without `Length > 0`, a message whose array is longer than it announces is still an error: `body_parse_error`, where the guard gives `function_clause` | Drop the first. **Give the second a reason of its own, and a test**: today it is refused by accident |
| `unmarshal_uint`, `unmarshal_int`: `is_integer(Len)` | `Len` is a literal in each call. Decoding 1000 `uint32`: 74 µs with and without | Remove, for clarity only |
| `marshal_uint`, `marshal_int`: `is_integer(Value)` | `1.5` is refused either way, by `function_clause` or by `badarg` | Low value: keep |
| `dbus_transport:send/3`: `too_many_fds` | `marshal_message/1` refuses it first. One test fails without it, its own | Asked: remove both |
| `find_exporter/2`, `parent_path/1`: clauses for what is no path | Since 6.24 the decoder refuses a call without a valid `PATH`. Every test passes without them | Remove: the check moved to the boundary |
| Header text of a message sent | Checked by `dbus_valid:header/2`, then by `marshal_basic/3`: about 0.37 of 3.8 µs for a small signal | Measure `send/2` first. Under 5 %, leave it |
| `dbus_connection`: four `sending_*_test` on what does not marshal | All fail for the same two faults: no `try`, and a serial spent. A fifth also reads what the peer receives | Merge the four into a table, with one case that raises inside the `try` of the marshaller and one outside |
| `close_fd/1` in `dbus_connection` and `dbus_proxy`, `close_fds/1` in `dbus_rpc` | Same loop. The logs differ on purpose | Keep apart |
