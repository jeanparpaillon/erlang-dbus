# Janitoring: what is checked twice, what nothing reaches, and what several tests say once

**Feature:** [#131](https://github.com/jeanparpaillon/erlang-dbus/issues/131)
**Repository:** erlang-dbus only
**State:** agreed; tasks 6.32 to 6.36 are
[#137](https://github.com/jeanparpaillon/erlang-dbus/issues/137) to [#141](https://github.com/jeanparpaillon/erlang-dbus/issues/141)

This is the plan of what an audit of `src/` found on 2026-12-20, at
[`55f2049`](https://github.com/jeanparpaillon/erlang-dbus/commit/55f2049770132fd5e4f2804e3cfaa0338c4972f6).
It was run again at
[`f5e0773`](https://github.com/jeanparpaillon/erlang-dbus/commit/f5e07736b75a66203f660544744fc36d1977ee45), once 6.24 was merged.
The method is that of the skill [`janitoring`](../.claude/skills/janitoring/SKILL.md): a
candidate is taken out of a copy of the repository, the tests are run, and the answers of the
old and the new code are compared. [conformance.md](conformance.md) is the design of what is
checked, and this plan changes none of it.

## 1. Goal

- The same guarantees with less code: nothing is accepted that is refused today.
- What a peer gets wrong is refused for a reason that names it, never by accident.
- A test fails for a fault that no other test of its layer catches.

Out of scope: the public API, which does not change; what is checked on reception, which
[conformance.md](conformance.md) §2.4 decided; ex_dbus.

## 2. What was found

At `55f2049`, 1095 EUnit tests, 33 properties at `-n 300` and 102 cases of Common Test pass,
the last under `CI=1 dbus-run-session`. "Every test passes" below means those three.

[6.24](https://github.com/jeanparpaillon/erlang-dbus/issues/123) rewrote the same functions
during the audit. At `f5e0773`, which has it, 1226 EUnit tests, 34 properties and the 102 cases
pass, and each finding below was run again there.

### 2.1 An array whose items go past its length was refused by accident

An array is "a UINT32 n giving the length of the array data in bytes, [...] followed by the n
bytes of the array elements" ("Marshalling containers"). The body of a signal of signature `aq`
that announces 3 bytes and has two items of 2:

```erlang
<<3:32/little, 1:16/little, 2:16/little>>
```

`unmarshal_data/1` answered `{error, function_clause}`. The second item left -1 byte to read,
and the guard `Length > 0` of the loop over the items failed: nothing was written to refuse this
message. The connection stopped with `{unmarshal_error, function_clause}`, which reads in the
log as a fault of this library. `parse_error/1` gives a name to a match that fails, so that no
reason holds the bytes of a peer, and not to a guard.

Without that guard, every test passed, and the answer was `{error, body_parse_error}`: the
decoder read items to the end of the body. So no test held either answer. The message was an
error both ways, and a connection never waited for it.

6.32 gave it a reason and its tests: §3.1.

### 2.2 What nothing reached

Every test passed without each of these, and the answers were the same.

| Where | What | Why nothing reached it |
|---|---|---|
| `unmarshal_uint/4`, `unmarshal_int/4` | `is_integer(Len)`, three times | `Len` is written as 2, 4 or 8 in each call. Decoding 1000 `uint32` took 74 µs with and without |
| The type `error()` of `dbus_marshaller` | `{dbus_parse_error, term()}`, `{bad_type_code, integer()}` | The first came from a `catch` that 6.24 took out: `parse_error/1` raises the atom alone. The second is raised inside of `{bad_signature, _}` only |
| `dbus_transport:send/3` | `{error, {too_many_fds, N}}` | `dbus_connection` is its one caller with descriptors, and `marshal_message/1` has refused them before. One test failed without it: its own |
| `dbus_connection` | The clause `find_exporter(_NotAPath, _)`, the guard `is_binary(Path)` before it, and the clause `parent_path(_NotAPath)` | Since 6.24, the decoder refuses a method call without a valid `PATH`: without the field it is `{missing_header_field, 1}`, with a path that is not one `{unmarshaling, object_path, _}`, and with a field of another type `{bad_header_field, 1}` |

6.33 took them out: §3.2.

### 2.3 A request that a proxy did not know was answered `ok`

`dbus_proxy:handle_call/3` and the `handle_call/3` of `dbus_bus` ended with a clause that replied
`ok` to anything. `dbus_proxy:call(Bus, anything)` was `ok`, as if it had been done.
`dbus_connection` and `dbus_reconnect` reply `{error, unknown_request}`.

This was read, and not run, until 6.34 wrote the two tests that said so: each got `ok`.

### 2.4 Four tests of `dbus_connection` said the same thing

`sending_a_body_off_its_signature_test`, `sending_an_integer_out_of_range_test`,
`sending_a_signature_that_is_not_valid_test` and
`sending_a_header_field_of_the_wrong_type_test` gave `handle_call/3` a message that does not
marshal, and compared the reply and the state. With either of two faults in the code, no `try`
in `marshal/1` or a serial spent for a message that is not written, all four failed together.

They differed by the reason, which the tests of `dbus_marshaller` hold already, and by one thing
that is the connection's: whether the marshaller raises inside of its own `try` (the body) or
outside (the signature, a header field).

### 2.5 The text of a header was checked twice

When a message was sent, `dbus_valid:header/2` checked the path and the names. Then
`marshal_basic/3` checked each of them again as a string or a path, and parsed the `SIGNATURE`
that `marshal_message/1` had just written. Since 6.24 reception had the same shape, in the other
order: each text as a value, then the fields.

Measured for 6.36, on a signal with one string, of 114 bytes: `dbus_connection:send/2` on a pair
of sockets whose other end reads, and `handle_info/2` given the bytes, with no subscriber. Built
in the default profile, the best of 30 runs of 20 000 messages, three times in turn, in ns for a
message.

| | `send/2` | of which `marshal_message/1` | `handle_info/2` | of which `unmarshal_data/1` |
|---|---|---|---|---|
| As it was | 8186, 8108, 8041 | 3743, 3780, 3805 | 3491, 3539, 3517 | 3250, 3239, 3257 |
| Without the second checks, and nothing else | 7476, 7689, 7810 | 3392, 3390, 3473 | 3091, 3075, 3070 | 2714, 2784, 2793 |
| As it is: §3.5 | 6500, 6401, 7003 | 2619, 2597, 2624 | 2355, 2336, 2369 | 2076, 2087, 2081 |

The second line is a copy in which the text of a header field is not checked as a value, by the
same code otherwise. The checks alone are 0.4 µs of a message sent, which is 5 % and less than
`send/2` varies from a run to the next, and 0.45 µs of a message received, which is 13 %.
Reception is over the 5 % that §3.5 gives, so the code changed. Most of what it gained is not the
checks: it is the way to a field through an array, a struct and a variant, which a header with
fields of a known shape does not need. A message is sent in a fifth less time, and received in a
third less.

### 2.6 Checked, and stays

- `is_integer(Value)` in `marshal_uint/3` and `marshal_int/3`: a float is refused with or
  without it, and with it the clause says why.
- The whole `error` class caught in `dbus_connection:marshal/1` and in
  `dbus_message:as_received/2`: the marshaller raises several shapes.
- `close_fd/1` in `dbus_connection` and in `dbus_proxy`, `close_fds/1` in `dbus_rpc`: the same
  loop, and three logs that say different things on purpose.
- The same refusals in EUnit and in `dbus_signal_SUITE`: one tests this code, the other that a
  bus agrees.
- The tests of `dbus_address`, 173 lines for 100 of code: it reads what a user wrote.

## 3. Design

### 3.1 An array that overruns

The loop over the items, `unmarshal_items/8`, has three clauses: nothing left, less than
nothing, and an item to read. The second raises `{array_overrun, Bytes}`, `Bytes` being how far
the last item went past the length. It is refused at once, and the rest of the body is not read.
`is_integer(Length)` went with the guard: the length is decoded as a `uint32` one line above.

The reason is inside of `{unmarshal_error, _}`, which is for a person to read
([public-api.md](public-api.md)).

Tests, in `dbus_marshaller`: `array_shorter_than_its_items_test_` has the bytes of §2.1 for an
array, an array of structs, a dict and an array in a variant, and
`array_as_long_as_its_items_test_` their two neighbours. The array of the header fields is cut
out at its length before it is read, so that an item cannot go past it. In
`prop_dbus_marshaller_wire`, the length of an array of a valid signal is lowered by less than
its last item takes, and the answer says by how much. Its generator,
`dbus_marshaller_gen:overrun_array/0`, is written from "Marshalling containers", as the oracles
are.

### 3.2 What nothing reached

Each line of §2.2 went, in a commit for each module, with the comment that explained it, and
`too_many_fds_test` of `dbus_transport` with the check that it was for.

Two of them leaned on something that no test of the connection held, and each got one.
`sending_more_descriptors_than_a_message_carries_test` says that a message is marshalled before
the transport is asked anything. `call_without_a_valid_path_is_not_routed` says that a call
whose path is missing, or is not one, ends the connection before it is routed. Both pass on the
code as it was.

### 3.3 A request that nobody knows

The two clauses reply `{error, unknown_request}`, as the connection does:
`unknown_request_is_an_error_test` of `dbus_proxy`, and `unknown_request_is_an_error` of
`dbus_bus_SUITE`. What `dbus_proxy:call/2,3` answers for a request that the callback module
knows did not change, and nothing in `src/`, `test/` or the example counted on that `ok`.
ex_dbus's default `handle_call/3` is its own, and is not this one.

### 3.4 One table for what `send/2` refuses

The four tests of §2.4 are one, `sending_what_does_not_marshal_test_`, with a title for each
case, so that a failure still says which. Two cases raise inside of the `try` of the marshaller
and two outside: with a `catch` in `marshal/1` that takes `{invalid_parameters, _}` alone, the
two that are outside fail and the others do not. `sending_a_variant_of_no_valid_type_test` stays
as it is: it is the one that looks at the peer.

`sending_more_descriptors_than_a_message_carries_test`, which 6.33 added, fails for the same
faults. It stays apart: its state is that of a connection which takes descriptors, and what it
says is that the marshaller is asked before the transport.

### 3.5 The text of a header, checked once

The measure came first: §2.5. Under 5 % for sending and for reception, nothing would have
changed.

**Sent.** `marshal_header/1` writes the array of the fields itself, an item after the other.
The text of a field that `dbus_valid:header/2` has a rule for is written as it is, and so is the
`SIGNATURE` that `marshal_signature/1` made. A field of an unknown code has no rule
(`dbus_valid:has_rule/1`): it goes through `marshal/4`, which checks it as a value of a body.
That difference is the price: got wrong, a string that is not valid is sent, and the bus closes
the connection.

**Received.** `valid_fields/3` reads the fields with the same difference, then asks
`dbus_valid:header/2`. It gives the fields of a valid header, and fails on any other, which
`unmarshal_any_fields/3` then reads as before: each value checked in the order of the bytes, and
the fields afterwards. So a header that is not valid is refused for the reason that it always
had, at the cost of reading it twice, when the connection is about to close.

**What says that nothing else changed.** 170 242 messages to send and 46 435 to receive were
given to the code as it was and as it is: every field code with every kind of value, valid or
not, in each type of message and in the two byte orders, then each byte of 25 messages changed
and each of them cut short. The answers are the same, reasons included. A rule of the table
allows nothing that "Valid Strings" does not, which `rules_allow_only_strings_test_` of
`dbus_valid` holds. That a valid header is read once and not twice is
`valid_header_is_read_once_test_` of `dbus_marshaller`: no answer would tell.

## 4. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | **Decided:** erlang-dbus: the wire format, the connection and the proxy. No layer learns of another. |
| 2 | Specification | **Decided:** "Marshalling containers" for §3.1. Nothing else changes what is accepted or refused. |
| 3 | Public API | **Decided:** no function, no documented reason. One reason inside of `{unmarshal_error, _}` changes, and the reply to a request that no documentation gives. |
| 4 | Processes and delivery | **Decided:** nothing changes. |
| 5 | Wire | **Decided:** the bytes of a valid message do not change. |
| 6 | The chain | **Decided:** ex_dbus names none of these reasons, and needs no change. |
| 7 | Failure | **Decided:** an array that overruns closes the connection, as today. |
| 8 | Tests and docs | **Decided:** §3.1 and §3.4. No page for users changes. |

## 5. Decided on review, 2026-12-20

- **`too_many_fds` goes from `dbus_transport:send/3`**, with its test. A call between two
  internal modules is trusted, and the marshaller refuses first.
- **This does not hold 1.0.0.** Nothing here is API: the tasks have no milestone, and the
  feature is not under the story of the release.
- **6.36 may end with a measure and no change.**

## 6. Tasks

In workstream 6, which holds the earlier fixes of the marshaller, and 6.30, which took out what
could not be reached.

| Task | Outcome | Requires |
|---|---|---|
| [6.32](https://github.com/jeanparpaillon/erlang-dbus/issues/137) | An array whose items go past its length is refused for that reason, and a test says so (§3.1) | – |
| [6.33](https://github.com/jeanparpaillon/erlang-dbus/issues/138) | The guards, the clauses and the reasons that nothing reaches are gone (§3.2) | 6.32 |
| [6.34](https://github.com/jeanparpaillon/erlang-dbus/issues/139) | A request that a proxy does not know is answered as an error (§3.3) | – |
| [6.35](https://github.com/jeanparpaillon/erlang-dbus/issues/140) | What `send/2` refuses is one table of tests in `dbus_connection` (§3.4) | – |
| [6.36](https://github.com/jeanparpaillon/erlang-dbus/issues/141) | The text of a header is checked once, if the measure says that it counts (§3.5) | 6.33 |

6.32, 6.33 and 6.36 change `dbus_marshaller`: one after the other. 6.34 and 6.35 are apart.

Before a task is done: `make checks`, `CI=1 dbus-run-session -- make tests`, where a skip is a
failure, then `make coverage-check`. For 6.33 and 6.36, the proof of the skill, §4: the answers
of the old and the new code to what the check was for.

When the tasks are closed, the lines of §8 of the skill are gone with them, and this page is
removed: nothing in it lasts.
