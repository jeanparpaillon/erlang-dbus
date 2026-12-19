# Failure paths: what an application gets when a bus refuses it, stalls or goes away

**Feature:** [#84](https://github.com/jeanparpaillon/erlang-dbus/issues/84),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** agreed; tasks 6.27 to 6.31 are filed, as #126 to #130

This is the design of two things that go together: what authentication and the choice of an
address do when they fail, and how CI shows what no test reaches.
[conformance.md](conformance.md) is about invalid messages, once connected.

## 1. Goal

- An application that cannot connect gets an error that says why, in a bounded time. It never
  gets a crash of this library, nor waits without end.
- A server that is unusable does not hide the next one of the address.
- The coverage report counts the three kinds of test, and CI fails when a function is reached by
  none of them.

Out of scope: a percentage as a goal in itself; invalid messages, and the two transitions that
leave the state diagram, which are
[#83](https://github.com/jeanparpaillon/erlang-dbus/issues/83)'s; waiting for a bus that comes
back ([#105](https://github.com/jeanparpaillon/erlang-dbus/issues/105)).

## 2. What is wrong today

Checked at `9c27252`.

### 2.1 Authentication

A server that follows a script, on a `unix:` socket, was given to the client 30 times, with
another script each time.

| What the server does | What the application gets |
|---|---|
| Closes as soon as it accepts, after `OK`, or before a `CANCEL` | A crash: `{badmatch, {error, epipe}}` |
| Sends a challenge of `DBUS_COOKIE_SHA1` that cannot be answered: malformed, or no cookie file | A crash, `badarg`. `ANONYMOUS`, offered too, is not tried |
| Answers with unknown commands, without end | Nothing: the connection is still starting, and its supervisor with it |
| Closes or stalls after `AUTH` or `CANCEL`, or sends a line that is too long | `{unexpected_response, waiting_for_reject}`, though there was no response |
| Refuses every mechanism | `{no_valid_auth_mechanism, []}`: the list is the one of what is left, always empty |

Two more causes of the same kind:

- a mechanism that cannot start, such as `DBUS_COOKIE_SHA1` without a home directory, ends the
  authentication. The next mechanism is not tried;
- the limit of one second is on each read. Nothing limits the whole.

The other scripts, refusals and fallbacks among them, gave what they should. So did a bus that
refuses `Hello`, closes or stalls on it, or goes away later, with a call pending or without.

### 2.2 The next address

"The library will then try to connect to the first address and if that fails, it'll try to
connect to the next one specified" (Server Addresses). With
`unix:path=<server>;<session bus>`:

| First address | Result |
|---|---|
| No such socket | Connects to the second |
| Refuses, closes or stalls during authentication | Fails. The second is not tried |

When no address can be reached, the error is `no_addresses`, whatever the causes. They are only
in the log.

### 2.3 The report

| | Lines | |
|---|---|---|
| Published: EUnit and PropEr | 2756/3099 | 88.9% |
| With Common Test | 2942/3139 | 93.7% |
| The same, without the EUnit tests that are inside `src/` | 1332/1504 | 88.6% |

- `dbus_auth_client_mech` is at 0% in the published report, and at 60% with Common Test.
- **A skipped suite lowers the report without a word.** `rebar3 ct` without a bus exits with 0.
- Codecov posts no status on the commits, so it cannot fail anything.
- 18 functions are reached by no test. Five are public: `dbus_address:escape/1`,
  `dbus_bus:start_link/2`, `dbus_method_call:build/3`, `dbus_proxy:call/3` and
  `dbus_proxy:rpc_call/3`.

## 3. Design

### 3.1 Authentication

In `dbus_auth_client_mech`:

- **A connection that is lost is an error.** A failed send or read, and a line that is too long,
  give `{error, {transport_error, _}}` or `{error, {protocol_error, _}}` in every state, before
  any clause of that state.
- **A mechanism that fails leaves the next one to try**, when it starts as well as on a
  challenge. On a challenge the client sends `ERROR`, as the diagram says, and waits for the
  `REJECTED` that follows. The reason is logged and not sent: it may hold a path of the user.
- **The whole conversation has 5 seconds**, whatever the number of reads. It is what a TCP
  connection and `Hello` have. A server that stalls is thus given up after five seconds instead
  of one. `try_auth/3` takes the limit, for the tests.
- `no_valid_auth_mechanism` carries the mechanisms that the server offered.

### 3.2 The next address

In `dbus_connection`:

- **Any failure of an address leads to the next one**, authentication included. The socket is
  closed first.
- **When all fail, the error names each of them**:
  `{connect_failed, [{Address, Reason}]}`, in the order they were tried. `no_addresses` is left
  for an empty list. A refusal stays `{auth_error, Reason}`, inside that list.
- The documentation of `dbus_connection:start_link/2` and `dbus:start_link/2` gives this error,
  which makes it part of the API.

sd-bus goes to the next address when it cannot connect, and fails when it cannot authenticate.
This goes further: a socket left by a server that is stuck is no better than one that is absent.

### 3.3 What is tested, and what is removed

Tests are added for:

- each state of the client's authentication: its refusal, its loss of connection, and the limit
  of time;
- `dbus_bus` when `Hello` is refused, or the connection closed on it, and the options of
  `request_name/3` that are not reached;
- `dbus_proxy` with a callback module that fails in `init/2`, one that answers later, for a
  `call/2` and for a D-Bus call, and one that stops; and a connection given by its name;
- the five public functions of §2.3;
- `uid_from_id_command/0`, which finds the user where there is no `/proc`.

Removed, since nothing can reach it:

- `dbus_signal:cast/1`, its helper and its record: internal, and without a caller;
- `dbus_auth_server_mech`: a behaviour for a server, which this library is not;
- `code_change/3` of `dbus_proxy` and `dbus_connection`: an optional callback, that did nothing;
- `{none, State}` as an initial response: no mechanism returns it.

`handle_cast/2` of `dbus_proxy` and three callbacks of `dbus_bus` stay: their behaviours ask for
them.

### 3.4 What CI refuses

- **A skip.** A Common Test hook, `test/dbus_cth_no_skip.erl`, turns each skip into a failure
  when `CI` is set, as ex_dbus's tests do. Nothing changes on the machine of a contributor who
  has no bus.
- **A function that no test reaches.** `tools/coverage.escript`, run as `make coverage-check`,
  merges the three sets of data and lists them. A function that cannot be reached has a line in
  the script, with its reason, as in `exceptions/0` of the example's suite. Such a line fails in
  turn once the function is reached, or gone.
- **A drop below a floor**, with `rebar3 cover --min_coverage`. The figure is a whole number,
  under what is measured when the task is done: PropEr does not draw the same values each time.
  It is raised by hand.

The floor alone would not do. One function without a test is a tenth of a percent, and the tests
inside `src/` count as covered lines. The list of functions says what is missing, by name.

The three run in `ci.yml` on OTP 29, the only release that has the three kinds of data. Skips
are refused on every release. Codecov stays, to read the report: the build does not depend on it
for a verdict.

## 4. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | **Decided:** erlang-dbus: authentication, and the start of the connection. |
| 2 | Specification | **Decided:** "Client states" and "Server Addresses". Trying the next address after a refusal is this library's reading of "if that fails". |
| 3 | Public API | **Decided:** no new function. One documented error, `connect_failed`, in place of two that were not. To do before 1.0.0. |
| 4 | Processes and delivery | **Decided:** no change. The connection still authenticates in `init/1`, for 5 seconds per address at most, plus the time to connect. |
| 5 | Wire | **Decided:** a mechanism that fails sends `ERROR`, where the client crashed. |
| 6 | The chain | **Decided:** ex_dbus names neither `auth_error` nor `no_addresses`, and needs no change. |
| 7 | Failure | **Decided:** §3.1 and §3.2. |
| 8 | Tests and docs | **Decided:** §5. |

## 5. Tests and checks

- **Common Test:** `dbus_auth_SUITE`, which
  [6.25](https://github.com/jeanparpaillon/erlang-dbus/issues/124) creates with its scripted
  server. The server needs no bus, so these cases never skip. One case per line of §2.1, named
  after the state and the failure. The next address is tested against the session bus, in
  `dbus_client_SUITE`.
- **EUnit:** `dbus_proxy` with its callback modules, and the functions of §2.3 that need no bus.
- **A limit of time is tested with a short one**, given to `try_auth/3`, and by what is returned.
- **The checks of §3.4 are tested by breaking them once**: without a bus, and with a function
  that nothing calls. The task says what they printed.
- `make checks` and `CI=1 dbus-run-session -- make tests`.

A prototype of §3.1, §3.2 and the hook gives the results wanted on all the lines of §2.1 and
§2.2. The 754 tests of EUnit and the 69 cases of Common Test pass with it. It is not in the
repository.

## 6. Decided on review, 2026-12-19

- **The next address is tried after a refused authentication** (§3.2). sd-bus stops there.
- **The error names every address** that failed, with its reason (§3.2).
- **A skip fails in CI, on every release** (§3.4). An image of the runner that loses `busctl` or
  `dbus-monitor` then stops the build, and a release with it, until it is installed.

## 7. Tasks

In workstream 6.

| Task | Outcome | Requires |
|---|---|---|
| [6.27](https://github.com/jeanparpaillon/erlang-dbus/issues/126) | The published report counts Common Test, and CI refuses a skip (§3.4) | – |
| [6.28](https://github.com/jeanparpaillon/erlang-dbus/issues/127) | A server that refuses, closes or stalls during authentication gives an error or leads to the next mechanism, within 5 seconds (§3.1) | 6.25 |
| [6.29](https://github.com/jeanparpaillon/erlang-dbus/issues/128) | An address that fails in any way leads to the next one, and the error names them all (§3.2) | 6.28 |
| [6.30](https://github.com/jeanparpaillon/erlang-dbus/issues/129) | `dbus_proxy`, `dbus_bus` and every public function are tested, and what cannot be reached is gone (§3.3) | – |
| [6.31](https://github.com/jeanparpaillon/erlang-dbus/issues/130) | CI fails when a function is reached by no test, or when the coverage drops (§3.4) | 6.27 to 6.30 |

6.27 and 6.30 can start now. 6.28 waits for
[6.25](https://github.com/jeanparpaillon/erlang-dbus/issues/124), which changes the same module
and brings the scripted server.
