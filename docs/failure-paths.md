# Failure paths: what an application gets when a bus refuses it, stalls or goes away

**Feature:** [#84](https://github.com/jeanparpaillon/erlang-dbus/issues/84),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only

This is the design of two things that go together: what authentication and the choice of an
address do when they fail, and how CI shows what no test reaches.
[conformance.md](conformance.md) is about invalid messages, once connected.

## 1. Goal

- An application that cannot connect gets an error that says why, in a bounded time. It never
  gets a crash of this library, nor waits without end.
- A server that is unusable does not hide the next one of the address.
- The coverage report counts the three kinds of test, and CI fails when a function is reached by
  none of them.

Out of scope: a percentage as a goal in itself; invalid messages, which are
[#83](https://github.com/jeanparpaillon/erlang-dbus/issues/83)'s; waiting for a bus that comes
back ([#105](https://github.com/jeanparpaillon/erlang-dbus/issues/105)).

## 2. Design

### 2.1 Authentication

In `dbus_auth_client_mech`:

- **A connection that is lost is an error.** A failed send or read, and a line that is too long,
  give `{error, {transport_error, _}}` or `{error, {protocol_error, _}}` in every state, before
  any clause of that state.
- **A mechanism that fails leaves the next one to try**, when it starts as well as on a
  challenge. On a challenge the client sends `ERROR`, as the diagram says, and waits for the
  `REJECTED` that follows. The reason is logged and not sent: it may hold a path of the user.
- **The whole conversation has 5 seconds**, whatever the number of reads: a server that answers
  without end is never late for one read. It is what a TCP connection and `Hello` have.
  `try_auth/3` takes the limit, for the tests.
- **The limit is on what is sent too.** A server that does not read ends by blocking the client.
- `no_valid_auth_mechanism` carries the mechanisms that the server offered.

### 2.2 The next address

"The library will then try to connect to the first address and if that fails, it'll try to
connect to the next one specified" (Server Addresses). In `dbus_connection`:

- **Any failure of an address leads to the next one**, authentication included. The socket is
  closed first.
- **When all fail, the error names each of them**:
  `{connect_failed, [{Address, Reason}]}`, in the order they were tried. `no_addresses` is for an
  empty list. A refusal is `{auth_error, Reason}`, inside that list.
- The documentation of `dbus_connection:start_link/2` and `dbus:start_link/2` gives this error,
  which makes it part of the API.

sd-bus goes to the next address when it cannot connect, and fails when it cannot authenticate.
This goes further: a socket left by a server that is stuck is no better than one that is absent.

### 2.3 What CI refuses

- **A skip.** A Common Test hook, `test/dbus_cth_no_skip.erl`, turns each skip into a failure
  when `CI` is set, as ex_dbus's tests do. Without `CI`, a contributor who has no bus still gets
  skips. An image of the runner that loses `busctl` or `dbus-monitor` stops the build, and a
  release with it, until it is installed.
- **A function that no test reaches.** `tools/coverage.escript`, run by `make coverage-check`,
  merges the data of the three kinds of test and names them. A function that cannot be reached
  has a line in the script, with its reason, as in `exceptions/0` of the example's suite. Such a
  line fails in turn once the function is reached, or gone.
- **A drop below a floor**, with `rebar3 cover --min_coverage`. The figure, `COVERAGE_FLOOR` in
  the `Makefile`, is a whole number, under what is measured: PropEr does not draw the same values
  each time. It is raised by hand.

The floor alone would not do. One function without a test is a tenth of a percent, and the tests
inside `src/` count as covered lines. The list of functions says what is missing, by name.

The last two run on OTP 29, the only release that has the three kinds of data. Skips are refused
on every release. Codecov shows the report: the build does not depend on it for a verdict.

## 3. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | erlang-dbus: authentication, and the start of the connection. |
| 2 | Specification | "Client states" and "Server Addresses". Trying the next address after a refusal is this library's reading of "if that fails". |
| 3 | Public API | No function. One documented error, `connect_failed`. |
| 4 | Processes and delivery | The connection authenticates in `init/1`, for 5 seconds per address at most, plus the time to connect. |
| 5 | Wire | A mechanism that fails sends `ERROR`. |
| 6 | The chain | ex_dbus names neither `auth_error` nor `no_addresses`. |

## 4. Tests

- `dbus_auth_server` is a server that follows a script. It needs no bus, so the cases of
  `dbus_auth_SUITE` never skip: one for each way to fail, in every state where the client waits.
- `dbus_client_SUITE` puts that server before the session bus in an address.
- **A limit of time is tested with a short one**, given to `try_auth/3`, and by what is returned.
  One case, of a server that stalls before the session bus, waits for the 5 seconds.
