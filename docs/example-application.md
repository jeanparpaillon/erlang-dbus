# The example application: a service and its client on a real bus

**Feature:** [#81](https://github.com/jeanparpaillon/erlang-dbus/issues/81),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** agreed; tasks 9.1 to 9.7 are
[#94](https://github.com/jeanparpaillon/erlang-dbus/issues/94) to [#100](https://github.com/jeanparpaillon/erlang-dbus/issues/100)

This is the design of the project in `examples/checksum`, of the list of what
is public API in 1.0.0, and of the changes to the library that writing the
example calls for.

## 1. Goal

- A developer clones the repository, starts a service with one command, calls
  it with `busctl`, then with the client from a second shell.
- They copy one half, the service or the client, and start their own from it.
- CI runs the client against the service, and fails when a part of the public
  API stops working.

Out of scope: the guide that explains the code
([#85](https://github.com/jeanparpaillon/erlang-dbus/issues/85)); running on
the package from Hex
([#82](https://github.com/jeanparpaillon/erlang-dbus/issues/82)); introspection
and properties, which are not this library's.

## 2. The subject: a checksum service

The service computes the SHA-256 of whatever it can read from a file
descriptor. The subject was chosen because it needs each part of the API:

| Part of the API | Why this service needs it |
|---|---|
| A file descriptor | The service reads what the client opened, with no path and no right of its own to the file |
| A subtree | Each submission is a job, an object under `/org/example/Checksum/jobs` |
| A reply sent later | `Result` is answered when the job ends, and other calls are served meanwhile |
| A timeout | The client holds the writing end: until it closes it, no job can end |
| A signal | `Finished` tells everyone, the ones who did not submit included |
| An error of its own | A running job is not forgotten |
| A name | It is how the client finds the service |

The timeout matters for the tests too. A client that has not closed its end
*knows* that `Result` cannot be answered, so the case needs no sleep and no
race.

### The interface

The name and the interface are both `org.example.Checksum`.

| Object | Member | Signature | |
|---|---|---|---|
| `/org/example/Checksum` | `Submit` | `h` → `o` | Reads the descriptor to its end, and returns the path of the job at once |
| `/org/example/Checksum/jobs/<n>` | `Result` | → `s` | The checksum in hexadecimal, when the job has ended |
| | `Forget` | → | Removes a job that has ended; its path is then `UnknownObject` |
| | `Finished` (signal) | `s` | The job has ended, with its checksum |

`Forget` on a running job is refused with
`org.example.Checksum.Error.StillRunning`. A job that could not be read answers
`Result` with `org.freedesktop.DBus.Error.Failed`. Anything else is
`UnknownObject`, `UnknownInterface` or `UnknownMethod`, and a `Submit` without
its descriptor is `org.freedesktop.DBus.Error.InvalidArgs`. `Finished` is not sent
for a job that failed.

From a shell, the file is opened as descriptor 3, because `busctl` refuses 0:

```sh
busctl --user call org.example.Checksum /org/example/Checksum \
    org.example.Checksum Submit h 3 3< README.md
```

## 3. Design

### 3.1 One project, two applications

```text
examples/checksum/
  README.md                the commands, and where to start reading
  rebar.config             {deps, [dbus]}
  _checkouts/dbus          symbolic link to the repository
  apps/checksum_service/   application, supervisor, checksum_service
  apps/checksum_client/    application, supervisor, checksum_client
  test/checksum_SUITE.erl
```

- **Two OTP applications**, where the issue says one: a user writes a service
  or a client, rarely both, and copies the directory they need. It also lets
  each half run in its own VM, as two programs do on a bus, with no setting to
  choose between them.
- **`dbus` is a dependency like any other.** rebar3 takes it from `_checkouts`
  when there is one, and builds its NIF. Dropping the link and giving a version
  is all that #82 has to change.
- **Nothing reaches the Hex package**, which takes fixed directories: an
  `examples/` directory in the tree adds no file to it.

### 3.2 The service

```text
checksum_service_sup (rest_for_one)
├── dbus:start_link(session)       the connection and the bus proxy
└── checksum_service               a dbus_proxy callback module
      └── one reader per job       spawned and monitored, not supervised
```

- **`init/2`** exports the object, then the subtree of the jobs, and only then
  requests the name, with `do_not_queue`: a client that sees the name finds the
  objects. A name that is taken stops the application, with that as its reason.
  `already_owner` is accepted with `primary_owner`: the name is the connection's,
  so a service that is started again on the same connection has it already.
- **Every call has its descriptors closed**, the refused ones too, and a job reads
  a copy made with `dbus_fd:dup/1`. They are open in the VM as soon as the call is
  delivered, whatever the call is.
- **A reader per job.** Reading blocks, and the process that serves the object
  must not. The reader opens a port on the descriptor, hashes what arrives, and
  ends with the result as its exit reason, which the service gets in `'DOWN'`.
- **A port does not say that it cannot read**: it is silent. A directory is told
  apart beforehand, and fails its job. A descriptor opened for writing only is a
  job that never ends, as for a client that never closes its end.
- **The reader owns the descriptor.** It closes the port, then the descriptor,
  in that order and in one process: a descriptor closed under an open port may
  already be another file. It also monitors the service, and cleans up if the
  service goes.
- **`Result` on a running job** keeps the call and returns `{noreply, State}`.
  When the job ends, each call kept is answered with `dbus_connection:reply/3`.
- A reader that fails ends its own job, and no other.

### 3.3 The client

`checksum_client` is a `dbus_proxy` callback module too, under the same shape
of supervisor. Its functions are the ones a user runs in a shell:

| Function | Shows |
|---|---|
| `file/1` | A complete exchange: `Submit` with a descriptor, then `Result`, then `Forget` sent with `no_reply_expected` |
| `submit/1`, `result/2`, `forget/1` | The steps apart, with a timeout |
| `watch/0`, `unwatch/0` | `add_match/2` and `remove_match/2` for `Finished`, by path namespace |
| `finished/0` | What `handle_dbus_signal/2` collected, asked with `dbus_proxy:call/2` |
| `running/0` | A method of the bus that `dbus_bus` does not wrap, `NameHasOwner`, called with `dbus_rpc` |

- **The calls are made in the process of the caller**, with
  `dbus_proxy:rpc_call/2,3`, and never in a callback of the proxy.
- **The signal callback checks the interface and the member**: every process
  subscribed to a connection gets what any rule matched.
- **Where the descriptor comes from.** OTP documents no way to get the
  descriptor of an open *file*, but `socket:getopt(Socket, {otp, fd})` gives a
  socket's. `checksum_pipe` makes a pair of connected `local` sockets. `submit/1`
  passes one end and closes its copy once the message is sent; the content is
  written to the other.
- **The rule of `watch/0` names its sender.** Any program can send a signal with
  this interface, and only the bus knows who has the name.
- **`watch/0` is not repeated after a lost connection.** The process that asked is
  the caller, not the client, and it is the one to ask again.

### 3.4 When the connection is lost

Exports, match rules and names go with the connection. The example shows how
they come back: nothing is repaired, and the process that made them is started
again.

`dbus` restarts its connection itself, so the supervisor above it sees nothing
and does not restart the service. Today the service is left alive, deaf, and
bound to a dead connection (§4.1). With task 9.2 the proxy ends with its
connection, its supervisor starts it again, and `init/2` exports and requests
the name on the new connection.

A prototype that links the proxy to its connection behaves this way: after each
of three kills in a row, the service answered again within 2 ms. Jobs in
progress are lost, and the README of the example says so.

## 4. What the API lacks

Found while designing the example, on a private bus at `6dd85b1`. The issue asks
for these before the API is frozen.

### 4.1 A `dbus_proxy` outlives its connection, and hears nothing else

- When the connection ends, the proxy stays. `rpc_call/2` then exits with
  `noproc`, and no callback is called.
- `handle_info/2` drops every message that is not from the connection. A
  callback module cannot monitor its connection, a process of its own or a
  timer, and has no way to be told.

**Decided (9.2):** the proxy monitors its connection and stops when it ends;
and an optional callback, `handle_info/2`, gets the messages that are not the
connection's. The second is an addition. The first changes what a process does,
so it belongs before 1.0.0.

`dbus_bus` is a proxy too, under a supervisor that allows one restart in 5
seconds. The VM does not order the exit of the connection and the exit of a
proxy that stops because of it, so the supervisor could count two restarts and
give up. No test could provoke that order, in 850 tries. But `dbus` is
`rest_for_one` and replaces `dbus_bus` anyway, so the proxy it starts does not
stop by itself.

### 4.2 `dbus_rpc` leaves things behind

- **Descriptors leak.** A reply that carries descriptors is reduced to its
  body: `{ok, 0}`, an index into a list the caller never sees. Twenty such calls
  left twenty descriptors open, with no way to find or close them.
- **A late reply stays in the mailbox.** After `{error, timeout}`, the reply
  still arrives, as a `{dbus, _, method_return, _, _}` message nobody expects. A
  `gen_server` that makes calls gets it in `handle_info/2`.

**Decided (9.3):** after a timeout, `dbus_rpc` tells the connection that nobody
waits, and the connection drops the reply with its descriptors when it comes.
It keeps the serial until then: a reply it knows nothing of is published to
every subscriber. `call/2,3` closes the descriptors of a reply,
with a warning in the log. A new function, `dbus_rpc:call_message/2,3`, returns
the whole message to a caller that wants them.

### 4.3 Smaller

- `dbus:get_conn/1` and `get_proxy/1` can answer `undefined` or `restarting`,
  and their type, `gen_server:server_ref()`, did not say so. Fixed by 9.1.
- Descriptors are given to a message by updating its record,
  `Call#dbus_message{fds = [Fd]}`. It is documented, and works. No builder takes
  them. Left as it is: an option can be added after 1.0.0.

### 4.4 Found while writing it

For 9.7 to fix, file or accept.

- **A service has to close the descriptors of every call**, the ones it refuses
  included. Nothing reminds it, and a caller that adds one to each call exhausts
  those of the service.
- **Nobody can close the descriptors of a signal.** It goes to every subscriber
  with the same descriptors, and `dbus` always has one, `dbus_bus`. A subscriber
  that closes them closes those of the others, and `dbus_proxy` does not say
  whose they are.

## 5. The public API, and the example

[public-api.md](public-api.md) says what is public, and what that promises. This
is what the example uses of it, and why it leaves the rest. The list that is
checked is `exceptions/0`, in `checksum_SUITE` (§7).

| Module | Used by the example | Not used, and why |
|---|---|---|
| `dbus` | `start_link/1`, `get_conn/1`, `get_proxy/1` | `start_link/2`: no option is needed. `stop/1`: the supervisor stops it |
| `dbus_bus` | `request_name/3`, `add_match/2`, `remove_match/2` | `request_name/2`: `/3` with no option. `start_link/2`: done by `dbus` |
| `dbus_connection` | `export/2,3`, `send/2`, `reply/3`, the type `connection/0` | `subscribe/1`: done by `dbus_proxy`. `start_link/1,2`, `stop/1`, `get_guid/1`: for a connection without `dbus`. `unexport/2`: exports end with their process. `children/2`: for introspection |
| `dbus_proxy` | `start_link/4`, `call/2`, `rpc_call/2,3`, the callbacks | `call/3`, `get_conn/1`, `stop/1` |
| `dbus_rpc` | `call/2` | `call/3`: used through `rpc_call/3`. `call_message/2,3`: no method here returns a descriptor |
| `dbus_method_call` | `build/4` | `build/2,3`: shorter forms. `no_reply_expected/1`: `reply/3` reads it |
| `dbus_method_return` | `build/3` | `cast/1`: done by `dbus_rpc` |
| `dbus_error` | `build/3`, `unknown_object/1`, `unknown_interface/1`, `unknown_method/1` | `cast/1`: done by `dbus_rpc` |
| `dbus_signal` | `build/4` | `build/5`: a signal to one destination |
| `dbus_message` | `find_field/2`, `get_args/1`, `fd/2` | `find_field/3`, `get_body/1`, `get_type/1`, `get_serial/1`. `get_typed_args/1`: no variant here |
| `dbus_match` | the type `rule/0` | `to_binary/1`: done by `dbus_bus` |
| `dbus_fd` | `close/1`, `dup/1` | |
| `dbus_address` | | `parse/1`, `escape/1`, `unescape/1`: for a connection without `dbus` |
| `dbus.hrl` | the `FIELD_*` and `DBUS_ERROR_*` macros, `#dbus_message.fds` | `#dbus_variant{}`: no variant here |

## 6. Checked against the model

| Check | Answer |
|---|---|
| Repository and layer | **Decided:** erlang-dbus. The example is above the entry point. 9.2 is in the proxy; 9.3 is in `dbus_rpc` and the connection |
| Specification | **Decided:** nothing new is sent. `NO_REPLY_EXPECTED` is respected by `reply/3` |
| Public API | **Decided:** 9.2 and 9.3, before 1.0.0. Breaking only for code that relies on a proxy outliving its connection |
| Processes and delivery | **Decided:** §3.2 and §3.3. Nothing blocks the process that serves, and no call is made in a proxy's loop |
| Wire | **Decided:** `h`, `o` and `s` |
| The chain | **Decided:** ex_dbus needs nothing from this. Its `DBus.Proxy` wraps `dbus_proxy` and gets 9.2 when its pin moves. The new callback is optional, so its modules still compile |
| Failure | **Decided:** name taken, §3.2; no bus, the application does not start; service absent, the bus's `ServiceUnknown`; timeout, §2; connection lost, §3.4 |
| Tests and docs | **Decided:** §7 |

## 7. Tests and checks

`checksum_SUITE` is in the example and runs as a user's would, with `rebar3 ct`
in `examples/checksum`:

- The service runs in a second VM, started with `peer` over standard input and
  output, and the client in the VM of the suite. Both find the bus in their
  environment.
- The cases: a checksum compared with one that `crypto` computes; a timeout
  while the writing end is open; the reply to a call made before the end; the
  signal, seen by a client that did not submit; each refusal; a name already
  taken; the service back after its connection is killed; and `Submit` called by
  `busctl`.
- **It fails without a bus**, where the suites of the library skip. It has no
  other purpose, and a skipped run would pass CI.
- One case compares the calls the two applications make into `dbus`, read with
  `xref`, with the exports of the public modules. A function neither called nor
  on the list of exceptions fails the case, so a new public function has to be
  used or explained. So does an exception that is called, or no longer exported.
  The callbacks of behaviours are told by `behaviour_info/1`.

CI runs it on OTP 27, 28 and 29, and Dialyzer over the example on 29, which
checks the types of the library from the side of its user. `erlfmt` covers
`examples/` too.

The changes to the library have tests of their own: EUnit in `dbus_proxy`,
`dbus_rpc` and `dbus_connection`, and a case in `dbus_client_SUITE` that kills
the connection.

Each task passes `make checks`, `make tests` and
`dbus-run-session -- rebar3 ct`, and from 9.4 on, `dbus-run-session -- rebar3 ct`
in `examples/checksum`.

## 8. Tasks

Workstream 9, *Example application*.

| Task | Outcome | Requires |
|---|---|---|
| 9.1 | What is public API in 1.0.0 is written down, and the types of `get_conn/1` and `get_proxy/1` say what they answer | none |
| 9.2 | A `dbus_proxy` ends with its connection, and its callback module gets its own messages | none |
| 9.3 | A call that times out, or whose reply carries descriptors, leaves nothing behind | none |
| 9.4 | The checksum service answers `busctl`, and comes back after its connection is lost | 9.2 |
| 9.5 | The client uses the service from another VM: result, refusal, timeout and signal | 9.3, 9.4 |
| 9.6 | CI runs the example on each OTP release, and fails when a public function is neither used nor explained | 9.1, 9.5 |
| 9.7 | What was awkward to write is fixed, filed or accepted, and #29 is closed | 9.6 |

9.1, 9.2 and 9.3 are independent of each other.

## 9. Decided on review

- **9.2 and 9.3 come before the example.** Both are easier to change before
  1.0.0, and the example would otherwise teach a workaround for each.
- **The list of [public-api.md](public-api.md) is what 1.0.0 promises**, `dbus_address` and
  `dbus_connection:start_link/1,2` included: they are how a connection is made
  without `dbus`.
