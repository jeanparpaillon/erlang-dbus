# The example application: a service and its client on a real bus

**Feature:** [#81](https://github.com/jeanparpaillon/erlang-dbus/issues/81),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** done, in tasks 9.1 to 9.7
([#94](https://github.com/jeanparpaillon/erlang-dbus/issues/94) to [#100](https://github.com/jeanparpaillon/erlang-dbus/issues/100))

This is the design of the project in `examples/checksum`, and of what writing it
changed in the library before 1.0.0.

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
  rebar.config             {deps, [{dbus, <version>}]}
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
- **A job reads a copy of the descriptor**, made with `dbus_fd:dup/1`: the proxy
  closes those of a call when the callback returns (§4.1). A call that is refused
  needs nothing.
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

`dbus` restarts its connection itself, so the supervisor above it sees nothing.
It sees the service, which ends with the connection: it starts it again, and
`init/2` exports and requests the name on the new connection. A start that comes
before the new connection is there fails, and counts, so the supervisor allows a
few in a row.

Jobs in progress are lost, and the README of the example says so.

## 4. What writing it changed in the library

The example is the first application written on the API of 1.0.0. What was awkward
in it was changed, filed or accepted before the API is frozen.

### 4.1 Changed

| What was found | What was done |
|---|---|
| A `dbus_proxy` outlived its connection, deaf. Its callback module was not told, and heard of no other message either | It stops with its connection, and the optional callback `handle_info/2` gets the other messages (9.2) |
| `dbus_rpc:call/2,3` left open the descriptors of a reply, and a late reply came into the mailbox of the caller | It closes them, and the connection drops a reply that nobody waits for. `call_message/2,3` returns the whole reply (9.3) |
| The types of `dbus:get_conn/1` and `get_proxy/1` did not say `undefined` and `restarting` | They do (9.1) |
| A service had to close the descriptors of every call, the ones it refuses included. One that did not know was left with those of anybody who sent some | A proxy closes the descriptors of a message when its callback returns. `dbus_fd:dup/1` keeps one (9.7) |
| A signal gave the same descriptors to every subscriber, and none could close them | Each subscriber has its own (9.7) |
| A call whose connection ended waited for its whole timeout, for ever with `infinity`; on a connection already gone it exited with `noproc` | `{error, {connection_down, Reason}}`, at once, in both cases (9.7) |
| A connection given to `dbus_rpc` by its registered name never got its reply | It does (9.7) |

`dbus_bus` is a proxy too, and does not stop by itself when `dbus` starts it. The
VM does not order the exit of the connection and that of a proxy that stops
because of it, so the supervisor, which allows one restart in 5 seconds, could
count two and give up. No test could provoke that order, in 850 tries. But `dbus` is
`rest_for_one` and replaces `dbus_bus` anyway.

A process that uses `dbus_connection` without a proxy owns the descriptors of what
it receives, as before: the connection cannot know when it is done with them.

### 4.2 Filed, for after 1.0.0

Each is an addition.

- Two applications of one VM could not both start `dbus` on the same bus
  ([#103](https://github.com/jeanparpaillon/erlang-dbus/issues/103)): they can, with the
  option `{name, Name}`.
- ex_dbus uses functions that are internal
  ([#104](https://github.com/jeanparpaillon/erlang-dbus/issues/104)).

### 4.3 Accepted

- **Descriptors are given to a message by updating its record**,
  `Call#dbus_message{fds = [Fd]}`. No builder takes them. It is documented and
  works, and an option can be added later.
- **`get_conn/1` answers `undefined` or `restarting`** while there is no
  connection. `dbus_rpc` and `dbus_proxy:start_link/4` take either, and fail as
  for a connection that is gone, so a caller needs no case of its own.
- **`{error, timeout}` may come late**, by 5 seconds at most, when the connection is
  blocked writing: the caller asks it to forget the call. A call that cannot even
  be handed to such a connection in 5 seconds exits, as any `gen_server:call/2`.
- **A process that starts a proxy and is not a supervisor** ends with it, unless it
  traps exits. A link does that everywhere in OTP.
- **A name stays with its connection** when the process that asked for it ends alone.
  Started again, that process is answered `already_owner`.

## 5. The public API, and the example

[public-api.md](public-api.md) says what is public, and what that promises. This
is what the example uses of it, and why it leaves the rest. The list that is
checked is `exceptions/0`, in `checksum_SUITE` (§7).

| Module | Used by the example | Not used, and why |
|---|---|---|
| `dbus` | `start_link/1`, `get_conn/1`, `get_proxy/1` | `start_link/2`: no option is needed. `stop/1`: the supervisor stops it |
| `dbus_bus` | `request_name/3`, `add_match/2`, `remove_match/2` | `request_name/2`: `/3` with no option. `release_name/2`: the name goes with the connection. `unique_name/1`: the service has a name. `start_link/2`: done by `dbus` |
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
| Repository and layer | **Decided:** erlang-dbus. The example is above the entry point. The changes of §4.1 are in the proxy, `dbus_rpc` and the connection |
| Specification | **Decided:** nothing new is sent. `NO_REPLY_EXPECTED` is respected by `reply/3` |
| Public API | **Decided:** §4.1, before 1.0.0. Breaking for code that relies on a proxy outliving its connection, that closes the descriptors of a message in a callback, or that catches the `noproc` of a call |
| Processes and delivery | **Decided:** §3.2 and §3.3. Nothing blocks the process that serves, and no call is made in a proxy's loop |
| Wire | **Decided:** `h`, `o` and `s` |
| The chain | **Decided:** ex_dbus needs nothing from this. Its `DBus.Proxy` wraps `dbus_proxy` and gets §4.1 when its pin moves. The new callback is optional, so its modules still compile. Its servers do not use a proxy, and own their descriptors |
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

CI runs it on OTP 27, 28 and 29, on the package that would be published
([releasing.md](releasing.md) §3.3), and Dialyzer over the example on 29, which
checks the types of the library from the side of its user. `erlfmt` covers
`examples/` too.

The changes to the library have tests of their own: EUnit in `dbus_proxy`,
`dbus_rpc` and `dbus_connection`, and a case in `dbus_client_SUITE` that kills
the connection.

## 8. Decided on review

- **The library was changed before the example was written**, for what was known then.
  The example would otherwise have taught a workaround for each.
- **The list of [public-api.md](public-api.md) is what 1.0.0 promises**, `dbus_address` and
  `dbus_connection:start_link/1,2` included: they are how a connection is made
  without `dbus`.
