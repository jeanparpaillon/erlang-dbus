# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A native Erlang implementation of the D-Bus protocol, published on Hex as `dbus`.
`ex_dbus` (separate repository) is the Elixir layer on top of it.

`master` is the default branch, where the work is: a near-complete rewrite, which
1.0.0 is the first version of. The old code base is the tag `v0.8.0`; most of its modules (`gen_dbus`,
`dbus_introspect`, `dbus_peer_connection`, `dbus_service*`, `dbus_bus_connection`,
…) no longer exist here.

When a document and `src/` disagree, `src/` is right. The design *rationale* in
`docs/arch.md`, `docs/addresses.md` and
`docs/dbus-unix-fd-passing.md` is current and worth reading before touching
those layers. `docs/specifications.html` is a local copy of the D-Bus
specification; the code comments cite its section names.

## Commands

Requires OTP 27+ (the code uses `-moduledoc`/`-doc`), `rebar3`, and a C compiler
for the `dbus_fd` NIF. CI runs OTP 27, 28 and 29, EUnit and Common Test
included, and compiles `src/` with warnings as errors on each; PropEr, coverage,
Dialyzer and the formatting run on 29 only.

```sh
make build        # rebar3 compile (also builds priv/dbus_fd.so through the pc plugin)
make checks       # fmt + warnings + lint + dialyze
make tests        # eunit + props + ct
make coverage-check   # after it: no function without a test, and a floor in percent
make example      # the suite of examples/checksum, on a bus of its own
make package      # the Hex package: its contents, then the example on it
make docs-check   # HexDocs: the public API alone, documented; the code of the guide; no dead link
make specification  # docs/specification.md: a line for each section, and tests that exist
make check-version TAG=v1.0.0   # vsn against the ChangeLog, and the tag if given
make installed VERSION=1.0.0    # a new project and the example, on that version from Hex
make fmt          # rebar3 fmt --check; run `rebar3 fmt` to rewrite files
make warnings     # rebar3 as check compile: a warning is an error there
make lint         # rebar3 lint (elvis), and no EUnit test that asserts nothing
make dialyze
make props PROPS_ITER=200   # PropEr, default 1000 iterations
make docs         # rebar3 edoc; `rebar3 ex_doc` builds the HTML site
```

Running one thing:

```sh
rebar3 eunit --module=dbus_sasl
rebar3 proper -m prop_dbus_rpc -p prop_no_reply_expected -n 100
rebar3 ct --suite test/dbus_unix_fd_SUITE --group tcp
rebar3 ct --suite test/dbus_unix_fd_SUITE --case descriptor_survives_the_bus
```

`dbus_unix_fd_SUITE` needs `dbus-daemon` on `PATH`, and its `unix` group needs a
session bus, as do all of `dbus_bus_SUITE`, `dbus_export_SUITE`, `dbus_monitor_SUITE`,
`dbus_signal_SUITE`, `dbus_wire_SUITE` and `dbus_client_SUITE`, and the `bus`
group of `dbus_usage_rules_SUITE`. They **skip rather than fail** when those are
missing, so a green run is not proof they ran. Some cases of `dbus_export_SUITE`
also skip without `dbus-send`, one of `dbus_signal_SUITE` without
`dbus-monitor`, and the `received` group of `dbus_wire_SUITE` without `busctl`.
With `CI` set, as in CI, a skip is a failure (`test/dbus_cth_no_skip.erl`):
`CI=1 dbus-run-session -- rebar3 ct` is the run that proves something.

## Tests

Three kinds, in three places:

- **EUnit** tests are inline, at the bottom of each `src/` module under
  `-ifdef(TEST)`. There are no EUnit files in `test/`.
- **PropEr** properties are `test/prop_*.erl`. `test/dbus_marshaller_gen.erl`
  holds the generators and the oracles transcribed from the specification
  (`alignment/1`, `fixed_width/1`, `spec_figure/0`). Those oracles deliberately
  duplicate knowledge the marshaller has: do not replace them with calls into
  `dbus_marshaller`. The oracle of `prop_dbus_export` is written the same way,
  from `docs/serving-objects.md`.
- **Common Test** suites are `test/*_SUITE.erl` and talk to a real `dbus-daemon`.
  `dbus_client_SUITE` is the one that goes through the entry point,
  `dbus:start_link/1,2`; the others start `dbus_connection` themselves.
  `dbus_usage_rules_SUITE` takes its code out of `usage-rules.md`, compiles it and
  runs it. `dbus_auth_SUITE` has no bus: it authenticates against a server that
  follows a script. All of the others skip without a `unix:` session bus, the `tcp`
  group of `dbus_unix_fd_SUITE` and the cases that only compile the rules excepted.
  `dbus_auth_server` is that server, which `dbus_client_SUITE`
  puts before the bus in an address. `dbus_export_object` is the `dbus_proxy`
  callback module `dbus_export_SUITE` serves an object with. `dbus_wire_SUITE`
  has sd-bus, through `busctl`, write what this library reads; the messages
  written by GLib are EUnit tests of `dbus_marshaller`, kept as bytes.
- **The example**, `examples/checksum`, is a project of its own that depends on
  `dbus` through `_checkouts`. Its `checksum_SUITE` runs a client and a service in
  two VMs, and **fails** without a session bus. One case compares the calls of the
  example with the exports of the public modules: a function added to one of them
  is used there, or explained in the suite's `exceptions/0`. CI runs it on the Hex
  package and not on the repository (`make package`, `tools/package.sh`), so a file
  missing from the package fails there.
- **Every function of `src/` is reached by a test**, of any of the three kinds:
  `tools/coverage.escript` fails with the name of one that is not. One that no test
  can reach has a line in its `exceptions/0`, with the reason. Remove what has no
  reason. `COVERAGE_FLOOR`, in the `Makefile`, is not a goal: it is under what is measured.
- **No test compares two durations.** It proves an outcome, or counts reductions
  (`docs/large-messages.md`).
- **Non-delivery is never asserted by waiting.** A case sends what must not
  arrive before something that must, and looks at what arrives first.

PropEr is GPL-3.0 and this application is Apache-2.0, so PropEr must stay in the
`test` profile. `rebar.config` defines `TEST` explicitly for that profile because
`rebar3 proper` does not inject it; the properties call internal functions
that are only exported under `TEST`.

## Architecture

The layers, bottom up. Each one only knows the one below it.

1. **Address** — `dbus_address:parse/1` turns an address string
   (`unix:path=…;tcp:host=…`) into a list of `#dbus_address{}`. Syntax only: it
   does not validate options against the scheme.
2. **Transport** — `dbus_transport` is both the behaviour and the socket core
   (`send`, `recv`, `close`, `SCM_RIGHTS` fd passing over `m:socket`). The
   per-scheme modules (`dbus_transport_unix`, `_tcp`, `_nonce_tcp`) implement
   only `connect/1` and `support_unix_fd/0`. Client only: nothing listens.
   The transport carries raw bytes and never frames them.
3. **Authentication** — `dbus_auth_client_mech:try_auth/2` drives the SASL
   conversation: it sends a bare `AUTH`, reads the mechanisms from the
   `REJECTED` reply, and tries the ones it implements in the order the server
   listed them (`EXTERNAL`, `DBUS_COOKIE_SHA1`, `ANONYMOUS`, each a
   `dbus_auth_client_mech` callback module). `dbus_sasl` is the stateless line
   codec. `NEGOTIATE_UNIX_FD` is sent only when the transport supports it.
4. **Wire format** — `dbus_marshaller` encodes and decodes messages and
   signatures. `dbus_valid` has one predicate per rule of "Valid Names", "Valid
   Object Paths" and the like, and the table of the header fields: a check of what
   is valid goes there, not where it is needed. What is only forbidden to send is
   in `dbus_marshaller`. The `dbus_method_call`, `dbus_method_return`, `dbus_error` and
   `dbus_signal` modules build `#dbus_message{}` records; `dbus_message` reads
   them.
5. **Connection** — `dbus_connection` is a `gen_server` owning one transport. It
   connects and authenticates **synchronously in `init/1`**, trying each address
   in turn, then spawns a linked reader process that forwards raw data to it.
   It frames messages, allocates every outgoing serial, and dispatches. It
   also holds which process exported which object path.
6. **Proxy** — `dbus_proxy` is a behaviour (a `gen_server` wrapping a callback
   module) that subscribes to a connection and receives its messages. A
   callback module that exports a path in `init/2` serves that object. A proxy
   stops when its connection ends, and its supervisor starts it again; only the
   one `dbus` starts for the bus waits to be stopped.
   `dbus_bus` is the one implementation shipped: it sends `Hello` in `init/2`
   and exposes `RequestName`, `ReleaseName`, `AddMatch` and `RemoveMatch` (`dbus_match` writes
   the rule string).
7. **Entry point** — `dbus:start_link/1,2` is a `rest_for_one` supervisor
   starting a `dbus_connection` then a `dbus_bus`, both registered under names
   derived from the address (`dbus_session_conn`, `dbus_session_proxy`, …).
   With `{reconnect, true}`, `dbus_reconnect` is started before them, and makes a lost
   connection again, with a delay, in place of the supervisor.
   `dbus.app.src` has no `mod`: the application starts nothing by itself, the
   user embeds this supervisor.

### How a message reaches a process

Every delivery has the shape `{dbus, ConnPid, Type, Serial, Message}`.

- **Replies** (`method_return`, `error`): `dbus_connection:send/2` records
  `{Serial, From, Peer}` in an ETS table for each method call that expects a reply.
  `Peer` is whom the call was made to, a unique name or the bus: a reply whose
  `SENDER` is another, the bus excepted, answers no call. It is `any` for a
  well-known name (`docs/conformance.md` §2.9).
  The reply goes straight to the process that called `send/2`. One that
  `dbus_rpc` gave up waiting for (`abandon/2`) is dropped, its descriptors closed.
  So are the descriptors of one whose caller has ended. One that answers no call is
  dropped too: published, it was taken for the answer to a later call
  (`docs/conformance.md` §2.8).
- **Method calls** go to the one process that exported their object path with
  `dbus_connection:export/2,3`: the exact export first, then the longest
  subtree that contains the path. Routing reads `PATH` and nothing else. The
  connection answers two kinds of call itself: one to
  `org.freedesktop.DBus.Peer`, on any path and before the exports are read
  (`dbus_peer`), and one to a path nobody exported, with
  `org.freedesktop.DBus.Error.UnknownObject`. A method call is never published
  to subscribers, except on a connection started with `{monitor, true}`, which
  watches a bus: it publishes every call, answers none and refuses exports
  (`docs/conformance.md` §2.7). `dbus_connection:children/2` lists the names exported below a
  path, by any process; answering `Introspect` with them is the exporter's.
- **Signals**, and the replies to others on a `{monitor, true}` connection, go to **every** process
  that called `dbus_connection:subscribe/1`. The connection holds its
  subscribers itself, as it does its exports: connections share no process, so
  one ends without the others. There is no filtering by path, interface or
  member on this side: a match rule added through `dbus_bus` belongs to the
  connection, so every subscriber sees what any rule matches.
- **A message of an unknown type** goes to nobody: the connection drops it when
  it dispatches, and closes its descriptors.

The process that receives a method call owns its reply, whatever the call is,
`UnknownInterface` and `UnknownMethod` included. It answers with
`dbus_connection:reply/3`, which sends nothing for a call flagged
`NO_REPLY_EXPECTED`. An export lasts as long as its process and as the
connection: after a connection restart, a serving process exports again.
`docs/serving-objects.md` has the design, and "Serving an object" in
`guides/guide.md` is the user-facing contract.

Because replies go to the sending process, `dbus_rpc:call/2,3` must run in the
process that will wait for the answer: it does a selective `receive` on the
serial. `dbus_proxy:rpc_call/2,3` therefore fetches the connection pid from the
proxy and makes the call **in the caller's process**, not inside the proxy.

### File descriptors

`#dbus_message.fds` carries the descriptors; an `h` (`unix_fd`) value in a body
is an **index** into that list, resolved with `dbus_message:fd/2`. The
`UNIX_FDS` header field is synthesised while marshalling and is never set by
hand. Received descriptors belong to the process that receives the message, and a
message published to several subscribers gives each its own copies. `dbus_proxy`
closes those of a message when its callback returns; beside that, the library
closes only the ones nobody took delivery of. `dbus_fd` is a small NIF
(`c_src/dbus_fd.c`) because OTP has no `close(2)` for a raw descriptor. The
section "File descriptors" of `guides/guide.md` is the user-facing contract.

## Not implemented

Do not assume these exist; each has an open GitHub issue.

- `Properties`, `Introspectable` and `ObjectManager`. They need an interface
  contract and are ex_dbus's, not this library's (ex_dbus#1 has the scope of each
  repository). `Peer` is the one standard interface answered here.

## Conventions

- `docs/public-api.md` lists what is public and what 1.0.0 promises of it. An
  export added to a public module, or a change of one it names, changes that
  page; any other module is internal, and not on HexDocs: no page that is
  published refers to it. A new public module is in `filter_modules` and
  `groups_for_modules`, in `rebar.config`, too.
- In a public module, each public function, type and callback has a `-doc`, and each
  other function that is exported, a `gen_server` callback for one, has `-doc false`.
  The types of `dbus.hrl` have theirs in that file, and none is hidden: the compiler
  would warn of it in the modules of the users.
- `usage-rules.md` tells the coding agent of a user how to use this library, and is in
  the package. A change of the public API, or of what is easy to get wrong in it,
  changes that file too. At most 150 lines, no relative link, and no mention of ex_dbus.
- `docs/specification.md`, on HexDocs, says what is covered of the D-Bus specification and
  names the tests that prove it. A change of what is covered, or of the name of such a test,
  changes that page. What is found missing is written there, and filed.
- Names, paths, interfaces and members are **binaries**, not atoms or strings.
- A received `ay` is a binary, at any depth. An array of any other type is a list, and a
  dict is a map.
- A message body with one argument decodes to the bare value, not a 1-tuple.
  A body given to a builder is always the list of its arguments, and
  `dbus_message:get_args/1` reads that list from any message.
- `guides/types.md`, on HexDocs, says which Erlang value is which D-Bus type. The EUnit tests
  `types_page_*` of `dbus_marshaller` read its tables and try each row: a change of what is sent or
  received changes that page. A type added to `dbus_type()` wants its line there.
- The Erlang of `README.md`, `guides/guide.md` and `guides/upgrading.md` is quoted from `examples/checksum`, whose suite runs it:
  `tools/check-guide.escript` fails for a block that is not there line for line. A change of the
  example changes the page, and code that a page wants is written in the example first.
- A builder never sets the `SIGNATURE` or `UNIX_FDS` header field: the
  marshaller writes both, and refuses those of a caller.
- Code is formatted with `erlfmt`, and `src/` compiles without a warning. Only the
  `check` profile makes one an error: in the default `erl_opts`, it would reach
  whoever depends on this application.
- `elvis.config`: every disabled rule is deliberate and commented. Fix a new
  violation in the code, not by relaxing the config.
- `tools/check-links.escript` fails for a link of a document to a file of this repository that is not
  there, relative or on GitHub. A published page links to another with a relative link, which works
  on GitHub and on HexDocs: an absolute one may lead to another version.
- Documentation uses `-moduledoc` and `-doc` attributes, not EDoc comments.
- Comments in this code base explain *why* a line is the way it is, often with
  the specification clause or the failure it prevents. Keep that standard when
  changing the code they describe.

## Planning files and releases

- `CONTRIBUTING.md` is the public digest of how both repositories file,
  number, take and close their work: where an issue goes, the workstreams, the
  draft, Acceptance, filing by hand, closing. A change of those conventions
  changes it; how a story is cut or a feature planned is not there.
- `docs/issues/<workstream>_<n>.md` are draft issues with a fixed header
  (`**Workstream:**`, `**Context:**`, `**Requires:**`, `**State:**`),
  `CONTRIBUTING.md` has the format. ex_dbus's issues are in its own tracker,
  `jeanparpaillon/ex_dbus`.
- The process skills, `user-story`, `plan-feature` and `draft-issue`, are not
  in this repository: the maintainer's MCP server, `the-loop`, serves them,
  as `the-loop:<skill>`, with D-Bus's part. A session that does not have them
  says so, and does not plan or file from memory: a contributor follows
  `CONTRIBUTING.md`.
- `.claude/skills/` holds the working guide of each workstream while it runs,
  and `janitoring`.
- A release is a `v*` tag, pushed by the maintainer:
  `.github/workflows/release.yml` runs `ci.yml`, publishes the package and HexDocs
  without a stored key, then installs them. The same workflow started by hand is a
  rehearsal, and never publishes. `vsn` in `src/dbus.app.src` and the title of the top
  `ChangeLog` entry are the version, and change together. `docs/releasing.md`
  is the design.
