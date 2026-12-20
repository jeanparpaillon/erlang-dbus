A native erlang implementation of D-Bus
==============================================

D-Bus is now largely used in a lot of applications for
language-independant, object-oriented RPC system.

The erlang platform needs an erlang native implementation.

[![CI](https://github.com/jeanparpaillon/erlang-dbus/actions/workflows/ci.yml/badge.svg)](https://github.com/jeanparpaillon/erlang-dbus/actions/workflows/ci.yml)
[![codecov](https://codecov.io/gh/jeanparpaillon/erlang-dbus/branch/master/graph/badge.svg?token=mLKxwRF4GV)](https://codecov.io/gh/jeanparpaillon/erlang-dbus)
[![Hex.pm](https://img.shields.io/hexpm/v/dbus.svg)](https://hex.pm/packages/dbus)

[**The guide**](guides/guide.md) goes from a first connection to a service of your own, and
[D-Bus types and Erlang values](guides/types.md) says how to write the arguments.

# Installation

In the `rebar.config` of your project:

```erlang
{deps, [{dbus, "1.0.0-rc.2"}]}.
```

It needs OTP 27 or later, and a C compiler: OTP has no function that closes a file
descriptor, so a small NIF does, and `rebar3` builds it with the rest. Without a
compiler the build stops on `cc: not found`.

This is a release candidate, and has to be named in full. `dbus` without a version gives
0.8.0, whose API is another one, and `"~> 1.0"` finds nothing.

# With a coding agent

The package has a file of rules for coding agents, `usage-rules.md`: what is easy to get
wrong, and that this is not the `dbus` 0.8 that an agent may know. It is that of the
version your project depends on.

## With rebar3

In the `CLAUDE.md` at the root of your project, a line of its own:

```markdown
@_build/default/lib/dbus/usage-rules.md
```

The file is there once the dependencies are fetched. `_build` is not in git, so this
comes first in each new clone:

```sh
rebar3 get-deps
```

For an agent that does not read `@`, say it in words, in its `AGENTS.md` for instance:

```markdown
Before you write code that uses `dbus`, read `_build/default/lib/dbus/usage-rules.md`.
If it is not there, run `rebar3 get-deps`.
```

## With mix

[usage_rules](https://hexdocs.pm/usage_rules) copies the rules into the `AGENTS.md` of the
project, or into its `CLAUDE.md`, and leaves the rest of that file as it is. It is one more
dependency, in `mix.exs`:

```elixir
{:dbus, "1.0.0-rc.2"},
{:usage_rules, "~> 1.3", only: :dev, runtime: false}
```

and an entry in `project/0`:

```elixir
usage_rules: [file: "AGENTS.md", usage_rules: [:dbus]]
```

`dbus` has to be in the dependencies of the project itself: usage_rules does not read those
of its dependencies.

This shows what it is about to write, and asks. Run it again after an update of `dbus`:

```sh
mix deps.get
mix usage_rules.sync
```

Where nobody can answer, as in a script, it needs `--yes`.

# Example

```erlang
Bus = system,  % or `session`, or an address as a binary: <<"unix:path=/run/user/1000/bus">>
dbus:start_link(Bus),
BusProxy = dbus:get_proxy(Bus),
{ok, primary_owner} = dbus_bus:request_name(BusProxy, <<"com.example">>).
```

`{ok, _}` is not ownership: `request_name/2,3` answers `{ok, in_queue}` or
`{ok, exists}` for a name another connection holds. `release_name/2` gives the
name back, where it would otherwise stay with the connection until that ends.

When the bus cannot be used, the error says why, for each address that was tried:

```erlang
{error, {shutdown, {failed_to_start_child, dbus_connection, {connect_failed, [{Address, Reason}]}}}}
```

A bus is started once in a VM: a second `dbus:start_link(system)` is
`{error, {already_started, Pid}}`. An application that does not know what else runs in its VM
gives a name, which then replaces the address:

```erlang
dbus:start_link(system, [{name, my_app}]),
Conn = dbus:get_conn(my_app),
BusProxy = dbus:get_proxy(my_app).
```

## When the bus goes away

A lost connection is made again at once. If the bus is not back by then, the supervisor that
`dbus:start_link/1,2` started stops, and the one above it has to deal with that. With
`{reconnect, true}`, it goes on and waits for the bus, however long that takes:

```erlang
dbus:start_link(system, [{name, my_app}, {reconnect, true}]),
{ok, Ref} = dbus:watch(my_app),
receive
    {dbus_up, Ref, Conn} -> Conn  % now, and again for each new connection
end.
```

`dbus:get_conn/1` is `undefined` while the bus is away. The names, exports and match rules of a
connection end with it: the process that watches makes them again when it receives `dbus_up`. The
first connection is not waited for: without a bus, `dbus:start_link/2` is still an error.

It has a connection to itself. Names, exports and match rules are not shared with the others on
the same bus, and `dbus:stop(my_app)` leaves theirs alone.

[`examples/checksum`](https://github.com/jeanparpaillon/erlang-dbus/tree/master/examples/checksum)
is a whole application, with its supervisor and its tests.

# Receiving signals

A broadcast signal reaches a connection only if the bus was given a match rule
for it. A rule is a list of restrictions, and a key left out is a wildcard:

```erlang
Conn = dbus:get_conn(Bus),
ok = dbus_connection:subscribe(Conn),
ok = dbus_bus:add_match(BusProxy, [
    {type, signal},
    {interface, <<"org.freedesktop.DBus.Properties">>},
    {member, <<"PropertiesChanged">>},
    {path, <<"/org/mpris/MediaPlayer2">>}
]),
receive
    {dbus, Conn, signal, _Serial, Message} ->
        dbus_message:get_body(Message)
end.
```

`dbus_bus:remove_match/2` takes the same rule back. The keys are those of the
[specification](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-routing-match-rules):
`type`, `sender`, `interface`, `member`, `path`, `path_namespace`,
`destination`, `{arg, {N, Value}}`, `{arg_path, {N, Value}}`, `arg0_namespace`
and `eavesdrop`. A rule can also be passed as a binary, which is sent to the
bus unchanged.

Rules belong to the connection: every subscriber of a connection receives what
any of its rules matches, and they are gone when the connection closes.

# Emitting signals

A signal is built with `dbus_signal:build/4,5` and sent like any other message.
It names the object it comes from, then its interface and its member, and its
body is the types and the values of its arguments:

```erlang
Signal = dbus_signal:build(
    <<"/com/example/Printer">>,
    <<"com.example.Printer">>,
    <<"JobDone">>,
    {[uint32, string], [42, <<"report.pdf">>]}
),
{ok, _Serial} = dbus_connection:send(Conn, Signal).
```

```sh
$ dbus-monitor --session "type='signal',interface='com.example.Printer'"
signal time=1797606000.123456 sender=:1.42 -> destination=(null destination) serial=3 path=/com/example/Printer; interface=com.example.Printer; member=JobDone
   uint32 42
   string "report.pdf"
```

That is a broadcast: the bus sends it to every connection that has a match
rule for it, and to no one when there is none. `{[], []}` is the body of a
signal with no argument.

`dbus_signal:build/5` takes `[{destination, Name}]` for a signal to one
connection. The bus delivers that one whatever the rules of its destination,
which is how to reach a peer that has had no time to add its rule.

There is no reply to a signal, and no export is needed to emit one: the path
says which object the signal is about, not which process sends it.

# Serving an object

A process serves an object by exporting its path on the connection. The method
calls to that path are then delivered to that process, and to no other. With
the bus started as in the example above:

```erlang
-module(greeter).
-include_lib("dbus/include/dbus.hrl").
-export([start/1]).

start(Bus) ->
    Conn = dbus:get_conn(Bus),
    ok = dbus_connection:export(Conn, <<"/com/example/Greeter">>),
    Proxy = dbus:get_proxy(Bus),
    {ok, primary_owner} = dbus_bus:request_name(Proxy, <<"com.example.Greeter">>),
    loop(Conn).

loop(Conn) ->
    receive
        {dbus, Conn, method_call, _Serial, Call} ->
            ok = dbus_connection:reply(Conn, Call, answer(Call)),
            loop(Conn)
    end.

answer(Call) ->
    case dbus_message:find_field(?FIELD_MEMBER, Call) of
        <<"Hello">> ->
            dbus_method_return:build(Call, [string], [<<"Hello, world">>]);
        _ ->
            dbus_error:unknown_method(Call)
    end.
```

```sh
$ dbus-send --session --print-reply --dest=com.example.Greeter \
    /com/example/Greeter com.example.Greeter.Hello
   string "Hello, world"
```

Who answers what:

- **A path nobody exported** is answered by the connection, with
  `org.freedesktop.DBus.Error.UnknownObject`.
- **A call to `org.freedesktop.DBus.Peer`** is answered by the connection too,
  on every path, exported or not: `Ping`, and `GetMachineId` with the ID in
  `/var/lib/dbus/machine-id` or `/etc/machine-id`. No process ever receives
  one.
- **Everything else on an exported path** is answered by its process, the calls it
  does not take included: the connection knows nothing of interfaces and
  members. `dbus_error:unknown_method/1` and `unknown_interface/1` build those
  refusals, `dbus_error:build/3` any other error, and
  `dbus_method_return:build/3` a result, whose body is the list of its
  arguments. `dbus_message:get_args/1` reads the arguments of the call, as a
  list too. A variant is its bare value there: `dbus_message:get_typed_args/1`
  gives it with its type, as a `#dbus_variant{}`.
- **A call flagged `NO_REPLY_EXPECTED`** gets no reply of either kind.
  `dbus_connection:reply/3` sends nothing for one, so a handler builds its
  answer without looking at the flag.

Export the objects first and request the name last: in the other order, a peer
that sees the name can call an object that is not there yet.

`dbus_connection:export/3` with `[subtree]` serves a path and every path below
it, and a more specific export inside the subtree takes its own calls. A path
has one process: a second one that exports it gets
`{error, {already_exported, Pid}}`. `dbus_connection:children/2` lists the names
exported below a path, by any process, for an object that answers `Introspect`.

An export lasts as long as its process and as its connection. When the
connection is restarted the exports are gone, as are the names: a process that
serves an object watches the connection and exports again on the new one.

A `dbus_proxy` callback module serves an object in the same way, by exporting
its path in `init/2` and answering in `handle_dbus_method_call/2`. The proxy does
the watching: it stops when its connection ends. Start it under a supervisor,
with a function that asks `dbus:get_conn/1` for the connection each time, and
`init/2` exports and requests the name again on the new one. Being supervised
after `dbus` is not enough by itself, because `dbus` restarts its connection
without its own supervisor noticing.

# Unix file descriptor passing

Supported on `unix:` transports, and only there: `tcp:` and `nonce-tcp:` sockets
cannot carry a descriptor at all, so `NEGOTIATE_UNIX_FD` is never sent over them
and such a connection authenticates with `agree_unix_fd = false`. Capability is
not agreement -- the peer still has to answer `AGREE_UNIX_FD`, and a message
carrying descriptors on a connection where it did not is
`{error, unix_fd_not_negotiated}` with nothing written.

A message carries its descriptors on `#dbus_message.fds`. The value of an `h`
(`unix_fd`) in a body is an **index into that list**, not a descriptor;
`dbus_message:fd/2` resolves one. The `UNIX_FDS` header field is synthesised
from `fds` while marshalling, so a caller sets `fds` and never the field. At
most `?MAX_UNIX_FDS` (16) descriptors travel with one message.

In a `dbus_proxy` callback module, the descriptors of a message are open while its
callback runs, and the proxy closes them when it returns. `dbus_fd:dup/1` gives a
copy that is yours to keep, and to close.

Any other process **owns** the descriptors it receives: they are open in this OS
process, they count against `RLIMIT_NOFILE`, and the library will not close
them. A signal gives each subscriber descriptors of its own. Consuming one -- `socket:open/1`, a port program, a NIF -- or
`dbus_fd:close/1` is the owner's job, and `dbus_fd:dup/1` is how one outlives
the message it arrived with. The descriptors nobody takes delivery of are the
library's and are closed with a logged warning: a message that fails to parse,
descriptors arriving when `AGREE_UNIX_FD` was never exchanged, and the queue
left over when a connection dies.

A method that **returns** a descriptor is called with
`dbus_rpc:call_message/2,3`, which gives the whole reply:

```erlang
{ok, Reply} = dbus_rpc:call_message(Conn, Call),
[Index] = dbus_message:get_args(Reply),
{ok, Fd} = dbus_message:fd(Index, Reply).
```

`dbus_rpc:call/2,3` returns the values of the reply alone, and closes its
descriptors, with a warning. Those of a reply that comes after the timeout, or after
its caller has ended, are closed too.

Descriptors **sent** stay the sender's. `sendmsg(2)` gives the peer a copy of
the open file description, not the number, so the descriptors in a message
passed to `dbus_connection:send/2` are still open here when it returns.

# Documentation

* [API documentation](doc/README.md)
* [What is covered of the D-Bus specification](docs/specification.md), section by section
* [D-Bus Specifications](https://dbus.freedesktop.org/doc/dbus-specification.html)
