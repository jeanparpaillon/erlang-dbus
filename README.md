A native Erlang implementation of D-Bus
=======================================

[![CI](https://github.com/jeanparpaillon/erlang-dbus/actions/workflows/ci.yml/badge.svg)](https://github.com/jeanparpaillon/erlang-dbus/actions/workflows/ci.yml)
[![codecov](https://codecov.io/gh/jeanparpaillon/erlang-dbus/branch/master/graph/badge.svg?token=mLKxwRF4GV)](https://codecov.io/gh/jeanparpaillon/erlang-dbus)
[![Hex.pm](https://img.shields.io/hexpm/v/dbus.svg)](https://hex.pm/packages/dbus)

`dbus` is a **client** of D-Bus, the message bus of Linux desktops and systems. It connects to a
bus, calls the methods of other programs, receives and emits signals, serves objects, and passes
file descriptors.

It is not a bus: it needs one that runs, `dbus-daemon` or `dbus-broker`. And it does not answer
`Introspect`, nor the interfaces `Properties` and `ObjectManager`, for the objects that you serve.

- [**The guide**](guides/guide.md) goes from a first connection to a service of your own.
- [D-Bus types and Erlang values](guides/types.md) says how to write the arguments.
- [The public API](docs/public-api.md) is what you can count on.
- [Upgrading from 0.8](guides/upgrading.md), whose API was another one.
- [What is covered of the D-Bus specification](docs/specification.md), section by section.
- [`examples/checksum`](https://github.com/jeanparpaillon/erlang-dbus/tree/master/examples/checksum)
  is a whole service and its client, with their supervisors and their tests.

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

# A connection, and a call

`dbus:start_link/1` connects to a bus, `session`, `system` or an address. It is a supervisor, and goes in
your own supervision tree, before what uses the connection:

```erlang
init([]) ->
    %% More than the one restart a supervisor allows by default: the client may be
    %% started before the new connection is there, which fails, and counts.
    Flags = #{strategy => rest_for_one, intensity => 5, period => 10},
    Children = [
        #{id => bus, type => supervisor, start => {dbus, start_link, [session]}},
        #{id => client, start => {checksum_client, start_link, []}}
    ],
    {ok, {Flags, Children}}.
```

Then any process calls a method, and waits for the answer. This one asks the bus whether somebody has
the name `?NAME`, which is `<<"org.example.Checksum">>`:

```erlang
running() ->
    Call = dbus_method_call:build(
        <<"NameHasOwner">>, <<"/org/freedesktop/DBus">>, {[string], [?NAME]}, [
            {interface, <<"org.freedesktop.DBus">>}, {destination, <<"org.freedesktop.DBus">>}
        ]
    ),
    {ok, Running} = dbus_rpc:call(dbus:get_conn(session), Call),
    Running.
```

[The guide](guides/guide.md) goes on from here: the errors of a call, signals, serving an object, file
descriptors, and a connection that is lost.

# With a coding agent

The package has a file of rules for coding agents, `usage-rules.md`: what is easy to get
wrong, and that this is not the `dbus` 0.8 that an agent may know. It is that of the
version your project depends on.

**With rebar3**, a line of its own in the `CLAUDE.md` of your project. The file is there after
`rebar3 get-deps`, which comes first in each new clone:

```markdown
@_build/default/lib/dbus/usage-rules.md
```

For an agent that does not read `@`, say it in words, in its `AGENTS.md` for instance: "Before you
write code that uses `dbus`, read `_build/default/lib/dbus/usage-rules.md`."

**With mix**, [usage_rules](https://hexdocs.pm/usage_rules) copies the rules into the `AGENTS.md` of the
project, and leaves the rest of that file as it is. In `mix.exs`, the dependencies, then an entry in
`project/0`:

```elixir
{:dbus, "1.0.0-rc.2"},
{:usage_rules, "~> 1.3", only: :dev, runtime: false}
```

```elixir
usage_rules: [file: "AGENTS.md", usage_rules: [:dbus]]
```

`dbus` has to be in the dependencies of the project itself. Then, and again after each update of `dbus`,
this shows what it is about to write, and asks. In a script, it needs `--yes`:

```sh
mix deps.get
mix usage_rules.sync
```
