# Guide

This page goes from a first connection to a service of your own, in the order in which you need
things. It is for who knows Erlang, and a little of D-Bus.

Its code is that of
[`examples/checksum`](https://github.com/jeanparpaillon/erlang-dbus/tree/master/examples/checksum), a
service and its client that run as they are. The service computes the SHA-256 of what it reads from a
file descriptor: `Submit` takes the descriptor and gives the path of a job, the `Result` of the job is
the checksum, and the signal `Finished` tells everybody of it.

## What this library is

`dbus` is a **client** of D-Bus, and not a bus. It connects to the one that runs already,
`dbus-daemon` or `dbus-broker`: that of the session of the user, or that of the system. There it calls
the methods of others, receives their signals, and serves objects that others call.
[What is covered of the specification](../docs/specification.md) has the details, section by section.

It does not answer `Introspect`, nor the interfaces `Properties` and `ObjectManager`, for the objects
that you serve. It carries these calls as it does any other: you can make them, and answer them.

Four words are used all along:

| Word | Is | In the example |
|---|---|---|
| Name | Who is called: a connection to the bus, by a name that it asked for | `org.example.Checksum` |
| Object | What is called there, by its path | `/org/example/Checksum/jobs/1` |
| Interface | A group of methods and signals of an object | `org.example.Checksum` |
| Member | A method or a signal of an interface | `Result`, `Finished` |

A name and an interface are often written the same, as here, and are two things all the same. In
Erlang, each of these is a binary:

```erlang
-define(NAME, <<"org.example.Checksum">>).
-define(INTERFACE, <<"org.example.Checksum">>).
-define(PATH, <<"/org/example/Checksum">>).
-define(JOBS, <<"/org/example/Checksum/jobs">>).
```

## Connecting

The application `dbus` starts nothing by itself. `dbus:start_link/1` is a supervisor, which connects to
a bus and has its place in your own supervision tree, before what uses it:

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

`session` is the bus to connect to. It may also be `system`, or an address as a binary, such as
`<<"unix:path=/run/user/1000/bus">>`. The connection is there when `dbus:start_link/1` returns, and
when there is no bus it is an error.

Then two functions find what was started, anywhere in the VM:

- `dbus:get_conn/1` gives the connection, to call methods, send signals and export objects;
- `dbus:get_proxy/1` gives the proxy of the bus, which the functions of `m:dbus_bus` take, to ask for a
  name or for signals.

**Ask each time, and do not keep the pid**: that of a lost connection is of no use. Both may give
`undefined` or `restarting`, when there is no connection.

A bus is started once in a VM, and a second `dbus:start_link(session)` is an error. An application that
does not know what else runs in its VM, and any library, gives a name to its own connection:
`dbus:start_link(session, [{name, my_app}])`. Then `dbus:get_conn(my_app)` finds it.

## Calling a method

A call is built first, and then sent. `dbus_method_call:build/4` takes the method, the object, the
arguments and the options, among which are the interface and the name of who is called. A client that
always calls the same service has a function for it:

```erlang
call(Path, Member, Args, Options) ->
    dbus_method_call:build(Member, Path, Args, [
        {interface, ?INTERFACE}, {destination, ?NAME} | Options
    ]).
```

This is the simplest call that there is, to the bus itself, which has methods as any service does. It
asks whether somebody has the name:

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

The arguments are the list of their types and the list of their values, `{[string], [?NAME]}`, and `[]`
when there are none. [D-Bus types and Erlang values](types.md) says how to write each type, and what is
received for it.

`dbus_rpc:call/2` sends the call and waits for the answer. **It runs in the process that calls it**, and
waits there, for 5 seconds at most. `dbus_rpc:call/3` takes another timeout. There are three outcomes:

- `{ok, Value}`: what the method returned. It is the bare value when there is one, a tuple when there
  are several, and `undefined` when there is none.
- `{error, {Name, Text}}`, or `{error, Name}` without a text: the service refused, or the bus did. With
  nobody to answer, it is the bus, with `org.freedesktop.DBus.Error.ServiceUnknown`.
- `{error, timeout}`: nothing came in time. The method may have run all the same.

Two other errors are not answers: `{error, {connection_down, Reason}}`, when the connection is lost or is
not there, and `{error, {marshal, Reason}}`, when the arguments do not fit their types and nothing was
sent.

`Result` answers when the job ends, so the example lets its caller say how long to wait:

```erlang
result(Job, Timeout) ->
    dbus_proxy:rpc_call(?MODULE, call(Job, <<"Result">>, [], []), Timeout).
```

`dbus_proxy:rpc_call/3` is `dbus_rpc:call/3` on the connection of a proxy, which the next section is
about. The call is made in the process that calls `result/2`, and not in the proxy. So a proxy does not
use it on itself: in a callback, use `dbus_rpc:call/2`.

With the option `no_reply_expected`, nothing is waited for, and the call returns `ok`.
With `allow_interactive_authorization`, the service may ask the user, through polkit or the like, before
it answers: give the call a timeout long enough for a person. Without it, such a service may refuse with
`?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED`, of `dbus.hrl`, where it would have asked.

## Receiving signals

The bus sends a signal to the connections that asked for it, and to no other. Asking is a match rule, a
list of what the signal has to fit:

```erlang
finished_rule() ->
    [
        {type, signal},
        {sender, ?NAME},
        {interface, ?INTERFACE},
        {member, <<"Finished">>},
        {path_namespace, ?JOBS}
    ].
```

`dbus_bus:add_match/2` gives it to the bus, and `dbus_bus:remove_match/2` takes it back:

```erlang
watch() ->
    dbus_bus:add_match(dbus:get_proxy(session), finished_rule()).
```

The signals then come to the processes that subscribed to the connection. The usual one is a
`m:dbus_proxy`: a process with a callback module, as a `gen_server` is, that subscribes by itself. Its
callback for a signal is `c:dbus_proxy:handle_dbus_signal/2`:

```erlang
handle_dbus_signal(Signal, Finished) ->
    case
        {
            dbus_message:find_field(?FIELD_INTERFACE, Signal),
            dbus_message:find_field(?FIELD_MEMBER, Signal),
            dbus_message:get_args(Signal)
        }
    of
        {?INTERFACE, <<"Finished">>, [Checksum]} ->
            Job = dbus_message:find_field(?FIELD_PATH, Signal),
            {noreply, [{Job, Checksum} | Finished]};
        _ ->
            {noreply, Finished}
    end.
```

**It looks at what it received, though there is a rule.** The rule belongs to the connection: each of
its subscribers gets what the rules of all the others match, and the signals of the bus itself, such as
`NameAcquired`. So the last clause ignores what is not known.

`dbus_message:get_args/1` gives the arguments of any message, always as a list, and
`dbus_message:find_field/2` what is in its header. The macros of the fields are in `dbus.hrl`:

```erlang
-include_lib("dbus/include/dbus.hrl").
```

The documentation of `m:dbus_proxy` has the other callbacks. A process that is no proxy calls `dbus_connection:subscribe/1`, and receives
`{dbus, Conn, signal, Serial, Message}`.

## Serving an object

A process serves an object when it exports the path of that object on the connection. The calls to this
path then come to it, and to no other process. A proxy does it in `c:dbus_proxy:init/2`:

```erlang
init(Conn, []) ->
    ok = dbus_connection:export(Conn, ?PATH),
    ok = dbus_connection:export(Conn, ?JOBS, [subtree]),
    case dbus_bus:request_name(dbus:get_proxy(session), ?NAME, [do_not_queue]) of
        {ok, Owner} when Owner =:= primary_owner; Owner =:= already_owner ->
            %% The name is the connection's, not this process's: started again on
            %% the same connection, the service finds that it has it already.
            ?LOG_NOTICE("Serving ~s", [?NAME]),
            {ok, #state{conn = Conn}};
        {ok, exists} ->
            {error, {name_taken, ?NAME}};
        {error, Reason} ->
            {error, {name_refused, Reason}}
    end.
```

- `dbus_connection:export/2` is for one path. `dbus_connection:export/3` with `subtree` is for a path
  and all those below it, here for jobs that come and go.
- **The name comes last.** Who sees the name may call at once, and the objects are there by then.
- **`{ok, _}` does not say that the name is yours.** `exists` is a refusal, and so is `in_queue`, which is
  the answer without `do_not_queue`: `dbus_bus:request_name/3` explains each.

The calls come to `c:dbus_proxy:handle_dbus_method_call/2`. Which object, which interface and which
method are in the header:

```erlang
handle_dbus_method_call(Call, State) ->
    route(
        dbus_message:find_field(?FIELD_PATH, Call),
        dbus_message:find_field(?FIELD_INTERFACE, Call),
        dbus_message:find_field(?FIELD_MEMBER, Call),
        Call,
        State
    ).
```

**Each call has an answer, and it is yours to give**, even when it is a refusal. The example looks at the
object, at the interface, then at the method, so that the error says what is wrong first:

```erlang
route(?PATH, Interface, Member, Call, State) ->
    case known(Interface) of
        true -> checksum(Member, Call, State);
        false -> {reply, dbus_error:unknown_interface(Call), State}
    end;
route(Path, Interface, Member, Call, #state{jobs = Jobs} = State) ->
    case {Jobs, known(Interface)} of
        {#{Path := Job}, true} -> job(Member, Path, Job, Call, State);
        {#{Path := _}, false} -> {reply, dbus_error:unknown_interface(Call), State};
        {_, _} -> {reply, dbus_error:unknown_object(Call), State}
    end.

known(undefined) -> true;
known(Interface) -> Interface =:= ?INTERFACE.
```

A call may have no interface: it is then `undefined`, and the method alone says what is wanted.

An answer is built from the call that it answers: with `dbus_method_return:build/3`, which takes the
types and the values of what is returned, or with `m:dbus_error`. `{reply, Reply, State}` sends it, or
sends nothing when the caller said that it wants no reply.

```erlang
result({checksum, Checksum}, Call) ->
    dbus_method_return:build(Call, [string], [Checksum]);
result(failed, Call) ->
    dbus_error:build(Call, ?DBUS_ERROR_FAILED, <<"The descriptor could not be read.">>).
```

Some calls never come to your process. The connection itself answers those to a path that nobody
exported, with `UnknownObject`, and those to the interface `org.freedesktop.DBus.Peer`.

A process that is no proxy exports in the same way, receives `{dbus, Conn, method_call, Serial, Call}`,
and answers with `dbus_connection:reply/3`.

### Answering later

A callback that waits holds all the calls that come after. To answer later, it returns
`{noreply, State}` and keeps the call. This is what `Result` does when the job has not ended. The state
of the service has each job by its path, and the calls that wait for it:

```erlang
job(<<"Result">>, Path, {running, Waiting}, Call, #state{jobs = Jobs} = State) ->
    {noreply, State#state{jobs = Jobs#{Path := {running, [Call | Waiting]}}}};
```

When the job ends, `dbus_connection:reply/3` answers each of the calls that were kept. Any process may
do it, with the call and the connection:

```erlang
ended(Path, Outcome, #state{conn = Conn, jobs = Jobs} = State) ->
    #{Path := {running, Waiting}} = Jobs,
    [ok = dbus_connection:reply(Conn, Call, result(Outcome, Call)) || Call <- Waiting],
    ok = announce(Path, Outcome, Conn),
    State#state{jobs = Jobs#{Path := {ended, Outcome}}}.
```

## Emitting a signal

A signal says which object it comes from, its interface, its name, and its arguments.
`dbus_signal:build/4` takes them **in this order, which is not that of a method call**:

```erlang
announce(Path, {checksum, Checksum}, Conn) ->
    Signal = dbus_signal:build(Path, ?INTERFACE, <<"Finished">>, {[string], [Checksum]}),
    {ok, _Serial} = dbus_connection:send(Conn, Signal),
    ok;
```

`dbus_connection:send/2` returns at once: a signal has no answer. The bus gives it to each connection
that has a rule for it, and to nobody when there is none. It needs neither an export nor a name.
`dbus_signal:build/5` sends it to one connection only, which needs no rule.

`dbus-monitor` shows the signals as they go over the bus:

```sh
dbus-monitor --session "type='signal',interface='org.example.Checksum'"
```

## File descriptors

A message may carry file descriptors, for the receiver to use the same open files. It is how the example
reads a file without the right to open it. They go over a `unix:` address only, which that of a local
bus is.

They are in the field `fds` of the message, 16 at most, and the argument of type `unix_fd` is an
**index** in that list, from 0. To send one:

```erlang
submit(Reader) ->
    {ok, Fd} = socket:getopt(Reader, {otp, fd}),
    %% The value of an `h' is an index into the descriptors of the message.
    Call = call(?PATH, <<"Submit">>, {[unix_fd], [0]}, []),
    try
        dbus_proxy:rpc_call(?MODULE, Call#dbus_message{fds = [Fd]})
    after
        %% The message took a copy to the service. This one is still ours to close.
        ok = socket:close(Reader)
    end.
```

To receive one, `dbus_message:fd/2` gives the descriptor of an index:

```erlang
checksum(<<"Submit">>, Call, State) ->
    case dbus_message:get_signature(Call) of
        <<"h">> ->
            [Index] = dbus_message:get_args(Call),
            submit(dbus_message:fd(Index, Call), Call, State);
        _ ->
            {reply, invalid_args(Call), State}
    end;
```

An open descriptor is to be closed by somebody, and by one only:

| Descriptor | Who closes it |
|---|---|
| That you sent | You. The receiver has a copy of its own |
| Of a message that a proxy receives | The proxy, when the callback returns |
| Of a message that any other process receives | That process, with `dbus_fd:close/1` |
| Of a reply | `dbus_rpc:call/2` closes it. `dbus_rpc:call_message/2` gives it to you, in the whole message |
| That `dbus_fd:dup/1` returned | Who called it |

So a callback that needs a descriptor for longer takes a copy, as the service does for the process that
reads it:

```erlang
submit({ok, Fd}, Call, #state{next = Next, jobs = Jobs, readers = Readers} = State) ->
    {ok, Copy} = dbus_fd:dup(Fd),
    {_Pid, Ref} = checksum_reader:start(Copy),
    Path = <<?JOBS/binary, "/", (integer_to_binary(Next))/binary>>,
    State1 = State#state{
        next = Next + 1,
        jobs = Jobs#{Path => {running, []}},
        readers = Readers#{Ref => Path}
    },
    {reply, dbus_method_return:build(Call, [object_path], [Path]), State1};
```

## When the connection is lost

A connection ends when the bus does, or closes it. What was made on it goes with it:

- the names, the exports and the match rules;
- each proxy, which stops;
- the calls that wait for an answer, which return `{error, {connection_down, Reason}}`.

The supervisor of `dbus:start_link/1` connects again at once. What used the connection is yours to start
again, and it makes its exports, its names and its rules again on the new one. For a proxy, two things
are enough. It looks the connection up at each start:

```erlang
start_link() ->
    dbus_proxy:start_link(?MODULE, [], dbus:get_conn(session), [{server_ref, {local, ?MODULE}}]).
```

And its supervisor, which is the one of [Connecting](#connecting), lets it try a few times: it may be
started before the new connection is there. The client of the example adds its rule in `watch/0`, and not
in `init/2`, so who called `watch/0` calls it again.

If the bus is not back by then, the supervisor of `dbus:start_link/1` gives up, and so does yours after
a few times. This is right for an application that is nothing without its bus.

**To go on without a bus**, give `{reconnect, true}` to `dbus:start_link/2`. The bus is then asked again
until it answers, however long it takes, and no supervisor hears of it. Meanwhile there is no connection,
and a proxy cannot start: your supervisor would give up on it. So a process that stays calls
`dbus:watch/1`. It receives `{dbus_up, Ref, Conn}` for each connection, the first included, and it is then
that it makes the exports, the names and the rules, or starts the proxies that do. The documentation of
`dbus:watch/1` has the code of such a process.

## Where to go next

- [`examples/checksum`](https://github.com/jeanparpaillon/erlang-dbus/tree/master/examples/checksum) is
  the whole of what is quoted here, with its tests, and is made to be copied.
- [D-Bus types and Erlang values](types.md): how to write an `a{sv}`, and what is received for it.
- [The public API](../docs/public-api.md): what you can count on from one version to the next.
- `dbus_message:as_received/2`, to test without a bus the code that handles a message.
