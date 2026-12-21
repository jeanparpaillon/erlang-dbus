# Rules for using dbus

`dbus` is a client of a D-Bus message bus, in Erlang. These rules are for the version they come with. The
documentation of each function is its `-doc`, in the `src/` beside this file, and on
[HexDocs](https://hexdocs.pm/dbus).

- **This is not `dbus` 0.8.** `gen_dbus`, `dbus_introspect`, `dbus_remote_service`, `dbus_service` and
  `dbus_bus_connection` are gone, and the modules that kept their name have another API. Do not write from
  memory: read the `-spec`. To port code: [Upgrading from 0.8](https://hexdocs.pm/dbus/upgrading.html).
- **Public modules:** `m:dbus`, `m:dbus_bus`, `m:dbus_connection`, `m:dbus_proxy`, `m:dbus_rpc`,
  `m:dbus_method_call`, `m:dbus_method_return`, `m:dbus_error`, `m:dbus_signal`, `m:dbus_message`,
  `m:dbus_match`, `m:dbus_fd` and `m:dbus_address`. Any other is internal, `dbus_marshaller` included.

## Connecting

- The application starts nothing. `dbus:start_link/1` is a supervisor: put it in your own tree, once for each
  bus, with `session`, `system` or an address as a binary. A second start in the VM is refused: in a library, give
  a name, `dbus:start_link(session, [{name, my_app}])`, and use `my_app` in place of `session` below.
- `dbus:get_conn/1` gives the connection, for `m:dbus_connection` and `m:dbus_rpc`. `dbus:get_proxy/1` gives the
  bus, for `m:dbus_bus`. Either may be `undefined` or `restarting`. Ask each time, and do not keep the pid.
- A lost connection takes its exports, names and match rules with it, and stops each `m:dbus_proxy`. Make them in
  `init/2`, look the connection up in `start_link`, and allow the supervisor several restarts.
- To outlive a bus that is restarted, give `{reconnect, true}` to `dbus:start_link/2`, and call `dbus:watch/1` from
  a process that makes names, exports and match rules each time it receives `{dbus_up, Ref, Conn}`.

## Values

- Names, paths, interfaces, members and strings are binaries. Types are terms: `string`, `uint32`,
  `{array, string}`, `{dict, string, variant}`, `{struct, [string, int32]}`.
- **Builders do not take their arguments in the same order.** `dbus_method_call:build/4` takes the member, then
  the path. `dbus_signal:build/4` takes the path, the interface, then the member.
- Types and arguments are two lists of the same length, even for one: `{[string], [<<"a">>]}`.
- State the type of a variant: `#dbus_variant{type = uint32, value = 1}`. Without it, a binary is sent as a string,
  an integer with the type its size suggests, and a map or a list is refused, `"text"` included. Bytes need
  `{array, byte}`. Received bytes are a binary, where any other array is a list. A received variant is its bare
  value; `dbus_message:get_typed_args/1` keeps the type, and tells bytes from a string.
- A `double` is a float, or the atom `nan`, `infinity` or `neg_infinity`: check before any arithmetic. In a variant,
  a bare `nan` is sent as a string: write `#dbus_variant{type = double, value = nan}`. To send back a variant that
  was received, take it from `dbus_message:get_typed_args/1`, not from `get_args/1`.
- Read the arguments of any message with `dbus_message:get_args/1`, always a list, their types with
  `dbus_message:get_signature/1`, always a binary, and its header with `dbus_message:find_field/2` and the `?FIELD_*`
  macros of `dbus/include/dbus.hrl`.
- To test a handler without a bus, give it what `dbus_message:as_received/2` makes of a built message, not the
  built message: its variants and its header fields are not in the form of a received one.

## Calling a method

- `dbus_rpc:call/3` returns `{ok, Value}`: the bare value for one, a tuple for several, `undefined` for none.
  Errors are `{error, {Name, Text}}`, `{error, Name}`, `{error, timeout}` or `{error, {connection_down, _}}`.
- The reply goes to the process that calls, which waits for it. **In a callback of `m:dbus_proxy`, never call
  `dbus_proxy:rpc_call/3` on that same proxy**, which crashes, nor a method that it serves, which waits for itself.
- The option `allow_interactive_authorization` lets a service ask the user: give the call a timeout long enough for
  a person. Without it, the service may answer `?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED` and not ask.

## Signals

- To receive: `dbus_connection:subscribe/1`, which a `m:dbus_proxy` does by itself, **and** `dbus_bus:add_match/2`,
  with a rule such as `[{type, signal}, {interface, I}, {member, M}]`.
- Nothing is filtered: each subscriber gets what any rule of the connection matches, and signals of the bus.
  Check the interface and the member, and ignore the rest.
- A rule with `eavesdrop` that matches method calls or replies, and `BecomeMonitor`, need a connection
  started with `{monitor, true}`: its subscribers get them, it answers none. Any other answers for the others.
- To emit: `dbus_signal:build/4`, then `dbus_connection:send/2`. It needs no export.

## Serving an object

- Export with `dbus_connection:export/2`, or `dbus_connection:export/3` and `[subtree]`, in the process that will
  answer. Request the name **last**.
- `dbus_bus:request_name/3` owns the name on `{ok, primary_owner}` or `{ok, already_owner}` only. `{ok, in_queue}`
  and `{ok, exists}` are refusals.
- Answer **every** call to an exported path, with `dbus_error:unknown_interface/1` or
  `dbus_error:unknown_method/1` if need be. `INTERFACE` is optional in a call: it may be `undefined`.
  Unexported paths and `org.freedesktop.DBus.Peer` are answered for you.
- To answer later, return `{noreply, State}`, keep the call, and use `dbus_connection:reply/3`.
- `Introspectable`, `Properties` and `ObjectManager` are **not** provided: `busctl introspect` shows nothing unless
  you answer it.

## File descriptors

- A `unix_fd` is an index into the descriptors of its message: `dbus_message:fd/2` gives the descriptor. To send
  some, set the field `fds` of the `#dbus_message{}`. They work on `unix:` addresses only.
- A `m:dbus_proxy` closes those of a message when its callback returns: keep a copy, with `dbus_fd:dup/1`. Any
  other process closes what it receives, with `dbus_fd:close/1`. For a reply that has some, use
  `dbus_rpc:call_message/3`.

## Example

```erlang
-module(greeter_sup).
-behaviour(supervisor).
-export([start_link/0, init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    {ok, {#{strategy => rest_for_one, intensity => 5, period => 10}, [
        #{id => bus, type => supervisor, start => {dbus, start_link, [session]}},
        #{id => greeter, start => {greeter, start_link, []}}
    ]}}.
```

```erlang
-module(greeter).
-behaviour(dbus_proxy).
-include_lib("dbus/include/dbus.hrl").
-export([start_link/0, init/2, handle_call/3, handle_dbus_method_call/2]).
-export([handle_dbus_method_return/2, handle_dbus_error/2, handle_dbus_signal/2]).
-define(NAME, <<"com.example.Greeter">>).

start_link() ->
    dbus_proxy:start_link(?MODULE, [], dbus:get_conn(session), []).

init(Conn, []) ->
    ok = dbus_connection:export(Conn, <<"/com/example/Greeter">>),
    case dbus_bus:request_name(dbus:get_proxy(session), ?NAME, [do_not_queue]) of
        {ok, Owner} when Owner =:= primary_owner; Owner =:= already_owner -> {ok, no_state};
        Other -> {error, Other}
    end.

handle_dbus_method_call(Call, State) ->
    [Interface, Member] = [dbus_message:find_field(F, Call) || F <- [?FIELD_INTERFACE, ?FIELD_MEMBER]],
    {reply, answer(Interface, Member, dbus_message:get_signature(Call), Call), State}.

answer(I, _, _, Call) when I =/= ?NAME, I =/= undefined ->
    dbus_error:unknown_interface(Call);
answer(_, <<"Hello">>, <<"s">>, Call) ->
    [Name] = dbus_message:get_args(Call),
    dbus_method_return:build(Call, [string], [<<"Hello, ", Name/binary>>]);
answer(_, <<"Hello">>, _, Call) ->
    dbus_error:build(Call, <<"org.freedesktop.DBus.Error.InvalidArgs">>, <<"Hello takes a string">>);
answer(_, _, _, Call) ->
    dbus_error:unknown_method(Call).

handle_dbus_method_return(_Message, State) -> {noreply, State}.
handle_dbus_error(_Message, State) -> {noreply, State}.
handle_dbus_signal(_Message, State) -> {noreply, State}.
handle_call(_Request, _From, State) -> {reply, {error, unknown_request}, State}.
```

```erlang
-module(greeter_client).
-export([hello/1]).

hello(Name) ->
    Call = dbus_method_call:build(<<"Hello">>, <<"/com/example/Greeter">>, {[string], [Name]}, [
        {interface, <<"com.example.Greeter">>}, {destination, <<"com.example.Greeter">>}
    ]),
    dbus_rpc:call(dbus:get_conn(session), Call, 5000).
```
