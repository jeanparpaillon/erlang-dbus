# Upgrading from 0.8

1.0 is a rewrite. Nearly every call to `dbus` changes, and most of the modules of 0.8 are gone. This page
says what takes the place of each, and what to look for in code that still compiles. [The guide](guide.md)
then explains the new API from its start. The functions of 0.8 are named here without their arity.

It needs OTP 27 or later, and a C compiler.

## What is different

- **Nothing is introspected.** 0.8 asked each object what its methods were, and found the types of the
  arguments there. Now you write the types, with the values: `{[string], [<<"text">>]}`. `busctl introspect`
  shows those of a service, and `dbus_message:parse_signature/1` reads them.
- **A service answers for itself.** `gen_dbus` made a function of each method, and answered `Introspect`. Now one
  callback receives every call, and answers each, `Introspect` too if you want it answered.
- **You start the connection.** 0.8 was an application with processes of its own, and connected at the first
  `dbus_bus_reg:get_bus`. Now the application starts nothing: `dbus:start_link/1` is a supervisor for your own
  supervision tree.
- **Names are binaries**, never atoms: `<<"org.freedesktop.DBus">>`, and not `'org.freedesktop.DBus'`.
- **Errors are returned**, and not thrown.

## Calling a method

With 0.8:

```erl
running() ->
    {ok, Bus} = dbus_bus_reg:get_bus(session),
    {ok, Service} = dbus_bus:get_service(Bus, 'org.freedesktop.DBus'),
    {ok, Object} = dbus_remote_service:get_object(Service, '/org/freedesktop/DBus'),
    {ok, Interface} = dbus_proxy:interface(Object, 'org.freedesktop.DBus'),
    {ok, Running} = dbus_proxy:call(Interface, 'NameHasOwner', [?NAME]),
    Running.
```

Now, where `dbus:start_link(session)` is in a supervision tree:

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

There is nothing to open before the call, nor to release after it.

**What a call returns has changed**, in ways that the compiler does not see:

| | 0.8 | 1.0 |
|---|---|---|
| A method that returns nothing | `ok` | `{ok, undefined}` |
| An error of the service or of the bus | throws `{Name, Text}`, where `Name` is an atom | `{error, {Name, Text}}`, where `Name` is a binary, or `{error, Name}` without a text |
| No answer in time | exits | `{error, timeout}` |
| A method that the object does not have | `{error, {'org.freedesktop.DBus.UnknownMethod', _}}`, and nothing is sent | the error of the service |

| 0.8 | 1.0 |
|---|---|
| `dbus_bus_reg:get_bus` | `dbus:start_link/1`, once, then `dbus:get_conn/1` |
| `dbus_bus_reg:release_bus` | `dbus:stop/1`, or the supervisor |
| `dbus_bus_connection:connect`, with a `#bus_id{}` | `dbus:start_link/1`, with an address such as `<<"unix:path=/run/user/1000/bus">>` |
| `dbus_bus:get_service`, `dbus_remote_service:get_object`, `dbus_proxy:interface` | the options `destination` and `interface` of `dbus_method_call:build/4`, and its path |
| `dbus_proxy:call` | `dbus_rpc:call/2`, or `dbus_rpc:call/3` with a timeout |
| `dbus_proxy:cast` | the option `no_reply_expected` of `dbus_method_call:build/4` |
| `dbus_proxy:get_unique_name` | `dbus_bus:unique_name/1` |
| `dbus_proxy:children`, `dbus_proxy:has_interface`, `dbus_introspect` | none: call `Introspect`, and read its XML |
| `dbus_properties_proxy` | calls to `Get`, `Set` and `GetAll` of `org.freedesktop.DBus.Properties` |

**`m:dbus_proxy` has kept its name, and is another thing.** It was an object of somebody else. It is now a
process of yours, with a callback module, that receives what comes from the bus.

## Receiving signals

`dbus_proxy:connect_signal` did two things, which are now apart: `dbus_bus:add_match/2` asks the bus for the
signals, and a process receives them. The handler was a function of six arguments, or a process that got
`{signal, Sender, Interface, Signal, Path, Args}`. It is now `c:dbus_proxy:handle_dbus_signal/2`, or a process
that called `dbus_connection:subscribe/1`, and it reads the signal with `m:dbus_message`.

**It also receives signals that it did not ask for**, where 0.8 chose the handler: it has to look at the
interface and at the member. [The guide](guide.md#receiving-signals) says why, and has the code.

## Serving an object

A `gen_dbus` module becomes a `m:dbus_proxy` one. [The guide](guide.md#serving-an-object) has a whole service.

| 0.8 | 1.0 |
|---|---|
| `gen_dbus:start_link` | `dbus_proxy:start_link/4` |
| The service and the path that `init/1` returned | `dbus_bus:request_name/3` and `dbus_connection:export/2`, in `c:dbus_proxy:init/2` |
| `'Method'(dbus_info)` | none: the types are those that you give to `dbus_method_return:build/3` |
| `'Method'(Args, From, State)` | a clause of `c:dbus_proxy:handle_dbus_method_call/2`, with `dbus_message:get_args/1` |
| `{reply, Value, State}` | `{reply, dbus_method_return:build(Call, Types, Values), State}` |
| `{dbus_error, Name, Text, State}` | `{reply, dbus_error:build(Call, Name, Text), State}` |
| `{noreply, State}`, then `gen_dbus:reply` | `{noreply, State}`, then `dbus_connection:reply/3` with the call |
| `gen_dbus:signal` | `dbus_signal:build/4`, then `dbus_connection:send/2` |
| `handle_info/2` | `c:dbus_proxy:handle_info/2` |

What `gen_dbus` did by itself, and is now yours:

- A call to a method that does not exist is answered with `dbus_error:unknown_method/1`.
- A callback that fails stops the process, as in any `gen_server`. It was answered as invalid parameters.
- `Introspect` is not answered, so `busctl introspect` shows nothing of your objects unless you do.
- **The answer of `dbus_bus:request_name/3` is to be read**: `{ok, exists}` and `{ok, in_queue}` say that another
  connection has the name. 0.8 looked at neither.

## Values

A dictionary is a map and a structure is a tuple, as before. [D-Bus types and Erlang values](types.md) has each
type. These have changed:

| | 0.8 | 1.0 |
|---|---|---|
| An array of bytes that is received | a list, `[1, 2]` | a binary, `<<1, 2>>` |
| `<<"text">>` in a variant, without a type | an array of bytes | a string |
| `"text"` in a variant, without a type | an array of bytes | refused: write `<<"text">>` |
| A map in a variant, without a type | a dictionary that D-Bus does not allow | refused: say its type |
| An integer that its type does not hold | cut to fit, for some types | refused |

**Look at each variant that you send.** `#dbus_variant{type = string, value = <<"text">>}` means the same in both
versions.

## Messages

Only for code that builds and reads messages itself:

| 0.8 | 1.0 |
|---|---|
| `dbus_message:call`, then `dbus_message:set_body` | `dbus_method_call:build/4`, which takes the arguments too, and **the member first** |
| `dbus_message:return` | `dbus_method_return:build/3`, with the same arguments |
| `dbus_message:error` | `dbus_error:build/3`, with the same arguments |
| `dbus_message:signal` | `dbus_signal:build/4,5` |
| `dbus_message:type`, a number | `dbus_message:get_type/1`, an atom such as `signal` |
| `dbus_message:get_field`, which throws | `dbus_message:find_field/2`, which gives `undefined` |
| `dbus_message:is_error` | `dbus_error:cast/1` gives the name of an error |
| The field `body` of `#dbus_message{}` | `dbus_message:get_args/1`, always a list |

## The project

- `dbus.hrl` is the only header. `dbus_client.hrl` and the others are gone, and so are the records that described
  an object, such as `#dbus_node{}` and `#dbus_method{}`.
- `dbus` starts neither `sasl` nor `xmerl`. An application that uses one lists it itself.
- The setting `external_cookie` is gone: the user that runs the VM is the one that is authenticated.
- `dbus_names`, `dbus_constants`, `dbus_hex`, `dbus_marshaller` and the transports have no public equivalent.
  [The public API](../docs/public-api.md) is the whole of what may be used, and what will not change in 1.x.
