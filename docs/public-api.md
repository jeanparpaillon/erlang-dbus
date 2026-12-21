# The public API

What an application may use of this library, and what it can count on. **A
module or a function that is not named here as public is internal**, exported or
not: it may change or go in any release.

The list describes the code. A change that adds a public function, or that
makes one internal, changes this page too. It also changes
[the example](https://github.com/jeanparpaillon/erlang-dbus/tree/master/examples/checksum),
whose suite fails for a function that it neither uses nor explains.

## What is promised

From 1.0.0, versions follow [Semantic Versioning](https://semver.org/).

A **major** release may remove or change anything below. A **minor** or
**patch** release does not:

- remove a public function, type, macro or callback, or change its arity;
- change what a call that works today returns;
- change the shape of the messages a process receives;
- add a callback that a `dbus_proxy` module must have.

It may:

- add functions, options, optional callbacks and macros;
- return an `{error, Reason}` with a reason that did not exist. Match the
  reasons you handle, and keep a clause for the others;
- accept what was refused, and refuse what the D-Bus specification forbids;
- add fields to a record of `dbus.hrl`. Compile your code against the version
  you run, as rebar3 and mix do.

Not part of the API: the text of the log, the reasons a process exits with
unless their documentation gives them, the state of a process, and the names
under which `dbus` registers the processes it starts. Ask `dbus:get_conn/1` and
`dbus:get_proxy/1` for those.

## Modules

| Module | For | Public | Internal |
|---|---|---|---|
| `dbus` | Connecting to a bus | `start_link/1`, `start_link/2`, `stop/1`, `get_conn/1`, `get_proxy/1`, `watch/1` | |
| `dbus_bus` | Names and match rules | `start_link/2`, `request_name/2`, `request_name/3`, `release_name/2`, `unique_name/1`, `add_match/2`, `remove_match/2` | |
| `dbus_connection` | Sending, receiving and serving | `start_link/1`, `start_link/2`, `stop/1`, `get_guid/1`, `subscribe/1`, `export/2`, `export/3`, `unexport/2`, `children/2`, `send/2`, `reply/3` | `abandon/2` |
| `dbus_proxy` | A process on a connection, with a callback module | `start_link/4`, `stop/1`, `call/2`, `call/3`, `rpc_call/2`, `rpc_call/3`, `get_conn/1` | |
| `dbus_rpc` | Calling a method and waiting for its reply | `call/2`, `call/3`, `call_message/2`, `call_message/3` | |
| `dbus_method_call` | Building a method call | `build/2`, `build/3`, `build/4`, `no_reply_expected/1`, `allow_interactive_authorization/1` | |
| `dbus_method_return` | Building a reply | `build/3`, `cast/1` | |
| `dbus_error` | Building an error reply | `build/3`, `unknown_object/1`, `unknown_interface/1`, `unknown_method/1`, `cast/1` | |
| `dbus_signal` | Building a signal | `build/4`, `build/5` | |
| `dbus_message` | Reading a message or a signature, and a message as its receiver would, without a bus | `get_type/1`, `get_serial/1`, `get_body/1`, `get_args/1`, `get_typed_args/1`, `get_signature/1`, `find_field/2`, `find_field/3`, `fd/2`, `as_received/2`, `parse_signature/1` | `set_serial/2`, `reply_fields/1` |
| `dbus_match` | What a match rule is | `to_binary/1` | |
| `dbus_fd` | The descriptors a message carries | `close/1`, `dup/1` | |
| `dbus_address` | Reading an address, to connect without `dbus` | `parse/1`, `escape/1`, `unescape/1` | `scheme/1` |

These modules also export the callbacks of the behaviours they implement:
`gen_server`, `supervisor`, and `dbus_proxy` for `dbus_bus`. Those are internal.

The types that these modules export are public.

## The options of `dbus:start_link/2`

`{name, Name}`, `{reconnect, boolean()}`, and `{auth_ctx, Map}` and `{monitor, boolean()}` of
`dbus_connection:start_link/2`. With a name, an
application has a connection to itself, whoever else in the VM uses `dbus` on the same bus:
`get_conn/1`, `get_proxy/1` and `stop/1` take the name in place of the address. Without one, an
address is started once in a VM.

With `{reconnect, true}`, a lost connection is made again however long the bus is away, and the
supervisor that `start_link/2` returns goes on meanwhile. `get_conn/1` and `get_proxy/1` are then
`undefined`. The process that called `watch/1`, which returned `{ok, Ref}`, receives
`{dbus_up, Ref, Conn}` for each connection. The delays between two attempts may change.

A child that an application adds to that supervisor is stopped and started with the connection.
It returns `ignore` from its start when there is none.

With `{monitor, true}`, the connection is one that watches a bus: it answers no method call,
gives each to every process that subscribed, with the replies to the calls of others, and
`dbus_connection:export/2,3` is `{error, monitor}`. It asks the bus for nothing: a match rule with `eavesdrop`, or the call to
`BecomeMonitor`, is the application's to send.

## The error of a connection that did not start

`{connect_failed, [{Address, Reason}]}`, with each address in the order it was tried, and
`no_addresses` for an empty list. `dbus_connection:start_link/2` returns it as `{error, Error}`,
and `dbus:start_link/2` as
`{error, {shutdown, {failed_to_start_child, dbus_connection, Error}}}`.

`{auth_error, _}` is the reason of a server that was reached and did not authenticate the client.
What it holds, and the other reasons, are for a person to read: they may change.

## The callbacks of `dbus_proxy`

`init/2`, `handle_dbus_method_call/2`, `handle_dbus_method_return/2`,
`handle_dbus_error/2`, `handle_dbus_signal/2` and `handle_call/3`. Optional:
`handle_info/2`.

The options of `dbus_proxy:start_link/4`: `{server_ref, Ref}`. Any other is
internal.

## The messages a process receives

```erlang
{dbus, Conn, Type, Serial, Message}
```

`Conn` is the pid of the connection, `Type` is `method_call`, `method_return`,
`error` or `signal`, and `Message` is read with `dbus_message`. The
documentation of `dbus_connection` says which process gets which message.

A reply to a call that was made to a unique name, or to the bus, is from that one or from the
bus. Nothing is promised of who answers a call to a well-known name.

## The value of a `double`

A float, or one of the atoms `nan`, `infinity` and `neg_infinity`, for the values that
Erlang has no float for. A message gives them, and a builder takes them where the type
is stated: a bare atom in a variant is a string. The sign and the payload of a NaN are
not kept.

## The value of an array of bytes

A binary, at any depth, where any other array is a list. A builder takes a binary or a list of
bytes, where the type is stated: a bare binary in a variant is a string.
`dbus_message:get_typed_args/1` tells one from the other in a variant that was received.

## `dbus.hrl`

| | Public |
|---|---|
| Macros | `?FIELD_PATH`, `?FIELD_INTERFACE`, `?FIELD_MEMBER`, `?FIELD_ERROR_NAME`, `?FIELD_REPLY_SERIAL`, `?FIELD_DESTINATION`, `?FIELD_SENDER`, `?FIELD_SIGNATURE` and `?FIELD_UNIX_FDS`, for `dbus_message:find_field/2`; the `?DBUS_ERROR_*` names; `?MAX_UNIX_FDS` |
| Types | `dbus_message()`, `dbus_message_type()`, `dbus_serial()`, `dbus_type()`, `dbus_signature()`, `dbus_variant()`, `dbus_match_rule()`, `dbus_arg_index()`, `dbus_address()`, `dbus_address_option()`, `scheme()` |
| `#dbus_variant{}` | Its two fields, `type` and `value` |
| `#dbus_message{}` | `fds`, to give a message its descriptors. The rest is read with `dbus_message` and written by the builders |
| `#dbus_address{}` | Its three fields, `scheme`, `guid` and `options` |

Everything else in the file is internal.
