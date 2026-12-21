# Serving objects: one method call, one process, one reply

**Feature:** [#50](https://github.com/jeanparpaillon/erlang-dbus/issues/50),
part of the story [ex_dbus#1](https://github.com/jeanparpaillon/ex_dbus/issues/1)
**Repository:** erlang-dbus only
**State:** implemented, by the tasks
[#61](https://github.com/jeanparpaillon/erlang-dbus/issues/61) to
[#66](https://github.com/jeanparpaillon/erlang-dbus/issues/66), and §2.6 by
[#69](https://github.com/jeanparpaillon/erlang-dbus/issues/69), for
[ex_dbus#2](https://github.com/jeanparpaillon/ex_dbus/issues/2), and §2.8 by
[#101](https://github.com/jeanparpaillon/erlang-dbus/issues/101), for
[ex_dbus#4](https://github.com/jeanparpaillon/ex_dbus/issues/4), and §2.9 by
[#106](https://github.com/jeanparpaillon/erlang-dbus/issues/106), for
[ex_dbus#6](https://github.com/jeanparpaillon/ex_dbus/issues/6)

This is the design of how an incoming `METHOD_CALL` reaches the process that
serves its object path, and of who answers when nobody does. "Serving
an object", in [the guide](../guides/guide.md), is the user-facing contract; this is the why.

## 1. Goal

A process tells the connection which object path it serves. From then on:

- a method call to that path is delivered to that process and to no other;
- a method call to a path nobody serves is answered by the connection with
  `org.freedesktop.DBus.Error.UnknownObject`;
- a call flagged `NO_REPLY_EXPECTED` gets no reply, of either kind.

Out of scope, each with its owner:

| What | Where |
|---|---|
| `org.freedesktop.DBus.Peer` | [#51](https://github.com/jeanparpaillon/erlang-dbus/issues/51), implemented: answered by the connection (`dbus_peer`) before the exports are read, §2.2 |
| Building and emitting signals | [#49](https://github.com/jeanparpaillon/erlang-dbus/issues/49) |
| Interfaces, members, signatures of an object; `Introspectable`, `Properties`, `ObjectManager` | ex_dbus, from its interface contracts ([scope of the two repositories](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/api-design.md)) |
| Requesting a name again after a connection restart | [ex_dbus#6](https://github.com/jeanparpaillon/ex_dbus/issues/6) |

## 2. Design

### 2.1 Exporting a path

New functions of `dbus_connection`:

```erlang
-type export_opt() :: subtree.

-spec export(connection(), Path :: binary()) -> ok | {error, export_error()}.
-spec export(connection(), Path :: binary(), [export_opt()]) ->
    ok | {error, export_error()}.
-spec unexport(connection(), Path :: binary()) -> ok | {error, not_exported}.

-type export_error() ::
    {invalid_path, term()}
    | {already_exported, pid()}.
```

- **It exports the calling process**, as `subscribe/1` subscribes it. The
  process that receives a call is the one that owns its file descriptors and
  sends its reply, so there is no pid argument. If it is a `dbus_proxy`, the proxy
  closes them when its callback returns.
- **It is a call, not a cast.** When `export/2` returns, the path is served.
  An application exports its objects, then requests its well-known name:
  the other order leaves a window where the name answers `UnknownObject`.
- **One process per path.** A second process gets
  `{error, {already_exported, Pid}}`. The same process exporting twice gets
  `ok`.
- **The path is validated** against "Valid Object Paths" of the
  specification: it starts with `/`, its elements are `[A-Za-z0-9_]+`, and
  only the root ends with `/`. The check is `dbus_valid:object_path/1`.
- **The connection monitors the process.** When it exits, its exports are
  removed, and its paths answer `UnknownObject` again.
- **`subtree`** exports the path and every path below it. An exact export
  and a subtree export of the same path are two entries, and may belong to
  two processes. `unexport/2` takes back what its caller holds of the path,
  of both kinds. An option `export/3` does not know is ignored.

The table is a map in the connection's state. Only the connection reads it.

### 2.2 Routing a call

For each incoming `METHOD_CALL`, in this order:

| # | Case | What happens |
|---|---|---|
| 1 | a call to `org.freedesktop.DBus.Peer`, on any path | answered by the connection, with `dbus_peer:reply/1`; descriptors the call carried are closed |
| 2 | a process exported exactly this path | delivered to it |
| 3 | a process exported a subtree containing it | delivered to the owner of the longest such subtree |
| 4 | nobody | the connection replies `UnknownObject`, and closes the descriptors the call carried |

- **`Peer` is told by `INTERFACE` alone.** A call to `Ping` with no interface
  is routed like any other: the object may have a method of that name.
- **All other routing reads `PATH` and nothing else.** `INTERFACE` is optional in a
  method call ("Method Calls" in the specification), and what an object does
  with a call that has none is the object's decision. The connection knows
  nothing of interfaces.
- **A subtree matches on whole elements**: a subtree at `/a/b` contains
  `/a/b` and `/a/b/c`, not `/a/bc`. A subtree at `/` contains everything.
- **The delivery is unchanged**: `{dbus, Conn, method_call, Serial, Message}`.
- **A method call is no longer published to subscribers.** This is the
  breaking change of the feature. Signals are published as before. A reply
  that answers no call is dropped ([conformance.md](conformance.md), §2.8).
- **Calls to one path arrive in order**, since one process sends them to one
  process. The connection does not wait for a handler: a slow one delays
  only its own calls.

The routing decision is a pure function of the message and the table
(`route/2`), kept apart from sending, so that EUnit covers it without a
transport. The connection's own reply takes a serial like any other message,
so dispatching threads the connection's state.

### 2.3 The reply belongs to the process that got the call

The connection answers only cases 1 and 4. A process that receives a call answers
it, whatever the call is: the result, `UnknownInterface`, `UnknownMethod`,
`InvalidArgs` or its own error.

```erlang
-spec reply(connection(), Call :: dbus_message(), Reply :: dbus_message()) ->
    ok | {error, term()}.
```

`dbus_connection:reply/3` is `send/2` for a reply. It sends nothing and
returns `ok` when `Call` carries `NO_REPLY_EXPECTED`, so that rule is written
once, for `dbus_proxy` and for any other serving process. A message that is
neither a `METHOD_RETURN` nor an `ERROR` is `{error, {not_a_reply, Type}}`.

`dbus_error` has the three standard errors, each built from the call:
`unknown_object/1`, `unknown_interface/1` and `unknown_method/1`. Their names
are defined once, in `include/dbus.hrl`. What every reply to a call carries,
`REPLY_SERIAL` and the `DESTINATION` taken from its `SENDER`, is
`dbus_message:reply_fields/1`.

### 2.4 `dbus_proxy`

- A callback module that serves an object calls `dbus_connection:export/2`
  in its `init/2`. There is no new start option.
- `handle_dbus_method_call/2` is called only for calls to a path the proxy
  exported.
- `{reply, Message, State}` goes through `reply/3`. A message `reply/3`
  refuses is logged and replaced by `org.freedesktop.DBus.Error.Failed`,
  where the caller used to be left waiting.
- `{noreply, State}` means the callback answers later, with `reply/3` and
  the call it kept.
- **There is no `{error, Reason}` return.** "Not handled" is
  `{reply, dbus_error:unknown_method(Call), State}`: one way to answer, and
  the error is a message like any other.

A serving process does not have to be a `dbus_proxy`. Any process may export
a path and handle the delivery itself.

### 2.5 Lifetimes

- **The process exits**: its exports go. Calls it had received and not
  answered are not answered, and the caller waits for its own timeout (§6).
- **The connection exits**: the exports go with it. A process that serves an
  object monitors the connection, and exports again on the new one. A
  `dbus_proxy` does the first part: it stops with its connection, and its
  supervisor starts it again, on the connection `dbus:get_conn/1` gives then.
  Being supervised after `dbus` is not enough: it restarts its connection
  itself, and its own supervisor sees nothing.
- **A descriptor in a call nobody serves** is closed by the connection, as
  for every message nobody takes delivery of.

### 2.6 The arguments of a call (task 7.7)

A process that serves an object reads the arguments of the calls it gets.
`dbus_message:get_body/1` does not give them: a body with no argument decodes
to `undefined`, one argument to the bare value, several to a tuple. So
`{<<"a">>, <<"b">>}` is two strings (`ss`) or one structure (`(ss)`), and
only the `SIGNATURE` header field says which. Every serving process would
have to read that field and count its complete types.

```erlang
-spec get_args(dbus_message()) -> [term()].
```

`dbus_message:get_args/1` returns the arguments as a list, one element per
complete type of the signature, for any message type:

| Message | Body | `get_args/1` |
|---|---|---|
| decoded, no `SIGNATURE` field | `undefined` | `[]` |
| decoded, signature `s` | `<<"a">>` | `[<<"a">>]` |
| decoded, signature `(ss)` | `{<<"a">>, <<"b">>}` | `[{<<"a">>, <<"b">>}]` |
| decoded, signature `ss` | `{<<"a">>, <<"b">>}` | `[<<"a">>, <<"b">>]` |
| built, `body_sig` set | the list given to the builder | that list |

- A decoded message has no `body_sig` (`undefined`): that is how the two
  cases are told apart. A built message with no body gives `[]`.
- `get_body/1` and the result of `dbus_rpc:call/2,3` do not change.
- It is the reading side of the convention the builders already have: a body
  given to a builder is the list of its arguments.

ex_dbus hands this list to a method handler
([method calls](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/method-calls.md)).
Nothing else of ex_dbus#2 is erlang-dbus's.

### 2.7 What is exported below a path

A process that answers `Introspect` lists the children of its path. Only the
connection knows them: the paths are exported by several processes, which do
not know each other.

```erlang
-spec children(connection(), Path :: binary()) -> [binary()].
```

`dbus_connection:children/2` returns the next path element of every path
exported below `Path`, sorted, each once. With `/org/example/a` and
`/org/example/b/c` exported:

| `Path` | `children/2` |
|---|---|
| `/` | `[<<"org">>]` |
| `/org/example` | `[<<"a">>, <<"b">>]` |
| `/org/example/b` | `[<<"c">>]` |
| `/org/example/a`, `/org/ex`, `/nowhere` | `[]` |

- **Both kinds of export count**, and whoever made them. The paths inside of a
  subtree are known to its owner only, so they are not there.
- **`Path` itself is not looked at**: it may be exported or not. Its children say
  whether it leads to something. A path that is not valid leads to nothing.
- **It matches on whole elements**, as a subtree does (§2.2): `/org/ex` is not
  above `/org/example`.
- It returns names and not paths because that is what the specification has in a
  `<node>` ("Introspection Data Format"), and what GDBus
  (`g_dbus_connection_list_registered`) and libdbus
  (`dbus_connection_list_registered`) give.
- **It says nothing of interfaces**, and the connection still answers
  `Introspect` nowhere: that is ex_dbus's
  ([introspection](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/introspection.md)).

It is a pure function of the table, like `route/2`. EUnit covers the table
above. A property in `prop_dbus_export` compares it with an oracle that splits
every exported path into its elements, and one case of `dbus_export_SUITE` has
two processes export, one of which exits.

### 2.8 The type of a variant that was received (task 7.9)

For [ex_dbus#4](https://github.com/jeanparpaillon/ex_dbus/issues/4).

A variant says its type on the wire, and decodes to its bare value. So the
process that receives `Set(ssv)` of `org.freedesktop.DBus.Properties` cannot
check the type of the new value: an `int32` 5 and a `uint32` 5 are both `5`, a
string and an object path are both a binary, and the signature of the message
says `v`.

```erlang
-spec get_typed_args(dbus_message()) -> [term()].
```

`dbus_message:get_typed_args/1` returns what `get_args/1` does, with each variant,
at any depth, as the `#dbus_variant{type, value}` that a builder takes:

| Message | `get_args/1` | `get_typed_args/1` |
|---|---|---|
| decoded, `v` holding an `int32` | `[5]` | `[#dbus_variant{type = int32, value = 5}]` |
| decoded, `a{sv}` | `[#{<<"k">> => 5}]` | `[#{<<"k">> => #dbus_variant{type = int32, value = 5}}]` |
| decoded, `su` | `[<<"a">>, 5]` | the same |
| built | the list given to the builder | that list |

- **Given back to a builder with the same signature, the list makes the same
  arguments.** It does not with `get_args/1`, where the type of a bare value is
  chosen again. That is the law its property checks.
- **Nothing changes for who does not ask.** `get_body/1`, `get_args/1` and
  `dbus_rpc:call/2,3` still give bare values
  ([wire format](wire-format.md), §4).
- The marshaller keeps the bytes of the body in the message, in the field
  `body_bin` of `#dbus_message{}`, when its signature has a `v`, and `undefined`
  otherwise. They are decoded a second time on request. The strings of a body are
  already parts of these bytes, so no copy is made.
- Not taken: the types of the variants at the top level only, which is enough for
  `Set` and not for a client that reads `GetAll`
  ([ex_dbus#8](https://github.com/jeanparpaillon/ex_dbus/issues/8)).

EUnit covers the table, and `prop_typed_args_rebuild` in `prop_dbus_marshaller`
the law above, in both byte orders. This library writes little-endian only, so the
messages of that property are written by `dbus_marshaller_gen:encoded_signal/3`,
from the specification.

### 2.9 The names of a connection (task 7.10)

For [ex_dbus#6](https://github.com/jeanparpaillon/ex_dbus/issues/6).

```erlang
-spec release_name(dbus_proxy:proxy(), binary()) ->
    {ok, released | non_existent | not_owner} | {error, term()}.
-spec unique_name(dbus_proxy:proxy()) -> binary().
```

- **`dbus_bus:release_name/2`** is for a serving process that stops while its
  connection stays. Its exports end with it (§2.5) and the name does not, so a
  caller finds a name with nothing behind it, and no other program can have it.
- It also takes the connection out of the queue of a name it waits for.
- **`dbus_bus:unique_name/1`** is for a process that serves without a well-known
  name. It is what `Hello` returned.
- **`dbus_bus` follows no name.** `NameAcquired` and `NameLost` are addressed to the
  connection and need no match rule: `dbus_connection:subscribe/1` is enough to
  receive them, before the name is requested. The bus delivers a signal of another
  program that looks the same, and only its `SENDER` tells them apart: the bus writes
  that field, and it is `org.freedesktop.DBus` for its own signals alone.

Three cases of `dbus_bus_SUITE` cover them.

### 2.10 Interactive authorization (task 7.11)

*Planned.* The plan of both repositories is
[interactive-authorization](plans/interactive-authorization.md).

A caller that can wait while the service asks the user, through polkit or the like, sets the flag
`ALLOW_INTERACTIVE_AUTHORIZATION` of its call ("Message Format"). A service that would authorize
only after asking may answer a call without the flag with
`org.freedesktop.DBus.Error.InteractiveAuthorizationRequired`.

- **`dbus_method_call:build/4` takes the option `allow_interactive_authorization`**, as it takes
  `no_auto_start`, and sets `?ALLOW_INTERACTIVE_AUTHORIZATION`, which `dbus.hrl` defines already. It is
  not set by default. Its documentation says to give the call a long timeout, with `dbus_rpc:call/3`:
  the 5 seconds of `call/2` are not enough for a person.
- **`dbus_method_call:allow_interactive_authorization/1`** says whether a call has the flag, beside
  `no_reply_expected/1`, for the process that serves it.
- **`?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED`**, in `dbus.hrl`, is the name of the error, for
  `dbus_error:build/3`. `docs/public-api.md` already makes every `?DBUS_ERROR_*` public.

The connection neither reads nor sets the flag. It answers `Peer` and `UnknownObject` itself, and
neither needs an authorization.

What changes beside the code:

- `docs/public-api.md`, the row of `dbus_method_call`; `docs/specification.md`, "Message Format",
  which is then **Covered**, with the tests below;
- the documentation of `dbus_method_call`; `exceptions/0` of `checksum_SUITE`, since the example asks
  no authorization; a line in the `ChangeLog`;
- the version, 1.1.0, in `dbus.app.src`, the `ChangeLog` and the places that
  `make check-version` reads, as was done after 1.0.0-rc.1: the top entry is that of the next version.

Tests:

- **EUnit**, `dbus_method_call`: `flags_test_` has `4` for the option alone and `7` for the three, and
  `0` for `{allow_interactive_authorization, false}`; the reader is true and false on a call that went
  through the marshaller.
- **Common Test**, `dbus_export_SUITE`: a call with the option, from one connection, reaches the process
  that exported its path with the flag, and one without it without, through `dbus-daemon`.
- **Common Test**, `dbus_wire_SUITE`, group `received`: `busctl call` with
  `--allow-interactive-authorization=yes` and `=no`, which sd-bus writes, read the same way. `busctl`
  sets it by default: the case gives both values.

## 3. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | **Decided:** erlang-dbus, connection layer. It routes on `PATH` and never reads `INTERFACE` or `MEMBER`. |
| 2 | Specification | **Decided:** one reply per call, none under `NO_REPLY_EXPECTED` ("Method Calls"). The error names are not in the specification: they come from the reference implementation's `dbus-protocol.h` (§4). |
| 3 | Public API | **Decided:** new `export/2,3`, `unexport/2`, `reply/3`, three `dbus_error` functions and `dbus_message:reply_fields/1`. Breaking, before 1.0.0: method calls leave the subscribers' feed, the `{error, Reason}` return of `handle_dbus_method_call/2` goes, and the body argument of the two reply builders becomes a list. |
| 4 | Processes and delivery | **Decided:** §2.2 and §2.5. A call in flight when its process exits is not answered for it (§6). |
| 5 | Wire | **Decided:** the builders do not set `SIGNATURE`, which the marshaller writes, and set no `DESTINATION` for a call that has no `SENDER` (a connection with no bus). Descriptors: §2.5. |
| 6 | The chain | **Decided:** ex_dbus needs this for [ex_dbus#2](https://github.com/jeanparpaillon/ex_dbus/issues/2). Its `next` pins `98370cc` and dispatches the calls it receives as a subscriber, so it keeps that pin until ex_dbus#2 replaces the dispatcher. |
| 7 | Failure | **Decided:** `send/2` returns `{error, {marshal, Reason}}` for a message that does not marshal, and the connection lives. A connection that eavesdrops is started with `{monitor, true}`, and serves nothing (§6). |
| 8 | Tests and docs | **Decided:** §5. |

One consequence for ex_dbus#2, which asked whether each exported object is its own
`dbus_proxy`: with exports held per process, each ex_dbus server exports its
own path and the connection is the dispatcher. No service process stands
between the bus and a server.

## 4. Prior art

Read on 2026-12-18 in the current sources of libdbus, sd-bus, GDBus, zbus 6.7
and godbus 5.2, and in the specification 0.43.

| | Registered by | Unknown path | Known path, unknown member | `NO_REPLY_EXPECTED` and library errors |
|---|---|---|---|---|
| libdbus | path, with fallback | `UnknownMethod` | `UnknownMethod` | not checked |
| sd-bus | path, and (path, interface), with fallback | `UnknownObject` | `UnknownMethod` | suppressed |
| GDBus | (path, interface), subtree of one level | `UnknownMethod` | `UnknownMethod` | checked for the handler's reply |
| zbus | (path, interface), with fallback | `UnknownObject` | `UnknownMethod` | checked for the handler's reply |
| godbus | (path, interface), with subtree | `UnknownInterface` | `UnknownMethod` | checked for a successful reply only |

What they share, and what this design takes from them:

- An exact registration is tried before any fallback. **Taken** (§2.2).
- A call that reaches the dispatcher is answered. **Taken.**
- A duplicate registration is refused by libdbus and GDBus, and silently
  replaced by godbus. **Refused here.**
- `UnknownObject` for an unknown path is sd-bus's and zbus's choice. **Taken**:
  it is the name that says what happened.
- Only sd-bus holds back its own errors under `NO_REPLY_EXPECTED`. **Taken**:
  it is what the specification asks for.
- All five answer `Peer` on any path. **That is #51.**
- All five answer `Introspect` on an unexported parent of an exported path,
  listing its children. **Not taken here**: ex_dbus does it, through a
  subtree export (§6).

## 5. Tests and checks

- **EUnit**, inline: the routing function and the export table in
  `dbus_connection` (exact, subtree, nobody, a process that exits, a
  duplicate, an invalid path, descriptors closed), and `reply/3`; the
  builders in `dbus_error` and `dbus_method_return`, each marshalled and
  unmarshalled.
- **PropEr**, `test/prop_dbus_export.erl`: for any set of exports and any
  path, the process chosen is the exact one, else the owner of the longest
  subtree on whole elements, else none. The oracle is written from §2.2, not
  from the code.
- **Common Test**, `test/dbus_export_SUITE.erl`, two connections on the
  session bus as in `dbus_bus_SUITE`: built replies that reach their caller;
  the three cases of #50's *Done when*; two exported processes, each
  receiving only its own calls; a subtree; a process that exits; a
  `NO_REPLY_EXPECTED` call, proved by the order of what arrives, not by
  waiting; the same served by a `dbus_proxy` callback module
  (`test/dbus_export_object.erl`); and one case where the caller is
  `dbus-send`, because the library's own unmarshaller would accept the
  library's own mistake. That case skips when `dbus-send` is missing.
- The checks are `make checks`, `make tests`, and
  `dbus-run-session -- rebar3 ct`: the suites skip without a session bus, so
  a green `make tests` alone does not show they ran.

## 6. Decided on review

The questions this plan left open, as answered on 2026-12-18.

1. **Calls in flight when a serving process exits** are not answered for it:
   the caller waits for its own timeout. The connection does not record the
   calls it delivers. To look at again with what ex_dbus#2 shows.
2. **A connection that eavesdrops** was not handled. The specification asks a
   tool that receives calls addressed to others not to answer them
   ("Eavesdropping"), and the connection cannot tell, since it does not know
   its own names. Since 2026-12-20 it is started with the option
   `{monitor, true}`, which turns the automatic reply and the routing off:
   [conformance.md](conformance.md), §2.7.
3. **`Introspect` on an intermediate path is ex_dbus's.** `busctl tree`
   walks down from `/`, and `Introspectable` is ex_dbus's: one process per
   connection answers there for the paths above the objects, through a subtree
   export at `/`
   ([introspection](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/introspection.md),
   §3.5). It is not its service, since two services on one connection cannot both
   export that subtree. erlang-dbus answers none of these nodes, and exposes
   `subtree` and `children/2` for it. ex_dbus is to have a `subtree` option of its
   own, on top of this one
   ([F3.6](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/api-design.md)).
4. **The name is `export`**, the word of godbus, dbus-python and the ex_dbus
   design.
5. **Workstream 7 is "Serving objects".** #49 and #51 take their task
   numbers in it too.

## 7. Tasks

The tasks of §2.1 to §2.9 are done. One is planned:

| Task | Outcome | Requires |
|---|---|---|
| 7.11 ([#153](https://github.com/jeanparpaillon/erlang-dbus/issues/153)) | A caller allows interactive authorization, and a service reads it: the option of `dbus_method_call:build/4`, `allow_interactive_authorization/1`, the macro of the error, the version 1.1.0 (§2.10) | none |
