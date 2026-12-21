# A caller allows interactive authorization, and a service answers that it needs it

**Repositories:** erlang-dbus, ex_dbus
**Feature:** [erlang-dbus#152](https://github.com/jeanparpaillon/erlang-dbus/issues/152)
**State:** planned

## 1. Goal

A client says, on one method call, that it can wait while the service asks the user for a password
or a confirmation, through polkit or the like. A service reads whether the call it is serving says
so, and refuses one that does not with the error the specification names for it,
`org.freedesktop.DBus.Error.InteractiveAuthorizationRequired`.

- **In Erlang:** the option `allow_interactive_authorization` of `dbus_method_call:build/4`, and
  `dbus_method_call:allow_interactive_authorization/1` to read it on a call that was received.
- **In Elixir:** the same option of `DBus.Message.method_call/3`, and of a remote object, the
  reader `DBus.Message.allow_interactive_authorization?/1`, and the exception
  `DBus.Error.InteractiveAuthorizationRequired`.

Out of scope: any authorization itself. Neither library talks to polkit, and the flag changes
nothing in what they send, wait for or answer. Nothing sets it by default: the specification says
that a client should not.

## 2. Model

The specification is 0.43, "Message Format", the table of the flags: `ALLOW_INTERACTIVE_AUTHORIZATION`
is `0x4`, valid on a method call only, and ignored on any other message.

1. **Repository and layer. Decided:** the flag is a bit of the header, so it is erlang-dbus's, in the
   builder of a call and in a reader beside `no_reply_expected/1`. The error is a name. ex_dbus has
   it as an exception that a handler raises, as it has `DBus.Error.AccessDenied`. erlang-dbus
   gets the name as a macro too, `?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED` in `dbus.hrl`, for
   a service written in Erlang: the specification names this error, and libdbus and sd-bus have it
   at the level of the protocol.
2. **Specification. Decided:** set the flag only when asked; tell the caller to give the call a long
   timeout, as the specification asks; a service that would authorize after asking the user may answer
   `InteractiveAuthorizationRequired` to a call without the flag. "Should not be set by default" is
   about client libraries, and `busctl call` sets it by default all the same: the tests cover both values.
3. **Public API. Decided:** additions only, which 1.x allows
   ([public API](https://github.com/jeanparpaillon/erlang-dbus/blob/master/docs/public-api.md),
   "What is promised"). erlang-dbus is then 1.1.0. ex_dbus is not published, and adds only.
4. **Processes and delivery. Decided:** nothing changes. The connection neither reads nor sets the flag,
   and the calls that it answers itself, `Peer` and `UnknownObject`, need no authorization.
5. **Wire. Decided:** one bit of the third byte of the header. A signal or a reply that is received
   with it keeps it, as the specification asks that it be ignored, and the reader is for a call.
6. **The chain. Decided:** ex_dbus depends on `{:dbus, "~> 1.0"}` from Hex, so it gets the option once
   **1.1.0 is published**, and asks for `"~> 1.1"`. On 1.0.0 the option would be ignored without a
   word, as `build/4` ignores an option that it does not know, and a caller would believe that it had
   asked. The exception needs nothing of erlang-dbus, and comes first.
7. **Failure. Decided:** no new failure. The answer of a service that refuses is an ordinary error:
   `{error, {Name, Text}}` from `dbus_rpc:call/2`, and `{:error, %DBus.Error{}}` from a remote object.
8. **Tests and docs. Decided:** each part names its tests (§3).
9. **A client through a contract. Decided:** `DBus.RemoteObject` has a field
   `allow_interactive_authorization`, `false` by default, changed as the timeout is:
   `%{object | allow_interactive_authorization: true, timeout: 120_000}`. Without it, an application
   that calls through a contract could not set the flag at all. An option of each generated function
   is not taken: it would change the arity of all of them.

## 3. Per repository

### erlang-dbus

[Serving objects](https://github.com/jeanparpaillon/erlang-dbus/blob/master/docs/serving-objects.md),
§2.10, and its task **7.11** ([#153](https://github.com/jeanparpaillon/erlang-dbus/issues/153)): the option, the reader, the macro
`?DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED`, the documentation, and the version 1.1.0.

### ex_dbus

[Interactive authorization](https://github.com/jeanparpaillon/ex_dbus/blob/next/docs/interactive-authorization.md),
and its tasks **8.25** ([ex_dbus#58](https://github.com/jeanparpaillon/ex_dbus/issues/58)), the exception, and **11.18** ([ex_dbus#59](https://github.com/jeanparpaillon/ex_dbus/issues/59)), the option, the reader and the remote object.

## 4. Order

```text
8.25 (ex_dbus) ─────────────────────────────┐
7.11 (erlang-dbus) → 1.1.0 on Hex ───────────┴→ 11.18 (ex_dbus)
```

- 8.25 and 7.11 wait for nothing, nor for each other. 11.18 waits for both: its test has a handler
  raise the exception of 8.25.
- 1.1.0 is published by the maintainer, after 7.11, as
  [releasing](https://github.com/jeanparpaillon/erlang-dbus/blob/master/docs/releasing.md) §3.8 says.
  It is not a task.
- 11.18 asks for `{:dbus, "~> 1.1"}`, with `mix deps.update dbus`.

## 5. Prior art

Read on 2026-12-21 in the documentation of the versions installed here.

| | Per call | Read on a received call | The error name |
|---|---|---|---|
| libdbus | `DBUS_HEADER_FLAG_ALLOW_INTERACTIVE_AUTHORIZATION` | the flags of the message | `DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED` |
| sd-bus | `sd_bus_message_set_allow_interactive_authorization()`, since 246; per connection too, `sd_bus_set_allow_interactive_authorization()` | `sd_bus_message_get_allow_interactive_authorization()` | `SD_BUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED` |
| GDBus | `G_DBUS_CALL_FLAGS_ALLOW_INTERACTIVE_AUTHORIZATION`, since 2.46 | `G_DBUS_MESSAGE_FLAGS_ALLOW_INTERACTIVE_AUTHORIZATION` | none |
| `busctl call` | `--allow-interactive-authorization=BOOL`, `yes` by default | | |

**Taken:** per call, as GDBus and the messages of sd-bus, and as `no_auto_start` is here already.
**Not taken:** a setting of the connection, as `sd_bus_set_allow_interactive_authorization()`: it would
apply to every call of every process on it, where the specification wants the caller to choose, with
a timeout to match. A remote object of ex_dbus is the place for "every call to this object", as it is
for the timeout.

## 6. Open questions

None.
