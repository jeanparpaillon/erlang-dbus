# Architecture: transport and authentication

The layers of the library, and how a message reaches a process, are in
[`CLAUDE.md`](../CLAUDE.md), "Architecture". This is the why of the two lowest ones that hold a
connection: the transport, and the authentication.

# Transport

## Client only

Three schemes, `unix:`, `tcp:` and `nonce-tcp:`, and every transport here
connects; none of them listens. That is a scope decision, not an oversight:
the schemes exist so this library can reach a bus, and the
server side of the spec — creating the socket, publishing the address, running
authentication as the verifier — is a different program. So the behaviour has no
callback to listen or to accept, the `systemd:` scheme is not there
(`sd_listen_fds` hands over listeners, which is the one thing a client has no
use for), and the listen-only `unix:` address forms are an error rather
than a second code path. See [Listen-only address forms](#listen-only-address-forms).

## One core, thin adapters

The schemes a D-Bus address can carry are not all the same kind of thing, and
flattening them into one module per scheme would duplicate the parts that are
genuinely shared.

**The stream core**, `dbus_transport` itself, owns a byte stream and implements everything but
the connecting: `send`, `recv`, `close`, and file descriptors with `SCM_RIGHTS`. It
delivers whatever bytes arrived and never interprets them — see
[Framing is not the transport's job](#framing-is-not-the-transports-job).

**Scheme adapters** turn a `#dbus_address{}` into a connected socket. This is
where `unix:` and `tcp:` actually differ, and they differ *only* in
`connect/1` — in practice, only in which `t:socket:sockaddr/0` they build.

**`launchd:` and `autolaunch:` are neither**, and are not implemented. They name a
procedure for *finding* an address — asking launchd for a socket path, reading
an X11 property or running `dbus-launch` — and what comes back is an address
that some adapter then connects normally. Added one day, they would come before
`dbus_transport:connect/1`, where they give more addresses to try, and not under it as
transports: that would force a `connect/1` that returns another module's connection.

## Everything is a socket

There is one core because, with `unixexec:` dropped, every remaining scheme is
an ordinary stream socket. `unix:` is `{local, Path}` in domain `local` and
`tcp:` is an `inet`/`inet6` address. Nothing else about them differs: same
`socket:send/2`, same read, same close. A
scheme added later stays above the same core as long as it is a socket —
`nonce-tcp:` is exactly that, `tcp:` plus a 16-byte write inside `connect/1`,
and its adapter reuses the TCP one's address rules rather than restating
them.

`unixexec:` was the one scheme that could not be a socket — it spawns a program
and speaks to its stdin/stdout, which under BEAM is an `open_port/2` with a
completely different receive shape (messages, not a recv call), no
`socket:sockname/1`, and no way to pass a file descriptor. Supporting it meant
a second core reimplementing everything over a port, with
no file descriptor and `recv/2` rebuilt out of port messages.
It buys a scheme that no bus on this platform
publishes: it exists for `dbus-daemon --nofork` over ssh and for test
harnesses. Dropping the scheme drops the core with it.

So an adapter is close to a single function from address to sockaddr.

## Scheme mapping

| Scheme | Module | `connect/1` is | File descriptors |
|---|---|---|---|
| `unix:` | `dbus_transport_unix` | `path`, or `abstract` as `<<0, Name/binary>>` | yes |
| `tcp:` | `dbus_transport_tcp` | `host`, `port` and `family` | no |
| `nonce-tcp:` | `dbus_transport_nonce_tcp` | that of `tcp:`, then the 16 bytes of `noncefile` before anything else | no |

Any other scheme is `{error, {invalid_transport, Address}}`, so an address that has one fails before
anything is opened, and `dbus_connection` tries the next one of the list. So does an address with a
key that this library does not know: the key may say what the server needs.

`guid=` is scheme-independent, and no transport looks at it. The one that the server gives at the end of
the authentication is what `dbus_connection:get_guid/1` returns. The two are not compared.

## Framing is not the transport's job

The transport carries raw bytes for its whole life. It has no mode, no accumulator, and no word of
lines or of messages.

D-Bus does use two framings on one connection — CRLF-terminated ASCII lines
until `BEGIN`, binary messages after it — but the switch is not a property of
the byte stream, it is a step in the auth conversation, and only `dbus_auth_client_mech`
knows when it happens. Putting a mode flag in the transport would publish that
knowledge to a layer that cannot act on it: every adapter and the core would
carry a state variable whose only writer is the auth module, and `recv/2`
would have two return shapes for callers to handle. As it is,
the transport has one behaviour to test, and the line grammar has one
implementation regardless of which transport is under it.

So `dbus_auth_client_mech` buffers: it calls `recv/2`, splits on `\r\n`, and keeps the rest
for the next line. Nothing is left in that buffer when it ends: the last line that it
waits for comes before its own `BEGIN`, and a server sends no message until it has read that one.
Then `dbus_connection` frames the messages, whose size is in their first 16 bytes.

## Why `m:socket` and not `m:gen_tcp`

`socket:sendmsg/2` with an `SCM_RIGHTS` control message is the only way to
pass a file descriptor, and `UNIX_FD` is a type
the bus really does hand us. `m:gen_tcp` cannot do it at any price, so it
cannot serve as the core even for `tcp:`, where it would otherwise be
sufficient — and having one core is the point of the previous section.
`socket:open/2` over an existing descriptor also makes an inherited socket
adoptable, should the client-only scope ever be revisited.

## Behaviour

An adapter has two callbacks, `connect/1`, which gives a connected socket, and `support_unix_fd/0`.
The connection that the rest of the library holds is made by `dbus_transport:connect/1`, which pairs
that socket with its adapter.

**Whether a descriptor may be sent has two answers, in two layers.** `support_unix_fd/0` says that the
socket can carry one. `AGREE_UNIX_FD` says that the peer takes them, and it is the connection that knows
it, from the authentication. [The design](dbus-unix-fd-passing.md) of the descriptors has the rest.

## Listen-only address forms

`unix:dir=`, `unix:tmpdir=` and `unix:runtime=yes` tell a *server* to create a
socket and publish the resulting `path` or `abstract` address. They parse fine
and are useless to a client: `connect/1` answers `not_connectable`, as it does for a `tcp:` address
without a port, and the next address is tried.

# Authentication

`dbus_auth_client_mech` drives the conversation *and* owns its framing: the transport hands
it raw bytes, and it splits them on CRLF. `dbus_sasl` writes and reads one line, and has no state.

A mechanism is a module with the callbacks of `dbus_auth_client_mech`: `name/0`, `init/1`,
`initial_response/1` and `challenge/2`. They are those of the specification, "Authentication state
diagrams", where a mechanism is a function from a challenge to a response:

```
MECH(CHALL) ->
    CONTINUE(RESP)
    OK(RESP)
    ERROR
```

There are three: `dbus_auth_external`, `dbus_auth_cookie_sha1` and `dbus_auth_anonymous`. The server
says which it takes, in the order that it prefers, and they are tried in that order. One that fails
gives way to the next one, and the whole conversation has 5 seconds: [failure-paths.md](failure-paths.md)
says why.
