# A checksum service, and its client

A D-Bus service and a client of it, written with [`dbus`](../../README.md) as
applications of your own would be. The service computes the SHA-256 of what it reads from a file descriptor:
the caller opens the file, and the service needs neither its path nor the right to
open it.

[The guide](../../guides/guide.md) of `dbus` explains this code, and quotes it, as the README does:
`make docs-check`, in the repository, fails when what they quote is changed here and not there.

## Run the service

You need a session bus, which a desktop session has, OTP 27 or later, `rebar3`, a C
compiler, and the `busctl` of systemd 257 or later: an older one does not send file
descriptors. In this directory:

```sh
rebar3 shell --apps checksum_service
```

It says `Serving org.example.Checksum`. From another terminal, submit a file. The
shell opens it as descriptor 3, and `busctl` passes that on:

```sh
busctl --user call org.example.Checksum /org/example/Checksum \
    org.example.Checksum Submit h 3 3< README.md
```

The answer is the path of a job. Ask it for its result, and compare:

```sh
busctl --user call org.example.Checksum /org/example/Checksum/jobs/1 \
    org.example.Checksum Result
sha256sum README.md
```

Then forget the job. The service keeps it until then:

```sh
busctl --user call org.example.Checksum /org/example/Checksum/jobs/1 \
    org.example.Checksum Forget
```

Where there is no session bus, `dbus-run-session -- bash` starts a shell with one.
The other terminals need its address: `echo $DBUS_SESSION_BUS_ADDRESS` there, and
`export` it in each.

## Run the client

Leave the service running, and start the client in another terminal:

```sh
rebar3 shell --apps checksum_client
```

The prompt comes first, and the client is ready after `===> Booted checksum_client`.

**A complete exchange.** The client opens the file, submits it, waits for the
result and forgets the job:

```erlang
checksum_client:file("README.md").
```

**A timeout.** The same steps, one at a time. Until the writing end is closed, the
service cannot know that there is nothing more to read:

```erlang
{Writer, Reader} = checksum_pipe:open().
{ok, Job} = checksum_client:submit(Reader).
checksum_client:result(Job, 1000).
```

This is `{error,timeout}`. The job is still there, and has a result once the content
is complete:

```erlang
socket:send(Writer, "hello").
socket:close(Writer).
checksum_client:result(Job, 1000).
```

**A signal.** Ask for the `Finished` of every job:

```erlang
checksum_client:watch().
```

Submit a file from a third terminal, with the first `busctl` command above. The
client did not submit it, and knows its checksum:

```erlang
checksum_client:finished().
checksum_client:unwatch().
```

**A refusal.** Stop the service, with `q().` in its shell. The bus answers in its
place:

```erlang
checksum_client:running().
checksum_client:file("README.md").
```

## Read it

The service, in [`apps/checksum_service/src`](apps/checksum_service/src):

1. `checksum_service_sup.erl`: where the connection to the bus goes in a
   supervision tree.
2. `checksum_service.erl`: the objects. `init/2` exports them and requests the
   name, `handle_dbus_method_call/2` answers the calls, and the documentation of the
   module has the interface.
3. `checksum_reader.erl`: reading a file descriptor, and closing it.

The client, in [`apps/checksum_client/src`](apps/checksum_client/src):

1. `checksum_client.erl`: calling methods, with and without waiting for an answer,
   and receiving signals.
2. `checksum_pipe.erl`: where the descriptor that is sent comes from.

What it shows:

- **An answer that comes later.** `Result` waits for the job to end, and the service
  answers other calls meanwhile.
- **A subtree.** One process serves every job, and the jobs come and go.
- **Calls are made where the answer is waited for**, in the process that calls the
  function. The process of the client only receives.
- **A lost connection.** The service ends with it, and its supervisor starts it
  again: the objects and the name are back on the next one. **The jobs are not.**
  They were in the state of the process that ended. The client comes back too, and
  has to `watch/0` again.
- **Descriptors.** Those of a call are closed when the callback returns, by the
  proxy. The service passes a copy to the reader of the job, which closes it.

What it leaves out: `busctl introspect` shows no method, because `dbus` does not
answer `Introspect` for you.

## Test it

```sh
dbus-run-session -- rebar3 ct
```

The suite runs the client, and the service in a second VM, on a bus of their own. Without a bus, it
fails.

## Start from it

Copy the directory, and remove the application you do not need. Remove `_checkouts` too,
which is a link to this repository: `dbus` then comes from Hex, in the version that
`rebar.config` names:

```erlang
{deps, [{dbus, "1.0.0-rc.2"}]}.
```

`rebar3` writes that version in `rebar.lock`. Take the file out of `.gitignore`, and
commit it.
