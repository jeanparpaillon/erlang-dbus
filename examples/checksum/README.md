# A checksum service

A D-Bus service written with [`dbus`](../../README.md), as an application of your
own would be. It computes the SHA-256 of what it reads from a file descriptor:
the caller opens the file, and the service needs neither its path nor the right to
open it.

## Run it

You need a session bus, which a desktop session has, OTP 27 or later, `rebar3`, a C
compiler, and `busctl`, which comes with systemd. In this directory:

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

## Read it

In [`apps/checksum_service/src`](apps/checksum_service/src):

1. `checksum_service_sup.erl`: where the connection to the bus goes in a
   supervision tree.
2. `checksum_service.erl`: the objects. `init/2` exports them and requests the
   name, `handle_dbus_method_call/2` answers the calls, and the documentation of the
   module has the interface.
3. `checksum_reader.erl`: reading a file descriptor, and closing it.

What it shows:

- **An answer that comes later.** `Result` waits for the job to end, and the service
  answers other calls meanwhile.
- **A subtree.** One process serves every job, and the jobs come and go.
- **A lost connection.** The service ends with it, and its supervisor starts it
  again: the objects and the name are back on the next one. **The jobs are not.**
  They were in the state of the process that ended.
- **Descriptors are closed.** The ones a refused call carries too: they are open in
  this VM from the moment the call is delivered.

What it leaves out: `busctl introspect` shows no method, because `dbus` does not
answer `Introspect` for you.

## Test it

```sh
dbus-run-session -- rebar3 ct
```

The suite runs the service in a second VM, on a bus of its own. Without a bus, it
fails.

## Start from it

Copy the directory, remove `_checkouts`, which is a link to this repository, and
say in `rebar.config` where `dbus` comes from:

```erlang
{deps, [{dbus, {git, "https://github.com/jeanparpaillon/erlang-dbus.git", {branch, "next"}}}]}.
```
