-module(dbus_connection).
-moduledoc """
Handles connection to a D-Bus peer.

## Incoming messages

What the peer sends reaches a process in one of three ways, by the type of the
message, always as `{dbus, Conn, Type, Serial, Message}`:

- a **reply**, `method_return` or `error`, goes to the process that sent the
  call it answers, with `send/2`, and `Serial` is what `send/2` returned. One
  that comes after `m:dbus_rpc` gave up waiting goes to nobody, and neither does
  one that answers no call, or that another sent than the peer that was called: the
  clients of a session bus can send some. Who has a well-known name is not known here,
  so a call made to one takes the reply of any;
- a **method call** goes to the process that exported its object path, with
  `export/2`, or a subtree that contains it, with `export/3`, and to no other;
- a **signal** goes to every process that called `subscribe/1`.

A method call to a path nobody exported is answered here, with
`org.freedesktop.DBus.Error.UnknownObject`. So is a call to the
`org.freedesktop.DBus.Peer` interface, on any path, exported or not: it asks
about the process at this end and not about an object. `Ping` has an empty reply,
and `GetMachineId` the ID that is in `/var/lib/dbus/machine-id` or
`/etc/machine-id`. Those are the only
calls the connection answers. On an exported path every other call is
delivered, whatever its interface and member, and the reply is the exporting
process's to send, with `reply/3` -- `dbus_method_return:build/3` for a result,
`dbus_error:unknown_method/1` and its neighbours for a call it does not take.

A message of a type this library does not know is ignored, as the specification
requires: nobody receives it, and the connection goes on.

A message that breaks the specification ends the connection, which stops with
`{unmarshal_error, Reason}`: a name, a path or a string that is not valid, a header field
that is missing or is not of its type, a size or a depth over its limit. The messages
received before it are delivered first. A bus lets no such message through.

## Watching a bus

A connection may be given the calls that are for other clients: by a match rule that
has `eavesdrop`, or by the bus once it was asked `BecomeMonitor`. It must answer none
of them, and it would, as above: the caller would get its error beside the reply of
the one it called, or in place of it, and the bus closes a monitor that sends anything.

Such a connection is started with the option `{monitor, true}`. A method call then
goes where a signal goes, to every process that called `subscribe/1`, whoever it is
for. The connection answers none, a call to `org.freedesktop.DBus.Peer` and one that
is for itself included, and nothing can be exported. A process that is given a call
there does not answer it either.

A reply to a call of another client goes to every subscriber too, with the serial that
its sender gave it. It says which call it answers by its `REPLY_SERIAL`, a number that
each client counts for itself: one from the peer that was called here, with the serial
of that call, is taken for its reply. So make the calls that you need first,
`BecomeMonitor` or the rule that matches replies last, and any other on another
connection.

The option asks the bus for nothing: the rule, or the call to `BecomeMonitor`, is
yours to send. Without it, add no rule that has `eavesdrop` and matches method calls,
and do not call `BecomeMonitor`. The replies to the others are then dropped.

## File descriptors

A message received with `UNIX_FDS` descriptors carries them on
`#dbus_message.fds`, and they are handed with it to the process that receives it,
which owns them: they are open in this OS process, they count against
`RLIMIT_NOFILE`, and this module will not close them. A message that goes to
several subscribers gives each of them descriptors of its own, for the same files.
A `m:dbus_proxy` closes them for its callback module. For any other process,
consuming one -- `socket:open/2`, a port program, a
NIF -- or `dbus_fd:close/1` is the owner's job, and so is `dbus_fd:dup/1` for a
descriptor that has to outlive the message it arrived with.

The descriptors nobody takes delivery of are this module's: a message that
fails to parse, descriptors that arrive when `AGREE_UNIX_FD` was never
exchanged, a method call the connection answers itself, a message of an unknown
type, a reply that came too late for `m:dbus_rpc` or answers no call, a signal with no
subscriber, and
the queue left over when the connection dies. Those are closed with
`dbus_fd:close/1` and logged with a count and a reason -- a discard nobody can
see is indistinguishable from a leak.

Descriptors *sent* stay the sender's. `sendmsg(2)` gives the peer a copy of the
open file description, not the number, so the descriptors in a message passed
to `send/2` are still open here when it returns.
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

%% Which process a path belongs to is decided inside `handle_info/2', behind a
%% transport, and what is exported below one inside `handle_call/3'. These
%% exports let `test/prop_dbus_export.erl' state both rules over any set of
%% exports, given as a list so that the property knows nothing of how they are
%% kept.
%%
%% `test/prop_dbus_connection.erl' gives a connection its bytes in any pieces, and the
%% state is opaque to it.
-export([exporter_of/2, exported_below/2, negotiated_state/0]).
-endif.

-behaviour(gen_server).

-export([
    start_link/1,
    start_link/2,
    stop/1,
    get_guid/1,
    subscribe/1,
    export/2,
    export/3,
    unexport/2,
    children/2,
    send/2,
    reply/3,
    abandon/2
]).
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2
]).

%% The name of the bus, as the one that a call is made to and the one that a reply is from.
-define(BUS_NAME, <<"org.freedesktop.DBus">>).

-record(state, {
    %% The calls that wait for their reply: `{Serial, Caller, Peer}', with `abandoned' for
    %% the caller that gave up, and whom `called_peer/1' says that the call was made to.
    callers :: ets:table(),
    auth_ctx :: term() | undefined,
    transport :: dbus_transport:connection() | undefined,
    guid = <<>> :: binary(),
    agree_unix_fd = false :: boolean(),
    serial = 1 :: dbus_serial(),
    reader :: pid() | undefined,
    %% The bytes that came after the last message that was delivered, and how many there must
    %% be before they are looked at: see `accumulate/3'. At first, what says the size of a
    %% message.
    acc = <<>> :: binary(),
    needed = dbus_marshaller:message_size(<<>>) :: pos_integer(),
    fds = [] :: [dbus_fd:fd()],
    %% Who called `subscribe/1', each with its monitor. They are this
    %% connection's own, as its exports are: nothing is shared with the other
    %% connections of the VM, so that one can end without the others.
    subscribers = #{} :: #{pid() => reference()},
    %% Who serves which object path. Only this process reads it: a call is
    %% routed where it is framed.
    exports = #{} :: exports(),
    %% The option `monitor': the calls are published, and none is answered or routed.
    monitor = false :: boolean(),
    %% One monitor per exporting process, however many paths it holds.
    monitors = #{} :: #{pid() => reference()}
}).

%% An exact export and a subtree export of one path are two entries, and may
%% be two processes: the object, and whatever answers for what is below it.
-type exports() :: #{{export_kind(), Path :: binary()} => pid()}.
-type export_kind() :: exact | subtree.

-doc """
A connection: the pid that `dbus:get_conn/1` or `start_link/2` gives, or the name that it was
registered with. `{dbus, Conn, Type, Serial, Message}` always has the pid.
""".
-type connection() :: gen_server:server_ref().
%% Not opaque: a caller writes these options itself, and Dialyzer refuses a term
%% built outside the module of an opaque type.
-doc "An option of `start_link/2`, which explains each.".
-type option() ::
    {server_ref, gen_server:server_ref()}
    %% Per-mechanism context, key is module name
    | {auth_ctx, map()}
    | {monitor, boolean()}.

-doc "An option of `export/3`: `subtree` is for a path and all those below it.".
-type export_opt() :: subtree.
-doc """
Why a path was not exported: it is not a valid object path, or the process that is given exports it
already, or the connection was started with `{monitor, true}` and serves nothing.
""".
-type export_error() ::
    {invalid_path, term()}
    | {already_exported, pid()}
    | monitor.

-doc """
Why no address could be used: each that was tried, in order, with its reason. A server that was
reached and did not authenticate this client is `{auth_error, _}`. `no_addresses` is for an empty
list.
""".
-type connect_error() ::
    {connect_failed, [{dbus_address(), {auth_error, term()} | term()}]}
    | no_addresses.

-export_type([
    connection/0,
    connect_error/0,
    option/0,
    export_opt/0,
    export_error/0
]).

-doc "Connect to a peer, without options. See `start_link/2`.".
-spec start_link(dbus_address() | [dbus_address()]) -> gen_server:start_ret().
start_link(Addresses) when is_list(Addresses) ->
    start_link(Addresses, []);
start_link(Address) ->
    start_link([Address], []).

-doc """
Connect to the first address that can be used, and authenticate.

The addresses are tried in order, and any failure leads to the next one: no server, a
transport that this library does not have, a server that refuses this client, closes the
connection or stops answering.

When none can be used, the error gives them all, in the order they were tried, each with
its reason:

```erlang
{error, {connect_failed, [{Address, Reason}]}}
```

`Address` is the `#dbus_address{}` that was given. `Reason` is `{auth_error, _}` when the
server was reached and the authentication failed, and anything else when it was not reached.
An empty list of addresses is `{error, no_addresses}`.

This returns once the connection is authenticated, or has failed. Each address may hold it
for 5 seconds to authenticate, after 5 seconds at most to connect for `tcp:` and
`nonce-tcp:`, and what the system takes to find the addresses of a host. These are tried in
turn, IPv4 first, within those 5 seconds, and `Reason` is that of the first. `family=ipv4` or
`family=ipv6` in the address keeps those of one family.

The options:

- `{server_ref, Ref}`: the name to register, as `gen_server:start_link/4` takes it.
- `{auth_ctx, Map}`: what the authentication mechanisms are given, by the name of their
  module.
- `{monitor, true}`: the connection is to watch a bus, and answers no method call. Each one
  goes to every subscriber, and so do the replies to the calls of others. See
  "Watching a bus", above. `false` is the default.
""".
-spec start_link(dbus_address() | [dbus_address()], [option()]) -> gen_server:start_ret().
start_link(Addresses, Options) when is_list(Addresses) ->
    StartArgs = #{
        addresses => Addresses,
        auth_ctx => proplists:get_value(auth_ctx, Options, #{}),
        monitor => proplists:get_value(monitor, Options, false)
    },
    case proplists:get_value(server_ref, Options) of
        undefined ->
            gen_server:start_link(?MODULE, StartArgs, []);
        Ref ->
            gen_server:start_link(Ref, ?MODULE, StartArgs, [])
    end.

-doc """
Close a connection that `start_link/1,2` made.

What belongs to it goes with it: its names, its match rules and its exports. Who waits for a reply
gets `{error, {connection_down, normal}}`, and each `m:dbus_proxy` on it stops. It exits if the
connection is not there.

One that `m:dbus` made is closed with `dbus:stop/1`: its supervisor would make it again.
""".
-spec stop(connection()) ->
    ok.
stop(Connection) ->
    gen_server:stop(Connection).

-doc """
The identifier of the server, which it gave when it authenticated this client: 32 hexadecimal
digits. Two connections with the same one are to the same server.
""".
-spec get_guid(connection()) ->
    {ok, binary()}.
get_guid(Connection) ->
    gen_server:call(Connection, get_guid).

-doc """
Subscribe to connection messages

Messages are sent to subscribers as:
`{dbus, Conn, Type, Serial, Message}`

A subscriber receives the signals. It does not receive method calls: those go to
the process that exported their object path, with `export/2`. Nor does it receive
replies, except those to the calls that it sent itself, which need no subscription.
On a connection started with `{monitor, true}` it receives every method call, and
answers none, and the replies to the calls of others.
""".
-spec subscribe(connection()) -> ok.
subscribe(Connection) ->
    gen_server:cast(Connection, {subscribe, self()}).

-doc """
Serve an object path: the calling process receives the method calls to it.

Each call is delivered as `{dbus, Conn, method_call, Serial, Message}`, to
this process and to no other, in the order the peer sent them. The process
owns the reply, and the file descriptors the call carried. It answers every
call it is given, with `reply/3`: the connection answers only `Peer` and the paths
nobody exported.

The path is served when this returns. Export the objects of a service before
requesting its name: in the other order, a peer that sees the name can call
an object that is not there yet.

A path has one process. Exporting one that another process holds is
`{error, {already_exported, Pid}}`, and exporting one this process already
holds is `ok`. `export/3` serves a whole subtree. `{error, {invalid_path, Path}}` is for what the specification
does not accept as an object path ("Valid Object Paths"): it starts with `/`,
its elements are made of `[A-Za-z0-9_]` and are not empty, and only the root
ends with `/`. `{error, monitor}` is for a connection started with
`{monitor, true}`, where no call is routed to a path.

The export lasts until `unexport/2`, or until the process exits. It does not
outlive the connection either: a process that serves an object over a
connection that is restarted exports again on the new one.
""".
-spec export(connection(), Path :: binary()) -> ok | {error, export_error()}.
export(Connection, Path) ->
    export(Connection, Path, []).

-doc """
Serve an object path as `export/2` does or, with `subtree`, the path and
every path below it.

A subtree is for one process that answers for objects it does not export one
by one: a set that changes too often, or the nodes above its objects, which a
tool walks down from `/`. It contains whole elements: a subtree at `/a/b`
contains `/a/b` and `/a/b/c`, not `/a/bc`. One at `/` contains every path.

The most specific export gets the call. An exact export of the path comes
first, then the subtree at the path itself, then the one at its parent, and so
on up to `/`. So a process may export an object inside a subtree that
another one serves, and take its calls.

An exact export and a subtree export of the same path are two exports, which
may belong to two processes: `{error, {already_exported, Pid}}` is for an
export of the same kind.
""".
-spec export(connection(), Path :: binary(), [export_opt()]) -> ok | {error, export_error()}.
export(Connection, Path, Options) when is_list(Options) ->
    gen_server:call(Connection, {export, export_kind(Options), Path, self()}).

-doc """
Stop serving an object path exported by the calling process.

Both exports of the path go, the exact one and the subtree, when this process
holds both. `{error, not_exported}` when it holds neither, whether nobody does
or another process does.

A call to the path then goes to a subtree that contains it, if there is one,
and is answered `org.freedesktop.DBus.Error.UnknownObject` otherwise.
""".
-spec unexport(connection(), Path :: binary()) -> ok | {error, not_exported}.
unexport(Connection, Path) ->
    gen_server:call(Connection, {unexport, Path, self()}).

-doc """
The names of what is exported below an object path.

They are the next path element of every path exported below `Path`, sorted, each
once: names and not paths, as the `<node>` elements of the introspection data
hold them. With `/org/example/a` and `/org/example/b/c` exported:

| `Path` | `children/2` |
|---|---|
| `/` | `[<<"org">>]` |
| `/org/example` | `[<<"a">>, <<"b">>]` |
| `/org/example/b` | `[<<"c">>]` |
| `/org/example/a` | `[]` |

Every export of the connection counts, whichever process made it, with
`export/2` or with `subtree`. The paths inside of a subtree are known to its
owner only, and are not there.

`Path` need not be exported. One that leads to no export has no children, and
neither has one that is not a valid object path.
""".
-spec children(connection(), Path :: binary()) -> [Name :: binary()].
children(Connection, Path) ->
    gen_server:call(Connection, {children, Path}).

-doc """
Send given message to the D-Bus peer.

The serial is allocated here, whatever the message type: calls, replies and
signals all count against the same sequence. A reply to a method call is
delivered to the process that sent it, as `{dbus, Conn, Type, Serial, Message}`.

`#dbus_message.fds` travel with it. On a connection that did not negotiate
`AGREE_UNIX_FD` a message carrying descriptors is `{error, unix_fd_not_negotiated}`
and nothing is written; the descriptors stay open and stay the caller's.

A message that does not marshal is `{error, {marshal, Reason}}`, `Reason` being
one of these. The bus closes the connection that sends such a message.

- `{bad_header_field, Code}`: a name, a path or another field of the header is not valid,
  has the wrong type or is there twice. `Code` is one of the `FIELD_` macros of `dbus.hrl`.
  The path and the interface `org.freedesktop.DBus.Local` are reserved, and refused too.
- `{missing_header_field, Code}`: a field that the type of the message requires is not
  there.
- `{bad_signature, _}`: the types of the body make a signature that the specification
  forbids.
- `{invalid_parameters, Types}`: the body does not fit its types. This is also for a string
  that is not UTF-8, an object path or a signature that is not one, an array over 64 MiB,
  and more than 64 nested containers.
- `{message_too_long, Size}`: the message is over 128 MiB.
- `{too_many_fds, N}`: there are more descriptors than a message may carry.

Any other reason is for a person to read. Nothing is written for such a message, no
serial is spent, and the connection goes on serving its other users.
""".
-spec send(connection(), dbus_message()) ->
    {ok, dbus_serial()} | {error, term()}.
send(Connection, Message) ->
    Type = dbus_message:get_type(Message),
    gen_server:call(Connection, {send, Type, Message}).

-doc """
Answer a method call: send `Reply`, unless `Call` asked for no reply.

`Call` is the method call as it was delivered, and `Reply` what
`dbus_method_return:build/3` or one of the `m:dbus_error` functions built from
it. This is how a process that serves an object answers, at once or later: it
needs the call and nothing else, and it may be made from any process.

A call flagged `NO_REPLY_EXPECTED` gets none: the specification has the
receiver "not send the reply message (regardless of whether the reply would
have been `METHOD_RETURN` or `ERROR`)". Nothing is sent for it and the answer
is `ok`, so the rule is kept here and a handler builds its reply without
looking at the flag.

`{error, {not_a_reply, Type}}` for a `Reply` that is a method call or a
signal, which is refused before anything is sent. Any other error is
`send/2`'s.
""".
-spec reply(connection(), Call :: dbus_message(), Reply :: dbus_message()) ->
    ok | {error, term()}.
reply(Connection, #dbus_message{} = Call, #dbus_message{} = Reply) ->
    case dbus_message:get_type(Reply) of
        Type when Type =:= method_return; Type =:= error ->
            case dbus_method_call:no_reply_expected(Call) of
                true -> ok;
                false -> send_reply(Connection, Reply)
            end;
        Type ->
            {error, {not_a_reply, Type}}
    end.

send_reply(Connection, Reply) ->
    case send(Connection, Reply) of
        {ok, _Serial} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% Internal, for `dbus_rpc': nobody waits any more for the reply to the call sent
%% with this serial. The connection drops it when it comes, with its descriptors.
%%
%% A call and not a cast: once it returns, the reply is either in the mailbox of
%% the caller already, or will never be. Only the process that sent the call can
%% give it up; for any other serial this does nothing.
-doc false.
-spec abandon(connection(), dbus_serial()) -> ok.
abandon(Connection, Serial) ->
    gen_server:call(Connection, {abandon, Serial}).

%%%
%%% Callbacks implementation
%%%
-doc false.
init(
    #{
        addresses := Addresses,
        auth_ctx := AuthCtx,
        monitor := Monitor
    } = _StartArgs
) ->
    process_flag(trap_exit, true),
    Callers = ets:new(?MODULE, [set, private]),
    State = #state{auth_ctx = AuthCtx, callers = Callers, monitor = Monitor},
    try_connect(Addresses, [], State).

-doc false.
handle_call(get_guid, _From, #state{guid = Guid} = State) ->
    {reply, {ok, Guid}, State};
%% Refused before a serial is allocated: nothing was written, so nothing was
%% spent. The transport answers `unix_fd_not_supported' for a socket that
%% cannot carry a descriptor at all; this is the other half -- one it could
%% carry, that the peer never agreed to.
handle_call(
    {send, _Type, #dbus_message{fds = [_ | _]}},
    _From,
    #state{agree_unix_fd = false} = State
) ->
    {reply, {error, unix_fd_not_negotiated}, State};
%% Every outgoing message is serialled here, replies and signals included: the
%% serial counts *our* messages and a zero one does not marshal, so it is not
%% the caller's to set. What a reply answers is `REPLY_SERIAL', a field the
%% caller does fill in, and this leaves it alone.
%%
%% The serial is spent only once the message has marshalled: one that does not
%% was never written, so the next message takes the number it would have had.
handle_call({send, Type, Message}, From, State) ->
    case send_message(Message, State) of
        {ok, Sent, State1} ->
            {reply, {ok, dbus_message:get_serial(Sent)}, expect_reply(Type, Sent, From, State1)};
        {error, Reason, State1} ->
            {reply, {error, Reason}, State1}
    end;
%% The entry is kept, with nobody in it, until the reply comes: what is dropped is then
%% known to be late, and a connection that watches a bus does not publish it.
handle_call({abandon, Serial}, {Pid, _Tag}, #state{callers = Callers} = State) ->
    case ets:lookup(Callers, Serial) of
        [{Serial, {Pid, _}, Peer}] -> true = ets:insert(Callers, {Serial, abandoned, Peer});
        _ -> true
    end,
    {reply, ok, State};
%% Refused, where it would be given nothing: no call is routed there.
handle_call({export, _Kind, _Path, _Pid}, _From, #state{monitor = true} = State) ->
    {reply, {error, monitor}, State};
handle_call({export, Kind, Path, Pid}, _From, State) ->
    case dbus_valid:object_path(Path) of
        true ->
            {Reply, State1} = add_export({Kind, Path}, Pid, State),
            {reply, Reply, State1};
        false ->
            {reply, {error, {invalid_path, Path}}, State}
    end;
handle_call({unexport, Path, Pid}, _From, State) ->
    {Reply, State1} = remove_export(Path, Pid, State),
    {reply, Reply, State1};
handle_call({children, Path}, _From, #state{exports = Exports} = State) ->
    {reply, children_of(Path, Exports), State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast({subscribe, Subscriber}, State) ->
    {noreply, add_subscriber(Subscriber, State)};
handle_cast(_Request, State) ->
    {noreply, State}.

%% Descriptors on a connection that never negotiated them: the peer is not
%% speaking the protocol it agreed to, so the connection stops rather than
%% carrying on with a queue it has no rule for.
-doc false.
handle_info(
    {data, _Data, [_ | _] = Fds, From},
    #state{reader = From, agree_unix_fd = false} = State
) ->
    discard_fds(Fds, unix_fd_not_negotiated),
    {stop, {unexpected_fds, length(Fds)}, State};
handle_info(
    {data, Data, Fds, From},
    #state{reader = From} = State
) ->
    accumulate(Data, Fds, State);
handle_info({'EXIT', Reader, Reason}, #state{reader = Reader} = State) ->
    {stop, {reader_exit, Reason}, State};
%% An exporting process is gone, and what it served with it: its paths answer
%% `UnknownObject' again, rather than swallowing calls nobody will answer. Or
%% it is a subscriber. A process that is both has a monitor for each.
handle_info(
    {'DOWN', Ref, process, Pid, _Reason},
    #state{monitors = Monitors, subscribers = Subscribers} = State
) ->
    case {Monitors, Subscribers} of
        {#{Pid := Ref}, _} -> {noreply, remove_exports_of(Pid, State)};
        {_, #{Pid := Ref}} -> {noreply, State#state{subscribers = maps:remove(Pid, Subscribers)}};
        _ -> {noreply, State}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

-doc false.
terminate(Reason, #state{fds = Fds}) ->
    discard_fds(Fds, {connection_terminated, Reason}),
    ok.

%%%
%%% Private
%%%

%% `marshal_message/1' raises for a message it cannot encode, and this runs in
%% the connection: uncaught, one caller's malformed message would stop the
%% `gen_server', and with it, under `dbus:start_link/1,2', the bus proxy and
%% every name the connection owns. So the mistake goes back to the caller that
%% made it.
%%
%% The whole `error' class, not a list of reasons: the marshaller's own `try'
%% covers the body alone and turns what it raises into
%% `{invalid_parameters, Types}'. The header fields and the signature are
%% checked outside it, and raise as they are -- `{bad_header_field, Code}',
%% `{bad_signature, _}', or a `function_clause' for a field list that is not
%% one.
marshal(Message) ->
    try
        {ok, dbus_marshaller:marshal_message(Message)}
    catch
        error:Reason ->
            {error, {marshal, Reason}}
    end.

%% One way out for every message, a caller's or the connection's own, because
%% they share the sequence of serials.
send_message(Message, #state{transport = Conn} = State) ->
    Message1 = dbus_message:set_serial(State#state.serial, Message),
    case marshal(Message1) of
        {ok, Data} ->
            State1 = incr_serial(State),
            case dbus_transport:send(Conn, Data, Message1#dbus_message.fds) of
                ok -> {ok, Message1, State1};
                {error, Reason} -> {error, Reason, State1}
            end;
        {error, Reason} ->
            {error, Reason, State}
    end.

%% Only a method call is answered, and only one that asked to be: the entry is
%% what routes the reply back to this caller, and an entry nothing will ever
%% match is a leak for as long as the connection lives.
expect_reply(method_call, Message, From, #state{callers = Callers} = State) ->
    case dbus_method_call:no_reply_expected(Message) of
        true ->
            State;
        false ->
            Entry = {dbus_message:get_serial(Message), From, called_peer(Message)},
            true = ets:insert(Callers, Entry),
            State
    end;
expect_reply(_Type, _Message, _From, State) ->
    State.

%% Who a call is made to, as `SENDER' will name it in the reply: always by its unique
%% name, the bus excepted. Who has any other name is the bus's to know, and may change
%% while the call waits: `any'.
-spec called_peer(dbus_message()) -> binary() | any.
called_peer(Call) ->
    case dbus_message:find_field(?FIELD_DESTINATION, Call) of
        #dbus_variant{value = <<":", _/binary>> = Unique} -> Unique;
        #dbus_variant{value = ?BUS_NAME} -> ?BUS_NAME;
        _ -> any
    end.

%% Whether a reply may come from this sender. The bus answers for a peer that is not
%% there, or that ended. It writes `SENDER' in all that it delivers, so that no client
%% can do without: a reply that has none comes from a peer with no bus between, or from
%% the proxy of a sandbox (xdg-dbus-proxy), which refuses a call in place of the bus.
-spec may_answer(Sender :: binary() | undefined, binary() | any) -> boolean().
may_answer(_Sender, any) -> true;
may_answer(undefined, _Peer) -> true;
may_answer(?BUS_NAME, _Peer) -> true;
may_answer(Sender, Peer) -> Sender =:= Peer.

%% "The library will then try to connect to the first address and if that fails, it'll try to
%% connect to the next one specified" -- Server Addresses. A server that is there and does not
%% authenticate this client has failed as well: a socket left by one that is stuck is no better
%% than none.
%%
%% `Failed' has the addresses that were tried, the last one first.
try_connect([], [], _State) ->
    {stop, no_addresses};
try_connect([], Failed, _State) ->
    {stop, {connect_failed, lists:reverse(Failed)}};
try_connect([Address | Addresses], Failed, State) ->
    case connect_to(Address, State) of
        {ok, State1} ->
            {ok, State1};
        {error, Reason} ->
            ?LOG_ERROR("Failed to connect to ~p: ~p", [Address, Reason]),
            try_connect(Addresses, [{Address, Reason} | Failed], State)
    end.

connect_to(Address, State) ->
    case dbus_transport:connect(Address) of
        {ok, Conn} ->
            ?LOG_INFO("Successfully connected to ~p", [Address]),
            authenticate(State#state{transport = Conn});
        {error, Reason} ->
            {error, Reason}
    end.

authenticate(#state{transport = Conn} = State) ->
    % As of spec, client must send nul byte right after connecting and before
    % authentication
    dbus_transport:send(Conn, <<0>>),

    case dbus_auth_client_mech:try_auth(State#state.auth_ctx, Conn) of
        {ok, Auth} ->
            ?LOG_INFO("Authentication successful, server guid: ~p", [Auth#dbus_auth.guid]),
            handle_begin(Auth, State);
        {error, Reason} ->
            %% This process may go on with the next address, and for as long as that
            %% connection lasts: the socket would stay open with it.
            _ = dbus_transport:close(Conn),
            {error, {auth_error, Reason}}
    end.

handle_begin(
    #dbus_auth{guid = Guid, agree_unix_fd = AgreeUnixFd},
    #state{transport = Conn} = State
) ->
    Reader = start_reader(Conn),
    State1 = State#state{
        reader = Reader,
        guid = Guid,
        agree_unix_fd = AgreeUnixFd
    },
    {ok, State1}.

%% A large message comes in many reads. The runtime appends to a binary in place, so that its
%% bytes are copied about once, for as long as nothing looks into that binary: the append that
%% comes after a match copies all of it. To decode at each read what came so far took a time
%% that grew with the square of the size, 10 seconds for 16 MiB.
%%
%% So the bytes are left alone until the message is whole. `byte_size/1' is no match.
accumulate(Data, Fds, #state{acc = Acc, needed = Needed, fds = Queue} = State) ->
    Bin = <<Acc/binary, Data/binary>>,
    case byte_size(Bin) < Needed of
        true -> {noreply, State#state{acc = Bin, fds = Queue ++ Fds}};
        false -> decode(Bin, Queue ++ Fds, State)
    end.

%% Every message that came, until what is left is the start of one, or no message. The
%% valid ones before an invalid one come first, and are dispatched before its error is
%% seen. "Any invalid protocol or spec violations should result in immediately dropping
%% the connection" -- Invalid Protocol and Spec Extensions.
decode(Bin, Queue, State) ->
    case dbus_marshaller:unmarshal_data(Bin, Queue) of
        {ok, Messages, Rest, Queue1} ->
            decode(Rest, Queue1, dispatch_messages(Messages, State));
        %% Either the bytes are short or the descriptors are: both are in
        %% flight and the next `recv' completes the message.
        more ->
            %%
            %% The size is known from the first 16 bytes, where one over the limit is an error
            %% already. Without its descriptors a message has that size, and is decoded again at
            %% the next `recv'.
            Needed = dbus_marshaller:message_size(Bin),
            {noreply, State#state{acc = Bin, needed = Needed, fds = Queue}};
        {error, Reason} ->
            %% Nothing was framed, so nothing claimed a descriptor: what is in the
            %% queue is undeliverable. The bytes are not kept in the state, which is
            %% logged with the reason.
            discard_fds(Queue, {unmarshal_error, Reason}),
            {stop, {unmarshal_error, Reason}, State#state{acc = <<>>, fds = []}}
    end.

%% The state is threaded because dispatching may send: the reply to a call
%% nobody serves takes a serial like any other message.
dispatch_messages(Messages, State) ->
    lists:foldl(fun dispatch_message/2, State, Messages).

%% "Unknown types must be ignored" -- Message Format. Before anything asks for the
%% type by its name, since it has none. The message was decoded all the same: it
%% "must still be well-formed", and it is what says which descriptors are its own.
%%
%% Logged for debugging only, or a peer could fill the log with it.
dispatch_message(#dbus_message{header = #dbus_header{type = Type}, fds = Fds}, State) when
    Type > ?TYPE_SIGNAL
->
    ?LOG_DEBUG("Ignoring a message of unknown type ~b", [Type]),
    discard_fds(Fds, {unknown_message_type, Type}),
    State;
dispatch_message(#dbus_message{} = Message, State) ->
    case dbus_message:get_type(Message) of
        method_return ->
            dispatch_return(method_return, Message, State);
        error ->
            dispatch_return(error, Message, State);
        method_call ->
            dispatch_call(Message, State);
        _ ->
            publish_message(Message, State),
            State
    end.

%% The entry of a call goes with the reply that answers it, and with no other: a client
%% that sends one in place of the peer that was called would make the call fail.
dispatch_return(Type, Message, #state{callers = Callers} = State) ->
    Serial = dbus_message:find_field(?FIELD_REPLY_SERIAL, Message),
    Sender = dbus_message:find_field(?FIELD_SENDER, Message),
    case ets:lookup(Callers, Serial) of
        [{Serial, Caller, Peer}] ->
            case may_answer(Sender, Peer) of
                true ->
                    ets:delete(Callers, Serial),
                    claimed_reply(Caller, Type, Serial, Message);
                false ->
                    unclaimed_reply(Message, Serial, State)
            end;
        [] ->
            unclaimed_reply(Message, Serial, State)
    end,
    State.

claimed_reply(abandoned, _Type, Serial, Message) ->
    discard_fds(Message#dbus_message.fds, {late_reply, Serial});
claimed_reply({Pid, _Tag}, Type, Serial, Message) ->
    case takes_delivery(Pid, Message) of
        true -> Pid ! {dbus, self(), Type, Serial, Message};
        false -> discard_fds(Message#dbus_message.fds, {caller_ended, Serial})
    end.

%% A reply to no call that was sent here, or to one that asked for none, or that another
%% sent than the peer that was called. A session bus lets any client send one, and its
%% sender chooses both its serial and its `REPLY_SERIAL'. A subscriber that makes calls
%% would take it for the answer to the next one: what it waits for is a reply with a
%% serial. So nobody gets it, except on a connection that watches a bus, which is there
%% for the replies to the others.
unclaimed_reply(Message, _Serial, #state{monitor = true} = State) ->
    publish_message(Message, State);
unclaimed_reply(#dbus_message{fds = Fds}, Serial, #state{monitor = false}) ->
    ?LOG_DEBUG("Ignoring a reply that answers no call, with the reply serial ~b", [Serial]),
    discard_fds(Fds, {unclaimed_reply, Serial}).

%% A caller that gives up says so, with `abandon/2'. One that was killed says
%% nothing, and what is sent to it is lost: descriptors would stay open for as long
%% as the VM runs.
%%
%% Asked for a reply with descriptors only. The others need no closing, and the
%% answer may have to wait for the process that is asked about.
%%
%% A process of another node cannot be asked about: `is_process_alive/1' raises, and
%% would stop the connection.
takes_delivery(_Pid, #dbus_message{fds = []}) -> true;
takes_delivery(Pid, _Message) when node(Pid) =/= node() -> true;
takes_delivery(Pid, _Message) -> is_process_alive(Pid).

%% A connection that watches a bus is given the calls of the others, and `PATH' does
%% not say whose a call is: `DESTINATION' does, and the connection does not know its
%% own names. None is answered here, or the caller would have two replies ("Tools
%% which eavesdrop on the message bus should be careful to avoid sending a reply or
%% error" -- Eavesdropping), and the bus closes a monitor that sends anything
%% (`BecomeMonitor'). None is routed, since whoever serves the path would answer.
dispatch_call(Call, #state{monitor = true} = State) ->
    publish_message(Call, State),
    State;
%% Otherwise a call is never published: a subscriber that answered one would answer
%% beside the process that serves the path, or instead of nobody.
dispatch_call(Call, #state{exports = Exports} = State) ->
    case route(Call, Exports) of
        {deliver, Pid} ->
            Pid ! {dbus, self(), method_call, dbus_message:get_serial(Call), Call},
            State;
        peer ->
            discard_fds(Call#dbus_message.fds, peer_call),
            answer(Call, fun dbus_peer:reply/1, State);
        unknown_object ->
            discard_fds(Call#dbus_message.fds, unknown_object),
            answer(Call, fun dbus_error:unknown_object/1, State)
    end.

%% "The application receiving the method should not send the reply message
%% (regardless of whether the reply would have been METHOD_RETURN or ERROR)"
%% -- Method Calls. For a call flagged so, the reply is not even built.
answer(Call, Build, State) ->
    case dbus_method_call:no_reply_expected(Call) of
        true -> State;
        false -> send_own_reply(Build(Call), State)
    end.

%% Where a method call goes. A call to `org.freedesktop.DBus.Peer' is the
%% connection's, and is told before the exports are read: the specification
%% has it answered on any path.
%%
%% Any other goes by its `PATH' and the exports alone. `INTERFACE' is optional
%% in a call and `MEMBER' means nothing without the object: what an object does
%% with a call is the object's business. The most specific export wins: the
%% exact one, then the nearest subtree.
%%
%% Pure, so that it is tested without a transport.
-spec route(dbus_message(), exports()) -> {deliver, pid()} | peer | unknown_object.
route(Call, Exports) ->
    case dbus_peer:is_peer_call(Call) of
        true ->
            peer;
        false ->
            case find_exporter(dbus_message:find_field(?FIELD_PATH, Call), Exports) of
                {ok, Pid} -> {deliver, Pid};
                error -> unknown_object
            end
    end.

%% A reply the connection sends for itself. Nobody is waiting for the outcome,
%% and a transport that fails here fails for the reader too, which is what
%% stops the connection.
send_own_reply(Reply, State) ->
    case send_message(Reply, State) of
        {ok, _Sent, State1} ->
            State1;
        {error, Reason, State1} ->
            ?LOG_WARNING("Failed to send ~p: ~p", [Reply, Reason]),
            State1
    end.

%% Whoever receives a descriptor has to close it, so that no two processes are
%% given the same one: the first subscriber gets those that came, and each of the
%% others has copies.
publish_message(Message, #state{subscribers = Subscribers}) ->
    case maps:keys(Subscribers) of
        [] ->
            discard_fds(Message#dbus_message.fds, no_subscriber);
        [First | Others] ->
            %% Copied before anything is delivered: the first subscriber may close
            %% its own at once.
            Copies = [{Pid, copy_fds(Message)} || Pid <- Others],
            lists:foreach(fun deliver/1, [{First, Message} | Copies])
    end.

deliver({Pid, Message}) ->
    Pid !
        {dbus, self(), dbus_message:get_type(Message), dbus_message:get_serial(Message), Message}.

copy_fds(#dbus_message{fds = Fds} = Message) ->
    Message#dbus_message{fds = copy_fds(Fds, [])}.

%% All of them or none: the body of the message has indexes into the whole list.
copy_fds([], Copies) ->
    lists:reverse(Copies);
copy_fds([Fd | Fds], Copies) ->
    case dbus_fd:dup(Fd) of
        {ok, Copy} ->
            copy_fds(Fds, [Copy | Copies]);
        {error, Posix} ->
            ?LOG_WARNING("A subscriber gets a message without its file descriptors: ~p", [Posix]),
            lists:foreach(fun close_fd/1, Copies),
            []
    end.

%% Subscribing twice is subscribing once: one delivery, and one monitor.
add_subscriber(Pid, #state{subscribers = Subscribers} = State) when is_map_key(Pid, Subscribers) ->
    State;
add_subscriber(Pid, #state{subscribers = Subscribers} = State) ->
    State#state{subscribers = Subscribers#{Pid => erlang:monitor(process, Pid)}}.

%%%
%%% Exports
%%%

%% The kind of export an option list asks for. An option this does not know
%% is ignored, as `dbus_bus:request_name/3' ignores one.
export_kind(Options) ->
    case lists:member(subtree, Options) of
        true -> subtree;
        false -> exact
    end.

add_export(Key, Pid, #state{exports = Exports} = State) ->
    case Exports of
        #{Key := Pid} ->
            {ok, State};
        #{Key := Other} ->
            {{error, {already_exported, Other}}, State};
        _ ->
            State1 = monitor_exporter(Pid, State),
            {ok, State1#state{exports = Exports#{Key => Pid}}}
    end.

%% Both kinds at once: the caller names a path, not what it asked for it.
remove_export(Path, Pid, #state{exports = Exports} = State) ->
    Held = [Key || Key <- [{exact, Path}, {subtree, Path}], maps:find(Key, Exports) =:= {ok, Pid}],
    case Held of
        [] ->
            {{error, not_exported}, State};
        _ ->
            State1 = State#state{exports = maps:without(Held, Exports)},
            {ok, demonitor_idle_exporter(Pid, State1)}
    end.

%% The exact export of the path, else the subtree at the path, at its parent,
%% and so on up to the root: the first one found is the longest that contains
%% the path. Walking up drops one whole element at a time, which is what keeps
%% `/a/b' from containing `/a/bc'.
%%
%% The path is a valid one: `dbus_marshaller' refuses a call that comes without the
%% field, or with one that "Valid Object Paths" does not allow, before it is a message.
-spec find_exporter(Path :: binary(), exports()) -> {ok, pid()} | error.
find_exporter(Path, Exports) ->
    case Exports of
        #{{exact, Path} := Pid} -> {ok, Pid};
        _ -> find_subtree(Path, Exports)
    end.

find_subtree(Path, Exports) ->
    case Exports of
        #{{subtree, Path} := Pid} ->
            {ok, Pid};
        _ ->
            case parent_path(Path) of
                none -> error;
                Parent -> find_subtree(Parent, Exports)
            end
    end.

%% `none' for the root, which has no parent. Any other valid path has a slash, and
%% nothing after its last one that is one.
parent_path(<<"/">>) ->
    none;
parent_path(<<"/", _/binary>> = Path) ->
    case lists:last(binary:matches(Path, <<"/">>)) of
        {0, 1} -> <<"/">>;
        {Pos, 1} -> binary:part(Path, 0, Pos)
    end.

%% The next element of every exported path that is below this one. The separator
%% is part of what they share, which is what keeps `/a/b' from being above
%% `/a/bc'. The root ends with it already, and is the one path that can be found
%% below itself.
%%
%% The path is checked first: the empty binary would be taken for the root.
-spec children_of(term(), exports()) -> [binary()].
children_of(Path, Exports) ->
    case dbus_valid:object_path(Path) of
        true ->
            Above = with_separator(Path),
            Size = byte_size(Above),
            lists:usort([
                hd(binary:split(Below, <<"/">>))
             || {_Kind, <<Start:Size/binary, Below/binary>>} <- maps:keys(Exports),
                Start =:= Above,
                Below =/= <<>>
            ]);
        false ->
            []
    end.

with_separator(<<"/">>) -> <<"/">>;
with_separator(Path) -> <<Path/binary, "/">>.

remove_exports_of(Pid, #state{exports = Exports, monitors = Monitors} = State) ->
    State#state{
        exports = maps:filter(fun(_Path, Owner) -> Owner =/= Pid end, Exports),
        monitors = maps:remove(Pid, Monitors)
    }.

monitor_exporter(Pid, #state{monitors = Monitors} = State) when is_map_key(Pid, Monitors) ->
    State;
monitor_exporter(Pid, #state{monitors = Monitors} = State) ->
    State#state{monitors = Monitors#{Pid => erlang:monitor(process, Pid)}}.

%% The monitor goes with the last path of a process, so that a process that
%% stopped serving is not answered for when it exits much later.
demonitor_idle_exporter(Pid, #state{exports = Exports, monitors = Monitors} = State) ->
    case lists:member(Pid, maps:values(Exports)) of
        true ->
            State;
        false ->
            {Ref, Monitors1} = maps:take(Pid, Monitors),
            true = erlang:demonitor(Ref, [flush]),
            State#state{monitors = Monitors1}
    end.

%% What the owner never received, closed here. `m:dbus_fd' is a NIF because
%% OTP has no `close(2)': `socket:close/1' closes a socket, and what D-Bus
%% carries is usually a file, a pipe or a `memfd'.
discard_fds([], _Reason) ->
    ok;
discard_fds(Fds, Reason) ->
    ?LOG_WARNING("Discarding ~b unclaimed file descriptor(s): ~p", [length(Fds), Reason]),
    lists:foreach(fun close_fd/1, Fds).

close_fd(Fd) ->
    case dbus_fd:close(Fd) of
        ok ->
            ok;
        {error, Posix} ->
            ?LOG_WARNING("Failed to close file descriptor ~b: ~p", [Fd, Posix]),
            ok
    end.

incr_serial(#state{serial = Serial} = State) ->
    State#state{serial = next_serial(Serial)}.

next_serial(16#FFFFFFFF) -> 1;
next_serial(N) -> N + 1.

start_reader(Conn) ->
    Self = self(),
    spawn_link(fun() ->
        reader_loop(Conn, Self)
    end).

reader_loop(Conn, Parent) ->
    case dbus_transport:recv(Conn, infinity) of
        %% Bytes and descriptors both go on untouched: taking the descriptors
        %% a message declares off the front of the queue needs the framing,
        %% and the framing is the connection's.
        {ok, Data, Fds} ->
            Parent ! {data, Data, Fds, self()},
            reader_loop(Conn, Parent);
        {error, Reason} ->
            %% Handle error
            exit({recv_error, Reason})
    end.

%%%
%%% Tests
%%%
-ifdef(TEST).

-doc false.
-spec exporter_of(Path :: binary(), [{export_kind(), Path :: binary(), Owner}]) ->
    {ok, Owner} | error.
exporter_of(Path, Exports) ->
    find_exporter(Path, export_table(Exports)).

-doc false.
-spec exported_below(Path :: binary(), [{export_kind(), Path :: binary(), Owner :: term()}]) ->
    [binary()].
exported_below(Path, Exports) ->
    children_of(Path, export_table(Exports)).

export_table(Exports) ->
    #{{Kind, Exported} => Owner || {Kind, Exported, Owner} <- Exports}.

%%% What these pin, which is the framing contract rather than the socket:
%%%
%%%   * a `recv' is not a message in either direction -- bytes accumulate in
%%%     `#state.acc' and descriptors in `#state.fds', and a message is framed
%%%     when both are complete;
%%%   * the queue is in arrival order and a message takes what it declares off
%%%     the front, so several messages in one `recv' each get their own;
%%%   * every path where nobody takes delivery closes the descriptors.

framing_test_() ->
    [
        fun descriptors_reach_the_owner/0,
        fun bytes_split_across_two_recvs/0,
        fun bytes_are_left_alone_until_the_message_is_whole/0,
        fun size_that_is_needed/0,
        {timeout, 60, fun message_cut_anywhere/0},
        fun message_too_long_is_not_awaited/0,
        fun descriptors_still_in_flight/0,
        fun two_messages_one_recv/0,
        fun unclaimed_descriptors_stay_queued/0,
        fun short_struct_is_not_awaited/0,
        fun short_body_stops_the_connection/0,
        fun valid_messages_come_before_the_error/0,
        fun invalid_message_is_not_kept/0,
        fun call_without_a_valid_path_is_not_routed/0,
        fun unknown_type_is_ignored/0,
        fun unknown_type_closes_its_descriptors/0,
        fun late_reply_is_dropped/0,
        fun reply_to_a_caller_that_ended_closes_its_descriptors/0,
        fun reply_to_a_caller_that_ended_is_not_published/0,
        fun reply_to_a_caller_of_another_node/0,
        fun reply_to_no_call_is_dropped/0,
        fun monitor_publishes_a_reply_to_no_call/0,
        fun each_subscriber_has_its_own_descriptors/0,
        fun descriptors_are_copied_together_or_not_at_all/0,
        fun signal_without_a_subscriber_closes_its_descriptors/0,
        fun only_the_caller_gives_up_a_call/0,
        fun unnegotiated_descriptors_stop_the_connection/0,
        fun unmarshal_failure_closes_the_queue/0,
        fun terminate_closes_the_queue/0
    ].

%% A message whose body is a single `h' pointing at the first descriptor. Its
%% `UNIX_FDS' field is synthesised from `fds' while marshalling.
%%
%% A signal, because framing is what these tests are about and a signal is
%% what reaches a subscriber whatever it says. A method call is routed by its
%% path, and has tests of its own further down.
%%
%% The sender's numbers are only counted: what a test sends through
%% `handle_info/2' are those of `with_fds/2'. The connection closes the descriptors
%% of a message that nobody gets, and a number made up may be one of the VM's.
fd_message(Fds) ->
    #dbus_message{
        header = #dbus_header{
            type = ?TYPE_SIGNAL,
            serial = 1,
            fields = [
                {?FIELD_PATH, #dbus_variant{type = object_path, value = <<"/a">>}},
                {?FIELD_INTERFACE, #dbus_variant{type = string, value = <<"a.b">>}},
                {?FIELD_MEMBER, #dbus_variant{type = string, value = <<"C">>}}
            ]
        },
        body_sig = [unix_fd],
        body = [0],
        fds = Fds
    }.

%% The owner and the reader are both the test process: what the connection
%% sends its subscribers lands in the test's own mailbox.
negotiated_state() ->
    subscribed(self(), #state{reader = self(), agree_unix_fd = true}).

subscribed(Pid, State) ->
    {noreply, State1} = handle_cast({subscribe, Pid}, State),
    State1.

data(Data, Fds) ->
    {data, Data, Fds, self()}.

descriptors_reach_the_owner() ->
    with_fds(2, fun(Fds) ->
        {noreply, State} = handle_info(data(signal_bytes(), Fds), negotiated_state()),
        ?assertMatch([#dbus_message{fds = Fds}], delivered()),
        ?assertEqual({<<>>, []}, {State#state.acc, State#state.fds}),
        close_open(Fds)
    end).

%% The descriptors are attached to the segment they arrived on, which is not
%% the segment the message ends on.
bytes_split_across_two_recvs() ->
    Bin = dbus_marshaller:marshal_message(fd_message([3])),
    <<Head:16/binary, Tail/binary>> = Bin,
    with_fds(1, fun(Fds) ->
        {noreply, State1} = handle_info(data(Head, Fds), negotiated_state()),
        ?assertEqual([], delivered()),
        ?assertEqual({Head, Fds}, {State1#state.acc, State1#state.fds}),
        {noreply, State2} = handle_info(data(Tail, []), State1),
        ?assertMatch([#dbus_message{fds = Fds}], delivered()),
        ?assertEqual({<<>>, []}, {State2#state.acc, State2#state.fds}),
        close_open(Fds)
    end).

%% What was quadratic is to look at the bytes at each `recv', which a result does not show.
%% These are no message, so that to look at them is an error: there is none before the last
%% byte that is needed.
bytes_are_left_alone_until_the_message_is_whole() ->
    Started = (negotiated_state())#state{acc = <<0:(16 * 8)>>, needed = 100},
    {noreply, State} = handle_info(data(<<0:(83 * 8)>>, []), Started),
    ?assertEqual({99, 100}, {byte_size(State#state.acc), State#state.needed}),
    ?assertMatch({stop, {unmarshal_error, bad_header}, _}, handle_info(data(<<0>>, []), State)).

%% What is needed is the size of the message once 16 bytes say it, and these 16 bytes before
%% and after it.
size_that_is_needed() ->
    Bin = dbus_marshaller:marshal_message(fd_message([])),
    <<Fixed:16/binary, Rest/binary>> = Bin,
    Started = negotiated_state(),
    {noreply, State1} = handle_info(data(Fixed, []), Started),
    {noreply, State2} = handle_info(data(Rest, []), State1),
    ?assertEqual(
        [16, byte_size(Bin), 16], [State#state.needed || State <- [Started, State1, State2]]
    ),
    ?assertMatch([#dbus_message{}], delivered()).

%% In two pieces and in three, one after the other on the same connection: what is left of
%% a message must not change how the next one is read. The descriptors come with the first
%% byte, as `dbus_transport' sends them.
message_cut_anywhere() ->
    Bin = signal_bytes(),
    Size = byte_size(Bin),
    Cuts = [{I, J} || I <- lists:seq(1, Size - 1), J <- lists:seq(I, Size - 1)],
    with_fds(2, fun(Fds) ->
        Last = lists:foldl(
            fun({I, J}, State) ->
                {noreply, State1} = handle_info(data(binary:part(Bin, 0, I), Fds), State),
                {noreply, State2} = handle_info(data(binary:part(Bin, I, J - I), []), State1),
                ?assertEqual([], delivered()),
                {noreply, State3} = handle_info(data(binary:part(Bin, J, Size - J), []), State2),
                ?assertMatch([#dbus_message{fds = Fds}], delivered()),
                State3
            end,
            negotiated_state(),
            Cuts
        ),
        ?assertEqual({<<>>, []}, {Last#state.acc, Last#state.fds}),
        close_open(Fds)
    end).

%% The limit is seen in the 16 bytes that say the size, and not once that many have come.
message_too_long_is_not_awaited() ->
    Header = <<$l, ?TYPE_SIGNAL, 0, 1, 16#7FFFFFF:32/little, 1:32/little, 8:32/little>>,
    <<Head:15/binary, Last/binary>> = Header,
    {noreply, State} = handle_info(data(Head, []), negotiated_state()),
    ?assertMatch(
        {stop, {unmarshal_error, {message_too_long, _}}, _}, handle_info(data(Last, []), State)
    ).

%% All the bytes and not all the descriptors: `unmarshal_data/2' answers
%% `more' and the message waits, rather than being framed with a short list.
descriptors_still_in_flight() ->
    Bin = signal_bytes(),
    with_fds(2, fun([First, Second] = Fds) ->
        {noreply, State1} = handle_info(data(Bin, [First]), negotiated_state()),
        ?assertEqual([], delivered()),
        ?assertEqual({Bin, [First]}, {State1#state.acc, State1#state.fds}),
        {noreply, State2} = handle_info(data(<<>>, [Second]), State1),
        ?assertMatch([#dbus_message{fds = Fds}], delivered()),
        ?assertEqual({<<>>, []}, {State2#state.acc, State2#state.fds}),
        close_open(Fds)
    end).

%% Two messages in one `sendmsg': the descriptors belong to the one that
%% declares them, whatever order the peer packed them in.
two_messages_one_recv() ->
    First = dbus_marshaller:marshal_message(fd_message([])),
    Second = signal_bytes(),
    with_fds(2, fun(Fds) ->
        Recv = data(<<First/binary, Second/binary>>, Fds),
        {noreply, State} = handle_info(Recv, negotiated_state()),
        ?assertMatch([#dbus_message{fds = []}, #dbus_message{fds = Fds}], delivered()),
        ?assertEqual({<<>>, []}, {State#state.acc, State#state.fds}),
        close_open(Fds)
    end).

%% A leftover descriptor is a peer's, not a bug here: it belongs to a message
%% whose bytes have not all arrived.
unclaimed_descriptors_stay_queued() ->
    Bin = dbus_marshaller:marshal_message(fd_message([3])),
    with_fds(2, fun([First, Second] = Fds) ->
        {noreply, State} = handle_info(data(Bin, Fds), negotiated_state()),
        ?assertMatch([#dbus_message{fds = [First]}], delivered()),
        ?assertEqual([Second], State#state.fds),
        close_open(Fds)
    end).

%% A struct of one byte ends the body. It was taken for one cut short, and the
%% connection waited for bytes that nobody was to send, with every later
%% message behind it.
short_struct_is_not_awaited() ->
    Signal = fun(Types, Values) ->
        dbus_marshaller:marshal_message((fd_message([]))#dbus_message{
            body_sig = Types, body = Values
        })
    end,
    {noreply, State1} = handle_info(
        data(Signal([{struct, [byte]}], [{7}]), []), negotiated_state()
    ),
    ?assertMatch([#dbus_message{body = {7}}], delivered()),
    {noreply, State2} = handle_info(data(Signal([string], [<<"after">>]), []), State1),
    ?assertMatch([#dbus_message{body = <<"after">>}], delivered()),
    ?assertEqual(<<>>, State2#state.acc).

%% The other way to wait for nothing: two bytes of body for a `UINT32'. They are
%% those of a `UINT16', whose signature is as long.
short_body_stops_the_connection() ->
    Valid = dbus_marshaller:marshal_message((fd_message([]))#dbus_message{
        body_sig = [uint16], body = [513]
    }),
    SigField = fun(Code) -> <<?FIELD_SIGNATURE, 1, "g", 0, 1, Code, 0>> end,
    Bin = binary:replace(Valid, SigField($q), SigField($u)),
    ?assertNotEqual(Valid, Bin),
    ?assertMatch(
        {stop, {unmarshal_error, body_parse_error}, _},
        handle_info(data(Bin, []), negotiated_state())
    ),
    ?assertEqual([], delivered()).

%% A signal with a descriptor, a message that is not valid, and one more that nobody reads.
%% The first has its own descriptor, and the connection closes the others.
valid_messages_come_before_the_error() ->
    Valid = dbus_marshaller:marshal_message(fd_message([3])),
    Bin = <<Valid/binary, (invalid_bytes())/binary, Valid/binary>>,
    with_fds(3, fun([First | Others] = Fds) ->
        {stop, Reason, State} = handle_info(data(Bin, Fds), negotiated_state()),
        ?assertEqual({unmarshal_error, {bad_header_field, ?FIELD_MEMBER}}, Reason),
        ?assertMatch([#dbus_message{fds = [First]}], delivered()),
        ?assertEqual([], State#state.fds),
        assert_closed(Others),
        close_open([First])
    end).

%% The second half of a message that the first did not condemn. What came of it is not in
%% the state: that is logged when the connection stops, and may be 128 MiB.
invalid_message_is_not_kept() ->
    Bin = invalid_bytes(),
    Cut = byte_size(Bin) - 1,
    <<Head:Cut/binary, Tail/binary>> = Bin,
    {noreply, State1} = handle_info(data(Head, []), negotiated_state()),
    ?assertEqual(Head, State1#state.acc),
    {stop, {unmarshal_error, _}, State2} = handle_info(data(Tail, []), State1),
    ?assertEqual(<<>>, State2#state.acc),
    ?assertEqual([], delivered()).

%% Routing reads the path of a call and takes it for a valid one, so such a call must not
%% get that far: it ends the connection, as any message that is not valid. This process
%% serves every path, and is given nothing.
call_without_a_valid_path_is_not_routed() ->
    Path = <<"/org/example/Object">>,
    Call = dbus_message:set_serial(1, dbus_method_call:build(<<"Frob">>, Path, [], [])),
    Valid = dbus_marshaller:marshal_message(Call),
    {reply, ok, State} = handle_call({export, subtree, <<"/">>, self()}, from, negotiated_state()),
    %% As long as the path, so that no length has to change.
    NoElement = <<"/org/example//bject">>,
    NoSlash = <<"org/example/Objects">>,
    Refused = fun({Sent, Received, Reason}) ->
        Bin = binary:replace(Valid, Sent, Received),
        ?assertNotEqual(Valid, Bin),
        {stop, Stopped, _} = handle_info(data(Bin, []), State),
        ?assertEqual({unmarshal_error, Reason}, Stopped),
        ?assertEqual([], delivered())
    end,
    lists:foreach(Refused, [
        %% The field has a code that nobody knows, which is ignored: there is no `PATH'.
        {<<?FIELD_PATH, 1, "o", 0>>, <<200, 1, "o", 0>>, {missing_header_field, ?FIELD_PATH}},
        {Path, NoElement, {unmarshaling, object_path, NoElement}},
        {Path, NoSlash, {unmarshaling, object_path, NoSlash}},
        %% A string, where the field is an object path.
        {<<?FIELD_PATH, 1, "o", 0>>, <<?FIELD_PATH, 1, "s", 0>>, {bad_header_field, ?FIELD_PATH}}
    ]),
    %% The call itself is this process's.
    {noreply, _} = handle_info(data(Valid, []), State),
    ?assertMatch([#dbus_message{}], delivered()).

%% A signal whose member, `C', is a digit.
invalid_bytes() ->
    Valid = dbus_marshaller:marshal_message(fd_message([])),
    binary:replace(Valid, <<1:32/little, "C", 0>>, <<1:32/little, "1", 0>>).

of_type(Type, #dbus_message{header = Header} = Message) ->
    dbus_marshaller:marshal_message(Message#dbus_message{header = Header#dbus_header{type = Type}}).

%% The first type the specification does not define and the last a byte can hold,
%% around a signal and in the same read.
unknown_type_is_ignored() ->
    Signal = fd_message([]),
    Bin = iolist_to_binary([
        of_type(5, Signal#dbus_message{body_sig = [string], body = [<<"unknown">>]}),
        of_type(?TYPE_SIGNAL, Signal#dbus_message{body_sig = [string], body = [<<"known">>]}),
        of_type(255, Signal#dbus_message{body_sig = [string], body = [<<"unknown">>]})
    ]),
    {noreply, State1} = handle_info(data(Bin, []), negotiated_state()),
    ?assertMatch([#dbus_message{body = <<"known">>}], delivered()),
    ?assertEqual(<<>>, State1#state.acc),
    {noreply, _State2} = handle_info(data(of_type(?TYPE_SIGNAL, Signal), []), State1),
    ?assertMatch([#dbus_message{}], delivered()).

unknown_type_closes_its_descriptors() ->
    with_fds(3, fun unknown_type_closes_its_descriptors/1).

%% The third descriptor is the next message's, whose bytes are not all here.
unknown_type_closes_its_descriptors([First, Second, Third]) ->
    Unknown = of_type(5, fd_message([3, 4])),
    <<Head:16/binary, Tail/binary>> = of_type(?TYPE_SIGNAL, fd_message([3])),
    {noreply, State1} = handle_info(
        data(<<Unknown/binary, Head/binary>>, [First, Second, Third]), negotiated_state()
    ),
    assert_closed([First, Second]),
    ?assertEqual([], delivered()),
    ?assertEqual([Third], State1#state.fds),
    {noreply, State2} = handle_info(data(Tail, []), State1),
    ?assertMatch([#dbus_message{fds = [Third]}], delivered()),
    ?assertEqual([], State2#state.fds),
    ?assertEqual(ok, dbus_fd:close(Third)).

%% The caller and the subscriber are both the test, so the mailbox says that the
%% late reply went to neither. The reply behind it, in the same read, says that
%% the connection goes on.
late_reply_is_dropped() ->
    with_fds(2, fun late_reply_is_dropped/1).

late_reply_is_dropped([First, Second]) ->
    State = awaiting([7, 8], self()),
    ?assertEqual({reply, ok, State}, handle_call({abandon, 7}, {self(), tag}, State)),
    Late = return_message(7, [unix_fd], [0], [3]),
    Awaited = return_message(8, [unix_fd], [0], [3]),
    {noreply, State1} = handle_info(
        data(<<Late/binary, Awaited/binary>>, [First, Second]), State
    ),
    assert_closed([First]),
    ?assertMatch([#dbus_message{fds = [Second]}], delivered()),
    %% The serial is not kept once its reply has come.
    ?assertEqual([], ets:tab2list(State1#state.callers)),
    ?assertEqual(ok, dbus_fd:close(Second)).

%% As above, for a caller that could not say that it gives up.
reply_to_a_caller_that_ended_closes_its_descriptors() ->
    with_fds(2, fun([First, Second]) ->
        State = awaiting([7], ended()),
        true = ets:insert(State#state.callers, {8, {self(), tag}, any}),
        Lost = return_message(7, [unix_fd], [0], [3]),
        Awaited = return_message(8, [unix_fd], [0], [3]),
        {noreply, State1} = handle_info(
            data(<<Lost/binary, Awaited/binary>>, [First, Second]), State
        ),
        assert_closed([First]),
        ?assertMatch([#dbus_message{fds = [Second]}], delivered()),
        ?assertEqual([], ets:tab2list(State1#state.callers)),
        ?assertEqual(ok, dbus_fd:close(Second))
    end).

%% The test is a subscriber, and gets the reply to no call but its own.
reply_to_a_caller_that_ended_is_not_published() ->
    State = awaiting([7], ended()),
    {noreply, State1} = handle_info(data(return_message(7, [byte], [1], []), []), State),
    ?assertEqual([], delivered()),
    ?assertEqual(State, State1),
    ?assertEqual([], ets:tab2list(State1#state.callers)).

%% Whether it is alive cannot be told from here: the connection must not stop for
%% having asked. Its name is that of a node which does not exist, in the external
%% format (NEW_PID_EXT), since a pid of another node has no other notation.
reply_to_a_caller_of_another_node() ->
    with_fds(1, fun([Fd]) ->
        Node = <<"nobody@nowhere.invalid">>,
        Remote = binary_to_term(
            <<131, 88, 119, (byte_size(Node)), Node/binary, 1:32, 0:32, 1:32>>
        ),
        State = awaiting([7], Remote),
        Reply = return_message(7, [unix_fd], [0], [3]),
        ?assertMatch({noreply, _}, handle_info(data(Reply, [Fd]), State)),
        ?assertEqual([], delivered()),
        ok = dbus_fd:close(Fd)
    end).

%% Its serial is the one that its sender chose. The test is a subscriber: given it, it
%% could take it for the reply to the call of its own that has this serial. The reply it
%% waits for comes behind, and is the only one that it gets.
reply_to_no_call_is_dropped() ->
    with_fds(2, fun([First, Second]) ->
        State = awaiting([8], self()),
        Stray = return_message(4242, [unix_fd], [0], [3]),
        Awaited = return_message(8, [unix_fd], [0], [3]),
        {noreply, _} = handle_info(
            data(<<Stray/binary, Awaited/binary>>, [First, Second]), State
        ),
        assert_closed([First]),
        ?assertMatch([#dbus_message{fds = [Second]}], delivered()),
        ?assertEqual(ok, dbus_fd:close(Second))
    end).

-define(OBJECT, <<"/org/example/Object">>).

%% The call is sent, so that what the reply is compared with is what was read in it. One
%% that is refused leaves the call waiting: the bus, which may always answer, comes next.
reply_is_from_the_one_that_was_called_test_() ->
    Bus = <<"org.freedesktop.DBus">>,
    Name = <<"org.example.Name">>,
    Case = fun({Destination, Sender, Taken}) ->
        {lists:flatten(io_lib:format("to ~p, from ~p", [Destination, Sender])), fun() ->
            with_peer(fun(Transport, _Peer) ->
                State = (awaiting([], self()))#state{transport = Transport, serial = 7},
                Call = call(?OBJECT, [{destination, Destination} || Destination =/= none]),
                {reply, {ok, 7}, State1} = handle_call(
                    {send, method_call, Call}, {self(), tag}, State
                ),
                {noreply, State2} = handle_info(
                    data(return_from(Sender, 7, <<"first">>), []), State1
                ),
                {noreply, _} = handle_info(data(return_from(Bus, 7, <<"second">>), []), State2),
                First = #{true => <<"first">>, false => <<"second">>},
                ?assertEqual([maps:get(Taken, First)], [B || #dbus_message{body = B} <- delivered()])
            end)
        end}
    end,
    lists:map(Case, [
        {<<":1.5">>, <<":1.5">>, true},
        {<<":1.5">>, <<":1.6">>, false},
        {<<":1.5">>, <<":1.55">>, false},
        {<<":1.5">>, Bus, true},
        {<<":1.5">>, none, true},
        {Bus, Bus, true},
        {Bus, <<":1.6">>, false},
        {Bus, none, true},
        {Name, <<":1.6">>, true},
        {none, <<":1.6">>, true},
        {none, none, true}
    ]).

%% What `dbus_rpc' gave up is still to be answered by the one that was called. The reply
%% of another is not taken for the late one, which is told apart by its log, and on a
%% connection that watches a bus by not being published.
abandoned_call_keeps_the_one_it_was_made_to_test() ->
    State = (awaiting([], self()))#state{monitor = true},
    true = ets:insert(State#state.callers, {7, {self(), tag}, <<":1.5">>}),
    {reply, ok, _} = handle_call({abandon, 7}, {self(), tag}, State),
    {noreply, State1} = handle_info(data(return_from(<<":1.6">>, 7, <<"another">>), []), State),
    {noreply, _} = handle_info(data(return_from(<<":1.5">>, 7, <<"late">>), []), State1),
    ?assertEqual([<<"another">>], [B || #dbus_message{body = B} <- delivered()]),
    ?assertEqual([], ets:tab2list(State#state.callers)).

return_from(Sender, ReplySerial, Body) ->
    Fields = [{?FIELD_REPLY_SERIAL, #dbus_variant{type = uint32, value = ReplySerial}}],
    From = [{?FIELD_SENDER, #dbus_variant{type = string, value = Sender}} || Sender =/= none],
    dbus_marshaller:marshal_message(#dbus_message{
        header = #dbus_header{type = ?TYPE_METHOD_RETURN, serial = 1, fields = From ++ Fields},
        body_sig = [string],
        body = [Body]
    }).

%% The replies to the calls of the others are what a monitor is for.
monitor_publishes_a_reply_to_no_call() ->
    with_fds(1, fun(Fds) ->
        State = (awaiting([], self()))#state{monitor = true},
        {noreply, _} = handle_info(data(return_message(4242, [unix_fd], [0], [3]), Fds), State),
        ?assertMatch([#dbus_message{fds = Fds}], delivered()),
        close_open(Fds)
    end).

ended() ->
    {Pid, Monitor} = spawn_monitor(fun() -> ok end),
    receive
        {'DOWN', Monitor, process, Pid, _} -> Pid
    after 1000 -> error(timeout)
    end.

%% Each closes what it got, and neither finds it closed by the other.
each_subscriber_has_its_own_descriptors() ->
    with_fds(2, fun(Fds) ->
        Test = self(),
        Other = spawn_link(fun() ->
            receive
                {dbus, _, _, _, Message} -> Test ! {other, Message#dbus_message.fds}
            after 1000 -> ok
            end
        end),
        State = subscribed(Other, negotiated_state()),
        {noreply, _} = handle_info(data(signal_bytes(), Fds), State),
        Theirs =
            receive
                {other, Received} -> Received
            after 1000 -> error(not_delivered)
            end,
        [#dbus_message{fds = Ours}] = delivered(),
        ?assertEqual({2, 2}, {length(Ours), length(Theirs)}),
        ?assertEqual([ok, ok, ok, ok], [dbus_fd:close(Fd) || Fd <- Ours ++ Theirs])
    end).

%% The second one is not a descriptor, and cannot be copied. The copy of the first
%% has the lowest free number, which is free again afterwards.
descriptors_are_copied_together_or_not_at_all() ->
    with_fds(1, fun([Fd]) ->
        Free = dup(Fd),
        ok = dbus_fd:close(Free),
        ?assertMatch(#dbus_message{fds = []}, copy_fds(fd_message([Fd, 16#7FFFFFFE]))),
        assert_closed([Free]),
        ok = dbus_fd:close(Fd)
    end).

signal_without_a_subscriber_closes_its_descriptors() ->
    with_fds(2, fun(Fds) ->
        State = #state{reader = self(), agree_unix_fd = true},
        {noreply, _} = handle_info(data(signal_bytes(), Fds), State),
        assert_closed(Fds)
    end).

signal_bytes() ->
    dbus_marshaller:marshal_message(fd_message([3, 4])).

%% Given up by another process, never sent, or answered already: nothing to do.
only_the_caller_gives_up_a_call() ->
    Other = spawn_idle(),
    State = awaiting([7], self()),
    ?assertEqual({reply, ok, State}, handle_call({abandon, 7}, {Other, tag}, State)),
    ?assertEqual({reply, ok, State}, handle_call({abandon, 9}, {self(), tag}, State)),
    {noreply, State1} = handle_info(data(return_message(7, [byte], [1], []), []), State),
    ?assertMatch([#dbus_message{body = 1}], delivered()),
    ?assertEqual({reply, ok, State1}, handle_call({abandon, 7}, {self(), tag}, State1)),
    ?assertEqual([], ets:tab2list(State1#state.callers)),
    Other ! stop.

%% A connection on which `Pid' made the calls of these serials.
awaiting(Serials, Pid) ->
    Callers = ets:new(?MODULE, [set, private]),
    true = ets:insert(Callers, [{Serial, {Pid, tag}, any} || Serial <- Serials]),
    (negotiated_state())#state{callers = Callers}.

return_message(ReplySerial, Signature, Body, Fds) ->
    dbus_marshaller:marshal_message(#dbus_message{
        header = #dbus_header{
            type = ?TYPE_METHOD_RETURN,
            serial = 1,
            fields = [{?FIELD_REPLY_SERIAL, #dbus_variant{type = uint32, value = ReplySerial}}]
        },
        body_sig = Signature,
        body = Body,
        fds = Fds
    }).

unnegotiated_descriptors_stop_the_connection() ->
    with_fds(2, fun unnegotiated_descriptors_stop_the_connection/1).

unnegotiated_descriptors_stop_the_connection(Fds) ->
    State = (negotiated_state())#state{agree_unix_fd = false},
    ?assertMatch(
        {stop, {unexpected_fds, 2}, _},
        handle_info(data(<<"anything">>, Fds), State)
    ),
    assert_closed(Fds).

%% Nothing was framed, so no message claimed a descriptor and the whole queue
%% is undeliverable.
unmarshal_failure_closes_the_queue() ->
    with_fds(1, fun unmarshal_failure_closes_the_queue/1).

unmarshal_failure_closes_the_queue(Fds) ->
    %% Sixteen bytes so the header is read rather than awaited, and a protocol
    %% version no header has.
    Bin = <<$l, ?TYPE_METHOD_CALL, 0, 99, 0:32, 1:32, 0:32>>,
    {stop, {unmarshal_error, bad_header}, State} = handle_info(
        data(Bin, Fds), negotiated_state()
    ),
    ?assertEqual([], State#state.fds),
    assert_closed(Fds).

terminate_closes_the_queue() ->
    with_fds(2, fun terminate_closes_the_queue/1).

terminate_closes_the_queue(Fds) ->
    ?assertEqual(ok, terminate(normal, (negotiated_state())#state{fds = Fds})),
    assert_closed(Fds).

%% Refused before the transport is reached -- which `transport = undefined'
%% is what asserts: a send that got as far as `dbus_transport:send/3' would
%% fail on the record.
sending_descriptors_unnegotiated_test() ->
    State = #state{agree_unix_fd = false, serial = 1},
    with_fds(1, fun(Fds) ->
        ?assertEqual(
            {reply, {error, unix_fd_not_negotiated}, State},
            handle_call({send, signal, fd_message(Fds)}, {self(), tag}, State)
        ),
        close_open(Fds)
    end).

%% More than a message may carry, on a connection that takes descriptors. The marshaller
%% refuses them, and nothing after it has to: the transport, which `transport = undefined'
%% says is not reached, sends what it is given.
sending_more_descriptors_than_a_message_carries_test() ->
    State = #state{agree_unix_fd = true, serial = 1},
    with_fds(?MAX_UNIX_FDS + 1, fun(Fds) ->
        ?assertEqual(
            {reply, {error, {marshal, {too_many_fds, ?MAX_UNIX_FDS + 1}}}, State},
            handle_call({send, signal, fd_message(Fds)}, {self(), tag}, State)
        ),
        close_open(Fds)
    end).

%% What does not marshal is refused as above: before the transport, which
%% `transport = undefined' asserts, and with the state as it was, serial included, which
%% the equality on `State' asserts. The reasons are the marshaller's, and its own tests
%% hold them. What is the connection's is that each comes back to the caller, wherever it
%% was raised: the marshaller has a `try' of its own around the body, which names the
%% signature, and checks the header fields and the signature outside of it.
sending_what_does_not_marshal_test_() ->
    State = #state{serial = 1},
    Call = call(?OBJECT, []),
    Field = {?FIELD_REPLY_SERIAL, #dbus_variant{type = uint32, value = <<"not a serial">>}},
    [
        {Title,
            ?_assertEqual(
                {reply, {error, {marshal, Reason}}, State},
                handle_call({send, Type, Message}, {self(), tag}, State)
            )}
     || {Title, Type, Message, Reason} <- [
            %% Raised inside of that `try'.
            {"a body off its signature", method_call,
                Call#dbus_message{body_sig = [uint32], body = [<<"not a number">>]},
                {invalid_parameters, [uint32]}},
            %% Inside too. It is refused, and not sent as the number its low bits make.
            {"an integer out of the range of its type", method_call,
                Call#dbus_message{body_sig = [byte], body = [-1]}, {invalid_parameters, [byte]}},
            %% Outside: the type that the caller states for the body is written after the
            %% body.
            {"a signature that is not valid", signal,
                dbus_signal:build(
                    ?OBJECT, <<"org.example.Iface">>, <<"S">>, {[{dict, variant, string}], [#{}]}
                ),
                {bad_signature, {bad_dict_key, variant}}},
            %% Outside, and before the body. There is none here, so that the field is the
            %% only thing that can fail.
            {"a header field of the wrong type", method_return,
                #dbus_message{
                    header = #dbus_header{type = ?TYPE_METHOD_RETURN, fields = [Field]}
                },
                {bad_header_field, ?FIELD_REPLY_SERIAL}}
        ]
    ].

%% A bus closes the connection of whoever sends it a signature that is not
%% valid, and takes the names it owns. So the two values that have none are
%% refused, and what the peer reads first is the message sent after them.
sending_a_variant_of_no_valid_type_test() ->
    with_peer(fun(Transport, Peer) ->
        State = #state{transport = Transport, serial = 1},
        Send = fun(Types, Args) ->
            Signal = dbus_signal:build(?OBJECT, <<"org.example.Iface">>, <<"S">>, {Types, Args}),
            handle_call({send, signal, Signal}, {self(), tag}, State)
        end,
        [
            ?assertEqual(
                {reply, {error, {marshal, {invalid_parameters, [variant]}}}, State},
                Send([variant], [Value])
            )
         || Value <- [#{a => 1}, {}]
        ],
        ?assertMatch({reply, {ok, 1}, #state{serial = 2}}, Send([string], [<<"next">>])),
        {ok, Data} = socket:recv(Peer, 0, 1000),
        ?assertMatch(
            {ok, [#dbus_message{body = <<"next">>}], <<>>}, dbus_marshaller:unmarshal_data(Data)
        )
    end).

%%% What the tests below pin, which is who a method call belongs to:
%%%
%%%   * a call to `org.freedesktop.DBus.Peer' is the connection's, and for any
%%%     other `route/2' reads the path and the exports alone;
%%%   * a path has one process, and loses it when the process says so or
%%%     exits;
%%%   * a call goes to that process and is not published; one nobody serves
%%%     is not delivered to anybody, and its descriptors are closed.
%%%
%%% The connection's own replies need a transport to be seen, and are in
%%% `dbus_export_SUITE'.

route_test_() ->
    Call = received(call(?OBJECT, [{interface, <<"org.example.Iface">>}])),
    [
        ?_assertEqual({deliver, self()}, route(Call, #{{exact, ?OBJECT} => self()})),
        %% `INTERFACE' is optional in a method call, and no business of the
        %% connection's when it is there.
        ?_assertEqual(
            {deliver, self()}, route(received(call(?OBJECT, [])), #{{exact, ?OBJECT} => self()})
        ),
        %% A path is a name, not a prefix: this is not a subtree.
        ?_assertEqual(unknown_object, route(Call, #{{exact, <<"/org/example">>} => self()})),
        ?_assertEqual(
            unknown_object, route(Call, #{{exact, <<?OBJECT/binary, "/Child">>} => self()})
        ),
        ?_assertEqual(unknown_object, route(received(call(?OBJECT, [no_reply_expected])), #{}))
    ].

%% The owners are atoms, to be told apart: `route/2' does not look at them.
route_to_a_subtree_test_() ->
    Call = received(call(?OBJECT, [])),
    [
        %% A subtree contains its own path, and what is below it at any depth.
        ?_assertEqual({deliver, tree}, route(Call, #{{subtree, ?OBJECT} => tree})),
        ?_assertEqual({deliver, tree}, route(Call, #{{subtree, <<"/org/example">>} => tree})),
        ?_assertEqual({deliver, tree}, route(Call, #{{subtree, <<"/org">>} => tree})),
        ?_assertEqual({deliver, tree}, route(Call, #{{subtree, <<"/">>} => tree})),
        %% Whole elements: `/org/exam' is not above `/org/example'.
        ?_assertEqual(unknown_object, route(Call, #{{subtree, <<"/org/exam">>} => tree})),
        ?_assertEqual(
            unknown_object, route(Call, #{{subtree, <<?OBJECT/binary, "/Child">>} => tree})
        ),
        %% The exact export first, at the same path or inside the subtree.
        ?_assertEqual(
            {deliver, object},
            route(Call, #{{exact, ?OBJECT} => object, {subtree, ?OBJECT} => tree})
        ),
        ?_assertEqual(
            {deliver, object},
            route(Call, #{{exact, ?OBJECT} => object, {subtree, <<"/">>} => tree})
        ),
        %% Then the longest subtree.
        ?_assertEqual(
            {deliver, near},
            route(Call, #{
                {subtree, <<"/">>} => far,
                {subtree, <<"/org/example">>} => near,
                {subtree, <<"/org">>} => farther
            })
        ),
        %% An exact export above the path is no subtree, and hides none.
        ?_assertEqual(
            {deliver, tree},
            route(Call, #{{exact, <<"/org/example">>} => object, {subtree, <<"/org">>} => tree})
        )
    ].

%% The table of `docs/serving-objects.md', "What is exported below a path".
children_test_() ->
    State = #state{
        exports = #{
            {exact, <<"/org/example/a">>} => one,
            {exact, <<"/org/example/b/c">>} => other
        }
    },
    [
        {
            binary_to_list(Path),
            ?_assertEqual({reply, Names, State}, handle_call({children, Path}, from, State))
        }
     || {Path, Names} <- [
            {<<"/">>, [<<"org">>]},
            {<<"/org/example">>, [<<"a">>, <<"b">>]},
            {<<"/org/example/b">>, [<<"c">>]},
            {<<"/org/example/a">>, []},
            {<<"/org/ex">>, []},
            {<<"/nowhere">>, []}
        ]
    ].

children_of_both_kinds_test_() ->
    Both = #{{exact, <<"/a/b">>} => object, {subtree, <<"/a/b">>} => tree},
    [
        %% One path exported twice is one name.
        ?_assertEqual([<<"b">>], children_of(<<"/a">>, Both)),
        ?_assertEqual([<<"b">>], children_of(<<"/a">>, maps:with([{subtree, <<"/a/b">>}], Both))),
        %% What a subtree holds is its owner's to say.
        ?_assertEqual([], children_of(<<"/a/b">>, Both)),
        %% The root is not below itself.
        ?_assertEqual([<<"a">>], children_of(<<"/">>, Both#{{subtree, <<"/">>} => root}))
    ].

children_of_an_invalid_path_test_() ->
    Exports = #{{exact, <<"/a/b">>} => object},
    [
        ?_assertEqual([], children_of(Path, Exports))
     || Path <- [<<>>, <<"a">>, <<"/a/">>, <<"//">>, "/a", undefined]
    ].

%% `Peer' is the connection's whatever is exported, and it is the interface
%% that says so: the same member without one is the object's.
route_peer_test_() ->
    Ping = fun(Options) ->
        received(dbus_method_call:build(<<"Ping">>, ?OBJECT, [], Options))
    end,
    Peer = Ping([{interface, <<"org.freedesktop.DBus.Peer">>}]),
    [
        ?_assertEqual(peer, route(Peer, #{})),
        ?_assertEqual(peer, route(Peer, #{{exact, ?OBJECT} => object})),
        ?_assertEqual(peer, route(Peer, #{{subtree, <<"/">>} => tree})),
        ?_assertEqual({deliver, object}, route(Ping([]), #{{exact, ?OBJECT} => object})),
        ?_assertEqual(unknown_object, route(Ping([]), #{}))
    ].

export_test() ->
    Other = spawn_idle(),
    {reply, ok, State1} = handle_call({export, exact, ?OBJECT, self()}, from, #state{}),
    %% Asking twice is not a conflict, and not a second monitor.
    ?assertEqual({reply, ok, State1}, handle_call({export, exact, ?OBJECT, self()}, from, State1)),
    ?assertEqual(
        {reply, {error, {already_exported, self()}}, State1},
        handle_call({export, exact, ?OBJECT, Other}, from, State1)
    ),
    %% Only its holder gives a path up.
    ?assertEqual(
        {reply, {error, not_exported}, State1},
        handle_call({unexport, ?OBJECT, Other}, from, State1)
    ),
    {reply, ok, State2} = handle_call({unexport, ?OBJECT, self()}, from, State1),
    ?assertEqual({#{}, #{}}, {State2#state.exports, State2#state.monitors}),
    ?assertEqual(
        {reply, {error, not_exported}, State2},
        handle_call({unexport, ?OBJECT, self()}, from, State2)
    ),
    {reply, ok, _} = handle_call({export, exact, ?OBJECT, Other}, from, State2),
    exit(Other, kill).

%% An exact export and a subtree export of one path are two exports. Each has
%% one process, and `unexport/2' takes back what its caller holds of the path.
export_kinds_test() ->
    Other = spawn_idle(),
    {reply, ok, State1} = handle_call({export, exact, ?OBJECT, self()}, from, #state{}),
    {reply, ok, State2} = handle_call({export, subtree, ?OBJECT, Other}, from, State1),
    ?assertEqual(
        #{{exact, ?OBJECT} => self(), {subtree, ?OBJECT} => Other},
        State2#state.exports
    ),
    ?assertEqual(
        {reply, {error, {already_exported, Other}}, State2},
        handle_call({export, subtree, ?OBJECT, self()}, from, State2)
    ),
    {reply, ok, State3} = handle_call({unexport, ?OBJECT, self()}, from, State2),
    ?assertEqual(#{{subtree, ?OBJECT} => Other}, State3#state.exports),
    %% Both kinds, held by one process, go together.
    {reply, ok, State4} = handle_call({export, exact, ?OBJECT, Other}, from, State3),
    {reply, ok, State5} = handle_call({unexport, ?OBJECT, Other}, from, State4),
    ?assertEqual({#{}, #{}}, {State5#state.exports, State5#state.monitors}),
    exit(Other, kill).

export_options_test_() ->
    [
        ?_assertEqual(exact, export_kind([])),
        ?_assertEqual(subtree, export_kind([subtree])),
        ?_assertEqual(exact, export_kind([unknown_option]))
    ].

export_validates_the_path_test_() ->
    Valid = [<<"/">>, <<"/a">>, <<"/org/example/Object_1">>, <<"/_/0">>],
    Invalid = [
        <<>>,
        <<"a">>,
        <<"a/b">>,
        <<"/a/">>,
        <<"//">>,
        <<"/a//b">>,
        <<"/a.b">>,
        <<"/a-b">>,
        <<"/a b">>,
        <<"/é"/utf8>>,
        "/a",
        '/a'
    ],
    [
        ?_assertMatch({reply, ok, _}, handle_call({export, exact, Path, self()}, from, #state{}))
     || Path <- Valid
    ] ++
        [
            ?_assertEqual(
                {reply, {error, {invalid_path, Path}}, #state{}},
                handle_call({export, exact, Path, self()}, from, #state{})
            )
         || Path <- Invalid
        ].

%% The monitor is this process's, `handle_call/3' being called straight from
%% the test, so the `DOWN' lands here and is handed on as the connection
%% would receive it.
exporter_exit_removes_its_exports_test() ->
    Exporter = spawn_idle(),
    {reply, ok, State1} = handle_call({export, exact, <<"/a">>, Exporter}, from, #state{}),
    {reply, ok, State2} = handle_call({export, exact, <<"/b">>, Exporter}, from, State1),
    {reply, ok, State3} = handle_call({export, exact, <<"/c">>, self()}, from, State2),
    exit(Exporter, kill),
    Down =
        receive
            {'DOWN', _Ref, process, Exporter, killed} = Msg -> Msg
        after 1000 -> error(no_down)
        end,
    {noreply, State4} = handle_info(Down, State3),
    ?assertEqual(#{{exact, <<"/c">>} => self()}, State4#state.exports),
    ?assertEqual([self()], maps:keys(State4#state.monitors)),
    %% The path is free again.
    ?assertMatch({reply, ok, _}, handle_call({export, exact, <<"/a">>, self()}, from, State4)).

%% One monitor per process, kept for as long as it holds a path.
monitor_lasts_as_long_as_the_exports_test() ->
    {reply, ok, State1} = handle_call({export, exact, <<"/a">>, self()}, from, #state{}),
    {reply, ok, State2} = handle_call({export, exact, <<"/b">>, self()}, from, State1),
    ?assertEqual(State1#state.monitors, State2#state.monitors),
    {reply, ok, State3} = handle_call({unexport, <<"/a">>, self()}, from, State2),
    ?assertEqual(State1#state.monitors, State3#state.monitors),
    {reply, ok, State4} = handle_call({unexport, <<"/b">>, self()}, from, State3),
    ?assertEqual(#{}, State4#state.monitors).

%% Subscribing twice is one delivery, and one monitor.
subscribing_twice_test() ->
    State = negotiated_state(),
    ?assertEqual(State, subscribed(self(), State)),
    Bin = dbus_marshaller:marshal_message(fd_message([])),
    {noreply, _} = handle_info(data(Bin, []), State),
    ?assertMatch([_], delivered()).

%% A process may subscribe and export: when it exits it is forgotten as both,
%% and the other subscriber stays.
subscriber_exit_removes_it_test() ->
    Pid = spawn_idle(),
    {reply, ok, State1} = handle_call(
        {export, exact, ?OBJECT, Pid}, from, subscribed(Pid, negotiated_state())
    ),
    exit(Pid, kill),
    Down = fun() ->
        receive
            {'DOWN', _Ref, process, Pid, killed} = Msg -> Msg
        after 1000 -> error(no_down)
        end
    end,
    {noreply, State2} = handle_info(Down(), State1),
    {noreply, State3} = handle_info(Down(), State2),
    ?assertEqual([self()], maps:keys(State3#state.subscribers)),
    ?assertEqual({#{}, #{}}, {State3#state.exports, State3#state.monitors}).

%% These go through `handle_info/2', with the test as the subscriber that
%% must not get the call.
calls_test_() ->
    [
        fun call_reaches_its_exporter_alone/0,
        fun unserved_call_closes_its_descriptors/0,
        fun peer_call_closes_its_descriptors/0
    ].

%% The exporter is another process than the test, which is the subscriber:
%% the call arriving there and nothing arriving here is the whole claim.
call_reaches_its_exporter_alone() ->
    Test = self(),
    Exporter = spawn_link(fun() ->
        receive
            {dbus, _Conn, method_call, _Serial, _Call} = Delivery -> Test ! {exporter_got, Delivery}
        after 1000 -> ok
        end
    end),
    {reply, ok, State} = handle_call({export, exact, ?OBJECT, Exporter}, from, negotiated_state()),
    Call = dbus_message:set_serial(5, call(?OBJECT, [])),
    {noreply, State1} = handle_info(data(dbus_marshaller:marshal_message(Call), []), State),
    receive
        {exporter_got, {dbus, Conn, method_call, Serial, Delivered}} ->
            ?assertEqual({self(), 5}, {Conn, Serial}),
            ?assertEqual(?OBJECT, dbus_message:find_field(?FIELD_PATH, Delivered))
    after 1000 -> error(not_delivered)
    end,
    ?assertEqual([], delivered()),
    %% Nothing was sent for it: the reply is the exporter's.
    ?assertEqual(State#state.serial, State1#state.serial).

unserved_call_closes_its_descriptors() ->
    with_fds(2, fun(Fds) ->
        own_call_closes_its_descriptors([], negotiated_state(), Fds)
    end).

%% Even on a path that is exported: the process never gets the call, nor what
%% came with it.
peer_call_closes_its_descriptors() ->
    {reply, ok, State} = handle_call({export, exact, ?OBJECT, self()}, from, negotiated_state()),
    with_fds(2, fun(Fds) ->
        own_call_closes_its_descriptors([{interface, <<"org.freedesktop.DBus.Peer">>}], State, Fds)
    end).

%% Flagged `NO_REPLY_EXPECTED', so that nothing is sent and no transport is
%% needed: the descriptors are closed before the reply on the other branch too.
own_call_closes_its_descriptors(Options, State, Fds) ->
    Call = (call(?OBJECT, [no_reply_expected | Options]))#dbus_message{
        body_sig = [unix_fd],
        body = [0],
        fds = [3, 4]
    },
    Bin = dbus_marshaller:marshal_message(dbus_message:set_serial(5, Call)),
    {noreply, State1} = handle_info(data(Bin, Fds), State),
    ?assertEqual([], delivered()),
    ?assertEqual({<<>>, [], State#state.serial}, {
        State1#state.acc, State1#state.fds, State1#state.serial
    }),
    assert_closed(Fds).

%%% A connection that watches a bus. `dbus_monitor_SUITE' has a bus give it the calls
%%% of the others, and looks at what the caller gets. Here it is given the two calls
%%% that a connection answers by itself, neither flagged `NO_REPLY_EXPECTED'.

monitor_test_() ->
    [
        fun monitor_publishes_a_call_and_answers_none/0,
        fun monitor_exports_nothing/0
    ].

%% Each call goes to the subscriber, which is the test, with the descriptors it
%% carries: they are not the connection's to close. And nothing was written for
%% either: what the peer reads first is the signal sent after them.
monitor_publishes_a_call_and_answers_none() ->
    with_peer(fun(Transport, Peer) ->
        with_fds(2, fun(Fds) ->
            State = (negotiated_state())#state{transport = Transport, monitor = true},
            Unserved = (call(?OBJECT, []))#dbus_message{
                body_sig = [unix_fd],
                body = [0],
                fds = [3, 4]
            },
            Ping = dbus_method_call:build(<<"Ping">>, ?OBJECT, [], [
                {interface, <<"org.freedesktop.DBus.Peer">>}
            ]),
            Bin = <<
                (dbus_marshaller:marshal_message(dbus_message:set_serial(5, Unserved)))/binary,
                (dbus_marshaller:marshal_message(dbus_message:set_serial(6, Ping)))/binary
            >>,
            {noreply, State1} = handle_info(data(Bin, Fds), State),
            receive
                {dbus, _, method_call, 5, #dbus_message{fds = Given}} -> ?assertEqual(Fds, Given)
            after 0 -> error(first_call_not_published)
            end,
            close_open(Fds),
            receive
                {dbus, _, method_call, 6, Second} ->
                    ?assertEqual(<<"Ping">>, dbus_message:find_field(?FIELD_MEMBER, Second))
            after 0 -> error(second_call_not_published)
            end,
            Signal = dbus_signal:build(
                ?OBJECT, <<"org.example.Iface">>, <<"S">>, {[string], [<<"next">>]}
            ),
            ?assertMatch(
                {reply, {ok, 1}, #state{serial = 2}},
                handle_call({send, signal, Signal}, {self(), tag}, State1)
            ),
            {ok, Data} = socket:recv(Peer, 0, 1000),
            ?assertMatch(
                {ok, [#dbus_message{body = <<"next">>}], <<>>},
                dbus_marshaller:unmarshal_data(Data)
            )
        end)
    end).

%% Neither kind of export: one would be given no call.
monitor_exports_nothing() ->
    State = (negotiated_state())#state{monitor = true},
    [
        ?assertEqual(
            {reply, {error, monitor}, State},
            handle_call({export, Kind, ?OBJECT, self()}, from, State)
        )
     || Kind <- [exact, subtree]
    ].

%%% `reply/3' runs in the caller, before the connection is reached. What it
%%% decides there is pinned here with a connection that does not exist: an
%%% attempt to send would exit with `noproc', so a value coming back is the
%%% proof nothing was sent.

reply_test_() ->
    Call = received(call(?OBJECT, [])),
    Flagged = received(call(?OBJECT, [no_reply_expected])),
    Return = dbus_method_return:build(Call, [string], [<<"pong">>]),
    [
        %% Neither kind of reply goes to a call that asked for none.
        ?_assertEqual(ok, reply(no_such_connection, Flagged, Return)),
        ?_assertEqual(ok, reply(no_such_connection, Flagged, dbus_error:unknown_method(Flagged))),
        %% What is no reply is refused, whatever the call says.
        ?_assertEqual(
            {error, {not_a_reply, method_call}},
            reply(no_such_connection, Call, call(?OBJECT, []))
        ),
        ?_assertEqual(
            {error, {not_a_reply, signal}},
            reply(no_such_connection, Flagged, fd_message([]))
        ),
        %% And a reply to an ordinary call does go to the connection.
        ?_assertExit({noproc, _}, reply(no_such_connection, Call, Return))
    ].

%%%
%%% Helpers
%%%
call(Path, Options) ->
    dbus_method_call:build(<<"Frob">>, Path, [], Options).

%% A message as the connection frames it. The header fields of a decoded
%% message are bare values, where those of a built one are variants, and
%% `route/2' is given the first kind.
received(#dbus_message{header = #dbus_header{serial = 0}} = Message) ->
    received(dbus_message:set_serial(5, Message));
received(Message) ->
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(
        dbus_marshaller:marshal_message(Message)
    ),
    Decoded.

%% A process to export for, which does nothing with what it is sent, and
%% does not outlive the run if a test forgets it.
spawn_idle() ->
    spawn(fun() ->
        receive
            stop -> ok
        after 60000 -> ok
        end
    end).

delivered() ->
    receive
        {dbus, _Conn, _Type, _Serial, Msg} -> [Msg | delivered()]
    after 0 -> []
    end.

%% A transport, and the socket at its other end. The name is abstract, so that
%% no file is left behind.
with_peer(Fun) ->
    Name = iolist_to_binary(io_lib:format("dbus-connection-test-~s-~p", [os:getpid(), make_ref()])),
    {ok, Listener} = socket:open(local, stream, default),
    try
        ok = socket:bind(Listener, #{family => local, path => <<0, Name/binary>>}),
        ok = socket:listen(Listener),
        {ok, Transport} = dbus_transport:connect(#dbus_address{
            scheme = <<"unix">>, options = [{abstract, Name}]
        }),
        {ok, Peer} = socket:accept(Listener, 1000),
        with_peer(Fun, Transport, Peer)
    after
        _ = socket:close(Listener)
    end.

with_peer(Fun, Transport, Peer) ->
    try
        Fun(Transport, Peer)
    after
        _ = dbus_transport:close(Transport),
        _ = socket:close(Peer)
    end.

%% A socket is the one way to obtain a descriptor from Erlang; the copies
%% `dbus_fd:dup/1' makes are owned by the test and may be given to code that
%% closes them.
with_fds(N, Fun) ->
    {ok, Sock} = socket:open(inet, stream, tcp),
    try
        {ok, Fd} = socket:getopt(Sock, {otp, fd}),
        Fun([dup(Fd) || _ <- lists:seq(1, N)])
    after
        _ = socket:close(Sock)
    end.

dup(Fd) ->
    {ok, Copy} = dbus_fd:dup(Fd),
    Copy.

%% Closes the descriptors that the connection was to leave open.
close_open(Fds) ->
    [?assertEqual(ok, dbus_fd:close(Fd)) || Fd <- Fds].

%% Nothing here opens a descriptor between the close under test and this
%% check, so the number cannot have been handed out again in between.
assert_closed(Fds) ->
    [?assertEqual({error, ebadf}, dbus_fd:close(Fd)) || Fd <- Fds].

-endif.
