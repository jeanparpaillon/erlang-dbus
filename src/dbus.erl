-module(dbus).
-moduledoc """
This module holds the D-Bus proxy.

Connection to a D-Bus bus is the main application entry point for interacting with the bus.

`start_link/1,2` is a supervisor, to put in your own tree. The other functions find what it
started by the address it was given, or by the name, with the option `{name, Name}`.

An address is started once in a VM. So **an application that does not know what else runs in
its VM gives a name**, its own for one, and has a connection to itself whatever the others do:

```erlang
#{id => bus, type => supervisor, start => {dbus, start_link, [session, [{name, my_app}]]}}
```

```erlang
Conn = dbus:get_conn(my_app).
```
""".
-include("dbus.hrl").

-behaviour(supervisor).

-export([
    start_link/1,
    start_link/2,
    get_conn/1,
    get_proxy/1,
    watch/1,
    stop/1
]).

-export([init/1]).

-doc """
The bus to connect to: that of the session of the user, that of the system, or the address of any
other server, such as `<<"unix:path=/run/user/1000/bus">>`.

`session` and `system` are found where the specification says: in the environment variables
`DBUS_SESSION_BUS_ADDRESS` and `DBUS_SYSTEM_BUS_ADDRESS`, or at their usual place.
""".
-type address() ::
    system
    | session
    | binary().

-doc "What `start_link/1,2` started: the address, or the name if it was given one.".
-type instance() :: address() | atom().

-doc "An option of `start_link/2`, which explains each.".
-type option() ::
    {name, atom()}
    | {reconnect, boolean()}
    | dbus_connection:option().

-type child_id() ::
    dbus_connection
    | dbus_bus.

-doc "Connect to a bus, without options. See `start_link/2`.".
-spec start_link(address()) -> gen_server:start_ret().
start_link(Address) ->
    start_link(Address, []).

-doc """
Connect to a bus, and supervise the connection and its proxy.

The options:

- `{name, Name}`: an atom, which `get_conn/1`, `get_proxy/1` and `stop/1` then take in place of
  the address. Two names are two connections, to the same bus or not: each has its own unique
  name, bus names, exports and match rules, and ends without the other.
- `{reconnect, true}`: a connection that is lost is made again however long the bus takes to
  come back. `false` is the default: the supervisor starts it again at once, and stops if the
  bus is not there, which the supervisor above then has to deal with.
- those of `dbus_connection:start_link/2`: `{monitor, true}` is for a connection that watches
  the bus, and `{auth_ctx, Map}` for the authentication.

With `{reconnect, true}`, the bus is asked again after 100 ms, then after twice as long each
time, up to 10 seconds, without a last time. There is no connection meanwhile: `get_conn/1` and
`get_proxy/1` give `undefined`. `watch/1` says when there is one. The first connection is not
waited for: an address where there is no bus is an error here, with or without the option.

Without a name, the address is what is started, and a second start of it in the same VM is
`{error, {already_started, Pid}}`. So is a second start with the same name, whatever its
address. `session` and `system` are addresses, and as a name are `{error, {bad_name, Name}}`,
as is what is not an atom.

An address may be a list, separated by `;`: each is tried in turn, until one can be used. When
none can, the error has the reason for each, as `dbus_connection:start_link/2` gives it, in what
a supervisor says of a child that did not start:

```erlang
{error, {shutdown, {failed_to_start_child, dbus_connection, {connect_failed, [{Address, Reason}]}}}}
```

A server that does not answer holds this call, and so the start of your supervisor, for 5
seconds, or 10 when it is reached over TCP. Then the next address is tried.
""".
-spec start_link(address(), [option()]) -> gen_server:start_ret().
start_link(Address, Options) ->
    case instance(Address, Options) of
        {ok, Instance} ->
            start_instance(Instance, Address, Options);
        {error, Reason} ->
            {error, Reason}
    end.

start_instance(Instance, Address, Options) ->
    case dbus_address:parse(resolve_address(Address)) of
        {ok, Addresses} ->
            Args = #{
                addresses => Addresses,
                conn_ref => conn_ref(Instance),
                proxy_ref => proxy_ref(Instance),
                wait_ref => wait_ref(Instance),
                reconnect => proplists:get_value(reconnect, Options, false),
                conn_opts => proplists:delete(reconnect, proplists:delete(name, Options))
            },
            supervisor:start_link({local, sup_ref(Instance)}, ?MODULE, Args);
        {error, Reason} ->
            {error, Reason}
    end.

-doc """
The connection that `start_link/1,2` made. `Instance` is the name it was given, or
else the address.

It is not always a pid:

- `undefined`: there is none. `start_link/1,2` was not called for this instance,
  or the supervisor it started has stopped. Or, with the option `{reconnect, true}`,
  the bus is away, and `watch/1` says when it is back.
- `restarting`: the connection ended, and the attempt to make it again failed.
  The supervisor is about to try once more, or to give up.

While the connection is being made again, this call waits for the outcome.

The pid is that of one connection, and the next one has another. Exports, names
and match rules go with it too: ask again after a restart, rather than keep it.
""".
-spec get_conn(instance()) -> pid() | undefined | restarting.
get_conn(Instance) ->
    get_children(Instance, dbus_connection).

-doc """
The proxy of the bus, on the connection that `get_conn/1` gives for the same
`Instance`. It is what the functions of `m:dbus_bus` take.

It is not always a pid, for the reasons `get_conn/1` gives. It is also
`undefined` while the connection is `restarting`, since it is started after it.
""".
-spec get_proxy(instance()) -> pid() | undefined | restarting.
get_proxy(Instance) ->
    get_children(Instance, dbus_bus).

-doc """
Have the calling process told of each connection that `start_link/2` makes, with the option
`{reconnect, true}`.

It receives `{dbus_up, Ref, Conn}` when there is a connection: at once if there is one now, and
then each time that it was lost and is made again. `get_proxy/1` gives the proxy of the bus from
then on. A connection has none of the names, exports and match rules of the one before, so this
is where a process makes them, each time:

```erlang
init([]) ->
    {ok, Ref} = dbus:watch(my_app),
    {ok, Ref}.

handle_info({dbus_up, Ref, Conn}, Ref) ->
    ok = dbus_connection:export(Conn, <<"/com/example/Greeter">>),
    {ok, primary_owner} = dbus_bus:request_name(dbus:get_proxy(my_app), <<"com.example.Greeter">>),
    {noreply, Ref};
```

Such a process goes on while the bus is away. One that stops with its connection, as a
`m:dbus_proxy` does, is for a process like this one to start: a supervisor that starts it again
without a connection gives up after a few times.

A connection that ends is not told of: monitor `Conn`. It may have ended by the time the message
is read, and then another message follows.

`Ref` is a monitor. `{'DOWN', Ref, process, _, _}` says that no other message will come: the
instance was stopped, as by `stop/1`.

`{error, no_reconnect}` is for an instance without the option, or that is not started.
""".
-spec watch(instance()) -> {ok, reference()} | {error, no_reconnect}.
watch(Instance) ->
    case whereis(wait_ref(Instance)) of
        undefined ->
            {error, no_reconnect};
        Pid ->
            Ref = monitor(process, Pid),
            ok = dbus_reconnect:watch(Pid, Ref),
            {ok, Ref}
    end.

-doc """
Close the connection that `start_link/1,2` made. `Instance` is the name it was given,
or else the address. The connections of the other instances go on.
""".
-spec stop(instance()) -> ok.
stop(Instance) ->
    %% A supervisor is a `gen_server', and `supervisor:stop/1' came with OTP 29.
    gen_server:stop(sup_ref(Instance)).

%%%
%%% gen_server callbacks
%%%
-doc false.
init(#{reconnect := true, wait_ref := WaitRef} = Args) ->
    Permits = dbus_reconnect:permits(),
    Wait = #{
        id => dbus_reconnect,
        start => {dbus_reconnect, start_link, [WaitRef, self(), Permits]}
    },
    Children = [
        Child#{start := {dbus_reconnect, start_child, [Id, Permits, Start]}}
     || #{id := Id, start := Start} = Child <- children(Args)
    ],
    %% A loss of the connection counts for one restart or two, though nothing is started then.
    %% The delays of `dbus_reconnect' keep them under this.
    {ok, {#{strategy => rest_for_one, intensity => 20, period => 5}, [Wait | Children]}};
init(#{reconnect := false} = Args) ->
    % Use a rest_for_one strategy so that if the connection process crashes,
    % the bus proxy process is also restarted.
    SupFlags = #{strategy => rest_for_one},
    {ok, {SupFlags, children(Args)}}.

%%%
%%% Priv
%%%
children(#{
    conn_ref := ConnRef,
    proxy_ref := ProxyRef,
    addresses := Addresses,
    conn_opts := ConnOpts
}) ->
    %% Registration takes the `{local, Name}' form; the refs themselves are
    %% plain names, because that is what `gen_server:call/2' accepts.
    ConnOpts1 = [{server_ref, {local, ConnRef}} | ConnOpts],
    [
        #{
            id => dbus_connection,
            start => {dbus_connection, start_link, [Addresses, ConnOpts1]}
        },
        #{
            id => dbus_bus,
            %% Not `dbus_bus:start_link/2': this one leaves it to the supervisor
            %% to stop it with its connection.
            start =>
                {dbus_proxy, start_link, [
                    dbus_bus, [], ConnRef, [{server_ref, {local, ProxyRef}}, outlive_connection]
                ]}
        }
    ].

-spec instance(address(), [option()]) -> {ok, instance()} | {error, {bad_name, term()}}.
instance(Address, Options) ->
    case lists:keyfind(name, 1, Options) of
        false ->
            {ok, Address};
        %% The two addresses that are atoms. As names they would stand for a bus that the
        %% instance may not be on, and take the place of who starts that bus without a name.
        {name, Name} when is_atom(Name), Name =/= session, Name =/= system ->
            {ok, Name};
        {name, Name} ->
            {error, {bad_name, Name}}
    end.

derive_name(Instance, Suffix) ->
    Base = base_name(Instance),
    binary_to_atom(<<Base/binary, Suffix/binary>>, utf8).

%% `session' and `system', or a name. The prefix keeps the processes of an instance named
%% after an application, `my_app', off the names that the application registers itself:
%% `my_app_sup' is the one its supervisor has by convention.
base_name(Name) when is_atom(Name) -> <<"dbus_", (atom_to_binary(Name))/binary>>;
base_name(Address) when is_binary(Address) -> Address.

sup_ref(Instance) ->
    derive_name(Instance, <<"_sup">>).

proxy_ref(Instance) ->
    derive_name(Instance, <<"_proxy">>).

conn_ref(Instance) ->
    derive_name(Instance, <<"_conn">>).

wait_ref(Instance) ->
    derive_name(Instance, <<"_wait">>).

-spec resolve_address(address()) -> binary().
resolve_address(system) ->
    case env_address("DBUS_SYSTEM_BUS_ADDRESS") of
        false ->
            % As of https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-overview
            % If the environment variable is not set, fall back to the default system bus socket.
            <<"unix:path=/var/run/dbus/system_bus_socket">>;
        Address ->
            Address
    end;
resolve_address(session) ->
    case env_address("DBUS_SESSION_BUS_ADDRESS") of
        false ->
            {ok, Uid} = dbus_auth:detect_uid(),
            BinUid = integer_to_binary(Uid),
            <<"unix:path=/run/user/", BinUid/binary, "/bus">>;
        Address ->
            Address
    end;
resolve_address(Address) when is_binary(Address) ->
    Address.

%% `os:getenv/1' answers a character list, and an address is a binary
%% everywhere in this library: `dbus_address:parse/1' answers
%% `{error, {badarg, _}}' for the list, so a bus named by its variable -- the
%% first place "Well-known Message Bus Instances" says to look -- could not be
%% reached at all, while the fallbacks above, written as binaries, could.
%%
%% Nothing is lost on the way: an address is ASCII, "Server Addresses" having
%% every other byte of a value percent-escaped.
-spec env_address(string()) -> binary() | false.
env_address(Name) ->
    case os:getenv(Name) of
        false -> false;
        Value -> unicode:characters_to_binary(Value)
    end.

-spec get_children(instance(), child_id()) ->
    undefined
    | restarting
    | pid().
get_children(Instance, Id) ->
    SupRef = sup_ref(Instance),
    %% Not `supervisor:which_child/2', which came with OTP 28.
    try lists:keyfind(Id, 1, supervisor:which_children(SupRef)) of
        {Id, Child, _Type, _Modules} ->
            Child;
        false ->
            undefined
    catch
        exit:_Reason ->
            undefined
    end.

%%%
%%% Tests
%%%
-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

%%% What these pin is the type, not the address: `os:getenv/1' answers a
%%% character list and `dbus_address:parse/1' takes a binary. So each variable
%%% is read set and unset, and what comes back set is given to the parser.
%%%
%%% The environment is the VM's: every test puts back what it found.

session_address_from_the_environment_test() ->
    with_env("DBUS_SESSION_BUS_ADDRESS", "unix:path=/tmp/dbus-test,guid=00ff", fun() ->
        Address = resolve_address(session),
        ?assertEqual(<<"unix:path=/tmp/dbus-test,guid=00ff">>, Address),
        ?assertMatch({ok, [#dbus_address{scheme = <<"unix">>}]}, dbus_address:parse(Address))
    end).

system_address_from_the_environment_test() ->
    with_env("DBUS_SYSTEM_BUS_ADDRESS", "tcp:host=localhost,port=1234", fun() ->
        Address = resolve_address(system),
        ?assertEqual(<<"tcp:host=localhost,port=1234">>, Address),
        ?assertMatch({ok, [#dbus_address{scheme = <<"tcp">>}]}, dbus_address:parse(Address))
    end).

%% `DBUS_SESSION_BUS_ADDRESS' "holds alternatives to be tried in order"
%% (docs/arch.md): the list survives the conversion as a list.
several_addresses_from_the_environment_test() ->
    with_env("DBUS_SESSION_BUS_ADDRESS", "unix:path=/tmp/a;tcp:host=localhost,port=1", fun() ->
        ?assertMatch({ok, [_, _]}, dbus_address:parse(resolve_address(session)))
    end).

session_fallback_test() ->
    with_env("DBUS_SESSION_BUS_ADDRESS", false, fun() ->
        {ok, Uid} = dbus_auth:detect_uid(),
        Expected = iolist_to_binary(["unix:path=/run/user/", integer_to_list(Uid), "/bus"]),
        ?assertEqual(Expected, resolve_address(session))
    end).

system_fallback_test() ->
    with_env("DBUS_SYSTEM_BUS_ADDRESS", false, fun() ->
        ?assertEqual(<<"unix:path=/var/run/dbus/system_bus_socket">>, resolve_address(system))
    end).

given_address_is_left_alone_test() ->
    ?assertEqual(<<"unix:path=/tmp/given">>, resolve_address(<<"unix:path=/tmp/given">>)).

%% Not an exit: a caller asks before the bus is started, or after it is gone.
no_bus_started_test() ->
    Address = <<"unix:path=/tmp/dbus-test-never-started">>,
    ?assertEqual(undefined, get_conn(Address)),
    ?assertEqual(undefined, get_proxy(Address)).

no_bus_started_under_a_name_test() ->
    ?assertEqual(undefined, get_conn(never_started)),
    ?assertEqual(undefined, get_proxy(never_started)).

no_bus_to_watch_test() ->
    ?assertEqual({error, no_reconnect}, watch(never_started)).

%% Refused before anything is started: no bus is needed to say so.
name_that_is_refused_test_() ->
    [
        ?_assertEqual({error, {bad_name, Name}}, start_link(session, [{name, Name}]))
     || Name <- [session, system, <<"my_app">>, "my_app"]
    ].

%% An application may register `my_app_sup' itself, and most do.
name_of_an_application_is_left_to_it_test() ->
    ?assertEqual(dbus_my_app_sup, sup_ref(my_app)),
    ?assertEqual(dbus_session_sup, sup_ref(session)).

%% `false' for a variable that must not be set.
with_env(Name, Value, Fun) ->
    Was = os:getenv(Name),
    set_env(Name, Value),
    try
        Fun()
    after
        set_env(Name, Was)
    end.

set_env(Name, false) -> os:unsetenv(Name);
set_env(Name, Value) -> os:putenv(Name, Value).

-endif.
