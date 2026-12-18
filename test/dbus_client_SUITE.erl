-module(dbus_client_SUITE).
-moduledoc """
The entry point, against a real `dbus-daemon`.

`dbus:start_link/1,2` is the call the README opens with, and the other suites
do not go through it: they parse the address themselves and start a
`dbus_connection` on the result. What `session` and `system` resolve to is
therefore theirs to miss, and the commonest case -- the address is in the
environment -- is the one that did not connect.

A case starts the supervisor under the name a user gives it and uses it as the
README does: `dbus:get_proxy/1` for the bus, `dbus:get_conn/1` for a call of
its own. The call asks the bus about what the proxy has just done, so the two
are seen to talk to the same bus.

No system bus is needed, and none is touched: the `system` case points
`DBUS_SYSTEM_BUS_ADDRESS` at the session bus for its duration. The daemon is
the session's, and the code that finds it is the `system` clause.

The suite skips rather than fails without a `unix:` session bus.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    init_per_suite/1,
    end_per_suite/1
]).

-export([
    session_bus_from_the_environment/1,
    system_bus_from_the_environment/1,
    stopping_one_bus_leaves_the_other/1
]).

-define(CALL_TIMEOUT, 5000).

-define(SESSION_VAR, "DBUS_SESSION_BUS_ADDRESS").
-define(SYSTEM_VAR, "DBUS_SYSTEM_BUS_ADDRESS").

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        session_bus_from_the_environment,
        system_bus_from_the_environment,
        stopping_one_bus_leaves_the_other
    ].

%% The variable has to be set for the cases to mean anything: unset,
%% `dbus:start_link(session)' falls back to the user's own bus, which is not
%% the code under test and not a bus a suite should be claiming names on.
init_per_suite(Config) ->
    case session_bus_address() of
        {ok, _Address} -> Config;
        error -> {skip, "no unix: address in " ?SESSION_VAR}
    end.

end_per_suite(_Config) ->
    ok.

%%%
%%% Cases
%%%

session_bus_from_the_environment(_Config) ->
    through(session).

%% The value is handed over as `os:getenv/1' gave it, which is how a user's
%% environment holds it.
system_bus_from_the_environment(_Config) ->
    with_env(?SYSTEM_VAR, os:getenv(?SESSION_VAR), fun() -> through(system) end).

%% An application on two buses that leaves one keeps the other: the same
%% processes, and the name it owned. The second bus is the session's again,
%% under its address, which is another name to `dbus'.
stopping_one_bus_leaves_the_other(_Config) ->
    Other = iolist_to_binary(os:getenv(?SESSION_VAR)),
    {ok, _} = dbus:start_link(session),
    {ok, _} = dbus:start_link(Other),
    try
        Conn = dbus:get_conn(Other),
        Proxy = dbus:get_proxy(Other),
        Name = bus_name(other),
        ?assertEqual({ok, primary_owner}, dbus_bus:request_name(Proxy, Name)),
        ok = dbus:stop(session),
        ?assertEqual({ok, already_owner}, dbus_bus:request_name(Proxy, Name)),
        ?assertEqual({Conn, Proxy}, {dbus:get_conn(Other), dbus:get_proxy(Other)})
    after
        ok = dbus:stop(Other)
    end.

%%%
%%% Helpers
%%%

%% The supervisor is linked to the case's process, so a case that fails takes
%% it down; one that passes stops it, and with it gives the name back.
through(Bus) ->
    {ok, _Sup} = dbus:start_link(Bus),
    try
        Proxy = dbus:get_proxy(Bus),
        Conn = dbus:get_conn(Bus),
        ?assert(is_pid(Proxy)),
        ?assert(is_pid(Conn)),
        Name = bus_name(Bus),
        ?assertEqual({ok, primary_owner}, dbus_bus:request_name(Proxy, Name)),
        ?assertEqual({ok, true}, dbus_rpc:call(Conn, name_has_owner(Name), ?CALL_TIMEOUT))
    after
        ok = dbus:stop(Bus)
    end.

name_has_owner(Name) ->
    dbus_method_call:build(
        <<"NameHasOwner">>,
        <<"/org/freedesktop/DBus">>,
        {[string], [Name]},
        [
            {interface, <<"org.freedesktop.DBus">>},
            {destination, <<"org.freedesktop.DBus">>}
        ]
    ).

%% Unique to the case and to this run. The elements of a bus name take the
%% characters of an Erlang function name, and may not start with a digit.
bus_name(Bus) ->
    iolist_to_binary([
        <<"org.erlang.dbus.test.p">>, os:getpid(), <<".client.">>, atom_to_binary(Bus)
    ]).

%% The environment is the VM's, not the case's: what was there is put back,
%% whatever the case did.
with_env(Name, Value, Fun) ->
    Was = os:getenv(Name),
    true = os:putenv(Name, Value),
    try
        Fun()
    after
        case Was of
            false -> os:unsetenv(Name);
            _ -> os:putenv(Name, Was)
        end
    end.

%%%
%%% Buses
%%%

session_bus_address() ->
    case os:getenv(?SESSION_VAR) of
        false -> error;
        Value -> address_of_scheme(<<"unix">>, iolist_to_binary(Value))
    end.

address_of_scheme(Scheme, Binary) ->
    case dbus_address:parse(Binary) of
        {ok, Addresses} ->
            case [A || #dbus_address{scheme = S} = A <- Addresses, S =:= Scheme] of
                [Address | _] -> {ok, Address};
                [] -> error
            end;
        {error, _} ->
            error
    end.
