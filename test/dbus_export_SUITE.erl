-module(dbus_export_SUITE).
-moduledoc """
Answering a method call, against a real `dbus-daemon`.

`dbus_method_return` and `dbus_error` have unit tests that take a built reply
through this library's marshaller and back, and they prove only that the two
halves agree. Whether the reply is one a bus forwards and a caller matches to
its call is the daemon's to say: a header it does not like is not refused, the
connection is closed.

Two connections to the session bus, both owned by the case's process: a caller,
and a callee that owns a well-known name. The name is the case's own, so that
a case never waits for the bus to release the one before it. The callee is a
connection of its own because a call a connection makes to itself would prove
less: the bus has to route the call one way and the reply the other.

The process that answers is not the case's. A reply is delivered to the process
that made the call, so the case's process is the one waiting in
`dbus_rpc:call/3`, and it cannot also be the one the call is delivered to.

The suite skips rather than fails without a `unix:` session bus.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

-export([
    built_return_reaches_the_caller/1,
    built_error_reaches_the_caller/1
]).

-define(CALL_TIMEOUT, 5000).

-define(PATH, <<"/org/erlang/dbus/ExportTest">>).
-define(IFACE, <<"org.erlang.dbus.ExportTest">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [
        built_return_reaches_the_caller,
        built_error_reaches_the_caller
    ].

init_per_suite(Config) ->
    case session_bus_address() of
        {ok, Address} -> [{address, Address} | Config];
        error -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end.

end_per_suite(_Config) ->
    ok.

%% A fresh pair of connections per case, and a name per case: a name goes with
%% its connection, but when the bus has noticed that is the bus's business.
init_per_testcase(Case, Config) ->
    Address = ?config(address, Config),
    Caller = connect(Address),
    {_Conn, Bus} = Callee = connect(Address),
    Name = bus_name(Case),
    {ok, _} = dbus_bus:request_name(Bus, Name),
    [{caller, Caller}, {callee, Callee}, {name, Name} | Config].

end_per_testcase(_Case, Config) ->
    disconnect(?config(callee, Config)),
    disconnect(?config(caller, Config)).

%%%
%%% Cases
%%%

%% One argument, several, and none: the three shapes of a body, and the last
%% is the reply a method with nothing to return still owes its caller.
built_return_reaches_the_caller(Config) ->
    serve(Config, fun(Call) ->
        case member(Call) of
            <<"Echo">> ->
                dbus_method_return:build(Call, [string], [dbus_message:get_body(Call)]);
            <<"Pair">> ->
                dbus_method_return:build(Call, [string, uint32], [<<"pong">>, 3]);
            <<"Nothing">> ->
                dbus_method_return:build(Call, [], [])
        end
    end),
    ?assertEqual({ok, <<"ping">>}, call(Config, <<"Echo">>, {[string], [<<"ping">>]})),
    ?assertEqual({ok, {<<"pong">>, 3}}, call(Config, <<"Pair">>)),
    ?assertEqual({ok, undefined}, call(Config, <<"Nothing">>)).

%% An error is a reply like another: the caller reads its name and its text,
%% and the connection that sent it goes on answering. That last call is the
%% point -- a bus that does not like a message closes the connection it came
%% from, and the caller of *that* message is told nothing of the kind.
built_error_reaches_the_caller(Config) ->
    Custom = <<"org.erlang.dbus.ExportTest.Error.OutOfPaper">>,
    serve(Config, fun(Call) ->
        case member(Call) of
            <<"Print">> -> dbus_error:build(Call, Custom, <<"Tray 2 is empty">>);
            <<"Ping">> -> dbus_method_return:build(Call, [string], [<<"pong">>]);
            _ -> dbus_error:unknown_method(Call)
        end
    end),
    ?assertEqual({error, {Custom, <<"Tray 2 is empty">>}}, call(Config, <<"Print">>)),
    ?assertEqual(
        {error, {
            ?DBUS_ERROR_UNKNOWN_METHOD,
            <<"Unknown method 'Frob' on interface 'org.erlang.dbus.ExportTest'.">>
        }},
        call(Config, <<"Frob">>)
    ),
    ?assertEqual({ok, <<"pong">>}, call(Config, <<"Ping">>)).

%%%
%%% Calling
%%%

call(Config, Member) ->
    call(Config, Member, []).

call(Config, Member, Args) ->
    {Conn, _Bus} = ?config(caller, Config),
    Call = dbus_method_call:build(Member, ?PATH, Args, [
        {interface, ?IFACE},
        {destination, ?config(name, Config)}
    ]),
    dbus_rpc:call(Conn, Call, ?CALL_TIMEOUT).

%%%
%%% Serving
%%%

%% A process that answers every method call the callee receives with what
%% `Handler' builds for it. It is linked, so a handler that crashes fails the
%% case there and then, where the caller would only have timed out.
%%
%% A method call is delivered to every subscriber of its connection, so the
%% process subscribes: there is no routing by object path yet.
serve(Config, Handler) ->
    {Conn, _Bus} = ?config(callee, Config),
    Case = self(),
    Server = spawn_link(fun() ->
        ok = dbus_connection:subscribe(Conn),
        %% `subscribe/1' is a cast. A call made after it by the same process
        %% is handled after it, so when this one returns the subscription is
        %% in place, and no method call can come in ahead of it.
        {ok, _Guid} = dbus_connection:get_guid(Conn),
        Case ! {serving, self()},
        serve_loop(Conn, Handler)
    end),
    receive
        {serving, Server} -> Server
    end.

serve_loop(Conn, Handler) ->
    receive
        {dbus, Conn, method_call, _Serial, Call} ->
            {ok, _ReplySerial} = dbus_connection:send(Conn, Handler(Call)),
            serve_loop(Conn, Handler);
        %% Signals reach every subscriber too: `NameAcquired', for one.
        {dbus, Conn, _Type, _Serial, _Message} ->
            serve_loop(Conn, Handler)
    end.

member(Call) ->
    dbus_message:find_field(?FIELD_MEMBER, Call).

%%%
%%% Connections
%%%

connect(Address) ->
    {ok, Conn} = dbus_connection:start_link([Address]),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    {Conn, Bus}.

disconnect({Conn, Bus}) ->
    dbus_proxy:stop(Bus),
    dbus_connection:stop(Conn).

%% Unique to the case and to this run. The elements of a bus name take the
%% characters of an Erlang function name, and may not start with a digit.
bus_name(Case) ->
    iolist_to_binary([
        <<"org.erlang.dbus.test.p">>, os:getpid(), $., atom_to_binary(Case)
    ]).

%%%
%%% Buses
%%%

session_bus_address() ->
    case os:getenv("DBUS_SESSION_BUS_ADDRESS") of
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
