-module(dbus_wire_SUITE).
-moduledoc """
The values that were once lost on the wire, across a real `dbus-daemon`.

The encoder and the decoder of this library have properties that hold them to
each other and to the specification. Both can still be wrong together, so
neither judges the other here:

- **received**: `busctl`, which is sd-bus, writes the signal and a connection of
  this library reads it. A message taken for one that is not complete shows no
  error, it is only that nothing arrives any more. So each case then has `busctl`
  emit a plain signal, and waits for that one too. A method call that `busctl`
  makes is answered, and `busctl` waits for that answer.
- **received_from_libdbus**: the same with `dbus-send`, for what `busctl` is not asked
  to write.
- **sent**: one connection of this library writes to another. What is tested is
  the bus between them: it checks every message, and closes the connection of
  whoever sends one that is not valid. So each case ends with a call from the
  sender, which the bus answers.

The suite skips rather than fails without a `unix:` session bus, the group
`received` skips without `busctl`, and `received_from_libdbus` without `dbus-send`.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2,
    init_per_testcase/2,
    end_per_testcase/2
]).

-export([
    short_struct_is_received/1,
    array_of_dicts_is_received/1,
    nested_mix_is_received/1,
    bytes_are_received/1,
    interactive_authorization_is_received/1,
    special_doubles_are_received/1,
    shapes_are_sent/1,
    integer_ends_are_sent/1,
    special_doubles_are_sent/1,
    bare_string_in_a_variant_is_sent/1
]).

-define(RECV_TIMEOUT, 5000).

-define(PATH, <<"/org/erlang/dbus/WireTest">>).
-define(IFACE, <<"org.erlang.dbus.WireTest">>).
-define(MEMBER, <<"Value">>).
-define(AFTER, <<"After">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [{group, received}, {group, received_from_libdbus}, {group, sent}].

groups() ->
    [
        {received, [], [
            short_struct_is_received,
            array_of_dicts_is_received,
            nested_mix_is_received,
            bytes_are_received,
            interactive_authorization_is_received
        ]},
        {received_from_libdbus, [], [
            special_doubles_are_received
        ]},
        {sent, [], [
            shapes_are_sent,
            integer_ends_are_sent,
            special_doubles_are_sent,
            bare_string_in_a_variant_is_sent
        ]}
    ].

init_per_suite(Config) ->
    case session_bus_address() of
        {ok, Address} -> [{address, Address} | Config];
        error -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end.

end_per_suite(_Config) ->
    ok.

init_per_group(received, Config) ->
    case os:find_executable("busctl") of
        false -> {skip, "no busctl on PATH"};
        Busctl -> [{busctl, Busctl} | Config]
    end;
init_per_group(received_from_libdbus, Config) ->
    case os:find_executable("dbus-send") of
        false -> {skip, "no dbus-send on PATH"};
        DbusSend -> [{dbus_send, DbusSend} | Config]
    end;
init_per_group(sent, Config) ->
    Config.

end_per_group(_Group, _Config) ->
    ok.

%% A fresh pair of connections per case: one that a case has broken is not the
%% next one's.
init_per_testcase(_Case, Config) ->
    {Conn, Bus} = Receiver = connect(?config(address, Config)),
    ok = dbus_connection:subscribe(Conn),
    ok = dbus_bus:add_match(Bus, [{type, signal}, {interface, ?IFACE}]),
    [{receiver, Receiver}, {sender, connect(?config(address, Config))} | Config].

end_per_testcase(_Case, Config) ->
    disconnect(?config(sender, Config)),
    disconnect(?config(receiver, Config)).

%%%
%%% Received
%%%

%% One byte, aligned to 8 and not 8 bytes long.
short_struct_is_received(Config) ->
    receives(Config, short_struct()).

array_of_dicts_is_received(Config) ->
    receives(Config, array_of_dicts()).

nested_mix_is_received(Config) ->
    receives(Config, nested_mix()).

bytes_are_received(Config) ->
    receives(Config, bytes()).

receives(Config, #{busctl := Args, decoded := Decoded}) ->
    {Conn, _Bus} = ?config(receiver, Config),
    busctl_emit(Config, ?MEMBER, Args),
    ?assertEqual(Decoded, recv_body(Conn, ?MEMBER)),
    busctl_emit(Config, ?AFTER, []),
    ?assertEqual(undefined, recv_body(Conn, ?AFTER)).

%% sd-bus sets the flag of a call as libdbus and this library read it. `busctl'
%% sets it unless it is told not to, so the case gives it both values.
interactive_authorization_is_received(Config) ->
    {Conn, Bus} = ?config(receiver, Config),
    Values = ["yes", "no"],
    Case = self(),
    Server = spawn_link(fun() ->
        ok = dbus_connection:export(Conn, ?PATH),
        Case ! {serving, self()},
        [
            receive
                {dbus, Conn, method_call, _Serial, Call} ->
                    Case ! {read, self(), dbus_method_call:allow_interactive_authorization(Call)},
                    ok = dbus_connection:reply(Conn, Call, dbus_method_return:build(Call, [], []))
            end
         || _ <- Values
        ]
    end),
    receive
        {serving, Server} -> ok
    end,
    Read = [
        begin
            busctl_call(Config, dbus_bus:unique_name(Bus), Value),
            receive
                {read, Server, Flag} -> Flag
            end
        end
     || Value <- Values
    ],
    ?assertEqual([true, false], Read).

busctl_call(Config, Destination, Interactive) ->
    run(?config(busctl, Config), [
        "--address=" ++ os:getenv("DBUS_SESSION_BUS_ADDRESS"),
        "--allow-interactive-authorization=" ++ Interactive,
        "--",
        "call",
        Destination,
        ?PATH,
        ?IFACE,
        <<"Change">>
    ]).

%% `--' ends the options: an argument may be a negative number.
busctl_emit(Config, Member, Args) ->
    run(?config(busctl, Config), [
        "--address=" ++ os:getenv("DBUS_SESSION_BUS_ADDRESS"),
        "--",
        "emit",
        ?PATH,
        ?IFACE,
        Member
        | Args
    ]).

%% A NaN and the infinities are valid, and any process of the bus may send them. One
%% that is refused ends the connection, and the plain signal does not arrive.
special_doubles_are_received(Config) ->
    {Conn, _Bus} = ?config(receiver, Config),
    lists:foreach(
        fun({Arg, Decoded}) ->
            dbus_send_emit(Config, ?MEMBER, [Arg]),
            ?assertEqual(Decoded, recv_body(Conn, ?MEMBER))
        end,
        [{"double:nan", nan}, {"double:inf", infinity}, {"double:-inf", neg_infinity}]
    ),
    dbus_send_emit(Config, ?AFTER, []),
    ?assertEqual(undefined, recv_body(Conn, ?AFTER)).

%% The bus of the environment is where the suite took its address from.
dbus_send_emit(Config, Member, Args) ->
    run(?config(dbus_send, Config), [
        "--session", "--type=signal", ?PATH, <<?IFACE/binary, ".", Member/binary>> | Args
    ]).

run(Executable, Args) ->
    Port = open_port(
        {spawn_executable, Executable},
        [{args, Args}, binary, exit_status, stderr_to_stdout]
    ),
    wait_exit(Executable, Port, <<>>).

wait_exit(Executable, Port, Output) ->
    receive
        {Port, {data, Data}} -> wait_exit(Executable, Port, <<Output/binary, Data/binary>>);
        {Port, {exit_status, 0}} -> ok;
        {Port, {exit_status, Status}} -> ct:fail({Executable, Status, Output})
    after ?RECV_TIMEOUT ->
        ct:fail({Executable, no_exit, Output})
    end.

%%%
%%% Sent
%%%

shapes_are_sent(Config) ->
    lists:foreach(
        fun(#{types := Types, args := Args, decoded := Decoded}) ->
            sends(Config, Types, Args, Decoded)
        end,
        [short_struct(), array_of_dicts(), nested_mix(), bytes()]
    ),
    still_connected(Config).

%% The ranges of "Summary of types", and not the ones the encoder has.
integer_ends_are_sent(Config) ->
    lists:foreach(
        fun({Type, Min, Max}) -> sends(Config, [Type, Type], [Min, Max], {Min, Max}) end,
        [
            {byte, 0, 255},
            {int16, -32768, 32767},
            {uint16, 0, 65535},
            {int32, -2147483648, 2147483647},
            {uint32, 0, 4294967295},
            {int64, -9223372036854775808, 9223372036854775807},
            {uint64, 0, 18446744073709551615}
        ]
    ),
    still_connected(Config).

special_doubles_are_sent(Config) ->
    sends(
        Config,
        [double, double, double],
        [nan, infinity, neg_infinity],
        {nan, infinity, neg_infinity}
    ),
    still_connected(Config).

%% The value alone would not do: an array of bytes is a binary too. The type is what a
%% peer goes by.
bare_string_in_a_variant_is_sent(Config) ->
    {Receiver, _Bus} = ?config(receiver, Config),
    send(Config, [{dict, string, variant}], [#{<<"reason">> => <<"Downloading">>}]),
    ?assertEqual(
        [#{<<"reason">> => #dbus_variant{type = string, value = <<"Downloading">>}}],
        dbus_message:get_typed_args(recv(Receiver, ?MEMBER))
    ),
    still_connected(Config).

sends(Config, Types, Args, Decoded) ->
    {Receiver, _Bus} = ?config(receiver, Config),
    send(Config, Types, Args),
    ?assertEqual(Decoded, recv_body(Receiver, ?MEMBER)).

send(Config, Types, Args) ->
    {Sender, _Bus} = ?config(sender, Config),
    {ok, _Serial} = dbus_connection:send(
        Sender, dbus_signal:build(?PATH, ?IFACE, ?MEMBER, {Types, Args})
    ).

%% Any call would do: this one is made to the bus, which answers it.
still_connected(Config) ->
    {_Conn, Bus} = ?config(sender, Config),
    ?assertEqual(ok, dbus_bus:add_match(Bus, [{type, signal}, {interface, ?IFACE}])).

%%%
%%% Shapes
%%%

%% The same value four times: for `dbus_signal:build/4' as `types' and `args', for
%% the command line of `busctl', and as a subscriber reads it.

short_struct() ->
    #{
        types => [{struct, [byte]}],
        args => [{7}],
        busctl => ["(y)", "7"],
        decoded => {7}
    }.

array_of_dicts() ->
    #{
        types => [{array, {dict, string, variant}}],
        args => [
            [
                #{<<"name">> => #dbus_variant{type = string, value = <<"one">>}},
                #{},
                #{<<"size">> => #dbus_variant{type = uint64, value = 2}}
            ]
        ],
        busctl => ["aa{sv}", "3", "1", "name", "s", "one", "0", "1", "size", "t", "2"],
        decoded => [#{<<"name">> => <<"one">>}, #{}, #{<<"size">> => 2}]
    }.

nested_mix() ->
    List = #dbus_variant{type = {array, string}, value = [<<"a">>, <<"b">>]},
    Count = #dbus_variant{type = int32, value = -3},
    #{
        types => [{dict, string, {struct, [byte, {dict, string, variant}]}}, int64],
        args => [#{<<"k">> => {7, #{<<"list">> => List, <<"count">> => Count}}}, -1],
        busctl =>
            ["a{s(ya{sv})}x", "1", "k", "7", "2"] ++
            ["list", "as", "2", "a", "b", "count", "i", "-3", "-1"],
        decoded => {
            #{<<"k">> => {7, #{<<"list">> => [<<"a">>, <<"b">>], <<"count">> => -3}}}, -1
        }
    }.

%% No text, so that they are not taken for a string.
bytes() ->
    #{
        types => [{array, byte}, {dict, string, variant}],
        args => [<<0, 255>>, #{<<"k">> => #dbus_variant{type = {array, byte}, value = <<254, 1>>}}],
        busctl => ["aya{sv}", "2", "0", "255", "1", "k", "ay", "2", "254", "1"],
        decoded => {<<0, 255>>, #{<<"k">> => <<254, 1>>}}
    }.

%%%
%%% Connections
%%%

recv_body(Conn, Member) ->
    dbus_message:get_body(recv(Conn, Member)).

%% The next `Member' to arrive. `Conn' is bound in the pattern: every
%% connection of a case delivers into this mailbox.
recv(Conn, Member) ->
    receive
        {dbus, Conn, signal, _Serial, Msg} ->
            case dbus_message:find_field(?FIELD_MEMBER, Msg) of
                Member -> Msg;
                _ -> recv(Conn, Member)
            end
    after ?RECV_TIMEOUT ->
        ct:fail({no_signal, Member})
    end.

connect(Address) ->
    {ok, Conn} = dbus_connection:start_link([Address]),
    {ok, Bus} = dbus_proxy:start_link(dbus_bus, [], Conn, []),
    {Conn, Bus}.

disconnect({Conn, Bus}) ->
    dbus_proxy:stop(Bus),
    dbus_connection:stop(Conn).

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
