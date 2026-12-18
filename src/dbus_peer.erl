-module(dbus_peer).
-moduledoc """
The `org.freedesktop.DBus.Peer` interface: `Ping` and `GetMachineId`.

Its two methods are about the process at the other end of a connection, and
not about any object it serves: "It does not matter which object path a ping
is sent to" (the specification, "org.freedesktop.DBus.Peer"). So
`m:dbus_connection` answers them itself, with `reply/1`, on every path and
whatever is exported there, and a process that serves an object never sees
them.
""".
-include("dbus.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    is_peer_call/1,
    reply/1
]).

-define(INTERFACE, <<"org.freedesktop.DBus.Peer">>).

%% In the order the specification names them, which is the one the reference
%% implementation prefers. Both exist on most systems and are one file.
-define(MACHINE_ID_FILES, ["/var/lib/dbus/machine-id", "/etc/machine-id"]).

-doc """
Tell whether a method call is to the `Peer` interface.

A call with no `INTERFACE` is not, even when its member is `Ping`: the object
at its path may have a method of that name, and the field is how a caller says
it means this one.
""".
-spec is_peer_call(Call :: dbus_message()) -> boolean().
is_peer_call(Call) ->
    dbus_message:find_field(?FIELD_INTERFACE, Call) =:= ?INTERFACE.

-doc """
The reply to a call for which `is_peer_call/1` is `true`.

- `Ping` gets an empty return.
- `GetMachineId` gets the machine ID as a string of 32 hexadecimal digits. It
  is read from `/var/lib/dbus/machine-id`, or else from `/etc/machine-id`. On
  a system that has neither, the reply is
  `org.freedesktop.DBus.Error.Failed`.
- Any other member gets `org.freedesktop.DBus.Error.UnknownMethod`: the
  interface is the same on every path, and has no other method.
""".
-spec reply(Call :: dbus_message()) -> dbus_message().
reply(Call) ->
    case dbus_message:find_field(?FIELD_MEMBER, Call) of
        <<"Ping">> -> dbus_method_return:build(Call, [], []);
        <<"GetMachineId">> -> machine_id_reply(Call, ?MACHINE_ID_FILES);
        _ -> dbus_error:unknown_method(Call)
    end.

%%%
%%% Priv
%%%
machine_id_reply(Call, Files) ->
    case machine_id(Files) of
        {ok, Id} ->
            dbus_method_return:build(Call, [string], [Id]);
        error ->
            dbus_error:build(Call, ?DBUS_ERROR_FAILED, <<"This machine has no machine ID.">>)
    end.

%% The first file that holds an ID. One that exists and holds none counts for
%% nothing: systemd leaves `/etc/machine-id' empty, or with the word
%% `uninitialized' in it, until the first boot is far enough along.
%%
%% Read `raw', so from the disk of the machine this runs on. The file server
%% of a node may be another node's, and the answer another machine's.
machine_id([]) ->
    error;
machine_id([File | Files]) ->
    case file:read_file(File, [raw]) of
        {ok, Content} ->
            case is_uuid(string:trim(Content)) of
                true -> {ok, string:trim(Content)};
                false -> machine_id(Files)
            end;
        {error, _Posix} ->
            machine_id(Files)
    end.

%% "The hex-encoded string may not contain hyphens or other non-hex-digit
%% characters, and it must be exactly 32 characters long" -- UUIDs.
is_uuid(Id) ->
    re:run(Id, "\\A[0-9a-fA-F]{32}\\z", [{capture, none}]) =:= match.

%%%
%%% Tests
%%%
-ifdef(TEST).

-define(ID, <<"0123456789abcdef0123456789ABCDEF">>).

%% A call as the connection receives it, and a reply as the caller does.
received(Message) ->
    Bin = dbus_marshaller:marshal_message(dbus_message:set_serial(7, Message)),
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(Bin),
    Decoded.

call(Member) ->
    received(dbus_method_call:build(Member, <<"/any/path">>, [], [{interface, ?INTERFACE}])).

is_peer_call_test_() ->
    Call = fun(Options) ->
        received(dbus_method_call:build(<<"Ping">>, <<"/any/path">>, [], Options))
    end,
    [
        ?_assert(is_peer_call(Call([{interface, ?INTERFACE}]))),
        ?_assertNot(is_peer_call(Call([{interface, <<"org.example.Peer">>}]))),
        ?_assertNot(is_peer_call(Call([])))
    ].

ping_test() ->
    Reply = received(reply(call(<<"Ping">>))),
    ?assertEqual(method_return, dbus_message:get_type(Reply)),
    ?assertEqual(7, dbus_message:find_field(?FIELD_REPLY_SERIAL, Reply)),
    ?assertEqual(undefined, dbus_message:get_body(Reply)).

unknown_member_test() ->
    ?assertEqual(
        {?DBUS_ERROR_UNKNOWN_METHOD,
            <<"Unknown method 'Frob' on interface 'org.freedesktop.DBus.Peer'.">>},
        dbus_error:cast(received(reply(call(<<"Frob">>))))
    ).

machine_id_test_() ->
    {setup, fun temporary_dir/0, fun file:del_dir_r/1, fun(Dir) ->
        File = fun(Name, Content) ->
            Path = filename:join(Dir, Name),
            ok = file:write_file(Path, Content),
            Path
        end,
        Good = File("good", [?ID, $\n]),
        Other = File("other", [lists:duplicate(32, $f), $\n]),
        Missing = filename:join(Dir, "missing"),
        Bad = [
            File("empty", <<>>),
            File("uninitialized", <<"uninitialized\n">>),
            File("short", binary:part(?ID, 0, 31)),
            File("long", [?ID, $0]),
            File("hyphens", <<"01234567-89ab-cdef-0123-456789abcdef">>),
            File("not_hex", lists:duplicate(32, $g)),
            File("two_lines", [?ID, $\n, ?ID])
        ],
        [
            ?_assertEqual({ok, ?ID}, machine_id([Good])),
            ?_assertEqual({ok, ?ID}, machine_id([Good, Other])),
            ?_assertEqual({ok, ?ID}, machine_id([Missing, Good])),
            [?_assertEqual({File1, {ok, ?ID}}, {File1, machine_id([File1, Good])}) || File1 <- Bad],
            ?_assertEqual(error, machine_id([Missing | Bad])),
            ?_assertEqual(
                ?ID,
                dbus_message:get_body(
                    received(machine_id_reply(call(<<"GetMachineId">>), [Good]))
                )
            ),
            %% No ID is an error the caller can read, not a made-up one.
            ?_assertMatch(
                {?DBUS_ERROR_FAILED, _},
                dbus_error:cast(received(machine_id_reply(call(<<"GetMachineId">>), [Missing])))
            )
        ]
    end}.

temporary_dir() ->
    Dir = filename:join(
        filename:basedir(user_cache, "erlang-dbus-test"),
        os:getpid() ++ "-" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = filelib:ensure_path(Dir),
    Dir.

-endif.
