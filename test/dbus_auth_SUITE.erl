-module(dbus_auth_SUITE).
-moduledoc """
The client side of authentication, against a server that follows a script.

A real bus authenticates or refuses, and does neither in an odd way. What the client does of
an odd answer is in the diagram of "Client states" in the specification, and each case here
is a part of it: the script gives what the server sends, and the line that the client has to
write next.

The server listens on a `unix:` socket of its own, so this suite needs no bus and never
skips. `connection/2` starts a `dbus_connection` on it, as an application would: what is
looked at is what `start_link/2` returns, and that the socket is closed when it fails.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([suite/0, all/0]).

-export([
    unknown_command_while_waiting_for_ok/1,
    unknown_command_while_waiting_for_data/1,
    descriptors_are_agreed_or_not/1,
    unexpected_answer_about_descriptors/1
]).

%% Only ever reached by a case that fails.
-define(TIMEOUT, 5000).

%% The identity given to the mechanisms, and how it is written on the wire.
-define(UID, 1000).
-define(HEX_UID, "31303030").

-define(GUID, <<"0123456789abcdef0123456789abcdef">>).

%% One that this client does not know, as one of a later version of the protocol would be.
-define(UNKNOWN, <<"SOMETHING new">>).

suite() ->
    [{timetrap, {seconds, 30}}].

all() ->
    [
        unknown_command_while_waiting_for_ok,
        unknown_command_while_waiting_for_data,
        descriptors_are_agreed_or_not,
        unexpected_answer_about_descriptors
    ].

%%%
%%% Cases
%%%

unknown_command_while_waiting_for_ok(_Config) ->
    Script =
        external() ++
            [{send, ?UNKNOWN}, {expect, <<"ERROR">>}] ++
            accepted(),
    ?assertEqual({ok, ?GUID}, connection(Script, #{dbus_auth_external => ?UID})).

%% The challenge that follows is answered, where a client that had left the state would have
%% cancelled the mechanism. Both commands are unknown there, the second one only there.
unknown_command_while_waiting_for_data(Config) ->
    [
        begin
            Script =
                cookie() ++
                    [{send, Command}, {expect, <<"ERROR">>}] ++
                    challenge() ++
                    accepted(),
            ?assertEqual({ok, ?GUID}, connection(Script, with_cookie(Config)))
        end
     || Command <- [?UNKNOWN, <<"AGREE_UNIX_FD">>]
    ].

%% The two answers there are, and each is followed by `BEGIN'.
descriptors_are_agreed_or_not(_Config) ->
    [
        ?assertEqual(
            {ok, ?GUID},
            connection(external() ++ accepted(Answer), #{dbus_auth_external => ?UID})
        )
     || Answer <- [<<"AGREE_UNIX_FD">>, <<"ERROR">>, <<"ERROR not here">>]
    ].

%% Any other disconnects. `closed' takes nothing for an answer: a client that wrote `ERROR',
%% or `BEGIN', fails the script.
unexpected_answer_about_descriptors(_Config) ->
    [
        ?assertEqual(
            {error, {auth_error, {unexpected_response, waiting_for_unix_fd}}},
            connection(
                external() ++
                    [
                        {send, <<"OK ", ?GUID/binary>>},
                        {expect, <<"NEGOTIATE_UNIX_FD">>},
                        {send, Answer},
                        closed
                    ],
                #{dbus_auth_external => ?UID}
            )
        )
     || Answer <- [?UNKNOWN, <<"DATA">>, <<"OK ", ?GUID/binary>>, <<"REJECTED EXTERNAL">>]
    ].

%%%
%%% Parts of a script
%%%
%%%   {send, Line}      the server writes this line
%%%   {expect, Line}    the next line of the client is this one
%%%   {expect, Fun}     ... is one that `Fun' takes
%%%   closed            the client closes, without another line

external() ->
    [
        {expect, <<"AUTH">>},
        {send, <<"REJECTED EXTERNAL">>},
        {expect, <<"AUTH EXTERNAL " ?HEX_UID>>}
    ].

%% The client waits for `DATA' after this, as it has to for this mechanism.
cookie() ->
    [
        {expect, <<"AUTH">>},
        {send, <<"REJECTED DBUS_COOKIE_SHA1">>},
        {expect, <<"AUTH DBUS_COOKIE_SHA1 " ?HEX_UID>>}
    ].

-define(COOKIE_CONTEXT, "org_erlang_dbus_test").
-define(COOKIE_ID, "7").
-define(COOKIE, "c00c1e").
-define(SERVER_CHALLENGE, "5e12fe12").

challenge() ->
    Challenge = <<?COOKIE_CONTEXT " " ?COOKIE_ID " " ?SERVER_CHALLENGE>>,
    [
        {send, <<"DATA ", (binary:encode_hex(Challenge, lowercase))/binary>>},
        {expect, fun answers_the_challenge/1}
    ].

%% Computed as the specification says it, and not with the module under test.
answers_the_challenge(<<"DATA ", Hex/binary>>) ->
    [ClientChallenge, Digest] = binary:split(binary:decode_hex(Hex), <<" ">>),
    Composite = [?SERVER_CHALLENGE, ":", ClientChallenge, ":", ?COOKIE],
    Digest =:= binary:encode_hex(crypto:hash(sha, Composite), lowercase);
answers_the_challenge(_Line) ->
    false.

%% The directory has the mode that the specification asks for, or the client ignores it.
with_cookie(Config) ->
    Dir = filename:join(?config(priv_dir, Config), "keyring"),
    ok = filelib:ensure_path(Dir),
    ok = file:change_mode(Dir, 8#700),
    ok = file:write_file(
        filename:join(Dir, ?COOKIE_CONTEXT), [?COOKIE_ID " 1700000000 " ?COOKIE "\n"]
    ),
    #{dbus_auth_cookie_sha1 => #{uid => ?UID, keyring_dir => Dir}}.

accepted() ->
    accepted(<<"AGREE_UNIX_FD">>).

accepted(Answer) ->
    [
        {send, <<"OK ", ?GUID/binary>>},
        {expect, <<"NEGOTIATE_UNIX_FD">>},
        {send, Answer},
        {expect, <<"BEGIN">>},
        closed
    ].

%%%
%%% The server
%%%

%% What the client makes of the script: the GUID of the connection, which is stopped then, or
%% the error it did not start with. The server has to have come to the end of the script.
connection(Script, AuthCtx) ->
    Path = tmp_path(),
    {ok, Listener} = socket:open(local, stream, default),
    Trap = process_flag(trap_exit, true),
    try
        ok = socket:bind(Listener, #{family => local, path => Path}),
        ok = socket:listen(Listener),
        {Server, Monitor} = spawn_monitor(fun() -> serve(Listener, Script) end),
        Address = #dbus_address{scheme = <<"unix">>, options = [{path, Path}]},
        Result = connect(Address, AuthCtx),
        receive
            {'DOWN', Monitor, process, Server, normal} -> Result;
            {'DOWN', Monitor, process, Server, Reason} -> ct:fail({Reason, Result})
        after ?TIMEOUT ->
            exit(Server, kill),
            ct:fail({script_not_finished, Result})
        end
    after
        process_flag(trap_exit, Trap),
        _ = socket:close(Listener),
        _ = file:delete(Path)
    end.

connect(Address, AuthCtx) ->
    case dbus_connection:start_link([Address], [{auth_ctx, AuthCtx}]) of
        {ok, Conn} ->
            Guid = dbus_connection:get_guid(Conn),
            ok = dbus_connection:stop(Conn),
            Guid;
        {error, _} = Error ->
            Error
    end.

%% "The client must send a single byte that has the value nul" before anything else.
serve(Listener, Script) ->
    {ok, Socket} = socket:accept(Listener, ?TIMEOUT),
    {ok, <<0>>} = socket:recv(Socket, 1, ?TIMEOUT),
    follow(Script, Socket, <<>>).

follow([], Socket, <<>>) ->
    ok = socket:close(Socket);
follow([{send, Line} | Script], Socket, Buffer) ->
    ok = socket:send(Socket, [Line, "\r\n"]),
    follow(Script, Socket, Buffer);
follow([{expect, Expected} | Script], Socket, Buffer) ->
    case line(Socket, Buffer) of
        {Line, Rest} ->
            is_expected(Expected, Line) orelse exit({expected, Expected, Line}),
            follow(Script, Socket, Rest);
        {error, Reason} ->
            exit({expected, Expected, Reason})
    end;
follow([closed | Script], Socket, Buffer) ->
    case line(Socket, Buffer) of
        {error, {closed, <<>>}} -> follow(Script, Socket, <<>>);
        Other -> exit({expected, closed, Other})
    end.

is_expected(Fun, Line) when is_function(Fun) -> Fun(Line);
is_expected(Expected, Line) -> Expected =:= Line.

line(Socket, Buffer) ->
    case binary:split(Buffer, <<"\r\n">>) of
        [Line, Rest] ->
            {Line, Rest};
        [_] ->
            case socket:recv(Socket, 0, ?TIMEOUT) of
                {ok, Data} -> line(Socket, <<Buffer/binary, Data/binary>>);
                {error, Reason} -> {error, {Reason, Buffer}}
            end
    end.

%% Not in `priv_dir': `sun_path' is 108 bytes, and a longer one is `einval'.
tmp_path() ->
    Dir = os:getenv("XDG_RUNTIME_DIR", "/tmp"),
    Name = io_lib:format("dbus-auth-~s-~b", [os:getpid(), erlang:unique_integer([positive])]),
    iolist_to_binary(filename:join(Dir, Name)).
