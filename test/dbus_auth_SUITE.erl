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
`authentication/3` calls `dbus_auth_client_mech` itself, for the limit of time that it takes:
a case does not wait for the one of an application.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([suite/0, all/0]).

-export([
    unknown_command_while_waiting_for_ok/1,
    unknown_command_while_waiting_for_data/1,
    accepted_without_a_challenge/1,
    descriptors_are_agreed_or_not/1,
    unexpected_answer_about_descriptors/1,
    refused_mechanism_leaves_the_next_one/1,
    failed_mechanism_leaves_the_next_one/1,
    every_mechanism_is_refused/1,
    unexpected_answer_instead_of_rejected/1,
    server_closes_the_connection/1,
    server_stalls/1,
    server_never_stops/1,
    answer_after_the_limit/1,
    line_too_long/1
]).

%% Only ever reached by a case that fails.
-define(TIMEOUT, 5000).

%% The identity given to the mechanisms, and how it is written on the wire.
-define(UID, 1000).
-define(HEX_UID, "31303030").

%% The limit of a conversation that goes nowhere. Long enough for what comes before that.
-define(SHORT, 200).

-define(GUID, <<"0123456789abcdef0123456789abcdef">>).

%% The cookie of `with_cookie/1', and the challenge that asks for it.
-define(COOKIE_CONTEXT, "org_erlang_dbus_test").
-define(COOKIE_ID, "7").
-define(COOKIE, "c00c1e").
-define(SERVER_CHALLENGE, "5e12fe12").

%% One that this client does not know, as one of a later version of the protocol would be.
-define(UNKNOWN, <<"SOMETHING new">>).

suite() ->
    [{timetrap, {seconds, 30}}].

all() ->
    [
        unknown_command_while_waiting_for_ok,
        unknown_command_while_waiting_for_data,
        accepted_without_a_challenge,
        descriptors_are_agreed_or_not,
        unexpected_answer_about_descriptors,
        refused_mechanism_leaves_the_next_one,
        failed_mechanism_leaves_the_next_one,
        every_mechanism_is_refused,
        unexpected_answer_instead_of_rejected,
        server_closes_the_connection,
        server_stalls,
        server_never_stops,
        answer_after_the_limit,
        line_too_long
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

%% "WaitingForData. [...] Receive OK": the server may ask for nothing.
accepted_without_a_challenge(_Config) ->
    Script = [
        {expect, <<"AUTH">>},
        {send, <<"REJECTED ANONYMOUS">>},
        {expect, <<"AUTH ANONYMOUS">>}
    ],
    ?assertEqual({ok, ?GUID}, connection(Script ++ accepted(), #{})).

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

%% In each state where a mechanism may be refused, and in each way. `ANONYMOUS' is offered
%% after it, and has to be the next line of the client.
refused_mechanism_leaves_the_next_one(Config) ->
    Offer = <<"REJECTED EXTERNAL DBUS_COOKIE_SHA1 ANONYMOUS">>,
    Rejected = [{send, Offer}],
    Cancelled = [{expect, <<"CANCEL">>} | Rejected],
    Challenge = <<"DATA 00">>,
    [
        ?assertEqual(
            {ok, ?GUID},
            connection(
                waiting_for(State, <<"ANONYMOUS">>) ++ Refusal ++ anonymous() ++ accepted(),
                (with_cookie(Config))#{dbus_auth_external => ?UID}
            )
        )
     || {State, Refusal} <- [
            {ok, Rejected},
            {ok, [{send, <<"ERROR">>} | Cancelled]},
            {ok, [{send, Challenge} | Cancelled]},
            {data, Rejected},
            {data, [{send, <<"ERROR no">>} | Cancelled]},
            {data, challenge() ++ Rejected}
        ]
    ].

%% The server has refused nothing: the mechanism cannot be used on this side. It is told of a
%% challenge that failed, with an `ERROR' and no reason, which may name a file of the user.
failed_mechanism_leaves_the_next_one(Config) ->
    Ctx = with_cookie(Config),
    #{dbus_auth_cookie_sha1 := #{keyring_dir := Dir} = Cookie} = Ctx,
    Elsewhere = Cookie#{keyring_dir => filename:join(Dir, "nowhere")},
    Next = anonymous() ++ accepted(),
    Offer = <<"REJECTED DBUS_COOKIE_SHA1 ANONYMOUS">>,
    [
        ?assertEqual(
            {ok, ?GUID},
            connection(
                waiting_for(data, <<"ANONYMOUS">>) ++
                    [{send, Challenge}, {expect, <<"ERROR">>}, {send, Offer} | Next],
                Ctx1
            )
        )
     || {Challenge, Ctx1} <- [
            {<<"DATA 0">>, Ctx},
            {<<"DATA 00">>, Ctx},
            {data(<<"../passwd 1 xx">>), Ctx},
            {data(<<"no_such_context 1 xx">>), Ctx},
            {data(<<?COOKIE_CONTEXT " 8 xx">>), Ctx},
            {data(<<?COOKIE_CONTEXT " " ?COOKIE_ID " xx">>), #{
                dbus_auth_cookie_sha1 => Elsewhere
            }}
        ]
    ],
    %% One that does not start is not heard of by the server.
    ?assertEqual(
        {ok, ?GUID},
        connection(
            [{expect, <<"AUTH">>}, {send, <<"REJECTED EXTERNAL ANONYMOUS">>} | Next],
            #{dbus_auth_external => no_identity}
        )
    ).

%% The error has what the server offered, what this library does not know included.
every_mechanism_is_refused(_Config) ->
    Ask = {expect, <<"AUTH">>},
    Anonymous = {expect, <<"AUTH ANONYMOUS">>},
    [
        ?assertEqual(
            {error, {auth_error, {no_valid_auth_mechanism, Offered}}},
            connection(Script ++ [closed], #{dbus_auth_external => Uid})
        )
     || {Offered, Uid, Script} <- [
            {[], ?UID, [Ask, {send, <<"REJECTED">>}]},
            {[<<"KERBEROS_V4">>], ?UID, [Ask, {send, <<"REJECTED KERBEROS_V4">>}]},
            {[<<"EXTERNAL">>], no_identity, [Ask, {send, <<"REJECTED EXTERNAL">>}]},
            {[<<"EXTERNAL">>, <<"SKEY">>, <<"ANONYMOUS">>], ?UID, [
                Ask,
                {send, <<"REJECTED EXTERNAL SKEY ANONYMOUS">>},
                {expect, <<"AUTH EXTERNAL " ?HEX_UID>>},
                {send, <<"REJECTED EXTERNAL SKEY ANONYMOUS">>},
                Anonymous,
                {send, <<"REJECTED EXTERNAL SKEY ANONYMOUS">>}
            ]}
        ]
    ].

%% "WaitingForReject. [...] Receive anything else: terminate auth conversation, disconnect":
%% at the first answer, and after a `CANCEL'.
unexpected_answer_instead_of_rejected(_Config) ->
    [
        ?assertEqual(
            {error, {auth_error, {unexpected_response, waiting_for_reject}}},
            connection(Script ++ [{send, Answer}, closed], #{dbus_auth_external => ?UID})
        )
     || Script <- [waiting_for(reject), waiting_for(reject_after_cancel)],
        Answer <- [?UNKNOWN, <<"ERROR">>, <<"DATA">>, <<"OK ", ?GUID/binary>>]
    ].

%% In every state, before the client writes and after. Which of the two fails is the kernel's
%% to say, and so is the reason: that it is the transport's is what matters.
server_closes_the_connection(Config) ->
    Ctx = (with_cookie(Config))#{dbus_auth_external => ?UID},
    [
        ?assertMatch(
            {State, {error, {auth_error, {transport_error, _}}}},
            {State, connection(Script ++ [close], Ctx)}
        )
     || State <- states(),
        Script <- [
            waiting_for(State),
            %% The line that has the client write is the last thing that the server does.
            before_the_client_writes(waiting_for(State)),
            waiting_for(State) ++ [{bytes, <<"REJEC">>}]
        ]
    ].

%% As above, with a server that is still there.
server_stalls(Config) ->
    Ctx = (with_cookie(Config))#{dbus_auth_external => ?UID},
    [
        ?assertEqual(
            {State, {error, {transport_error, timeout}}},
            {State, authentication(waiting_for(State) ++ Half ++ [closed], Ctx, ?SHORT)}
        )
     || State <- states(), Half <- [[], [{bytes, <<"REJEC">>}]]
    ].

%% There is always something to read, so a limit on each read is none. The second server does not
%% read, and the client is held by what it writes. The third has a line that never ends.
server_never_stops(_Config) ->
    [
        ?assertEqual(
            {Flood, {error, {transport_error, timeout}}},
            {Flood, authentication(external() ++ [Flood], #{dbus_auth_external => ?UID}, ?SHORT)}
        )
     || Flood <- [flood_and_read, flood, drip]
    ].

%% Once the time is up, an answer that is there already is not taken: a server that always has
%% one would not be stopped. This one is written before the client starts, with no time at all.
answer_after_the_limit(_Config) ->
    Case = self(),
    Script = [{send, <<"REJECTED">>}, {tell, Case}, {expect, <<"AUTH">>}, closed],
    Result = with_server(Script, fun(Address) ->
        on_transport(Address, fun(Transport) ->
            receive
                told -> dbus_auth_client_mech:try_auth(#{}, Transport, 0)
            after ?TIMEOUT -> ct:fail(no_answer)
            end
        end)
    end),
    ?assertEqual({error, {transport_error, timeout}}, Result).

line_too_long(Config) ->
    Ctx = (with_cookie(Config))#{dbus_auth_external => ?UID},
    [
        ?assertEqual(
            {State, {error, {auth_error, {protocol_error, line_too_long}}}},
            {State,
                connection(
                    waiting_for(State) ++ [{bytes, binary:copy(<<"A">>, 16384)}, closed], Ctx
                )}
        )
     || State <- states()
    ].

%%%
%%% Parts of a script
%%%
%%%   {send, Line}      the server writes this line
%%%   {bytes, Bytes}    ... writes this, which is no line
%%%   {expect, Line}    the next line of the client is this one
%%%   {expect, Fun}     ... is one that `Fun' takes
%%%   closed            the client closes, without another line
%%%   close             the server does
%%%   {tell, Pid}       ... says that it has come there, with the message `told'
%%%   flood_and_read    ... writes unknown commands until the client closes, and reads
%%%   flood             ... and does not read
%%%   drip              ... writes a line that never ends

%% The states of the client, "Client states" in the specification.
states() ->
    [reject, ok, data, ok_after_data, reject_after_cancel, unix_fd].

%% What brings the client to a state. It waits for the server there.
waiting_for(State) ->
    waiting_for(State, <<>>).

waiting_for(reject, _Others) ->
    [{expect, <<"AUTH">>}];
waiting_for(ok, Others) ->
    external(Others);
waiting_for(data, Others) ->
    cookie(Others);
waiting_for(ok_after_data, Others) ->
    cookie(Others) ++ challenge();
waiting_for(reject_after_cancel, Others) ->
    external(Others) ++ [{send, <<"ERROR">>}, {expect, <<"CANCEL">>}];
waiting_for(unix_fd, Others) ->
    external(Others) ++ [{send, <<"OK ", ?GUID/binary>>}, {expect, <<"NEGOTIATE_UNIX_FD">>}].

before_the_client_writes(Script) ->
    lists:droplast(Script).

anonymous() ->
    [{expect, <<"AUTH ANONYMOUS">>}, {send, <<"DATA">>}, {expect, <<"DATA">>}].

external() ->
    external(<<>>).

%% With the other mechanisms that the server offers.
external(Others) ->
    [
        {expect, <<"AUTH">>},
        {send, <<"REJECTED EXTERNAL ", Others/binary>>},
        {expect, <<"AUTH EXTERNAL " ?HEX_UID>>}
    ].

%% The client waits for `DATA' after this, as it has to for this mechanism.
cookie() ->
    cookie(<<>>).

cookie(Others) ->
    [
        {expect, <<"AUTH">>},
        {send, <<"REJECTED DBUS_COOKIE_SHA1 ", Others/binary>>},
        {expect, <<"AUTH DBUS_COOKIE_SHA1 " ?HEX_UID>>}
    ].

challenge() ->
    [
        {send, data(<<?COOKIE_CONTEXT " " ?COOKIE_ID " " ?SERVER_CHALLENGE>>)},
        {expect, fun answers_the_challenge/1}
    ].

data(Challenge) ->
    <<"DATA ", (binary:encode_hex(Challenge, lowercase))/binary>>.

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
    with_server(Script, fun(Address) -> connect(Address, AuthCtx) end).

%% The same, of `try_auth/3' alone, on a transport that is closed then.
authentication(Script, AuthCtx, Timeout) ->
    with_server(Script, fun(Address) ->
        on_transport(Address, fun(Transport) ->
            dbus_auth_client_mech:try_auth(AuthCtx, Transport, Timeout)
        end)
    end).

on_transport(Address, Fun) ->
    {ok, Transport} = dbus_transport:connect(Address),
    ok = dbus_transport:send(Transport, <<0>>),
    try
        Fun(Transport)
    after
        _ = dbus_transport:close(Transport)
    end.

with_server(Script, Fun) ->
    Path = tmp_path(),
    {ok, Listener} = socket:open(local, stream, default),
    Trap = process_flag(trap_exit, true),
    try
        ok = socket:bind(Listener, #{family => local, path => Path}),
        ok = socket:listen(Listener),
        {Server, Monitor} = spawn_monitor(fun() -> serve(Listener, Script) end),
        Address = #dbus_address{scheme = <<"unix">>, options = [{path, Path}]},
        Result = Fun(Address),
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
        {error, Reason} ->
            exit({expected, Expected, Reason});
        {Line, Rest} ->
            is_expected(Expected, Line) orelse exit({expected, Expected, Line}),
            follow(Script, Socket, Rest)
    end;
follow([{bytes, Bytes} | Script], Socket, Buffer) ->
    ok = socket:send(Socket, Bytes),
    follow(Script, Socket, Buffer);
follow([{tell, Pid} | Script], Socket, Buffer) ->
    Pid ! told,
    follow(Script, Socket, Buffer);
%% What the client may have written is not looked at.
follow([close], Socket, _Buffer) ->
    ok = socket:close(Socket);
follow([flood_and_read], Socket, Buffer) ->
    case socket:send(Socket, [?UNKNOWN, "\r\n"], [], ?TIMEOUT) of
        ok ->
            case line(Socket, Buffer) of
                {error, {_Closed, _}} -> ok;
                {<<"ERROR">>, Rest} -> follow([flood_and_read], Socket, Rest)
            end;
        {error, Reason} when Reason =/= timeout ->
            ok
    end;
follow([flood], Socket, _Buffer) ->
    until_closed(Socket, [?UNKNOWN, "\r\n"], 0);
follow([drip], Socket, _Buffer) ->
    until_closed(Socket, <<"A">>, 10);
follow([closed | Script], Socket, Buffer) ->
    case line(Socket, Buffer) of
        {error, {closed, <<>>}} -> follow(Script, Socket, <<>>);
        %% It closed with an answer it had not read.
        {error, {econnreset, <<>>}} -> follow(Script, Socket, <<>>);
        Other -> exit({expected, closed, Other})
    end.

until_closed(Socket, Bytes, Pause) ->
    case socket:send(Socket, Bytes, [], ?TIMEOUT) of
        ok ->
            timer:sleep(Pause),
            until_closed(Socket, Bytes, Pause);
        {error, timeout} ->
            %% The client was to close well before that.
            exit(client_still_there);
        {error, _Closed} ->
            ok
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
