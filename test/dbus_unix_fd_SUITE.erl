-module(dbus_unix_fd_SUITE).
-moduledoc """
End-to-end Unix file-descriptor passing, against a real `dbus-daemon`.

A `socketpair` proves the `sendmsg'/`recvmsg' code round-trips a number; it
cannot prove the flip of `dbus_transport_unix:support_unix_fd/0` was safe. That
takes a peer that negotiates: the descriptor has to survive `NEGOTIATE_UNIX_FD`,
the `UNIX_FDS` header the daemon rewrites as it forwards, and the daemon's own
`SCM_RIGHTS` hop -- and it still has to name the same open file at the far end.

Two groups, one suite:

  * `unix' runs against the ambient session bus and is the positive case;
  * `tcp' runs against a private `dbus-daemon' listening on `127.0.0.1'.
    `dbus-daemon' refuses `NEGOTIATE_UNIX_FD' there, and the transport never
    offers it, so the case is that the connection authenticates normally with
    `agree_unix_fd = false'.

Both groups skip rather than fail when what they need is absent: no session bus,
no `dbus-daemon' on `PATH', no `/proc' to identify a descriptor through.
""".

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    suite/0,
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2
]).

-export([
    unix_fd_is_negotiated/1,
    descriptor_survives_the_bus/1,
    descriptors_are_not_leaked/1,
    signal_carries_a_descriptor/1,
    rpc_leaves_no_descriptor_open/1,
    rpc_gives_the_descriptor_of_a_reply/1,
    killed_callers_leave_no_descriptor_open/1,
    proxies_leave_no_descriptor_open/1,
    unix_fd_is_not_negotiated/1,
    descriptors_are_refused/1
]).

%% Long enough that a busy machine is not a failure, short enough that a
%% message which will never arrive does not eat the timetrap.
-define(RECV_TIMEOUT, 5000).

-define(ECHO_PATH, <<"/org/erlang/dbus/FdEcho">>).
-define(ECHO_IFACE, <<"org.erlang.dbus.FdEcho">>).
-define(ECHO_MEMBER, <<"Echo">>).
-define(HANDED_MEMBER, <<"Handed">>).

-define(BUS_NAME, <<"org.freedesktop.DBus">>).
-define(BUS_PATH, <<"/org/freedesktop/DBus">>).

suite() ->
    [{timetrap, {seconds, 60}}].

all() ->
    [{group, unix}, {group, tcp}].

groups() ->
    [
        {unix, [sequence], [
            unix_fd_is_negotiated,
            descriptor_survives_the_bus,
            descriptors_are_not_leaked,
            signal_carries_a_descriptor,
            rpc_leaves_no_descriptor_open,
            rpc_gives_the_descriptor_of_a_reply,
            killed_callers_leave_no_descriptor_open,
            proxies_leave_no_descriptor_open
        ]},
        {tcp, [sequence], [
            unix_fd_is_not_negotiated,
            descriptors_are_refused
        ]}
    ].

%% Both the identity check and the leak check read `/proc/self/fd', and the
%% descriptors are closed through a NIF: without either there is nothing to
%% assert, which is a skip rather than a failure.
init_per_suite(Config) ->
    case {fd_identity_works(), nif_loaded()} of
        {true, true} -> Config;
        {false, _} -> {skip, "no /proc/self/fd: cannot identify a descriptor"};
        {_, false} -> {skip, "dbus_fd NIF not loaded"}
    end.

end_per_suite(_Config) ->
    ok.

init_per_group(unix, Config) ->
    case session_bus_address() of
        {ok, Address} -> [{address, Address} | Config];
        error -> {skip, "no unix: address in DBUS_SESSION_BUS_ADDRESS"}
    end;
init_per_group(tcp, Config) ->
    case os:find_executable("dbus-daemon") of
        false -> {skip, "dbus-daemon not found in PATH"};
        Exe -> start_tcp_daemon(Exe, Config)
    end.

end_per_group(tcp, Config) ->
    stop_tcp_daemon(?config(daemon, Config));
end_per_group(_Group, _Config) ->
    ok.

%%%
%%% unix
%%%

%% The whole point of the flip, read off the wire rather than off the record:
%% the client offers `NEGOTIATE_UNIX_FD' and `dbus-daemon' answers
%% `AGREE_UNIX_FD'.
unix_fd_is_negotiated(Config) ->
    {Result, Sent, Received} = traced_auth(?config(address, Config)),
    ?assertMatch({ok, #dbus_auth{agree_unix_fd = true}}, Result),
    ?assert(contains(Sent, <<"NEGOTIATE_UNIX_FD">>)),
    ?assert(contains(Received, <<"AGREE_UNIX_FD">>)).

%% A descriptor across the bus and back. What is compared is the *file*, not
%% the number: `SCM_RIGHTS' installs a new descriptor in the receiving process
%% every hop, so the number is expected to differ while `st_dev'/`st_ino' are
%% expected not to.
descriptor_survives_the_bus(Config) ->
    Address = ?config(address, Config),
    with_descriptor(fun(Fd) ->
        Identity = fd_identity(Fd),
        Echoed = echo_through_bus(Address, Fd),
        try
            ?assertNotEqual(Fd, Echoed),
            ?assertEqual(Identity, fd_identity(Echoed))
        after
            ok = dbus_fd:close(Echoed)
        end
    end).

%% Everything the round trip opens is closed again: the descriptors the two
%% connections received, the sockets they run on, and the descriptor that
%% travelled. Run twice, because a leak of one per round trip is the shape a
%% single run cannot tell from a baseline that was never stable.
descriptors_are_not_leaked(Config) ->
    Address = ?config(address, Config),
    Before = open_fd_count(),
    lists:foreach(
        fun(_) ->
            with_descriptor(fun(Fd) ->
                Echoed = echo_through_bus(Address, Fd),
                ok = dbus_fd:close(Echoed)
            end)
        end,
        lists:seq(1, 2)
    ),
    ?assertEqual(Before, settled_fd_count(Before)).

%% A signal carries descriptors as a call does: on `#dbus_message.fds' of what
%% `dbus_signal:build/5' built. One hop, where the echo is two, and the same
%% check at the far end -- the file, not the number.
signal_carries_a_descriptor(Config) ->
    Address = ?config(address, Config),
    with_descriptor(fun(Fd) ->
        Identity = fd_identity(Fd),
        Handed = signal_through_bus(Address, Fd),
        try
            ?assertNotEqual(Fd, Handed),
            ?assertEqual(Identity, fd_identity(Handed))
        after
            ok = dbus_fd:close(Handed)
        end
    end).

%% `dbus_rpc:call/2' returns the body of the reply, here an index and nothing it
%% could be resolved in. Both ends are in this VM, so what either leaves open is
%% counted. The first call is made before counting: it is not the one that opens
%% what is opened once.
rpc_leaves_no_descriptor_open(Config) ->
    with_echo(?config(address, Config), fun(Conn, Call) ->
        {ok, 0} = dbus_rpc:call(Conn, Call),
        Before = open_fd_count(),
        ?assertEqual([{ok, 0}], lists:usort([dbus_rpc:call(Conn, Call) || _ <- lists:seq(1, 20)])),
        ?assertEqual(Before, settled_fd_count(Before))
    end).

rpc_gives_the_descriptor_of_a_reply(Config) ->
    with_echo(?config(address, Config), fun(Conn, #dbus_message{fds = [Fd]} = Call) ->
        {ok, Reply} = dbus_rpc:call_message(Conn, Call),
        [Index] = dbus_message:get_args(Reply),
        {ok, Echoed} = dbus_message:fd(Index, Reply),
        try
            ?assertNotEqual(Fd, Echoed),
            ?assertEqual(fd_identity(Fd), fd_identity(Echoed))
        after
            ok = dbus_fd:close(Echoed)
        end
    end).

%% The caller is killed once the service has its call, and the reply comes after. The
%% call behind it is answered on the same way, so the lost reply has been handled
%% when that answer is here.
killed_callers_leave_no_descriptor_open(Config) ->
    Address = ?config(address, Config),
    {ok, A} = dbus_connection:start_link([Address]),
    {ok, B} = dbus_connection:start_link([Address]),
    ok = dbus_connection:export(B, ?ECHO_PATH),
    AName = hello(A),
    BName = hello(B),
    try
        with_descriptor(fun(Fd) ->
            Call = fd_call(BName, 0),
            Round = fun() ->
                {Caller, Monitor} = spawn_monitor(fun() ->
                    dbus_rpc:call_message(A, Call#dbus_message{fds = [Fd]}, infinity)
                end),
                Received = expect_call(B, ?ECHO_MEMBER),
                exit(Caller, kill),
                receive
                    {'DOWN', Monitor, process, Caller, Reason} -> ?assertEqual(killed, Reason)
                end,
                {ok, Relayed} = dbus_message:fd(0, Received),
                Return = dbus_method_return:build(Received, [unix_fd], [0]),
                ok = dbus_connection:reply(B, Received, Return#dbus_message{fds = [Relayed]}),
                ok = dbus_fd:close(Relayed),
                ok = dbus_fd:close(echo_through_bus(A, AName, B, BName, Fd))
            end,
            _ = Round(),
            Before = open_fd_count(),
            [Round() || _ <- lists:seq(1, 20)],
            ?assertEqual(Before, open_fd_count())
        end)
    after
        dbus_connection:stop(B),
        dbus_connection:stop(A)
    end.

%% Two objects on one connection, that know nothing of descriptors. They get one with
%% a call they refuse, and both get one with each signal. The bus keeps the order of
%% `A', so the signals have come when the call behind them is answered, and each
%% proxy has closed what it got when it answers `sync'.
proxies_leave_no_descriptor_open(Config) ->
    Address = ?config(address, Config),
    {ok, A} = dbus_connection:start_link([Address]),
    {ok, B} = dbus_connection:start_link([Address]),
    _AName = hello(A),
    BName = hello(B),
    Proxies = [
        begin
            {ok, Proxy} = dbus_proxy:start_link(dbus_export_object, Path, B, []),
            Proxy
        end
     || Path <- [?ECHO_PATH, <<"/other">>]
    ],
    try
        with_descriptor(fun(Fd) ->
            Call = fd_call(BName, 0),
            Signal = dbus_signal:build(
                ?ECHO_PATH, ?ECHO_IFACE, ?HANDED_MEMBER, {[unix_fd], [0]}, [{destination, BName}]
            ),
            Round = fun() ->
                {ok, _} = dbus_connection:send(A, Signal#dbus_message{fds = [Fd]}),
                {error, {?DBUS_ERROR_UNKNOWN_METHOD, _}} =
                    dbus_rpc:call(A, Call#dbus_message{fds = [Fd]}),
                [ok = dbus_proxy:call(Proxy, sync) || Proxy <- Proxies]
            end,
            _ = Round(),
            Before = open_fd_count(),
            [Round() || _ <- lists:seq(1, 20)],
            ?assertEqual(Before, open_fd_count())
        end)
    after
        [dbus_proxy:stop(Proxy) || Proxy <- Proxies],
        dbus_connection:stop(B),
        dbus_connection:stop(A)
    end.

%%%
%%% tcp
%%%

%% `dbus_transport_tcp:support_unix_fd/0' is `false', so the command is never
%% written -- the daemon, which refuses it on TCP, is never asked. What the
%% case pins is that this costs nothing: authentication completes and the
%% connection is usable.
unix_fd_is_not_negotiated(Config) ->
    {Result, Sent, Received} = traced_auth(?config(address, Config)),
    ?assertMatch({ok, #dbus_auth{agree_unix_fd = false}}, Result),
    {ok, #dbus_auth{guid = Guid}} = Result,
    ?assert(is_binary(Guid)),
    ?assertNot(contains(Sent, <<"NEGOTIATE_UNIX_FD">>)),
    ?assertNot(contains(Received, <<"AGREE_UNIX_FD">>)).

%% The other half of the same connection: it works normally, and a message
%% carrying a descriptor is refused before anything is written.
descriptors_are_refused(Config) ->
    Address = ?config(address, Config),
    {ok, Conn} = dbus_connection:start_link([Address]),
    try
        Name = hello(Conn),
        ?assert(is_binary(Name)),
        with_descriptor(fun(Fd) ->
            Call = fd_call(Name, 0),
            ?assertEqual(
                {error, unix_fd_not_negotiated},
                dbus_connection:send(Conn, Call#dbus_message{fds = [Fd]})
            ),
            %% Refused, not spent: the descriptor is still ours and still open.
            ?assertMatch({_, _}, fd_identity(Fd))
        end)
    after
        dbus_connection:stop(Conn)
    end.

%%%
%%% The round trip
%%%

%% Two connections to the same bus, both owned by this process. `A' sends a
%% method call whose single `h' points at `Fd'; `B' receives it and answers
%% with the descriptor it was handed, which `A' gets back as a third number.
%% `B' closes its own copy -- the reply gave the daemon a duplicate, not the
%% descriptor.
echo_through_bus(Address, Fd) ->
    {ok, A} = dbus_connection:start_link([Address]),
    try
        AName = hello(A),
        {ok, B} = dbus_connection:start_link([Address]),
        try
            %% What `B' is waited on for is an incoming *call*, which reaches
            %% the process that exported its path and nobody else.
            ok = dbus_connection:export(B, ?ECHO_PATH),
            BName = hello(B),
            echo_through_bus(A, AName, B, BName, Fd)
        after
            dbus_connection:stop(B)
        end
    after
        dbus_connection:stop(A)
    end.

echo_through_bus(A, AName, B, BName, Fd) ->
    Call = fd_call(BName, 0),
    {ok, _} = dbus_connection:send(A, Call#dbus_message{fds = [Fd]}),

    Received = expect_call(B, ?ECHO_MEMBER),
    ?assertEqual(0, Received#dbus_message.body),
    {ok, Relayed} = dbus_message:fd(0, Received),
    ?assertNotEqual(Fd, Relayed),

    try
        Return = fd_return(AName, dbus_message:get_serial(Received)),
        {ok, _} = dbus_connection:send(B, Return#dbus_message{fds = [Relayed]})
    after
        %% Sent or not, this copy is ours: `sendmsg(2)' gave the daemon a
        %% duplicate of the open file description, not this number.
        ok = dbus_fd:close(Relayed)
    end,

    Echo = expect_return(A),
    ?assertEqual(0, Echo#dbus_message.body),
    {ok, Echoed} = dbus_message:fd(0, Echo),
    Echoed.

%% The same, for a caller that waits in `dbus_rpc': the process that answers is
%% another one. `Fun' gets the connection to call on, and the call.
with_echo(Address, Fun) ->
    {ok, A} = dbus_connection:start_link([Address]),
    {ok, B} = dbus_connection:start_link([Address]),
    try
        _AName = hello(A),
        BName = hello(B),
        Case = self(),
        Server = spawn_link(fun() ->
            ok = dbus_connection:export(B, ?ECHO_PATH),
            Case ! {serving, self()},
            echo_loop(B)
        end),
        receive
            {serving, Server} -> ok
        end,
        with_descriptor(fun(Fd) ->
            Call = fd_call(BName, 0),
            Fun(A, Call#dbus_message{fds = [Fd]})
        end),
        unlink(Server),
        exit(Server, kill)
    after
        dbus_connection:stop(B),
        dbus_connection:stop(A)
    end.

echo_loop(Conn) ->
    receive
        {dbus, Conn, method_call, _Serial, Call} ->
            {ok, Relayed} = dbus_message:fd(0, Call),
            Return = dbus_method_return:build(Call, [unix_fd], [0]),
            ok = dbus_connection:reply(Conn, Call, Return#dbus_message{fds = [Relayed]}),
            ok = dbus_fd:close(Relayed),
            echo_loop(Conn)
    end.

%% `A' emits, `B' receives. The signal is addressed to `B', which therefore
%% needs no match rule, only a subscriber: the subscription is a cast made
%% before `Hello', so it is in place before `B' has a name to be reached at.
signal_through_bus(Address, Fd) ->
    {ok, A} = dbus_connection:start_link([Address]),
    try
        _AName = hello(A),
        {ok, B} = dbus_connection:start_link([Address]),
        try
            ok = dbus_connection:subscribe(B),
            BName = hello(B),
            Signal = dbus_signal:build(
                ?ECHO_PATH, ?ECHO_IFACE, ?HANDED_MEMBER, {[unix_fd], [0]}, [{destination, BName}]
            ),
            {ok, _} = dbus_connection:send(A, Signal#dbus_message{fds = [Fd]}),
            Received = recv_dbus(B, fun(Type, Msg) ->
                Type =:= signal andalso is_call_of(?HANDED_MEMBER, Msg)
            end),
            {ok, Handed} = dbus_message:fd(dbus_message:get_body(Received), Received),
            Handed
        after
            dbus_connection:stop(B)
        end
    after
        dbus_connection:stop(A)
    end.

hello(Conn) ->
    Call = method_call(?BUS_NAME, ?BUS_PATH, ?BUS_NAME, <<"Hello">>),
    {ok, _} = dbus_connection:send(Conn, Call),
    Msg = expect_return(Conn),
    Msg#dbus_message.body.

%%%
%%% Messages
%%%

method_call(Destination, Path, Interface, Member) ->
    #dbus_message{
        header = #dbus_header{
            type = ?TYPE_METHOD_CALL,
            fields = [
                {?FIELD_PATH, #dbus_variant{type = object_path, value = Path}},
                {?FIELD_INTERFACE, #dbus_variant{type = string, value = Interface}},
                {?FIELD_MEMBER, #dbus_variant{type = string, value = Member}},
                {?FIELD_DESTINATION, #dbus_variant{type = string, value = Destination}}
            ]
        }
    }.

%% A body of one `h'. The value is an index into `#dbus_message.fds', never a
%% descriptor, so it is 0 whatever number the caller is passing.
fd_call(Destination, Index) ->
    Call = method_call(Destination, ?ECHO_PATH, ?ECHO_IFACE, ?ECHO_MEMBER),
    Call#dbus_message{body_sig = [unix_fd], body = [Index]}.

fd_return(Destination, ReplySerial) ->
    #dbus_message{
        header = #dbus_header{
            type = ?TYPE_METHOD_RETURN,
            fields = [
                {?FIELD_REPLY_SERIAL, #dbus_variant{type = uint32, value = ReplySerial}},
                {?FIELD_DESTINATION, #dbus_variant{type = string, value = Destination}}
            ]
        },
        body_sig = [unix_fd],
        body = [0]
    }.

%%%
%%% Receiving
%%%

%% Both connections deliver `{dbus, Conn, Type, Serial, Message}' into this one
%% mailbox, so `Conn' is bound in the pattern: the selective receive leaves the
%% other connection's messages queued rather than discarding them. `Type' is
%% the atom the connection already decoded. `NameAcquired' and anything else
%% the bus volunteers is skipped -- what is waited for is named by the
%% predicate.
recv_dbus(Conn, Pred) ->
    receive
        {dbus, Conn, Type, _Serial, Msg} ->
            case Pred(Type, Msg) of
                true -> Msg;
                false -> recv_dbus(Conn, Pred)
            end
    after ?RECV_TIMEOUT ->
        ct:fail(no_matching_dbus_message)
    end.

%% `send/2' hands back the serial it allocated, but nothing here needs it: a
%% reply reaches the process that made the call, and only for a serial the
%% connection allocated to it. Nothing here has two calls outstanding on one
%% connection, so the type is the whole of the correlation.
expect_return(Conn) ->
    Msg = recv_dbus(Conn, fun(Type, _) -> is_reply(Type) end),
    case dbus_message:get_type(Msg) of
        error ->
            ct:fail({dbus_error, dbus_message:find_field(?FIELD_ERROR_NAME, Msg)});
        _ ->
            Msg
    end.

expect_call(Conn, Member) ->
    recv_dbus(Conn, fun(Type, Msg) -> Type =:= method_call andalso is_call_of(Member, Msg) end).

is_reply(method_return) -> true;
is_reply(error) -> true;
is_reply(_Type) -> false.

%% Of a signal as of a call: `MEMBER' is the name of either.
is_call_of(Member, Msg) ->
    dbus_message:find_field(?FIELD_MEMBER, Msg) =:= Member.

%%%
%%% The auth conversation, traced
%%%

%% Authentication runs in the calling process, so tracing it catches the whole
%% conversation and nothing else. The tracer has to be a *different* process:
%% a process is excluded from its own call trace, so tracing `self()' to
%% `self()' delivers nothing at all -- and an empty trace makes every one of
%% these assertions pass or fail for the wrong reason.
traced_auth(Address) ->
    {ok, Conn} = dbus_transport:connect(Address),
    try
        ok = dbus_transport:send(Conn, <<0>>),
        Tracer = trace_on(),
        Result = dbus_auth_client_mech:try_auth(#{}, Conn),
        {Sent, Received} = trace_off(Tracer),
        {Result, Sent, Received}
    after
        _ = dbus_transport:close(Conn)
    end.

trace_on() ->
    Tracer = spawn_link(fun() -> collect_trace([], []) end),
    _ = erlang:trace_pattern({dbus_transport, send_within, 3}, true, [local]),
    _ = erlang:trace_pattern({dbus_transport, recv, 2}, [{'_', [], [{return_trace}]}], [local]),
    _ = erlang:trace(self(), true, [call, {tracer, Tracer}]),
    Tracer.

trace_off(Tracer) ->
    _ = erlang:trace(self(), false, [call]),
    _ = erlang:trace_pattern({dbus_transport, send_within, 3}, false, [local]),
    _ = erlang:trace_pattern({dbus_transport, recv, 2}, false, [local]),
    %% Trace messages are ordinary messages sent by the traced process to the
    %% tracer, so this request cannot overtake the ones already sent.
    Tracer ! {self(), flush},
    receive
        {Tracer, Sent, Received} -> {Sent, Received}
    after ?RECV_TIMEOUT ->
        ct:fail(trace_not_collected)
    end.

collect_trace(Sent, Received) ->
    receive
        {trace, _Pid, call, {dbus_transport, send_within, [_Conn, Data, _Timeout]}} ->
            collect_trace([iolist_to_binary(Data) | Sent], Received);
        {trace, _Pid, return_from, {dbus_transport, recv, 2}, {ok, Data, _Fds}} ->
            collect_trace(Sent, [Data | Received]);
        {From, flush} ->
            From ! {self(), join(Sent), join(Received)};
        _Other ->
            collect_trace(Sent, Received)
    end.

join(Reversed) ->
    iolist_to_binary(lists:reverse(Reversed)).

contains(Haystack, Needle) ->
    binary:match(Haystack, Needle) =/= nomatch.

%%%
%%% Descriptors
%%%

%% `socket:getopt/2' is the one way to obtain a descriptor from Erlang, so the
%% file that travels is a socket. The number stays owned by `Sock' -- only the
%% copies the bus hands back are closed here.
with_descriptor(Fun) ->
    {ok, Sock} = socket:open(local, stream, default),
    try
        {ok, Fd} = socket:getopt(Sock, {otp, fd}),
        Fun(Fd)
    after
        _ = socket:close(Sock)
    end.

%% `stat(2)' through `/proc/self/fd/<n>' follows the magic link to the open
%% file itself, so this is `st_dev'/`st_ino' of what the descriptor names --
%% the only thing that is the same on both sides of a `SCM_RIGHTS' hop.
fd_identity(Fd) ->
    Path = "/proc/self/fd/" ++ integer_to_list(Fd),
    case file:read_file_info(Path) of
        {ok, #file_info{major_device = Dev, inode = Inode}} -> {Dev, Inode};
        {error, Reason} -> ct:fail({fd_identity, Fd, Reason})
    end.

fd_identity_works() ->
    {ok, Sock} = socket:open(local, stream, default),
    try
        {ok, Fd} = socket:getopt(Sock, {otp, fd}),
        Path = "/proc/self/fd/" ++ integer_to_list(Fd),
        case file:read_file_info(Path) of
            {ok, #file_info{}} -> true;
            {error, _} -> false
        end
    after
        _ = socket:close(Sock)
    end.

nif_loaded() ->
    try dbus_fd:close(16#7FFFFFFE) of
        _ -> true
    catch
        error:nif_library_not_loaded -> false
    end.

open_fd_count() ->
    {ok, Names} = file:list_dir("/proc/self/fd"),
    length(Names).

%% A socket the test closed is not always gone from `/proc/self/fd' the
%% instant the closing call returns -- the daemon side of the connection and
%% OTP's own teardown both run elsewhere. A leak does not settle, so waiting
%% for the baseline is not the same as accepting one.
settled_fd_count(Baseline) ->
    settled_fd_count(Baseline, 50).

settled_fd_count(_Baseline, 0) ->
    open_fd_count();
settled_fd_count(Baseline, Retries) ->
    case open_fd_count() of
        Baseline ->
            Baseline;
        _Other ->
            timer:sleep(100),
            settled_fd_count(Baseline, Retries - 1)
    end.

%%%
%%% Buses
%%%

session_bus_address() ->
    case os:getenv("DBUS_SESSION_BUS_ADDRESS") of
        false -> error;
        Value -> address_of_scheme(<<"unix">>, iolist_to_binary(Value))
    end.

address_of_scheme(Scheme, Binary) ->
    try dbus_address:parse(Binary) of
        {ok, Addresses} ->
            case [A || #dbus_address{scheme = S} = A <- Addresses, S =:= Scheme] of
                [Address | _] -> {ok, Address};
                [] -> error
            end;
        {error, _} ->
            error
    catch
        _:_ -> error
    end.

%% A bus of our own: nothing on this machine listens on TCP by default, and
%% `EXTERNAL' cannot work there -- no credentials ride along with the socket --
%% so the daemon is told to offer `DBUS_COOKIE_SHA1' and nothing else.
%%
%% AppArmor mediation is turned off with it. A `dbus-daemon' built against
%% libapparmor asks the kernel for the peer's confinement as it accepts, which
%% only works on a `AF_UNIX' socket; over TCP the query fails with `EPROTONOSUPPORT'
%% and the daemon drops the connection before a byte of SASL is read
%% ("Unable to set up new connection: Failed to get AppArmor confinement
%% information of socket peer"), which reaches the client as `econnreset'.
start_tcp_daemon(Exe, Config) ->
    ConfigFile = filename:join(?config(priv_dir, Config), "tcp-session.conf"),
    ok = file:write_file(ConfigFile, daemon_config()),
    Port = open_port(
        {spawn_executable, Exe},
        [
            {args, ["--config-file=" ++ ConfigFile, "--print-address", "--nofork"]},
            binary,
            exit_status,
            stderr_to_stdout,
            {line, 4096}
        ]
    ),
    %% Its pid, and not the port: the port closes with this process, which has ended
    %% when `end_per_group/2' runs, and the daemon does not stop with it.
    Daemon = erlang:port_info(Port, os_pid),
    case daemon_address(Port) of
        {ok, Address} ->
            [{address, Address}, {daemon, Daemon} | Config];
        {error, Reason} ->
            stop_tcp_daemon(Daemon),
            {skip, lists:flatten(io_lib:format("no tcp dbus-daemon: ~p", [Reason]))}
    end.

daemon_address(Port) ->
    receive
        {Port, {data, {eol, Line}}} ->
            case address_of_scheme(<<"tcp">>, Line) of
                {ok, Address} -> {ok, Address};
                error -> daemon_address(Port)
            end;
        {Port, {data, _Partial}} ->
            daemon_address(Port);
        {Port, {exit_status, Status}} ->
            {error, {exit_status, Status}}
    after 10000 ->
        {error, timeout}
    end.

stop_tcp_daemon(undefined) ->
    ok;
stop_tcp_daemon({os_pid, OsPid}) ->
    _ = os:cmd("kill " ++ integer_to_list(OsPid)),
    ok.

daemon_config() ->
    <<
        "<!DOCTYPE busconfig PUBLIC \"-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN\"\n"
        " \"http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd\">\n"
        "<busconfig>\n"
        "  <type>session</type>\n"
        "  <listen>tcp:host=127.0.0.1,bind=127.0.0.1,port=0,family=ipv4</listen>\n"
        "  <apparmor mode=\"disabled\"/>\n"
        "  <auth>DBUS_COOKIE_SHA1</auth>\n"
        "  <policy context=\"default\">\n"
        "    <allow send_destination=\"*\" eavesdrop=\"true\"/>\n"
        "    <allow eavesdrop=\"true\"/>\n"
        "    <allow own=\"*\"/>\n"
        "  </policy>\n"
        "</busconfig>\n"
    >>.
