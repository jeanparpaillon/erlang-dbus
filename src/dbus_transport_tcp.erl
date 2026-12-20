-module(dbus_transport_tcp).
-moduledoc """
TCP transport.

The transport owns no process: `connect/1` returns a connection handle and
every callback is a direct call on it. Reads are synchronous, because the
`dbus_transport` behaviour asks for it -- `recv/2` hands back no new state --
and because it lets `dbus_connection` run the authentication handshake inline,
only then handing the connection to its reader process.

The socket is a `m:socket` socket, not a `gen_tcp` one, so that this transport
and the unix one speak the same API. What `m:socket` does not have is
`gen_tcp`'s packet modes: it is a thin binding over the OS calls and hands over
whatever the kernel had. Framing is therefore done here, over a receive
buffer.

In `line` mode `recv/2` returns exactly one LF-terminated line, which is the
framing `dbus_sasl:parse/1` accepts; `set_mode(Conn, raw)` switches to
returning whatever has arrived. Both modes read through the same buffer, so
bytes read past the end of a line survive the switch -- a peer that sends its
first message in the same segment as `OK` loses nothing -- and a read cut short
by a timeout leaves its partial line where the next read will find it.

That buffer and the current mode live in a public ETS table created by
`connect/1` and carried in the handle. They cannot live in the caller instead,
since `recv/2` returns no state, nor in a process dictionary: the process that
authenticates is not the process that reads afterwards, so the bytes buffered
past `OK` would be stranded in the wrong process at exactly the handover. The
table is owned by the process that connected -- `dbus_connection` -- so it goes
away with it even if `close/1` is never reached.

Peeking (`socket:recv/4` with the `peek` flag) would avoid the buffer
altogether, and does not work here: peeked bytes stay in the socket, so the
descriptor remains readable and every wait for the rest of a half-arrived line
returns immediately, spinning.

The name of a host may have several addresses, and "if unset, the family is
unspecified": without `family`, those of both families are tried in turn, with
it, all those of that family. The IPv4 ones come first. `m:inet` does not give
the order the system prefers, and a server that listens on one family only is
found either way. When none answers, the reason is that of the first.

TCP cannot carry file descriptors at all, so `support_unix_fd/0` is `false` and
`NEGOTIATE_UNIX_FD` is never sent.
""".
-behaviour(dbus_transport).

-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    connect/1,
    support_unix_fd/0
]).

%% For `m:dbus_transport_nonce_tcp', which is this connect plus a nonce write.
-export([
    endpoint/1,
    connect/3
]).

-type family_opts() :: [inet | inet6].

%% `connect/1' takes no timeout and runs inside `dbus_connection:init/1', so
%% without one an unreachable host blocks the caller of `start_link/1' for the
%% kernel's full SYN retry period. It is for all the addresses of a host together:
%% what `dbus:start_link/2' says it may take does not depend on how many there are.
-define(CONNECT_TIMEOUT, 5000).

-spec connect(dbus_address()) ->
    {ok, socket:socket()}
    | {error, term()}.
connect(#dbus_address{scheme = <<"tcp">>} = Address) ->
    case endpoint(Address) of
        {ok, {Host, Port, FamilyOpts}} -> connect(Host, Port, FamilyOpts);
        {error, _} = E -> E
    end;
connect(#dbus_address{scheme = Scheme}) ->
    {error, {invalid_scheme, Scheme}}.

-doc """
Validate a `tcp` address and return what `connect/3` needs.

Exported so `nonce-tcp` -- the same connect plus a nonce write -- can reuse the
address rules instead of copying them.
""".
-spec endpoint(dbus_address()) ->
    {ok, {inet:hostname(), inet:port_number(), family_opts()}}
    | {error, not_connectable | term()}.
endpoint(#dbus_address{options = Opts}) ->
    ok = log_bind(Opts),
    case host(proplists:get_value(host, Opts)) of
        {ok, Host} -> endpoint_port(Host, Opts);
        {error, _} = E -> E
    end.

-doc """
Connect to an already validated endpoint.
""".
-spec connect(inet:hostname(), inet:port_number(), family_opts()) ->
    {ok, dbus_transport:socket()}
    | {error, term()}.
connect(Host, Port, FamilyOpts) ->
    case addresses(Host, domains(FamilyOpts)) of
        {ok, Addrs} -> connect_any(Addrs, Port, now_ms() + ?CONNECT_TIMEOUT);
        {error, _} = E -> E
    end.

-spec support_unix_fd() -> boolean().
support_unix_fd() -> false.

%%%
%%% Private
%%%

%% A literal has already been mapped to its own family by `infer_family/2'.
domains([]) -> [inet, inet6];
domains([Family]) -> [Family].

%% A name that one family does not have is no error as long as the other has it.
addresses(Host, Domains) ->
    Found = [{Domain, inet:getaddrs(Host, Domain)} || Domain <- Domains],
    case [{Domain, Addr} || {Domain, {ok, Addrs}} <- Found, Addr <- Addrs] of
        [] ->
            [{_Domain, Error} | _] = Found,
            Error;
        Addrs ->
            {ok, Addrs}
    end.

%% Each address has an equal share of the time that is left: one that never
%% answers does not take that of the next, and one that refuses at once leaves
%% it all.
connect_any([{Domain, Addr} | Rest], Port, Deadline) ->
    Timeout = max(0, Deadline - now_ms()) div (1 + length(Rest)),
    case open(Domain, Addr, Port, Timeout) of
        {ok, _} = Ok ->
            Ok;
        {error, Reason} = Error ->
            ?LOG_DEBUG("no connection to ~ts port ~b: ~p", [inet:ntoa(Addr), Port, Reason]),
            connect_rest(Rest, Port, Deadline, Error)
    end.

connect_rest([], _Port, _Deadline, Error) ->
    Error;
connect_rest(Rest, Port, Deadline, Error) ->
    case connect_any(Rest, Port, Deadline) of
        {ok, _} = Ok -> Ok;
        {error, _} -> Error
    end.

now_ms() ->
    erlang:monotonic_time(millisecond).

open(Domain, Addr, Port, Timeout) ->
    case socket:open(Domain, stream, tcp) of
        {ok, Sock} -> connect_socket(Sock, Domain, Addr, Port, Timeout);
        {error, _} = E -> E
    end.

connect_socket(Sock, Domain, Addr, Port, Timeout) ->
    ok = socket:setopt(Sock, {socket, keepalive}, true),
    Dest = #{family => Domain, addr => Addr, port => Port},
    case socket:connect(Sock, Dest, Timeout) of
        ok ->
            {ok, Sock};
        {error, Reason} ->
            %% A connect that timed out is still in progress in the kernel,
            %% and a socket that failed to connect cannot be retried, so it
            %% goes rather than being handed back with the error.
            _ = socket:close(Sock),
            {error, Reason}
    end.

endpoint_port(Host, Opts) ->
    case port(proplists:get_value(port, Opts)) of
        {ok, Port} -> endpoint_family(Host, Port, Opts);
        {error, _} = E -> E
    end.

endpoint_family(Host, Port, Opts) ->
    case family(proplists:get_value(family, Opts)) of
        {ok, FamilyOpts} -> {ok, {Host, Port, infer_family(Host, FamilyOpts)}};
        {error, _} = E -> E
    end.

%% "Addresses in which host is specified, and port is non-zero, are
%% connectable" -- anything else is a listen address, which is a normal thing
%% to find in a config. Reporting it lets dbus_connection move to the next
%% alternative rather than fail the whole address list.
host(undefined) -> {error, not_connectable};
host(Host) -> {ok, binary_to_list(Host)}.

port(undefined) ->
    {error, not_connectable};
port(Bin) ->
    try binary_to_integer(Bin) of
        0 -> {error, not_connectable};
        Port when Port > 0, Port =< 65535 -> {ok, Port};
        Port -> {error, {invalid_port, Port}}
    catch
        error:badarg -> {error, {invalid_port, Bin}}
    end.

%% "family: ipv4 or ipv6"; unset means unspecified, not "either is fine to
%% invent", so it stays out of the option list.
family(undefined) -> {ok, []};
family(<<"ipv4">>) -> {ok, [inet]};
family(<<"ipv6">>) -> {ok, [inet6]};
family(Family) -> {error, {invalid_family, Family}}.

%% A literal says which family it is, so it is not looked up in the other, where
%% it has no address -- an explicit `family' still wins.
infer_family(Host, []) ->
    case inet:parse_address(Host) of
        {ok, {_, _, _, _}} -> [inet];
        {ok, _} -> [inet6];
        {error, einval} -> []
    end;
infer_family(_Host, FamilyOpts) ->
    FamilyOpts.

%% `bind' names the address a *server* binds to and has no meaning for a
%% connect. Dropping it silently would make a mistyped address look like it
%% worked.
log_bind(Opts) ->
    case proplists:get_value(bind, Opts) of
        undefined ->
            ok;
        Bind ->
            ?LOG_DEBUG("ignoring listen-only parameter bind=~ts on connect", [Bind]),
            ok
    end.

%%%
%%% eunit
%%%
-ifdef(TEST).

%%% The contract these tests pin:
%%%
%%%   * an address that cannot be connected to -- no host, no port, port 0 --
%%%     is refused as `not_connectable' before any socket is opened, so the
%%%     caller can try the next alternative;
%%%   * `family' maps to the socket's domain, and an unknown value is an error
%%%     rather than a silent default;
%%%   * the name of a host stands for all its addresses, of both families
%%%     unless `family' says which: they are tried in turn, within one limit
%%%     of time, and the error is that of the first;
%%%   * what comes back is an ordinary connection, carrying bytes both ways
%%%     through `m:dbus_transport';
%%%   * TCP has no way to carry a file descriptor, so a non-empty descriptor
%%%     list is refused before anything is written, an empty one is
%%%     indistinguishable from `send/2', and `recv/2' answers with no
%%%     descriptors.

-define(LOOPBACK, {127, 0, 0, 1}).
-define(OTHER_LOOPBACK, {127, 0, 0, 2}).
-define(IPV6_LOOPBACK, {0, 0, 0, 0, 0, 0, 0, 1}).

addr(Options) ->
    #dbus_address{scheme = <<"tcp">>, options = Options}.

%%%
%%% Address validation -- no server involved
%%%

missing_host_test() ->
    ?assertEqual({error, not_connectable}, connect(addr([{port, <<"12345">>}]))).

missing_port_test() ->
    ?assertEqual({error, not_connectable}, connect(addr([{host, <<"127.0.0.1">>}]))).

port_zero_test() ->
    ?assertEqual(
        {error, not_connectable},
        connect(addr([{host, <<"127.0.0.1">>}, {port, <<"0">>}]))
    ).

no_options_test() ->
    ?assertEqual({error, not_connectable}, connect(addr([]))).

invalid_port_test_() ->
    [
        ?_assertMatch({error, {invalid_port, _}}, endpoint(addr(with_host([{port, P}]))))
     || P <- [<<"garbage">>, <<"12x">>, <<"-1">>, <<"70000">>, <<>>]
    ].

invalid_family_test() ->
    ?assertEqual(
        {error, {invalid_family, <<"ipx">>}},
        connect(addr(with_host([{port, <<"12345">>}, {family, <<"ipx">>}])))
    ).

%% Another scheme's options happen to parse; the module still refuses them.
wrong_scheme_test() ->
    Address = #dbus_address{
        scheme = <<"nonce-tcp">>,
        options = [{host, <<"127.0.0.1">>}, {port, <<"12345">>}]
    },
    ?assertMatch({error, {invalid_scheme, <<"nonce-tcp">>}}, connect(Address)).

family_test_() ->
    [
        ?_assertEqual(
            {ok, {"example.test", 12345, [inet]}},
            endpoint(addr([{host, <<"example.test">>}, {port, <<"12345">>}, {family, <<"ipv4">>}]))
        ),
        ?_assertEqual(
            {ok, {"example.test", 12345, [inet6]}},
            endpoint(addr([{host, <<"example.test">>}, {port, <<"12345">>}, {family, <<"ipv6">>}]))
        ),
        %% unset stays unset for a name...
        ?_assertEqual(
            {ok, {"example.test", 12345, []}},
            endpoint(addr([{host, <<"example.test">>}, {port, <<"12345">>}]))
        ),
        %% ... but a literal says which family it is. The `:' is escaped in a
        %% real address string; dbus_address hands over the decoded value.
        ?_assertEqual(
            {ok, {"::1", 12345, [inet6]}},
            endpoint(addr([{host, <<"::1">>}, {port, <<"12345">>}]))
        ),
        ?_assertEqual(
            {ok, {"127.0.0.1", 12345, [inet]}},
            endpoint(addr([{host, <<"127.0.0.1">>}, {port, <<"12345">>}]))
        )
    ].

%% Listen-only, accepted and ignored.
bind_is_ignored_test() ->
    ?assertEqual(
        {ok, {"127.0.0.1", 12345, [inet]}},
        endpoint(addr([{host, <<"127.0.0.1">>}, {port, <<"12345">>}, {bind, <<"0.0.0.0">>}]))
    ).

%%%
%%% Against a listening socket
%%%

roundtrip_test() ->
    with_listener(fun(Port, Listener) ->
        {ok, Conn} = dbus_transport:connect(addr(options(Port))),
        {ok, Peer} = socket:accept(Listener, 1000),

        ok = dbus_transport:send(Conn, <<0, "AUTH\r\n">>),
        ?assertEqual({ok, <<0, "AUTH\r\n">>}, socket:recv(Peer, 7, 1000)),

        ok = socket:send(Peer, <<"OK\r\n">>),
        ?assertEqual({ok, <<"OK\r\n">>, []}, dbus_transport:recv(Conn, 1000)),

        ?assertEqual(ok, dbus_transport:close(Conn)),
        _ = socket:close(Peer)
    end).

%%%
%%% The addresses of a host
%%%

%% The server listens on ::1 only, and nothing but the name says so.
ipv6_only_host_test() ->
    with_host_at([?IPV6_LOOPBACK], fun(Host) ->
        with_listener(?IPV6_LOOPBACK, fun(Port, Listener) ->
            assert_reached(named(Host, Port, []), Listener)
        end)
    end).

%% The host has an address in each family, and the server is not at the one that
%% is tried first.
next_family_test() ->
    with_host_at([?LOOPBACK, ?IPV6_LOOPBACK], fun(Host) ->
        ?assertEqual(
            {ok, [{inet, ?LOOPBACK}, {inet6, ?IPV6_LOOPBACK}]},
            addresses(Host, domains([]))
        ),
        with_listener(?IPV6_LOOPBACK, fun(Port, Listener) ->
            assert_reached(named(Host, Port, []), Listener),
            assert_reached(named(Host, Port, [{family, <<"ipv6">>}]), Listener),
            ?assertEqual(
                {error, econnrefused},
                connect(named(Host, Port, [{family, <<"ipv4">>}]))
            )
        end)
    end).

first_address_refuses_test() ->
    with_host_at([?OTHER_LOOPBACK, ?LOOPBACK], fun(Host) ->
        %% Or the server would be the first one tried, and this would prove nothing.
        ?assertEqual({ok, [?OTHER_LOOPBACK, ?LOOPBACK]}, inet:getaddrs(Host, inet)),
        with_listener(?LOOPBACK, fun(Port, Listener) ->
            assert_reached(named(Host, Port, []), Listener),
            assert_reached(named(Host, Port, [{family, <<"ipv4">>}]), Listener)
        end)
    end).

%% The first address never answers: it does not use up the time of the second. When
%% the second refuses, the error is still that of the first.
first_address_is_silent_test() ->
    Addrs = [{inet, ?OTHER_LOOPBACK}, {inet, ?LOOPBACK}],
    with_listener(?LOOPBACK, fun(Port, Listener) ->
        with_silent(?OTHER_LOOPBACK, Port, fun() ->
            {ok, Sock} = connect_any(Addrs, Port, now_ms() + 2000),
            {ok, Peer} = socket:accept(Listener, 1000),
            _ = socket:close(Peer),
            _ = socket:close(Sock),

            _ = socket:close(Listener),
            ?assertEqual({error, timeout}, connect_any(Addrs, Port, now_ms() + 200))
        end)
    end).

unknown_host_test() ->
    with_host_at([], fun(Host) ->
        ?assertEqual({error, nxdomain}, connect(named(Host, 12345, [])))
    end).

%% A descriptor has no way across a TCP connection: the send is refused and
%% nothing is written, while an empty list is the plain byte path.
unix_fd_test() ->
    with_listener(fun(Port, Listener) ->
        {ok, Conn} = dbus_transport:connect(addr(options(Port))),
        {ok, Peer} = socket:accept(Listener, 1000),
        ?assertNot(dbus_transport:support_unix_fd(Conn)),

        ?assertEqual(
            {error, unix_fd_not_supported},
            dbus_transport:send(Conn, <<"FD">>, [0])
        ),
        ?assertEqual({error, timeout}, socket:recv(Peer, 0, 100)),

        ok = dbus_transport:send(Conn, <<"DATA">>, []),
        ?assertEqual({ok, <<"DATA">>}, socket:recv(Peer, 4, 1000)),

        ok = dbus_transport:close(Conn),
        _ = socket:close(Peer)
    end).

%%%
%%% Helpers
%%%

with_host(Options) ->
    [{host, <<"127.0.0.1">>} | Options].

options(Port) ->
    [{host, <<"127.0.0.1">>}, {port, integer_to_binary(Port)}].

named(Host, Port, Options) ->
    addr([{host, list_to_binary(Host)}, {port, integer_to_binary(Port)} | Options]).

assert_reached(Address, Listener) ->
    {ok, Sock} = connect(Address),
    {ok, Peer} = socket:accept(Listener, 1000),
    ok = socket:send(Sock, <<"DATA">>),
    ?assertEqual({ok, <<"DATA">>}, socket:recv(Peer, 4, 1000)),
    _ = socket:close(Peer),
    _ = socket:close(Sock),
    ok.

%% A name that this VM alone knows, and looks up nowhere else: what `localhost' stands
%% for is the machine's to say.
with_host_at(Addrs, Fun) ->
    Host = "bus.test",
    Lookup = inet_db:res_option(lookup),
    ok = inet_db:set_lookup([file]),
    _ = [ok = inet_db:add_host(Addr, [Host]) || Addr <- Addrs],
    try
        Fun(Host)
    after
        _ = [inet_db:del_host(Addr) || Addr <- Addrs],
        ok = inet_db:set_lookup(Lookup)
    end.

with_listener(Fun) ->
    with_listener(?LOOPBACK, Fun).

with_listener(Addr, Fun) ->
    Listener = listen(Addr, 0, 5),
    {ok, #{port := Port}} = socket:sockname(Listener),
    try
        Fun(Port, Listener)
    after
        _ = socket:close(Listener)
    end.

listen(Addr, Port, Backlog) ->
    Family = family_of(Addr),
    {ok, Listener} = socket:open(Family, stream, tcp),
    ok = socket:bind(Listener, #{family => Family, addr => Addr, port => Port}),
    ok = socket:listen(Listener, Backlog),
    Listener.

family_of(Addr) when tuple_size(Addr) =:= 4 -> inet;
family_of(_Addr) -> inet6.

%% The kernel does not answer a connection that the queue of the listener has no room
%% for, as a firewall that drops it.
with_silent(Addr, Port, Fun) ->
    Listener = listen(Addr, Port, 0),
    Waiting = fill(Addr, Port),
    try
        Fun()
    after
        _ = [socket:close(Sock) || Sock <- [Listener | Waiting]]
    end.

fill(Addr, Port) ->
    case open(family_of(Addr), Addr, Port, 100) of
        {ok, Sock} -> [Sock | fill(Addr, Port)];
        {error, timeout} -> []
    end.
-endif.
