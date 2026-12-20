-module(dbus_bus).
-moduledoc """
What an application asks of the bus itself: names, and the signals to receive.

The functions take the proxy of the bus, which `dbus:get_proxy/1` gives for a connection that
`m:dbus` made:

```erlang
Bus = dbus:get_proxy(session),
{ok, primary_owner} = dbus_bus:request_name(Bus, <<"com.example.Printer">>),
ok = dbus_bus:add_match(Bus, [{type, signal}, {interface, <<"com.example.Scanner">>}]).
```

- `request_name/2,3` and `release_name/2`: the names that others call this connection by;
- `add_match/2` and `remove_match/2`: the signals that the bus sends to it;
- `unique_name/1`: the name that it has in any case.

Names and rules are the connection's, and go with it. None of these functions can be called by a
process that is the proxy of the bus, and any other process can.

This module does not call the methods of other applications, which `m:dbus_rpc` does, nor receive
their signals, which go to each process that called `dbus_connection:subscribe/1` and to each
`m:dbus_proxy`. A method of the bus that has no function here, such as `ListNames`, is called with
`m:dbus_rpc` as any other, on `org.freedesktop.DBus`.
""".
-include_lib("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-behaviour(dbus_proxy).

-export([
    start_link/2,
    request_name/2,
    request_name/3,
    release_name/2,
    unique_name/1,
    add_match/2,
    remove_match/2
]).

-export([
    init/2,
    handle_dbus_method_call/2,
    handle_dbus_method_return/2,
    handle_dbus_error/2,
    handle_dbus_signal/2,
    handle_call/3
]).

-define(PATH, <<"/org/freedesktop/DBus">>).
-define(INTERFACE, <<"org.freedesktop.DBus">>).
-define(SERVICE_DBUS, <<"org.freedesktop.DBus">>).
-define(MEMBER_HELLO, <<"Hello">>).
-define(MEMBER_REQUEST_NAME, <<"RequestName">>).
-define(MEMBER_RELEASE_NAME, <<"ReleaseName">>).
-define(MEMBER_ADD_MATCH, <<"AddMatch">>).
-define(MEMBER_REMOVE_MATCH, <<"RemoveMatch">>).

-define(DBUS_NAME_FLAG_ALLOW_REPLACEMENT, 1).
-define(DBUS_NAME_FLAG_REPLACE_EXISTING, 2).
-define(DBUS_NAME_FLAG_DO_NOT_QUEUE, 4).

%% The replies of `RequestName', named and numbered as the table of the
%% specification has them.
-define(DBUS_REQUEST_NAME_REPLY_PRIMARY_OWNER, 1).
-define(DBUS_REQUEST_NAME_REPLY_IN_QUEUE, 2).
-define(DBUS_REQUEST_NAME_REPLY_EXISTS, 3).
-define(DBUS_REQUEST_NAME_REPLY_ALREADY_OWNER, 4).

%% Those of `ReleaseName', in the same way.
-define(DBUS_RELEASE_NAME_REPLY_RELEASED, 1).
-define(DBUS_RELEASE_NAME_REPLY_NON_EXISTENT, 2).
-define(DBUS_RELEASE_NAME_REPLY_NOT_OWNER, 3).

-doc "What to do when two connections want the same name. `request_name/3` explains each.".
-type request_name_opt() ::
    allow_replacement
    | replace_existing
    | do_not_queue.

-doc """
What the bus did with the request of a name. The connection owns it with `primary_owner` and
`already_owner` only. `request_name/3` explains each.
""".
-type request_name_ret() ::
    primary_owner
    | in_queue
    | exists
    | already_owner.

-doc "What the bus did with a name that was given back. `release_name/2` explains each.".
-type release_name_ret() ::
    released
    | non_existent
    | not_owner.

-export_type([request_name_opt/0, request_name_ret/0, release_name_ret/0]).

-record(state, {
    conn :: dbus_connection:connection(),
    unique_name :: binary()
}).

-doc """
Start the proxy of the bus, on a connection that was made without `m:dbus`.

`dbus:start_link/1,2` starts one, so this is for who uses `dbus_connection:start_link/2`. The proxy
sends `Hello`, the call that a bus waits for before any other, and that it takes once for each
connection: there is one such proxy on a connection.

`Ref` is the name to register, as `{local, Name}`.

It returns once the bus has answered. If it refuses, or does not answer within 5 seconds, this is
`{error, {callback_init, Reason}}`.
""".
-spec start_link(dbus_connection:connection() | atom(), gen_server:server_ref()) ->
    gen_server:start_ret().
start_link(Conn, Ref) ->
    Opts = [{server_ref, Ref}],
    dbus_proxy:start_link(?MODULE, [], Conn, Opts).

-doc """
Ask the bus for a well-known name, with no option. See `request_name/3`.
""".
-spec request_name(dbus_proxy:proxy(), binary()) ->
    {ok, request_name_ret()}
    | {error, term()}.
request_name(Proxy, Name) ->
    request_name(Proxy, Name, []).

-doc """
Ask the bus for a well-known name.

The name is asked for the **connection** of the proxy, and goes with it: the
bus takes it back when the connection closes. `release_name/2` gives it back
before that.

`{ok, Reply}` says the bus took the request, not that the name is owned.
`Reply` is which of its four answers the bus gave:

- `primary_owner`: the connection owns the name now.
- `already_owner`: it owned it before the call, and still does.
- `in_queue`: another connection owns the name and this one waits for it. The
  name is **not** owned. It may come later, announced by the `NameAcquired`
  signal, or never. `release_name/2` stops waiting.
- `exists`: another connection owns the name, and this one does not wait:
  `do_not_queue` was given. The name is **not** owned.

So a caller that needs the name matches `{ok, primary_owner}`, and
`{ok, already_owner}` if it may ask twice; `{ok, _}` takes a refusal for a
success.

The options are the flags of `RequestName`, and concern what happens when two
connections want one name:

- `allow_replacement`: a later request with `replace_existing` may take the
  name from this connection.
- `replace_existing`: take the name from its owner, if that owner allowed it.
- `do_not_queue`: do not wait for a name that is owned; the reply is `exists`
  in place of `in_queue`.

An option that is not one of these is ignored.

A name the bus refuses is the bus's error, for instance
`{error, {<<"org.freedesktop.DBus.Error.InvalidArgs">>, Text}}` for one that
is not a valid bus name. A reply that is none of the four is
`{error, {unexpected_reply, Body}}`.
""".
-spec request_name(dbus_proxy:proxy(), binary(), [request_name_opt()]) ->
    {ok, request_name_ret()}
    | {error, term()}.
request_name(Proxy, Name, Opts) ->
    Flags = process_request_name_opts(Opts, 0),
    Request = bus_call(?MEMBER_REQUEST_NAME, {[string, uint32], [Name, Flags]}),
    request_name_reply(dbus_proxy:rpc_call(Proxy, Request)).

-doc """
Give a well-known name back, or stop waiting for it.

The next connection that waits for the name gets it. If there is none, nobody
owns the name, and who calls it gets
`org.freedesktop.DBus.Error.ServiceUnknown`.

The name is that of the **connection**: it is taken from every process that
serves under it, whichever one requested it.

`{ok, Reply}` is which of its three answers the bus gave:

- `released`: the connection owned the name, or waited for it, and no longer
  does. Only an owner gets the `NameLost` signal.
- `not_owner`: the connection neither owned the name nor waited for it. Another
  one owns it.
- `non_existent`: nobody owns the name.

A name the bus refuses is the bus's error, as for `request_name/3`. So is the
unique name of a connection, which cannot be given back.
""".
-spec release_name(dbus_proxy:proxy(), binary()) ->
    {ok, release_name_ret()}
    | {error, term()}.
release_name(Proxy, Name) ->
    Request = bus_call(?MEMBER_RELEASE_NAME, {[string], [Name]}),
    release_name_reply(dbus_proxy:rpc_call(Proxy, Request)).

-doc """
The unique name of the connection, such as `<<":1.42">>`.

The bus gives it when the connection is made, and to no other until the bus ends.
A process that serves without a well-known name is reached by it. The next
connection has another one.
""".
-spec unique_name(dbus_proxy:proxy()) -> binary().
unique_name(Proxy) ->
    dbus_proxy:call(Proxy, unique_name).

-doc """
Ask the bus to route the messages a rule matches to this connection.

Broadcast signals reach a connection only through a rule; this is how one is
subscribed to. See `m:dbus_match` for what a rule is.

The rule belongs to the **connection**, not to the caller. What it matches is
delivered like every other incoming message: to each process that called
`dbus_connection:subscribe/1`, as `{dbus, Conn, signal, Serial, Message}`, and
so to `c:dbus_proxy:handle_dbus_signal/2` of each proxy on that connection.
Nothing is filtered on this side, so a subscriber sees what the rules of the
others match as well as its own.

A rule that has `eavesdrop` and matches method calls is for a connection started
with `{monitor, true}`, and for no other: see "Watching a bus" in
`m:dbus_connection`.

The bus counts rules: one added twice is to be removed twice. It forgets them
all when the connection closes, so they have to be added again after a
reconnection.

A rule the bus will not have is
`{error, {<<"org.freedesktop.DBus.Error.MatchRuleInvalid">>, Text}}`; one this
side will not write is `{error, t:dbus_match:error/0}` and nothing is sent.
""".
-spec add_match(dbus_proxy:proxy(), dbus_match:rule()) ->
    ok | {error, term()}.
add_match(Proxy, Rule) ->
    match_call(?MEMBER_ADD_MATCH, Proxy, Rule).

-doc """
Remove a rule added with `add_match/2`.

The bus compares rules, not strings, and removes one occurrence of it. A rule
that was never added is
`{error, {<<"org.freedesktop.DBus.Error.MatchRuleNotFound">>, Text}}`.
""".
-spec remove_match(dbus_proxy:proxy(), dbus_match:rule()) ->
    ok | {error, term()}.
remove_match(Proxy, Rule) ->
    match_call(?MEMBER_REMOVE_MATCH, Proxy, Rule).

%%%
%%% Callbacks
%%% Callbacks for handling D-Bus messages and initialization
-doc false.
init(Conn, _Args) ->
    Hello = bus_call(?MEMBER_HELLO, []),
    case dbus_rpc:call(Conn, Hello) of
        {ok, Name} when is_binary(Name) ->
            ?LOG_INFO("Acquired bus name ~p", [Name]),
            {ok, #state{conn = Conn, unique_name = Name}};
        {error, Reason} ->
            ?LOG_ERROR("Failed to acquire bus name: ~p", [Reason]),
            {error, Reason}
    end.

-doc false.
handle_dbus_method_call(_Message, State) ->
    {noreply, State}.

-doc false.
handle_dbus_method_return(_Message, State) ->
    {noreply, State}.

-doc false.
handle_dbus_error(_Message, State) ->
    {noreply, State}.

%% Not logged: a subscriber gets what the rules of all the others match, and what
%% an application receives is not for this module to write down. Nor are
%% `NameAcquired' and `NameLost' kept: whoever requested a name subscribes to the
%% connection to follow it.
-doc false.
handle_dbus_signal(_Message, State) ->
    {noreply, State}.

-doc false.
handle_call(unique_name, _From, State) ->
    {reply, State#state.unique_name, State};
%% As `dbus_proxy' answers what is not its own: nothing was done.
handle_call(_Call, _From, State) ->
    {reply, {error, unknown_request}, State}.

%% A call to the bus driver itself: the one object, on the one interface, that
%% every method of this module addresses.
bus_call(Member, Args) ->
    dbus_method_call:build(Member, ?PATH, Args, [
        {interface, ?INTERFACE},
        {destination, ?SERVICE_DBUS}
    ]).

%% `AddMatch' and `RemoveMatch' take the rule and return nothing, so the body
%% of the reply is not an answer and `ok' is.
match_call(Member, Proxy, Rule) ->
    case dbus_match:to_binary(Rule) of
        {ok, Bin} ->
            case dbus_proxy:rpc_call(Proxy, bus_call(Member, {[string], [Bin]})) of
                {ok, _} -> ok;
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% The body of the reply is the number the bus sent, and the number is the
%% wire's: `request_name_ret()' is what this module promises, and what lets a
%% caller tell ownership from a refusal without the specification's table.
%%
%% Anything else is an error rather than a number passed on: a caller matching
%% on the four atoms would take it for a crash of its own.
request_name_reply({ok, ?DBUS_REQUEST_NAME_REPLY_PRIMARY_OWNER}) ->
    {ok, primary_owner};
request_name_reply({ok, ?DBUS_REQUEST_NAME_REPLY_IN_QUEUE}) ->
    {ok, in_queue};
request_name_reply({ok, ?DBUS_REQUEST_NAME_REPLY_EXISTS}) ->
    {ok, exists};
request_name_reply({ok, ?DBUS_REQUEST_NAME_REPLY_ALREADY_OWNER}) ->
    {ok, already_owner};
request_name_reply({ok, Body}) ->
    {error, {unexpected_reply, Body}};
request_name_reply({error, Reason}) ->
    {error, Reason}.

release_name_reply({ok, ?DBUS_RELEASE_NAME_REPLY_RELEASED}) ->
    {ok, released};
release_name_reply({ok, ?DBUS_RELEASE_NAME_REPLY_NON_EXISTENT}) ->
    {ok, non_existent};
release_name_reply({ok, ?DBUS_RELEASE_NAME_REPLY_NOT_OWNER}) ->
    {ok, not_owner};
release_name_reply({ok, Body}) ->
    {error, {unexpected_reply, Body}};
release_name_reply({error, Reason}) ->
    {error, Reason}.

process_request_name_opts([], Flag) ->
    Flag;
process_request_name_opts([allow_replacement | Rest], Flag) ->
    process_request_name_opts(Rest, Flag bor ?DBUS_NAME_FLAG_ALLOW_REPLACEMENT);
process_request_name_opts([replace_existing | Rest], Flag) ->
    process_request_name_opts(Rest, Flag bor ?DBUS_NAME_FLAG_REPLACE_EXISTING);
process_request_name_opts([do_not_queue | Rest], Flag) ->
    process_request_name_opts(Rest, Flag bor ?DBUS_NAME_FLAG_DO_NOT_QUEUE);
process_request_name_opts([_ | Rest], Flag) ->
    process_request_name_opts(Rest, Flag).

%%%
%%% Tests
%%%
-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

%% The connection ends with `Hello' sent and no reply. The refusal of a bus is a case of
%% `dbus_bus_SUITE'.
connection_closed_on_hello_test() ->
    Trap = process_flag(trap_exit, true),
    Conn = spawn(fun closes_on_hello/0),
    try
        ?assertEqual(
            {error, {callback_init, {connection_down, closed}}},
            start_link(Conn, {local, a_bus_proxy})
        ),
        ?assertEqual(undefined, whereis(a_bus_proxy))
    after
        process_flag(trap_exit, Trap)
    end.

closes_on_hello() ->
    receive
        {'$gen_call', From, {send, method_call, Call}} ->
            #dbus_variant{value = <<"Hello">>} = dbus_message:find_field(?FIELD_MEMBER, Call),
            gen_server:reply(From, {ok, 1}),
            exit(closed);
        _Subscribe ->
            closes_on_hello()
    after 4000 -> ok
    end.

%% The flags are those of the table of `RequestName', and add up in any order.
request_name_flags_test_() ->
    [
        ?_assertEqual(Flags, process_request_name_opts(Options, 0))
     || {Flags, Options} <- [
            {0, []},
            {1, [allow_replacement]},
            {2, [replace_existing]},
            {4, [do_not_queue]},
            {7, [do_not_queue, allow_replacement, replace_existing]},
            {4, [no_such_option, do_not_queue]}
        ]
    ].

%% The numbers are written out, not taken from the macros: they are the
%% specification's, and a macro that drifted would agree with itself.
request_name_reply_test_() ->
    [
        ?_assertEqual({ok, primary_owner}, request_name_reply({ok, 1})),
        ?_assertEqual({ok, in_queue}, request_name_reply({ok, 2})),
        ?_assertEqual({ok, exists}, request_name_reply({ok, 3})),
        ?_assertEqual({ok, already_owner}, request_name_reply({ok, 4}))
    ].

%% A number the table does not have, and bodies that are not a number at all:
%% no argument, and several.
unexpected_request_name_reply_test_() ->
    [
        ?_assertEqual({error, {unexpected_reply, 0}}, request_name_reply({ok, 0})),
        ?_assertEqual({error, {unexpected_reply, 5}}, request_name_reply({ok, 5})),
        ?_assertEqual({error, {unexpected_reply, undefined}}, request_name_reply({ok, undefined})),
        ?_assertEqual({error, {unexpected_reply, {1, 2}}}, request_name_reply({ok, {1, 2}}))
    ].

%% The bus's own errors, and those of the call, are not replies to translate.
request_name_error_test_() ->
    Refused = {<<"org.freedesktop.DBus.Error.InvalidArgs">>, <<"not valid">>},
    [
        ?_assertEqual({error, Refused}, request_name_reply({error, Refused})),
        ?_assertEqual({error, timeout}, request_name_reply({error, timeout}))
    ].

release_name_reply_test_() ->
    [
        ?_assertEqual({ok, released}, release_name_reply({ok, 1})),
        ?_assertEqual({ok, non_existent}, release_name_reply({ok, 2})),
        ?_assertEqual({ok, not_owner}, release_name_reply({ok, 3})),
        ?_assertEqual({error, {unexpected_reply, 4}}, release_name_reply({ok, 4})),
        ?_assertEqual({error, {unexpected_reply, undefined}}, release_name_reply({ok, undefined})),
        ?_assertEqual({error, timeout}, release_name_reply({error, timeout}))
    ].

-endif.
