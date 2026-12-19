-module(dbus_bus).
-moduledoc """
dbus_bus is the first class application : proxies bus interfaces
""".
-include_lib("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-behaviour(dbus_proxy).

-export([
    start_link/2,
    request_name/2,
    request_name/3,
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
-define(MEMBER_NAME_ACQUIRED, <<"NameAcquired">>).
-define(MEMBER_REQUEST_NAME, <<"RequestName">>).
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

-type request_name_opt() ::
    allow_replacement
    | replace_existing
    | do_not_queue.

-type request_name_ret() ::
    primary_owner
    | in_queue
    | exists
    | already_owner.

-export_type([request_name_opt/0, request_name_ret/0]).

-record(state, {
    conn :: dbus_connection:connection(),
    unique_name :: binary() | undefined,
    acquired = [] :: [binary()]
}).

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
bus takes it back when the connection closes.

`{ok, Reply}` says the bus took the request, not that the name is owned.
`Reply` is which of its four answers the bus gave:

- `primary_owner`: the connection owns the name now.
- `already_owner`: it owned it before the call, and still does.
- `in_queue`: another connection owns the name and this one waits for it. The
  name is **not** owned. It may come later, announced by the `NameAcquired`
  signal, or never.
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
Ask the bus to route the messages a rule matches to this connection.

Broadcast signals reach a connection only through a rule; this is how one is
subscribed to. See `m:dbus_match` for what a rule is.

The rule belongs to the **connection**, not to the caller. What it matches is
delivered like every other incoming message: to each process that called
`dbus_connection:subscribe/1`, as `{dbus, Conn, signal, Serial, Message}`, and
so to `c:dbus_proxy:handle_dbus_signal/2` of each proxy on that connection.
Nothing is filtered on this side, so a subscriber sees what the rules of the
others match as well as its own.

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

handle_dbus_method_call(_Message, State) ->
    {noreply, State}.

handle_dbus_method_return(_Message, State) ->
    {noreply, State}.

handle_dbus_error(_Message, State) ->
    {noreply, State}.

handle_dbus_signal(Message, State) ->
    Interface = dbus_message:find_field(?FIELD_INTERFACE, Message),
    Member = dbus_message:find_field(?FIELD_MEMBER, Message),
    do_handle_signal(Interface, Member, Message, State).

handle_call(_Call, _From, State) ->
    {reply, ok, State}.

do_handle_signal(?INTERFACE, ?MEMBER_NAME_ACQUIRED, Message, State) ->
    case dbus_message:get_body(Message) of
        <<":", _Rest/binary>> ->
            % Unique name, already stored as `unique_name`
            {noreply, State};
        Name ->
            State1 = State#state{acquired = [Name | State#state.acquired]},
            {noreply, State1}
    end;
do_handle_signal(_Interface, _Member, Message, State) ->
    ?LOG_INFO("Received message ~p", [Message]),
    {noreply, State}.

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

-endif.
