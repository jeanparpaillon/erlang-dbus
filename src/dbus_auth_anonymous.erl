-module(dbus_auth_anonymous).
-moduledoc """
The ANONYMOUS SASL mechanism, as described in the "Authentication
mechanisms" section of the D-Bus specification and defined by
[RFC 4505](https://tools.ietf.org/html/rfc4505).

It authenticates nothing. The single client message may carry *trace
information*, an email address or an opaque token, which the server is
expected to log and nothing more. This client has none to give. The server
then either accepts at once, or asks with a `DATA` that is answered with an
empty one:

```
C: AUTH ANONYMOUS
S: DATA
C: DATA
S: OK 1234deadbeef
C: BEGIN
```
""".
-include("dbus.hrl").

-behaviour(dbus_auth_client_mech).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    name/0,
    init/1,
    initial_response/1,
    challenge/2
]).

%% There is no trace information to send.
-type state() :: none.

-doc "Returns the mechanism name, as it appears on the wire.".
-spec name() -> binary().
name() ->
    ?DBUS_AUTH_ANONYMOUS.

-doc "Initializes the mechanism.".
-spec init(term()) -> {ok, state()} | {error, term()}.
init(_Ctx) ->
    {ok, none}.

-doc """
Returns empty response.
""".
-spec initial_response(state()) -> {continue, binary(), state()}.
initial_response(none = State) ->
    {continue, <<>>, State}.

-doc """
Answers with nothing, whatever the challenge.

ANONYMOUS defines no challenge data. A server that sends some does not change
what there is to answer, and it is the one to say whether that will do.
""".
-spec challenge(binary(), state()) ->
    {ok, binary(), state()}.
challenge(_, none = State) ->
    {ok, <<>>, State}.

-ifdef(TEST).

%%% The contract these tests pin:
%%%
%%%   * AUTH carries no initial response, since there is nothing to trace;
%%%   * the challenge that may follow is answered with an empty response,
%%%     whether it is empty or not.

name_test() ->
    ?assertEqual(<<"ANONYMOUS">>, name()).

initial_response_test() ->
    ?assertEqual({continue, <<>>, none}, initial_response(none)).

%%% ANONYMOUS has no challenge data
challenge_test() ->
    ?assertEqual({ok, <<>>, none}, challenge(<<"8799cabb">>, none)).

init_always_returns_none_test() ->
    ?assertEqual({ok, none}, init(default)).

-endif.
