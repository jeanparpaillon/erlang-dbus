-module(dbus_export_object).
-moduledoc """
A `dbus_proxy` callback module that serves one object, for `dbus_export_SUITE`.

It is what the documentation of `dbus_proxy` describes and nothing more: the
path is exported in `init/2`, each way `handle_dbus_method_call/2` may answer
has a member, and a member the object does not have is refused by the object.

| Member | Answer |
|---|---|
| `Ping` | `{reply, Return, State}` |
| `Count` | the number of calls received so far, this one included |
| `Later` | `{noreply, State}`, then `dbus_connection:reply/3` from another process |
| `NotAReply` | `{reply, Message, State}` with a message that is a method call |
| anything else | `{reply, dbus_error:unknown_method(Call), State}` |
""".

-include_lib("dbus/include/dbus.hrl").

-behaviour(dbus_proxy).

-export([
    init/2,
    handle_dbus_method_call/2,
    handle_dbus_method_return/2,
    handle_dbus_error/2,
    handle_dbus_signal/2,
    handle_call/3
]).

%% `init/2' runs in the proxy, so it is the proxy that exports the path and
%% the proxy the calls are delivered to.
init(Conn, Path) ->
    case dbus_connection:export(Conn, Path) of
        ok -> {ok, #{conn => Conn, calls => 0}};
        {error, Reason} -> {error, Reason}
    end.

handle_dbus_method_call(Call, #{calls := Calls} = State) ->
    answer(dbus_message:find_field(?FIELD_MEMBER, Call), Call, State#{calls := Calls + 1}).

answer(<<"Ping">>, Call, State) ->
    {reply, dbus_method_return:build(Call, [string], [<<"pong">>]), State};
answer(<<"Count">>, Call, #{calls := Calls} = State) ->
    {reply, dbus_method_return:build(Call, [uint32], [Calls]), State};
%% The call is all a later answer needs, and any process may send it.
answer(<<"Later">>, Call, #{conn := Conn} = State) ->
    spawn_link(fun() ->
        ok = dbus_connection:reply(
            Conn, Call, dbus_method_return:build(Call, [string], [<<"later">>])
        )
    end),
    {noreply, State};
answer(<<"NotAReply">>, _Call, State) ->
    {reply, dbus_method_call:build(<<"Ping">>, <<"/">>), State};
answer(_Member, Call, State) ->
    {reply, dbus_error:unknown_method(Call), State}.

handle_dbus_method_return(_Message, State) ->
    {noreply, State}.

handle_dbus_error(_Message, State) ->
    {noreply, State}.

handle_dbus_signal(_Message, State) ->
    {noreply, State}.

handle_call(_Request, _From, State) ->
    {reply, ok, State}.
