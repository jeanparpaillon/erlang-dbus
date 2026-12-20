-module(dbus_auth_server).
-moduledoc """
A server that follows a script, for the cases where a real bus does nothing odd enough.

It listens on a `unix:` socket of its own, accepts one client, and does what the script says,
a step after the other:

| Step | |
|---|---|
| `{send, Line}` | The server writes this line |
| `{bytes, Bytes}` | It writes this, which is no line |
| `{expect, Line}` | The next line of the client is this one |
| `{expect, Fun}` | The next line of the client is one that `Fun` takes |
| `closed` | The client closes, without another line |
| `close` | The server closes |
| `{tell, Pid}` | It says to `Pid` that it has come there, with the message `told` |
| `flood_and_read` | It writes unknown commands until the client closes, and reads |
| `flood` | The same, and it does not read |
| `drip` | It writes a line that never ends |
""".

-include_lib("dbus/include/dbus.hrl").

-export([with_server/2]).

%% Longer than the 5 seconds that a client has to authenticate, so that a server that
%% waits for the client to give up sees it. Only ever reached by a case that fails.
-define(TIMEOUT, 10000).

%% One that no client knows.
-define(UNKNOWN, <<"SOMETHING new">>).

-type step() ::
    {send | bytes, binary()}
    | {expect, binary() | fun((Line :: binary()) -> boolean())}
    | {tell, pid()}
    | closed
    | close
    | flood_and_read
    | flood
    | drip.

-doc """
What `Fun` makes of the address of the server. The script has to be followed to its end, or the
case fails.
""".
-spec with_server([step()], fun((dbus_address()) -> Result)) -> Result.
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
