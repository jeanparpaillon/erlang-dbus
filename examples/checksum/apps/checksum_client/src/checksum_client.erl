-module(checksum_client).
-moduledoc """
Uses `org.example.Checksum` from a shell, or from the code of an application.

```erlang
checksum_client:file("README.md").
```

A `m:dbus_proxy` callback module, whose process does one thing: it collects the
signals. The calls are made by the process that calls these functions, which
waits for the answer there. The proxy is only asked for its connection, and is
free to receive meanwhile.

A call has three outcomes: `{ok, Value}`, `{error, {Name, Text}}` when the service
or the bus refuses it, and `{error, timeout}`. With no service on the bus, it is the
bus that refuses, with `org.freedesktop.DBus.Error.ServiceUnknown`.
""".

-include_lib("dbus/include/dbus.hrl").

-behaviour(dbus_proxy).

-export([
    start_link/0,
    running/0,
    file/1,
    submit/1,
    result/2,
    forget/1,
    watch/0,
    unwatch/0,
    finished/0
]).

-export([
    init/2,
    handle_dbus_method_call/2,
    handle_dbus_method_return/2,
    handle_dbus_error/2,
    handle_dbus_signal/2,
    handle_call/3
]).

-export_type([job/0, checksum/0]).

-type job() :: binary().
-type checksum() :: binary().

-define(NAME, <<"org.example.Checksum">>).
-define(INTERFACE, <<"org.example.Checksum">>).
-define(PATH, <<"/org/example/Checksum">>).
-define(JOBS, <<"/org/example/Checksum/jobs">>).

-define(TIMEOUT, 5000).
-define(CHUNK, 65536).

%% The connection is looked up here, at each start: the one a restart finds is not
%% the one this process ended with.
start_link() ->
    dbus_proxy:start_link(?MODULE, [], dbus:get_conn(session), [{server_ref, {local, ?MODULE}}]).

-doc """
Whether a service has the name.

A method of the bus itself, called like any other.
""".
-spec running() -> boolean().
running() ->
    Call = dbus_method_call:build(
        <<"NameHasOwner">>, <<"/org/freedesktop/DBus">>, {[string], [?NAME]}, [
            {interface, <<"org.freedesktop.DBus">>}, {destination, <<"org.freedesktop.DBus">>}
        ]
    ),
    {ok, Running} = dbus_rpc:call(dbus:get_conn(session), Call),
    Running.

-doc """
The SHA-256 of a file: `submit/1`, `result/2`, then `forget/1`.
""".
-spec file(file:name_all()) -> {ok, checksum()} | {error, term()}.
file(Name) ->
    case file:open(Name, [read, raw, binary]) of
        {ok, File} ->
            try
                checksum(File)
            after
                ok = file:close(File)
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% Submitted before anything is written: a socket holds little, and it is the
%% service that empties it.
checksum(File) ->
    {Writer, Reader} = checksum_pipe:open(),
    case submit(Reader) of
        {ok, Job} ->
            Copied = copy(File, Writer),
            ok = socket:close(Writer),
            Result = result(Job, ?TIMEOUT),
            _ = forget(Job),
            %% The checksum of a part of the file is not an answer.
            case Copied of
                ok -> Result;
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            ok = socket:close(Writer),
            {error, Reason}
    end.

copy(File, Writer) ->
    case file:read(File, ?CHUNK) of
        {ok, Data} ->
            case socket:send(Writer, Data) of
                ok -> copy(File, Writer);
                {error, Reason} -> {error, Reason}
            end;
        eof ->
            ok;
        {error, Reason} ->
            {error, Reason}
    end.

-doc """
Submit what is written to the other end of `Reader`, and return the job at once.

`Reader` comes from `checksum_pipe:open/0`, and is closed. The job ends when the
other end is closed too.
""".
-spec submit(socket:socket()) -> {ok, job()} | {error, term()}.
submit(Reader) ->
    {ok, Fd} = socket:getopt(Reader, {otp, fd}),
    %% The value of an `h' is an index into the descriptors of the message.
    Call = call(?PATH, <<"Submit">>, {[unix_fd], [0]}, []),
    try
        dbus_proxy:rpc_call(?MODULE, Call#dbus_message{fds = [Fd]})
    after
        %% The message took a copy to the service. This one is still ours to close.
        ok = socket:close(Reader)
    end.

-doc """
Wait for the checksum of a job, at most `Timeout` milliseconds.

After `{error, timeout}` the job goes on, and can be asked again.
""".
-spec result(job(), timeout()) -> {ok, checksum()} | {error, term()}.
result(Job, Timeout) ->
    dbus_proxy:rpc_call(?MODULE, call(Job, <<"Result">>, [], []), Timeout).

-doc """
Tell the service that a job is not needed any more.

Nothing is waited for, and a refusal is not heard of either.
""".
-spec forget(job()) -> ok | {error, term()}.
forget(Job) ->
    dbus_proxy:rpc_call(?MODULE, call(Job, <<"Forget">>, [], [no_reply_expected])).

call(Path, Member, Args, Options) ->
    dbus_method_call:build(Member, Path, Args, [
        {interface, ?INTERFACE}, {destination, ?NAME} | Options
    ]).

-doc """
Collect the `Finished` of every job from now on, whoever submitted it.

The bus sends a signal to the connections that asked for it. It forgets what a
connection asked when the connection is lost: call this again then.
""".
-spec watch() -> ok | {error, term()}.
watch() ->
    dbus_bus:add_match(dbus:get_proxy(session), finished_rule()).

-doc "Undo `watch/0`.".
-spec unwatch() -> ok | {error, term()}.
unwatch() ->
    dbus_bus:remove_match(dbus:get_proxy(session), finished_rule()).

%% `sender', because anybody can send a signal that bears this interface. The bus
%% knows who has the name.
-spec finished_rule() -> dbus_match:rule().
finished_rule() ->
    [
        {type, signal},
        {sender, ?NAME},
        {interface, ?INTERFACE},
        {member, <<"Finished">>},
        {path_namespace, ?JOBS}
    ].

-doc "The jobs that finished since the last time this was called, the first one first.".
-spec finished() -> [{job(), checksum()}].
finished() ->
    dbus_proxy:call(?MODULE, finished).

%%%
%%% dbus_proxy callbacks
%%%

%% What was collected, the last one first.
init(_Conn, []) ->
    {ok, []}.

%% A process gets every signal its connection gets, whoever asked for it: the rule
%% of `watch/0' is not a filter.
handle_dbus_signal(Signal, Finished) ->
    case
        {
            dbus_message:find_field(?FIELD_INTERFACE, Signal),
            dbus_message:find_field(?FIELD_MEMBER, Signal),
            dbus_message:get_args(Signal)
        }
    of
        {?INTERFACE, <<"Finished">>, [Checksum]} ->
            Job = dbus_message:find_field(?FIELD_PATH, Signal),
            {noreply, [{Job, Checksum} | Finished]};
        _ ->
            {noreply, Finished}
    end.

handle_call(finished, _From, Finished) ->
    {reply, lists:reverse(Finished), []}.

%% Nothing is exported, and the replies go to the processes that made the calls.
handle_dbus_method_call(_Message, State) -> {noreply, State}.
handle_dbus_method_return(_Message, State) -> {noreply, State}.
handle_dbus_error(_Message, State) -> {noreply, State}.
