-module(checksum_service).
-moduledoc """
The objects of `org.example.Checksum`, all served by this process.

| Object | Member | Signature | |
|---|---|---|---|
| `/org/example/Checksum` | `Submit` | `h` → `o` | Reads the descriptor to its end; returns the path of the job at once |
| `/org/example/Checksum/jobs/<n>` | `Result` | → `s` | The SHA-256, when the job has ended |
| | `Forget` | → | Removes a job that has ended |
| | `Finished` (signal) | `s` | The job has ended, and this is its SHA-256 |

It is a `m:dbus_proxy` callback module: the proxy is the process, and calls these
functions with what the connection delivers to it.

It never waits. What takes time is the reading, which `m:checksum_reader` does in
a process of its own, one per job. A `Result` that cannot be answered yet is
kept, and answered when the reader ends.
""".

-include_lib("dbus/include/dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-behaviour(dbus_proxy).

-export([start_link/0]).

-export([
    init/2,
    handle_dbus_method_call/2,
    handle_dbus_method_return/2,
    handle_dbus_error/2,
    handle_dbus_signal/2,
    handle_call/3,
    handle_info/2
]).

%% The bus name and the interface, which D-Bus keeps apart and services give the
%% same name.
-define(NAME, <<"org.example.Checksum">>).
-define(INTERFACE, <<"org.example.Checksum">>).

-define(PATH, <<"/org/example/Checksum">>).
-define(JOBS, <<"/org/example/Checksum/jobs">>).

-define(STILL_RUNNING, <<"org.example.Checksum.Error.StillRunning">>).
-define(INVALID_ARGS, <<"org.freedesktop.DBus.Error.InvalidArgs">>).

-record(state, {
    conn :: dbus_connection:connection(),
    next = 1 :: pos_integer(),
    %% By object path, which is how a call names one.
    jobs = #{} :: #{binary() => job()},
    %% The job each reader works for.
    readers = #{} :: #{reference() => binary()}
}).

-type job() ::
    %% With the `Result' calls to answer when it ends.
    {running, [dbus_message()]}
    | {ended, outcome()}.
-type outcome() :: {checksum, binary()} | failed.

%% The connection is looked up here, at each start: the one a restart finds is not
%% the one this process ended with.
start_link() ->
    dbus_proxy:start_link(?MODULE, [], dbus:get_conn(session), [{server_ref, {local, ?MODULE}}]).

%%%
%%% dbus_proxy callbacks
%%%

%% The name comes last: whoever sees it can call the objects.
init(Conn, []) ->
    ok = dbus_connection:export(Conn, ?PATH),
    ok = dbus_connection:export(Conn, ?JOBS, [subtree]),
    case dbus_bus:request_name(dbus:get_proxy(session), ?NAME, [do_not_queue]) of
        {ok, Owner} when Owner =:= primary_owner; Owner =:= already_owner ->
            %% The name is the connection's, not this process's: started again on
            %% the same connection, the service finds that it has it already.
            ?LOG_NOTICE("Serving ~s", [?NAME]),
            {ok, #state{conn = Conn}};
        {ok, exists} ->
            {error, {name_taken, ?NAME}};
        {error, Reason} ->
            {error, {name_refused, Reason}}
    end.

%% Any call may carry descriptors, the ones that are refused too, and they are
%% open in this VM until somebody closes them. So they are all closed here, and a
%% job reads a copy of its own.
handle_dbus_method_call(Call, State) ->
    Answer = route(
        dbus_message:find_field(?FIELD_PATH, Call),
        dbus_message:find_field(?FIELD_INTERFACE, Call),
        dbus_message:find_field(?FIELD_MEMBER, Call),
        Call,
        State
    ),
    lists:foreach(fun dbus_fd:close/1, Call#dbus_message.fds),
    Answer.

%% Nothing is called from this process, and no match rule is added.
handle_dbus_method_return(_Message, State) -> {noreply, State}.
handle_dbus_error(_Message, State) -> {noreply, State}.
handle_dbus_signal(_Message, State) -> {noreply, State}.
handle_call(_Request, _From, State) -> {reply, {error, unknown_request}, State}.

%% A reader ends with its result as its reason. One that crashed ends with
%% another, and its job has failed all the same.
handle_info({'DOWN', Ref, process, _Pid, Reason}, #state{readers = Readers} = State) when
    is_map_key(Ref, Readers)
->
    {Path, Readers1} = maps:take(Ref, Readers),
    Outcome =
        case Reason of
            {checksum, _} ->
                Reason;
            _ ->
                ?LOG_WARNING("~s failed: ~p", [Path, Reason]),
                failed
        end,
    {noreply, ended(Path, Outcome, State#state{readers = Readers1})};
handle_info(_Message, State) ->
    {noreply, State}.

%%%
%%% The calls
%%%

%% Which object, then which interface, then which member, so that the error says
%% the first thing that is wrong. `INTERFACE' is optional in a call.
route(?PATH, Interface, Member, Call, State) ->
    case known(Interface) of
        true -> checksum(Member, Call, State);
        false -> {reply, dbus_error:unknown_interface(Call), State}
    end;
route(Path, Interface, Member, Call, #state{jobs = Jobs} = State) ->
    case {Jobs, known(Interface)} of
        {#{Path := Job}, true} -> job(Member, Path, Job, Call, State);
        {#{Path := _}, false} -> {reply, dbus_error:unknown_interface(Call), State};
        {_, _} -> {reply, dbus_error:unknown_object(Call), State}
    end.

known(undefined) -> true;
known(Interface) -> Interface =:= ?INTERFACE.

%% The value of an `h' is an index into the descriptors of the message.
checksum(<<"Submit">>, Call, State) ->
    case dbus_message:find_field(?FIELD_SIGNATURE, Call) of
        <<"h">> ->
            [Index] = dbus_message:get_args(Call),
            submit(dbus_message:fd(Index, Call), Call, State);
        _ ->
            {reply, invalid_args(Call), State}
    end;
checksum(_Member, Call, State) ->
    {reply, dbus_error:unknown_method(Call), State}.

submit({ok, Fd}, Call, #state{next = Next, jobs = Jobs, readers = Readers} = State) ->
    {ok, Copy} = dbus_fd:dup(Fd),
    {_Pid, Ref} = checksum_reader:start(Copy),
    Path = <<?JOBS/binary, "/", (integer_to_binary(Next))/binary>>,
    State1 = State#state{
        next = Next + 1,
        jobs = Jobs#{Path => {running, []}},
        readers = Readers#{Ref => Path}
    },
    {reply, dbus_method_return:build(Call, [object_path], [Path]), State1};
submit({error, _}, Call, State) ->
    {reply, invalid_args(Call), State}.

job(<<"Result">>, Path, {running, Waiting}, Call, #state{jobs = Jobs} = State) ->
    {noreply, State#state{jobs = Jobs#{Path := {running, [Call | Waiting]}}}};
job(<<"Result">>, _Path, {ended, Outcome}, Call, State) ->
    {reply, result(Outcome, Call), State};
job(<<"Forget">>, _Path, {running, _}, Call, State) ->
    {reply, dbus_error:build(Call, ?STILL_RUNNING, <<"The job has not ended.">>), State};
job(<<"Forget">>, Path, {ended, _}, Call, #state{jobs = Jobs} = State) ->
    {reply, dbus_method_return:build(Call, [], []), State#state{jobs = maps:remove(Path, Jobs)}};
job(_Member, _Path, _Job, Call, State) ->
    {reply, dbus_error:unknown_method(Call), State}.

result({checksum, Checksum}, Call) ->
    dbus_method_return:build(Call, [string], [Checksum]);
result(failed, Call) ->
    dbus_error:build(Call, ?DBUS_ERROR_FAILED, <<"The descriptor could not be read.">>).

invalid_args(Call) ->
    dbus_error:build(Call, ?INVALID_ARGS, <<"Submit takes one file descriptor.">>).

%%%
%%% The end of a job
%%%

%% The callers that wait are answered with `reply/3', long after the callback that
%% got their call returned. Then everybody is told.
ended(Path, Outcome, #state{conn = Conn, jobs = Jobs} = State) ->
    #{Path := {running, Waiting}} = Jobs,
    [ok = dbus_connection:reply(Conn, Call, result(Outcome, Call)) || Call <- Waiting],
    ok = announce(Path, Outcome, Conn),
    State#state{jobs = Jobs#{Path := {ended, Outcome}}}.

announce(Path, {checksum, Checksum}, Conn) ->
    Signal = dbus_signal:build(Path, ?INTERFACE, <<"Finished">>, {[string], [Checksum]}),
    {ok, _Serial} = dbus_connection:send(Conn, Signal),
    ok;
announce(_Path, failed, _Conn) ->
    ok.
