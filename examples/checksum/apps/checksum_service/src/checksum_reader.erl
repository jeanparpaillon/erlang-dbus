-module(checksum_reader).
-moduledoc """
A process that reads a file descriptor to its end, and ends with its SHA-256.

It owns the descriptor: it closes it, however the reading ends. The process that
starts it gets the result in the `'DOWN'` of its monitor, whose reason is
`{checksum, Hex}`. Any other reason is a failure.

OTP has no function that reads from a descriptor, and a port does. It reports the
data and the end, and nothing at all for a descriptor that cannot be read. A
directory is told apart beforehand. A descriptor opened for writing only is not,
and its job never ends, like that of a client that keeps its end open.
""".

-include_lib("kernel/include/file.hrl").

-export([start/1]).

-spec start(dbus_fd:fd()) -> {pid(), reference()}.
start(Fd) ->
    Service = self(),
    %% Monitored and not linked: a process that an exit signal ends does not get to
    %% close anything.
    spawn_monitor(fun() -> exit(run(Fd, Service)) end).

run(Fd, Service) ->
    %% The port is linked to this process. If it fails, the descriptor is still to
    %% be closed.
    process_flag(trap_exit, true),
    %% Nobody is left to want the result once the service is gone, and the other end
    %% of the descriptor may never be closed.
    Ref = monitor(process, Service),
    try
        case is_directory(Fd) of
            true -> {unreadable, eisdir};
            false -> read(Fd, Ref)
        end
    after
        ok = dbus_fd:close(Fd)
    end.

%% Where there is no `/proc' this says `false', and a directory is a silent port.
is_directory(Fd) ->
    Path = "/proc/self/fd/" ++ integer_to_list(Fd),
    case file:read_file_info(Path, [raw]) of
        {ok, #file_info{type = directory}} -> true;
        _ -> false
    end.

%% The port does not close a descriptor it is given. It is closed first all the
%% same: the number of a closed descriptor is soon another file's, which the port
%% would then read.
read(Fd, Ref) ->
    Port = open_port({fd, Fd, Fd}, [in, eof, binary]),
    try
        read(Port, Ref, crypto:hash_init(sha256))
    after
        close(Port)
    end.

read(Port, Ref, Hash) ->
    receive
        {Port, {data, Data}} ->
            read(Port, Ref, crypto:hash_update(Hash, Data));
        {Port, eof} ->
            {checksum, binary:encode_hex(crypto:hash_final(Hash), lowercase)};
        {'EXIT', Port, Reason} ->
            {unreadable, Reason};
        {'DOWN', Ref, process, _Pid, _Reason} ->
            service_gone
    end.

%% A port that failed is closed already.
close(Port) ->
    try
        true = port_close(Port)
    catch
        error:badarg -> true
    end.
