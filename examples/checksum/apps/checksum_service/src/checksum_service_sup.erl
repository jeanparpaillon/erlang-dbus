-module(checksum_service_sup).
-moduledoc """
The connection to the session bus, then the service that uses it.

`dbus` starts nothing by itself: `dbus:start_link/1` is a supervisor, and has its
place in this one. It makes its connection again when it is lost, and this
supervisor does not hear of it. It hears of `m:checksum_service`, which ends with
the connection it was started on, and starts it again on the new one.
""".

-behaviour(supervisor).

-export([start_link/0]).
-export([init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    %% `rest_for_one', for the day the bus itself is gone: its supervisor gives up,
    %% and the service is not to be left without it.
    %%
    %% More than the one restart a supervisor allows by default: the service may be
    %% started before the new connection is there, which fails, and counts.
    Flags = #{strategy => rest_for_one, intensity => 5, period => 10},
    Children = [
        #{id => bus, type => supervisor, start => {dbus, start_link, [session]}},
        #{id => service, start => {checksum_service, start_link, []}}
    ],
    {ok, {Flags, Children}}.
