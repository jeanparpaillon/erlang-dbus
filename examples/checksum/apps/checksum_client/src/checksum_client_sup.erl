-module(checksum_client_sup).
-moduledoc """
The connection to the session bus, then the client that uses it.

The same shape as the supervisor of a service, and for the same reason: the
client ends with the connection it was started on, and is started again on the
next one.
""".

-behaviour(supervisor).

-export([start_link/0]).
-export([init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    %% More than the one restart a supervisor allows by default: the client may be
    %% started before the new connection is there, which fails, and counts.
    Flags = #{strategy => rest_for_one, intensity => 5, period => 10},
    Children = [
        #{id => bus, type => supervisor, start => {dbus, start_link, [session]}},
        #{id => client, start => {checksum_client, start_link, []}}
    ],
    {ok, {Flags, Children}}.
