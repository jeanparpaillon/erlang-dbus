-module(checksum_service_app).
-moduledoc false.

-behaviour(application).

-export([start/2, stop/1]).

start(_Type, _Args) ->
    checksum_service_sup:start_link().

stop(_State) ->
    ok.
