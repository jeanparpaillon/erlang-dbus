-module(dbus_cth_no_skip).
-moduledoc """
A Common Test hook that turns a skip into a failure, when `CI` is set.

The suites skip what they cannot run, so that a contributor without a session bus, or
without `busctl`, can run the others. `rebar3 ct` then exits with 0. In CI that would
hide it all: the build passes, and the coverage that it publishes drops without a word.

Set in `ct_opts` (`rebar.config`), for every suite. GitHub Actions sets `CI`.
""".

-export([
    init/2,
    post_init_per_suite/4,
    post_init_per_group/5,
    post_init_per_testcase/5,
    post_end_per_testcase/5
]).

init(_Id, _Opts) ->
    {ok, undefined}.

post_init_per_suite(_Suite, _Config, Return, State) ->
    {refuse_skip(Return), State}.

post_init_per_group(_Suite, _Group, _Config, Return, State) ->
    {refuse_skip(Return), State}.

post_init_per_testcase(_Suite, _Case, _Config, Return, State) ->
    {refuse_skip(Return), State}.

%% What the body of a case returns comes here, a skip included.
post_end_per_testcase(_Suite, _Case, _Config, Return, State) ->
    {refuse_skip(Return), State}.

%% Any other return is given back as it is: it is the configuration of the next callback,
%% or the result of the case.
refuse_skip({skip, Reason} = Skip) ->
    case os:getenv("CI", "") of
        "" -> Skip;
        _ -> {fail, {skipped_in_ci, Reason}}
    end;
refuse_skip(Return) ->
    Return.
