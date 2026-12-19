PROPS_ITER ?= 1000

all: build

build:
	rebar3 compile

deps:
	rebar3 get-deps

checks: fmt warnings lint dialyze

fmt:
	rebar3 fmt --check

# The only build where a warning is an error: see `erl_opts' in `rebar.config'.
warnings:
	rebar3 as check compile

lint:
	rebar3 lint

dialyze:
	rebar3 dialyzer

tests: eunit props ct

eunit:
	rebar3 eunit --cover

props:
	rebar3 proper --cover -n $(PROPS_ITER)

# The Unix fd suite needs a session bus and a `dbus-daemon' on PATH; it skips
# rather than fails without them.
ct:
	rebar3 ct

# The example is a project of its own. Its suite fails without a session bus, so it
# is given one.
example:
	cd examples/checksum && dbus-run-session -- rebar3 ct

# The example again, on the Hex package instead of the repository, once the contents
# of the package are checked.
package:
	tools/package.sh

# What `usage-rules.md', for the coding agents of our users, says of the API: each function
# it names exists.
rules:
	tools/check-rules.sh

# The version, in the application and in the ChangeLog, and against a tag before it is
# pushed: `make check-version TAG=v1.0.0'.
check-version:
	tools/check-version.sh

# A new project, and the example, on a version that is on Hex:
# `make installed VERSION=1.0.0'.
installed:
	tools/installed.sh

coverage:
	rebar3 cover --verbose
	xdg-open _build/test/cover/index.html

docs:
	rebar3 edoc

clean:
	rebar3 clean

.PHONY: all clean
.PHONY: deps build checks tests props docs
.PHONY: fmt warnings lint dialyze checks eunit ct example
.PHONY: package rules check-version installed
