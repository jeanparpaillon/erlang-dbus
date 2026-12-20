PROPS_ITER ?= 1000

# In percent of the lines, the tests inside `src/' included. Not a goal: raise it by hand, and
# keep it under what is measured, since PropEr does not draw the same values each time.
COVERAGE_FLOOR ?= 95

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

# Then what elvis has no rule for: an EUnit test that asserts nothing.
lint:
	rebar3 lint
	tools/check-tests.sh

dialyze:
	rebar3 dialyzer

tests: eunit props ct

eunit:
	rebar3 eunit --cover

props:
	rebar3 proper --cover -n $(PROPS_ITER)

# Most suites need a session bus, and some cases a program: `dbus-daemon', `busctl'... They
# skip without them, unless `CI' is set: then they fail. See `test/dbus_cth_no_skip.erl'.
ct:
	rebar3 ct --cover

# The example is a project of its own. Its suite fails without a session bus, so it
# is given one.
example:
	cd examples/checksum && dbus-run-session -- rebar3 ct

# The example again, on the Hex package instead of the repository, once the contents
# of the package are checked.
package:
	tools/package.sh

# What HexDocs would show: the public modules alone, and no reference that leads nowhere, in
# `usage-rules.md' either. The pages are then in `doc/'. Then the functions on those pages, which
# are those of `docs/public-api.md', each with a documentation. Then the code of the README and
# of the guide, which is that of `examples/checksum', and the links of every document.
docs-check:
	tools/check-docs.sh
	tools/check-api.escript
	tools/check-guide.escript
	tools/check-links.escript

# What `docs/specification.md' says is covered of the D-Bus specification: each section has its
# line, and each test that it names exists.
specification:
	tools/check-specification.sh

# The version, in each place it is written, and against a tag before it is pushed:
# `make check-version TAG=v1.0.0'.
check-version:
	tools/check-version.sh

# A new project, and the example, on a version that is on Hex:
# `make installed VERSION=1.0.0'.
installed:
	tools/installed.sh

coverage:
	rebar3 cover --verbose
	xdg-open _build/test/cover/index.html

# After `make tests', whose three sets of data it reads: no function without a test, and no
# drop below the floor.
coverage-check:
	tools/coverage.escript
	rebar3 cover --min_coverage $(COVERAGE_FLOOR)

docs:
	rebar3 edoc

clean:
	rebar3 clean

.PHONY: all clean
.PHONY: deps build checks tests props docs
.PHONY: fmt warnings lint dialyze checks eunit ct example
.PHONY: package docs-check specification check-version installed coverage coverage-check
