#!/bin/sh
# Installs a version of `dbus' from Hex as a user would: in a new project that depends
# on nothing else, then in the example. `VERSION' is the version of this checkout when
# it is not set. `WAIT' is how long to wait for it to be on Hex, in seconds: the
# registry is served from caches, and may be late on what was just published.

set -eu
cd "$(dirname "$0")/.."
. tools/common.sh

vsn=${VERSION:-$(dbus_vsn)}
limit=${WAIT:-600}

copy_example

mkdir -p "$tmp/new/src"
cd "$tmp/new"
echo "{deps, [{dbus, \"$vsn\"}]}." > rebar.config
cat > src/new.app.src <<'APP'
{application, new, [
    {description, "A project that depends on dbus, and on nothing else"},
    {vsn, "1.0.0"},
    {applications, [kernel, stdlib, dbus]}
]}.
APP

# Only fetching is tried again. A package that does not compile fails at once, below.
waited=0
until rebar3 get-deps > "$tmp/get-deps.log" 2>&1; do
    if [ "$waited" -ge "$limit" ]; then
        cat "$tmp/get-deps.log" >&2
        echo "dbus $vsn cannot be fetched after $waited seconds" >&2
        exit 1
    fi
    sleep 10
    waited=$((waited + 10))
done
rebar3 compile
echo "A new project compiles on dbus $vsn."

cd "$tmp/examples/checksum"
sed "s/^{deps, .*/{deps, [{dbus, \"$vsn\"}]}./" rebar.config > "$tmp/rebar.config"
grep -qF "{deps, [{dbus, \"$vsn\"}]}." "$tmp/rebar.config"
mv "$tmp/rebar.config" rebar.config
dbus-run-session -- rebar3 ct
