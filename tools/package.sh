#!/bin/sh
# Builds the Hex package, and tries it as its user would, before it is published: what
# is on Hex can be replaced for one hour only. The design is `docs/releasing.md'.
#
# Nothing is written in the repository beside `_build' and what the port compiler
# leaves there.

set -eu

# `comm' needs both lists in the same order, whatever the locale.
export LC_ALL=C

cd "$(dirname "$0")/.."
. tools/common.sh

vsn=$(dbus_vsn)

rebar3 hex build package

mkdir "$tmp/tar" "$tmp/dbus"
tar -xf "_build/default/lib/dbus/hex/dbus-$vsn.tar" -C "$tmp/tar"
tar -xzf "$tmp/tar/contents.tar.gz" -C "$tmp/dbus"

# The contents are compared with what git tracks, and not with a list kept here: a
# module added to `src/' would have to be added to it too.
(cd "$tmp/dbus" && find . -type f) | sed 's|^\./||' | sort > "$tmp/packaged"
git ls-files | sort > "$tmp/tracked"
git ls-files src c_src include usage-rules.md | sort > "$tmp/sources"
comm -23 "$tmp/packaged" "$tmp/tracked" > "$tmp/extra"
comm -13 "$tmp/packaged" "$tmp/sources" > "$tmp/missing"
sed 's/^/In the package, and not tracked by git: /' "$tmp/extra" >&2
sed 's/^/Tracked by git, and not in the package: /' "$tmp/missing" >&2
if [ -s "$tmp/extra" ] || [ -s "$tmp/missing" ]; then
    exit 1
fi
echo "dbus $vsn holds the sources and the usage rules, and nothing that was built."

# The example, with the package where the link to this repository was.
copy_example
mv "$tmp/dbus" "$tmp/examples/checksum/_checkouts/dbus"
cd "$tmp/examples/checksum"
dbus-run-session -- rebar3 ct
