#!/bin/sh
# The version is written in `src/dbus.app.src', at the top of the ChangeLog, and where
# a user reads what to depend on: the README, which a published package keeps as it is,
# and the example. A release is the tag `v<version>', by which HexDocs links to the
# sources: it is compared too when `TAG' is set.

set -eu
cd "$(dirname "$0")/.."
. tools/common.sh

vsn=$(dbus_vsn)
title=$(sed -n '1s/[[:space:]].*//p' ChangeLog)
status=0
if [ "$title" != "$vsn" ]; then
    echo "src/dbus.app.src says $vsn, and the top of the ChangeLog $title" >&2
    status=1
fi
for file in README.md examples/checksum/README.md examples/checksum/rebar.config; do
    if ! grep -qF "{deps, [{dbus, \"$vsn\"}]}." "$file"; then
        echo "src/dbus.app.src says $vsn, and $file does not depend on it" >&2
        status=1
    fi
done
# The same for mix, in "With a coding agent".
if ! grep -qF "{:dbus, \"$vsn\"}" README.md; then
    echo "src/dbus.app.src says $vsn, and the mix.exs of README.md does not depend on it" >&2
    status=1
fi
if [ -n "${TAG:-}" ] && [ "$TAG" != "v$vsn" ]; then
    echo "src/dbus.app.src says $vsn, and the tag is $TAG instead of v$vsn" >&2
    status=1
fi
[ "$status" -ne 0 ] || echo "The version is $vsn."
exit "$status"
