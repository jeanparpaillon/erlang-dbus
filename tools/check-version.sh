#!/bin/sh
# The version is written in `src/dbus.app.src' and at the top of the ChangeLog, and a
# release is the tag `v<version>'. Compares the first two, and the tag as well when
# `TAG' is set: HexDocs links to the sources by that name.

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
if [ -n "${TAG:-}" ] && [ "$TAG" != "v$vsn" ]; then
    echo "src/dbus.app.src says $vsn, and the tag is $TAG instead of v$vsn" >&2
    status=1
fi
[ "$status" -ne 0 ] || echo "The version is $vsn."
exit "$status"
