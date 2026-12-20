#!/bin/sh
# Fails when ex_doc warns of anything, and when HexDocs would not have the pages that it
# should: those below, and one for each module of `docs/public-api.md', and for no other.
#
# ex_doc finds what refers to a function, a type or a callback that does not exist or is
# hidden, to a module that is not public, and to a document that is not a page. But
# `rebar3 ex_doc' exits with 0 whatever it warns of. It says nothing of a function without
# its module, nor of one of a module that does not exist, unless that is written `m:module'.

set -eu
cd "$(dirname "$0")/.."
. tools/common.sh

pages="readme guide types upgrading public-api specification usage-rules changelog license"

# Built again below. One that is left from before would hide that it is not any more.
rm -f doc/*.html

# One format: each of them has the same warnings.
if ! rebar3 ex_doc --formatter html > "$tmp/ex_doc" 2>&1; then
    cat "$tmp/ex_doc" >&2
    exit 1
fi

# It is told to be quiet, so whatever it prints is a warning. What is above is of rebar3,
# and of the plugins that it compiles.
start='Running ex_doc for dbus'
if ! grep -q "$start" "$tmp/ex_doc"; then
    cat "$tmp/ex_doc" >&2
    echo "rebar3 does not say where the output of ex_doc starts: see $0" >&2
    exit 1
fi
esc=$(printf '\033')
sed "1,/$start/d; s/$esc\[[0-9;]*m//g" "$tmp/ex_doc" > "$tmp/warnings"
if grep -q '[^[:space:]]' "$tmp/warnings"; then
    cat "$tmp/warnings" >&2
    : > "$tmp/failed"
fi

for page in $pages; do
    if [ ! -f "doc/$page.html" ]; then
        echo "doc/$page.html is missing: see extras in rebar.config" >&2
        : > "$tmp/failed"
    fi
done

# `comm' needs both lists in the same order, whatever the locale.
export LC_ALL=C
sed -n 's/^| `\(dbus[a-z_]*\)` |.*/\1/p' docs/public-api.md | sort > "$tmp/public"
for page in doc/dbus*.html; do basename "$page" .html; done | sort > "$tmp/shown"
comm -23 "$tmp/public" "$tmp/shown" |
    sed 's/$/ is in docs\/public-api.md, and has no page: see filter_modules in rebar.config/' \
        > "$tmp/modules"
comm -13 "$tmp/public" "$tmp/shown" |
    sed 's/$/ has a page, and is not in docs\/public-api.md: see filter_modules in rebar.config/' \
        >> "$tmp/modules"
if [ -s "$tmp/modules" ]; then
    cat "$tmp/modules" >&2
    : > "$tmp/failed"
fi

if [ -f "$tmp/failed" ]; then
    exit 1
fi
echo "The documentation refers to nothing that is missing, and has the $(wc -l < "$tmp/public") public modules."
