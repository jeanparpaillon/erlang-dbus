#!/bin/sh
# Fails when `usage-rules.md' refers to a module, a function, a type or a callback that
# does not exist. ex_doc finds them, as in any page of the documentation, but
# `rebar3 ex_doc' exits with 0 whatever it warns of.
#
# The other warnings are left alone: some modules of `src/' have theirs.

set -eu
cd "$(dirname "$0")/.."
. tools/common.sh

# Built again below. Without its page, the file would not have been read.
page=doc/usage-rules.html
rm -f "$page"

if ! rebar3 ex_doc > "$tmp/ex_doc" 2>&1; then
    cat "$tmp/ex_doc" >&2
    exit 1
fi
if [ ! -f "$page" ]; then
    echo "usage-rules.md is not a page of the documentation: see ex_doc in rebar.config" >&2
    exit 1
fi
# The line that says where a warning comes from, and what is above it.
if grep -B 6 '─ usage-rules\.md:' "$tmp/ex_doc" >&2; then
    exit 1
fi
echo "usage-rules.md refers to nothing that does not exist."
