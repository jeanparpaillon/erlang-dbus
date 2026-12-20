#!/bin/sh
# Fails when `docs/specification.md' and `docs/specifications.html' do not have the same
# sections, when a line of the page says nothing of what is covered, and when one that is
# covered, even partly, names no test or a test that is not run.
#
# That a test proves its line is not checked: it is for the review.

set -eu
cd "$(dirname "$0")/.."
. tools/common.sh

page=docs/specification.md
spec=docs/specifications.html
url=https://dbus.freedesktop.org/doc/dbus-specification.html

problem() {
    echo "$page: $1" >&2
    : > "$tmp/failed"
}

# The titles of the sections: those of the authors have another class, and `index' is the
# title of the whole. The file is in Latin-1, which is no valid text in a UTF-8 locale.
LC_ALL=C tr '\n' ' ' < "$spec" |
    LC_ALL=C grep -oE '<h[2-6] class="title"[^>]*><a name="[^"]*"' |
    LC_ALL=C sed 's/.*<a name="//; s/"$//' |
    grep -vx index | sort > "$tmp/sections"

# One line for each row about a section: its anchor, its coverage and its tests.
awk -F ' *[|] *' -v url="]($url#" '
    { at = index($2, url) }
    /^[|]/ && at {
        anchor = substr($2, at + length(url))
        sub(/\).*/, "", anchor)
        coverage = match($3, /^\*\*[A-Z][a-z ]*\.\*\*/) ? substr($3, 3, RLENGTH - 5) : "?"
        gsub(/[`,]/, " ", $4)
        print anchor "|" coverage "|" $4
    }' "$page" > "$tmp/rows"
cut -d '|' -f 1 "$tmp/rows" | sort > "$tmp/lines"

# Without either list there is nothing to compare, and nothing would be wrong.
if [ ! -s "$tmp/sections" ] || [ ! -s "$tmp/lines" ]; then
    echo "No section is found in $spec, or in $page." >&2
    exit 1
fi

for anchor in $(uniq "$tmp/lines" | comm -23 "$tmp/sections" -); do
    problem "no line for the section #$anchor"
done
for anchor in $(uniq "$tmp/lines" | comm -13 "$tmp/sections" -); do
    problem "#$anchor is no section of $spec"
done
for anchor in $(uniq -d "$tmp/lines"); do
    problem "more than one line for the section #$anchor"
done

# Whether the function is a test that one of the three commands runs. Common Test runs the
# cases that `all/0' and `groups/0' list, and no other.
is_run() {
    case $1 in
        *_SUITE)
            [ -f "test/$1.erl" ] && grep -q "^$2(" "test/$1.erl" &&
                awk '/^(all|groups)\(\)/ { on = 1 } on { print } /\.$/ { on = 0 }' "test/$1.erl" |
                grep -qE "(^|[^a-zA-Z0-9_])$2([^a-zA-Z0-9_]|\$)"
            ;;
        prop_*)
            case $2 in prop_*) ;; *) return 1 ;; esac
            [ -f "test/$1.erl" ] && grep -q "^$2()" "test/$1.erl"
            ;;
        *)
            case $2 in *_test | *_test_) ;; *) return 1 ;; esac
            [ -f "src/$1.erl" ] && grep -q "^$2()" "src/$1.erl"
            ;;
    esac
}

while IFS='|' read -r anchor coverage tests; do
    case $coverage in
        Covered | Partly)
            [ -n "${tests% }" ] || problem "#$anchor is covered, and names no test"
            ;;
        "Not covered" | "Out of scope") ;;
        *) problem "#$anchor does not say whether it is covered" ;;
    esac
    for test in $tests; do
        is_run "${test%%:*}" "${test#*:}" || problem "#$anchor names $test, which is not a test"
    done
done < "$tmp/rows"

if [ -f "$tmp/failed" ]; then
    exit 1
fi
echo "$page has the $(wc -l < "$tmp/sections") sections of the specification, and its tests exist."
