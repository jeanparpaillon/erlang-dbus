#!/bin/sh
# Fails when an EUnit test makes a test and does not run it: a function `*_test' with a macro
# such as `?_assertEqual', which is for a function `*_test_'. EUnit calls the first, looks at
# nothing that it returns, and counts it as passed whatever the code does.
#
# The sources are read as `rebar3 fmt' writes them: a function starts at the start of a line,
# and the first line that ends with a dot ends it.

set -eu
cd "$(dirname "$0")/.."

awk '
    /^[ \t]*%/ { next }
    /^[a-z][A-Za-z0-9_@]*_test\(\)/ { test = $0; sub(/\(.*/, "", test); count++ }
    test != "" && /\?_[a-z]/ {
        print FILENAME ":" FNR ": " test "/0 does not run this: name it " test "_" > "/dev/stderr"
        failed = 1
    }
    /\.[ \t]*(%.*)?$/ { test = "" }
    END {
        if (!count) { print "no EUnit test is found" > "/dev/stderr"; exit 1 }
        if (!failed) print "The " count " EUnit tests run what they assert."
        exit failed
    }
' src/*.erl test/*.erl
