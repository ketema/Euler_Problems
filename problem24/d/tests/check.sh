#!/bin/sh
set -eu

tmp=$(mktemp -d)
trap 'rm -f "$tmp/want" "$tmp/got" "$tmp/tests" "$tmp/tests.o" "$tmp/answer" "$tmp/answer.o"; rmdir "$tmp"' 0
trap 'exit 1' HUP INT TERM

printf '%s\n' 2783915460 >"$tmp/want"
for mode in debug release; do
    set --
    [ "$mode" != release ] || set -- -O -release
    ldc2 "$@" -of="$tmp/tests" src/permutations.d tests/permutations_test.d
    "$tmp/tests"
    ldc2 "$@" -of="$tmp/answer" src/permutations.d src/main.d

    status=0
    "$tmp/answer" >"$tmp/got" || status=$?
    if [ "$status" -ne 0 ] || ! cmp -s "$tmp/want" "$tmp/got"; then
        {
            printf '%s\n' \
                'Requirement: REQ-D3 Euler 24 exact stdout' \
                "Input: answer ($mode), no arguments" \
                'Expected: exit 0, stdout 2783915460 followed by LF' \
                "Actual: exit $status, stdout bytes (hex; empty if none):"
            od -A n -t x1 -v "$tmp/got"
            printf '%s\n' 'Fix: print only the answer and one newline, then exit 0.'
        } >&2
        exit 1
    fi
done
