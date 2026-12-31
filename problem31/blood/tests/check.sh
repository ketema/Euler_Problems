#!/bin/sh
set -eu

tmp=$(mktemp -d)
trap 'rm -f "$tmp/want" "$tmp/got" "$tmp/tests" "$tmp/answer"; rmdir "$tmp"' 0
trap 'exit 1' HUP INT TERM

blood check
blood lint
blood test --engine vm
blood test --engine native

printf '%s\n' 73682 >"$tmp/want"
status=0
blood run >"$tmp/got" || status=$?
if [ "$status" -ne 0 ] || ! cmp -s "$tmp/want" "$tmp/got"; then
    {
        printf '%s\n' \
            'Requirement: REQ-B3 Euler 31 exact stdout' \
            'Input: blood run, no program arguments' \
            'Expected: exit 0, stdout 73682 followed by LF' \
            "Actual: exit $status, stdout bytes (hex; empty if none):"
        od -A n -t x1 -v "$tmp/got"
        printf '%s\n' 'Fix: print only the answer and one newline, then exit 0.'
    } >&2
    exit 1
fi
