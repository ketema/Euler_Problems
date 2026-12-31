#!/bin/sh
# Runs every check for Euler Problem 7 in Blood: types, lint, both test engines, exact output.
set -eu
cd "$(dirname "$0")/.."

tmp=$(mktemp -d)
trap 'rm -f "$tmp/want" "$tmp/got"; rmdir "$tmp"' 0
trap 'exit 1' HUP INT TERM

blood check
blood lint
blood test --engine vm
blood test --engine native

printf '%s\n' 104743 >"$tmp/want"
status=0
blood run >"$tmp/got" || status=$?
if [ "$status" -ne 0 ] || ! cmp -s "$tmp/want" "$tmp/got"; then
    {
        printf '%s\n' \
            'Requirement: the program prints the 10,001st prime' \
            'Input: blood run, no program arguments' \
            'Expected: exit 0, stdout 104743 followed by LF' \
            "Actual: exit $status, stdout bytes (hex; empty if none):"
        od -A n -t x1 -v "$tmp/got"
        printf '%s\n' 'Fix: print only the answer and one newline, then exit 0.'
    } >&2
    exit 1
fi
echo "ok: all checks pass, output is exactly 104743"
