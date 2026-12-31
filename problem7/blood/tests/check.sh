#!/bin/sh
# Run Euler Problem 7 (Blood) and verify the printed output is
# exactly the expected answer. Exits nonzero on any mismatch.
set -eu
cd "$(dirname "$0")/.."
expected="104743"
actual="$(blood run | tr -d '[:space:]')"
if [ "$actual" != "$expected" ]; then
    echo "FAIL: expected output '$expected', got '$actual'" >&2
    exit 1
fi
echo "OK: program output is $actual"
