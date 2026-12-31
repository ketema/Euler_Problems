#!/bin/sh
# Build Euler Problem 20 (D) and verify exact program output,
# including the no-argument default (100! -> 648) and refusals.
set -eu
cd "$(dirname "$0")/.."
LDC="${LDC:-ldc2}"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
"$LDC" -O -of "$tmp/fds" factorial_digit_sum.d

out="$("$tmp/fds")"
[ "$out" = "648" ] || { echo "FAIL: no-arg output expected '648', got '$out'" >&2; exit 1; }

out="$("$tmp/fds" 5)"
[ "$out" = "3" ] || { echo "FAIL: arg 5 expected '3', got '$out'" >&2; exit 1; }

if "$tmp/fds" -1 >/dev/null 2>&1; then
    echo "FAIL: arg -1 must exit nonzero" >&2
    exit 1
fi
echo "OK: outputs 648 (default), 3 (arg 5), -1 refused"
