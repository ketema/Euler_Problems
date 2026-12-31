#!/usr/bin/env bash
# Proves the crate, runs its tests, checks the answer, and checks that wrong versions are refused.
# Usage: RATTLE=/path/to/rattle/rattle tests/check.sh [more Bazel flags, such as --jobs=6]
set -u
: "${RATTLE:?set RATTLE to the rattle/ folder of a Rattle clone that has build/rattle}"
here=$(cd "$(dirname "$0")/.." && pwd) || exit 1
flags=("--override_module=rattle=$RATTLE" "$@")
work=$(mktemp -d) || exit 1
trap 'rm -rf "$work"' EXIT
failed=0

fail() { # what, why, expected, actual, guidance
  printf 'FAILED: %s\n  Why: %s\n  Expected: %s\n  Actual: %s\n  Guidance: %s\n' "$@" >&2
  failed=1
}

cp -R "$here" "$work/crate" && cd "$work/crate" || exit 1

if bazel build "${flags[@]}" //:names_scores > "$work/proof.log" 2>&1; then
  echo "ok: POST-1 to POST-4 are proved"
else
  grep -E -A12 '^(ERROR|error)' "$work/proof.log" >&2
  fail "proof of names_scores" "POST-1 to POST-4 (REQ-001 to REQ-004)" "the build proves every clause" \
    "the build refused the crate" "make the code meet the clause named above; do not weaken the clause"
  exit 1
fi

if bazel test "${flags[@]}" --test_output=errors //tests:test > "$work/tests.log" 2>&1; then
  echo "ok: TC-001 to TC-006"
else
  cat "$work/tests.log" >&2
  fail "worked examples (the test's name is above)" "POST-1 to POST-3, as the test's comment says" \
    "the hand-worked answer in requirements/TSR.md" "a different answer" "the specification or the code disagrees with the worked example"
fi

names=${NAMES:-$here/../names.txt}
bazel run "${flags[@]}" //app < "$names" > "$work/got" 2> "$work/app.log"
status=$?
printf '871198282\n' > "$work/want"
if [ "$status" -eq 0 ] && cmp -s "$work/want" "$work/got"; then
  echo "ok: TC-007 printed 871198282"
else
  fail "TC-007 final answer" "POST-5 (REQ-005)" "exit 0 and exactly 871198282" \
    "exit $status and $(head -c 200 "$work/got")" "print only the total of names.txt and a newline"
fi

# Each wrong version changes one line of the code. The build has to refuse it.
refuse() { # description, sed script
  cp "$here/src/lib.rt" src/lib.rt
  sed -e "$2" "$here/src/lib.rt" > src/lib.rt
  if cmp -s "$here/src/lib.rt" src/lib.rt; then
    fail "TC-008 $1" "the check itself" "the wrong version differs from the code" "nothing changed" "update this check to match the code"
  elif bazel build "${flags[@]}" //:names_scores > "$work/wrong.log" 2>&1; then
    fail "TC-008 $1" "POST-1 to POST-4" "the build refuses the wrong version" "the build accepted it" "the contract is too weak"
  elif ! grep -q 'Checking the theorem' "$work/wrong.log"; then
    cat "$work/wrong.log" >&2
    fail "TC-008 $1" "the check itself" "the proof is what fails" "the build failed for another reason" "see the log above"
  else
    echo "ok: TC-008 refused: $1"
  fi
}
refuse "positions counted from 0" 's/position\.checked_mul/(position - 1).checked_mul/'
refuse "the sort removed" '/names\.sort_unstable();/d'
refuse "always None" 's/names\.sort_unstable();/names.sort_unstable(); return None;/'

exit "$failed"
