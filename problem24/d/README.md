# Euler 24 — lexicographic permutations in D

From this folder with LDC 1.41.0 (DMD 2.111.0) on Linux:

```sh
out=$(mktemp -d)
ldc2 -of="$out/tests" src/permutations.d tests/permutations_test.d
"$out/tests"
ldc2 -O -release -of="$out/answer" src/permutations.d src/main.d
"$out/answer"
```

Expected output: `2783915460`. The tests are silent on success. See [the specification](requirements/TSR.md) for the one-based input contract.

For each prefix, the remaining first digits partition the list into equal-sized blocks. Select the block containing the requested rank and continue within it. Returning a string preserves leading zeros. The largest block count is 10!, which fits in a `uint`. Invalid inputs throw even with `-release`.

The test oracle instead walks the permutations in order with Phobos. It compares every rank for sizes 1–6, then checks three ten-digit results and five invalid requests.
