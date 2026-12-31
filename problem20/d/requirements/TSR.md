# TSR — Euler Problem 20 (D)

## Requirement
n! means n × (n − 1) × … × 3 × 2 × 1. For example, 10! = 3,628,800, and
the sum of the digits in 10! is 3 + 6 + 2 + 8 + 8 + 0 + 0 = 27. Find the
sum of the digits in 100!.

## Contract
- `factorialDigitSum(n)` returns the digit sum of n! for
  `0 <= n <= 100_000`, enforced by an `in` contract.
- Known values: 0! → 1, 4! → 6, 5! → 120 → 3, 10! → 27, 100! → 648.
- The 5! case is load-bearing: an implementation that drops the last
  multiplication computes 4! for n = 5 and sums to 6, not 3.
- Bad input is refused: negative or over-bound arguments assert in the
  function contract; the command-line front end prints an error and
  exits nonzero for non-integer, negative, or over-bound arguments
  (including `2147483647`).

## Tests (in-file `unittest` blocks, D's native test mechanism)
- The known values above.
- A cross-check of n = 0..20 against an independent plain-integer
  factorial computed inside the test.
- Refusals: `factorialDigitSum(-1)` and `factorialDigitSum(int.max)`
  throw `AssertError`; `solve` returns not-ok for "-1", "2147483647",
  and "abc", and its exact output for "5" is "3" and for "100" is "648".
