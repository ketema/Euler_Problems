# Problem 16 in D: power digit sum

2^15 = 32768 and the sum of its digits is 26. What is the sum of the digits of 2^1000? Answer: **1366**.

The function carries D's native contracts: `in` rejects an exponent outside 0..10000 (naming PRE-1), and two `out` clauses check every result (at least 1, and congruent to 2^n modulo 9). Contracts run in a normal build; `-release` removes them.

| Path | Contents |
|---|---|
| `requirements/TSR.md` | Specification: exact answers, limits, checks, failure message format |
| `tests/power_digit_sum_test.d` | Tests, written first |
| `src/power_digit_sum.d` | `powerDigitSum(int exponent)` |
| `src/solution.d` | Prints the answer |

## Run

Needs LDC (`brew install ldc`). From this folder:

```sh
ldc2 -unittest -main -i -Isrc -Itests tests/power_digit_sum_test.d -of=/tmp/d16-test && /tmp/d16-test
ldc2 -i -Isrc src/solution.d -of=/tmp/d16-solution && /tmp/d16-solution
```

Compile and run as two steps: `ldc2 -unittest ... -run` skips the unit tests and exits 0, so a broken solution would look green.
