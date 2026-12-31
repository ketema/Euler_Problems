# Problem 10 in Blood: summation of primes

The sum of the primes below 10 is 17. What is the sum of all the primes below two million? Answer: **142913828922**.

The input limit is part of the parameter's type: `Limit = u64 where self <= 5_000_000`. The compiler refuses any number it cannot prove is in range, so callers write `Limit(n)`, which checks when the program runs, or `Limit.check(n)`, which returns an `Option`. The function also declares that the total is zero when the limit is 2 or less.

| Path | Contents |
|---|---|
| `requirements/TSR.md` | Specification: exact answers, limits, checks, failure message format |
| `tests/prime_summation_tests.blood` | Tests, written first, with their own trial-division check |
| `src/prime_summation.blood` | `sum_primes_below(limit: Limit) -> u64`, a sieve of Eratosthenes |
| `src/main.blood` | Prints the answer |

## Run

Needs Blood 0.0.28 (https://github.com/anomalyco/blood/releases/tag/v0.0.28). The language is pre-alpha, so a later version may need changes here. From this folder:

```sh
blood test
blood check
blood lint
blood run
```
