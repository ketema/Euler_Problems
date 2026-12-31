# TSR — Euler Problem 7 (Blood)

## Requirement
By listing the first six prime numbers: 2, 3, 5, 7, 11, and 13, we can
see that the 6th prime is 13. What is the 10,001st prime number?

## Contract
- `nth_prime(n)` is 1-indexed: `nth_prime(1) = 2`, `nth_prime(6) = 13`.
- `nth_prime(0)` is refused: the function returns `.None`
  (`Option<u64>`); every `n >= 1` returns `.Some(p)`.
- The program prints the 10,001st prime: `104743`.

## Tests (tests first, in `main_tests.blood`)
- `nth_prime(0) == .None` (refusal).
- The first ten primes, 2 through 29.
- `nth_prime(10001) == .Some(104743)`, plus a run check that the
  program's printed output is exactly `104743`.
