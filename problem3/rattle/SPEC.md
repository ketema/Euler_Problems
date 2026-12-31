# Euler Problem 3 — Rattle: contract

The prime factors of 13195 are 5, 7, 13 and 29. What is the largest
prime factor of 600851475143?

## Contract

`largest_prime_factor(n) -> u64`, total, for `n >= 2`:

- `requires { 2 ≤ n }`
- `ensures { specs.IsLargestPrimeFactor result n }` — the result is
  prime, divides `n`, and every prime divisor of `n` is at most the
  result.

Known values: 2 → 2, 4 → 2, 13195 → 29, 600851475143 → 6857.

## Method

Trial division over a shrinking cofactor `m`: every prime smaller
than the current divisor `d` has already been divided out of `m`, so
the first divisor found at each step is prime; the cofactor left when
`d > m / d` is prime (or 1, in which case the last divisor found is
the answer). Loop invariant and measure are in
`proofs/Invariants.antt`.
