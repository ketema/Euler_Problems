# Project Euler Problem 3: Largest Prime Factor — Rattle spec

Status: crate drafted Dec 31, 2026 (BUILD.bazel, src/lib.rt,
specs/Lib.antt, proofs/Lib.antt, proofs/Invariants.antt) following
skills/rattle. NOT yet compiled or verified — first compile waits
on M6's shared-compiler access. Expected hard step on the first
pass: the lemma that the first divisor found is prime (it follows
from the invariant that no smaller prime divides the cofactor).
Module wiring (MODULE.bazel / local_path_override) to be aligned
with M6's working setup when he shares it.

## Problem

The prime factors of 13195 are 5, 7, 13 and 29.
What is the largest prime factor of the number 600851475143?

## Contract (to be formalized in AnTT specs/proofs)

`largest_prime_factor(n: u64) -> u64`, for n >= 2:

- result divides n
- result is prime
- no prime larger than result divides n

## Test cases

| n            | expected |
|--------------|----------|
| 2            | 2        |
| 4            | 2        |
| 13195        | 29       |
| 600851475143 | 6857     |

## Intended shape (per skills/rattle/SKILL.md)

- Bazel crate: BUILD.bazel with rattle_library, src/lib.rt,
  specs/Lib.antt, proofs/Lib.antt (+ Invariants as the loop needs).
- Trial division up to sqrt of the shrinking remainder; the loop
  invariant states the remaining cofactor has no prime factor
  smaller than the current divisor.
- `#[total]` on the function; done means `bazel build` exits 0
  with no open goals and no weakened contract.
