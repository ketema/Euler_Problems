# Test Specification Review - Euler Problem 10: Summation of Primes (Blood)

## Problem Statement

The sum of the primes below 10 is 2 + 3 + 5 + 7 = 17.

Find the sum of all the primes below two million.

## Requirements

### REQ-001: Strict Upper Bound
The solution SHALL sum exactly the primes p with p < limit. The limit itself is excluded even when it is prime.

### REQ-002: Primality
Only primes count: 0 and 1 are not prime, and every composite is excluded.

### REQ-003: Project Euler Answer
The sum of the primes below 2,000,000 SHALL be 142913828922.

### REQ-004: Bounded Input
A limit above 5,000,000 SHALL be rejected. The rejection is part of the type of the parameter, so no unchecked limit can reach the computation.

## Contract (language-native: Blood refined type plus `ensures`)

| Clause | Statement | Verification |
|---|---|---|
| PRE-1 (REQ-004) | `Limit = u64 where self <= 5_000_000`; `Limit.check(n)` gives `.None` above the bound | test |
| POST-1 (REQ-001, REQ-002) | result == 0 when limit <= 2 | test |
| POST-2 (REQ-001) | the result never decreases as the limit grows, and grows by exactly n when n is prime and the limit moves from n to n + 1 | test |
| POST-3 (REQ-002) | the result equals the sum found by an independent trial-division oracle for every limit from 0 to 300 | test |

## Test Cases (Expected Behaviors)

### TC-001: Worked Example
- limit = 10 -> 17

### TC-002: Empty Ranges
- limit = 0, 1, 2 -> 0

### TC-003: Bound Is Exclusive
- limit = 3 -> 2; limit = 7 -> 10; limit = 8 -> 17

### TC-004: Final Answer
- limit = 2_000_000 -> 142913828922

### TC-005: Independent Oracle
- For every limit in 0..300, the result equals a trial-division sum written in the test file.

### TC-006: Step Property
- For every n in 2..300: sum(n + 1) - sum(n) is n when n is prime (by the oracle) and 0 otherwise.

### TC-007: Bound Of The Domain
- `Limit.check(5_000_000)` is `.Some`; `Limit.check(5_000_001)` is `.None`.

## Error Message Standards (5-Point)

Each test failure MUST provide:
1. What failed (test name)
2. Why (which requirement or clause violated)
3. Expected behavior (specification)
4. Actual behavior (what happened)
5. Guidance (behavioral only - WHAT to fix, not HOW)

## Architectural Constraints

### AC-001: Module Layout
- `package.blood` - package `prime_summation`
- `src/prime_summation.blood` - `pub type Limit`, `pub fn sum_primes_below(limit: Limit) -> u64`
- `src/main.blood` - prints the answer
- `tests/prime_summation_tests.blood` - tests only

### AC-002: Standard Library First
No third-party packages.

### AC-003: Contract Independence
Expected values come from this specification and from the test file's own oracle, never from the code under test.
