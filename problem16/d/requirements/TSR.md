# Test Specification Review - Euler Problem 16: Power Digit Sum (D)

## Problem Statement

2^15 = 32768 and the sum of its digits is 3 + 2 + 7 + 6 + 8 = 26.

What is the sum of the digits of the number 2^1000?

## Requirements

### REQ-001: Exact Power
The solution SHALL compute 2^n exactly, with no rounding, for every n in 0..10000.

### REQ-002: Decimal Digit Sum
The solution SHALL return the sum of the base-10 digits of 2^n.

### REQ-003: Project Euler Answer
The digit sum of 2^1000 SHALL be 1366.

### REQ-004: Rejected Input
An exponent outside 0..10000 SHALL be rejected before any computation and never produce a number.

## Contract (language-native: D `in`/`out` contracts)

| Clause | Statement | Verification |
|---|---|---|
| PRE-1 (REQ-004) | `exponent >= 0 && exponent <= 10_000` | test |
| POST-1 (REQ-001, REQ-002) | result >= 1 (2^n has at least one non-zero digit) | test |
| POST-2 (REQ-001, REQ-002) | result % 9 == (2^n) % 9, because a number and its digit sum are congruent modulo 9 | test |
| ERRORS-1 (REQ-004) | a violated PRE-1 raises `core.exception.AssertError` whose message names `PRE-1` | test |

## Test Cases (Expected Behaviors)

### TC-001: Worked Example
- Input: n = 15
- Expected: 26 (32768 -> 3+2+7+6+8)

### TC-002: Zero Exponent
- Input: n = 0
- Expected: 1 (2^0 = 1)

### TC-003: Single Digit Powers
- Inputs: n = 1, 2, 3 -> expected 2, 4, 8

### TC-004: Carry Into A New Digit
- Input: n = 4 -> 16 -> expected 7; n = 10 -> 1024 -> expected 7

### TC-005: Final Answer
- Input: n = 1000
- Expected: 1366

### TC-006: Congruence Property
- For every n in 0..200, `digitSum(2^n) % 9 == 2^n % 9` computed independently by modular exponentiation, never by the code under test.

### TC-007: Upper Bound Accepted
- Input: n = 10000 does not raise (the number has 3011 digits).

### TC-008: Negative Rejection
- Input: n = -1 raises AssertError naming PRE-1.

### TC-009: Over Bound Rejection
- Input: n = 10001 raises AssertError naming PRE-1.

## Error Message Standards (5-Point)

Each test failure MUST provide:
1. What failed (test name)
2. Why (which requirement or clause violated)
3. Expected behavior (specification)
4. Actual behavior (what happened)
5. Guidance (behavioral only - WHAT to fix, not HOW)

## Architectural Constraints

### AC-001: Module Layout
- `src/power_digit_sum.d` - production module `power_digit_sum`, function `powerDigitSum(int exponent)`
- `tests/power_digit_sum_test.d` - tests only, importing the production module
- `dub.sdl` - `unittest` configuration with `sourcePaths "src" "tests"`

### AC-002: Standard Library First
Use `std.bigint`. No third-party packages.

### AC-003: Contract Independence
The tests SHALL NOT import any contract artifact; expected values come from this specification and from independent computation (TC-006).

## Notes for Adversarial TDD

- test-writer: BLIND to implementation. Tests describe BEHAVIOR only.
- coder: implements from the failing messages only.
- Deterministic problem: EXACT expected values, never ranges.
