# Test Specification Review - Euler Problem 22: Names Scores (Rattle)

## Problem Statement

Sort the names in `names.txt` into alphabetical order. A name's value is the sum of its letters, with A = 1 to Z = 26. Its score is its value times its position in the sorted list, counting from 1.

COLIN is worth 3 + 15 + 12 + 9 + 14 = 53 and is the 938th name, so its score is 938 * 53 = 49714.

What is the total of all the scores?

## Requirements

### REQ-001: Alphabetical Order
The names SHALL be scored in alphabetical order, where a name comes before any longer name that starts with it. Sorting SHALL neither add, drop nor change a name.

### REQ-002: Name Value
A name's value SHALL be the sum of its capital letters, with A = 1 to Z = 26. Any other byte adds 0.

### REQ-003: Total
The total SHALL be the sum of position * value over the sorted names, with positions counted from 1.

### REQ-004: No Silent Overflow
The solution SHALL give no total when the true total does not fit in 64 bits, and SHALL give the total in every other case.

### REQ-005: Project Euler Answer
The total for `problem22/names.txt` SHALL be 871198282.

## Contract (language-native: Rattle `ensures`, proved by the build)

`total_score(names: &mut [&str]) -> Option<u64>`

| Clause | Statement | Verification |
|---|---|---|
| POST-1 `permutes` (REQ-001) | the names afterwards are a permutation of the names before | tool |
| POST-2 `alphabetical` (REQ-001) | the names afterwards are sorted by their bytes | tool |
| POST-3 `total` (REQ-002, REQ-003, REQ-004) | `Some(n)` means n is exactly the specified total of the sorted names | tool |
| POST-4 `overflow` (REQ-004) | `None` means the specified total is at least 2^64 | tool |
| POST-5 (REQ-005) | the program prints 871198282 for `names.txt` | execution |

The build proves POST-1 to POST-4 for every input. POST-4 is what stops a function that always gives `None` from passing.

The proof covers scoring. It does not cover splitting the file into names, because Rattle's library says nothing about what `split` yields. TC-007 tests that part.

## Test Cases (Expected Behaviors)

A proof is only as good as its specification, so TC-001 to TC-006 check the specified total against answers worked out by hand.

### TC-001: Worked Example
- [COLIN] -> 53

### TC-002: No Names
- [] -> 0

### TC-003: Order Matters
- [B, A] -> 1 * 1 + 2 * 2 = 5. Without sorting it would be 4.

### TC-004: Names Are Left Sorted
- [B, A] becomes [A, B]

### TC-005: Shorter Name First
- [AB, A] -> 1 * 1 + 2 * 3 = 7. The other order would give 5.

### TC-006: Repeated Names
- [A, A] -> 1 + 2 = 3

### TC-007: Final Answer
- `names.txt` on standard input -> stdout is exactly `871198282` and a newline, exit status 0

### TC-008: Wrong Programs Are Refused
Each change below, made on its own, SHALL make the build fail:
- positions counted from 0
- the sort removed
- a body that always gives `None`

## Error Message Standards (5-Point)

Each test failure MUST provide:
1. What failed (test name)
2. Why (which requirement or clause violated)
3. Expected behavior (specification)
4. Actual behavior (what happened)
5. Guidance (behavioral only - WHAT to fix, not HOW)

Rattle's assertions print no message outside an unconfined crate, so `tests/check.sh` prints the five points.

## Architectural Constraints

### AC-001: Module Layout
- `specs/Lib.antt` - what the total means
- `src/lib.rt` - `pub fn total_score`
- `proofs/` - loop invariants and lemmas
- `app/` - reads standard input and prints the answer
- `tests/` - tests only

### AC-002: Standard Library First
No third-party packages.

### AC-003: No Weakened Proofs
No `proved = False`, `unproved` or `axioms` for the scoring crate.
