# Test specification review — Euler 24, D

## 1. Behavior
[Problem 24](https://projecteuler.net/problem=24) asks for the millionth ordering of the digits 0 through 9, in lexicographic order. REQ-D1: `permutation(uint size, uint rank)` in module `permutations` returns a string containing each digit from 0 through `size - 1` once. Rank is one-based. Leading zeros are significant.

## 2. Domain and contract
REQ-D2: sizes 1 through 10, ranks 1 through `size!`. Throw `Exception` on any argument outside that domain, including in release mode. REQ-D3: the standalone program prints `2783915460` followed by a newline.

## 3. Exact oracles
Size 1: rank 1 is `0`. Size 3, ranks 1–6: `012`, `021`, `102`, `120`, `201`, `210`. Size 10: ranks 1, 1000000 and 3628800 are `0123456789`, `2783915460`, `9876543210`. Reject (0,1), (11,1), (3,0), (3,7), (10,3628801).

## 4. Discrimination
Compare every small ordering with an independent lexicographic enumeration. Reject zero-based ranks, dropped initial zeros, accidental acceptance of oversized ranks and a constant puzzle answer. Check stdout independently.

## 5. Failure messages
Each failure identifies the case and violated requirement, expected and actual values, and behavioral guidance. Guidance must not reveal the implementation. No external services or fixtures.
