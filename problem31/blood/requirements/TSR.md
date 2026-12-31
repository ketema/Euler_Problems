# Test specification review — Euler 31, Blood

## 1. Behavior
[Problem 31](https://projecteuler.net/problem=31) asks how many ways make £2. REQ-B1: `pub fn ways(pence: u8) -> u64` in namespace `coin_sums` counts distinct unordered selections of UK coins worth exactly `pence`. Unlimited coins of each denomination: 1, 2, 5, 10, 20, 50, 100 and 200 pence.

## 2. Domain and contract
All inputs 0 through 255 are valid. REQ-B2: zero has one selection (empty); reversing the same coins never creates a new selection. REQ-B3: the standalone program prints `73682` followed by a newline.

## 3. Exact oracles
Pence → count: 0 → 1, 1 → 1, 2 → 2, 3 → 2, 4 → 3, 5 → 4, 10 → 11, 20 → 41, 50 → 451, 99 → 4366, 100 → 4563, 199 → 71898, 200 → 73682, 201 → 75173, 255 → 219170. Cross-checked against the repository's Python solution. At 3p the only selections are three pennies or a penny and a 2p coin.

## 4. Discrimination
Exercise the empty selection, order invariance, denomination boundaries, neighbors of the puzzle target and the upper input bound. Reject constant puzzle answers and omission of the £2 coin. Check stdout independently.

## 5. Failure messages
Identify the case, requirement and reason, expected count, actual count and behavioral guidance. No algorithm hints. No external services or fixtures.
