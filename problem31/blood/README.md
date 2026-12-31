# Euler 31 — UK coin sums in Blood

From this folder with Blood 0.0.28 and Clang 19 on Linux (set `BLOOD_CC` to your Clang executable if it is not called `clang`):

```sh
blood check
blood lint
blood test --engine vm
blood test --engine native
blood run
```

Expected output: `73682`. See [the specification](requirements/TSR.md) for the input domain and exact examples.

The running table starts with one way to make zero. After each denomination, each entry counts selections using only the coins considered so far. Visiting totals in increasing order allows repeated use of a coin without counting different orderings separately. The input type limits the table to 256 entries. The largest count is 219170 at 255p.
