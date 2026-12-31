# Euler Problem 20 — D

Requires an LDC (or DMD) D compiler.

```sh
ldc2 -unittest -run factorial_digit_sum.d   # run the test suite
ldc2 -O -of factorial_digit_sum factorial_digit_sum.d
./factorial_digit_sum        # prints 648
./factorial_digit_sum 5      # prints 3
./factorial_digit_sum -1     # error, exit 1
```
