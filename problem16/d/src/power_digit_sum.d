/// Euler problem 16: the sum of the digits of 2^n.
module power_digit_sum;

import std.bigint : BigInt;
import std.conv : to;

private int twoToTheNModNine(int exponent) pure nothrow @safe @nogc
{
    int remainder = 1;
    foreach (_; 0 .. exponent)
        remainder = (remainder * 2) % 9;
    return remainder;
}

/// Sum of the base-10 digits of 2^exponent, computed exactly.
int powerDigitSum(int exponent)
in (exponent >= 0 && exponent <= 10_000, "PRE-1: exponent must be in 0..10000")
out (result; result >= 1, "POST-1: 2^n has at least one non-zero digit")
out (result; result % 9 == twoToTheNModNine(exponent), "POST-2: digit sum must be congruent to 2^n modulo 9")
{
    BigInt power = 1;
    power <<= exponent;
    int sum = 0;
    foreach (digit; power.to!string)
        sum += digit - '0';
    return sum;
}
