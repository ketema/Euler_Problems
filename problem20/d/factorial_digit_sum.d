// Project Euler Problem 20: Factorial Digit Sum
//
// Contract: factorialDigitSum(n) returns the sum of the decimal
// digits of n!, for n >= 0.
//   0!  = 1       -> 1
//   4!  = 24      -> 6
//   10! = 3628800 -> 27   (example from the problem statement)
//   100!          -> 648  (the answer)

module factorial_digit_sum;

int factorialDigitSum(int n)
{
    import std.bigint : BigInt;
    import std.conv : to;

    auto value = BigInt(1);
    foreach (i; 2 .. n + 1)
        value *= i;

    int sum = 0;
    foreach (char c; value.to!string)
        sum += c - '0';
    return sum;
}

unittest
{
    assert(factorialDigitSum(0) == 1);
    assert(factorialDigitSum(4) == 6);
    assert(factorialDigitSum(10) == 27);
    assert(factorialDigitSum(100) == 648);
}

void main()
{
    import std.stdio : writeln;
    writeln(factorialDigitSum(100));
}
