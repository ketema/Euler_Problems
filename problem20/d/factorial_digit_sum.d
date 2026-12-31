// Project Euler Problem 20: Factorial Digit Sum
//
// Contract: factorialDigitSum(n) returns the sum of the decimal
// digits of n!, for 0 <= n <= 100_000.
//   0!  = 1       -> 1
//   4!  = 24      -> 6
//   5!  = 120     -> 3
//   10! = 3628800 -> 27   (example from the problem statement)
//   100!          -> 648  (the answer)
//
// Inputs outside the contract are refused: the function carries an
// `in` contract (checked in non-release builds), and the command-line
// front end validates its argument and exits nonzero on bad input.

module factorial_digit_sum;

enum int maxN = 100_000;

int factorialDigitSum(int n)
in
{
    assert(n >= 0, "factorialDigitSum: n must be >= 0");
    assert(n <= maxN, "factorialDigitSum: n must be <= 100_000");
}
do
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

/// Validate a command-line argument and produce the output line for
/// it, or an error message. Kept separate from main so the refusal
/// behavior is unit-testable.
string solve(string arg, out bool ok)
{
    import std.conv : ConvException, to;
    import std.format : format;

    int n;
    try
        n = to!int(arg);
    catch (ConvException)
    {
        ok = false;
        return format("error: '%s' is not an integer", arg);
    }
    if (n < 0 || n > maxN)
    {
        ok = false;
        return format("error: n must be between 0 and %d, got %d", maxN, n);
    }
    ok = true;
    return to!string(factorialDigitSum(n));
}

unittest
{
    // Statement examples and the answer.
    assert(factorialDigitSum(0) == 1);
    assert(factorialDigitSum(4) == 6);
    assert(factorialDigitSum(5) == 3);   // catches a dropped last multiplication: (5-1)! sums to 6
    assert(factorialDigitSum(10) == 27);
    assert(factorialDigitSum(100) == 648);
}

unittest
{
    // Cross-check against an independent plain-integer factorial for
    // every n where it fits in a long (0..20).
    import std.conv : to;
    long fact = 1;
    foreach (n; 0 .. 21)
    {
        if (n > 0)
            fact *= n;
        int expected = 0;
        for (long v = fact; v > 0; v /= 10)
            expected += v % 10;
        if (fact == 0)
            expected = 0;
        assert(factorialDigitSum(n) == expected,
            "mismatch at n=" ~ to!string(n));
    }
}

unittest
{
    // Contract refusals: negative and over-bound inputs assert.
    import std.exception : assertThrown;
    import core.exception : AssertError;

    assertThrown!AssertError(factorialDigitSum(-1));
    assertThrown!AssertError(factorialDigitSum(int.max));
}

unittest
{
    // Front-end behavior, including the exact printed output.
    bool ok;
    assert(solve("5", ok) == "3" && ok);
    assert(solve("100", ok) == "648" && ok);
    solve("-1", ok);
    assert(!ok);
    solve("2147483647", ok);
    assert(!ok);
    solve("abc", ok);
    assert(!ok);
}

void main(string[] args)
{
    import std.stdio : stderr, writeln;

    if (args.length > 2)
    {
        stderr.writeln("usage: factorial_digit_sum [n]");
        import core.stdc.stdlib : exit;
        exit(2);
    }
    bool ok;
    auto line = solve(args.length == 2 ? args[1] : "100", ok);
    if (!ok)
    {
        stderr.writeln(line);
        import core.stdc.stdlib : exit;
        exit(1);
    }
    writeln(line);
}
