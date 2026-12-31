/// Tests for Euler problem 16 (power digit sum). Behavior only; see requirements/TSR.md.
module power_digit_sum_test;

import core.exception : AssertError;
import std.conv : to;
import std.format : format;
import std.string : indexOf;

import power_digit_sum : powerDigitSum;

/// Five-point failure message: what failed, why, expected, actual, guidance.
private string fivePoint(string testName, string why, string expected, string actual, string guidance)
{
    return format("\n1. FAILED: %s\n2. WHY: %s\n3. EXPECTED: %s\n4. ACTUAL: %s\n5. GUIDANCE: %s\n",
        testName, why, expected, actual, guidance);
}

private void expectDigitSum(string testName, string why, int exponent, int expected)
{
    int actual;
    try
    {
        actual = powerDigitSum(exponent);
    }
    catch (AssertError e)
    {
        throw new AssertError(fivePoint(testName, why,
            "powerDigitSum(" ~ exponent.to!string ~ ") returns " ~ expected.to!string,
            "raised AssertError: " ~ e.msg,
            "Accept every exponent from 0 to 10000 and return the digit sum of 2^exponent."));
    }
    if (actual != expected)
    {
        throw new AssertError(fivePoint(testName, why,
            "powerDigitSum(" ~ exponent.to!string ~ ") returns " ~ expected.to!string,
            "returned " ~ actual.to!string,
            "Return the sum of the base-10 digits of 2^exponent, computed exactly."));
    }
}

private void expectRejected(string testName, int exponent)
{
    try
    {
        auto got = powerDigitSum(exponent);
        throw new AssertError(fivePoint(testName, "REQ-004 / PRE-1: exponent outside 0..10000 must be rejected",
            "AssertError whose message names PRE-1",
            "returned " ~ got.to!string ~ " without rejecting the exponent",
            "Reject an out-of-range exponent before computing anything."));
    }
    catch (AssertError e)
    {
        if (indexOf(e.msg, "PRE-1") < 0)
        {
            throw new AssertError(fivePoint(testName, "ERRORS-1: the rejection must name the violated clause",
                "message containing PRE-1", "message was: " ~ e.msg,
                "Name the violated clause in the rejection message."));
        }
    }
}

/// Independent oracle for POST-2: 2^n mod 9 by repeated doubling, never by digit sums.
private int twoToTheNModNine(int n)
{
    int r = 1;
    foreach (_; 0 .. n)
        r = (r * 2) % 9;
    return r;
}

// TC-001
unittest
{
    expectDigitSum("TC-001 worked example", "REQ-002: digit sum of 2^15 = 32768 is 26", 15, 26);
}

// TC-002
unittest
{
    expectDigitSum("TC-002 zero exponent", "REQ-001: 2^0 = 1, digit sum 1", 0, 1);
}

// TC-003
unittest
{
    expectDigitSum("TC-003 2^1", "REQ-002: 2^1 = 2", 1, 2);
    expectDigitSum("TC-003 2^2", "REQ-002: 2^2 = 4", 2, 4);
    expectDigitSum("TC-003 2^3", "REQ-002: 2^3 = 8", 3, 8);
}

// TC-004
unittest
{
    expectDigitSum("TC-004 2^4 = 16", "REQ-002: carry into a second digit, 1+6", 4, 7);
    expectDigitSum("TC-004 2^10 = 1024", "REQ-002: 1+0+2+4", 10, 7);
}

// TC-005
unittest
{
    expectDigitSum("TC-005 final answer", "REQ-003: Project Euler answer for 2^1000", 1000, 1366);
}

// TC-006: POST-1 and POST-2 for every n in 0..200
unittest
{
    foreach (n; 0 .. 201)
    {
        int actual = powerDigitSum(n);
        if (actual < 1)
        {
            throw new AssertError(fivePoint("TC-006 POST-1 at n=" ~ n.to!string, "POST-1: 2^n has a non-zero digit",
                "result >= 1", "returned " ~ actual.to!string,
                "Return a digit sum of at least 1 for every accepted exponent."));
        }
        int expectedMod = twoToTheNModNine(n);
        if (actual % 9 != expectedMod)
        {
            throw new AssertError(fivePoint("TC-006 POST-2 at n=" ~ n.to!string,
                "POST-2: a number and its digit sum are congruent modulo 9",
                "result % 9 == " ~ expectedMod.to!string, "result % 9 == " ~ (actual % 9).to!string,
                "Sum the digits of the exact value of 2^n."));
        }
    }
}

// TC-007
unittest
{
    int actual;
    try
    {
        actual = powerDigitSum(10_000);
    }
    catch (AssertError e)
    {
        throw new AssertError(fivePoint("TC-007 upper bound accepted", "REQ-001 / PRE-1: 10000 is inside the range",
            "no rejection", "raised AssertError: " ~ e.msg, "Accept the exponent 10000."));
    }
    if (actual < 1 || actual % 9 != twoToTheNModNine(10_000))
    {
        throw new AssertError(fivePoint("TC-007 upper bound value", "POST-1 and POST-2 at n=10000",
            "result >= 1 and result % 9 == " ~ twoToTheNModNine(10_000).to!string,
            "returned " ~ actual.to!string, "Compute 2^10000 exactly before summing digits."));
    }
}

// TC-008
unittest
{
    expectRejected("TC-008 negative exponent", -1);
}

// TC-009
unittest
{
    expectRejected("TC-009 exponent above the bound", 10_001);
}
