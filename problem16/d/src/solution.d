/// Prints the answer to Euler problem 16.
module solution;

import std.stdio : writeln;

import power_digit_sum : powerDigitSum;

void main()
{
    writeln(powerDigitSum(1000));
}
