import permutations : permutation;
import std.algorithm : nextPermutation;
import std.format : format;

void check(uint size, uint rank, const(char)[] want)
{
    string got;
    try
        got = permutation(size, rank);
    catch (Exception e)
        throw new Exception(format(
            "REQ-D1 size=%s rank=%s: expected '%s', got Exception: %s; return the exact one-based lexicographic ordering, including leading zeros.",
            size, rank, want, e.msg), __FILE__, __LINE__, e);

    if (got != want)
        throw new Exception(format(
            "REQ-D1 size=%s rank=%s: expected '%s', got '%s'; return the exact one-based lexicographic ordering, including leading zeros.",
            size, rank, want, got));
}

void reject(uint size, uint rank)
{
    string got;
    try
        got = permutation(size, rank);
    catch (Exception)
        return;

    throw new Exception(format(
        "REQ-D2 size=%s rank=%s: expected Exception, got '%s'; reject arguments outside the domain.",
        size, rank, got));
}

void main()
{
    foreach (uint size; 1 .. 7)
    {
        auto want = cast(ubyte[]) "012345"[0 .. size].dup;
        uint rank = 1;
        do
            check(size, rank++, cast(const(char)[]) want);
        while (nextPermutation(want));
    }

    check(10, 1, "0123456789");
    check(10, 1_000_000, "2783915460");
    check(10, 3_628_800, "9876543210");

    reject(0, 1);
    reject(11, 1);
    reject(3, 0);
    reject(3, 7);
    reject(10, 3_628_801);
}
