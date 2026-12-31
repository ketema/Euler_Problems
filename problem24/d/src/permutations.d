module permutations;

string permutation(uint size, uint rank)
out (result)
{
    assert(result.length == size);
}
do
{
    if (size < 1 || size > 10)
        throw new Exception("size must be between 1 and 10");

    uint block = 1;
    foreach (i; 2u .. size + 1)
        block *= i;

    if (rank < 1 || rank > block)
        throw new Exception("rank must be between 1 and size!");

    auto digits = "0123456789".dup;
    char[10] result;
    uint offset = rank - 1;

    foreach (pos; 0u .. size)
    {
        uint remaining = size - pos;
        block /= remaining;
        uint pick = offset / block;
        offset %= block;
        result[pos] = digits[pick];

        foreach (i; pick + 1 .. remaining)
            digits[i - 1] = digits[i];
    }

    return result[0 .. size].idup;
}
