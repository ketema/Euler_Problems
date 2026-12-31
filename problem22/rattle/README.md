# Problem 22 in Rattle: names scores

Sort the names in `../names.txt`, multiply each name's letter value by its position, and add up the results. Answer: **871198282**.

Rattle proves a program's contracts when it builds it. Here the build proves, for every list of names:

- sorting neither adds, drops nor changes a name
- the names end up in alphabetical order
- a total, when there is one, is exactly right
- there is no total only when the true one needs more than 64 bits

The proof covers `total_score`. It doesn't cover reading the file and splitting it into names, which a run on `names.txt` checks.

| Path | Contents |
|---|---|
| `requirements/TSR.md` | Specification: exact answers, contract clauses, test cases |
| `specs/Lib.antt` | What the total means, in the language of the proof |
| `src/lib.rt` | `total_score` and its contract |
| `proofs/` | Two loop invariants and one lemma |
| `tests/` | Answers worked out by hand, and `check.sh` |
| `app/` | Reads the names from standard input and prints the total |

## Run

Needs x86-64 Linux with AVX2, gcc, Bazel 9.3.1, network access for the first build, and a clone of [Rattle](https://github.com/anthropics/rattle) at `3237c149` with its compiler at `rattle/build/rattle`. Rattle is a research preview, so a later version may need changes here. From this folder:

```sh
RATTLE=/path/to/rattle/rattle tests/check.sh
```

It proves the crate, runs the tests, checks the answer, and checks that the build refuses three wrong versions of the code. To see only the answer:

```sh
bazel run --override_module=rattle=/path/to/rattle/rattle //app < ../names.txt
```
