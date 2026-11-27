# A loop on raw doubles holding a double of a bound it is given, 2026-11-27

Task 88's first lever. The copy of a loop run on raw doubles dropped an outer local it only
compares a double with -- a bound given to the procedure, say -- since held raw it would fail the
copy's entry test whenever it is exact, and boxed again after the loop it would come back inexact.
So each such comparison went through the tower: in `run_codegen.js` 465 ns for 64 turns of a loop
whose bound is a flonum given to it, where the same loop with a constant bound took 110 (found by
141). The copy now holds a double of such a local in a variable of its own, made as the copy is
entered when the local is a number held as a double, exact or not -- a JavaScript number or a
`Flonum` -- and the comparison, or arithmetic beside a raw double, is JavaScript's; the local itself
is left as it was (`double-partners` in `src/compiler/emit.scm`). A rational or a bignum bound
leaves the loop as written.

Two trees, each a copy with its own prebuilt tables and `sjscompiler`:

- **A**, commit a94d0cd, before it;
- **B**, commit 8188afd, with it.

`run.sh`, in turns A B B A: `run_codegen.js`'s group `loops on small integers` in both tiers
(`codegen-*.txt`), and the suite's flonum class with `sjscompiler`, under the tier and built ahead
of time (`*.jsonl`). Node 24.11.1, an Apple M1 Pro, on mains power, five-minute load 1.7-2.0.

## The loop

ns a call, compiled, the baseline subtracted, each tree's two passes:

| workload | A | B | A over B |
|---|---|---|---|
| a counter in a loop on raw doubles, 64 turns | 109.9, 109.1 | 109.0, 109.1 | 1.00 |
| the same, the bound a flonum given to it | 471.3, 466.3 | 117.0, 117.1 | **4.0** |
| a loop of 1,001 turns summing small integers | 526.6, 519.7 | 519.9, 520.1 | 1.00 |
| a loop filling a vector of 100 | 284.1, 280.9 | 281.2, 281.0 | 1.00 |
| 100 turns, the sum leaving 32 bits after 43 | 214.6, 214.1 | 211.5, 210.6 | 1.01 |

The loop given its bound is now within 8 ns of the loop with a constant one. Interpreted, nothing
moves.

## The suite

Level, the flonum class 1.002 under the tier and 0.999 built ahead of time, every program within
1%: none of the suite's loops compares a double with a bound given to it. The lever is for code
that does -- a loop to a limit passed in -- which the suite's kernels write as constants.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `codegen-*.txt`: the group.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: the suite's records.
