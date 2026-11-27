# Loops on small integers, 2026-11-26

Task 141. A loop whose body calls nothing but inlined primitives runs first as a copy in which its
integer variables are small integers -- those that fit in 32 bits -- tested as it is entered and
at the head of each iteration, with `+`, `-` and the comparisons of such values JavaScript's
operators alone; when one is no longer small, the copy leaves for the ordinary loop at the head of
an iteration, where nothing of it has run. `mbrot`'s loop on raw doubles holds its counter the same
way. The ceiling this was built to reach is in `slow-paths-2026-11-26/`: `sum` 2.29x, `mbrot` 1.63x,
measured under the tier.

Three trees, each a copy with its own prebuilt tables and its own `sjscompiler`:

- **A**, commit 3ff7cb0, before 141;
- **B**, commit 984d7ab, 141 as first committed;
- **C**, commit 184ba5f, 141 corrected: an outer local tested on entry only when an operation on
  small integers uses it, no copy on small integers alone for a loop doing other arithmetic, and
  the loop's small variables made 32-bit integers as the copy is entered (`i = i | 0`, the same
  value).

`run.sh` runs the suite under the tier (`sjs-tier`) and built ahead of time (`sjs-ahead`), profile
full, in two passes, the second in reverse order, with the code-generation groups of
`benchmarks/run_codegen.js` between them; `compare_runs.mjs` sets two sets of records side by side,
a program's time the mean of its cell medians, a class's ratio the geometric mean of its programs'.
Node 24.11.1, an Apple M1 Pro, on mains power, load 1.2-2.9, no sleep in either (`pmset -g log`).

## A against B, as first committed

`A-1`, `B-1`, `B-2`, `A-2`. Ratios A over B, above 1 faster:

| class | tier | ahead |
|---|---|---|
| fixnum (4) | **1.240** | 1.007 |
| flonum (9) | 1.054 | 1.041 |
| all (52) | 1.023 | 1.006 |

| program | tier, ms | ahead, ms |
|---|---|---|
| `sum` | 0.012 → 0.005, **2.28** | 0.012 → 0.012, **1.00** |
| `mbrot` | 1.310 → 0.802, **1.63** | 1.302 → 0.795, **1.64** |
| `array1` | 0.766 → 0.766 | 0.664 → 0.619, 1.07 |
| `mbrotZ` | 11.19 → 11.16 | 9.42 → 10.60, **0.89** |

Under the tier, the ceiling, to the hundredth. Built ahead, `sum` gained nothing and `mbrotZ` lost
12%.

## Why: `sum` built ahead

`sum_shapes.mjs` has the loop of `sum`'s `run` as the compiler builds it ahead, alone, in three
shapes, its copy followed by the general loop in one function as the compiler makes it.
Microseconds per run of 10,001 turns:

| shape | V8 inlining | inlining off |
|---|---|---|
| guarded: tested at the head of each iteration (B) | 5.05 | **10.37** |
| unguarded: no test at the head, unsound | 5.06 | 5.05 |
| typed: `i = i \| 0` and `sum = sum \| 0` as it is entered (C) | 5.05 | 5.05 |

The test at the head costs twice the loop's time unless TurboFan knows the variables are 32-bit
integers, which it learns only by inlining the procedure into a caller that shows it what they are
given -- as the tier's harness does and a program built ahead does not. The variables are shared
with the general loop, which assigns them whatever the slow paths return, so without that, each
test is a real one. Making them 32-bit integers as the copy is entered, the same values, tells
TurboFan what they hold, and it drops the test. The whole program built ahead, 100,000 runs: A
1.25 s, B 1.16, C 0.527.

## Why: `mbrotZ` built ahead

`mbrotZ`'s `count` loop counts with a small integer beside a complex number, compared with a flonum
bound given to it. Two faults:

- **The copy was never entered.** Every local from outside the loop that was an operand of `+`, `-`
  or a comparison was tested as the copy was entered, whatever it was added to or compared with: the
  bound, a `Flonum` box, and `z0`, complex, failed the test every time. The same fault cost a loop
  on raw doubles comparing with a flonum bound given to it its copy on doubles: the code-generation
  workload "the bound a flonum given to it", 483 ns in A, 629 in B.
- **A copy holding only the counter is not free either.** With the test fixed, the copy was entered,
  and `mbrotZ` was still slower: 2.85 s in A, 3.18 with that fix alone, 300 runs built ahead. With
  V8's cumulative inlining budget raised (`--max-inlined-bytecode-size-cumulative=5000`) the two
  are equal, 2.136 and 2.132 s: the loop's body twice over takes the budget that inlined something
  hotter, and a counter on small integers beside arithmetic on complex numbers gains nothing to pay
  for it.

C tests only the outside locals that an operation on small integers uses, and makes no copy on
small integers alone for a loop that does other arithmetic.

## A against C, corrected

`A-3`, `C-1`, `C-2`, `A-4`. Ratios A over C:

| class | tier | ahead |
|---|---|---|
| fixnum (4) | **1.241** | **1.255** |
| flonum (9) | 1.057 | 1.055 |
| all (52) | 1.026 | 1.026 |

| program | tier, ms | ahead, ms |
|---|---|---|
| `sum` | 0.012 → 0.005, **2.29** | 0.013 → 0.005, **2.41** |
| `mbrot` | 1.312 → 0.803, **1.63** | 1.303 → 0.792, **1.64** |
| `array1` | 0.769 → 0.765 | 0.643 → 0.628, 1.02 |
| `mbrotZ` | 11.25 → 11.26 | 9.45 → 9.72, 0.97 |

No other program moves by more than 5% but one cell: `slatex` built ahead, 33.9 ms in `C-2`, every
sample slow, against 28.5 in `C-1` and 28.6 and 29.4 in A.

`mbrotZ` built ahead is level: its build in C differs from A's only in a copy in the standard
library's `length`, which its timed loop does not call, and the two builds timed alone, alternating,
300 runs: A 2.92, 2.91, 2.94 s; C 2.88, 2.88, 2.90. The 3% between the copies in the suite is
drift between the two trees, in the same direction in both passes. `array1` built ahead is bimodal
in A (`slow-paths-2026-11-26/`): 0.703, 0.624, 0.646, 0.639 ms across the four passes, and 0.619 to
0.629 in each pass of B and C.

## The code-generation group

`run_codegen.js --only 'loops on small integers'`, ns per call, best of five, compiled; each cell
the mean of the two runs of its tree, A's those beside C (`codegen-*.txt`; B's from `codegen-small-B-*.txt`, the group
having failed in the first runs on a workload that returned a vector, since fixed):

| workload | A | B | C | A over C |
|---|---|---|---|---|
| a loop of 1,001 turns summing small integers | 2,530 | 521 | 525 | **4.82** |
| a loop filling a vector of 100 | 281 | 281 | 284 | 0.99 |
| a counter in a loop on raw doubles, 64 turns | 123 | 109 | 110 | 1.12 |
| the same, the bound a flonum given to it | 487 | 629 | 465 | 1.05 |
| 100 turns, the sum leaving 32 bits after 43 | 348 | 211 | 212 | 1.65 |

B's "bound given" figure was taken on its own after the group gained the workload. In the
`nested loops` group, "55 turns of one loop, for comparison" went from 112 ns to 32, the same loop
shape; the other groups are level.

The loop on raw doubles with a flonum bound given to it still takes four times the loop with a
constant bound: the bound is a `Flonum` box, and the copy on doubles compares the raw `z` with it
through `$gt`, boxing `z` each turn. A copy on doubles could hold such an outside flonum raw, unboxed
as it is entered; a follow-up in `docs/compiler_plan.md`.

## Files

- `run.sh`: the measurement, `zsh run.sh <first copy> <second copy> <out dir> [<names> <passes>]`.
- `A-*.jsonl`, `B-*.jsonl`, `C-*.jsonl` and their `.log`s: the records, by tree and pass.
- `codegen-*.txt`, `codegen-small-*.txt`: the code-generation groups.
- `compare_runs.mjs`: `node compare_runs.mjs A-3,A-4 C-1,C-2`.
- `sum_shapes.mjs`: the three shapes of `sum`'s loop.
