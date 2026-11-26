# Three changes to the compiler, before and after, 2026-11-26

Tasks 146, 149 and 148, each timed against the tree before it, side by side, on V8: the canonical
suite under the tier and built ahead of time, and the `run_codegen.js` groups of each change. `run.sh`
says how; it ran 09:55-12:26 on mains power, the load 1.5-2.0 but for two spikes (below), and the
machine did not sleep (`pmset -g log`). Node 24.11.1, an Apple M1 Pro.

| copy | what |
|---|---|
| B | commit `4ac24d5`, before the three, with `stack-budget-2026-11-25/budget.patch`, which leaves the budget at 65,536 |
| F | B with task 146's fix, commit `f0ce252`: a procedure entered with the whole stack room runs |
| L | F with task 149, commit `3fd39cd`: a loop placed inside its procedure where its value is wanted, and R171's fix to loops on raw doubles' temporaries |
| X | L with task 148, commit `54ebae2`: inexact complex arithmetic ahead of the tower |

Each copy has its own prebuilt tables and its own `sjscompiler` program, made from its own compiler.
The suite ran in two passes, B F L X and then X L F B, so that drift falls on each copy alike;
`compare_runs.mjs` takes a program's time in a copy as the mean of its two cells, each the median of
its samples, and a class's figure as the geometric mean of its programs' ratios, the copy before's
time over the copy after's, so above 1 is faster.

## The suite

| class | F over B: ahead | tier | L over F: ahead | tier | X over L: ahead | tier |
|---|---|---|---|---|---|---|
| bignum (2) | 1.00 | 1.00 | 0.99 | 0.98 | 1.02 | 1.02 |
| call (8) | 1.00 | 0.99 | 1.00 | 1.00 | 1.01 | 1.01 |
| continuation (3) | 1.00 | 1.00 | 1.01 | 1.00 | 0.98 | 0.99 |
| fixnum (4) | 1.00 | 1.00 | 1.02 | 1.01 | 1.02 | 1.02 |
| flonum (9) | 1.00 | 1.00 | 1.02 | 1.03 | 1.11 | 1.10 |
| list (18) | 1.00 | 0.99 | **1.05** | **1.04** | 0.99 | 1.00 |
| string (4) | 1.00 | 1.01 | 1.00 | 1.00 | 1.00 | 1.00 |
| vector (4) | 1.02 | 1.00 | 1.02 | 1.02 | 1.01 | 1.00 |
| all (52) | 1.00 | 1.00 | 1.02 | 1.02 | 1.02 | 1.02 |

Programs that moved by more than 5%, ms, in both passes alike:

| change | program | ahead: before | after | ratio | tier: before | after | ratio |
|---|---|---|---|---|---|---|---|
| 149 | `triangl` | 131.5 | 97.3 | 1.35 | 127.9 | 101.8 | 1.26 |
| 149 | `destruc` | 2.58 | 1.92 | 1.34 | 3.02 | 2.49 | 1.21 |
| 149 | `simplex` | 0.0087 | 0.0075 | 1.16 | 0.0097 | 0.0079 | 1.23 |
| 149 | `puzzle` | 5.31 | 4.74 | 1.12 | 5.90 | 5.38 | 1.10 |
| 149 | `maze` | 0.332 | 0.299 | 1.11 | 0.412 | 0.373 | 1.10 |
| 149 | `matrix` | 2.79 | 2.62 | 1.07 | 3.15 | 2.96 | 1.07 |
| 148 | `mbrotZ` | 23.5 | 9.55 | 2.46 | 25.1 | 11.3 | 2.22 |

- **146's fix is neutral**, 1.00 in both tiers and every class within 2%. Its test runs only when a
  procedure is short of room, so a procedure with room never makes it.
- **149 gains the list class 4-5%**, and nothing is slower by more than the noise. `simplex`, which
  set it off, is 1.16-1.23 faster, still behind Hoot's 0.0047 ms; `fft`, whose inner loop was made
  the same way, gains 2-4%, its loops being long.
- **148 makes `mbrotZ` 2.2-2.5 times faster**, which is the flonum class's 1.10. Built ahead of time
  it is 9.55 ms, behind Hoot's 4.6 and a copy by hand at 2.0. A copy with only `mul` and `add`
  patched to take two complex numbers first had measured 6.3 (`hoot-wins-2026-11-25/`), timed once
  outside this harness; what the difference is has not been looked at.

Two programs are noisy in every copy and moved only in one pass: `lattice` under the tier (one cell
of F at 0.076 ms, the others 0.058-0.062) and `array1` built ahead of time (0.62-0.72 ms throughout).

Two load spikes, 11:13-11:14 and 12:13-12:15, came from elsewhere on the machine. The first fell in
pass X-2, on `mazefun`, `quicksort`, `conform`, `earley` and `graphs` (load 3-5 as each finished),
each within 2% of its time in X-1. The second fell on SpiderMonkey's runs (`stack-budget-2026-11-25/`).

## The code-generation groups

Compiled, ns a call, best of five, the two passes:

| group | B | F | L | X |
|---|---|---|---|---|
| recursion, 100 levels | 1160 / 1159 | 1171 / 1160 | 1163 / 1160 | 1173 / 1161 |
| deep recursion, 20,000 levels (µs) | 1664 / 1637 | 1759 / 1682 | 1689 / 1660 | 1717 / 1678 |
| deep recursion, 100,000 levels (µs) | 10081 / 9853 | 10431 / 10113 | 10150 / 9944 | 10272 / 9911 |
| five turns of a loop, each entering one of six whose value it wants | 402 / 394 | 408 / 396 | **176 / 172** | 172 / 172 |
| a loop of three turns whose value is wanted | 35.4 / 35.2 | 36.3 / 34.9 | **11.8 / 11.7** | 11.6 / 11.8 |
| a loop inside a loop, in tail position (task 110) | 73.0 / 71.8 | 75.3 / 71.7 | 72.7 / 71.8 | 71.6 / 71.7 |
| two inexact complex numbers: `*` | 78.0 / 75.8 | 77.3 / 77.6 | 79.7 / 76.1 | **54.3 / 53.8** |
| two inexact complex numbers: `+` and `-` | 153 / 149 | 152 / 150 | 155 / 149 | **75.3 / 74.2** |
| `real-part` and `imag-part` of one, and `+` | 27.8 / 27.1 | 27.7 / 27.1 | 28.7 / 27.0 | **16.4 / 16.0** |
| exact integers: `+` and `=` | 2.8 / 3.0 | 3.1 / 2.9 | 3.3 / 3.0 | 2.8 / 2.9 |
| flonums: `*`, `-` and `<` | 6.7 / 6.7 | 6.9 / 6.6 | 7.0 / 7.0 | 6.8 / 6.6 |

A loop whose value is wanted is 2.3-3.0 times faster placed inside its procedure; two complex numbers
add and subtract twice as fast, and multiply 1.4 times as fast. Deep recursion varies 2-6% between
copies whose recursion code is the same (F, L and X), which is its noise; the interpreter's figures,
in the `codegen-*.txt` files, are level throughout.
