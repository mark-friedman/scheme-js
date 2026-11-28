# The copy of a loop in variables of its own, 2026-11-27

Task 150, Safari's `sum`. On JavaScriptCore's shell `sum` built ahead of time took 14 us an
iteration for its first 20,000 iterations and about 25 after: JavaScriptCore's optimizing tier, FTL,
inlines `run` into the benchmark's thunk (`--printEachDFGFTLInlineCall`), and there the copy of its
loop on small integers was slow at its test at the head of each iteration, in every form tried --
`(x | 0) === x` with or without `typeof`, a range comparison, the test after the arithmetic. With
inlining off (`--maximumInliningDepth=1`) the program took 7.5 us an iteration. The copy shared its
variables with the ordinary loop, which holds the same locals as any exact integer, and
JavaScriptCore predicts a variable's type from all its uses (R182).

By hand, in the program built ahead of time, 100,000 iterations:

| `sum` | JavaScriptCore's shell | inlining off | Safari | V8 |
|---|---|---|---|---|
| as generated | 2.36 s | 0.75 | 2.31 | 0.526 |
| the copy's variables its own | 0.74 | 0.75 | 0.67 | |
| and its comparisons tested as they are | 0.34 | 0.34 | 0.35 | 0.523 |

Built: the copy holds what it holds raw or small in variables of its own, named for their locals
(`copy-variable!` in `src/compiler/emit.scm`), given to the ordinary loop only as it leaves; and an
`if` in it tests a comparison's value as it is (`boolean-test?`), the change of commit 269e2bb,
reverted when it gained nothing in Safari, made again.

Two trees, each a copy with its own prebuilt tables and `sjscompiler`:

- **A**, commit 05988c9, before it;
- **B**, commit e2082c1, with it.

`run.sh`, in turns A B B A: the fixnum, flonum and vector classes and three list programs whose loops
the copy serves, built ahead of time on V8 (Node), JavaScriptCore's shell, Safari and Firefox, and
under the tier on V8, profile full. Node 24.11.1, Safari 26.6.2, Firefox 160.0.1, JavaScriptCore at
WebKit 327649, an Apple M1 Pro on mains power; the five-minute load 1.7-3.6, the harness's columns
running side by side.

## Results

A over B, ms an iteration, geometric means by class (above 1, B is faster):

| class | V8, tier | V8, ahead | JavaScriptCore | Safari | Firefox |
|---|---|---|---|---|---|
| fixnum (4) | 1.008 | 1.008 | 1.640 | 1.594 | 1.025 |
| flonum (9) | 0.999 | 1.003 | 0.998 | 1.001 | 1.001 |
| list (3) | 1.105 | 0.999 | 0.999 | 0.990 | 1.002 |
| vector (4) | 0.999 | 0.998 | 1.014 | 1.000 | 1.003 |
| **`sum`** | 1.005 | 1.006 | **7.08** | **6.19** | 1.07 |

`sum` is now 0.0033 ms an iteration on the shell, from 0.0234, and 0.0034 in Safari, from 0.0212.
`array1` on the shell 1.06, `mbrot` 1.02. The rest, looked into:

- **`quicksort` under the tier, 1.35**: R180's two states by process, its samples 3.1-3.4 or 4.0-4.2
  ms in both trees, the medians falling on different ones. Not the change.
- **`triangl` in Safari, 0.96 in both pairs**: measured again (`retest-*`), 1.01.
- **`pnpoly` and `simplex` on the shell, 0.93 and 0.91 in the retest**: the counts the harness
  calibrated, a pass with fewer iterations reading slower in either tree, as before
  (`../unboxed-numbers-2026-11-27/`). At matched counts, level: `pnpoly` at about 107,000 iterations
  0.0078-0.0087 ms in A and 0.0079-0.0089 in B, `simplex` at about 63,000 0.0110 and 0.0111.
- **Safari's missing cells**: the page was hidden as some runs ran -- the screen locked or its saver
  came on -- and the harness takes no measurement then. `sum` kept three of its four.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: the records.
- `retest-*`: `triangl`, `simplex`, `nqueens` and `pnpoly` measured again in Safari and on the shell.
