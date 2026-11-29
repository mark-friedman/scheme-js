# `vector-set!` inline, 2026-11-29

Task 162. `vector-ref` inline (task 160) had cost `triangl` 1.06-1.12 times its time, for no reason
found, and `vector-set!` inline as well, tried then in a scratch copy, made `triangl` and `fft`
faster but `array1` 1.04-1.08 slower, so it stayed a helper of the runtime
(`../up-front-gap-2026-11-28/`). Node 24.11.1, SpiderMonkey's shell 162.0b1, JavaScriptCore's
shell at WebKit 327649, an Apple M1 Pro on mains power.

## What `array1` lost

`array1`, built ahead of time from the tree after task 161 with the write the helper (H) and with it
inline (W), 2,000 iterations, seconds, five runs of each in turn: H 1.226-1.261, W 1.335-1.343.
V8 deoptimized nothing in either, and TurboFan compiled `create-x` and `create-y`, the two loops of
writes, in both; profiled, the time W added was in `create-x`'s loop, whose lines other than the
write had samples in W and almost none in H.

Each build edited by hand (`variants.mjs`), seconds, four or five runs of each in turn:

| | H | W |
|---|---|---|
| as built | 1.22-1.26 | 1.29-1.34 |
| `create-y`'s writes the helper's again | | 1.31-1.32 |
| `create-x`'s writes the helper's again | | 1.27-1.29 |
| the writes `if` statements, not conditional expressions | | 1.30-1.34, one run 1.24 |
| `create-x`'s vector a plain variable, not held in a box | 1.23, one run 1.32 | 1.24-1.25 |
| `create-x`'s box an object, `{v: ...}`, not an array | 1.24 | 1.28-1.29 |
| V8's middle tier, Maglev, turned off | 1.28-1.29 | 1.27-1.28 |

`create-x` defines its vector inside its body, `(define result (make-vector n))`, and its `do` loop's
lambda refers to it, so the compiler holds it in a box, a one-element array, which the loop reads on
each iteration (`defined-and-captured` in `src/compiler/lift.scm`); `create-y` binds its vector with
`let*`. With the vector out of its box, the write inline was as fast as the helper's; with the box
an object rather than an array, half the loss was left; with Maglev off, none, H itself slower.

On the other engines' shells, each build for a shell (`time_shells.sh`), seconds, three runs of each
in turn:

| | SpiderMonkey, H | W | JavaScriptCore, H | W |
|---|---|---|---|---|
| `array1`, 2,000 iterations | 3.68-3.69 | 2.67-2.68 | 0.50-0.51 | 0.51 |
| `triangl`, 10 | 1.55 | 1.59-1.60 | 0.68 | 0.68-0.70 |
| `fft`, 150 | 1.26-1.27 | 1.15-1.16 | 0.78-0.81 | 0.72-0.77 |

On V8 in Node, built ahead of time: `triangl` 1.58-1.64 s for 15 iterations against W's 1.37-1.40,
1.16 times faster; `fft` 1.50-1.51 for 200 against 1.35-1.36, 1.11; `puzzle` 1.21 for 300 against
1.18-1.19, 1.02.

So the write is inline (`9a46d3d`): faster on every engine but for `array1` on V8, where the loss is
V8's tiering of a loop whose vector is in a box, and `triangl` on SpiderMonkey's shell, 1.03 slower.
What `triangl` lost with the read inline is still not explained; the write inline more than makes it
up on V8.

## The suite and the constructs

The suite on V8 in Node (`run.sh`), A B B A, A the tree after task 161, B the write inline, A's time
over B's, the median of each pass, above 1 B faster:

| | the tier | up front | built ahead of time |
|---|---|---|---|
| `triangl` | 1.08 | 1.12 | 1.16 |
| `fft` | 1.02 | 1.02 | 1.10 |
| `puzzle` | 1.02 | 1.02 | 1.03 |
| `simplex` | 0.98 | 0.99 | 0.97 |
| `array1` | 0.87 | 0.86 | 0.84 |
| the vector class, 4 programs | 0.97 | 0.97 | 0.96 |

Every other class 0.99-1.01 in every column. `array1` lost more in the suite, 1.15-1.20 times its
time, than in the runs above, 1.08: its runs there are shorter, 0.62 ms an iteration in A against
0.72-0.75 in B. Two cells moved in one column alone, each a state of the process rather than the
change: `compiler` under the tier, one pass 0.66 and the other 1.00; `diviter` up front 0.87-0.91,
which writes no vector, level in the other two.

In `run_codegen.js`, ns a call compiled, both passes of each: `vector-set!` 2.48 against 2.20-2.29;
a loop filling a vector of 100, 280.8-280.9 against 245.6-246.1; swapping two elements 7.8 against
7.5. `cond` asking what a value is, a character fourth, was 18.4-19.1 against 9.7-12.3, though it
writes no vector; every other construct within the noise of each pass.

What is left of `array1`'s loss, the box `create-x`'s vector is held in for a loop placed inline in
its own procedure, is task 165.

## Files

- `run.sh`: the timing run on V8, A B B A, A the tree after task 161 (`26e8332`), B the change;
  records `A-1.jsonl` and the rest, and `codegen-*.json`.
- `variants.mjs`: the hand-edited builds of `array1`, `node variants.mjs <helper build> <inline
  build> <out dir>`.
- `time_variants.sh`: times builds of a program in Node in turn, `zsh time_variants.sh <count>
  <rounds> <file>...`.
- `time_shells.sh`: times builds for the shells in turn on JavaScriptCore's and SpiderMonkey's,
  `zsh time_shells.sh <program> <count> <rounds> <dir>...`, each directory as
  `../firefox-profiles-2026-11-27/build.mjs` writes it.
