# Loops with their slow paths out of them, a ceiling, 2026-11-26

Task 141. A loop whose body calls no procedure still has a call in it for each inline expansion's
slow path, never made, and TurboFan keeps such a loop as it is: its variables tagged and rechecked
at each step (`sum-loop-2026-10-18/`, R165). How common the shape is: 52 of the suite's 449 loops
and 65 of the corpus's 1,011 (`loop-shapes-2026-11-25/`).

## The copies

`run.mjs` builds each program ahead of time as the harness's `sjs-ahead` column does, and makes two
copies of the build with `ceiling.mjs`, which rewrites the named loops of the procedures' fast forms
so that no call is left in them:

- **exits**: each expansion's test as the compiler makes it, `(small integers) || (numbers whose
  result is exact)`, leaving the loop when it fails rather than calling the slow path;
- **int32**: the test kept to its first half, the operands' being small integers, leaving the loop
  otherwise, as a loop that went on in the general form would.

The vector helpers' calls (`$vectorRef`, `$vectorSet`) are written inline in both, with their tests.
Leaving reaches a `throw`, so both are unsound, and a run counts only if the benchmark's check of its
answer passed; every run did. Node 24.11.1, an Apple M1 Pro, load 1.4-1.6; seven rounds, the order of
the three turning each round; `timings.txt` has every run. Seconds, the medians:

| program | the loop | count | as built | exits | int32 | int32's gain |
|---|---|---|---|---|---|---|
| `sum` | `run` | 40,000 | 0.493 | 0.490 | 0.215 | **2.29** |
| `mbrot` | `count`, on raw doubles, its counter tagged | 350 | 0.465 | 0.462 | 0.286 | **1.63** |
| `array1` | `create-x`, `create-y` | 400 | 0.255-0.350 | 0.367 | 0.252 | 1.01-1.38 |

- **Leaving the loop is not enough; the test has to be narrow.** With the full test the loops gain
  nothing (`array1` loses), though no call is left in them: the test's second half lets numbers that
  are not small integers through, so V8 cannot hold the loop's integers untagged. With the first half
  alone, `sum` takes 0.54 ns a step, plain JavaScript's time (`sum-loop-2026-10-18/`: 0.57).
- **`array1` as built is bimodal**, 0.255-0.259 s in some runs and 0.345-0.350 in others, in this
  run and in `before-after-2026-11-26/`; the int32 copy takes 0.252-0.253 in every run. Its vector
  helpers left as calls, 0.264 (five runs).
- **`sumfp` has nothing to gain**: its loop runs on raw doubles, with no slow path in it.

## What it says for the design

The second form of such a loop is a loop on small integers, beside the loop on raw doubles: entered
when its integer variables are small integers, and leaving for today's loop when, at the head of an
iteration, one no longer is -- where nothing of the iteration has run, so leaving there is sound
without the condition the plan's first sketch needed, that nothing the body does before a test be
seen outside it. Within the iteration, `+`, `-` and the comparisons of such values need no test,
the sum or difference of two small integers being exact. `mbrot`'s loop on raw doubles needs the
same for its counter.
