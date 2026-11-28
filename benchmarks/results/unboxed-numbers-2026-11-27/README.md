# Raw doubles unboxed under a unary plus, 2026-11-27

Task 150's first change. Measured again first (`../engine-gaps-2026-11-27/`, commit ffe3953),
`sumfp` built ahead of time was still 6.8 times plain JavaScript's time in Safari and on
JavaScriptCore's shell, as task 147 found it. Profiled on the shell with its sampling profiler (`jsc
--sample`), its loop ran in JavaScriptCore's optimizing tier, FTL, and a third of its samples were in
`operationCompareLess`, the engine's generic path for `<`: the loop compared its doubles as values
of no known type.

The copy of a loop on raw doubles unboxed each value as it was entered with `x = typeof x ===
'number' ? x : x.value`. JavaScriptCore predicts a conditional's value from both its arms, and one of
them had only ever seen a box, so it took `x` for a number or an object throughout the loop. V8
follows what each operation has seen, which in the loop is numbers only. Reproduced in plain
JavaScript, with no Scheme beneath (`micro.js`, run by `jsc micro.js`): the loop as generated 4.42 ms
on JavaScriptCore against 0.93 on V8; the same with the copy's variables its own, 4.64, which ruled
that out; the unboxing under a unary `+`, `x = +(typeof x === 'number' ? x : x.value)`, 0.94, plain
JavaScript's time. SpiderMonkey's shell took 4.04 ms for every form, plain JavaScript's included:
Firefox's floats are the engine's own, as 147 found.

So every value held raw is unboxed under a unary `+`: a loop's on raw doubles, a bound's double
(`double-partners`), and a procedure's arguments to its entry on raw doubles (`raw-double-entry`).

Two trees, each a copy with its own prebuilt tables and `sjscompiler`:

- **A**, commit 136e9e2, before it;
- **B**, commit 2d6137d, with it.

`run.sh`, in turns A B B A: the suite's flonum class and `sum`, built ahead of time on V8 (Node),
JavaScriptCore's shell and Safari, and under the tier on V8, profile full. Node 24.11.1, Safari
26.6.2, JavaScriptCore at WebKit 327649, an Apple M1 Pro, on mains power; the five-minute load rose
from 2.4 to 4.1 through the run, the Claude application's renderer taking 2.6 cores.

## Results

A over B, ms an iteration:

| program | V8, tier | V8, ahead | JavaScriptCore | Safari |
|---|---|---|---|---|
| `sumfp` | 1.01 | 1.00 | 6.380 / 1.563, **4.08** | 6.509 / 1.599, **4.07** |
| `mbrot` | 1.01 | 0.99 | 2.653 / 0.796, **3.33** | 2.575 / 0.840, **3.07** |
| the flonum class (7) | 1.000 | 0.996 | 1.447 | 1.434 |

`sumfp` is now 1.7 times plain JavaScript in Safari, from 6.8. `mbrot` in Safari is its time on V8.
Nothing moves on V8. `pnpoly` read 0.88 on JavaScriptCore in the suite's runs, as the load rose, and
level in Safari; timed alone, each tree's build six times in turn on the shell, A 2.73-2.81 s with
one run at 3.95, B 2.73-2.83: level. `sum`, on small integers, is not touched by this change.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: the records.
- `micro.js`: the loop's forms in plain JavaScript, for any engine's shell.
