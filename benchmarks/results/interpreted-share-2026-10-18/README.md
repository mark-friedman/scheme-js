# Where a program's first run goes, under the tier, 2026-10-18

Task 140: how much of a run is spent interpreted, as the evidence a faster evaluator (125) waits on.
`run_tier.js --runs 1 --no-plain` runs each program of a set once, as a page runs it, with the tier
attached and no run without it, under `node --cpu-prof`. `classify.mjs` sorts the samples taken while
a program ran (a frame `runProgram` on the stack). Samples under the tier's hooks are the tier's work,
samples under the expander's entry are expanding, and the rest go by their innermost frame.
`phases.mjs` splits the hooks' time among the compiler's phases. Both outputs are in `shares.txt`, and
the runs' own figures in `runs-*.json`.

## The shares

| | canonical | test files | corpus | pages |
|---|---|---|---|---|
| the evaluator | 2.0% | 7.0% | 15.6% | 3.0% |
| the interpreter's other modules | 1.9% | 3.9% | 5.1% | 4.0% |
| the tier: deciding and compiling | 63.6% | 46.2% | 41.3% | 52.1% |
| compiled code, the program's | 14.6% | 2.1% | 3.8% | 14.2% |
| compiled code, the libraries' | 7.1% | 21.9% | 21.1% | 12.4% |
| expanding forms | 4.9% | 11.4% | 3.7% | 9.6% |
| primitives | 3.2% | 4.6% | 4.7% | 4.0% |
| the runtime | 2.0% | 1.6% | 4.0% | 0.8% |
| in all, ms | 5,465 | 2,210 | 2,726 | 374 |

The evaluator is 2-16% of a program's first run, and 4-21% with the interpreter's other modules. Even
if it took no time at all, the corpus's programs would be a fifth faster and the others less. Under the
REPL's debugger everything runs interpreted, and there the evaluator is the whole run. The third
stocktake has interpreted code at 64 times the tier's time on lists, 109 on calls, 268 on small
integers, and 4-6 on strings, big integers and continuations.

## The compiling

The tier's hooks are 41-64% of a first run. Within them (`phases.mjs`):

| | canonical | test files | corpus | pages |
|---|---|---|---|---|
| `generate-unit`, emitting | 79.8% | 81.6% | 72.4% | 77.4% |
| `twin-form`, the resumable forms | 56.7% | 48.5% | 51.3% | 49.1% |
| `fast-form` | 21.5% | 21.9% | 16.1% | 22.6% |
| `live-in`, liveness, within `twin-form` | 10.3% | 7.2% | 12.4% | 6.1% |
| `instantiate-generated`, `new Function` | 13.1% | 5.8% | 14.2% | 9.7% |

Half of what the tier spends goes on the resumable forms, which run only when a frame is saved.

## A ceiling for resumable forms made when first needed

`notwinform.patch`, on `f019dd8` (it carries 138's `localknown` switch too, off here): with
`SJS_CEILING=notwinform` the tier generates no resumable form, so every call site that would save a
frame reports a capture it cannot resume. That is unsound for any program that captures a continuation
or recurses past the stack, and those are left out. The figures are `run_tier.js --set all`, best of
three, two rounds each, taking turns (`twin-*.json`), totals over the programs right both ways:

| set | programs | total ms, before | total ms, without | speed-up | compiling |
|---|---|---|---|---|---|
| canonical | 39 | 2,352, 2,358 | 1,638, 1,630 | 1.44x | 2.04x less |
| test files | 70 | 872, 864 | 690, 691 | 1.26x | 1.69x less |
| corpus | 16 | 980, 987 | 886, 889 | 1.11x | 1.69x less |
| pages | 3 | 151, 153 | 134, 132 | 1.14x | 1.60x less |
