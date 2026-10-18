# `compiler` at equal counts, 2026-10-18

Task 134: the stocktakes had `compiler` 2.55-2.64 times slower under the tier than compiled up front.
`counts.sh` runs it built ahead of time, compiled up front and under the tier at the same counts, three
runs each, the configurations taking turns, at the manifest's sizes (`params.mjs`), the build made once
from the program closed as a build assembles it with its count read from `R7RS_COUNT`
(`assemble-env.mjs`): from the repository's root,
`COUNTS="28 200" benchmarks/results/compiler-counts-2026-10-18/counts.sh compiler` (`counts.txt`).
Seconds a run:

| count | built ahead of time | up front | tier |
|---|---|---|---|
| 28 | 0.379-0.385 | 0.360-0.364 | 0.546-0.556 |
| 200 | 1.170-1.178 | 1.217-1.221 | 1.405-1.416 |

From the two counts, each configuration's time an iteration and the part of a run that is not per
iteration:

| | ms an iteration | s a run besides |
|---|---|---|
| built ahead of time | 4.60 | 0.25 |
| up front | 4.95 | 0.22 |
| tier | 4.96 | 0.41 |

Once warm the tier is as fast as up front; it differs by 0.19 s a run, its compiling, which up front
does before the clock, and which the worker reports as 1.5 s over the whole process
(`"compilingMs": 1518.7` with 837 of 1,349 definitions compiled). The stocktake calibrates each
column's count, 28 iterations under the tier and 94 up front, so the fixed part was divided by
different counts: 19.8 ms an iteration against 7.8. At 28 each the tier takes 1.52 times as long, at
200 1.16. Built ahead of time is 7% faster an iteration than up front, the libraries' procedures made
once rather than three times (task 137).
