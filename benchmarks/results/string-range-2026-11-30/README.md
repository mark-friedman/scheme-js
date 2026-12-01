# A range of a changed string, timed, 2026-11-30

A string changed with `string-set!`, `string-fill!` or `string-copy!` keeps its code units in an
array, joined into a JavaScript string when next needed whole (`SchemeString`,
`src/core/primitives/string_class.js`). `substring`, `string-copy`, `string-copy!`'s source,
`string->list`, `string->vector` and `string->utf8` asked for the whole string to take a range. So
`parsing` (`benchmarks/r7rs/src/parsing.scm`), which writes each token's characters into a buffer of
1,024 with `string-set!` and takes the token out with `(substring buffer 0 length)`, joined all
1,024 at every token. `3d558ff` joins a range shorter than half the string from its own code units,
and for a longer one joins the whole string and keeps it, as before.

Node 24.11.1 on an Apple M1 Pro, on mains power, no sleep (`pmset -g log`).

## Timed

`run.sh` times, A B B A, the four programs of the suite that change strings -- `parsing`, `slatex`,
`scheme`, `compiler` -- profile full, in every configuration of ours on V8: nothing compiled
(`sjs-pure`), the program interpreted (`sjs-interp`), under the tier, compiled up front and built
ahead of time. A is `b5acf31`, B `3d558ff`, each a clone at its commit. 15:56 to 16:24 (`run.log`).
The first run started at a five-minute load of 2.4; from the second on another session's benchmark
ran beside it, and the load was 3.4-4.2. `node analyze.mjs run` prints every cell; ratios are A's
time over B's, the first pass's and the second's, above 1 B faster.

**`parsing` is 3.4 to 3.8 times faster compiled**, in both passes alike, ms an iteration:

| column | A-1 | B-1 | B-2 | A-2 | A/B |
|---|---|---|---|---|---|
| built ahead of time | 17.15 | 4.48 | 4.46 | 17.02 | 3.83, 3.81 |
| compiled up front | 18.07 | 5.08 | 5.05 | 18.03 | 3.56, 3.57 |
| under the tier | 17.44 | 5.07 | 5.08 | 17.43 | 3.44, 3.43 |
| program interpreted | 385 | 361 | 366 | 389 | 1.07, 1.06 |
| nothing compiled | 446 | 436 | 488 | 442 | 1.02, 0.91 |

Interpreted, the interpreter's own cost hides most of it. Compiled, three quarters of `parsing`'s time
had been the joins.

**The other three did not move.** `scheme` is level in every column, within 1%. `compiler` and
`slatex` changed by up to 15% in single cells, but neither takes a range of a long changed string
where it spends its time: `compiler` fills new strings with `string-set!` and uses them whole, and
`slatex` changes its line buffers and reads them back with `string-ref`. Their cells do not agree
between the passes -- `slatex` built ahead of time is 1.065 in the first and 0.916 in the second --
and the larger differences are all in the second pass, A's last run, under the other session's load.

## Files

- `run.sh`: the timing; `analyze.mjs`: the table of every cell.
- `run/v8-{A-1,B-1,B-2,A-2}.jsonl`: the records; `run/v8-*.log` and `run.log`: the console.
