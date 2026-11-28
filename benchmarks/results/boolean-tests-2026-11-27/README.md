# An if testing a comparison's value as it is, measured and reverted, 2026-11-27

Task 150, the loop with slow paths in Safari: `sum`, on small integers, built ahead of time, took 4.6
times plain JavaScript's time in Safari (`../engine-gaps-2026-11-27/`), 5.6 on JavaScriptCore's shell.
Profiled on the shell its loop ran in the optimizing tier with no generic path. Reproduced in plain
JavaScript (`micro.js`, run by `jsc micro.js`), the loop as generated took 7.2 us on the shell against
3.1 for plain JavaScript's, and neither the test at the head of each iteration nor the conversions as
it is entered were the cost: the copy keeps each inlined comparison's value in a temporary of its own,
for a debugger to step to, and the `if` tested it against `false`. Tested as it is, `if ($u0)`, or
with the comparison written in the test, `if ((i < 0) !== false)`, the loop took 3.1 us; only the two
together were slow, which JavaScriptCore did not fuse. V8 took 5.1 us in every form.

Built as commit 269e2bb -- an `if` in the copy testing a temporary that holds an inlined comparison's
value as it is, the value being a JavaScript boolean -- and timed against the tree before it, commit
2d6137d, in turns A B B A, the suite's fixnum and flonum classes (`run.sh`; load 2.4-3.5, the Claude
application's renderer busy):

| | V8, tier | V8, ahead | JavaScriptCore | Safari |
|---|---|---|---|---|
| fixnum class (4) | 1.001 | 1.000 | 1.022 | 0.997 |
| flonum class (7) | 1.003 | 1.004 | 0.989 | 0.999 |
| `sum` | 1.00 | 1.00 | 1.10 | 0.98 |

`sum` gained 10% on the shell and nothing in Safari, whose JavaScriptCore is not the shell's build.
Under task 150's rule a gap the browser does not show is dropped, and a change that serves only the
shell is not worth the emitter's code: reverted, the code of 2d6137d restored. `pnpoly`'s 0.89 on the
shell is its counts, calibrated at 52,632 iterations in one pass and 96,396-105,932 in the others, the
smaller giving the first iterations more weight; timed alone it is level (`../unboxed-numbers-2026-11-27/`).

What `sum` costs in Safari is still to find. Run in Safari itself over WebDriver (`node
safari_micro.mjs micro.js`), the loop's forms behave as on the shell: 6.6 us as generated, 3.25 tested
as it is or with the comparison in the test, plain JavaScript's time. So the change does make the
loop alone plain JavaScript's speed in Safari; but an iteration of the program takes about 21 us
there, of which the loop is at most 6.6, and that is unchanged. The rest of an iteration, outside
the loop, is what to find first.

## Files

- `run.sh`: the measurement.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: the records.
- `micro.js`: the loop's forms in plain JavaScript.
- `safari_micro.mjs`: runs such a script in Safari over WebDriver, `node safari_micro.mjs micro.js`.

**Annotated 2026-11-27:** the rest of an iteration was the loop after all, inlined by
JavaScriptCore into the benchmark's thunk, where the copy's test at the head of each iteration was
slow because the copy shared its variables with the ordinary loop (R182,
`../own-variables-2026-11-27/`). With variables of its own, the change measured here was made again.
