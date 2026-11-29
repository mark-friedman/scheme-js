# Up front in the process against built ahead of time, 2026-11-28

Task 160: why a program compiled in the process, as a page runs it, took longer than the same
program built ahead of time as a closed bundle. In the sixth stocktake, up front over built ahead
of time: `cpstak` 1.35, `takl` 1.20, `nucleic` 1.17, `equal` 1.15, `mbrotZ` 1.14, `puzzle` 1.14,
where most programs are within 1.05. Its first change, the procedure's fallback entry, is measured
in `benchmarks/results/fallback-entry-2026-11-28/`: `cpstak` 1.01 after it, `takl` 1.10. This is
the rest: what the profiles showed, the two changes they named, and those changes timed.

## What the profiles showed

Each program up front and built ahead of time, one process each, `node --cpu-prof` sampling every
200 microseconds, self time by function compared with `prof_by.mjs`; the generated code of the
procedures that differed dumped and set beside the build's. In every case the code was the same
JavaScript, but for the fallback entry and dead code. What differed is what the code runs on: the
compiler runs first in the same process, and calls the same runtime helpers, primitives and library
procedures as the program, and V8 keeps one record of what each such function has seen, for every
caller in the process.

| program | where its time went, up front and built ahead of time | the record |
|---|---|---|
| `puzzle`, 1500 iterations | `fit` 3430 and 3163 ms, `place` 890 and 797, `puzzle-remove` 745 and 683 | `vectorRef`, the helper every `vector-ref` called, which V8 inlined into each with the compiler's reads of its own vectors |
| `nucleic`, 60 | `addReals` 611 and 3 ms, called out of line from the `+` primitive's closure | `(+ a b c)` called the variadic primitive, whose function for each pair V8 inlined there only built ahead of time, the compiler not having called it |
| `equal`, 1 | `equal-walk` 619 and 516 ms, `equal?` 85 and 3, `equal-assumed!` 216 and 185 | `(scheme base)`'s `equal?`, which the compiler calls too |
| `takl`, 2500 | `mas` 4946 and 4537 ms | none found: see below |

The tests, run alternately in one copy with a change and one without, each the program up front:

- **The runtime's helpers fresh.** The program's code given a second instance of
  `src/compiler/runtime.js`, imported under another URL, for its arithmetic and vector helpers, the
  rest shared: `puzzle` 2.67 s for 600 iterations to 2.49, where built ahead of time it took 2.47.
  `vectorRef` fresh alone did all of it; the arithmetic and comparison helpers fresh, and
  `vectorSet`, nothing. The same for `takl`, `nucleic`, `equal`, `nqueens`, `quicksort`, `conform`,
  `earley`, `ctak`, `fibc`, `peval`, `matrix` and `triangl` changed nothing; `mbrotZ` read 1.69 and
  1.67 s against 1.44 and 1.60, too loose to say.
- **`vector-ref` inline**, each site with its own record (`6cccc67`'s change in a scratch copy),
  seconds for a run of each, up front and built ahead of time, two runs of each:

  | program | up front, helper | inline | built ahead, helper | inline |
  |---|---|---|---|---|
  | `puzzle` | 1.80 | 1.67 | 1.63 | 1.63 |
  | `array1` | 1.65 | 1.58 | 1.58 | 1.58 |
  | `quicksort` | 1.53 | 1.47 | 1.44 | 1.40 |
  | `fft` | 1.62 | 1.57 | 1.61 | 1.55 |
  | `matrix`, `bv2string`, `paraffins`, `nqueens` | level | | level | |

- **`vector-set!` inline as well**, against `vector-ref` inline alone: `triangl` 1.65 s to 1.46 up
  front and 1.71 to 1.50 built ahead of time, `fft` 1.54 to 1.39 built ahead of time, `puzzle`
  1.63 to 1.59; but `array1` 1.58 to 1.65-1.70 up front, and 1.58-1.61 to 1.66-1.71 built ahead of
  time but for one run of 1.58, in five runs of each. Not taken.
- **`nucleic`'s sums written out two operands at a time**, its source rewritten so by
  `nest_arith.mjs` (22 sums and products): built ahead of time 1.47 s for 20 iterations to 1.24,
  1.19 times faster; up front 1.66 to 1.29, 1.29 times, within 1.04 of the build.
- **`takl`**: with the fallback entry and its test in the loop removed, its code is the build's
  character for character, and it still took 1.94 s for 1000 iterations up front against 1.82 built
  ahead of time. Its time is all in `mas`, which reads pairs' `cdr` and calls itself. One record
  that differs is the pairs' own: up front a pair's `car` is a mutable field of its map, built ahead
  of time a constant one, nothing having written it after construction; `takl` reads `car` seldom.
  Left unexplained.

## The scripts

- `run_upfront.mjs`: one program up front with the suite's parameters, run from inside a copy.
- `build_ahead.sh`: programs built ahead of time from a copy, as the harness's column builds them.
- `prof_by.mjs`: two `--cpu-prof` profiles' self time by function, side by side.
- `nest_arith.mjs`: a Scheme source with its arithmetic of more than two operands written out two
  at a time.
- `run.sh`: the timing run below.
- `run_boxes.sh`: the second timing run below, the fold's test widened.

## The timing run

`run.sh`, 2026-11-28 19:37-22:53, on mains power, the machine not sleeping, the load 1.2-2.4.
Three copies: A, the tree after the fallback entry (`f2f7e66`); B, `vector-ref` inline (`6cccc67`);
C, arithmetic of more than two operands folded (`91ba2a7`). Each measure A B C C B A: programs run
once as a page runs them (`tier-*.json`), every code-generation group in both tiers
(`codegen-*.json`), and the canonical suite under the tier, up front and built ahead of time
(`A-1.jsonl` and the rest). Ratios are the earlier copy's time over the later's, above 1 the later
faster, from the medians of the two passes, each pass's own ratio as its spread.

**`vector-ref` inline, A over B**, by workload class, geometric means:

| column | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| tier | 1.002 | 1.019 | 0.999 | 1.014 | 0.993 | 1.022 | 0.983 | 1.000 |
| up front | 1.002 | 1.016 | 0.999 | 1.014 | 1.003 | 1.020 | 0.996 | 0.999 |
| built ahead | 1.003 | 1.001 | 0.990 | 1.016 | 0.995 | 1.005 | 0.991 | 1.000 |

The programs that moved, tier, up front and built ahead of time: `puzzle` 1.076, 1.069, 1.001;
`array1` 1.083, 1.088, 1.013; `quicksort` 1.085, 1.036, 1.016; `earley` 1.031, 1.068, 0.977; `fft`
1.04 in each; `pnpoly` 1.040, 1.039, 1.067; `simplex` 1.033, 1.030, 1.015; `nucleic` 1.02 in each.
Against them, `triangl` 0.936, 0.946, 0.896, each pass alike; `sjscompiler` under the tier 0.934,
up front 0.987; `slatex` 0.94-0.97, its passes 0.90-1.00. `triangl` reads three vectors of indices
and a board through them; its `attempt` deoptimizes as often with the helper as inline, V8 inlines
the `vector-set!` helper it also calls in neither, and a helper of `attempt`'s own in place of the
inline reads did not clearly recover it, so its loss is left unexplained. In `run_codegen.js`,
`vector-ref` 3.5 ns against 3.4, a loop summing eight elements 38.5 against 37.4.

**Arithmetic of more than two operands folded, B over C**:

| column | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| tier | 0.998 | 1.000 | 1.026 | 1.030 | 0.999 | 1.000 | 1.014 | 1.002 |
| up front | 0.994 | 1.003 | 1.015 | 1.030 | 1.001 | 1.001 | 0.998 | 1.001 |
| built ahead | 0.998 | 1.000 | 1.020 | 1.027 | 0.999 | 0.999 | 1.005 | 0.999 |

`nucleic` 1.309, 1.335 and 1.269, as its sums written out by hand had run; `chudnovsky` 1.03 under
the tier and up front; `compiler` built ahead of time 0.953, its passes 0.96 and 0.95, elsewhere
level. In `run_codegen.js`, A over C, a sum of three products of inexact reals 24.1 ns against 13.1,
a product of three 16.3 against 6.8, a sum of four exact integers 21.6 against 6.9. But the
polynomial `(+ (* x x) (* 2. x) 1.)`, `x` 1.5, 27.0 against 47.3: `(* 2. x)` is 3., an inexact
integer, so a box, which the fold's test refused, and the call it took instead passes an array to
the primitive where the call before passed the operands. Run once as a page runs them, `chudnovsky`
compiled in 13.7 ms against 11.3, its many sums each made twice, folded and called; the canonical
set level, A over C 1.013 with compiling counted.

**Up front over built ahead of time**, after each change, the task's measure, geometric means:

| | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| A | 1.069 | 1.053 | 0.994 | 1.045 | 1.030 | 1.040 | 1.017 | 1.058 |
| B | 1.071 | 1.038 | 0.985 | 1.047 | 1.022 | 1.024 | 1.011 | 1.058 |
| C | 1.075 | 1.036 | 0.990 | 1.044 | 1.020 | 1.022 | 1.017 | 1.057 |

By program, A and C: `puzzle` 1.134 and 1.061, `nucleic` 1.161 and 1.107, `earley` 1.099 and
1.005, `array1` 1.064 and 0.987, `quicksort` 1.071 and 1.059. Left: `divrec` 1.17, `diviter` 1.16,
`equal` 1.14, `mbrotZ` 1.13, `maze` 1.12, `ray` 1.11, `takl` 1.11, `ctak` and `fibc` 1.10, `deriv`
1.09. `cpstak`, 1.35 in the sixth stocktake, 1.02, from the fallback entry.

## The fold's test widened

`run_boxes.sh`, 2026-11-28 23:07 to 2026-11-29 00:02, as the first run. Two copies: C, as above
(`91ba2a7`); D, the fold taking inexact integers' boxes among its operands (`dde346c`). C D D C:
every code-generation group (`boxes/codegen-*.json`), and the eighteen programs that sum or multiply
inexact reals or have the most sums of three or more in their source, in the three columns
(`boxes/C-1.jsonl` and the rest).

In `run_codegen.js` the polynomial 16.0 ns against 47.8, against 27.0 before the fold; the other
arithmetic workloads level. C over D, tier, up front and built ahead of time: `ray` 1.120, 1.127,
1.058, its sums of three products of coordinates, some of them inexact integers; `nucleic` 0.970,
0.962, 0.956, each pass alike, the price of its larger tests; `slatex` 1.02-1.03; the flonum class
1.010, 1.010, 1.002; the rest within 1.5%. Taken.
