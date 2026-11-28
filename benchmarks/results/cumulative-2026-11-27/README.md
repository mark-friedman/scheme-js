# Three days of compiler work, before and after, 2026-11-27

The compiler's changes from 2026-11-25 to 2026-11-27 timed as a whole on V8 (Node): the tree before
them against the tree after, side by side. Between them are tasks 146, 149, 148, 141, 143, 142, 152,
137, 153, 154, 88, 59, 150 so far and 62's first step, and the fixes R170-R172.

| copy | what |
|---|---|
| A | commit `4ac24d5`, before them |
| B | commit `9fb33e5`, after them |

Each copy has its own prebuilt tables and its own `sjscompiler` program, made from its own compiler.
`run.sh` measured each of three things in turns, A B B A, so that drift falls on each copy alike:

- every program `benchmarks/run_tier.js` has (`--set all`: the canonical suite, the corpus, the page
  scripts and the test files), each run once as a page runs it, with the tier attached and compiling
  counted, and again interpreted, best of three;
- every group of `benchmarks/run_codegen.js`, compiled and interpreted;
- the canonical suite under the tier, built ahead of time and interpreted, profile full, an iteration
  once warm.

It ran 21:11-23:31 on mains power and the machine did not sleep (`pmset -g log`). The five-minute load
was 1.1-2.5 but for two bumps from elsewhere, to 3.7-3.9: `pnpoly` in B-1, and `quicksort` and
`conform` in A-2, whose figures agree with their other pass within 3%. Node 24.11.1, an Apple M1 Pro. A figure
is A's time over B's, so above 1 is faster, and a class's figure is the geometric mean of its
programs'.

## By class

| class | run once, as a page runs it | built ahead of time | under the tier, warm | interpreted, warm |
|---|---|---|---|---|
| call (8) | 1.278 | 1.091 | 1.076 | 1.016 |
| fixnum (4) | 1.217 | 1.331 | 1.310 | 1.017 |
| bignum (2) | 1.438 | 1.006 | 1.003 | 0.995 |
| flonum (7; 9) | 1.422 | 1.359 | 1.370 | 1.009 |
| list (15; 18) | 1.251 | 1.119 | 1.139 | 1.017 |
| vector (3; 4) | 1.367 | 1.083 | 1.109 | 1.017 |
| string (4) | 1.447 | 1.009 | 1.018 | 0.995 |
| continuation (3) | 1.187 | 1.125 | 1.120 | 1.015 |

"Run once" is `run_tier.js`'s canonical set, 46 of the suite's programs at their test size, the time
to load, compile and run each once. The other columns are the suite's 52, an iteration once warm.
Where a class's two counts differ, the first is `run_tier.js`'s.

Run once, its parts and the other sets:

| set | run once with the tier | interpreted | compiling |
|---|---|---|---|
| canonical (46) | 1.304 | 1.057 | 1.432 |
| the corpus (23) | 1.527 | 1.516 | 1.543 |
| the page scripts (3) | 1.221 | 0.998 | 1.388 |
| the test files (79) | 1.382 | 1.233 | 1.548 |

Of the test files, 94 ran in B and 86 in A. Left out of the comparison are the 8 that changed between
the trees, `rest_list_tests` for one, which gained a call applying a procedure to 100,000 arguments.

## Programs

The suite's largest movers, warm:

| program | class | built ahead: A ms | B | ratio | tier: A ms | B | ratio | the task its own write-up gave it to |
|---|---|---|---|---|---|---|---|---|
| `fibfp` | flonum | 2.450 | 0.764 | 3.21 | 2.482 | 0.766 | 3.24 | 88 |
| `mbrotZ` | flonum | 23.23 | 9.648 | 2.41 | 24.79 | 11.31 | 2.19 | 148 |
| `sum` | fixnum | 0.01245 | 0.00522 | 2.39 | 0.01201 | 0.00522 | 2.30 | 141 |
| `cpstak` | call | 2.348 | 1.371 | 1.71 | 2.790 | 1.834 | 1.52 | 142 |
| `mbrot` | flonum | 1.306 | 0.795 | 1.64 | 1.315 | 0.801 | 1.64 | 141 |
| `graphs` | list | 3.592 | 2.399 | 1.50 | 3.667 | 2.572 | 1.43 | 142 |
| `triangl` | list | 133.5 | 97.24 | 1.37 | 127.0 | 97.26 | 1.31 | 149 |
| `destruc` | list | 2.564 | 1.932 | 1.33 | 3.006 | 2.028 | 1.48 | 149, 137 |
| `matrix` | vector | 2.801 | 2.146 | 1.31 | 3.165 | 2.463 | 1.29 | 149 |
| `ctak` | continuation | 27.70 | 21.32 | 1.30 | 29.32 | 23.69 | 1.24 | 142 |
| `puzzle` | fixnum | 5.279 | 4.069 | 1.30 | 5.891 | 4.659 | 1.26 | 149, 141 |
| `simplex` | flonum | 0.00868 | 0.00730 | 1.19 | 0.00962 | 0.00760 | 1.27 | 149 |
| `deriv` | call | 0.00082 | 0.00069 | 1.19 | 0.00092 | 0.00075 | 1.22 | 142 |
| `peval` | list | 4.735 | 4.155 | 1.14 | 5.841 | 4.814 | 1.21 | |
| `compiler` | list | 8.348 | 7.453 | 1.12 | 19.70 | 16.34 | 1.21 | |
| `equal` | list | 1581 | 1576 | 1.00 | 2142 | 1816 | 1.18 | 137 |

`lattice` (1.31 built ahead of time) and `quicksort` (1.14) are left out: each is in one of two states
by the process (R180), and the pairs disagree. `sjscompiler` is a different program in each tree,
each tree's own compiler: 1.04 built ahead of time, 1.15 under the tier.

**Slower, beyond the noise: no program, in any column.** No program of the suite is slower than 0.985
in both pairs, but `parsing` interpreted, 0.98. With the changed test files left out, no program run
once is slower by more than 5%.

## The code-generation groups

Five constructs are slower in B in both passes, and each still is when its group runs alone, in
turns. Running the groups at the commits between A and B found the change behind each:

| construct, compiled | A ns | B ns | where it changed |
|---|---|---|---|
| `case` on symbols or characters, 8 clauses, the last matching or none | 3.0-3.1 | 5.8-6.1 | `d61af90`, 137 |
| `case` on characters, none matching | 1.5-1.6 | 4.7 | `d61af90`, 137 |
| a chain of three tail calls | 7.7-8.0 | 8.7-8.9 | `33f8432`, 142 |
| mutual recursion, 10 tail calls | 94.2-95.9 | 100.2-101.6 | `33f8432`, 142 |
| an accessor of a field holding an integer | 7.4-7.8 | 8.6-9.4 | `b885da0`, 59 |

- **`case`: since 137 the seed's libraries -- `(scheme-js special-forms)`, `(scheme core)` and
  `(scheme control)` -- are the program's, and their environments are not strict.** The library
  system's seed makes them in its own environment, inside the global one, with their imports defined
  rather than noted as imports (`loadDeclared` in `src/core/interpreter/library_seed.js`). Before
  137, the program's registry made its own, strict ones. The compiler takes a library's import
  for its primitive, with no test, only where the library's environment is strict and the name is
  imported there (`fixed-primitives` in `src/compiler/driver.scm`). So code the tier compiles from
  `case`, whose `eqv?` is `(scheme control)`'s, now tests on each use that `eqv?` is still the
  primitive. The test nearly triples the procedure's bytecode, 222 bytes to 579, past what V8 inlines,
  and V8 no longer inlines it into its caller ("Cannot consider ... reason: 5" from
  `--trace-turbo-inlining`). Built ahead of time the code is as it was. Whole programs show no loss
  beyond the noise, but no program was measured with the fault fixed.
- **Tail calls: 142's nested procedure made as its fast form alone** costs a tail call 6-12%. Not
  diagnosed.
- **An accessor of an integer field: 59's `js-opaque`** costs 10%. Its accessor of a field holding a
  symbol is level. Not diagnosed.

The interpreter's figures for records, `optional` and vectors read up to 1.7 times slower in the
whole run, in both passes, but are level when each group runs alone. B has four groups more ahead of
them in the one process. The interpreter's record predicate varies 152-248 ns between runs of the
same tree.

Faster, compiled: making a closure 15.2 ns to 3.4 and making and calling one 19.9 to 5.5 (142); 55
turns of a loop 112 to 31.7 (141); writing to a port 1.1-1.3 times. Faster, interpreted: `display` of
a symbol 1.46 times, captures 1.10-1.14, `+` and `=` 1.11-1.13. New in B: the groups `complex`, loops
for their value, loops on small integers, procedures on raw doubles and bitwise.

## Beside each task's own measurement

Each task was timed when it was made, against the tree just before it. Those figures, from the
tasks' outcomes in `docs/compiler_plan_completed.md`, are set here beside this run's. They were taken
in different runs with different neighbours, so they are not subtracted from each other or from this
run.

| task | its own measurement |
|---|---|
| 146 | the stack budget kept at 65,536; neutral, every class within 2% |
| 149 | the list class 1.04-1.05 in both tiers; `triangl` 1.26-1.35, `destruc` 1.21-1.34, `simplex` 1.16-1.23 |
| 148 | `mbrotZ` 2.2-2.5, the flonum class 1.10 |
| 141 | `sum` 2.29-2.41, `mbrot` 1.63-1.64, the fixnum class 1.24-1.26, in both tiers |
| 143 | run once, `run_tier.js`'s sets 1.06-1.18 (canonical 1.18), compiling 1.30-1.37 |
| 142 | built ahead of time list 1.088, call 1.097, continuation 1.123 (`cpstak` 1.74, `graphs` 1.48); under the tier 1.065-1.112; making a closure 4.0 ns from 18.8 |
| 152 | SRFI 151 within 32 bits 12x faster; run once 1.01-1.03 |
| 137 | under the tier the list class's distance to built ahead of time from 1.17 to 1.11 (`equal` 1.19-1.21, `destruc` 1.25-1.27); run once, the corpus 1.31, the test files 1.19, compiling 1.05-1.11 |
| 153, 154, 59, 62 | correctness, a diagnosis and two features; not timed for speed |
| 88 | `fibfp` 3.25 under the tier, 3.21 built ahead of time |
| 150, so far | Safari: `sumfp` 4.07, `mbrot` 3.07, `sum` 6.19; V8 level |

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `tier-*.json` and `.log`: `run_tier.js`'s records, each pass.
- `codegen-*.json` and `.log`: `run_codegen.js`'s table and its records, each pass.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: the suite's records.
