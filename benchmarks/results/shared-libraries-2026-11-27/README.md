# The shipped libraries made once and shared, 2026-11-27

Task 137. Each shipped library a registry restores from its prebuilt table, from the text the table
was built from, is now made once for the process, in the library system's seed's environment, and
registered by every registry that shares: the program's, the compiler's, a page's harness
(`process-library` in `src/core/scheme/library_system.scm`). Before, the seed, the compiler and the
program each made its own instance from the one table, so each library procedure's function had
three closures, and V8 did not specialize its optimized code to the closure context. R163 found
that this, not anything the system's own Scheme taught V8 first, was why the libraries ran slower
in-process than in a build ahead of time, which has one registry and no seed
(`docs/shared_library_instances_2026-11-27.md`).

Two trees, each a copy with its own prebuilt tables and its own `sjscompiler`:

- **A**, commit a5f3869, before 137;
- **B**, commit d61af90, with it.

`run.sh` runs three measurements, each in turns, A B B A:

- `benchmarks/run_startup.js --runs 20 --no-browser`: start-up, phase by phase, the median of 20
  fresh processes (`startup-*.txt`);
- `benchmarks/run_tier.js --set all --runs 3 --no-plain`: each program run once with the tier
  attached, as a page runs it, compiling counted, best of three; each run is a registry of its own,
  which in B shares the process's libraries (`tier-*.json`);
- the canonical suite under the tier (`sjs-tier`), compiled up front (`sjs-upfront`) and built
  ahead of time (`sjs-ahead`), profile full (`*.jsonl`, `*.log`).

Node 24.11.1, an Apple M1 Pro, on mains power, five-minute load 1.8-2.6, no sleep (`pmset -g log`).

The runs found a fault in B, fixed since (*What the runs found*, below): a continuation taken out
of some shared procedures ran the rest of the program's form twice. Only `port_tests` among the
programs met it, and its runs are left out of the tier's sums.

## What it was for: the distance to a build ahead of time

Each in-process column's time over the same tree's time built ahead of time, by class, the
geometric mean over its programs (`gap.mjs`), A then B:

| class | tier, A | B | up front, A | B |
|---|---|---|---|---|
| bignum (2) | 1.022 | 0.996 | 1.003 | 0.994 |
| call (8) | 1.092 | 1.096 | 1.111 | 1.129 |
| continuation (3) | 1.124 | 1.084 | 1.087 | 1.053 |
| fixnum (4) | 1.070 | 1.056 | 1.071 | 1.057 |
| flonum (9) | 1.066 | 1.062 | 1.052 | 1.047 |
| list (17) | 1.173 | **1.114** | 1.100 | **1.042** |
| string (4) | 1.055 | 1.030 | 1.026 | 1.005 |
| vector (4) | 1.067 | 1.063 | 1.051 | 1.046 |
| all (51) | 1.106 | 1.080 | 1.076 | 1.053 |

The list class, where the libraries' procedures do most of the work, is where the distance
shrinks: compiled up front from 10% to 4%, under the tier from 17% to 11%. It is not closed. The
call class, where the libraries hardly figure, does not move. `sjscompiler` is left out of this
table and taken apart below.

## The suite, A over B

Ratios A over B by class, above 1 faster. "All" is every program, a program's time the mean of its
cells' medians (`../small-loops-2026-11-26/compare_runs.mjs --dir .`); "matched" leaves out the
cells whose iteration counts differ by more than 1.3 times across the four runs
(`compare_matched.mjs`), since the harness calibrates the count afresh in each run and a program
whose first iterations cost more than the rest comes out slower an iteration at a smaller count:

| class | tier, all | matched | up front, all | matched | ahead, all | matched |
|---|---|---|---|---|---|---|
| bignum | 1.012 (2) | 1.012 (2) | 0.996 (2) | 0.997 (1) | 0.986 (2) | 0.993 (1) |
| call | 1.010 (8) | 1.010 (8) | 0.997 (8) | 0.991 (5) | 1.013 (8) | 1.009 (4) |
| continuation | 1.037 (3) | 1.037 (3) | 1.032 (3) | 1.032 (3) | 0.999 (3) | 0.999 (3) |
| fixnum | 1.027 (4) | 1.027 (4) | 1.027 (4) | 1.030 (3) | 1.014 (4) | 1.009 (2) |
| flonum | 1.003 (9) | 1.003 (9) | 1.004 (9) | 1.004 (7) | 0.999 (9) | 1.001 (7) |
| list | 1.062 (18) | 1.031 (15) | 1.058 (18) | **1.062** (16) | 0.982 (18) | 1.000 (14) |
| string | 1.023 (4) | 1.023 (4) | 1.019 (4) | 1.022 (3) | 0.999 (4) | 1.002 (3) |
| vector | 1.009 (4) | 1.009 (4) | 1.011 (4) | 1.011 (4) | 1.006 (4) | 1.006 (4) |
| all | 1.031 (52) | 1.019 (49) | 1.026 (52) | 1.030 (42) | 0.997 (52) | 1.002 (38) |

Built ahead of time, where a program has one registry and nothing is shared, B is level with A, as
it should be: its 0.982 in the list class over every program is `sjscompiler`'s calibration alone.

The programs that moved by more than 5% in either in-process column, ms an iteration, A, B and A
over B:

| program | class | tier, A | B | | up front, A | B | | ahead, A | B | |
|---|---|---|---|---|---|---|---|---|---|---|
| `equal` | list | 2156 | 1807 | **1.19** | 2176 | 1793 | **1.21** | 1564 | 1576 | 0.99 |
| `destruc` | list | 2.518 | 2.014 | **1.25** | 2.561 | 2.018 | **1.27** | 1.943 | 1.932 | 1.01 |
| `lattice` | list | 0.061 | 0.044 | 1.39 | 0.044 | 0.043 | 1.01 | 0.040 | 0.040 | 1.00 |
| `conform` | list | 21.6 | 20.4 | 1.06 | 21.3 | 19.8 | 1.08 | 18.1 | 18.5 | 0.98 |
| `peval` | list | 5.030 | 4.692 | 1.07 | 4.822 | 4.501 | 1.07 | 4.306 | 4.275 | 1.01 |
| `puzzle` | fixnum | 4.878 | 4.620 | 1.06 | 4.882 | 4.603 | 1.06 | 4.063 | 4.048 | 1.00 |
| `compiler` | list | 15.6 | 14.8 | 1.05 | 7.929 | 7.203 | 1.10 | 8.904 | 8.687 | 1.03 |
| `fibc` | continuation | 11.8 | 11.2 | 1.05 | 12.0 | 11.3 | 1.06 | 10.3 | 10.3 | 1.00 |
| `dynamic` | continuation | 42.3 | 40.1 | 1.05 | 37.3 | 36.3 | 1.03 | 37.9 | 38.0 | 1.00 |
| `quicksort` | list | 3.273 | 4.020 | **0.81** | 3.060 | 3.033 | 1.01 | 2.859 | 2.864 | 1.00 |

`equal` and `destruc` were most of the list class's distance: compiled up front, `equal` was 1.39
times its time built ahead of time and is now 1.14, `destruc` 1.32 and now 1.04. R163 measured
`equal` 1.28x faster with the program given its own copy of the libraries; shared, it is 1.19-1.21x.
`lattice` under the tier takes either about 44 us an iteration or about 61, sample by sample:
A's samples are mostly at 61 and B's at 44, a few of each in the other state. Two states of V8's,
which 137 makes the faster the likelier; `run_fix.sh`'s runs, below, show the same.

`quicksort` is the one program slower, and only under the tier: B's runs take 4.0 ms an iteration
where A's take 3.1-3.4, and one of B's four runs took 3.0 for two of its five samples. Compiled up
front and ahead of time it is level. Under the tier the compiler runs in the timed loop and calls
the same library procedures as the program. Their type feedback was shared before 137 too (R137);
in B each has one closure, whose optimized code V8 specializes to it, and the compiler's calls may
optimize or deoptimize the code the program runs. That this is the cause is not measured (task
154).

## `sjscompiler`, taken apart

Its iterations are few and long, and its first ones cost much more than the rest: the tier
compiling, V8 optimizing. So its time an iteration depends on the count the harness calibrated,
which differed between the trees: built ahead of time, A sampled 17 iterations and B 9, which
read as B 0.76 times as fast, though both builds are 8,518,740 bytes. Fitting each column's runs,
the calibration's and the samples', to a fixed cost plus a steady time an iteration, from the two
counts each was run at:

| column | fixed, A | B | an iteration, A | B | A over B |
|---|---|---|---|---|---|
| tier | 247 ms | 245 ms | 40.3 ms | 32.8 ms | **1.23** |
| up front | 219 ms | 199 ms | 37.1 ms | 33.3 ms | **1.11** |
| ahead | 257 ms | -- | 27.9 ms | -- | level |

Ahead of time B was run at one count only, 9, at 56.8 ms; A's fit gives 56.5 there. R163 measured,
an iteration past the 40th, 27.9 ms built and 33.2 compiled up front, and 30.2 with the program
given its own instance of the table's module.

## The tier's runs

`compare_tier.mjs` sums each set's programs, a program's time the mean of its two passes, each the
best of three runs; ratios A over B:

| set | programs | A, ms | B, ms | A over B | compiling, A, ms | B, ms | A over B |
|---|---|---|---|---|---|---|---|
| canonical | 46 | 3,780 | 3,614 | 1.05 | 2,154 | 2,061 | 1.05 |
| test files | 88 | 1,366 | 1,148 | **1.19** | 477 | 433 | 1.10 |
| corpus | 23 | 2,537 | 1,938 | **1.31** | 612 | 549 | 1.11 |
| pages | 3 | 138 | 131 | 1.05 | 35 | 36 | 0.96 |

R163's estimate, with the program given its own copy, was the corpus 20% faster and the test files
12%. Each run here is a registry of its own in a process that has already made the libraries, so
B's runs do not restore them again: the corpus's programs, which import the most, gain the most
outside compiling, 23 ms each, `rapid-mapping` 64 and `chibi-match` 52. That is what every
registry after a process's first gains; a page's one registry restores its libraries once either
way. Compiling, the tier's own work, is 5-11% faster in every set but the pages', whose three
programs compile 35 ms in all. `library_system_tests` is 9 ms slower in B for the tests 137 added
to it.

## Start-up

The median of 20 fresh processes each, A's two passes and B's:

| phase | A | B |
|---|---|---|
| the CLI evaluating 1, the tier attached | 249.4, 255.5 | 248.7, 251.3 |
| the CLI evaluating 1, `--no-compile` | 149.2, 152.4 | 150.8, 152.5 |
| importing the runtime's modules | 138.6, 142.3 | 139.3, 141.4 |
| making an interpreter: the library system starts | 52.0, 53.8 | 56.4, 57.1 |
| importing `(scheme base)` and `(scheme write)`, restored | 17.9, 16.4 | 13.2, 14.2 |
| starting the compiler | 94.2, 97.0 | 93.6, 94.6 |

Level as a whole. The library system's start takes 4 ms more, making the process's libraries' record
and entering its own restored libraries into it; importing `(scheme base)` and `(scheme write)`
takes 3.5 ms less, `(scheme base)` being the seed's own instance now; starting the compiler takes
2 ms less. The design expected more of the last: the compiler's start restores SRFI 1, 151 and 152,
which a program importing only `(scheme base)` and `(scheme write)` has not loaded, so they are
made there, once, as before.

## What the runs found

Under the tier, `port_tests` gave a wrong answer in both of B's passes and neither of A's: a
temporary file was gone when the test deleted it. It was not the tier: the program run without it
failed the same way, and so did the CLI, `node repl.js`, at d61af90, with or without
`--no-compile`. A continuation the program took, invoked from inside the thunk of
`with-output-to-file`, ran the rest of the program's top-level form twice.

`with-output-to-file` is compiled, and binds the port by `param-dynamic-bind`, which names
`dynamic-wind` and so is left interpreted: a closure the seed's interpreter made. An interpreted
closure runs on the interpreter that made it, so called from compiled code it ran in a run of the
seed's own, nested in the program's. That run was the seed's interpreter's outermost, which takes
a continuation it is given as its own: it ran the rest of the program's form, and when the call
returned the program's run ran it again. The same happened to any shared procedure called from
JavaScript, `vector-map` given a procedure that escapes; and a program's procedure that such a
call ran, ran where the program's debugger does not look, so a breakpoint in the thunk never fired.

Fixed by making a procedure of the seed's interpreter, called by compiled code or by JavaScript as a
procedure is called while another interpreter's run is in progress, run on that interpreter, as the
libraries' did when each program made its own (`joinsRunInProgress` and `callHost` in
`src/core/interpreter/interpreter.js`). The system's own calls into its Scheme, by
`callSchemeProcedure`, stay on the seed's: run on the program's, the debugger's hooks stepped
themselves and recursed without end, which was the first form of the fix. A run of the seed's that
such a call starts during a program's run is nested in the program's, as a run of the program's
interpreter would be (`nestedInAnother`), so JavaScript calling a shared procedure by
`callSchemeProcedure` is right too. Tested in `tests/tiers/continuation_tests.scm`, in both tiers
with the shared libraries, and `tests/functional/shared_libraries_tests.js`, an escape through
`callSchemeProcedure` and a breakpoint in the thunk; all failed at d61af90.

No test caught it before, because the suites run `port_tests.scm` against libraries read from
source, which are never shared, and the browser skips its file tests.

## The fix, timed

`run_fix.sh` times the tree with the fix, **C**, commit 2b132e0, against A, in turns A C C A: the
runs with the tier attached, and nine programs of the suite in the three columns -- the seven that
moved and `fib` and `tak`, which did not (`fix/`). Load 1.5-2.5, no sleep. C is B again, within a
hundredth:

| program | tier, A | C | | up front, A | C | | ahead, A | C | |
|---|---|---|---|---|---|---|---|---|---|
| `equal` | 2153 | 1804 | 1.19 | 2141 | 1780 | 1.20 | 1570 | 1578 | 0.99 |
| `destruc` | 2.544 | 2.005 | 1.27 | 2.508 | 2.003 | 1.25 | 1.927 | 1.933 | 1.00 |
| `peval` | 5.009 | 4.664 | 1.07 | 4.798 | 4.474 | 1.07 | 4.303 | 4.249 | 1.01 |
| `conform` | 21.5 | 20.3 | 1.06 | 20.9 | 19.6 | 1.07 | 18.4 | 18.3 | 1.01 |
| `lattice` | 0.061 | 0.044 | 1.39 | 0.043 | 0.043 | 1.01 | 0.040 | 0.040 | 1.00 |
| `quicksort` | 3.343 | 4.076 | 0.82 | 3.055 | 3.023 | 1.01 | 2.860 | 2.856 | 1.00 |
| `sjscompiler` | 70.9 | 55.1 | 1.29 | 55.2 | 47.5 | 1.16 | 43.2 | 56.6 | 0.76 |
| `fib` | 1.176 | 1.178 | 1.00 | 1.182 | 1.176 | 1.00 | 1.175 | 1.179 | 1.00 |
| `tak` | 0.302 | 0.302 | 1.00 | 0.301 | 0.301 | 1.00 | 0.295 | 0.296 | 1.00 |

`sjscompiler` sampled at the same counts as in `run.sh`'s runs, 8 and 11, 12 and 14, 17 and 9, and
read the same. The tier's runs, A over C: canonical 1.05 (compiling 1.06), test files 1.18 (1.09),
now 89 of them with `port_tests` right, corpus 1.31 (1.10), pages 1.03 (0.92, 35 ms in all).

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `startup-*.txt`: start-up.
- `tier-*.json`, `tier-*.log`: the runs with the tier attached; `compare_tier.mjs A-1,A-2 B-1,B-2`.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: the suite's records.
- `gap.mjs A-1,A-2 B-1,B-2`: each in-process column's distance to built ahead of time.
- `compare_matched.mjs A-1,A-2 B-1,B-2`: the suite A over B, cells whose counts differ left out.
- `run_fix.sh` and `fix/`: the tree with the fix against A, the same records by the same names, C
  for the fixed tree.
