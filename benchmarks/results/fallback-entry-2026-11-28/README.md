# A procedure that falls back begins with only a call, 2026-11-28

Task 160, its first change, timed on V8 (Node) against the tree just before it:

| copy | what |
|---|---|
| A | commit `7adb087`, before it |
| B | commit `f2f7e66`: a procedure of code that falls back, should an import it took for its primitive change, begins with only a call of its way back, a function of the unit's, rather than making the closure and calling it in the procedure itself |

Code compiled in the process with its imported primitives taken as such begins every procedure
with a test of whether to fall back to an interpreted closure (`fallback-way-back` in
`src/compiler/emit.scm`). A build ahead of time has no such test. The test is never true while a
benchmark runs, but what it guarded was a closure made in place and a tail call of it, and that
branch, never taken, counted toward the procedure's size where V8 decides what to inline.

Each copy has its own prebuilt tables and its own `sjscompiler`. `run.sh` measured each of three
things in turns, A B B A, so that drift falls on each copy alike: every program
`benchmarks/run_tier.js` has, run once as a page runs it, 16:30-16:50; every group of
`benchmarks/run_codegen.js`, 16:50-17:11; and the canonical suite under the tier, compiled up front
in the process and built ahead of time, profile full, an iteration once warm, 17:11-18:40. The
copies are clones, the corpus's and the references' downloads linked in. On mains power; the
machine did not sleep (`pmset -g log`). The five-minute load was 1.1-2.5 at the start of each pass.
Node 24.11.1, an Apple M1 Pro. A figure is A's time over B's, so above 1 is faster, and a class's
figure is the geometric mean of its programs'.

## What the branch cost, before the change

`cpstak` compiled up front, 1000 iterations, one process each, with the procedure's first line
written each way in a scratch copy:

| the first line of each procedure | seconds |
|---|---|
| the test, then the closure made and called in place, as A | 1.80 |
| no test at all | 1.32 |
| the test, then only `throw 0` | 1.38 |
| the test, then `return R.wayBack();` | 1.37 |
| the test, then the call and the closure's tail call, without the arrow that makes it | 1.80 |
| the test, then one `return $tailCall(R.wayBack(f, fb, arrow), [args])` | 1.80 |
| the test, then `return $tailCall(R.wayBack(), [args])` | 1.36 |
| the test, then `return R.wayBack(f, fb, arrow)` | 1.39 |
| the test, then one runtime call given the arrow and the arguments | 1.41 |
| the test, then a call of a function of the unit's, as B | 1.40 |

The cost is the branch's size, not the test: a branch that only throws costs what the test alone
does, and any branch holding the arrow and a tail call costs the full 1.80. `takl` the same way:
2.12 s as A, 1.94 with no test, with only a throw, or as B. `nucleic`, `equal`, `puzzle` and
`mbrotZ`, whose gap to the build was as large, took the same time with no test at all.

## The suite, warm

| class | under the tier | compiled up front | built ahead of time |
|---|---|---|---|
| call (8) | 1.045 | 1.038 | 0.996 |
| fixnum (4) | 1.002 | 1.000 | 1.001 |
| bignum (2) | 1.000 | 1.001 | 1.002 |
| flonum (9) | 1.002 | 1.000 | 1.001 |
| list (18) | 0.994 | 1.005 | 1.003 |
| vector (4) | 0.999 | 1.001 | 1.001 |
| string (4) | 0.996 | 1.001 | 1.005 |
| continuation (3) | 1.000 | 0.998 | 1.005 |

The call class is faster under the tier and up front, from two programs, in both pairs: `cpstak`
1.296 under the tier and 1.307 up front, 1.83 ms an iteration to 1.41, and `takl` 1.092 and 1.099,
2.11 to 1.93. Built ahead of time, where code has no such test, every class is level. `diviter` up
front read 0.936, B slower in both pairs, at 3.5 microseconds an iteration; run again alternately,
three processes of each, A took 1.03-1.28 s and B 1.05-1.19, the same.

After the change, up front over built ahead of time: `cpstak` 1.01, from 1.35 in the sixth
stocktake; `takl` 1.10, `nucleic` 1.17, `equal` 1.15, `puzzle` 1.14 and `mbrotZ` 1.16, which this
change did not touch (`benchmarks/results/up-front-gap-2026-11-28/`).

## The constructs, and programs run once

Every group of `run_codegen.js` is level but for one row: `case` on symbols, three data a clause,
the last matching, 6.8-6.9 ns compiled in A and 4.4-4.7 in B. Programs run once with the tier, by
set: canonical 0.994, corpus 0.999, page 0.994, tests 1.008. The compile time of `(chibi term
ansi)` read 7.1 and 6.4 ms in A against 9.3 and 9.7 in B; run again alternately, fifteen runs a
process, A 7.8 and 9.9, B 8.0 and 8.8, the same.
