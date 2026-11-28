# The seed's libraries closed, before and after, 2026-11-28

Task 156 timed on V8 (Node): the tree before it against the tree after it, side by side. Task 156
makes the environments of the three libraries the library system's seed loads -- `(scheme-js
special-forms)`, `(scheme core)` and `(scheme control)` -- as the library system makes any library's:
closed, holding only what they import and define, with each import noted as one
(`loadDeclared` in `src/core/interpreter/library_seed.js`). The tier takes a primitive that a closed
environment imports for the primitive, with no test on each use that it still is
(`fixed-primitives` in `src/compiler/driver.scm`), so code it compiles from `case`, whose `eqv?` is
`(scheme control)`'s, is again as fast as it was before 137 made those libraries the seed's.

| copy | what |
|---|---|
| A | commit `1242da9`, before it |
| B | commit `aca34be`, after it |

The copies differ in `library_seed.js`, its test in `tests/compiler/driver_tests.scm` and this
directory's `run.sh`, and nothing else: the prebuilt tables and `sjscompiler` are the same. `run.sh` measured each of three
things in turns, A B B A, so that drift falls on each copy alike:

- every code-generation group of `benchmarks/run_codegen.js`, compiled and interpreted, 08:30-08:51,
  on copies made with `git archive`;
- every program `benchmarks/run_tier.js` has (`--set all`: the canonical suite, the corpus, the page
  scripts and the test files), each run once as a page runs it, with the tier attached and compiling
  counted, and again interpreted, best of three, 08:52-09:12;
- the canonical suite under the tier and built ahead of time, profile full, an iteration once warm,
  09:12-10:17.

The last two ran on clones (`git clone --shared`) with the corpus's and the references' downloads
linked in, since `run_tier.js` reads the corpus and the suite's records name the copy's commit; the
archive copies had neither, and those two measures failed on them. All ran on mains power and the
machine did not sleep (`pmset -g log`). The five-minute load was 1.1-2.2 at the start of each pass;
within the suite it reached 2.6-2.8 for `paraffins` in A-1 and `simplex` in B-1, and 2.7-4.1 for
`browse`, `destruc` and `fft` in B-2, whose figures in that pass agree with the other pass within 3%.
Node 24.11.1, an Apple M1 Pro. A figure is A's time over B's, so above 1 is faster, and a class's
figure is the geometric mean of its programs'.

## `case`, compiled

| construct, compiled | A ns | B ns | A over B |
|---|---|---|---|
| `case` on symbols, 2 clauses, the first matching | 1.1-1.2 | 0.9 | 1.28 |
| `case` on symbols, 8 clauses, the last matching | 5.7-5.8 | 3.0-3.1 | 1.89 |
| `case` on symbols, 8 clauses, falling to `else` | 5.7-5.8 | 3.1 | 1.85 |
| `case` on characters, 8 clauses, the last matching | 5.8-5.9 | 3.0 | 1.95 |
| `case` on characters, none matching | 4.6 | 1.5 | 3.07 |
| `case` on symbols, 3 data a clause, the last matching | 7.2-7.4 | 6.8 | 1.07 |
| `case` on exact integers, 8 clauses, the last matching | 45.7-46.0 | 45.8-45.9 | 1.00 |

These are the constructs the cumulative run found slower since 137
(`benchmarks/results/cumulative-2026-11-27/`), and B is where that run's A was: 3.0-3.1 ns for 8
clauses, 1.5-1.6 for characters none matching. `case` on exact integers is level because its data are
not compared with `===`: it calls `eqv?` as before, and the test the fix removes is small beside the
call.

Of the 188 rows with a time over 0.5 ns, those above are the only ones compiled that differ by more
than 10% between both of A's passes and both of B's. Five interpreted rows do -- `write-char` to the
current port 1.56, three of the `calls` group 1.14-1.19, and a record modifier passed as a value 0.86
-- and none holds when its group runs alone, in turns, twice: `write-char` interpreted is 6.8-45.5 ns
in each copy. One row compiled, "what a value is: a character, asked fourth", is 18.3-19.7 ns in A
and 12.5 and 18.3 in B's two passes, and is left as unsettled.

## The suite, warm

| class | under the tier | built ahead of time |
|---|---|---|
| call (8) | 0.995 | 0.999 |
| fixnum (4) | 1.000 | 1.000 |
| bignum (2) | 1.001 | 1.001 |
| flonum (9) | 0.996 | 0.993 |
| list (18) | 0.995 | 0.990 |
| vector (4) | 1.002 | 1.003 |
| string (4) | 0.990 | 0.994 |
| continuation (3) | 0.999 | 0.999 |

Level in every class. Built ahead of time, which the change does not reach, moves as much as under the
tier, so B's 0.5-1% in the list, string and flonum classes is this comparison's floor, not the change.

`parsing` under the tier, 0.971 in both pairs, is the harness's choice of how many iterations a sample
runs, not the code. B's first iteration was faster, 34 ms against 36-37, so its calibration stopped a
doubling sooner, at 29 iterations a sample against A's 56; with fewer iterations a sample, the first
one's compiling counts for more in each. At like counts, 27-29, A's iteration is 17.8-17.9 ms and B's
17.5. `parsing` has 54 `case` expressions, `sjscompiler` 49 (1.012 under the tier in both pairs) and
`lattice` 5 (1.018).

## Run once

| set | run once with the tier | interpreted | compiling |
|---|---|---|---|
| canonical (46) | 1.014 | 1.005 | 1.018 |
| the corpus (23) | 1.004 | 1.006 | 1.005 |
| the page scripts (3) | 1.005 | 1.005 | 1.035 |
| the test files (93) | 0.994 | 1.002 | 0.993 |

Level. By class, the canonical set is 0.991 (flonum) to 1.044 (string, 4 programs). Single programs
move up to 12% either way, as this measure does between runs of one tree: each is one run of 5-20 ms.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir> [measure ...]`.
- `codegen-*.json`: `run_codegen.js`'s table and its records, each pass.
- `tier-*.json`: `run_tier.js`'s records, each pass.
- `A-*.jsonl`, `B-*.jsonl`: the suite's records.

The console logs `run.sh` writes beside them are not kept: the repository ignores `*.log`.
