# The libraries slower in-process, 2026-10-17

Task 137, from task 116: compiled up front, `sjscompiler`'s calls into the libraries took longer than
the same procedures built ahead of time. 116 put it down to the system's own Scheme -- its expander and
compiler -- running the shared procedures first on their own data, so that V8's feedback for them was
polluted. That was not it: each library procedure is made three times in-process, and V8 optimizes a
function with more than one closure less well. All at commit `e02a31d`, Apple M1 Pro, mains power.

## The gap, at equal counts (`equal-counts.txt`, `counts.sh`)

Seconds a run of `sjscompiler`, three runs each, the configurations taking turns:

| iterations | built ahead of time | up front | tier |
|---:|---:|---:|---:|
| 40 | 1.458 | 1.661 | 1.713 |
| 80 | 2.575 | 2.989 | 3.082 |

An iteration past the 40th: 27.9 ms built, 33.2 up front, 34.2 under the tier (1.19x and 1.23x).

## Where it goes, and what it is not

- **Profiles at 80 iterations** (`profiles.txt`): the timed run 2,693 ms built and 3,077 up front, the
  libraries' procedures about 317 ms of the difference -- `assq` 280 ms against 161, `map-in-order` 103
  against 61, `reverse` 100 against 71, `reduce-right` 53 against 26.
- **The code is the same** in the prebuilt table and the build, but for a dead statement and an
  unfolded `typeof 0`.
- **Deoptimizations** (`deopts.txt`): 289 in the up-front run against 51, but one to three in each hot
  library procedure in either.
- **Inline caches** (`assq-caches.txt`, from `--log-ic`, `ics.mjs`): monomorphic in both; up front, eight
  call sites and global reads ran in `assq` that never ran in the build -- its branches for an entry
  that is not a pair and a list past 32, taken by the system's own Scheme.
- **Feedback cleared** (`cleared.mjs`): up front, with V8's feedback for the 111 procedures the program
  imported deoptimized and cleared just before the timed run, an iteration past the 40th took 32.9 ms
  against 33.2 -- what the system taught V8 about them is not the gap.

## What it is: three closures (`who-makes.mjs`)

Each procedure of a prebuilt library is made three times in a process running a program: in the
seed's registry, the system's own; in the compiler's private registry (`withCompilerLibrary`); and in
the program's -- each restoring the library from the one table, so each procedure's function has three
closures. V8 specializes optimized code to a function's closure context only when it has one, so the
values its code reads from the closure -- the runtime, the global cells, the stack -- are loaded at each
use rather than folded in.

- **A build given more closures**: the built `sjscompiler` with each procedure's factory called twice
  more, the closures thrown away, ran an iteration past the 40th in 32.6 ms against 28.7 -- the whole
  gap.
- **The program given its own copy** (`own-copy.patch`, the harness's page libraries imported from the
  table module with a query, so a second module instance with functions of its own): 30.2 ms up front
  and 30.3 under the tier.

## What its own copy would gain and cost

The canonical suite under the tier, the program's libraries shared or its own, two rounds each
(`run.sh`; `node own-table.mjs . --programs`): the list class 1.05x -- `equal` 1.28x, `destruc` and
`deriv` 1.13x, `peval` 1.11x, `conform` 1.10x, `ray` 1.09x, `sjscompiler` 1.08x -- the other classes
0.99x-1.02x, `fibc` 0.95x.

`run_tier.js --set all`, total ms (`run2.sh`, `sets2-*.json`; `sets-*.json` an earlier pair of rounds
that agrees), with the compiler given a copy of its own as well (`all`):

| set | shared | the program's own | the compiler's too |
|---|---|---|---|
| canonical | 4,504 / 4,482 | 4,592 / 4,469 | 4,408 / 4,381 |
| test files | 1,319 / 1,327 | 1,231 / 1,182 | 1,179 / 1,168 |
| corpus | 2,722 / 2,742 | 2,262 / 2,194 | 2,169 / 2,178 |
| page | 150 / 150 | 153 / 143 | 148 / 149 |

Each copy is a second instance of the 6.5 MB table module for V8 to parse: a one-line program through
the CLI took 0.35 s shared, 0.415 with the program's own copy and 0.48 with the compiler's too, five
runs each, twice; the harness's worker grew from 153 MB to 160 at its peak with the program's copy. A
page's bundle holds the tables once, and cannot import a module twice.
