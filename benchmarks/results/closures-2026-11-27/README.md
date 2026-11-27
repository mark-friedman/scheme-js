# A closure as one function, 2026-11-27

Task 142. A procedure that compiled code makes nested inside another -- a closure -- used to be
two functions made each time: its fast form, which compiled code calls with Scheme values, and a
function facing JavaScript over it, carrying six properties, with a stub in its resumable form's
place since 143. Now it is its fast form alone, marked as Scheme code by its lambda's descriptor (a
`CompiledLambda` made once with its unit, under `SCHEME_PRIMITIVE`) and given itself as its raw
entry, as a primitive is: two properties set as each closure is made. Its resumable form is made
once for its lambda, not with each closure; its frames save the free variables and the procedure
itself where its code reads them after the call, and the resumable form restores them as locals of
its own. The function facing JavaScript is made the first time the procedure crosses into
JavaScript, and kept on it (`facingFunction` in `src/core/interpreter/values.js`).

The ceiling this was built to reach is 139's, in `../ceilings-138-139-2026-10-18/`: a nested
procedure made as its fast form alone, which was unsound, ran the list class 1.08x faster built
ahead of time -- `graphs` 1.37x, `lattice` 1.31x, `deriv` 1.19x, `peval` 1.13x -- and 3-7% more on
four of them without each closure's resumable form. `cpstak`, which makes three closures a step,
was 1.44x faster the same way (`../hoot-wins-2026-11-25/`).

Four trees, each a copy with its own prebuilt tables and its own `sjscompiler`:

- **A**, commit a3b45dd, before 142 (143 corrected);
- **B**, commit f5530c3, the first step: a nested procedure's resumable form, or its stub under the
  tier, made once for its lambda, its frames saving its free variables;
- **C**, commit 33f8432, the second: a nested procedure made as its fast form alone, marked by its
  descriptor, with no raw entry;
- **D**, commit 1273088, C corrected: the procedure given itself as its raw entry.

`run.sh` takes two trees and runs three measurements, each in turns, A B B A (A C C A, A D D A):

- `benchmarks/run_tier.js --set all --runs 3 --no-plain`: each program run once with the tier
  attached, as a page runs it, compiling counted, best of three (`tier-*.json`);
- `benchmarks/run_codegen.js`'s groups `captures`, `deep-recursion`, `closures` and `calls`
  (`codegen-*.txt`);
- the canonical suite under the tier (`sjs-tier`) and built ahead of time (`sjs-ahead`), profile
  full (`*.jsonl`, `*.log`).

A's passes are numbered 1-6, two beside each other tree. Its six agree within 0.4% over the 52
programs in both columns, so a pair's ratios are taken against the A passes run beside it.
`compare_tier.mjs` sums the tier runs by set; `../small-loops-2026-11-26/compare_runs.mjs` sets two
sets of suite records side by side, a program's time the mean of its cell medians, a class's ratio
the geometric mean of its programs'. Node 24.11.1, an Apple M1 Pro, on mains power, five-minute load
1.5-2.7, no sleep (`pmset -g log`).

## The suite: compiled code

Ratios A over the other, by class, above 1 faster:

| class | ahead, B | C | D | tier, B | C | D |
|---|---|---|---|---|---|---|
| bignum (2) | 1.005 | 1.002 | 1.004 | 0.996 | 0.985 | 0.995 |
| call (8) | 1.030 | 1.096 | **1.097** | 1.024 | 1.074 | **1.076** |
| continuation (3) | 1.089 | 1.121 | **1.123** | 1.078 | 1.099 | **1.112** |
| fixnum (4) | 1.028 | 1.005 | 1.030 | 1.018 | 0.999 | 1.022 |
| flonum (9) | 1.002 | 1.008 | 1.005 | 1.003 | 1.003 | 1.006 |
| list (18) | 1.048 | 1.073 | **1.088** | 1.022 | 1.049 | **1.065** |
| string (4) | 1.001 | 1.003 | 0.995 | 1.004 | 0.993 | 0.993 |
| vector (4) | 1.014 | 1.035 | 1.043 | 1.017 | 1.013 | 1.050 |
| all (52) | 1.030 | 1.051 | 1.058 | 1.019 | 1.034 | 1.046 |

The programs D moves by more than 5%, A over D:

| program | class | ahead | tier |
|---|---|---|---|
| `cpstak` | call | 1.74 | 1.52 |
| `graphs` | list | 1.48 | 1.41 |
| `sjscompiler` | list | 1.32 | 1.27 |
| `ctak` | continuation | 1.30 | 1.26 |
| `lattice` | list | 1.29 | 1.08 |
| `matrix` | list | 1.21 | 1.18 |
| `deriv` | list | 1.19 | 1.21 |
| `peval` | list | 1.14 | 1.13 |
| `quicksort` | vector | 1.12 | -- |
| `puzzle` | vector | 1.11 | 1.07 |
| `conform` | list | 1.10 | 1.08 |
| `compiler` | list | 1.07 | 1.11 |
| `mazefun` | list | 1.07 | -- |
| `dynamic` | list | 1.06 | 1.07 |

None is slower by more than 5%. Built ahead of time D reaches 139's ceiling: the list class 1.088
against 1.08, `graphs` 1.48 against 1.37, `lattice` 1.29 against 1.31, `deriv` 1.19 against 1.19,
`peval` 1.14 against 1.13, `cpstak` 1.74 against 1.44. A here carries 143's stub, which the
ceiling's base did not (143 cost the list class 1.5% built ahead of time,
`../late-twins-2026-11-26/`), so measured from before 143 the list class is about 1.07x: the
ceiling's 1.08 within the noise, and soundly, the procedure crossing into JavaScript as it did.

`sjscompiler` is the compiler run as a program, and compiles as builds do, its resumable forms at
once. B's resumable forms take the fast form's frames rather than running a liveness of their own
(they check them against one only under the tier, where they are made later, and where the
prebuild steps ask), so the program does less of its own work: that is its 1.31 in B, not closures.
143 had made it 0.79.

## C's regression, and D

C ran `nboyer`, `sboyer` and `gcbench` 7-9% slower than A, in every pass and both columns (built
ahead of time 0.93, 0.92 and 0.91; under the tier 0.95, 0.93 and 0.94), where A's passes and B's
agreed with each other. Reproduced outside the suite, `nboyer` built ahead of time took 1.505 s
against A's 1.41; profiled, `rewrite` and `rewrite-args` took 619 ms of it against 531.

A compiled call site loads its callee's raw entry first, and takes the callee as its own raw entry
only when it has none (`($t9 = $t8?.[$RAW] ?? $t8)?.[$PRIM]`). C's closures had none, so every call
to one missed that load before finding its mark. Giving each closure itself as its raw entry, in
C's built `nboyer` by hand, brought it back to A's time; D does it in `render-factory`
(`src/compiler/emit.scm`). Built ahead of time, D's `nboyer` took 1.414 s. In the suite:

| program | ahead, A | C | D | A over D | tier, A | C | D | A over D |
|---|---|---|---|---|---|---|---|---|
| `gcbench` | 1.271 | 1.398 | 1.281 | 0.99 | 1.299 | 1.393 | 1.266 | 1.03 |
| `nboyer` | 0.145 | 0.155 | 0.145 | 1.00 | 0.153 | 0.162 | 0.151 | 1.01 |
| `sboyer` | 0.141 | 0.153 | 0.141 | 1.00 | 0.149 | 0.160 | 0.149 | 1.00 |

(seconds, A's from the passes beside C and D respectively.) C's representation had been chosen by
`repr.mjs`, a microbenchmark of making closures and calling them through compiled code's call
path, which still finds a closure with no raw entry the faster to call: run alone, 31 ns for four
calls against 45. Run in one process with the other representations it measures, it finds them
nearly level (77.4 and 75.6 ns), so its answer is the state of its own call site, not compiled
code's (R176).

## Run once, as a page runs it

Each set's total over its programs, a program's time the mean of its two passes, each pass's the
best of three runs; ratios A over the other:

| set | programs | A, ms | D, ms | A over B | A over C | A over D | compiling, B | C | D |
|---|---|---|---|---|---|---|---|---|---|
| canonical | 46 | 3,951 | 3,791 | 1.02 | 1.03 | **1.04** | 1.02 | 1.05 | 1.04 |
| test files | 88 | 1,366 | 1,329 | 1.04 | 1.03 | **1.03** | 1.07 | 1.06 | 1.06 |
| corpus | 23 | 2,584 | 2,513 | 1.01 | 1.02 | **1.03** | 1.03 | 1.03 | 1.04 |
| pages | 3 | 139 | 145 | 1.03 | 1.05 | 0.96 | 1.00 | 1.10 | 0.87 |

(A's milliseconds from its passes beside D.) The pages are three programs of 43-58 ms each, and one
pass of D's `events` took 57.7 ms where its others and every A pass took 49.7-51.1: within the
spread of a set that small. Compiling is a little faster because there is less to generate: each
closure's factory no longer makes a resumable form or its stub.

## Builds ahead of time

The 52 programs' builds in the suite's `sjs-ahead` column, each the best of its passes: A over B
1.016, over C 1.018, over D 1.018 (264 s to 260 s), `sjscompiler`'s own build level. 143 had made
them 2.0-2.5% slower; B's resumable forms taking the fast form's frames gives most of it back.

## Making closures and resuming frames

`run_codegen.js`, ns per call, compiled, the range of each tree's runs:

| workload | before 143 | A | B | C | D |
|---|---|---|---|---|---|
| making a closure | 15.7-15.9 | 18.6-19.2 | 11.6-12.0 | 4.2-4.6 | **4.0-4.1** |
| making a closure and calling it | 20.0-20.1 | 24.8-25.0 | 14.6-15.1 | 5.8-5.9 | **6.3-6.4** |

(before 143 from `../late-twins-2026-11-26/`.) D makes a closure 4.6 times faster than A, four
times faster than before 143. The raw entry costs D half a nanosecond on making and calling, the
store as each closure is made. Best of D's runs over A's: an escape from 10 calls deep 1.02, a
continuation re-entered twice 1.03, recursion 20,000 and 100,000 levels deep 1.04, the stub's call
on each resume gone; calls level. The interpreted column, which 142 does not touch, varies by ±12%
between runs of the same tree.

## Files

- `run.sh`: the measurement, `zsh run.sh <first copy> <second copy> <out dir> [<names> <first pass>]`.
- `A-*.jsonl`, `B-*.jsonl`, `C-*.jsonl`, `D-*.jsonl` and their `.log`s: the suite's records, by
  tree and pass.
- `tier-*.json`, `tier-*.log`: the runs with the tier attached.
- `codegen-*.txt`: the code-generation groups.
- `compare_tier.mjs`: `node compare_tier.mjs A-5,A-6 D-1,D-2`.
- `ahead_one.mjs`: builds one canonical program ahead of time in a tree, as the suite does, for
  profiling it outside the suite: `node ahead_one.mjs <tree> nboyer <out dir>`.
- `repr.mjs`: the microbenchmark of closure representations, `node repr.mjs [info1,info2,...]`.
