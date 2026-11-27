# SRFI 151 on exact integers held as numbers, 2026-11-27

Task 152. SRFI 151's associative operations, `arithmetic-shift`, `bit-count` and `integer-length`
are JavaScript primitives (`src/extras/primitives/bitwise.js`), and each converted every argument
to a `BigInt` and its result back, small integers too. The compiler's liveness keeps its sets of
locals as integers operated on so: found by 143, under the tier, compiling and running the canonical
set once (5,564 ms), 124 ms was under the bitwise operations, 95 of it `bit-set?`
(`../late-twins-2026-11-26/`).

An exact integer up to 2^53 is a number, and the operations now work on numbers while their
arguments and result are: within 32 bits with JavaScript's operators directly; up to 2^53 as two
halves, the low 32 bits (`x >>> 0`) and the rest, which is under 2^21 either way from zero and so
also within JavaScript's 32-bit operators; `BigInt` only past 2^53. Two operands within 2^53 can
make -2^53 itself, which is past the safe range and so is held as a `BigInt`; the first draft
returned it as a number, which `eqv?` then told apart from the same integer computed otherwise, and
a test written first caught it.

Two trees, each a copy with its own prebuilt tables and its own `sjscompiler`:

- **A**, commit 1273088, before 152;
- **B**, commit 554d9c6, with it.

`run.sh` runs four measurements, each in turns, A B B A:

- `benchmarks/run_tier.js --set all --runs 3 --no-plain`: each program run once with the tier
  attached, as a page runs it, compiling counted, best of three (`tier-*.json`);
- `benchmarks/run_codegen.js`'s group `bitwise`, new with the task: `bitwise-ior` and
  `bitwise-and` on integers within 32 bits, up to 2^53 and past it, and `bit-set?` as the compiler
  uses it (`codegen-*.txt`);
- the two build steps that compile every shipped library and the compiler, each run once and
  timed (`builds-*.txt`, seconds);
- `sjscompiler`, the one canonical program that imports SRFI 151, under the tier and built ahead
  of time (`*.jsonl`, `*.log`).

`compare_tier.mjs` sums the tier runs by set. Node 24.11.1, an Apple M1 Pro, on mains power,
five-minute load 1.8-2.8, no sleep (`pmset -g log`).

## The operations

`run_codegen.js`, ns per call, compiled, best of each tree's two runs:

| workload | A | B | A over B |
|---|---|---|---|
| `bitwise-ior` within 32 bits | 54.5 | 4.6 | **11.9** |
| `bitwise-and` within 32 bits | 56.3 | 4.6 | **12.2** |
| `bitwise-ior` up to 2^53 | 62.3 | 26.7 | 2.33 |
| `bit-set?` within 32 bits | 74.8 | 20.2 | 3.70 |
| `bit-set?` up to 2^53 | 90.2 | 37.6 | 2.40 |
| `bitwise-ior` past 2^53 | 49.1 | 50.1 | 0.98 |

Interpreted, where the call itself costs about 600 ns, 1.04-1.13x. Up to 2^53 a result past 32
bits is a double V8 allocates, and the halves are a division and a multiplication, so it gains less
than within 32 bits. `bit-set?` is Scheme over `arithmetic-shift` and `odd?`
(`src/extras/scheme/bitwise.scm`).

## What it is for: the tier's compiling

Each set's total over its programs, a program's time the mean of its two passes, each pass's the
best of three runs; ratios A over B:

| set | programs | A, ms | B, ms | A over B | compiling, A, ms | B, ms | A over B |
|---|---|---|---|---|---|---|---|
| canonical | 46 | 3,778 | 3,667 | 1.03 | 2,189 | 2,086 | **1.05** |
| test files | 89 | 1,357 | 1,338 | 1.01 | 473 | 453 | 1.04 |
| corpus | 23 | 2,489 | 2,460 | 1.01 | 610 | 591 | 1.03 |
| pages | 3 | 137 | 134 | 1.02 | 36 | 34 | 1.03 |

The canonical set's compiling took 103 ms less, which is about what 143's profile found under the
bitwise operations, 124 ms.

The build steps, which compile every shipped library (3.3 s) and the compiler (3.1 s), are level:
A 3.347 and 3.263 s for the libraries, B 3.323 and 3.377; A 3.167 and 3.092 for the compiler, B
3.130 and 3.085. `sjscompiler`, whose liveness runs on Scheme-JS's own SRFI 151 through its glue, is
1.02 built ahead of time and level under the tier (A 0.0648 and 0.0652 s an iteration, B 0.0632 and
0.0670).

## The first form, and the path past 2^53

As first committed (commit 30f3491, timed in `first-form/`), an operation reaching an argument past
2^53 converted what the arguments before it came to -- for the first argument, the operation's
identity -- and combined it, before going on in `BigInt`s: `bitwise-ior` of an integer past 2^53
and a small one took 63.5 ns against A's 49.2, 0.77. A procedure with more than 53 locals has its
sets past 2^53, so that path is the compiler's too. It now starts from the large argument where
those before it came to the identity, which took the same call from 56.6 ns to 40.4 in isolation,
against A's 51.9, and in the suite of the group to 50.1, level. The first form's other figures
were the same within the noise: the operations within 32 bits 12.4x, the tier's compiling
1.02-1.05x, `sjscompiler` 1.03 built ahead of time.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `A-*.jsonl`, `B-*.jsonl` and their `.log`s: `sjscompiler`'s records.
- `tier-*.json`, `tier-*.log`: the runs with the tier attached.
- `codegen-*.txt`: the group `bitwise`.
- `builds-*.txt`: each build step, its exit code and its seconds.
- `compare_tier.mjs`: `node compare_tier.mjs A-1,A-2 B-1,B-2`.
- `first-form/`: the same, for the first form against A.
