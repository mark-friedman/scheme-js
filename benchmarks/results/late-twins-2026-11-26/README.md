# Resumable forms made when first needed, 2026-11-26

Task 143. Under the tier, a compiled procedure's resumable form -- the copy of it, a state machine,
that resumes its frames when a continuation is reinstated or the stack is moved to the heap -- is
made the first time one of its frames is resumed, not as the procedure is compiled. The fast form
numbers the places where it can save a frame and finds what each saves by liveness over its own
statements (`fast-frames` in `src/compiler/liveness.scm`); a stub stands in for the resumable form
and makes it at its first call (`late-stub` in `src/compiler/emit.scm`, `make-late-twin` in
`src/compiler/driver.scm`). Prebuilt tables and programs built ahead of time make theirs as they
did, at once. The ceiling this was built to reach is R167's, measured in
`interpreted-share-2026-10-18/`: with no resumable forms at all, which is unsound, the programs of
`run_tier.js`'s sets that neither capture nor recurse past the stack ran 1.44x (canonical), 1.26x
(test files), 1.11x (corpus) and 1.14x (pages) faster, run once as a page runs them, compiling
1.6-2.0 times faster.

Three trees, each a copy with its own prebuilt tables and its own `sjscompiler`:

- **A**, commit ee75893, before 143;
- **B**, commit c7b4f17, 143 as first committed;
- **C**, commit a3b45dd, 143 corrected: each local's bit looked up once for all of a procedure's
  frames rather than once for each frame, and the stub naming only the procedure's function facing
  JavaScript, from which it reads the fast form and itself.

`run.sh` takes two trees and runs three measurements, each in turns, A B B A:

- `benchmarks/run_tier.js --set all --runs 3 --no-plain`: each program run once with the tier
  attached, as a page runs it, compiling counted, best of three (`tier-*.json`);
- `benchmarks/run_codegen.js`'s groups `captures`, `deep-recursion`, `closures` and `calls`
  (`codegen-*.txt`);
- the canonical suite under the tier (`sjs-tier`) and built ahead of time (`sjs-ahead`), profile
  full (`*.jsonl`, `*.log`).

`compare_tier.mjs` sums the tier runs by set; `../small-loops-2026-11-26/compare_runs.mjs` sets two
sets of suite records side by side, a program's time the mean of its cell medians, a class's ratio
the geometric mean of its programs'. Node 24.11.1, an Apple M1 Pro, on mains power, five-minute load
1.7-2.2, no sleep (`pmset -g log`).

## Run once, as a page runs it

Each set's total over its programs, a program's time the mean of its two passes, each pass's the
best of three runs; ratios A over the other, above 1 faster:

| set | programs | A, ms | B, ms | A over B | A over C | compiling, A over B | A over C |
|---|---|---|---|---|---|---|---|
| canonical | 46 | 4,654 | 3,927 | **1.19** | **1.18** | 1.35 | 1.34 |
| test files | 87 | 1,452 | 1,334 | 1.09 | 1.06 | 1.36 | 1.32 |
| corpus | 23 | 2,718 | 2,558 | 1.06 | 1.06 | 1.38 | 1.37 |
| pages | 3 | 153 | 140 | 1.10 | 1.08 | 1.32 | 1.30 |

(A's milliseconds from its passes beside B; beside C, A's were 4,670, 1,443, 2,732 and 150.) Between
a quarter and a half of the ceiling's gain -- canonical 1.18 of 1.44, test files 1.06 of 1.26,
corpus 1.06 of 1.11, pages 1.08 of 1.14, compiling 1.30-1.37 of 1.6-2.0 -- though the ceiling was
taken over the programs that neither capture nor recurse past the stack, and these over every
program that runs right. The rest is what the fast form still does that the ceiling,
being unsound, did not: it finds and saves its frames. Profiled under the tier, C compiling and
running the canonical set once (5,564 ms in all): generating fast forms 1,020 ms, of which finding
their frames (`fast-frames`) 269 ms; making resumable forms when first needed, 68 ms in all
(`make-late-twin` 40, `twin-form` 28).

## The suite: compiled code

Ratios A over the other, by class:

| class | tier, A over B | A over C | ahead, A over B | A over C |
|---|---|---|---|---|
| bignum (2) | 1.000 | 1.004 | 1.001 | 0.999 |
| call (8) | 1.000 | 1.002 | 0.997 | 1.001 |
| continuation (3) | 0.980 | 0.980 | 1.006 | 1.002 |
| fixnum (4) | 0.986 | 0.985 | 1.002 | 1.003 |
| flonum (9) | 1.005 | 1.006 | 0.998 | 0.998 |
| list (18) | 0.986 | 0.983 | 0.984 | 0.985 |
| string (4) | 1.005 | 1.004 | 1.003 | 1.003 |
| vector (4) | 1.032 | 1.037 | 1.000 | 1.001 |
| all (52) | 0.997 | 0.996 | 0.994 | 0.995 |

Level, but for one program: `sjscompiler`, 0.72 under the tier and 0.75 built ahead of time in B,
0.79 in both in C. Without it the list class is level (0.998 in C). Under the tier `array1` is 1.15
faster in both, `compiler` 1.05 and 1.08, `triangl` 1.05 in C: their timed runs compile less.

## `sjscompiler`: the compiler's own cost, magnified

`sjscompiler` is the compiler compiling 62 procedures of its own lowering pass, as a program any
Scheme runs (`../../r7rs/README.md`). It compiles as builds do, its resumable forms at once, so under
143 it does more than before: the fast form finds its frames, and the resumable form still runs its
own liveness, both to save its own frames when it suspends again and to check that each frame the
fast form saves holds what it reads. The real compiler does that too, and pays little for it: the
52 programs' builds ahead of time took 2.0% longer in B and 2.5% in C (258 to 264 s over the four
passes of each pair), `sjscompiler`'s own build 8.5% and 9.6%. `sjscompiler` ran 25% slower in B.

Its weak tables are why. In the compiler a weak table is a `WeakMap`; in `sjscompiler` it is an
association list searched with `assq` (`../../r7rs/sjscompiler/host.scm`), since R7RS-small has
nothing keyed by identity. Liveness numbers each local in such a table, and B looked up every local
of a procedure once for each of its frames: in `sjscompiler` each lookup walks the table, so the
work grew with the frames times the square of the locals. Profiled built ahead of time, one run of
the program, A against B:

| | A, ms | B, ms |
|---|---|---|
| the run | 1,737 | 2,124 |
| `assq` | 66 | 158 |
| `exactInteger` | 25 | 62 |
| `list?` | 32 | 51 |
| liveness (`live-in`, inclusive) | 194 | 230 |

C looks each local up once for all of a procedure's frames (`numbered-locals`), which brought
`sjscompiler` from 0.72-0.75 to 0.79 and left the real compiler's builds where they were. The same
program on Chez, where the glue's tables are the same association lists, was 5.5% slower in B than
in A (14.48 ms an iteration to 15.28), so most of the rest is Scheme-JS's own, and two pieces of it
are library code rather than the compiler's:

- **`assq` on a list longer than 32** probes 32 pairs, then walks the whole rest of the list with
  `list?` before searching it (`search-list` in `src/core/scheme/list.scm`): `list?` is a third of
  `assq`'s time here.
- **SRFI 151's bitwise operations** convert every argument to `BigInt`, small ones too
  (`exactInteger` under `%bitwise-and`, `%bitwise-ior`, `%arithmetic-shift`), and liveness's bit
  sets are made of them: 119 ms of B's 2,124 under bitwise operations.

So `sjscompiler` does not stand for the compiler where the compiler uses weak tables (R175).

## Making closures and resuming frames

`run_codegen.js`, ns per call, compiled, best of the two runs of each tree:

| workload | A | B | C | A over C |
|---|---|---|---|---|
| making a closure | 15.7-15.9 | 19.8 | 18.8 | 0.84 |
| making a closure and calling it | 20.0-20.1 | 25.6 | 24.8 | 0.81 |
| an escape from 10 calls deep | 1,013 | 1,028 | 1,021 | 0.99 |
| a continuation re-entered twice | 807 | 827 | 826 | 0.98 |
| 20,000 levels deep | 1,642,000 | 1,688,000 | 1,692,000 | 0.97 |
| 100,000 levels deep | 9,840,000-9,899,000 | 10,136,000 | 10,177,000 | 0.97 |

The other workloads are level. Each closure has a stub in its resumable form's place, a function
made with the closure, as the resumable form was; but the stub refers to what the closure's other
functions refer to, and so moved them out of registers into the context its closures share. B's stub
named the fast form, the function facing JavaScript and the raw entry; C's names only the function
facing JavaScript and reads the others from it, which took back a fifth of the cost. A resume pays
a call more, through the stub, about 2-3% on code that does nothing but capture and resume. Both are
for 142: a closure as one function, its free variables saved in its frames, has no stub to make.

## Files

- `run.sh`: the measurement, `zsh run.sh <first copy> <second copy> <out dir> [<names> <first pass>]`.
- `A-*.jsonl`, `B-*.jsonl`, `C-*.jsonl` and their `.log`s: the suite's records, by tree and pass.
- `tier-*.json`, `tier-*.log`: the runs with the tier attached.
- `codegen-*.txt`: the code-generation groups.
- `compare_tier.mjs`: `node compare_tier.mjs A-3,A-4 C-1,C-2`.
