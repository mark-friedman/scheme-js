# Saved frames made by constructors, 2026-10-18

Task 135: `fibc`, `ctak` and `puzzle` took 1.26-1.49 times their built time compiled in-process. The
cause was V8's allocation-site pretenuring: with the system loaded, V8 took the places that save frames
-- object literals in the runtime and in the generated code -- for places making long-lived objects, and
allocated every frame saved there in the old generation (`docs/compiler_findings.md`, R164). The fix:
the runtime's records of saved frames are classes (`SavedFrame`, `FrameLink` in
`src/core/interpreter/unwind.js`); each compiled unit declares a constructor for each set of locals its
frames save, and makes its frames with it (`frame-object` in `src/compiler/emit.scm`); the resumable form
is given the value returned as an argument of its own, so a resume copies nothing.

Before is `f52e80f`; after, the working tree that was committed, each a copy of its own (`head`, `new`),
on mains power, awake throughout, the copies taking turns (`measure.sh`, `measure2.sh`).

## The suite

`compare_r7rs.js --columns sjs-tier,sjs-upfront --profile full`, two rounds each side
(`suite-*.jsonl`); `node table.mjs .` prints the speed-ups, each side's geometric mean over its rounds.

| class | tier | up front |
|---|---|---|
| call | 1.00x | 1.00x |
| fixnum | 1.00x | 1.01x |
| bignum | 0.99x | 1.00x |
| flonum | 1.00x | 1.00x |
| list | 1.00x | 1.00x |
| vector | 1.00x | 1.00x |
| string | 1.00x | 1.00x |
| continuation | 1.28x | 1.25x |

`ctak` 47.7 ms an iteration under the tier to 29.3 (1.63x), `fibc` 15.6 to 12.1 (1.29x), `puzzle` 6.97
to 5.95 (1.17x); up front 1.50x, 1.28x, 1.22x. `dynamic`, which captures inside `dynamic-wind`, is
level. `sum` is 0.89x in both, 10.7 µs to 12.0 in each round, though its loop saves no frames and its
code is the same before and after (see the end).

Built ahead of time, `--only ctak,fibc,dynamic,puzzle`, two rounds (`ahead-*.jsonl`;
`BEFORE=ahead-head-1,ahead-head-2 AFTER=ahead-new-1,ahead-new-2 node table.mjs . --programs`): `ctak`
1.14x, `puzzle` 1.03x, `fibc` 1.02x, `dynamic` 1.00x. In-process the three now take 1.05-1.13 times
their built time under the tier.

## Constructs

`run_codegen.js --only captures` and `--only deep-recursion`, three rounds (`codegen-*.txt`), best of
five, ns a call with the baseline subtracted, compiled: an escape from ten calls deep 1,090 to 1,040, a
continuation re-entered twice 1,006 to 826; recursion 20,000 deep 1.78 ms to 1.68, 100,000 deep 10.8 ms
to 10.1. Interpreted, level.

## The tier's sets

`run_tier.js --set all`, two rounds each side (`sets-{head,new}-{1,2}.json`), totals in ms: canonical
4,483 and 4,497 before, 4,575 and 4,626 after; the test files 1,306 and 1,330, 1,317 and 1,367; the
corpus 2,789 and 2,738, 2,757 and 2,821; the page programs 155 and 152, 156 and 159. Two rounds more of
the canonical and test-file sets (`sets-*-{3,4}.json`): the canonical set's compiling 2,899, 2,913,
2,922 and 2,996 ms before, 3,002, 3,038, 3,026 and 3,002 after, 2.9% longer, most of it in `compiler`
and `sjscompiler`; what is not compiling level, 1,589 and 1,583 on average; the test files level.
The generated code is larger, a spill's `new $S0(a, b)` longer than `{ a, b }` and each constructor
naming its locals three times: `sjscompiler`'s output 341,026 characters to 353,451, the prebuilt tables
3-6%. Finding each set of locals by its names joined, as a symbol, rather than searching the unit's list
of sets, changed nothing (`compiler` compiling 1,061 and 1,059 ms either way), which leaves the code's
size, its generating and its parsing.

The constructors are functions, not classes: declared as classes the libraries' two thousand added 7 ms
to a one-line program's start through the CLI, 236 to 243 ms; as functions 2, 237 to 239 (25 runs
each, alternated).

## `sum`

`sum`'s loop, `run`, makes no call, so saves no frame; built ahead of time from the two copies, its
fast form is the same text, and V8 marks, compiles and replaces it on the stack in the same order. The
built program takes 0.53-0.55 s at 50,000 iterations of 10,000 steps before, 0.62 after, every run;
unrelated functions compiled first, to move where its code lands, change neither; with the literals
put back in the one procedure around the timed loop, still 0.62. At 100,000 steps an iteration, past 32
bits, both 0.92 s. `sum` was already 1.9 times plain JavaScript's time for no known reason (task 136);
this is the same question.
