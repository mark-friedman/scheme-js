# Procedures on raw doubles, 2026-11-27

Task 88's second lever. An inexact real whose value is an integer is boxed, so a recursive procedure
on inexact reals passes and returns a box at every call whose value is integral, and tests every
value for one: `fibfp` in `benchmarks/r7rs/src` took 1.8 times as long once integral inexacts were
boxed (task 43). A procedure whose every value is provably an inexact real and which calls nothing
but itself -- its body `if`s of comparisons, `let`s, inexact constants, `+`, `-` and `*` inlined, and
calls to itself -- now has a second entry on raw doubles, `$proc$d`: its arguments and result raw,
its calls to itself made to it directly, a tail call to itself a jump. The fast form enters it when
its arguments arrive inexact, the operators are intact and its global still holds the procedure,
and boxes the result once. Each call takes room from the stack as a compiled frame does; with none
it throws, and the fast form makes the call the ordinary way, from the start, since nothing the
entry on raw doubles did can be seen ("Procedures on raw doubles" in `src/compiler/emit.scm`).

Two trees, each a copy with its own prebuilt tables and `sjscompiler`:

- **A**, commit 8188afd, with the first lever only, its `run_codegen.js` given B's group
  `procedures on raw doubles`;
- **B**, commit 136e9e2.

`run.sh`, in turns A B B A: the group in both tiers (`codegen-*.txt`); `run_tier.js --set all`
(`tier-*.json`); and the suite's call and flonum classes with `sjscompiler`, under the tier and
built ahead of time (`*.jsonl`). Node 24.11.1, an Apple M1 Pro, on mains power, five-minute load
1.7-2.4, no sleep.

## The procedures

ns a call, compiled, the baseline subtracted, each tree's two passes:

| workload | A | B | A over B |
|---|---|---|---|
| `fib-fp` of 15., 1,973 calls | 21,588, 21,486 | 6,191, 6,216 | **3.5** |
| the same, given an exact 15 | 23,991, 23,996 | 6,206, 6,203 | **3.9** |
| a tail call to itself, 101 turns | 840, 840 | 56.9, 56.5 | **14.8** |

Given an exact 15, only the first call goes the ordinary way: it passes its calls `(- n 1.)`,
inexact. Interpreted, nothing moves.

## The suite

`fibfp` 3.25 times faster under the tier (2.484 ms an iteration to 0.765) and 3.21 times built ahead
of time (2.442 to 0.762): about half its time before integral inexacts were boxed, 1.5 ms. The rest
of the call and flonum classes is level, every program within 1%; `sjscompiler`, the compiler, 0.99
in both columns. `run_tier.js`'s sets are level, the time compiling 0.97-1.01: the emitter asks of
every procedure whether it has the shape.

## The first form

As first committed (3ddf8e5, timed in `first-form/`), the entry was left out of units with ways back
to their closures, which are the tier's: `fibfp` was 3.20 times faster built ahead of time and level
under the tier. A way back comes first in the fast form, and a closure run interpreted again fails
the test that the global holds the procedure, so such units have it now. And a procedure on exact
integers qualified, its parameters taken to be raw and exact constants beside them inexact: `fib`
was 0.87 built ahead of time, every call testing for inexact arguments in vain. A procedure now
needs an inexact constant to have the entry, as a loop does to be run on raw doubles.

`run_codegen.js` compared the tiers' results with `Number()`, which a boxed inexact integer is NaN
to, and reported the group's tiers disagreeing; it converts them first now.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <out dir>`.
- `codegen-*.txt`, `tier-*.json`, `*.jsonl` and their `.log`s: the records.
- `compare_tier.mjs`: `node compare_tier.mjs A-1,A-2 B-1,B-2`.
- `first-form/`: the same for the first form.
