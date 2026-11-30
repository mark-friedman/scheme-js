# `triangl` in the process since task 163: where its cells fall in the unit's context

Task 168, 2026-11-29. Since 163, `triangl` compiled in the process -- under the tier, and compiled up
front -- took 1.09-1.12 times its time before, and a cell's runs ranged over 10-15% where they had
been within 2%. Built ahead of time 167 had recovered it; in the process it had not
(`benchmarks/results/followups-2026-11-29/`, R187). This directory is how the cause was found.

**The cause is the layout of the unit's closure context, not the code of the assignment.** 163 added
two variables to the unit of each procedure that assigns a global -- `let S5 = null; const A5 = ...`,
the assigner and the function that makes it -- emitted beside the global's cell, ahead of the cells
the procedure reads afterwards. Both are captured, so V8 gives each a slot in the unit's context,
and every cell declared after them moves two slots on. A tagged field is loaded on ARM64 by `ldur`,
whose signed offset reaches 255 bytes, about 29 variables into a context; one further in needs its
offset in a register first, `movz` and a register-offset `ldr`. In the process `attempt`'s unit
begins with thirteen aliases of the runtime (`$TailCall`, `$step`, ... `$fb`) and the cells of `=`
and `cons` with their resolvers, so its hot cells -- `*board*`, `*a*`, `*b*`, `*c*`, `vector-set!` and
`attempt` itself -- were close to that edge already, and 163's two slots pushed them past it. The
builds timed for 167 have eleven aliases and leave those two cells out, six slots fewer, and their
hot cells stayed within reach, which is why the build had not shown it.

## The copies

Clones made for the follow-ups' timings, each with its own prebuilt tables:

| copy | commit | |
|---|---|---|
| A | `9a46d3d` | the tree before 163 (162) |
| B | `259474b` | 163 |
| F | `49d3ff7` | 167, the code of `aa9511b` |
| G | F | with its `src/compiler/host.js` patched to rewrite generated code (below) |

Two patches, in the copies only, for looking: `benchmarks/lib/r7rs_harness.js`'s up-front path
wrote each procedure's generated source to the file `DUMP_SRC` names, and `host.js`'s `instantiate`
applied the pairs of strings in `XFORM` to the source before `new Function`:

```js
let src = text(source);
if (process.env.XFORM) for (const [x, y] of JSON.parse(process.env.XFORM)) src = src.split(x).join(y);
```

Every timing is `zsh turns.sh <mode> <rounds> 10 ...`: `triangl` at ten iterations, each copy in
turn, in order and then in reverse; seconds for the ten. The load was 1.5-2.3 throughout. The tables
are all the sessions printed; nothing else of them is kept.

## What was tried

**Reproduced**, up front: A 0.900-0.926, F 0.931-0.999.

**Where the time is.** `--cpu-prof`, self time (`profsum.mjs`): `attempt` 910.9 ms of 1,420 in A,
1,102.1 of 1,612 in F; nothing else differs by more than a few milliseconds. Its generated code
differs from A's only in its one assignment, of the answer once an iteration, and the unit's
`let S5; const A5` beside `*answer*`'s cell. `--trace-opt --trace-deopt`: the same sequence of
optimizations and deoptimizations of `attempt` in both, Maglev and TurboFan, the same reasons at
the same places. `--trace-turbo-inlining`: the same, but that F inlines the assigner where A inlined
`Environment.set`.

**Not the assigner.** Up front, against F in the same session:

| variant | seconds | F beside it |
|---|---|---|
| G: every assigner a function of its own, made by `new Function`, so no record of V8's is shared | 0.950-1.004 | 0.933-0.991 |
| H1: the assigner calls `Environment.set` | 0.943-1.047 | 0.932-1.022 |
| V1: `attempt`'s assignment rewritten to `E.set("*answer*", $t6)`, the declarations kept | 0.945-1.010 | 0.984-1.011 |
| V3: rewritten to `R.globalAssigner(E, "*answer*")($t6)`, a new assigner each time | 0.999-1.073 | 0.984-1.011 |
| VALL: all three of the program's assignments rewritten to `E.set`, declarations kept | 0.917-1.066 | 0.932-1.070 |

A beside H1: 0.886-0.918. So neither what the assigner does, nor the call at the site, nor V8's
records of the assigner's one closure literal (168's hypothesis).

**Not the libraries.** B against A, and A with 163's `compiled_libraries.js` and runtime (Y): A
0.872-0.918, B 0.952-1.033, Y 0.874-0.916. A with 163's compiler and A's libraries could not be
made: the libraries' tables name the emitter they were made with, and the harness refuses stale
ones.

**The machine code.** `--print-opt-code`, `attempt`'s last TurboFan code: 10,560 bytes in A,
10,800 in F; its context constant `FunctionContext[52]` in A, `[54]` in F; immediate-offset `ldur`
loads 93 and 85, register-offset `ldr` 22 and 31, `movz` 157 and 181. The first context load in
the code is `ldur x7, [x6, #N]` in A and `movz x7, #N; ldr x8, [x6, x7]` in F.

**The layout, both ways.** `late.json` moves F's two declarations after the last cell (`attempt`'s),
so every cell keeps the slot it had before 163; `dummy.json` adds two captured variables of no use
to A, after `*answer*`'s cell, where 163 put its two:

| | up front | under the tier |
|---|---|---|
| A | 0.903-0.917 | 0.904-0.920 |
| A with two slots ahead of the hot cells (`dummy.json`) | 0.983-1.013 | |
| F | 0.933-1.046 | 0.997-1.031 |
| F with its two slots after the cells (`late.json`) | 0.899-0.924 | 0.898-0.917 |

The runs with the declarations after the cells are as steady as A's, within 3%; F's ranged over 12%.

## What it leaves

A procedure's speed in the process depends on how many captured variables of its unit come before
the cells it reads most: every cell has two slots, its own and its resolver's, and every unit
begins with thirteen aliases. Emitting the assigners after the cells recovers 163's loss; emitting
all the cells ahead of the resolvers and the aliases would keep more of them within reach in every
unit, which the plan takes up as task 169.
