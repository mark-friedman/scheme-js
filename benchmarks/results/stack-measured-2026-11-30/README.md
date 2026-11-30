# The compiled-code stack budget, measured on the engine, 2026-11-30

Task 170. On the comparison on three engines of 2026-11-29, `cpstak` ran out of stack in
SpiderMonkey's shell, `too much recursion`, both built ahead of time, where on 2026-11-24 it had run,
and under the tier. Compiled frames take the JavaScript stack until a budget of it is spent and then
move to the heap (`compiledStack` in `src/core/interpreter/unwind.js`); the budget was 65,536 slots
on every engine, sized on V8 in Node and kept by task 146
(`benchmarks/results/stack-budget-2026-11-25/`). This directory has why it failed, where else it
failed, and the budget measured on the engine that replaces it (`93244f4`).

Node 24.11.1, SpiderMonkey and JavaScriptCore as jsvu installs them, Chrome 158 and Firefox 160
headless, on an Apple M1 Pro.

## Which commit

`bisect.txt`: `cpstak` built ahead of time from each commit between 2026-11-24's (`246c912`) and
2026-11-29's (`ac0b719`), run three iterations in SpiderMonkey's shell (`git bisect run`). The first
that fails is `f5530c3`, task 142, a nested procedure's resumable form made once for its lambda.

That is not the cause, only the last straw. `cpstak`'s fast forms are the same text before and after
142. The largest budget at which each build runs in the shell (`limit.sh`):

| build | runs at | fails at |
|---|---|---|
| `8f4eb58`, before 142 | 67,069 | 67,324 |
| `f5530c3`, 142 | 65,029 | 65,284 |
| `4082cdf`, 169 | 59,674 | 59,929 |

The budget had left `cpstak` 2% before 142; the tasks since took its frames further, and 142 past
the edge.

## How near the others come

`limits-sm.txt`: every program of the suite built ahead of time from `4082cdf`, the largest budget
at which it runs in SpiderMonkey's shell. Fifty run at 262,144, four times the budget: their frames
never fill the shell's stack. `cpstak` fails above 59,674 and `equal` above 67,324, 3% above the
budget.

`depths.txt`: how deep each program's compiled frames go, in slots, with the budget 262,144 and
`room` an accessor noting the least left, in JavaScriptCore's shell, whose stack holds more.
`cpstak` fills any budget, its every call a tail call; then `equal` 80,334, `dynamic` 55,939,
`parsing` 18,500, `primes` 17,228, and every other program less. So a budget smaller than 65,536 but
above 56,000 moves only `cpstak` and `equal`, and one above 18,500 only those and `dynamic`.

Under the tier on SpiderMonkey `cpstak` fails above 60,439, and on V8 above 72,424, against 74,719
built ahead of time: what lies beneath compiled code under the tier costs little.

## Why: the estimate understates frames, and stacks differ

The budget is in slots, the emitter's estimate of a frame (`frame-size` in `src/compiler/emit.scm`:
its locals and parameters, and 8). The budget's comment held that this overstates a frame, so that
65,536 slots was about half of V8's stack. `shapes.js` recurses with one function of each of several
shapes until the engine stops it:

| shape, slots | V8 (Node) | SpiderMonkey | JavaScriptCore |
|---|---|---|---|
| 0 parameters, 2 temporaries, a call of none, 10 | 88,670 | 58,840 | 456,260 |
| 1 parameter, 2 temporaries, a call of one, 11 | 97,526 | 59,323 | 439,131 |
| 1 parameter, 2 temporaries, a call of four, 11 | 62,051 | 47,476 | 390,335 |
| 4 parameters, 6 temporaries, a call of four, 18 | 85,914 | 68,562 | 522,594 |
| 2 parameters, 20 temporaries, a call of two, 30 | 109,500 | 88,380 | 563,580 |

Slots the stack held (`shapes.txt`). V8's stack in Node is 984 KB, 125,952 words, so the narrow frame of 11 slots
takes about 14 of its words and the frame of 18 slots passing four arguments about 26: the estimate
understates both. In SpiderMonkey's shell the narrow frame is the costlier for its slots, in V8 the
wide one: SpiderMonkey's frames carry more of their own, which a small frame pays most for, and a
call's arguments, which the estimate leaves out, cost V8 most. (The third shape passes four
arguments to a function of one parameter, which compiled code does not.) 65,536 was three quarters
of V8's main thread in Node, and more than SpiderMonkey's shell holds.

And stacks differ more than engines. In Chrome and Firefox, in slots of the costlier shape
(`workers-measure.txt`, the measure below): a page's main thread in Chrome 85,608, as Node's; a Web Worker's in Chrome
43,758; a Worker's in Firefox 56,177, as SpiderMonkey's shell; a page's in Firefox more than the
87,381 the measure asks for. So `cpstak` built ahead of time from `4082cdf` (`workers-run.txt`):

| | Chrome | Firefox |
|---|---|---|
| on a page | runs | runs |
| in a Worker | Maximum call stack size exceeded | too much recursion |

And the build from 2026-11-24's tree, `246c912`, ran in a Worker in Firefox, as in the shell, and
failed in Chrome's: there the budget has never fit. Nor only for `cpstak`: `(count-up 100000)`, a
recursion that is not a tail call (`deep.scm`), built ahead of time from `4082cdf`, fails in a Chrome
Worker too, though not in Firefox's.
On V8 in Node, made to stand for a Worker with `--stack-size=500` (KB), both fail built ahead of
time and under the tier (`tests/functional/small_stack_tests.js`).

## The remedy: the budget measured

As the runtime loads, `stackCapacity` (`src/core/interpreter/stack_capacity.js`) recurses in two
shapes, narrow (1 parameter, 2 temporaries, 11 slots) and wide (4 parameters, 6 temporaries, passing
four arguments, 18 slots), until the engine stops it or it has shown 87,381 slots, and takes the
lesser; `stackBudget` (`unwind.js`) gives compiled code three quarters of it, at most 65,536.

A recursion of one function measures too much where the engine optimizes it partway down: V8
optimizes a function after 400 calls and SpiderMonkey after about 1,500, concurrently, and the
optimized frames are smaller. One function of each shape measured from 43,758 to 55,550 slots
from one fresh Chrome Worker to the next (`workers-measure.txt`), and 59,477 in Firefox's; a build
measuring so had budgets made from 43,722 and from 60,642 in two Workers, the second running
`cpstak` out of stack. With `JS_FLAGS="--no-maglev --no-turbofan"` one function measured 43,758 in
every Worker. So each shape is a ring of 32
functions, each calling the next, none called more than 261 times: 43,758 in every fresh Chrome
Worker with the optimizing tiers on, 56,177 in every Firefox Worker. Each is written out, since both
engines count a function's calls, and keep its optimized code, by its place in the source.
SpiderMonkey runs a function's first ten calls in an interpreter that takes no native stack for a
call, which over 32 functions inflated its measure 6%, so each is first called a dozen times,
returning at once.

The budgets it gives:

| | measured | budget |
|---|---|---|
| V8, Node, main thread | 85,914 | 64,422 |
| V8, Node, `--stack-size=500` | 43,020 | 32,251 |
| V8, Chrome page | 85,608 | 64,206 |
| V8, Chrome Worker | 43,758 | 32,818 |
| SpiderMonkey's shell | 56,023 | 42,017 |
| Firefox page | 87,395 | 65,536 |
| Firefox Worker | 56,177 | 42,132 |
| JavaScriptCore's shell | 390,291 | 65,536 |

The measure stops once it has shown enough, so it throws nowhere the stack is large: a page in
Firefox, JavaScriptCore. V8's main thread holds a little less than the wide ring is asked for, and it
throws there, once, as the runtime loads. It takes 1.3 ms in Node, 1.8-3.5 in SpiderMonkey's shell
and 2.4-2.8 in JavaScriptCore's, once, as the runtime loads, against the 196 ms a page takes to run
its first script (`run_startup.js`, task 41).

With it `cpstak` runs in Chrome's and Firefox's Workers, and `(count-up 100000)` in Chrome's
(`workers-run.txt`); and `cpstak`, `equal` and `dynamic` in both compiled columns on all three
shells.

## Timed

`run.sh` times, A B B A, the programs that recurse deepest and those 146 found moving with the
budget -- `cpstak`, `equal`, `dynamic`, `ack`, `divrec`, `primes`, `compiler`, `sjscompiler`,
`earley`, `peval`, `maze` -- profile full: under the tier, compiled up front and built ahead of time
on V8, and under the tier and built ahead of time in SpiderMonkey's shell. A is `4082cdf`, B
`93244f4`, each a clone at its commit. JavaScriptCore is not timed: its budget is 65,536 in both.
11:48 to 12:33, on mains power, no sleep; the load 2.5-3.2 through the V8 half, Chrome playing a
video until 11:54, and 1.7-2.7 through SpiderMonkey's (`run.log`). `node analyze.mjs run` prints
every cell; ratios are A's time over B's, the first pass's and the second's, above 1 B faster.

**On V8 nothing moved.** Only `cpstak` and `equal` go deeper than B's 64,422 slots, and both are
level: `cpstak` 0.991-1.006 in the three columns, `equal` 1.016-1.036 in the first pass and
0.993-1.005 in the second. Three programs differed by more than 3% in one pass: `compiler`,
`earley` and `sjscompiler`, none going deeper than 10,300 slots, so none can be the budget's.
Measured again on the machine quiet, at 1.0-2.8 (`run-again/`, `run-again.log`), `compiler` and
`earley` are within 2.2% in every column but `compiler` under the tier in the second pass, 0.950, A
faster; and `sjscompiler` takes discrete levels from run to run whichever tree runs it: under the
tier 69.6-69.9 ms in A-1, B-1 and B-2, and 56.4 in A-2.

**On SpiderMonkey, `cpstak` runs and `dynamic` is slower.** `cpstak` fails in both columns in A,
and in B takes 3.37 ms built ahead of time and 3.71 under the tier. `dynamic`, whose frames go 55,939
slots deep, past B's 42,017 there, moves them and is 1.04-1.05 times slower built ahead of time and
1.06 under the tier, in both passes. Nothing else moved more than 3% in both passes: `equal`, past
both budgets, 0.99-1.00.

`dynamic` is slower so only where the stack is small: SpiderMonkey's shell and a Worker's in
Firefox, whose budgets are 42,000. On a page in Firefox, as on V8 and JavaScriptCore, its budget is
65,536 or within 2% of it.
