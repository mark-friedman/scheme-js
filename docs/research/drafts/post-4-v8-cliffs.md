# Six V8 cliffs we hit compiling Scheme to JavaScript

The biggest speedups in our Scheme compiler did not come from compiler optimizations. We measured the
ceiling of 29 ideas before or instead of building them, and most would have bought between nothing
and 8%. <!-- results.md §6: 31 rows, two not measured; ceilings 1.00x (R153), 1.03x (task 138), 1.08x
(task 139), 1.02x (R153), 1.09x (R162) --> What mattered were six things V8 does, which we found only
in V8's own traces. On the code they touched, five of them cost between about 1.2 and 7 times; the
sixth turned out not to matter.
<!-- R163 (33.2 vs 27.9 ms, computed 1.19x) to R120 (6.5 vs 0.93 ns, computed about 7x) -->

This post is the practitioner's version of a paper. [TODO: link to paper 3.] It is for anyone who
generates JavaScript: from another language, from a template engine, from a query planner. The one
thing to take from it is to measure what an optimization could buy before building it.

## The setup

Everything here was measured with V8 as shipped in Node v24.11.1, on one Apple M1 Pro laptop (10
cores, 16 GB, macOS). <!-- results.md §1.1 --> The V8 version is [TODO: confirm; `node -p
process.versions.v8` printed 13.6.233.10-node.28 on that machine on 2026-11-07, but the dossier does
not record it]. We have not tried SpiderMonkey or JavaScriptCore. Read every number as "V8 on this
code", not as a law about JavaScript.

The compiler is Scheme-JS's. [TODO: link to the repository and to the announcement post.] It
translates R7RS Scheme into ordinary JavaScript functions that call each other on the native stack.
Each procedure also gets a second, resumable function that can rebuild its frame from a saved object,
which is how `call/cc` works without giving up the native stack. <!-- design.md; results.md §1.3 -->
The compiler is written in Scheme and compiles itself. It runs as a tier above an interpreter, or
compiles a whole program ahead of time.

How we measured:

- A ceiling first. Before designing an optimization, we added an unsound switch to the compiler
  that simply leaves out what the optimization would remove. The programs still check their answers.
  The gain is an upper bound: no correct version can beat it. <!-- method.md §4 -->
- Two copies side by side. Before and after are two copies of the repository, alike but for the
  change. Never a copy against the working tree (there is a story about this below). <!-- R142 -->
- Equal counts. Two configurations are compared at the same number of iterations (another story
  below). <!-- R166 -->
- Medians for the suite. The cross-implementation runner calibrates each
  program to about a second, runs one measurement per process, takes five samples for runs under ten
  seconds, and reports the median. <!-- results.md §1.5 -->

The programs are the 51 of the `ecraven/r7rs-benchmarks` suite plus our compiler run as a 52nd, in
eight workload classes that we never blend into one number. <!-- results.md §1.2 --> The runner is
[`benchmarks/compare_r7rs.js`](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/compare_r7rs.js); the latest stocktake's report is
[stock-2026-11-07.md](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-11-07.md), with charts in
[stock-2026-11-07.html](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-11-07.html). <!-- results.md §4 -->

## The ceilings: what we didn't build

| idea | ceiling | programs | what we did |
|---|---|---|---|
| direct calls to known global procedures | 1.00x | 15, built ahead of time | didn't build |
| direct calls to known local procedures | 1.01-1.06x, geometric mean 1.03x | 7 | didn't build |
| a closure as one function, no wrapper facing JavaScript | 1.08x on the list class (`graphs` 1.37x) | 16 | building a sound version |
| letting TurboFan inline our big procedures | `nboyer` +1.5%, `deriv` -3%, `earley` -12% | 3 | dropped |
| no stack-room check; no capture check after calls | 1.02x each | 15 | demoted to code size |
| type and range inference for small integers | 1.09x with every test removed; a cheaper test gave 1.28x | `sum` | built the cheaper test |
| dropping the source span from every pair | `earley` about 5% faster, `sboyer` about 3% slower | list programs | didn't do it |
| **assuming a primitive hasn't been redefined** | **1.16x, up to 1.78x on `array1`** | 15 | **built** |

<!-- rows: R153; task 138; task 139; R154; R153; R162; task 53, considered_and_rejected.md §2.8; R153 -->

A sentence on each.

Knowing the callee bought nothing. Once global variables were read through cells, a direct call saved
a cell read, a lookup and a few tests whose answers never changed. <!-- R68, R153 --> Our guess, which we have not
confirmed with a trace, is that V8's inline caches had already made these nearly free. [TODO: confirm
with `--trace-ic` or say it stays a guess.]

Local known calls were the same story at 1.03 times. Even `earley`, whose time is in exactly such
calls, gained only 1.04 times. <!-- task 138 -->

Making each closure one plain function was the only call-path idea with a real ceiling, 1.08 times on
the list class, with `graphs` at 1.37 and `lattice` at 1.31. <!-- task 139 --> It is less a compiler
optimization than a change to how procedures are represented, so it is being built as one.

TurboFan's inlining is in its own section below.

The stack-room and capture checks are what our own inliner would have removed beyond what V8 already
inlines. They were worth 2% each. <!-- R153, R154 -->

Type inference was the textbook answer to `sum` being slow. Removing every type test gained 1.09
times. A cheaper test, `(x | 0) === x` first, gained 1.28 times, because it let V8 hold the values as
32-bit integers where the general test made it hold them as doubles. <!-- R162 --> No inference
needed.

Dropping a field from every pair helped one program and hurt another. <!-- task 53 -->

The one assumption worth making in a closed world was "this primitive hasn't been redefined". Inlined
primitives test that their global still holds the primitive. Leaving the test out gained 1.16 times
over fifteen programs, 1.78 on `array1` and 1.60 on `nqueens`. All five closed-world switches together
gained 1.31 times. <!-- R153 --> Built properly, dropping the guards gained 1.21 times on those
programs. <!-- task 126 -->

## Cliff 1: a box in a branch that never runs

**The symptom.** We changed small exact integers to plain JavaScript numbers and began emitting some
float loops on raw doubles. Each loop had two kinds of branch that never run while it does: a guard
at the top of each iteration that boxes the variables and leaves if an operator has been redefined,
and the loop's exits, each boxing the value it returns. `sumfp`'s loop then took 6.5 ns an iteration.
That was slower than the boxed loop it replaced. The same loop with no call in any branch took 0.93
ns. <!-- R120 -->

**What was going on.** V8 compiles a long-running loop on the stack, as it runs (on-stack
replacement). In a process that had already made boxes, V8 had inlined the boxing function, and a box
or any call with the loop's variables in a branch inside the loop stopped V8 holding those variables
as raw doubles. Testing the guard as a Scheme value (`!== false`) instead of a JavaScript boolean cost
too: 2.2 ns against 0.93. The same function optimized from its start, not on the stack, ran at 1.3
ns. <!-- R120 -->

The detail that made this hard to find: the same loop alone, in a fresh process, was fast either way.
It was slow only in a process that had run other code first. <!-- R120 -->

**The reproduction.** [TODO: reproduction. About 20 lines: a float accumulation loop with a
never-taken branch that calls a boxing function, run once after that function has been warmed
elsewhere and once in a fresh process. It should show the slow case only after warming, and the fix
when the exit becomes a `break` followed by the box.]

**The fix.** Nothing inside a loop on raw doubles boxes or calls. An exit breaks out of the loop and
boxes afterwards. A failed guard breaks to a block whose end boxes the variables. The guard is a
JavaScript boolean test. <!-- R120 -->

| `sumfp` | time |
|---|---|
| boxed loop, before raw doubles | 4.3 ms |
| raw-double loop, box in a never-taken branch | 6.5 ms |
| raw-double loop, exits after the loop | 0.94 ms |

<!-- R120: "`sumfp` 0.94 ms, from 6.5, against 4.3 before 43" -->

**V8 or general.** We don't know. Our guess is that any engine compiling a loop on the stack with an
inlined allocation in its exit could do something similar, but we tried no other engine.

## Cliff 2: one closure or three

**The symptom.** Our compiler, run as a benchmark program, was slower when compiled in the same
process as the system than when built ahead of time into its own file: an iteration past the 40th
took 33.2 ms against 27.9. <!-- R163 -->

**What we believed.** The system's own expander and compiler had called the same library procedures
first, on their own data, so V8's type feedback for them was polymorphic. We cleared that feedback for
the 111 imported procedures just before the timed run. An iteration then took 32.9 ms instead of
33.2. Wrong guess. <!-- R163 -->

**What was going on.** In-process, each library procedure was made three times from one prebuilt
table: once in each of three library registries (the bootstrap's, the compiler's private one and the
program's). So each function had three closures. V8 specializes optimized code to a function's
closure context only when the function has one closure. <!-- R163 --> This is documented, in the V8
change that introduced it: "Count closures using the feedback vector cell map, specialize if
count==1". <!-- bibliography.md, v8-cl-2680313002 --> [TODO: link to codereview.chromium.org/2680313002]

The test that settled it: a build given two unused extra closures of each procedure took 32.6 ms an
iteration instead of 28.7. <!-- R163 -->

**The reproduction.** [TODO: reproduction. A factory that returns a function reading a captured
variable in a hot loop, called once, against the same factory called three times with only one of the
results used. The second should lose context specialization.]

| `sjscompiler`, ms an iteration past the 40th | time |
|---|---|
| in-process, three closures per procedure | 33.2 |
| in-process, type feedback cleared | 32.9 |
| the program given its own module instance | 30.2 |
| built ahead of time, one closure | 27.9 |
| built ahead of time, two extra closures added | 32.6 (against 28.7 in that run) |

<!-- R163 -->

**The fix.** Not made yet. Giving the program its own copy of the libraries' code costs 65 ms of a
command-line program's start-up, and sharing one instance across registries turned out to be a
redesign, not a patch. <!-- task 137 --> With its own copy, the corpus's programs ran 20% faster and
the test files 12%. <!-- task 137 -->

**V8 or general.** This one is a documented V8 rule. Anyone who loads the same compiled code more
than once per process can meet it.

## Cliff 3: object literals pretenured

**The symptom.** The continuation-heavy programs `ctak` and `fibc` took 1.4 to 1.5 times their built
time when run in-process. <!-- R164 --> We believed the in-process driver that finishes a capture was
slower. Both drivers were the same code. The built `ctak` itself, run in a process that had loaded the
system first, took 1.38 s against 0.98 alone. <!-- R164 -->

**What was going on.** V8 keeps statistics per allocation site, the place in the code where an object
literal is made. If nearly everything made at a site has survived a young-generation collection, V8
allocates later objects from that site straight into the old generation. With the system loaded,
scavenges happened while more saved frames were still held, so V8 pretenured every site that saves
frames. From then on every capture's frames went where only a full collection frees them.
<!-- R164 -->

**How we found it.** One flag: with `--no-allocation-site-pretenuring`, `ctak` compiled up front took
0.705 s against 1.0. <!-- R164 -->

**The reproduction.** [TODO: reproduction. One object-literal site that makes frame-like objects,
timed after a warm-up that makes the same site produce long-lived objects and without it, with and
without `--no-allocation-site-pretenuring`, and again with a constructor function in place of the
literal.]

**The fix.** No frame is an object literal. The runtime's frame records became classes, and each
compiled unit declares a constructor function for each set of locals its frames save. Classes for the
per-unit shapes cost 7 ms at start-up against 2 ms for constructor functions, so those are plain
functions. <!-- R164; considered_and_rejected.md §10 -->

| under the tier | gain |
|---|---|
| `ctak` | 1.63x |
| `fibc` | 1.29x |
| `puzzle` | 1.17x |
| the continuation class | 1.28x |
| `ctak` built ahead of time | 1.14x |

<!-- R164; task 135 -->

In-process, the three programs went from 1.26 to 1.49 times their built time to 1.05 to 1.13. The
generated code grew 3.6%. <!-- task 135 -->

**V8 or general.** Pretenuring by allocation site is a V8 mechanism. Our guess is that any code that
allocates many short-lived records from a few literal sites, in a process that has also made
long-lived objects there, is exposed. A benchmark in a fresh process won't show it.

## Cliff 4: dictionary mode, twice

**The symptom, first time.** A program built ahead of time and bundled ran `earley` 16% slower than
the same code unbundled, with the same garbage collection. <!-- R141 -->

**What was going on.** Generated code reads the runtime as properties of an object it is handed. From
source modules that object was a module namespace. Bundled by rollup, a namespace used as a value
becomes `Object.freeze({__proto__: null, ...})`, and V8 kept that object in dictionary mode, so every
property read was a hash lookup. <!-- R141 --> The fix was to hand generated code a copy made by
spreading.

| through the page bundle, in Node, per run | before | after |
|---|---|---|
| `nboyer` | 1.56 s | 0.81 s |
| `browse` | 1.69 s | 0.96 s |
| `deriv` | 0.29 s | 0.21 s |
| `earley` | 1.13 s | 0.92 s |

<!-- R141. `tak`, `fib`, `puzzle`, `fft` level. Re-measured from two equal copies (R142): `nboyer` 1.62
to 0.84 s, `browse` 1.75 to 0.99 -->

**The symptom, second time.** When we let a compiled closure keep the interpreter's closure object as
its identity, so that compiled code read its callee's entry from that object, `fib(30)` under the tier
slowed from 34 ms to 50. <!-- R110 -->

**What was going on.** The interpreter named each closure with `Object.defineProperty(closure,
'name', ...)`. Reconfiguring a function's own property put the function's properties into dictionary
mode, so every read of them was a hash lookup, the interpreter's included. Naming each function by the
key it is created under fixed it. <!-- R110 -->

| | before | after |
|---|---|---|
| `fib(30)` under the tier | 50 ms | 34 ms |
| `fib(27)` interpreted | 455 ms | 402 ms |
| making 300,000 closures | 397 ms | 283 ms |

<!-- R110 -->

**How we found it.** `%HasFastProperties(obj)`, under `--allow-natives-syntax`. The test suite now uses
it to check that the bundled runtime keeps fast properties. <!-- R110, R141 -->

**The reproduction.** [TODO: reproduction. A hot loop reading three properties from a module namespace,
from a frozen null-prototype object and from a spread copy, with `%HasFastProperties` printed for
each; and a call loop over functions named with `Object.defineProperty` against functions named by
their binding.]

**V8 or general.** The mechanisms are V8's. The first cause is a bundler's output meeting them, so
it can hit anyone whose hot code reads a bundled namespace object. [TODO: check whether V8 documents
either cause.]

## Cliff 5: a slow path in the loop

**The symptom.** `sum`'s generated loop takes 1.05 ns a step. Plain JavaScript's loop takes 0.57.
<!-- R165 -->

**How it hid.** We had first timed the loop taken out of the runtime, and it was within 5% of plain
JavaScript. That measurement was wrong. Taken out, the loop was inlined into the caller that timed
it, which passed the constant 10,000, so V8 inferred the counter's range and dropped the tests and the
slow paths they guard. Compiled alone with its argument unknown, as the runtime calls it, the loop
takes 1.05 ns. <!-- R165 --> Under `--prof`, 91% of the ticks were in the loop, which untagged and
retagged its counter every step. <!-- sum-loop-2026-10-18 README -->

**What was going on.** Each inline arithmetic expansion has a slow path, and the slow path is a call
that never happens. TurboFan keeps a loop that contains a call, even in a branch never taken, as it is:
its variables tagged and rechecked each step, the loop not unrolled. No way of hiding the slow path
that we tried (a constant, a property, a local, an array element) let V8 drop the branch. When a failed
test leaves the loop by a return that calls nothing, the same tests cost nothing, and V8 holds the
counter and the sum as 32-bit integers and unrolls the loop four times. <!-- R165;
sum-loop-2026-10-18 README -->

**The reproduction.** [TODO: reproduction. The scripts in `benchmarks/results/sum-loop-2026-10-18/`
are a starting point. Reduce them to one file timing `for (let i = n; i >= 0; i--) s += i` against the
same loop with a never-taken call in its body, and against the call moved after a `return`, all called
from an unoptimized caller so that `n` is unknown.]

| the loop, called with `n` unknown | ns a step |
|---|---|
| plain JavaScript | 0.57 |
| generated, slow-path calls in the loop | 1.05 |
| generated tests, failures leaving by a return that calls nothing (by hand) | 0.51 |

<!-- R165 -->

**The fix.** Planned, not built: a second form of such a loop, which leaves for one iteration of the
general form when a test fails and then comes back. It is correct only when nothing the body does
before a test is visible outside it. <!-- task 141 -->

**V8 or general.** Our guess, labelled as one, is that this is the most general of the six: every
code generator that inlines a fast path with an out-of-line slow path puts calls in loops.

## Cliff 6: the inlining limit that wasn't the problem

**The belief.** Native Scheme compilers beat us on calls partly by inlining. TurboFan refuses to inline
nearly every procedure our programs spend their time in, because each is over its limit of 460 bytes
of bytecode. `--trace-turbo-inlining` named them in `nboyer`: `rewrite`, `rewrite-args`,
`one-way-unify1`, `apply-subst`. That looked like the cause. <!-- R154 -->

**The measurement.** With the limit raised to 4,000 bytes, TurboFan inlined them. Built ahead of time,
`nboyer` ran 1.5% faster, `deriv` 3% slower and `earley` 12% slower. <!-- R154 --> Not the cause.

**Where the limit did bite.** After the change in Cliff 3, `sum` built ahead of time took 0.62 s where
it had taken 0.53, 17% longer, with its loop unchanged. <!-- 17% computed from 0.62 / 0.53 --> The small thunk the benchmark times had grown from 459
bytes of bytecode to 461. Past 460, V8 compiled it alone and inlined the loop's procedure into it,
where the loop ran at 1.24 ns a step against 1.07. With `--max-inlined-bytecode-size` at 470 the build
took 0.57 s, and at 500, 0.54. <!-- task 136; sum-loop-2026-10-18 README -->

**The reproduction.** [TODO: reproduction. Two versions of a small timed thunk around a hot loop, one
at 459 bytes of bytecode and one at 461, with `--trace-turbo-inlining` showing where the loop lands.]

**V8 or general.** The number 460 is V8's. Other engines that inline presumably have limits
of their own, but that is a guess: we have not looked.

## Measuring went wrong more often than the code did

| error | what it did | what caught it |
|---|---|---|
| our own eight microbenchmarks | 98.0% of their calls hit an inlined primitive, against 34.2% in real code; about 12x became 1.39x | the question "how do we know these are the right benchmarks?" |
| an unsound configuration | every early speedup was measured with an unsound guard; the sound one compiled nothing in 41 programs | the first run of the real suite |
| a copy of the repository | the repository ran `fibc` a fifth slower than an identical copy | an implausible result |
| different calibrated counts | "2.55x slower" was 4.96 against 4.95 ms | rerunning at equal counts |
| a profile with 66% overhead | pointed at an optimization that measured 7% slower | an A/B test |

<!-- rows: R20; R28; R142; R166; R19 -->

The copy of the repository is the one we still can't explain. To measure a change, we ran "before"
from a copy of the repository in a scratch directory and "after" from the repository. `fibc`, which
none of the changed code reached, came out about a fifth slower after, over six interleaved runs. Then
we copied the repository's `src/` into the scratch directory, identical file for file. The copy ran
`fibc` in 15.4 to 16.0 ms. The repository ran it in 18.9 to 19.8. Copies at a short path and at an
80-character path ran alike, so it isn't the path's length, and nothing in the code or in Node's
settings names the directory. We never found the cause. <!-- R142 --> Since then, before and after are
always two copies of equal standing.

The counts error is subtler, and it will bite anyone who calibrates. Our runner raises each
configuration's iteration count until a run takes about a second. Two stocktakes found our compiler
benchmark 2.55 to 2.64 times slower under the tier than compiled up front (a third, on 7 November,
2.49 times, for the same reason). At equal counts, the two
take the same time an iteration once warm: 4.96 and 4.95 ms. Each run also has a fixed part, 0.41 s
under the tier (its compiling) and 0.22 s up front. Calibration had run 28 iterations under the tier
and 94 up front, so it divided that fixed part by different numbers. <!-- R166 --> Compare
configurations at equal counts, or by the cost of an iteration past the first.

The microbenchmarks error came from a question asked on the first evening. We had chosen every
optimization by measuring against eight programs we had written ourselves, so the programs and the
optimizations were fitted to each other. <!-- R20; method.md §5 --> The `ecraven/r7rs-benchmarks`
suite replaced them.

The unsound configuration was a guard that was written, documented and tested, and then the benchmarks
were pointed at an entry point that didn't use it. With the correct guard, 0 of 41 programs compiled
anything. <!-- R28 -->

## Lessons

**For people generating JavaScript.** These are what worked for us, on V8, on this code.

- Measure the ceiling first. Most of ours said no.
- One closure per hot function. If the same compiled code is instantiated several times in one
  process, V8 stops specializing it to its context.
- Constructors, not object literals, for short-lived records made in bulk, or at least know that
  pretenuring is deciding per site.
- Slow paths out of loops. A call that never runs still costs a hot loop its unrolling and its
  untagged variables.
- No `Object.defineProperty` on a function's `name` after creating it. Check fast properties with
  `%HasFastProperties` rather than assuming them.
- Benchmark inside a process that has run other code. Three of the six cliffs depended on what
  else the process had loaded, and a program run alone in a fresh process did not show them. <!-- R120, R163, R164 -->
- Two copies, equal counts, and checked answers.

**For engine people.** These are opinions.

- The closure-count rule is documented in a code review from 2017. A line about it in V8's guidance for
  code generators would have shortened our investigation. [TODO: check whether such guidance exists.]
- A never-taken call in a loop's branch costing unrolling and untagged variables surprised us. Whether
  a branch with no feedback could be treated as a deoptimization exit, we don't know enough to say.
- Allocation-site pretenuring that depends on what the process loaded earlier makes benchmarks
  disagree between a fresh process and a real one. A trace flag that reports which sites were
  pretenured, if one exists, would be worth documenting. [TODO: check `--trace-pretenuring` or
  similar.]

The repository is [github.com/mark-friedman/scheme-js-4](https://github.com/mark-friedman/scheme-js-4), and
the latest stocktake's report [stock-2026-11-07.md](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-11-07.md).
[TODO: link to the paper.]
