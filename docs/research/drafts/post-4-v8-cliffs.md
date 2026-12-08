# Eight V8 cliffs we hit compiling Scheme to JavaScript

The biggest speedups in our Scheme compiler did not come from the optimizations a compiler textbook
ranks first. Of 47 ideas in our record, we measured 45 before or instead of building them, and most of
the textbook's would have bought between nothing and 9%. <!-- results.md §6: 47 rows, two not
measured; ceilings 1.00x (R153), 1.03x (task 138), 1.08x (task 139), 1.02x (R153), 1.09x (R162),
1.00x (R214), level (R216), 1.016x (R220) --> What mattered were eight things V8 does, which we found
only in V8's own traces. On the code they touched, seven of them cost between about 1.1 and 8 times;
the eighth turned out not to be the cause we took it for.
<!-- R185 (`puzzle` 2.67 vs 2.49 s, computed 1.07x) to R217 (`fibc` 8x) -->

This post is the practitioner's version of a paper. [TODO: link to paper 3.] It is for anyone who
generates JavaScript: from another language, from a template engine, from a query planner. The one
thing to take from it is to measure what an optimization could buy before building it.

## The setup

Everything here was measured with V8 as shipped in Node v24.11.1, on one Apple M1 Pro laptop (10
cores, 16 GB, macOS). <!-- results.md §1.1 --> The V8 version is [TODO: confirm; `node -p
process.versions.v8` printed 13.6.233.10-node.28 on that machine on 2026-11-07, but the dossier does
not record it]. We ran our benchmark suite on SpiderMonkey and JavaScriptCore too, and in Chrome,
Firefox and Safari, but every cliff below was diagnosed on V8, and none of the reproductions has been
run elsewhere yet. <!-- results.md §5.5 --> Read every number as "V8 on this code", not as a law about
JavaScript.

The compiler is Scheme-JS's. [TODO: link to the repository and to the announcement post.] It
translates R7RS Scheme into ordinary JavaScript functions that call each other on the native stack.
Each procedure also gets a second, resumable function that can rebuild its frame from a saved object,
which is how `call/cc` works without giving up the native stack. <!-- design.md; results.md §1.3 -->
The compiler is written in Scheme and compiles itself. It runs as a tier above an interpreter, or
compiles a whole program ahead of time.

How we measured:

- A ceiling first. Before designing an optimization, we added an unsound switch to the compiler, or
  edited the generated JavaScript by hand, to leave out what the optimization would remove. The
  programs still check their answers. The gain is an upper bound: no correct version can beat it.
  <!-- method.md §4, §14.1 -->
- Two copies side by side. Before and after are two copies of the repository, alike but for the
  change, timed in the order A, B, B, A. Never a copy against the working tree (there is a story about
  this below). <!-- R142; method.md §13 -->
- Equal counts. Two configurations are compared at the same number of iterations (another story
  below). <!-- R166 -->
- Medians for the suite. The cross-implementation runner calibrates each program to about a second,
  runs one measurement per process, takes five samples for runs under ten seconds, and reports the
  median. <!-- results.md §1.5 -->

The programs are the 51 of the `ecraven/r7rs-benchmarks` suite plus our compiler run as a 52nd, in
eight workload classes that we never blend into one number, and five newer programs of our own,
reported apart. <!-- results.md §1.2 --> The runner is
[`benchmarks/compare_r7rs.js`](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/compare_r7rs.js); the latest stocktake's report, of 7 December 2026, is
[stock-2026-12-07.md](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.md), with charts in
[stock-2026-12-07.html](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.html). <!-- results.md §4 -->

## The ceilings: what we didn't build

| idea | ceiling | programs | what we did |
|---|---|---|---|
| direct calls to known global procedures | 1.00x | 15, built ahead of time | didn't build |
| direct calls to known local procedures | 1.01-1.06x, geometric mean 1.03x | 7 | didn't build |
| inlining small procedures across libraries | 1.00x | `modular-adt`, the program it was for | didn't build |
| contification of a lexer's states | level, 0.749 s against 0.750 | `parsing`, the program it was for | didn't build |
| type and range inference for small integers | 1.09x with every test removed; a cheaper test gave 1.28x | `sum` | built the cheaper test |
| removing the two tests every call site makes of what came back | 1.107x | 27, built ahead of time | built one boolean instead, 1.074x |
| tail-filling list builders | 1.016x | `nboyer` | didn't build |
| decision trees for `match` | no faster than the clauses tried in order without closures | `symbolic-rewriter` | built the chain |
| letting TurboFan inline our big procedures | `nboyer` +1.5%, `deriv` -3%, `earley` -12% | 3 | dropped |
| a closure as one function, no wrapper facing JavaScript | 1.08x on the list class (`graphs` 1.37x) | 16 | built it: list 1.088x |
| a library's `map` or `fold` written out at a call with a `lambda` | `deriv` 1.18x; the suite 1.035x | built ahead of time | built it: `deriv` 1.46x |
| **assuming a primitive hasn't been redefined** | **1.16x, up to 1.78x on `array1`** | 15 | **built** |

<!-- rows: R153; task 138; R214; R216; R162; R215; R220; R209; R154; task 139, task 142; R191, P5.1
(results.md §3.3); R153 -->

A sentence or two on each.

Knowing the callee bought nothing. Once global variables were read through cells, a direct call saved
a cell read, a lookup and a few tests whose answers never changed. <!-- R68, R153 --> Our guess, which
we have not confirmed with a trace, is that V8's inline caches had already made these nearly free.
[TODO: confirm with `--trace-ic` or say it stays a guess.] Local known calls were the same story at
1.03 times. Even `earley`, whose time is in exactly such calls, gained only 1.04 times. <!-- task 138
--> Writing a program's small helpers into their callers by hand, as inlining across libraries would,
left `modular-adt` at 0.765 to 0.768 s against 0.768 to 0.772. <!-- R214 -->

Contification was supposed to fix `parsing`, whose lexer states are procedures that tail-call one
another. We merged 31 of them by hand into one `switch`. Level. The states are made once per file, not
per token, and their calls were already direct. A profile put most of the time in two small
procedures and in a character test that ran a Unicode regular expression per character. Fixing the
test gained 1.075 times. <!-- R216 -->

Type inference was the textbook answer to `sum` being slow. Removing every type test gained 1.09
times. A cheaper test, `(x | 0) === x` first, gained 1.28 times, because it let V8 hold the values as
32-bit integers where the general test made it hold them as doubles. <!-- R162 --> No inference
needed.

The call-site tests were the one ceiling on the call path worth having. After every call, compiled code
checks whether the callee answered with a pending tail call or a continuation's sentinel instead of a
value. Removing both tests (unsoundly) gained 1.107 times over 27 programs. Moving one out of line
gained 1.004, and a cheaper comparison 1.03, so the cost was the tests themselves, which V8 keeps in
their general form at a call site that sees every type. One boolean on the stack's record, set by
whoever answers with something other than a value and tested once per call, got 1.074 times. <!-- R215
-->

Tail-filling `map` and friends were supposed to help `nboyer`. By hand, 1.016 times. <!-- R220 --> Decision
trees for `match` lost to something simpler: the cost was a closure made for every clause tried, not
the repeated tests the trees avoid. <!-- R209 -->

TurboFan's inlining is in its own section below.

Making each closure one plain function was the call-path idea with a real ceiling, 1.08 times on the
list class, with `graphs` at 1.37 and `lattice` at 1.31. <!-- task 139 --> Built properly, as a change
to how procedures are represented, it reached the ceiling: 1.088 times on lists and 1.097 on calls.
<!-- task 142 -->

The other inlining that paid was not the kind our first inlining ceiling measured. When `map` is called
with a `lambda` written at the call, writing `map`'s loop there with the `lambda`'s body inside it
means no closure is made and none is called. V8 doesn't do that for you, even when each call site has
its own copy of the loop. Done by macros as a ceiling, `deriv` gained 1.18 times. Built as a compiler
pass, 1.46. <!-- R191; results.md §3.3, P5.1 -->

The one assumption worth making in a closed world was "this primitive hasn't been redefined". Inlined
primitives test that their global still holds the primitive. Leaving the test out gained 1.16 times
over fifteen programs, 1.78 on `array1` and 1.60 on `nqueens`. All five closed-world switches together
gained 1.31 times. <!-- R153 --> Built properly, dropping the guards gained 1.21 times on those
programs. <!-- task 126 -->

One caution from the second half of the project: a hand ceiling can cheat. Our ceiling for returning
escapes instead of throwing them said `ctak` would run 18 times faster. Built, it ran 2.44 times
faster, because R7RS calls `call/cc`'s receiver in tail position and the ceiling had ignored that.
<!-- R219 --> Our ceiling for a tail-filling `map` said `deriv` 1.17 times. Built with the check R7RS's
re-entry guarantee needs, it was 1.04 times built ahead and 1.32 times slower with nothing compiled, and
we didn't keep it. <!-- R223 -->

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
inlined allocation in its exit could do something similar, but we haven't tried the reproduction on
another engine.

## Cliff 2: one closure or three

**The symptom.** Our compiler, run as a benchmark program, was slower when compiled in the same
process as the system than when built ahead of time into its own file: an iteration past the 40th
took 33.2 ms against 27.9. <!-- R163 -->

**What we believed.** The system's own expander and compiler had called the same library procedures
first, on their own data, so V8's type feedback for them was polymorphic. We cleared that feedback for
the 111 imported procedures just before the timed run. An iteration then took 32.9 ms instead of
33.2. Wrong guess, for now (see Cliff 8). <!-- R163 -->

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

**The fix.** Each shipped library is now made once for the whole process and shared by the three
registries. In the list class, code compiled in the process went from 1.10 times the built program's
time to 1.04, and under the tier from 1.17 to 1.11, with start-up level. <!-- task 137,
compiler_plan_completed.md:149 --> The first fix we considered, a copy of the libraries for each
program, would have cost 65 ms of a command-line start. <!-- results.md §5.1 -->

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
generated code grew 3.6%. <!-- task 135 --> A caveat from our latest stocktake: there `ctak` compiled
in-process is back at 1.78 times its built time. Its runs fall into two speeds by process, and we
haven't found what picks one. <!-- results.md §4.4 -->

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

**The fix.** A loop that calls nothing but inlined primitives now runs first as a copy that holds its
integers as small integers and leaves for the general loop, at the head of an iteration, when one no
longer is. `sum` got 2.29 to 2.41 times faster in both tiers and the fixnum class 1.24 to 1.26 times.
<!-- task 141 --> It bit us twice on the way. The copy's ceiling had been taken where V8 inlined the loop
into its caller, so built ahead of time the first version gained nothing until the copy made its
variables 32-bit integers on entry. <!-- R173 --> And a copy that never paid for itself cost `mbrotZ`
12%, partly by spending V8's cumulative inlining budget on the loop's body twice. <!-- R174 -->

**V8 or general.** Our guess, labelled as one, is that this is the most general of the eight: every
code generator that inlines a fast path with an out-of-line slow path puts calls in loops.

## Cliff 6: the inlining limit that wasn't the problem

**The belief.** Native Scheme compilers beat us on calls partly by inlining. TurboFan refuses to inline
nearly every procedure our programs spend their time in, because each is over its limit of 460 bytes
of bytecode. `--trace-turbo-inlining` named them in `nboyer`: `rewrite`, `rewrite-args`,
`one-way-unify1`, `apply-subst`. That looked like the cause. <!-- R154 -->

**The measurement.** With the limit raised to 4,000 bytes, TurboFan inlined them. Built ahead of time,
`nboyer` ran 1.5% faster, `deriv` 3% slower and `earley` 12% slower. <!-- R154 --> Not the cause.

**Where the limit did bite.** After the change in Cliff 3, `sum` built ahead of time took 0.62 s where
it had taken 0.53, 17% longer, with its loop unchanged. <!-- 17% computed from 0.62 / 0.53 --> The
small thunk the benchmark times had grown from 459 bytes of bytecode to 461. Past 460, V8 compiled it
alone and inlined the loop's procedure into it, where the loop ran at 1.24 ns a step against 1.07. With
`--max-inlined-bytecode-size` at 470 the build took 0.57 s, and at 500, 0.54. <!-- task 136;
sum-loop-2026-10-18 README -->

It bit `case-lambda` too. The plan we followed in December said `case-lambda` was slow because of how
it picks a clause. The
dispatch costs 0.8 ns a call. A two-clause `case-lambda` of constants took 22.4 ns a pair of calls
against 11.4 for fixed arity because its function is 1,732 bytes of bytecode, too big to inline. With
the limits raised it took 13.0. <!-- R207 -->

**The reproduction.** [TODO: reproduction. Two versions of a small timed thunk around a hot loop, one
at 459 bytes of bytecode and one at 461, with `--trace-turbo-inlining` showing where the loop lands.]

**V8 or general.** The number 460 is V8's. JavaScriptCore has limits of its own, and they caught us
from the other side (see "Off V8" below).

## Cliff 7: a throw that gets dearer

**The symptom.** A plan for `call/cc` used only to escape said: make it a `try`, and make the escape a
`throw`. No frames saved, nothing resumed. We wrote it by hand into `fibc` built ahead of time. It gave
the right answer in 3.76 s. The capture it replaced took 0.47. Eight times slower. <!-- R217 -->

**What was going on.** `fibc` escapes 21,890 times an iteration. A throw caught one frame up cost 840
ns for the first 200,000 throws and 4,280 ns after that, in every V8 tier including `--no-opt`, with
the heap steady and the stack 30 frames deep the whole time. The same program in plain JavaScript had
the same step, 325 ns to 790. A throw out of a flat loop cost about 200 ns, with no step. A `try` whose
throw never happens costs 4 ns. The capture we already had, every frame beneath it saving itself,
cost about 460 ns an escape. <!-- R217 --> We don't know what causes the step.

**The reproduction.** [TODO: reproduction. A recursion 30 frames deep that throws to its caller 400,000
times, printing the time of each block of 10,000, in plain JavaScript.]

**The fix.** Don't throw. The escape returns the same sentinel a capture returns, through the one
boolean every call site already tests, and the call site in the escape's region takes it. By hand,
`fibc` ran 14 times faster than the capture and `ctak` 18 times. Built, `fibc` 9.84 times and `ctak`
2.44 (the ceiling's cheat, above). <!-- R217, R219 -->

| `fibc` built ahead of time, by hand, `R7RS_COUNT=50` | time |
|---|---|
| capture, every frame saved | 0.47 s |
| escape by `throw` | 3.76 s |

<!-- R217 -->

There is a second throw cost, and it is in the debugger, not the compiler. With the DevTools
protocol's `Runtime` domain enabled, throwing anything but an `Error` from 200 frames deep costs 27.5
µs instead of 11.8. Our programs built ahead of time invoke a continuation by throwing a plain object,
so a page with DevTools open pays it. So did our benchmarks, for a while (below). <!-- task 151 -->

**V8 or general.** The step is V8's as far as we have measured, and we haven't looked for it on other
engines. Anyone using exceptions for frequent control transfer should time more than a few thousand of
them. [TODO: check V8's tracker for the step at about 200,000 throws.]

## Cliff 8: one type record per function, for every caller

**The symptom.** After the fix for Cliff 2, code compiled in the process was still slower than the
same program built ahead of time: `cpstak` 1.35 times, `puzzle` 1.13, `earley` 1.10. Profiled, the
code itself was the build's, character for character, apart from a fallback entry and dead code.
<!-- R185; compiler_plan_completed.md:160 -->

**What was going on.** The difference was in what that code calls: the runtime's helpers, the
primitives, the library procedures. In the process our compiler had called them first, on its own
data. V8 keeps one record per function of the types it has seen, for every caller, and inlines the
function using it. So the helper behind every `vector-ref` arrived in `puzzle` carrying the compiler's
types. Given its own private copy of the runtime, `puzzle` took 2.49 s for 600 iterations against 2.67,
and built ahead of time 2.47. In `nucleic`, the function V8 uses to add each pair of a sum of products
took 611 ms in the process and 3 ms built ahead, where V8 inlined it. <!-- R185 --> Cliff 2's first
guess had been type feedback polluted in the library procedures. It was polluted in what the compiled
code calls, which the compiler had called first.

**The fix.** `vector-ref` is now inline, so each site has a record of its own, and sums of more than
two operands are folded two at a time. <!-- R185, task 160 -->

| up front over built ahead of time | before | after |
|---|---|---|
| `cpstak` | 1.35 | 1.02 |
| `puzzle` | 1.13 | 1.06 |
| `earley` | 1.10 | 1.01 |

<!-- task 160, compiler_plan_completed.md:160 -->

`nucleic` got 1.21 to 1.28 times faster in every configuration. Inline `vector-ref` cost `triangl`
6 to 12%, which we can't explain, and `takl` is still 1.11 times slower up front with no shared function
to blame. <!-- task 160 --> Two months earlier we had tried inlining `vector-ref`'s checks and
reverted it as slower, but our integers were `BigInt`s then, and comparing them was the cost.
<!-- R72 -->

**The reproduction.** [TODO: reproduction. A small helper called a million times on arrays of one
element kind, then a hot loop calling it on another kind, timed against the same loop calling a fresh
copy of the helper.]

**V8 or general.** It is how V8 keeps feedback, and other engines keep feedback per function too. What
surprised us is the consequence for a system that runs its own compiler in the same process as user
code: the same generated code runs at different speeds depending on who called its helpers first.

## And one we can't explain

A change made `triangl` 10 to 12% slower in the process. Its hot procedure's machine code was the same
but for nine loads of closure-context slots, which now took two instructions instead of one: on ARM64 a
load reaches 255 bytes, about 29 variables into a context, and two new variables had pushed the cells
it reads past that. Declaring the cells first fixed `triangl`. <!-- R187, R188, task 169 --> But a
microbenchmark doing five such reads per call showed nothing (7.0 and 7.1 ns against 7.2 and 6.9), and
no other program moved. What makes those nine loads cost the loop a tenth of its time, we don't know.
<!-- R189 --> The practical lesson is to time whole programs after any change to a unit's layout.

## Off V8

We ran the suite on the SpiderMonkey and JavaScriptCore shells and in Chrome, Firefox and Safari. On
SpiderMonkey our compiled code took 1.5 to 2.6 times its V8 time, outside bignums and strings. "Of the speed our compiled code has
on V8, a part is V8's." <!-- results.md §5.5; compiler_plan_completed.md:139 --> The project's rule
since then is "Chrome and V8 decide; Firefox and Safari weigh in but cannot overrule": a change that
slows V8 doesn't land, one neutral on V8 that helps the others does, and no code is generated per
engine. <!-- method.md §13 -->

Two of the other engines' limits shaped code under that rule. JavaScriptCore will not inline into a
function over 10,000 bytes of bytecode, and won't compile one over 60,000 with its top tier at all.
Placing loops inline pushed `fft`'s `four1` to 22,437 bytes and cost it 25% there. Leaving the loops as
closures slowed V8 to 0.934 times, so that fix was out. Lifting them into helpers of their own gained
`fft` 1.228 times on JavaScriptCore and 1.012 on V8. <!-- R192 --> And the stack an engine gives you
varies more than you'd think: V8's main thread held 85,914 of our slots in Node, a Chrome Worker 43,758,
SpiderMonkey's shell 56,000. We now measure it as the runtime loads, with rings of functions that never
get optimized, because a recursion that does gets smaller frames partway down. <!-- R190, task 170 -->

## Measuring went wrong more often than the code did

| error | what it did | what caught it |
|---|---|---|
| our own eight microbenchmarks | 98.0% of their calls hit an inlined primitive, against 34.2% in real code; about 12x became 1.39x | the question "how do we know these are the right benchmarks?" |
| an unsound configuration | every early speedup was measured with an unsound guard; the sound one compiled nothing in 41 programs | the first run of the real suite |
| a copy of the repository | the repository ran `fibc` a fifth slower than an identical copy | an implausible result |
| different calibrated counts | "2.55x slower" was 4.96 against 4.95 ms | rerunning at equal counts |
| a profile with 66% overhead | pointed at an optimization that measured 7% slower | an A/B test |
| Puppeteer attached to the page | continuations 3.3x slower in Chrome than in Node | Chrome run with nothing attached |
| a heap column read as allocation | a program allocating 2,382 MB, then 414, showed its column rising 1.0 to 10.9 MB | counting with `--trace-gc` |
| a benchmark measuring its error path | every iteration raised and caught an error; a 4.03x gain on it was void | a profile |
| a baseline that wasn't the parent's | a change "neutral" against 24.2 ns, where its parent measured 15.1; calls 1.08-1.42x slower | the next stocktake, then bisection |

<!-- rows: R20; R28; R142; R166; R19; task 151; R206; R208; R212 -->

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
2.49 times, for the same reason). At equal counts, the two take the same time an iteration once warm:
4.96 and 4.95 ms. Each run also has a fixed part, 0.41 s under the tier (its compiling) and 0.22 s up
front. Calibration had run 28 iterations under the tier and 94 up front, so it divided that fixed part
by different numbers. <!-- R166 --> Compare configurations at equal counts, or by the cost of an
iteration past the first.

Puppeteer is the one most likely to bite you. Our first browser runs had continuations built ahead of
time 3.3 times slower in Chrome than in Node. Puppeteer enables the DevTools protocol's `Runtime` domain
on every page, and that alone made `ctak` 3.9 times slower, through the throw cost in Cliff 7. In a
Chrome with nothing attached, `ctak` and `fibc` took 0.76 and 0.90 of their Node time. Programs without
continuations timed the same either way. We now open Chrome's pages without attaching anything.
<!-- task 151 -->

The baseline error happened in a plan that was moving fast. A change to how compiled code reads a
global was recorded as neutral on its microbenchmark, "24.2 -> 23.9 ns". At its parent commit the same
benchmark measured 15.1. Nobody noticed until the next stocktake found calls and small-integer
programs slower when everything else had gained. Bisected over eleven commits in side-by-side copies,
it was that change: calls through globals 1.08 to 1.42 times slower. <!-- R212 --> Time a change
against its parent, not against a number someone wrote down.

Two more late errors were in instruments we had just built. A column we read as allocation was the heap's growth
since the last scavenge, so it rose when a program got faster and allocated less. <!-- R206 --> And one
of our own new benchmarks spent every iteration raising and catching an unbound-variable error, so its
checksum was its iteration count. <!-- R208 -->

The microbenchmarks error came from a question asked on the first evening. We had chosen every
optimization by measuring against eight programs we had written ourselves, so the programs and the
optimizations were fitted to each other. <!-- R20; method.md §5 --> The `ecraven/r7rs-benchmarks`
suite replaced them.

The unsound configuration was a guard that was written, documented and tested, and then the benchmarks
were pointed at an entry point that didn't use it. With the correct guard, 0 of 41 programs compiled
anything. <!-- R28 -->

## Lessons

**For people generating JavaScript.** These are what worked for us, on V8, on this code.

- Measure the ceiling first. Most of ours said no. Make sure the ceiling leaves out nothing the real
  version must keep.
- One closure per hot function. If the same compiled code is instantiated several times in one
  process, V8 stops specializing it to its context.
- Constructors, not object literals, for short-lived records made in bulk, or at least know that
  pretenuring is deciding per site.
- Slow paths out of loops. A call that never runs still costs a hot loop its unrolling and its
  untagged variables.
- No `Object.defineProperty` on a function's `name` after creating it. Check fast properties with
  `%HasFastProperties` rather than assuming them.
- Don't use `throw` for control flow you do often. In our compiled code a throw cost 840 ns, and 4.3
  µs after the first 200,000.
- A helper shared by unrelated callers carries the first caller's types. Inline the hot ones per site.
- Benchmark inside a process that has run other code, for longer than a microbenchmark runs. Five of
  the eight cliffs depended on what the process had done before. <!-- R120, R163, R164, R217, R185 -->
- Two copies, equal counts, checked answers, a parent commit for a baseline, allocation from
  `--trace-gc`, and nothing attached to the browser page.

**For engine people.** These are opinions.

- The closure-count rule is documented in a code review from 2017. A line about it in V8's guidance for
  code generators would have shortened our investigation. [TODO: check whether such guidance exists.]
- A never-taken call in a loop's branch costing unrolling and untagged variables surprised us. Whether
  a branch with no feedback could be treated as a deoptimization exit, we don't know enough to say.
- Allocation-site pretenuring that depends on what the process loaded earlier makes benchmarks
  disagree between a fresh process and a real one. A trace flag that reports which sites were
  pretenured, if one exists, would be worth documenting. [TODO: check `--trace-pretenuring` or
  similar.]
- A throw that gets five times dearer after 200,000 of them, in every tier, looks like something
  outside the compiled code. We'd like to know what. <!-- R217: 4,280 / 840 ns, computed -->

The repository is [github.com/mark-friedman/scheme-js-4](https://github.com/mark-friedman/scheme-js-4), and
the latest stocktake's report [stock-2026-12-07.md](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.md).
[TODO: link to the paper.]
