---
title: "What V8 Rewards: Ceilings, Cliffs and Negative Results from Compiling Scheme to JavaScript"
author: Mark Friedman
affiliation: "[TODO]"
abstract: |
  We report what decided the speed of a self-hosted compiler from R7RS Scheme to JavaScript, measured
  on V8 as shipped in Node v24.11.1 on one Apple M1 Pro. Before building each optimization we measured
  its ceiling: an unsound version that leaves out whatever the optimization would remove, so that no
  sound version can gain more. Of the 31 alternatives in the project's record, 29 were measured this
  way or built and timed. Most classic optimizations had low ceilings. Direct calls to known global
  procedures gained 1.00 times, direct calls to known local procedures 1.03 times in geometric mean
  over seven programs, and letting TurboFan inline our large procedures gained `nboyer` 1.5% while
  slowing `earley` 12%. Type and range inference was unnecessary: a cheaper 32-bit test gained 1.28
  times on `sum`, more than removing every test. The one closed-world assumption that paid was that a
  primitive had not been redefined, 1.16 times of a 1.31 times total. The large effects came from six
  behaviours of the engine, found only in its own traces: an on-stack-replacement loop slowed about
  seven times by a branch that never ran, function context specialization lost to a procedure made
  three times, allocation-site pretenuring of saved frames, dictionary-mode properties, slow paths
  inside loops, and an inlining limit that was not the cause of slow calls but did move one
  benchmark to 0.89 times its earlier speed. The other large source of error was measurement: an
  overfitted suite that turned 1.39 times into about 12, an unsound configuration behind every early figure, a copy of the repository that ran
  a program a fifth faster than the repository itself, and calibrated counts that made two
  configurations look 2.5 times apart when they were equal. We give each result with its mechanism and
  a checklist for others.
bibliography: ../references.bib
---

> **About this paper.** This paper reports measurements and negative results; its techniques are not
> new. Its purpose is to save compile-to-JavaScript implementers from building what will not pay.
> Poirier, Rohou and Serrano state the same purpose for their negative result, "to prevent other
> researchers from entering the same dead-end" [TODO: add Poirier, Rohou and Serrano, *The False Lead
> of Optimizing Inline Caches*, Programming 2025, to the bibliography]. The box follows Serrano and
> Findler [TODO: add Serrano and Findler, MPLR 2025, to the bibliography].

# 1. Introduction

Scheme-JS is an implementation of R7RS-small that runs in the browser and in Node. Its compiler
translates Scheme to JavaScript and is itself written in Scheme and compiled by itself. It sits as a
tier above an interpreter, compiles whole programs ahead of time, and keeps full multi-shot `call/cc`
while one live Scheme frame stays one JavaScript frame, so that the browser's debugger shows Scheme.
The design is described in [TODO: cite paper 1 or the system description]. The compiler was built in
about a month, from 2026-09-18 to 2026-10-18, and every design decision in that month was measured.
<!-- method.md header: 2026-09-18 to commit 4f6d37d, committed 2026-10-18 -->

This paper is about what those measurements said. Compiler textbooks rank direct calls to known
procedures, inlining and type inference among the first optimizations to build. On V8, each of these
had a ceiling between nothing and a few percent on the programs we measured, and we did not build
them. What decided the speed of the generated code was a handful of behaviours of the engine itself,
five of them worth between about 1.2 and 7 times on the code they touched, and all invisible in the
compiler's intermediate representation. The other thing that decided our conclusions was how often our own
measurements were wrong.

Every number in this paper is V8's, as shipped in Node v24.11.1, on one Apple M1 Pro with 10 cores
and 16 GB of memory, running macOS (Darwin 25.6.0). <!-- results.md §1.1 --> The V8 version is
[TODO: confirm the V8 version; `node -p process.versions.v8` on the measuring machine printed
13.6.233.10-node.28 on 2026-11-07, which is not recorded in the dossier]. We make no claim about
SpiderMonkey, JavaScriptCore or other versions of V8.

Our contributions are:

1. thirty-one alternatives with their measured ceilings or timings, and the decision each led to
   (§3). <!-- results.md §6, 31 rows -->
2. six engine behaviours that changed code generation, each with its symptom, the tool that found it,
   its mechanism and the size of its effect (§4).
3. a catalogue of measurement errors and what caught each one (§5, §5b).
4. the method as a checklist (§7c).

# 2. The system and the method

## 2.1 The system in one paragraph

The compiler uses the native JavaScript stack for calls. Each procedure has a resumable twin, a second
function that can rebuild the procedure's frame from a saved object when a captured continuation is
reinstated. A capture is signalled by returning a sentinel, and each compiled frame beneath it saves
itself as it returns, following Pettyjohn et al. [@pettyjohn2005continuations] and Marshall's
returned sentinel [@marshall2009unexceptional], which Loitsch had proposed
[@loitsch2007exceptional]. Tail calls are made directly while there is stack room and trampolined
after. Compiled code runs in three configurations: under a tier that compiles procedures of a running
program as they become hot, compiled up front as each definition is made, and built ahead of time as
a whole program. A program that begins with its own imports is a closed unit, in which an imported
primitive cannot be rebound; any other code is open. [TODO: point to paper 1 for the design.]
<!-- results.md §1.3; novelty.md "Not new" table; design.md -->

## 2.2 How each idea was tested

**Ceilings.** Before an optimization was designed, we built a switch into the compiler that left out
what the optimization would remove, without the analysis that would make leaving it out safe. The
switch is unsound, so its programs are checked for the right answer, and its gain bounds what a sound
version could gain. The project adopted the rule after its first ceiling, on the guard each inlined
primitive runs, which found a cost no analysis could recover (§3.2).
<!-- method.md §4; R61 -->

**Built ahead of time.** Most ceilings were measured on programs built ahead of time, which removes
the tier's compiling from the measurement. <!-- R153; task 138; task 139 -->

**Two copies.** Before and after are two copies of the repository, alike but for the change, run side
by side. We adopted this after a copy of the repository and the repository itself ran an unchanged
program at different speeds (§5). <!-- R142 -->

**Equal counts.** When a program's timed run has a large part that is not per iteration, two
configurations are compared at the same iteration count. We adopted this after the stocktake's
calibrated counts manufactured a 2.5 times difference (§5b). <!-- R166, R155 -->

## 2.3 The instruments

The **canonical suite** is 51 programs vendored from the `ecraven/r7rs-benchmarks` collection at a
pinned commit [@ecraven-r7rs-benchmarks], plus the compiler itself run as a 52nd program,
`sjscompiler`. Each program belongs to one of eight workload classes (call, fixnum, bignum, flonum,
list, vector, string, continuation), and class figures are geometric means over the programs both
columns ran, never blended into one number. Each program checks its own answer. Sizes are ours, not
upstream's, each with an expected result taken from Gambit. <!-- results.md §1.2 -->

The **stocktake** runs the suite under every configuration of ours and every other Scheme installed.
It times inside the program, one run per process under a 180-second budget, calibrates each column's
iteration count to a run of about one second, takes five samples when a run is under ten seconds,
three under sixty and one beyond, with the columns taking turns, and reports the median. A cell whose
largest sample exceeds its smallest by more than 1.15 times is marked, and every run is kept as a line
of JSON. <!-- results.md §1.5 --> Since the fourth stocktake, of 7 November 2026, each class ratio
carries a 95% interval from resampling each cell's own samples; it measures the noise between runs, not
the choice of programs or V8's variance from one process to the next. <!-- results.md §4 -->

`run_codegen.js` times one construct at a time: a loop around a call to one small procedure, minus the
same loop around a procedure returning 1, best of five runs of 200,000 calls compiled and a twentieth
as many interpreted, in 17 groups. <!-- results.md §1.6 --> `run_tier.js` runs whole programs once,
start to end, as a page runs them, over four sets: the canonical programs, the repository's Scheme
test files, the test programs of a pinned corpus of other people's R7RS code, and three synthetic
programs in a page's shapes. It takes the best of three runs, each in a fresh interpreter. This set,
not the suite, decides anything about what compiling costs. <!-- results.md §1.6 -->

## 2.4 The findings log

The project keeps an append-only log of what it believed that turned out to be false, with the
measurement that showed it. It holds 168 numbered entries. Every entry since the 109th states the
belief before the measurement. <!-- method.md §6: R1 to R167 at 4f6d37d; R168 added 2026-11-06 per
bibliography.md --> The results in this paper are entries in that log. Those from 2026-10-12 on are backed by
run records kept in the repository. <!-- method.md §5, §12 item 10 --> [TODO: artifact link.]

# 3. Ceilings that said "don't build it"

Table 1 lists the ceilings that decided against an optimization, and the one that decided for it.
Every row names the programs it was measured on, and a ceiling should not be read beyond them.

| idea | what the ceiling left out | programs | measured | decision |
|---|---|---|---|---|
| direct calls to known globals, closed world | the callee's cell read and its procedure and raw-entry tests | 15 canonical programs, built ahead of time | 1.00x; 1.03x with the arity test also removed (`fib` 1.11x, `tak` 1.09x) | not built |
| direct calls to known procedures, open world | the raw-call lookup and a temporary | canonical suite | 1.00x on every class whose answers stayed right | not built |
| direct calls to known local procedures | the procedure test and the branch for a callee with no raw entry | 7 programs, built ahead of time | 1.01-1.06x, geometric mean 1.03x; `earley` 1.04x | not built |
| a closure as one function | the function facing JavaScript over each nested procedure | 16 list programs, built ahead of time | 1.08x; `graphs` 1.37x, `lattice` 1.31x, `deriv` 1.19x, `peval` 1.13x; `nboyer`, `earley`, `primes` level | a sound version planned |
| TurboFan allowed to inline our procedures | its 460-byte bytecode limit, raised to 4,000 | `nboyer`, `deriv`, `earley`, built ahead of time | `nboyer` 1.5% faster, `deriv` 3% and `earley` 12% slower | not pursued |
| an inliner of our own | what V8 cannot prove: stack room, capture checks | 15 programs | about 2% each | demoted to code size |
| no stack-room check; no capture check after calls | each check | 15 programs | 1.02x each | demoted to code size |
| type and range inference for small integers | every type and range test in `sum` | `sum` | 1.09x, where a 32-bit test first gained 1.28x | not built; the test built |
| lazy basic block versioning | (not measured) | | V8 already specializes typable tests | not recommended |
| dropping the reader's source span from every pair | one field per pair | canonical list programs | `earley` 15.2 and 15.5 against 16.3 and 16.2 ms; `sboyer` 212.5 and 213.3 against 205.0 and 206.4; nine level | not done |
| lexical addressing in the interpreter | all variable lookup | Stage 0 programs | lookup about 15% of run time, so at most about 1.17x | not done |
| hash tables for the compiler's environments | list search | the compiler's lowering pass | the lists average 1.85 entries (`assq`) and 6.8 (`memq`) | not done |
| a vector access's checks inline | the call to the primitive | vector programs | 26 ns an access against the primitive's 17-21 | reverted |
| a guarded direct self-call | the global read on recursion | `fib(30)`, `tak(22)` | 82.7 against 76.7 ms; 21.3 against 20.5 | removed |
| **primitive guards, closed world** | the test that an inlined primitive's global is still the primitive | 15 programs | **1.16x**, `array1` 1.78x, `nqueens` 1.60x; all five closed-world switches 1.31x | **built** |

<!-- rows, in order: R153; R68; task 138; task 139; R154; R153, R154; R153; R162; assessment
2026-10-18 §C, considered_and_rejected.md §2.4; task 53; R4; task 17; R72; R19; R153, task 126 -->

## 3.1 What the closed world bought

The closed world was planned on the belief that knowing every callee would pay on the call path. It
paid only on guards. <!-- R153 --> Each switch was measured alone in fifteen canonical programs built
ahead of time. A known callee called directly gained 1.00 times. With its argument count untested as
well it gained 1.03 times, and 1.11 and 1.09 times on `fib` and `tak`, which are nothing but calls.
Leaving out the stack-room check gained 1.02 times, and so did leaving out the check for a suspension
after each call. The guard on inlined primitives gained 1.16 times alone. All five switches together gained 1.31 times, and 1.45
times with inlined arithmetic unchecked as well. After every switch Chez Scheme was still 2 times
faster on `fib`, 3.3 times on `earley`, 4.2 times on `nboyer` and 9 times on `deriv`. <!-- R153 -->

Built soundly, dropping the guards for what a closed unit imports gained 1.21 times over the same
fifteen programs, `array1` 1.96 times and `nqueens` 1.63 times. <!-- task 126 --> The libraries'
prebuilt tables went from 5,417 guards to none. <!-- task 126 -->

A later profile of `deriv`, `nboyer`, `earley` and `fib`, built ahead of time, found 60 to 80% of
their time in their own compiled code and 4 to 11% in garbage collection. The project's assessment
described the distance from Chez as "spread over every call's protocol ... and every allocation, none
of it alone worth much, which is what a local maximum looks like". <!-- results.md §4.6;
compiler_assessment_2026-10-18.md:45-50 --> The ceilings agree with that description: no single
removal on the call path was worth more than a few percent.

## 3.2 Research questions for the main ceilings

Following Poirier, Rohou and Serrano [TODO: bibliography], for each ceiling worth a paragraph we ask
two questions. **RQa:** did the mechanism do what it should? **RQb:** did it pay?

**Direct calls.** RQa: yes, by construction. The ceilings called the raw entry of each known callee
with no test that it was a procedure and no branch for one without a raw entry. <!-- task 138 --> In
the open world the ceiling broke `call` and `fixnum` outright where interpreted callees handed doubles
back into compiled arithmetic, which shows that the calls were in fact direct. <!-- R68 --> RQb: no.
Three measurements, in three settings, gave 1.00, 1.03 and 1.00 to 1.03 times. <!-- R68, task 138,
R153 --> Why not: once global reads went through cells, what a direct call removed was the callee's
cell read, the lookup of its raw entry and tests whose outcomes never changed. Our explanation, which
we did not confirm with a trace, is that V8's inline caches at each call site had already made these
nearly free. [TODO: confirm with `--trace-ic` or the disassembly before stating it as the reason.] An earlier finding supports the
pattern: a guarded direct self-call for `fib` was 7% slower, because the global accessor it bypassed
was "already a single hash lookup that V8 inlines". <!-- R19 -->

**V8's inlining.** RQa: yes. `--trace-turbo-inlining` showed TurboFan refusing `rewrite`,
`rewrite-args`, `one-way-unify1` and `apply-subst` in `nboyer` as over its 460-byte bytecode limit.
With the limit raised to 4,000 bytes it inlined them, `rewrite` into `rewrite-args` and `apply-subst`
into `apply-subst-lst` among them. <!-- R154 --> RQb: no. `nboyer` ran 1.5% faster, `deriv` 3% and
`earley` 12% slower. <!-- R154 --> Why not: an inliner of ours could add to V8's only what V8 cannot
prove, and what that leaves, the stack-room and capture checks, measured 1.02 times each. <!-- R153,
R154 --> We did not separate why the larger inlined code slowed `earley`. [TODO: a trace would say.]

**Type and range inference.** RQa: the ceiling removed every type and range test from `sum`'s
arithmetic. RQb: it gained 1.09 times. A test first that both operands are 32-bit integers,
`(x | 0) === x`, gained 1.28 times, more than removing every test. <!-- R162 --> Why: the general
test's calls on the result kept V8 holding the values as doubles. The 32-bit test lets it hold them as
32-bit integers and check only for overflow, as it does plain JavaScript's arithmetic. <!-- R162 -->
The test was built. Under the tier the fixnum class gained 1.10 times and built ahead of time 1.11
times, with floats level. <!-- task 124 --> This is also why we did not build lazy basic block
versioning [@chevalierboisvert2015simple; @chevalierboisvert2016interprocedural;
@saleil2015type; @melancon2024static], which the project's second assessment raised as the standard
answer to type tests: V8 already specializes our tests once they are in a form it can type. That
judgement rests on the `sum` measurement, not on a measurement of versioning. <!-- assessment
2026-10-18 §C -->

**A closure as one function.** This is the ceiling that half paid. RQa: the prototype made each
nested procedure as its fast form alone, marked callable directly, with no function facing JavaScript
over it. RQb: the list class gained 1.08 times over sixteen programs, with `graphs` at 1.37 times and
`lattice` at 1.31; `nboyer`, `earley` and `primes` were level. Not making each closure's resumable
form gained 3 to 7% more on four of them. <!-- task 139 --> A sound version is planned. It is less a
compiler optimization than a change to the value representation: every place a value crosses into
JavaScript must accept a procedure that is its own raw entry. <!-- task 142 -->

**Primitive guards.** RQa and RQb both yes, in both worlds. In the open world, the ceiling the project
later took as its model found that the guard cost the call class 1.96 times and fixnum 1.93 times. No
analysis over the IR could recover that, since a binding can change at any call. A runtime
representation did: one cell per primitive name records whether the name was ever rebound, so the
guard became `W.intact || G() === P`, one load in the common case. <!-- R61 --> The closed world
removed even that load, for 1.16 times (§3.1).

## 3.3 A ceiling is not a forecast

A ceiling bounds a gain. It does not predict the cost of the sound version. The project measured a
ceiling for writing its evaluator in Scheme at 1.27 to 1.31 times the JavaScript evaluator's time.
The first working version ran 2.0 to 2.5 times slower, then 7 to 8 times once the first cause was
mended, for reasons the ceiling's smaller loop never met. One was a V8 limit: the evaluator's loop,
with every move written out inline, grew past the size at which V8 optimizes a function, about 60 KB
of bytecode, and run by the middle tier it was four times slower. Rewritten to stay under the limit,
it reached 1.27 to 1.51 times on the ceiling's kernels. <!-- R148 -->

# 4. Engine behaviours that decided code generation

Table 2 lists six behaviours of V8 that changed what the compiler emits, or would have. None is
visible in the compiler's IR. Each was found with the engine's own instruments.

| behaviour | symptom | effect of the remedy | status |
|---|---|---|---|
| an on-stack-replacement loop and a branch that never runs | `sumfp`'s raw-double loop at 6.5 ns an iteration, slower than the boxed loop it replaced; 0.93 ns with no call in any branch | `sumfp` 0.94 ms from 6.5 | fixed |
| function context specialization only with one closure | `sjscompiler` an iteration past the 40th: 33.2 ms in-process, 27.9 built | 30.2 ms with a module instance of its own | diagnosed; remedy open |
| allocation-site pretenuring | built `ctak` 1.38 s in a process that had loaded the system, 0.98 alone | under the tier `ctak` 1.63x, `fibc` 1.29x, `puzzle` 1.17x | fixed |
| dictionary-mode properties | `earley` 16% slower bundled than unbundled; `fib(30)` under the tier 34 to 50 ms | `nboyer` 1.56 to 0.81 s, `browse` 1.69 to 0.96 through the bundle; `fib(30)` 34 ms again | fixed |
| slow-path calls inside a loop | `sum`'s loop 1.05 ns a step against plain JavaScript's 0.57 | 0.51 ns with the slow paths out of the loop, written by hand | diagnosed; remedy planned |
| TurboFan's 460-byte inlining limit | the obvious explanation for slow calls | raising it changed `nboyer` 1.5%; but crossing it moved `sum` 0.89x | not the cause |

<!-- rows: R120; R163, task 137; R164, task 135; R141, R110; R165, task 136, task 141; R154, task 136 -->

## 4.1 An on-stack-replacement loop and a branch that never runs

**Symptom.** When small exact integers became plain JavaScript numbers, the compiler began emitting
some float loops on raw doubles. Each iteration began with a test that the operators were still
intact, whose branch boxed the loop's variables and left. Each way out of the loop boxed its value
where it returned. Neither branch ran while the loop did. Yet `sumfp`'s loop took 6.5 ns an iteration,
slower than the same loop on boxed values before the change, where the same loop with no call in any
branch took 0.93 ns. <!-- R120 -->

**Mechanism.** V8 compiles such a loop on the stack, as it runs. Once it has inlined the boxing, which
it has in any program that made boxes before, a box or any call with the loop's variables in a branch
inside the loop kept those variables from being held as raw doubles. Testing the guard as a Scheme
value (`!== false`) rather than as a JavaScript boolean had a similar effect, 2.2 ns against 0.93. The
same function optimized from its start, not on the stack, ran at 1.3 ns. <!-- R120 --> The ratio
6.5 to 0.93 is about 7 times. <!-- computed from R120 -->

**Diagnosis.** The loop was fast alone in a fresh process and slow inside a program that had run other
code first. [TODO: record which trace confirmed the
on-stack replacement and the inlined boxing; the finding does not name the flag.]

**Remedy.** Nothing inside a loop on raw doubles boxes or calls. A way out breaks out of the loop and
its value is boxed after. A failed guard breaks to a block whose end boxes the variables, and the guard
is a JavaScript test. `sumfp` went to 0.94 ms from 6.5, against 4.3 before raw doubles. <!-- R120 -->

**Generality.** Any compiler that emits a guarded fast loop with a deoptimizing exit inside the loop
body may meet this. Our guess is that the trigger is the combination of on-stack replacement and an
inlined allocation in the exit; we did not test other engines. [TODO: reproduction. A JavaScript file
of about 20 lines with a float accumulation loop whose never-taken branch calls a boxing function,
run once after warming that function elsewhere and once in a fresh process, should show the slow and
fast cases, and the same loop with the exit moved after a `break` should show the fix.]

## 4.2 Function context specialization only with one closure

**Symptom.** Compiled up front, a program's calls into the standard libraries ran slower than the same
program built ahead of time: `sjscompiler` took 2.6 s against 1.95. <!-- R163 --> The first
hypothesis was that the system's own expander and compiler had called the same library procedures
first, on their own data, and left V8's type feedback for them polymorphic.

**Diagnosis.** With that feedback deoptimized and cleared for the 111 procedures the program imported,
just before the timed run, an iteration past the 40th took 32.9 ms against 33.2, and built ahead of
time 27.9. The procedures' code was the same in both, and their inline caches were monomorphic in
both. <!-- R163 --> What differed was the number of closures. In-process, each library procedure is
made three times from one prebuilt table: in the seed's library registry, in the compiler's private
one and in the program's. V8 specializes optimized code to a function's closure context only when the
function has one closure [@v8-cl-2680313002]. A build given two unused extra closures of each
procedure took 32.6 ms an iteration rather than 28.7. <!-- R163 -->

**Effect.** The difference between in-process and built, 33.2 against 27.9 ms, is about 1.19 times.
<!-- computed from R163 --> Given a module instance of its own, the program took 30.2 ms up front and
30.3 under the tier. <!-- R163 --> With its own copy, under the tier the list class gained 1.05 times,
`run_tier.js`'s corpus programs 20% and its test files 12%. <!-- task 137 -->

**Remedy.** Open. Each copy costs 65 ms of a command-line program's start-up, and sharing one library
instance across registries proved not to be a contained change. The choice is the author's.
<!-- task 137 -->

**Generality.** This one is documented, in the V8 change that introduced it [@v8-cl-2680313002]. It
can matter to any system that instantiates the same compiled module several times in one process,
for example once per sandbox or per registry. [TODO: reproduction. A function returned by a factory
called once, against the same factory called three times with only one closure used, timed on a hot
loop that reads a captured variable.]

## 4.3 Allocation-site pretenuring of saved frames

**Symptom.** The continuation programs `ctak` and `fibc` took 1.4 to 1.5 times their built time when
run in-process. The belief was that the interpreter beneath compiled code finished moving their
frames more slowly than a build's own driver did. Both drivers were the same code, and the built
`ctak` itself, run in a process that had loaded the system first, took 1.38 s against 0.98 alone.
<!-- R164 -->

**Mechanism.** V8 keeps statistics by allocation site, the place each object literal is made, and
allocates in the old generation everything made at a site where nearly everything has survived a
scavenge. With the system loaded, scavenges came while more saved frames were still held, and V8
pretenured the sites that save frames: the runtime's record of each frame, the list a driver keeps of
them and the locals each compiled frame saves. Every capture's frames then went where only a full
collection frees them. <!-- R164 -->

**Diagnosis.** With pretenuring switched off (`--no-allocation-site-pretenuring`), `ctak` compiled up
front took 0.705 s against 1.0. <!-- R164 -->

**Remedy.** No frame the save-and-resume protocol makes is an object literal. The runtime's records are
classes, and each compiled unit declares a constructor function for each set of locals its frames
save. A resume no longer copies the frame, since the resumable form never assigns it. Under the tier
`ctak` gained 1.63 times, `fibc` 1.29, `puzzle` 1.17 and the continuation class 1.28; compiled up front
the class gained 1.25 times, and built ahead of time `ctak` 1.14 times. In-process the three programs
now take 1.05 to 1.13 times their built time, from 1.26 to 1.49. The cost was 3.6% more generated code
and 2.9% more time compiling the canonical set. <!-- R164, task 135 --> Classes for the per-unit frame
shapes were rejected for start-up: 7 ms against 2 ms for constructor functions.
<!-- considered_and_rejected.md §10 -->

**Generality.** Any compiler that materializes heap frames, closures' environments or other
short-lived records with object literals at a few sites may meet this. Our guess is that the
decision is per site and depends on the process's history, so a benchmark in a fresh process will not
show it. [TODO: reproduction. One object-literal site that allocates frames, measured after and
without a warm-up that makes the same site produce long-lived objects, with and without
`--no-allocation-site-pretenuring`, and the same with a constructor.]

## 4.4 Dictionary-mode properties

Two separate causes put objects the generated code reads on every call into V8's dictionary mode,
where each property read is a hash lookup.

**A frozen namespace with a null prototype.** Generated code reads the runtime as properties of an
object it is given. In Node from source modules, that object was a module namespace, which V8 reads
quickly. Bundled by rollup, a namespace used as a value becomes `Object.freeze({__proto__: null,
...})`, which V8 kept in dictionary mode. It was found when a program built ahead of time and bundled
ran `earley` 16% slower than the same code unbundled, with the same garbage collection. Giving
generated code a copy made by spreading took `nboyer` from 1.56 to 0.81 s a run, `browse` from 1.69
to 0.96, `deriv` from 0.29 to 0.21 and `earley` from 1.13 to 0.92, through the page bundle in Node;
`tak`, `fib`, `puzzle` and `fft`, whose hot code reads little of the runtime, were level. <!-- R141 -->
Measured again from two copies of equal standing, the result held: `nboyer` 1.62 to 0.84 s, `browse`
1.75 to 0.99. <!-- R142 -->

**A function's `name` set after creation.** The interpreter named each closure with
`Object.defineProperty(closure, 'name', ...)`, which reconfigures a function's own property. When a
compiled closure was made to keep the interpreter's closure object as its identity, compiled code
read its callee's raw entry from that object, and `fib(30)` under the tier went from 34 to 50 ms,
because every read of a closure's properties was a hash lookup. Naming each function by the key it is
made under restored 34 ms, and also took `fib(27)` interpreted from 455 to 402 ms and the making of 300,000
closures from 397 to 283 ms. <!-- R110 -->

**Diagnosis.** V8's `%HasFastProperties`, under `--allow-natives-syntax`. The project now checks with
it that the bundled runtime copy keeps fast properties. <!-- R110, R141 -->

**Generality.** The first cause is a property of the bundler's output meeting V8, and can affect any
generated code that reads a bundled namespace object in a hot path. Whether the cost of
`Object.defineProperty` on `name` is described in V8's documentation we have not checked. [TODO:
reproduction. A hot loop reading three properties from a module namespace, from
`Object.freeze({__proto__: null, ...})` and from a spread copy; and a call loop on functions named by
`Object.defineProperty` against functions named by their binding.]

## 4.5 Slow-path calls inside a loop

**Symptom.** After the 32-bit test (§3.2), the loop of `sum`, taken out of the runtime and run alone,
was within 5% of plain JavaScript's time. Inside the runtime it was slower. <!-- R165 -->

**Diagnosis.** The machine code V8 made for the loop was the same in both. Taken out, the loop ran
inlined into the caller that timed it, which passed it the constant 10,000, and from that V8 inferred
the range of the counter and dropped the tests and the slow paths they guard. Compiled alone with its
argument unknown, as the runtime calls it, it takes 1.05 ns a step against plain JavaScript's 0.57.
<!-- R165 --> Under `--prof`, 91% of the ticks were in the loop's own optimized code, which kept the
counter tagged, untagging and retagging it each step. <!-- sum-loop-2026-10-18 README -->

**Mechanism.** Every inline arithmetic expansion's slow path is a call, never made. TurboFan keeps a
loop with a call in it, in a branch never taken or on the way out, as it is: its variables tagged and
rechecked at each step, the loop not unrolled. No way of reaching the slow path that we tried, through
a constant, a property, a variable or an array, let V8 drop the branch. With a failed test leaving the
loop by a return that calls nothing, the same tests cost nothing: 0.51 ns a step. <!-- R165 --> With
no call in it, V8 holds the counter and the sum as 32-bit integers and unrolls the loop four times.
<!-- sum-loop-2026-10-18 README -->

**Remedy.** Planned: a second form of such a loop, whose body leaves for one iteration of the general
form when a test fails, and then comes back. It is sound only where nothing the body does before a test
is seen outside it. The first step is to count how many loops in the suite and the corpus have the
shape. <!-- task 141 -->

**Generality.** Every compiler that inlines a fast path with an out-of-line slow path will put calls in
loops. Our guess is that this is the most general of the six. [TODO: reproduction. The scripts in
`benchmarks/results/sum-loop-2026-10-18/` (`opaque.mjs`, `variants.mjs`, `slowpath.mjs`) are a
starting point: reduce them to one 20-line file timing `for (i = n; i >= 0; i--) s += i` against the
same loop with a never-taken call, called from an unoptimized caller so that `n` is unknown.]

## 4.6 The inlining limit that was not the cause

TurboFan's refusal to inline nearly every procedure our programs spend their time in, as over its
460-byte bytecode limit, looked like the reason our calls were slower than native compilers'. It was
not (§3.2). <!-- R154 --> The limit did matter in a different way. After the frame constructors of
§4.3, `sum` built ahead of time took 0.62 s where it had taken 0.53, with its loop unchanged. The thunk
the benchmark times had grown from 459 bytes of bytecode to 461, past 460, so V8 compiled it alone
and inlined the loop's procedure into it, where the loop ran at 1.24 ns a step against 1.07. With the
limit raised (`--max-inlined-bytecode-size`), the build took 0.57 s at 470 and 0.54 at 500, as the
build before did. <!-- task 136; sum-loop-2026-10-18 README --> The limit is a threshold that
moved `sum` to 0.89 times its earlier speed, not a cost of the change that crossed it.
<!-- task 135: `sum` 0.89x --> In our view it is a reason to read any regression of a few percent on
a small program with suspicion. [TODO: reproduction. Two versions of a small timed thunk around a hot loop, at
459 and 461 bytes of bytecode, with `--trace-turbo-inlining` showing where the loop is compiled.]

## 4.7 What the six have in common

None is visible in the compiler's IR, and none would have been found by improving it. Each needed the
engine's own instruments: `--trace-turbo-inlining`, `--prof`, `--no-allocation-site-pretenuring`,
`--max-inlined-bytecode-size`, `%HasFastProperties`, and clearing type feedback. Three depended on what
else the process had loaded (§4.1, §4.2, §4.3), so a benchmark run alone in a fresh process would
have missed them. The V8 posts we cite describe its tiers [@v8-2017-ignition-turbofan;
@swirski2021sparkplug; @verwaest2023maglev; @mercadier2025sea], not these cliffs. Apart from the closure-count rule
[@v8-cl-2680313002], we have not yet searched V8's source and documentation for prior descriptions.
[TODO: check the V8 blog, source and bug tracker for each of §4.1, §4.3, §4.4 and §4.5 before
claiming any is undocumented.]

# 5. Measurement errors, and what caught them

The engine's behaviours changed the code. Errors in measuring changed our conclusions, more often.
Table 3 lists the ones that would have misled a paper.

| error | what it did | caught by |
|---|---|---|
| overfitted microbenchmarks | 98.0% of calls on inlined primitives against 34.2% in the repository's own Scheme; about 12x became 1.39x | a question: how do we know these are the right benchmarks? |
| an unsound configuration | every early tier figure taken with an unsound guard; the sound one compiled something in 0 of 41 programs | the canonical suite's first run |
| a copy of the repository | the repository ran `fibc` at 18.9 to 19.8 ms, an identical copy at 15.4 to 16.0 | an implausible result |
| different calibrated counts | the tier "2.55-2.64x slower than up front" on `compiler` was 4.96 against 4.95 ms at equal counts | equal-count reruns |
| a profile with 66% overhead | suggested an optimization that measured 7% slower | an A/B measurement |
| a loop timed alone | V8 inlined it with a constant and dropped its tests | reading the machine code |
| kernels deciding policy | the tier's compiling policy pointed the wrong way on kernels | the corpus and page sets |
| instruments claiming more than they checked | "982 of 982", "40/40 complete", "994 of 994" | tests that needed the thing |
| machine state | load, swap, a build running beside a measurement, a laptop asleep | load recorded per run, `pmset` logs, re-measuring |

<!-- rows: R20; R28; R142; R166, R155; R19; R165; task 80, compiler_plan.md:41; ai_assisted_process.md
§6 (R85, R102, R122); method.md §12, results.md §7 -->

**Overfitted microbenchmarks.** Before the canonical suite, the project measured itself on eight
programs it had written. They exercised 16 distinct callables against 136 in the repository's own
Scheme test files, and 98.0% of their calls landed on a primitive the compiler inlined, against 34.2%.
The tier's speedup of about 12 times on them was 1.39 times per file, geometric mean, on the test
files. "Every optimization since Stage 0 was chosen by measuring against eight microbenchmarks that I
wrote in Stage 0, so the suite and the optimizations were fitted to each other." <!-- R20 --> The
first attempt at a transfer measurement was itself wrong twice: one version reported the tier 8% slower
than the interpreter, and the next reported a figure 95% of which came from one file. <!-- R21 -->

**An unsound configuration.** The soundness guard for continuations was "written, documented at
length ... and tested", and then the benchmarks were pointed at an entry point that did not use it.
With the sound guard, 0 of 41 programs compiled anything; with the unsound one, 41 of 41. Every tier
figure the project had quoted until then was of the unsound configuration. <!-- R28 --> The figures
were not wrong answers, since none of the programs that compiled captured a continuation, but they
were of a configuration that could not ship.

**A copy of the repository.** A before-and-after measurement ran "before" from a copy of the
repository in a scratch directory and "after" from the repository. `fibc`, which none of the changed
procedures reached, came out about a fifth slower after, consistently over six interleaved runs. The
repository's `src/` copied into the scratch directory, identical file for file, then ran it in 15.4 to
16.0 ms while the repository ran it in 18.9 to 19.8. Copies at a short path and at a path eighty
characters long ran alike, so the path's length was not the cause. We did not find the cause.
<!-- R142 --> The rule since is two copies of equal standing, alike but for the change.

**Different calibrated counts.** See §5b.

**A profile with 66% overhead.** A profile taken over 9 ms of wall time, where the sampling profiler's
own overhead was 66% of the samples, attributed 9.3% to the global accessor and suggested a direct
self-call for `fib`. Built and measured, it was 7% slower. The rule since: "profile to find candidates,
A/B to decide". <!-- R19 -->

**A loop timed alone.** §4.5's first measurement of `sum`'s loop, taken out of the runtime, was V8's
range inference on a constant argument, not the loop. A loop timed alone has to be kept from being
inlined with constants. <!-- R165 -->

**Kernels deciding policy.** The canonical programs are kernels, "a handful of procedures and one hot
loop each", and on the tier's compiling policy "they pointed the wrong way". <!-- compiler_plan.md:41,
task 80 --> The canonical runner compiles before the clock, so it cannot see that compiling was most
of a short program's run: `scheme` spent 355 of its 380 ms in the tier's hooks. <!-- R94 --> The policy
was decided on all four of `run_tier.js`'s sets. Making library procedures wait ten calls after their
library loads made the corpus's programs 28% faster, though 20 of 22 still ran slower with the tier
than without. <!-- task 80 -->

**Instruments claiming more than they checked.** At least two dozen of the findings record an
instrument or test that said more than it checked. Among them, a count of "982 of 982" included three
failures as passes, and "994 of 994" was a rewritten subset. <!-- method.md §5; R85, R122 --> One
finding's summary is the shortest statement of the problem: "A benchmark that produces a number is not
a benchmark that produced the right number". <!-- R24 -->

**Machine state.** Every figure is from one laptop in daily use. The first stocktake ran at a load of
1.5 to 3.5 for most of its run with 5 to 7 GB of swap; programs measured through spikes were measured
again and agreed to within 1 to 8%. In the third, the first pass of `compiler` ran beside Gambit's GCC
build of the same program and every column was 7 to 45% slower, which makes the earlier stocktakes'
`compiler` figures suspect. <!-- results.md §7 --> Between two stocktakes every other Scheme ran 1 to
3% faster on a quieter machine, so about 2% of each figure is the machine. <!-- results.md §3.2 --> The
fourth ran at a load of 1.6 at the median run, and every other Scheme's figures were within 1% of the
third's. <!-- results.md §3.2, §4.4 --> A
multi-hour run was lost when the laptop slept. <!-- method.md §12 item 9 -->

# 5b. First runs and warmed runs, kept apart

Barrett et al. keep process executions separate from in-process iterations [TODO: add Barrett et al.,
*Virtual Machine Warmup Blows Hot and Cold*, OOPSLA 2017, to the bibliography]. We learned to do the
same.

**What a first run is.** Under the tier, a program's compiling is part of its run. Run once, as a page
runs it, a program of `run_tier.js`'s sets spends 41 to 64% of its time in the tier's hooks, and
generating the resumable forms is 49 to 57% of that, against 16 to 23% for the code that runs. With
none generated (unsound), the programs that neither capture nor recurse past the stack compile 1.6 to
2.0 times faster and run 1.11 to 1.44 times faster in all. <!-- R167 --> The evaluator is 2 to 16% of
a first run. <!-- task 140 --> Under the tier, the compiler's own speed is part of a short program's
run time.

**What the stocktake measures.** Calibrated, warmed medians: each column's count is raised until a run
takes about a second, and the cell is the median of its samples. <!-- results.md §1.5 --> Calibration
divides any fixed cost per run, such as the tier's compiling or V8 warming a large program, by a
different count in each column.

**What happens when they are confused.** Two stocktakes found the `compiler` program 2.55 to 2.64
times slower an iteration under the tier than compiled up front, and a third 2.49 times. At equal counts, the two take the same
time an iteration once warm, 4.96 and 4.95 ms. What differs is a fixed part of each run, 0.41 s under
the tier and 0.22 up front. The stocktake calibrated 28 iterations under the tier and 94 up front, and
divided that fixed part by each. At 28 iterations each, the tier takes 1.52 times as long; at 200,
1.16. <!-- R166 --> The same error made `sjscompiler` look 1.12 times slower built ahead of time than
compiled up front, 73.3 ms against 65.2, when at equal counts it is faster at every count, 1.15 times
past the first iteration (35.7 against 40.9 ms). Its first iteration takes 217 ms in both
configurations. The same first iteration had put the compiler at 4.9 times Chez's time where an
iteration past the first is 3.1. <!-- R155 -->

**The rule.** Report first runs and warmed iterations separately, and compare two configurations at
equal counts, or by the cost of an iteration past the first.

# 6. Discussion

**What generalizes.** Four of the six behaviours concern code shapes any compile-to-JavaScript
compiler produces: guarded loops with exits (§4.1), records allocated by object literals (§4.3),
objects read on every call (§4.4) and fast paths with out-of-line slow paths (§4.5). The fifth (§4.2)
concerns any system that instantiates compiled code more than once per process. The ceilings are more
specific. They say that on V8, for this compiler's calling protocol, the call path was not where the
time was. A compiler whose calls cost more to begin with may find more to remove; that is a guess, not a
measurement.

**What is specific to Scheme.** The continuation machinery (resumable twins, saved frames, the check
after each call) and the numeric tower (the guards and tests on arithmetic) produced several of the
shapes above. The pretenuring of §4.3 arose because saved frames were still held when scavenges came
<!-- R164 -->, and a language without first-class continuations would not make those frames.

**Engine-specificity.** Every number is V8's, in one version. This is the main threat to every claim
here. SpiderMonkey and JavaScriptCore have different tiers, inlining heuristics and allocation
policies, and may reward different code. [TODO: run each reproduction on SpiderMonkey and
JavaScriptCore before submission, or state that we did not.]

**The method's cost.** A stocktake takes "five hours or so" on a quiet machine, and the first needed
three rounds of re-measuring. Raw run records were not kept between 2026-09-19 and 2026-10-12; the
figures of those weeks survive only as numbers quoted in documents. <!-- method.md §12 items 9, 10 -->

# 7. Related work

**Benchmarking methodology on VMs.** Barrett et al. [TODO: bibliography] separated process executions from
in-process iterations and reported both, with threats to validity and suggestions for the community,
which our §7b and §7c borrow. Our §5b is a small instance of their concern. Our suite is the `ecraven/r7rs-benchmarks`
collection [@ecraven-r7rs-benchmarks], descended from Larceny's benchmarks [@larceny] and Gabriel's
[@gabriel1985performance].

**V8's descriptions of itself.** The V8 team has described its tiers: Ignition and TurboFan
[@v8-2017-ignition-turbofan], Sparkplug [@swirski2021sparkplug], Maglev [@verwaest2023maglev] and the
move away from the sea of nodes [@mercadier2025sea]. The closure-count rule behind §4.2 is in a V8 code
review [@v8-cl-2680313002].

**Type tests.** Lazy basic block versioning [@chevalierboisvert2015simple;
@chevalierboisvert2016interprocedural], its Scheme form [@saleil2015type] and its static form
[@melancon2024static] are the standard answer to dynamic type tests. On V8 we did not need them,
because the engine already specialized our tests once they were in a form it could type (§3.2).

**Compile-to-JavaScript systems.** Thivierge and Feeley compared approaches to tail calls and
continuations on V8 [@thivierge2012efficient], Stopify measured the cost of making JavaScript
resumable [@baxter2018stopify], and js_of_ocaml described a direct-style compiler from OCaml bytecode
[@vouillon2014jsoo]. Serrano and Findler compared WebAssembly backends for managed languages, Scheme
among them [TODO: bibliography]. Poirier, Rohou and Serrano reported a negative result on optimizing
inline caches, and our research questions are theirs [TODO: bibliography]. [TODO: check whether any
of these report engine behaviours like those of §4.]

# 7b. Threats to validity

- One engine, one version. V8 in Node v24.11.1. Chrome against Node already differed by 1.4 to 3.2
  times on some programs. <!-- results.md §7 -->
- One machine, loaded at times. One Apple M1 Pro laptop in daily use (§5).
- Kernels. The canonical programs are kernels. Three classes rest on two to four programs, and the
  continuation class on three. <!-- results.md §7 --> The broader sets are small: 23 corpus test
  programs and three synthetic page programs. <!-- method.md §12 item 11 -->
- Ceilings measure an upper bound only. A low ceiling rules an idea out; a high one does not
  forecast the sound version (§3.3).
- Effects measured on the programs that showed them. Each engine behaviour was diagnosed on the
  program where it appeared (`sumfp`, `sjscompiler`, `ctak`, `nboyer`, `sum`), and its remedy was
  measured on the suite. We have not measured how often each shape occurs in other code.

# 7c. Suggestions for the community

1. Measure an unsound ceiling before designing. It is cheap, and most of ours said no.
2. Compare two copies alike but for the change, never a copy against the working tree.
3. Equalize counts across configurations, or compare the cost of an iteration past the first.
4. Check every program's answer before keeping its time. An unsound switch that breaks a program
   is a finding. As the bake-off's runner puts it, "a fast wrong compiler is not a data point".
   <!-- method.md §3, experiments/stage2a/run.js:4-7 -->
5. Keep the raw run records from the first day.

# 8. Conclusion

On V8, for this compiler, the optimizations a textbook ranks first were mostly not worth building, and
the engine's own behaviours and our own measuring errors decided more. The checklist:

1. Write the belief down before measuring it.
2. Measure an unsound ceiling, then a profile, then two copies side by side.
3. Compare configurations at equal counts, and first runs apart from warmed ones.
4. Look for the engine's cliffs in its own traces, inside a process that has run other code.
5. Keep the falsified beliefs.
