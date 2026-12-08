---
title: "What V8 Rewards: Ceilings, Cliffs and Negative Results from Compiling Scheme to JavaScript"
author: Mark Friedman
affiliation: "[TODO]"
abstract: |
  We report what decided the speed of a self-hosted compiler from R7RS Scheme to JavaScript, measured
  on V8 as shipped in Node v24.11.1 on one Apple M1 Pro. Before building an optimization we measured
  its ceiling: an unsound version that leaves out whatever the optimization would remove, so that no
  sound version can gain more. Of the 47 alternatives in the project's record, 45 were measured this
  way or built and timed. Most classic optimizations had low ceilings. Direct calls to known
  procedures gained 1.00 to 1.03 times, inlining across libraries 1.00 times on the program it was
  meant for, and contification nothing on the lexer it was meant for. Type and range inference was
  unnecessary: a cheaper 32-bit test gained 1.28 times on `sum`, more than removing every test. Where
  a ceiling did pay, the built version reached it once and fell short of it five times, and two hand
  ceilings had ignored a guarantee the built version had to keep. The large effects came from behaviours of the engine,
  found only in its own traces: a loop slowed about seven times by a branch that never ran, function
  context specialization lost to a procedure made three times, pretenured saved frames,
  dictionary-mode properties, slow paths inside loops, a `throw` that cost 840 ns and then 4,280 ns
  after about 200,000, and type records shared by every caller of a function. The other large source
  of error was measurement: an overfitted suite, an unsound configuration, a copy of the repository
  that ran a program a fifth faster than the repository itself, calibrated counts that made equal
  configurations look 2.5 times apart, a debugging protocol that more than doubled the cost of a
  throw, and a baseline that was not the parent commit's. We give each result with its mechanism and a
  checklist for others.
bibliography: ../references.bib
---

<!-- abstract sources: results.md §6 (47 rows, two not measured); R153, task 138; R214; R216; R162;
§3.3 below; R120; R163; R164; R141, R110; R165; R217; R185; R20; R28; R142; R166; task 151; R212 -->

> **About this paper.** This paper reports measurements and negative results; its techniques are not
> new. Its purpose is to save compile-to-JavaScript implementers from building what will not pay.
> Poirier, Rohou and Serrano state the same purpose for their negative result, "to prevent other
> researchers from entering the same dead-end" [@poirier2025falselead]. The box follows Serrano and
> Findler [@serrano2025wasm].

# 1. Introduction

Scheme-JS is an implementation of R7RS-small that runs in the browser and in Node. Its compiler
translates Scheme to JavaScript and is itself written in Scheme and compiled by itself. It sits as a
tier above an interpreter, compiles whole programs ahead of time, and keeps full multi-shot `call/cc`
while one live Scheme frame stays one JavaScript frame, so that the browser's debugger shows Scheme.
The design is described in [TODO: cite paper 1 or the system description]. The compiler work ran from
2026-09-18 to 2026-12-08, with pauses of two to three weeks after 2026-10-18 and after 2026-11-07. We
call the work to 2026-10-18 the first stretch and the work from 2026-11-24 the second. The second ended
with five days spent on an optimization plan written outside the project's own process. Every design
decision in both was measured. <!-- README.md (dossier) header: no commits 2026-10-19 to 11-06 nor
2026-11-08 to 11-23; method.md §13, §14.1 -->

This paper is about what those measurements said. Compiler textbooks rank direct calls to known
procedures, inlining and type inference among the first optimizations to build. On V8, each of these
had a ceiling between nothing and a few percent on the programs we measured, and we did not build
them. The one inlining that paid was of a kind the textbook ceiling did not measure (§3.2). What
decided the speed of the generated code was a handful of behaviours of the engine itself, worth
between about 1.1 and 8 times on the code they touched, all invisible in the compiler's intermediate
representation. <!-- R189 (`triangl` 1.08-1.11x) to R217 (`fibc` 8x) --> The other thing that
decided our conclusions was how often our own measurements were wrong.

Every number in this paper is V8's, as shipped in Node v24.11.1, on one Apple M1 Pro with 10 cores
and 16 GB of memory, running macOS (Darwin 25.6.0), unless it is marked as another engine's.
<!-- results.md §1.1 --> The V8 version is [TODO: confirm the V8 version; `node -p
process.versions.v8` on the measuring machine printed 13.6.233.10-node.28 on 2026-11-07, which is not
recorded in the dossier]. We also ran the suite on SpiderMonkey and JavaScriptCore and in three
browsers, each Scheme against itself on V8. Those runs are reported where they changed the code
(§4.10), but the engine behaviours of §4.1 to §4.9 were diagnosed on V8 alone. <!-- results.md §5.5 -->

Our contributions are:

1. forty-seven alternatives with their measured ceilings or timings, and the decision each led to,
   including the gates of an outside optimization plan (§3). <!-- results.md §6, 47 rows; method.md
   §14.3 -->
2. nine behaviours of V8 that changed code generation, each with its symptom, the tool that found it,
   its mechanism and the size of its effect, and the limits of two other engines that changed it
   under a rule that V8 decides (§4).
3. a catalogue of measurement errors and what caught each one (§5, §5b).
4. the method as a checklist (§7c).

# 2. The system and the method

## 2.1 The system in one paragraph

The compiler uses the native JavaScript stack for calls. Each procedure has a resumable twin, a second
function that can rebuild the procedure's frame from a saved object when a captured continuation is
reinstated. A capture is signalled by returning a sentinel, and each compiled frame beneath it saves
itself as it returns, following Pettyjohn et al. [@pettyjohn2005continuations] and Marshall's
returned sentinel [@marshall2009unexceptional], which Loitsch had proposed
[@loitsch2007exceptional]. Since December a call site learns that its callee answered with something
other than a value from one boolean on the stack's record, set by whatever produced the answer (§3.2).
Tail calls are made directly while there is stack room and trampolined after. Compiled code runs in
three configurations: under a tier that compiles procedures of a running program as they become hot,
compiled up front as each definition is made, and built ahead of time as a whole program. A program
that begins with its own imports is a closed unit, in which an imported primitive cannot be rebound;
any other code is open. [TODO: point to paper 1 for the design.]
<!-- results.md §1.3; novelty.md "Not new" table and §12; design.md §33 -->

## 2.2 How each idea was tested

**Ceilings.** Before an optimization was designed, we built a switch into the compiler that left out
what the optimization would remove, without the analysis that would make leaving it out safe. Where a
change was structural, the ceiling was generated JavaScript edited by hand, or a small prototype. The
switch is unsound, so its programs are checked for the right answer, and its gain bounds what a sound
version could gain. The project adopted the rule after its first ceiling, on the guard each inlined
primitive runs, which found a cost no analysis could recover (§3.2).
<!-- method.md §4; R61; method.md §14.1 (PLAN:34-36) -->

**Built ahead of time.** Most ceilings were measured on programs built ahead of time, which removes
the tier's compiling from the measurement. <!-- R153; task 138; task 139; method.md §14.3 -->

**Two copies.** Before and after are two copies of the repository, alike but for the change, run side
by side, from late November in the order A, B, B, A. We adopted this after a copy of the repository and the
repository itself ran an unchanged program at different speeds (§5). <!-- R142; method.md §14.1 -->

**Equal counts.** When a program's timed run has a large part that is not per iteration, two
configurations are compared at the same iteration count. We adopted this after the stocktake's
calibrated counts manufactured a 2.5 times difference (§5b). <!-- R166, R155 -->

**Rules the errors added.** Allocation is counted from the collector's trace at two sizes, not read
from a heap column (§5). A change to how a global is read is timed against its parent commit, not
against a figure recorded earlier (§5). A projection for a library procedure is measured on the
library's procedure, with whatever its guarantee needs, and with nothing compiled as well as built
ahead (§3.3). A fix found by editing a build is timed in the process as well (§4.9).
<!-- method.md §14.2 (R206, R212, R223); R187 -->

## 2.3 The instruments

The **canonical suite** is 51 programs vendored from the `ecraven/r7rs-benchmarks` collection at a
pinned commit [@ecraven-r7rs-benchmarks], plus the compiler itself run as a 52nd program,
`sjscompiler`. Each program belongs to one of eight workload classes (call, fixnum, bignum, flonum,
list, vector, string, continuation), and class figures are geometric means over the programs both
columns ran, never blended into one number. Each program checks its own answer. Sizes are ours, not
upstream's, each with an expected result taken from Gambit. <!-- results.md §1.2 --> Five **modern
programs**, written for this project in R7RS's newer idioms (records, `case-lambda`, multiple values,
promises, hash tables, `match`), are reported apart from the canonical programs, one or two to a
class. <!-- results.md §1.2 --> The **plain JavaScript** column is, since 2026-12-06, a translation of
44 of the programs, the same algorithm on the same data with none of Scheme's checks. Ratios against
it before that date are against seven hand-written kernels and do not share an axis with later ones.
<!-- results.md §1.2 -->

The **stocktake** runs the suites under every configuration of ours and every other Scheme installed.
It times inside the program, one run per process under a 180-second budget, calibrates each column's
iteration count to a run of about one second, takes five samples when a run is under ten seconds,
three under sixty and one beyond, with the columns taking turns, and reports the median. A cell whose
largest sample exceeds its smallest by more than 1.15 times is marked, and every run is kept as a line
of JSON. <!-- results.md §1.5 --> Each class ratio carries a 95% interval from resampling each cell's
own samples. It measures the noise between runs, not the choice of programs or V8's variance from one
process to the next. <!-- results.md §4 --> Figures in this paper presented as current are from the
ninth stocktake, of 7 December 2026: 7,383 runs, 1,328 cells. <!-- results.md §4 -->

`run_codegen.js` times one construct at a time: a loop around a call to one small procedure, minus the
same loop around a procedure returning 1, best of five runs of 200,000 calls compiled and a twentieth
as many interpreted. It had 17 groups in October and 48 by December, one or more written before each
code-generation change. <!-- results.md §1.6; method.md §14.2 --> `run_tier.js` runs whole programs
once, start to end, as a page runs them, over four sets: the canonical programs, the repository's
Scheme test files, the test programs of a pinned corpus of other people's R7RS code, and three
synthetic programs in a page's shapes. It takes the best of three runs, each in a fresh interpreter.
This set, not the suite, decides anything about what compiling costs. <!-- results.md §1.6 -->
`run_fast.js` times one change: it skips programs whose generated JavaScript is byte-identical in both
trees and times the rest A, B, B, A on paired workers. Most of the December figures per milestone are
its, at equal counts on a subset, and are not stocktake figures. <!-- results.md §1.6, §7 -->

## 2.4 The findings log

The project keeps an append-only log of what it believed that turned out to be false, with the
measurement that showed it. It holds 223 numbered entries, 32 of them from the five days of the
optimization plan. Every entry since the 109th states the belief before the measurement.
<!-- method.md §6, §14.5: R1 to R223 at 224bf8b --> The results in this paper are entries in that
log. Those from 2026-10-12 on are backed by run records kept in the repository.
<!-- method.md §5, §12 item 10 --> [TODO: artifact link.]

# 3. Ceilings that said "don't build it"

Table 1 lists the ceilings of the first stretch that decided against an optimization, and the one that
decided for it, with what became of each later. Table 1b lists the gates of the optimization plan.
Every row names the programs it was measured on, and a ceiling should not be read beyond them.

| idea | what the ceiling left out | programs | measured | decision, and later |
|---|---|---|---|---|
| direct calls to known globals, closed world | the callee's cell read and its procedure and raw-entry tests | 15 canonical programs, built ahead of time | 1.00x; 1.03x with the arity test also removed (`fib` 1.11x, `tak` 1.09x) | not built |
| direct calls to known procedures, open world | the raw-call lookup and a temporary | canonical suite | 1.00x on every class whose answers stayed right | not built |
| direct calls to known local procedures | the procedure test and the branch for a callee with no raw entry | 7 programs, built ahead of time | 1.01-1.06x, geometric mean 1.03x; `earley` 1.04x | not built |
| a closure as one function | the function facing JavaScript over each nested procedure | 16 list programs, built ahead of time | 1.08x; `graphs` 1.37x, `lattice` 1.31x, `deriv` 1.19x, `peval` 1.13x; `nboyer`, `earley`, `primes` level | built soundly: list 1.088x, call 1.097x built ahead |
| TurboFan allowed to inline our procedures | its 460-byte bytecode limit, raised to 4,000 | `nboyer`, `deriv`, `earley`, built ahead of time | `nboyer` 1.5% faster, `deriv` 3% and `earley` 12% slower | not pursued |
| an inliner of our own | what V8 cannot prove: stack room, capture checks | 15 programs | about 2% each | demoted to code size; then a different inlining paid (§3.2) |
| no stack-room check; no capture check after calls | each check | 15 programs | 1.02x each | demoted to code size |
| type and range inference for small integers | every type and range test in `sum` | `sum` | 1.09x, where a 32-bit test first gained 1.28x | not built; the test built |
| lazy basic block versioning | (not measured) | | V8 already specializes typable tests | not recommended |
| dropping the reader's source span from every pair | one field per pair | canonical list programs | `earley` 15.2 and 15.5 against 16.3 and 16.2 ms; `sboyer` 212.5 and 213.3 against 205.0 and 206.4; nine level | not done |
| lexical addressing in the interpreter | all variable lookup | Stage 0 programs | lookup about 15% of run time, so at most about 1.17x | not done; locals in slots built later in a faster interpreter |
| hash tables for the compiler's environments | list search | the compiler's lowering pass | the lists average 1.85 entries (`assq`) and 6.8 (`memq`) | not done |
| a vector access's checks inline | the call to the primitive | vector programs | 26 ns an access against the primitive's 17-21 | reverted; made inline later for another reason (§4.8) |
| a guarded direct self-call | the global read on recursion | `fib(30)`, `tak(22)` | 82.7 against 76.7 ms; 21.3 against 20.5 | removed |
| **primitive guards, closed world** | the test that an inlined primitive's global is still the primitive | 15 programs | **1.16x**, `array1` 1.78x, `nqueens` 1.60x; all five closed-world switches 1.31x | **built** |

<!-- rows, in order: R153; R68; task 138; task 139, task 142 (compiler_plan_completed.md:147); R154;
R153, R154, R191; R153; R162; assessment 2026-10-18 §C, considered_and_rejected.md §2.4; task 53; R4,
P7.2 (results.md §6); task 17; R72, task 160; R19; R153, task 126 -->

**Table 1b.** The optimization plan of 2026-12-03 stated the project's rule for itself, "estimated
speedups are hypotheses, not pre-measured ceilings", and set a gate before each larger milestone: an
unsound ceiling edited by hand in generated JavaScript, or a small prototype, before the planned
design was built. Thirteen milestones were decided that way. <!-- method.md §14.1 (PLAN:33-36), §14.3 -->

| milestone | measured first | outcome |
|---|---|---|
| closed-world records | `gcbench` with its record type local, at top level inline, at top level not inline | not built: the inline constructor was the slowest, 1.69 s against 1.21 |
| native `async` functions | where an `async-lambda` call's time goes | not built: the `guard` is about 700 of 870 ns, and an `async` function would need it too |
| multiple values in registers | what two values from a call still cost | not built: 12.4 ns against 3.2 for one |
| `case-lambda` with an entry per arity | the dispatch itself | not built: 0.8 ns a call (§4.6) |
| decision trees for `match` | `symbolic-rewriter` by hand | trees 14.2-15.8 ms, the clauses as a chain without closures 12.9-15.1; the chain built |
| hashed expander frames, wide liveness sets | profiles | not built |
| inlining across libraries, whole-unit compilation | `modular-adt` with its small procedures written in by hand | 1.00x; small procedures copied within a unit instead |
| effect analysis to drop call-site tests | both tests removed, 27 programs built ahead | ceiling 1.107x; a boolean built instead, 1.074x (§3.2) |
| contification | `parsing`'s 31 lexer states merged by hand into one `switch` | level, 0.749 s against 0.750; closed at the gate |
| escape-only `call/cc` as `throw` | `fibc` by hand | 8x slower (§4.7); redesigned as a return, then built |
| tail modulo cons, trampoline registers, lighter closures | three hand ceilings | `nboyer` 1.016x; 22 trampoline bounces an iteration of `cpstak` among 63,609 calls; closures 0.992x over 24 programs; closed at the gate |
| floats across procedures | `ray`, `mbrotZ`, `fft` by hand | 4.9x, 8.7x, 4.3x; built as 4.43x, 5.72x, 3.45x |
| a faster interpreter | each step chosen by a profile of the last | the closure-threaded half not built |

<!-- rows, in order: R200; R202; method.md §14.3 (PLAN:396); R207; R209; R210, R211; R214; R215; R216;
R217; R220; method.md §14.3 (PLAN:311), results.md §3.3; method.md §14.3 (CHANGES.md:21066-21107) -->

## 3.1 What the closed world bought

The closed world was planned on the belief that knowing every callee would pay on the call path. It
paid only on guards. <!-- R153 --> Each switch was measured alone in fifteen canonical programs built
ahead of time. A known callee called directly gained 1.00 times. With its argument count untested as
well it gained 1.03 times, and 1.11 and 1.09 times on `fib` and `tak`, which are nothing but calls.
Leaving out the stack-room check gained 1.02 times, and so did leaving out the check for a suspension
after each call. The guard on inlined primitives gained 1.16 times alone. All five switches together
gained 1.31 times, and 1.45 times with inlined arithmetic unchecked as well. After every switch Chez
Scheme was still 2 times faster on `fib`, 3.3 times on `earley`, 4.2 times on `nboyer` and 9 times on
`deriv`. <!-- R153 -->

Built soundly, dropping the guards for what a closed unit imports gained 1.21 times over the same
fifteen programs, `array1` 1.96 times and `nqueens` 1.63 times. <!-- task 126 --> The libraries'
prebuilt tables went from 5,417 guards to none. <!-- task 126 -->

A later profile of `deriv`, `nboyer`, `earley` and `fib`, built ahead of time, found 60 to 80% of
their time in their own compiled code and 4 to 11% in garbage collection. The project's assessment
described the distance from Chez as "spread over every call's protocol ... and every allocation, none
of it alone worth much, which is what a local maximum looks like". <!-- results.md §3.4.6;
compiler_assessment_2026-10-18.md:45-50 --> The ceilings agree with that description, and so did the
second stretch: what closed the distance on calls and lists was several changes of a few percent to a
few tens of percent each, not one removal. <!-- results.md §4.4 (task 179, P5.1-P5.3), §4.7 --> At the ninth stocktake, built ahead of time, ours took 3.59
times Chez's time on calls and 3.58 on lists, and 0.59 times on floats. <!-- results.md §4.1, §4.7 -->

## 3.2 Research questions for the main ceilings

Following Poirier, Rohou and Serrano [@poirier2025falselead], for each ceiling worth a paragraph we
ask two questions. **RQa:** did the mechanism do what it should? **RQb:** did it pay?

**Direct calls.** RQa: yes, by construction. The ceilings called the raw entry of each known callee
with no test that it was a procedure and no branch for one without a raw entry. <!-- task 138 --> In
the open world the ceiling broke `call` and `fixnum` outright where interpreted callees handed doubles
back into compiled arithmetic, which shows that the calls were in fact direct. <!-- R68 --> RQb: no.
Three measurements, in three settings, gave 1.00, 1.03 and 1.00 to 1.03 times. <!-- R68, task 138,
R153 --> Why not: once global reads went through cells, what a direct call removed was the callee's
cell read, the lookup of its raw entry and tests whose outcomes never changed. Our explanation, which
we did not confirm with a trace, is that V8's inline caches at each call site had already made these
nearly free. [TODO: confirm with `--trace-ic` or the disassembly before stating it as the reason.] An
earlier finding supports the pattern: a guarded direct self-call for `fib` was 7% slower, because the
global accessor it bypassed was "already a single hash lookup that V8 inlines". <!-- R19 --> The
plan's version of the same idea, its small procedures written in across libraries, gave `modular-adt`
1.00 times: 0.765 to 0.768 s against 0.768 to 0.772 as written. <!-- R214 -->

**V8's inlining, and ours.** RQa: yes. `--trace-turbo-inlining` showed TurboFan refusing `rewrite`,
`rewrite-args`, `one-way-unify1` and `apply-subst` in `nboyer` as over its 460-byte bytecode limit.
With the limit raised to 4,000 bytes it inlined them, `rewrite` into `rewrite-args` and `apply-subst`
into `apply-subst-lst` among them. <!-- R154 --> RQb: no. `nboyer` ran 1.5% faster, `deriv` 3% and
`earley` 12% slower. <!-- R154 --> We concluded that an inliner of ours could add to V8's only what V8
cannot prove, the stack-room and capture checks, worth 1.02 times each. <!-- R153, R154 --> That
conclusion was wrong for one kind of call. A library's higher-order procedure called with a `lambda`
written at the call, `map` or SRFI 1's `fold` for example, gains when the procedure's loop is placed
at the call and the `lambda`'s body is written into it, so that no closure is made and none is called.
Written so by macros as a ceiling, `deriv` gained 1.18 times and `sjscompiler` 1.14 to 1.16. With a
loop of each call site's own that still made and called the `lambda`, `deriv` gained 1.03 times: V8
does not do this from a site's records. <!-- R191 --> Built as a pass named after Chez Scheme's cp0
[@waddell1997fast], it gained `deriv` 1.46 times, `peval` 1.18, `modular-adt` 1.12 and `sjscompiler`
1.09 built ahead of time. Copying a unit's own small procedures within it then gained `simplex` 1.70
times. <!-- results.md §3.3, P5.1, P5.2 --> The first ceiling measured V8 inlining our procedures into each
other, which still gains nothing. It did not measure a closure never made, which no setting of V8's
removes. We did not separate why the larger inlined code slowed `earley`. [TODO: a trace would say.]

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

**The tests at every call site.** Every compiled call must notice a callee that answered with
something other than a value: a pending tail call it had no room to make, or the sentinel of a
capture. Each call site tested the value's class and compared it with the sentinel. The plan proposed
an effect analysis to prove where neither test was needed, on the premise that what they cost was
their bytecode. RQa: the analysis could not have done what it should. A tail call to another procedure
made without stack room returns a pending call, so the property it would prove holds only of
procedures whose tail calls all loop to themselves. RQb, of the ceiling: removing both tests,
unsoundly, from 27 programs built ahead gained 1.107 times. Moving the pending-call loop out of line
gained 1.004 times, and comparing a sentinel with `===` in place of `instanceof` 1.03, so the cost was
the tests and not their size. A call site meets values of every type, and V8 keeps both tests in their
general form there. <!-- R215 --> What was built instead is one boolean on the stack's record, set by
whatever answers with other than a value and tested once at each call site: 1.092 times as a
prototype and 1.074 built, with no class slower and the generated code 2.7 to 3.7% smaller. As in
Stopify [@baxter2018stopify], a call site tests one flag rather than the value it was given.
<!-- R215; novelty.md §12; design.md §33 -->

**Contification.** The plan took `parsing`'s lexer, states written as procedures that call one another
in tail position, for what contification [@fluet2001contification] would gain on. RQa: yes. The 31
states that call one another, merged by hand into one function whose `switch` takes each tail call as
a jump, ran, and a jump made to throw showed that the merged code was what ran. RQb: no, 0.749 s
against 0.750. The states are made once for each string parsed, a whole file, and their calls already
went through a call site's direct path. In a profile they were about 10% of the time. Two small
procedures that read and write the parser's assigned variables were 19% and 17%, and a character
predicate testing each character with a Unicode regular expression 7%. Answering an ASCII character from its
code gained `parsing` 1.075 times. <!-- R216 -->

**A closure as one function.** This is the first stretch's ceiling that paid. RQa: the prototype made
each nested procedure as its fast form alone, marked callable directly, with no function facing
JavaScript over it. RQb: the list class gained 1.08 times over sixteen programs, with `graphs` at 1.37
times and `lattice` at 1.31; `nboyer`, `earley` and `primes` were level. <!-- task 139 --> Built
soundly as a change to the value representation, a procedure that is its own raw entry with the
function facing JavaScript made the first time it crosses, it reached the ceiling: built ahead the list
class 1.088 times, call 1.097. <!-- task 142, compiler_plan_completed.md:147 -->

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

The second stretch gave five more pairs of a ceiling and its sound version.

| idea | ceiling or hand prototype | built | the difference |
|---|---|---|---|
| a closure as one function | list class 1.08x | 1.088x | none |
| resumable forms made when first needed, under the tier | `run_tier.js` canonical set 1.44x | 1.18x | not separated |
| one boolean for every call's way back | both tests removed 1.107x; prototype 1.092x | 1.074x | not separated |
| escape-only `call/cc` returned, not thrown | `fibc` 14x, `ctak` 18x | `fibc` 9.84x, `ctak` 2.44x | `ctak`: R7RS calls the receiver in tail position, which keeps its site in tail position a capture; `fibc`: not separated |
| floats across procedures | `ray` 4.9x, `mbrotZ` 8.7x, `fft` 4.3x | 4.43x, 5.72x, 3.45x | not separated |
| `map` filling its list's tails | `deriv` 1.17x, with its own `map` and no check | `deriv` 1.04x built ahead; 1.32x slower with nothing compiled | R7RS's guarantee for `map` re-entered needs a test at each element |

<!-- rows: task 139, task 142; R167, task 143; R215; R217, R219; results.md §3.3 (P6.4); R220, R223 -->

Two of these ceilings were unsound in a way that mattered: each left out something the built version
was obliged to keep. The escape ceiling ignored R7RS's tail call of the receiver, and a region kept
at a site in tail position would hold a frame that Scheme's tail call releases. <!-- R219 --> The
`map` ceiling added each pair after the last with nothing to check, which is sound only where no
continuation returns into the loop. Built with the test R7RS's guarantee needs, the gain fell from
1.17 to 1.04 times on `deriv`, and with nothing compiled, where the loop is interpreted, it became a
loss of 1.32 times. The tail-filling `map` was not kept. <!-- R223 --> The rule the project took from the
second is narrower than the lesson: a projection for a library procedure is measured on the library's
procedure, with whatever its guarantee needs, and with nothing compiled as well as built ahead (§2.2).
<!-- method.md §14.2 -->

# 4. Engine behaviours that decided code generation

Table 2 lists nine behaviours of V8 that changed what the compiler emits, or would have. None is
visible in the compiler's IR. Each was found with the engine's own instruments.

| behaviour | symptom | effect of the remedy | status |
|---|---|---|---|
| an on-stack-replacement loop and a branch that never runs | `sumfp`'s raw-double loop at 6.5 ns an iteration, slower than the boxed loop it replaced; 0.93 ns with no call in any branch | `sumfp` 0.94 ms from 6.5 | fixed |
| function context specialization only with one closure | `sjscompiler` an iteration past the 40th: 33.2 ms in-process, 27.9 built | list class distance to built 1.10 to 1.04 up front | fixed |
| allocation-site pretenuring | built `ctak` 1.38 s in a process that had loaded the system, 0.98 alone | under the tier `ctak` 1.63x, `fibc` 1.29x, `puzzle` 1.17x | fixed |
| dictionary-mode properties | `earley` 16% slower bundled than unbundled; `fib(30)` under the tier 34 to 50 ms | `nboyer` 1.56 to 0.81 s, `browse` 1.69 to 0.96 through the bundle; `fib(30)` 34 ms again | fixed |
| slow-path calls inside a loop | `sum`'s loop 1.05 ns a step against plain JavaScript's 0.57 | a copy of the loop on small integers: `sum` 2.29-2.41x, fixnum class 1.24-1.26x | fixed |
| TurboFan's 460-byte inlining limit | the obvious explanation for slow calls | raising it changed `nboyer` 1.5%; but crossing it moved `sum` 0.89x | not the cause |
| a `throw` dearer after about 200,000 | an escape by `throw`: `fibc` 8x slower than the capture it replaced | escapes returned: `fibc` 9.84x, `ctak` 2.44x built ahead | avoided |
| one type record per function, for every caller | up front slower than built with the same code: `cpstak` 1.35, `puzzle` 1.13 | `cpstak` 1.02, `puzzle` 1.06; `nucleic` 1.21-1.28x | partly fixed |
| context slots past an ARM64 load's reach | `triangl` 1.10-1.12 times its time in-process after two variables were declared | declarations reordered: `triangl` 1.11x under the tier, 1.08x up front | fixed; cause not found |

<!-- rows: R120; R163, task 137; R164, task 135; R141, R110; R165, task 136, task 141; R154, task 136;
R217, R219; R185, task 160; R187-R189, tasks 168, 169 -->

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
code first. [TODO: record which trace confirmed the on-stack replacement and the inlined boxing; the
finding does not name the flag.]

**Remedy.** Nothing inside a loop on raw doubles boxes or calls. A way out breaks out of the loop and
its value is boxed after. A failed guard breaks to a block whose end boxes the variables, and the guard
is a JavaScript test. `sumfp` went to 0.94 ms from 6.5, against 4.3 before raw doubles. <!-- R120 -->
At the ninth stocktake it took 0.938 ms an iteration built ahead, 0.21 of Chez's time.
<!-- results.md §4.6, §4.7 -->

**Generality.** Any compiler that emits a guarded fast loop with a deoptimizing exit inside the loop
body may meet this. Our guess is that the trigger is the combination of on-stack replacement and an
inlined allocation in the exit. [TODO: reproduction. A JavaScript file of about 20 lines with a float
accumulation loop whose never-taken branch calls a boxing function, run once after warming that
function elsewhere and once in a fresh process, should show the slow and fast cases, and the same
loop with the exit moved after a `break` should show the fix.]

## 4.2 Function context specialization only with one closure

**Symptom.** Compiled up front, a program's calls into the standard libraries ran slower than the same
program built ahead of time: `sjscompiler` took 2.6 s against 1.95. <!-- R163 --> The first
hypothesis was that the system's own expander and compiler had called the same library procedures
first, on their own data, and left V8's type feedback for them polymorphic.

**Diagnosis.** With that feedback deoptimized and cleared for the 111 procedures the program imported,
just before the timed run, an iteration past the 40th took 32.9 ms against 33.2, and built ahead of
time 27.9. The procedures' code was the same in both, and their inline caches were monomorphic in
both. <!-- R163 --> What differed was the number of closures. In-process, each library procedure was
made three times from one prebuilt table: in the seed's library registry, in the compiler's private
one and in the program's. V8 specializes optimized code to a function's closure context only when the
function has one closure [@v8-cl-2680313002]. A build given two unused extra closures of each
procedure took 32.6 ms an iteration rather than 28.7. <!-- R163 -->

**Effect.** The difference between in-process and built, 33.2 against 27.9 ms, is about 1.19 times.
<!-- computed from R163 --> Given a module instance of its own, the program took 30.2 ms up front and
30.3 under the tier. <!-- R163 -->

**Remedy.** Each shipped library restored from its table is now made once for the process, in the
seed's environment, and shared by the program's registry and the compiler's. The list class's distance
to built ahead went from 1.10 to 1.04 compiled up front and from 1.17 to 1.11 under the tier, start-up
level, and `run_tier.js`'s corpus ran 1.31 times faster. <!-- task 137, compiler_plan_completed.md:149
--> Giving each program a copy of its own, the first remedy considered, would have cost 65 ms of a
command-line start. <!-- results.md §5.1, as of 2026-11-06 --> What the sharing left behind was the type feedback that the
first hypothesis had blamed, in another place: in the functions compiled code calls (§4.8).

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
then took 1.05 to 1.13 times their built time, from 1.26 to 1.49. The cost was 3.6% more generated code
and 2.9% more time compiling the canonical set. <!-- R164, task 135 --> Classes for the per-unit frame
shapes were rejected for start-up: 7 ms against 2 ms for constructor functions.
<!-- considered_and_rejected.md §10 --> At the ninth stocktake `ctak` compiled up front took 1.78 times
its built time again. Its cells there are in one of two states by process, 0.011 or 0.0153 s an
iteration under the tier and up front, and the median is the slower state. We have not found what
decides the state. <!-- results.md §4.4, §7 -->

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
to 0.96, `deriv` from 0.29 to 0.21 and `earley` from 1.13 to 0.92, through the page bundle in Node.
`tak`, `fib`, `puzzle` and `fft`, whose hot code reads little of the runtime, were level. <!-- R141 -->
Measured again from two copies of equal standing, the result held: `nboyer` 1.62 to 0.84 s, `browse`
1.75 to 0.99. <!-- R142 -->

**A function's `name` set after creation.** The interpreter named each closure with
`Object.defineProperty(closure, 'name', ...)`, which reconfigures a function's own property. When a
compiled closure was made to keep the interpreter's closure object as its identity, compiled code
read its callee's raw entry from that object, and `fib(30)` under the tier went from 34 to 50 ms,
because every read of a closure's properties was a hash lookup. Naming each function by the key it is
made under restored 34 ms, and also took `fib(27)` interpreted from 455 to 402 ms and the making of
300,000 closures from 397 to 283 ms. <!-- R110 -->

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

**Remedy.** A loop that calls nothing but inlined primitives now runs first as a copy that holds its
integer variables as small integers, tests them at the head of each iteration, and leaves for the
general loop when one no longer is. `sum` ran 2.29 to 2.41 times faster in both tiers, `mbrot` 1.63
to 1.64 times, and the fixnum class 1.24 to 1.26 times, nothing else moving. <!-- task 141 --> Two beliefs
failed on the way. The ceiling had been taken under the tier, where V8 inlined the loop's procedure
into its caller and knew what the loop was given. Built ahead of time, where it did not, the copy
gained nothing until it made its variables 32-bit integers as it was entered, after which V8 dropped
the test at the head. <!-- R173 --> And a copy beside other arithmetic cost `mbrotZ` 12% built ahead,
partly by testing on entry values that always failed it and partly because the loop's body, twice
over, took V8's cumulative inlining budget from something hotter. <!-- R174 -->

**Generality.** Every compiler that inlines a fast path with an out-of-line slow path will put calls in
loops. Our guess is that this is the most general of the nine. [TODO: reproduction. The scripts in
`benchmarks/results/sum-loop-2026-10-18/` (`opaque.mjs`, `variants.mjs`, `slowpath.mjs`) are a
starting point: reduce them to one 20-line file timing `for (i = n; i >= 0; i--) s += i` against the
same loop with a never-taken call, called from an unoptimized caller so that `n` is unknown.]

## 4.6 The inlining limit that was not the cause

TurboFan's refusal to inline nearly every procedure our programs spend their time in, as over its
460-byte bytecode limit, looked like the reason our calls were slower than native compilers'. It was
not (§3.2). <!-- R154 --> The limit did matter in two other ways.

After the frame constructors of §4.3, `sum` built ahead of time took 0.62 s where it had taken 0.53,
with its loop unchanged. The thunk the benchmark times had grown from 459 bytes of bytecode to 461,
past 460, so V8 compiled it alone and inlined the loop's procedure into it, where the loop ran at 1.24
ns a step against 1.07. With the limit raised (`--max-inlined-bytecode-size`), the build took 0.57 s at
470 and 0.54 at 500, as the build before did. <!-- task 136; sum-loop-2026-10-18 README --> The limit
is a threshold that moved `sum` to 0.89 times its earlier speed, not a cost of the change that crossed
it. <!-- task 135: `sum` 0.89x --> In our view it is a reason to read any regression of a few percent
on a small program with suspicion. [TODO: reproduction. Two versions of a small timed thunk around a
hot loop, at 459 and 461 bytes of bytecode, with `--trace-turbo-inlining` showing where the loop is
compiled.]

The plan took `case-lambda` to be slow because of how it dispatches. The dispatch costs 0.8 ns a call.
What a two-clause `case-lambda` of constants lost against fixed arity, 22.4 ns a pair of calls against
11.4, was inlining: its function, 1,732 bytes of bytecode, is over the limit. With V8's limits raised
the generated code took 13.0 ns, and with inlining off the generated code, a hand-written `switch` and
fixed arity took 22.4, 20.8 and 20.2. <!-- R207 --> An entry per arity [@dybvig1990variable] would
save less than a nanosecond wherever the procedure is too large to inline whole, which the shipped
libraries' frequent `case-lambda`s are. It was not built. <!-- R207 -->

## 4.7 A `throw` that gets dearer

**Symptom.** The plan proposed compiling a `call/cc` whose continuation only escapes as a JavaScript
`try` around the receiver, with the escape a `throw`, "zero frame reification". Made so by hand,
`fibc` built ahead gave the right answer in 3.76 s against 0.47, 8 times slower than the capture it
replaced. <!-- R217 -->

**Mechanism.** `fibc` takes every one of its escapes, 21,890 an iteration. A throw caught one frame up
cost 840 ns for the first 200,000 and 4,280 ns from then on, in every V8 tier, `--no-opt` included,
with the heap steady and the stack 30 frames deep throughout. The same program written in plain
JavaScript showed the same step, from 325 ns to 790. A throw out of a flat loop cost about 200 ns and
showed no step, and a `try` whose throw is never taken cost 4 ns. The capture the throw was to
replace, every compiled frame beneath it saving itself, cost about 460 ns an escape. <!-- R217 --> We
did not find the cause of the step inside V8.

**Remedy.** An escape need not throw. It returns the unwind sentinel, its value recorded aside,
through the one test of the stack's record that every call site already makes (§3.2), and is taken at
the call site in the continuation's region that made the call. By hand, `fibc` ran 14 times faster
and `ctak` 18 times. <!-- R217 --> Built ahead, `fibc` gained 9.84 times and `ctak` 2.44 (§3.3).
<!-- R219 --> At the ninth stocktake the continuation class built ahead took 7.32 times Chez's time,
from 23.2 at the eighth. <!-- results.md §4.7 -->

A second throw cost came from the debugging protocol rather than the engine's compiler. With the
DevTools protocol's `Runtime` domain enabled, a throw of anything but an `Error` from 200 frames deep
cost 27.5 µs against 11.8. Programs built ahead invoke a continuation by throwing a plain object, so a
page with DevTools open pays this. <!-- task 151 --> Its effect on our measurements is in §5.

**Generality.** Every design that captures or escapes by exception, from Loitsch's
[@loitsch2007exceptional] to Pettyjohn et al.'s [@pettyjohn2005continuations], pays V8's price for a
throw, and the step means a microbenchmark of a few thousand throws will not show the price a long run
pays. No search was made for a published measurement of the step. [TODO: search V8's tracker and
blog for the step at about 200,000 throws before describing it as unreported.] [TODO: reproduction. A
recursion 30 frames deep throwing to its caller 400,000 times, timing each block of 10,000, in plain
JavaScript.]

## 4.8 One type record per function, for every caller

**Symptom.** After §4.2's remedy, code compiled up front in the process still took longer than the
same program built ahead of time: `cpstak` 1.35 times, `puzzle` 1.13, `earley` 1.10. Profiled,
`puzzle`, `nucleic`, `equal` and `takl` each ran code that was the build's, character for character,
but for the procedure's fallback entry and dead code. <!-- R185; compiler_plan_completed.md:160 -->

**Mechanism.** What differed was what that code calls: the runtime's helpers, the primitives and the
library procedures, which in the process the compiler had called first. V8 keeps one record per
function of the types and maps it has seen, for every caller in the process, and inlines a function
with it. So the helper every `vector-ref` called came into `puzzle`'s procedures with the record of the
compiler's reads of its own vectors. Given a second copy of the runtime of its own, `puzzle` took 2.49
s for 600 iterations against 2.67, and built ahead 2.47. `nucleic`'s sums of three and four products
called the variadic `+`, whose function for each pair, `addReals`, V8 inlined there only in the build:
611 ms of its time was in `addReals` up front, 3 ms built ahead. <!-- R185 -->

**Remedy.** `vector-ref` is inline, each site with a record of its own. This reverses a decision of
the first stretch, taken when exact integers were still `BigInt`s and comparing them was the cost
(Table 1). <!-- R72 --> Sums and products of more than two operands are folded two at a time,
and a procedure that falls back to the interpreter begins with only a call of its way back. Up front
over built ahead, `cpstak` went to 1.02 from 1.35, `puzzle` to 1.06 from 1.13 and `earley` to 1.01
from 1.10, and `nucleic` ran 1.21 to 1.28 times faster in every column. Inline `vector-ref` cost
`triangl` 1.06 to 1.12 times its time, unexplained, and `takl`, whose code is the build's, still takes
1.11 times as long up front with no shared function found to blame. <!-- R185, task 160 -->

**Generality.** The mechanism is how V8 keeps its type feedback. The consequence we report is for a
system that runs its own compiler in the same process as user code, or any library whose helpers are
called by unrelated code first: the same compiled code runs at different speeds by what called its
helpers before. A change to the compiler's own code made `triangl`, `sjscompiler` and `slatex` 3 to
5% slower under the tier, though it did not change their code. <!-- task 165 -->

## 4.9 Context slots past an ARM64 load's reach

**Symptom.** A change to how compiled code assigns a global made `triangl`, whose `attempt` assigns its
answer once an iteration, 1.10 to 1.12 times slower under the tier and up front and 1.04 built ahead.
Built ahead, editing the build by hand found and fixed the cause, but the same fix in the emitter left
the program 1.09 to 1.10 times slower in the process. <!-- R187 -->

**Diagnosis.** `attempt`'s machine code was the same but for its unit's closure context, two slots
larger, and nine more loads of a context slot through a register. An ARM64 load reaches 255 bytes in
one instruction, about 29 variables into a context, and the two variables the change declared beside
a cell had moved the cells `attempt` reads in its loop past it. In the process each unit begins with
thirteen aliases of the runtime and two cells a build leaves out, which is why the build had not shown
it. <!-- R188 -->

**Remedy, and what it did not explain.** Declaring every cell before the variables that are read only
once made `triangl` 1.11 times faster under the tier and 1.08 up front, as fast as built ahead. But a
construct written to measure the cost alone, eight reads a call of which five fell past the edge, took
7.0 and 7.1 ns a call against 7.2 and 6.9 with all eight within reach, and no other program of the
suite moved more than 3%, on V8 or on the two other engines. <!-- R189, task 169 --> What makes nine such loads cost
`attempt`'s loop a tenth of its time is not known.

**Generality.** The reach is ARM64's. The lesson is about measuring: a change that adds variables to a
compiled unit moves where every later one falls, in code the change does not otherwise touch, and a
construct-level measurement did not show the cost. We measured on ARM64 only.

## 4.10 Other engines, under a rule that V8 decides

From 2026-11-24 the suite also ran on the SpiderMonkey and JavaScriptCore shells, and from the next day
in Chrome, Firefox and Safari, each Scheme measured against itself on V8. On 2026-11-24 ours compiled
took 1.5 to 2.6 times its V8 time on SpiderMonkey outside bignums and strings, where Gambit's JavaScript took 0.91 to
1.54. On JavaScriptCore it was faster than on V8 but for floats, 1.26. "Of the speed our compiled code
has on V8, a part is V8's." <!-- results.md §5.5; compiler_plan_completed.md:139 -->

The project's rule, the user's: "Chrome and V8 decide; Firefox and Safari weigh in but cannot
overrule". A change that slows V8 beyond the noise in any class does not land, one neutral on V8 that
helps the others is taken, and code generated differently per engine is avoided. <!-- method.md §13
--> Three behaviours of the other engines changed the code under that rule.

**JavaScriptCore's size limits.** Placing nested loops inside their procedure cost `fft` 25% on
JavaScriptCore: its `four1` grew to 22,437 bytes of bytecode, past the 10,000 bytes above which
JavaScriptCore does not inline into a function, and `simplex` to 87,230, past the 60,000 above which a
function is not compiled by its top tier at all. `jsc --reportCompileTimes=true` showed both. Leaving
those loops as closures slowed V8 to 0.934 times and still left one of them over JavaScriptCore's
limit. Lifting
such loops to helpers of the unit, which take their free variables as parameters, gained `fft` 1.228
times on JavaScriptCore, 1.012 on V8 and 1.054 on SpiderMonkey, and `simplex` 1.538, 1.176 and 1.184.
<!-- R192, P1.5 --> V8's limit is on the callee's size, JavaScriptCore's here on the caller's: code
shaped to stay under one engine's limit can cross another's.

**SpiderMonkey's `arguments` object.** The shells and browsers had been loading builds as classic
scripts, not strict code. There SpiderMonkey made an `arguments` object on every call for the arity
test, and Firefox spent 70% of `deriv`'s samples making them. Builds are strict now. What is left of
Firefox's gap needs the caller to pass the argument count, which measured 3% on V8 in isolation and
would change every path that calls a raw entry. The user left the convention as it is. <!-- R184;
design.md §35; considered_and_rejected.md §12 -->

**The stack.** The compiled-code stack budget had been 65,536 slots of the emitter's estimate of a
frame, believed to be half of V8's stack. The estimate understates frames, and 65,536 was three
quarters of V8's main thread and more than SpiderMonkey's shell or a Web Worker's stack in Chrome or
Firefox holds: V8's main thread holds 85,914 slots in Node, a Chrome Worker 43,758, SpiderMonkey's shell
56,000. Measuring it is not recursing until the engine stops: a function recursing a few thousand deep
is optimized partway down and its frames shrink, so one function's measure in a Chrome Worker ranged
from 43,700 to 60,600 slots. Two rings of 32 functions, none called more than 261 times where V8
optimizes after 400, give the same depth every time. The budget is now three quarters of the lesser of the two, measured as the
runtime loads, in 1.3 ms in Node. <!-- R190, task 170; results.md §5.2 -->

No engine or browser run was made after the optimization plan began. That plan's three-engine figures
for `fft` and `simplex` are its only ones off V8. <!-- results.md §5.5 -->

## 4.11 What the nine have in common

None is visible in the compiler's IR, and none would have been found by improving it. Each needed the
engine's own instruments: `--trace-turbo-inlining`, `--prof`, `--no-allocation-site-pretenuring`,
`--max-inlined-bytecode-size`, `%HasFastProperties`, clearing type feedback, a second copy of the
runtime, and the disassembly. Five depended on what else the process had done (§4.1, §4.2, §4.3,
§4.7, §4.8), so a benchmark run alone in a fresh process, or for a few thousand iterations, would have
missed them. The V8 posts we cite describe its tiers [@v8-2017-ignition-turbofan;
@swirski2021sparkplug; @verwaest2023maglev; @mercadier2025sea], not these cliffs. Apart from the
closure-count rule [@v8-cl-2680313002], we have not yet searched V8's source and documentation for
prior descriptions. [TODO: check the V8 blog, source and bug tracker for each of §4.1, §4.3, §4.4,
§4.5, §4.7 and §4.8 before claiming any is undocumented.]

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
| the debugging protocol attached | continuations built ahead 3.3x slower in Chrome than in Node | Chrome run with nothing attached |
| builds loaded as sloppy scripts | the shells' and browsers' figures for builds were of sloppy code | a profile in Firefox |
| a heap column read as allocation | `values-pipeline` allocated 2,382 MB before a change and 414 after while the column rose 1.0 to 10.9 MB | an implausible result, counted with `--trace-gc` |
| a benchmark measuring its error path | `symbolic-rewriter` raised and caught an error every iteration; a 4.03x gain on it was void | a profile: 34% making the error object |
| a baseline not the parent's | a change compared with 24.2 ns where its parent measured 15.1; calls through globals 1.08-1.42x slower | the next stocktake, then bisection over eleven commits |
| machine state | load, swap, a build running beside a measurement, a laptop asleep | load recorded per run, `pmset` logs, re-measuring |

<!-- rows: R20; R28; R142; R166, R155; R19; R165; task 80, compiler_plan.md:41; ai_assisted_process.md
§6 (R85, R102, R122); task 151; R184; R206; R208; R212; method.md §12, results.md §7 -->

**Overfitted microbenchmarks.** Before the canonical suite, the project measured itself on eight
programs it had written. They exercised 16 distinct callables against 136 in the repository's own
Scheme test files, and 98.0% of their calls landed on a primitive the compiler inlined, against 34.2%.
The tier's speedup of about 12 times on them was 1.39 times per file, geometric mean, on the test
files. "Every optimization since Stage 0 was chosen by measuring against eight microbenchmarks that I
wrote in Stage 0, so the suite and the optimizations were fitted to each other." <!-- R20 --> The
first attempt at a transfer measurement was itself wrong twice: one version reported the tier 8% slower
than the interpreter, and the next reported a figure 95% of which came from one file. <!-- R21 --> The
five modern programs of December were also written for the purpose, by the project, one or two to a
class, and one of them is the error-path benchmark below. <!-- notes_for_writing.md, threats -->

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
inlined with constants. <!-- R165 --> The same error returned as a ceiling taken under the tier, where
V8 inlined the loop's procedure into its caller, for a change that then gained nothing built ahead.
<!-- R173 -->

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

**The debugging protocol attached.** In the first browser runs, programs with continuations built ahead
measured 3.3 times slower in Chrome than in Node. The browser driver, Puppeteer, enables the DevTools
protocol's `Runtime` domain on every page, and that alone made `ctak` built ahead 3.9 times slower, by
the throw cost of §4.7. In a Chrome with nothing attached, `ctak` built ahead took 29.7 ms and `fibc`
14.1, 0.76 and 0.90 of Node's time. Six programs without continuations timed the same either way, so
the other Chrome cells stood. The browser runs have opened Chrome's pages with nothing attached since.
<!-- task 151; results.md §5.5 -->

**Builds loaded as sloppy scripts.** The shell and browser columns loaded builds as classic scripts,
not strict code, so their figures for builds ahead of time were of code no user would run that way, and
in SpiderMonkey of code that made an `arguments` object on every call (§4.10). Found by profiling
Firefox's allocating programs with Mozilla's symbols. <!-- R184 -->

**A heap column read as allocation.** The modern programs' runner reported a column of heap growth
under the tier, and it was read as what a program allocates. It is the growth of the used heap over
the last timed run, after a collection before the run and none after, so it says when the last
scavenge happened as much as what was allocated. A change that made `values-pipeline` 3.6 times faster
under the tier by allocating less moved the column from 1.0 MB to 10.9. Counted from `--trace-gc`, as
what the scavenges of a long run freed less what a run of none freed, the program had allocated 2,382
MB before the change and 414 MB after. <!-- R206 --> Allocation is counted that way since.

**A benchmark measuring its error path.** `symbolic-rewriter`, one of the modern programs, was taken to
measure `match`, `quasiquote` and `guard`. Every iteration raised an unbound-variable error, which its
`guard` caught: two of its clauses tested in a guard the variables a catamorphism binds, which SRFI 241
binds only after the guard has passed. Its checksum was the number of iterations. A profile under the
tier found 34% of its time making the error object and 23% in the failed lookup. Every earlier figure
for it measured raising and catching an error, among them a 4.03 times gain credited to compiling
`guard`. <!-- R208 -->

**A baseline not the parent's.** A change to how compiled code reads a global was recorded as neutral
on its construct, "24.2 -> 23.9 ns". The next stocktake found calls and fixnums 0.96 to 0.98 of their
time a week before, where every other class had gained. Bisected in copies of the tree at eleven
commits, each timed in turns, it was that change alone: calls through globals 1.08 to 1.42 times
slower, `takl` 0.77 s to 1.10. The construct measured 15.1 to 15.2 ns at the change's parent, so the
24.2 it had been compared with was not its parent's. Why V8 compiles the two forms of the read
differently was not found. <!-- R212 --> A change to how a global is read is now timed against its
parent commit, side by side, and not against a figure recorded earlier. The regression stood for
three days and was undone before the plan's next phase, since its ceilings "would otherwise have been
measured against a baseline 1.08-1.42 times slower". <!-- method.md §14.5; compiler_plan.md:718-719 -->

**Machine state.** Every figure is from one laptop in daily use. The first stocktake ran at a load of
1.5 to 3.5 for most of its run with 5 to 7 GB of swap; programs measured through spikes were measured
again and agreed to within 1 to 8%. In the third, the first pass of `compiler` ran beside Gambit's GCC
build of the same program and every column was 7 to 45% slower, which makes the earlier stocktakes'
`compiler` figures suspect. <!-- results.md §7 --> A multi-hour run was lost when the laptop slept.
<!-- method.md §12 item 9 --> The ninth stocktake ran on mains power and awake throughout, at a load of
1.5 at the median run's end and 2.2 or less for nine runs in ten. Four programs that had run under a
load of 5 to 16 were measured again and came back within 0.2%. Every other Scheme ran within 3% of the
eighth stocktake but Kawa's strings and its one modern fixnum program. <!-- results.md §4, §4.4 --> Some
cells are in one of two V8 states by process, for causes not found, and are read by their samples.
<!-- results.md §7; notes_for_writing.md, threats -->

# 5b. First runs and warmed runs, kept apart

Barrett et al. keep process executions separate from in-process iterations [@barrett2017warmup]. We
learned to do the same.

**What a first run is.** Under the tier, a program's compiling is part of its run. Run once, as a page
runs it, a program of `run_tier.js`'s sets spends 41 to 64% of its time in the tier's hooks, and
generating the resumable forms is 49 to 57% of that, against 16 to 23% for the code that runs. With
none generated (unsound), the programs that neither capture nor recurse past the stack compile 1.6 to
2.0 times faster and run 1.11 to 1.44 times faster in all. <!-- R167 --> The evaluator is 2 to 16% of
a first run. <!-- task 140 --> Under the tier, the compiler's own speed is part of a short program's
run time. Making the resumable forms only when first needed later gained those sets 1.06 to 1.18 times.
<!-- task 143 -->

**What the stocktake measures.** Calibrated, warmed medians: each column's count is raised until a run
takes about a second, and the cell is the median of its samples. <!-- results.md §1.5 --> Calibration
divides any fixed cost per run, such as the tier's compiling or V8 warming a large program, by a
different count in each column.

**What happens when they are confused.** Two stocktakes found the `compiler` program 2.55 to 2.64
times slower an iteration under the tier than compiled up front, and a third 2.49 times. At equal
counts, the two take the same time an iteration once warm, 4.96 and 4.95 ms. What differs is a fixed
part of each run, 0.41 s under the tier and 0.22 up front. The stocktake calibrated 28 iterations under
the tier and 94 up front, and divided that fixed part by each. At 28 iterations each, the tier takes
1.52 times as long; at 200, 1.16. <!-- R166 --> The same error made `sjscompiler` look 1.12 times
slower built ahead of time than compiled up front, 73.3 ms against 65.2, when at equal counts it is
faster at every count, 1.15 times past the first iteration (35.7 against 40.9 ms). Its first iteration
takes 217 ms in both configurations. The same first iteration had put the compiler at 4.9 times Chez's
time where an iteration past the first is 3.1. <!-- R155 --> The ninth stocktake still reports these
two programs at calibrated counts: under the tier, `compiler` 1.47 times up front an iteration and
`sjscompiler` 1.24. <!-- results.md §4.6 -->

**The rule.** Report first runs and warmed iterations separately, and compare two configurations at
equal counts, or by the cost of an iteration past the first.

# 6. Discussion

**What generalizes.** Seven of the nine behaviours concern code shapes or habits any compile-to-JavaScript
compiler has: guarded loops with exits (§4.1), records allocated by object literals (§4.3), objects
read on every call (§4.4), fast paths with out-of-line slow paths (§4.5), procedures near an inlining
limit (§4.6), control transfer by exception (§4.7) and helpers shared by unrelated callers (§4.8). The
other two concern any system that instantiates compiled code more than once per process (§4.2) and
the layout of a unit's variables on ARM64 (§4.9). The ceilings are more specific. They say that on V8,
for this compiler's calling protocol, the call path was not where the time was. A compiler whose calls
cost more to begin with may find more to remove; that is a guess, not a measurement.

**What is specific to Scheme.** The continuation machinery (resumable twins, saved frames, the test
after each call) and the numeric tower (the guards and tests on arithmetic) produced several of the
shapes above. The pretenuring of §4.3 arose because saved frames were still held when scavenges came
<!-- R164 -->, and a language without first-class continuations would not make those frames. The throw
of §4.7 met us because Scheme's escapes are frequent in some programs: `fibc` takes 21,890 an
iteration. <!-- R217 -->

**A plan's estimates as hypotheses.** The plan of December gave an estimated gain for each milestone
and called the estimates hypotheses. Read as a list of beliefs, each judged by what was measured, its
text holds 28 beliefs a measurement contradicted, 15 that held in direction and 6 that held in part or
were not tested. <!-- method.md §14.4; the list: sources/plan_beliefs.md --> [TODO: publish the belief-by-belief
list (../sources/plan_beliefs.md) with the artifact, or drop the count.]
Where the plan named a gain and the thing was built, the built gain was smaller: a construct estimated
at about 3 times measured 1.29, 1.02 and 0.97 times, and the float milestone's own hand ceilings of 4.9,
8.7 and 4.3 times were built as 4.43, 5.72 and 3.45. <!-- method.md §14.4 --> Its diagnosis, that the
distance from native compilers came from compiling one procedure at a time without whole-unit
simplification, contification or effect analysis, was contradicted for each of the three (Table 1b).
The distance that closed closed by other means: escapes returned rather than captured, raw doubles
across procedures, library procedures written at the call site, and the one boolean.
<!-- method.md §14.4; considered_and_rejected.md §11 --> Two milestones were closed at their gate with
nothing built, and in most of the others the gate changed what was built (Table 1b). The gates'
ceilings were themselves wrong twice (§3.3).

**Engine-specificity.** Every number in §3 and §4.1 to §4.9 is V8's, in one version, and this is the
main threat to every claim here. The other engines' runs showed that a part of our compiled code's
speed is V8's (§4.10), and that a change shaped for V8 can cross another engine's limit. The
reproductions of §4 have not been run on SpiderMonkey or JavaScriptCore. [TODO: run each reproduction
on SpiderMonkey and JavaScriptCore before submission, or state that we did not.]

**The method's cost.** A stocktake takes "five hours or so" on a quiet machine, and the first needed
three rounds of re-measuring. Raw run records were not kept between 2026-09-19 and 2026-10-12; the
figures of those weeks survive only as numbers quoted in documents. <!-- method.md §12 items 9, 10 -->
The ninth took four hours and forty minutes. <!-- results.md §4 -->

# 7. Related work

**Benchmarking methodology on VMs.** Barrett et al. [@barrett2017warmup] separated process executions
from in-process iterations and reported both, with threats to validity and suggestions for the
community, which our §7b and §7c borrow. Our §5b is a small instance of their concern, and the throw
cost of §4.7, which changes after about 200,000 throws, is another. Our suite is the
`ecraven/r7rs-benchmarks` collection [@ecraven-r7rs-benchmarks], descended from Larceny's benchmarks
[@larceny] and Gabriel's [@gabriel1985performance]. Class figures are geometric means, which rank two
implementations the same whichever is divided by the other [@fleming1986lie].

**V8's descriptions of itself.** The V8 team has described its tiers: Ignition and TurboFan
[@v8-2017-ignition-turbofan], Sparkplug [@swirski2021sparkplug], Maglev [@verwaest2023maglev] and the
move away from the sea of nodes [@mercadier2025sea]. The closure-count rule behind §4.2 is in a V8 code
review [@v8-cl-2680313002].

**Type tests.** Lazy basic block versioning [@chevalierboisvert2015simple;
@chevalierboisvert2016interprocedural], its Scheme form [@saleil2015type] and its static form
[@melancon2024static] are the standard answer to dynamic type tests. On V8 we did not need them,
because the engine already specialized our tests once they were in a form it could type (§3.2).

**The optimizations the gates closed.** Contification by dominators [@fluet2001contification], tail
modulo cons [@bour2021tmc; @allain2025tmc], decision trees for pattern matching
[@maranget2008compiling], multiple values in registers [@ashley1994efficient] and summaries across
libraries, whose documented precedent is Chez Scheme's cross-library optimization [@chez-csug-cp0],
are sound techniques with their own measured benefits. Our results say only that on V8, for these
programs and this compiler, the gate's ceiling did not justify them. Procedures with an entry per
arity descend from Dybvig and Hieb [@dybvig1990variable]. The inlining that paid is named after Chez
Scheme's cp0 [@waddell1997fast], though it rewrites library procedures only.

**Compile-to-JavaScript systems.** Thivierge and Feeley compared approaches to tail calls and
continuations on V8 [@thivierge2012efficient], Stopify measured the cost of making JavaScript
resumable [@baxter2018stopify], and js_of_ocaml described a direct-style compiler from OCaml bytecode
[@vouillon2014jsoo]. Serrano and Findler compared WebAssembly backends for managed languages, Scheme
among them [@serrano2025wasm]. Poirier, Rohou and Serrano reported a negative result on optimizing
inline caches, and our research questions are theirs [@poirier2025falselead]. [TODO: check whether any
of these report engine behaviours like those of §4.]

# 7b. Threats to validity

- One engine, one version, for the diagnoses. V8 in Node v24.11.1. The other engines were measured
  before the optimization plan and not since (§4.10). Chrome against Node already differed by 1.4 to
  3.2 times on some programs. <!-- results.md §5.5, §7 -->
- One machine, loaded at times. One Apple M1 Pro laptop in daily use (§5). §4.9 is ARM64's.
- Kernels. The canonical programs are kernels. Three classes rest on two to four programs, and the
  continuation class on three. <!-- results.md §7 --> The broader sets are small: 23 corpus test
  programs and three synthetic page programs. <!-- method.md §12 item 11 --> The five modern programs
  were written by the project for its plan, one or two to a class.
- Ceilings measure an upper bound only, and only of what they remove. A low ceiling rules an idea out;
  a high one does not forecast the sound version, and one that removes what the sound version must keep
  bounds nothing (§3.3).
- Two kinds of figure. Per-milestone figures from `run_fast.js` are at equal counts on a subset, and
  are not stocktake figures. <!-- results.md §7 -->
- Cells in two states. Some programs run in one of two V8 states by process, causes unknown, and a
  class of three programs moves with one of them. <!-- results.md §7 -->
- Effects measured on the programs that showed them. Each engine behaviour was diagnosed on the
  program where it appeared (`sumfp`, `sjscompiler`, `ctak`, `nboyer`, `sum`, `fibc`, `puzzle`,
  `triangl`), and its remedy was measured on the suite. We have not measured how often each shape
  occurs in other code.

# 7c. Suggestions for the community

1. Measure an unsound ceiling before designing. It is cheap, and most of ours said no. Check that it
   leaves out nothing the sound version must keep.
2. Compare two copies alike but for the change, never a copy against the working tree, and a change
   against its parent commit, never against a figure recorded earlier.
3. Equalize counts across configurations, or compare the cost of an iteration past the first.
4. Check every program's answer before keeping its time, and profile a new benchmark once before
   trusting it. An unsound switch that breaks a program is a finding. As the bake-off's runner puts
   it, "a fast wrong compiler is not a data point". <!-- method.md §3, experiments/stage2a/run.js:4-7;
   R208 -->
5. Count allocation from the collector's trace, not from a heap figure. <!-- R206 -->
6. Run browser measurements with no debugging protocol attached to the page. <!-- task 151 -->
7. Keep the raw run records from the first day.

# 8. Conclusion

On V8, for this compiler, the optimizations a textbook ranks first were mostly not worth building, and
the engine's own behaviours and our own measuring errors decided more. The checklist:

1. Write the belief down before measuring it.
2. Measure an unsound ceiling, then a profile, then two copies side by side.
3. Compare configurations at equal counts, and first runs apart from warmed ones.
4. Look for the engine's cliffs in its own traces, inside a process that has run other code, for longer
   than a microbenchmark runs.
5. Keep the falsified beliefs.
