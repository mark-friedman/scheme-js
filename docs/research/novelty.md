# What may be new

The candidate contributions of Scheme-JS's compiler, each held against the prior work in
[related_work.md](related_work.md) and against the code that implements it. This file is written to
keep a paper honest: it says what is **not** new as plainly as what may be.

**How to read an entry.**

- **Claim:** what could be said, in one sentence.
- **In the code:** where it is implemented. Each pointer was read for this file.
- **Evidence:** the measurement or test that supports it.
- **Prior art:** the nearest prior work, from the verification of 2026-11-06
  ([sources/verification_continuations_and_js.md](sources/verification_continuations_and_js.md)).
- **What is new:** what remains after the prior art.
- **Confidence:**
  - *high*: the claim is about our own measurements, or no prior art turned up in a targeted search;
  - *medium*: a targeted search found close neighbours but not this;
  - *low*: plausible, but the literature was not searched for it specifically.
- **Say it as:** a suggested phrasing.

Every claim is "to our knowledge". The search behind them is described in
[related_work.md](related_work.md) §3 and its limits at the end of the verification report. It did not
cover, among others, Loitsch's 2009 thesis, Tao's 2001 thesis, Pyret's compiler output, C# async's
state machines in full, or GraalVM's continuations.

**Snapshot.** Brought to HEAD `224bf8b`, 2026-12-08. §1–§10 were written at `4f6d37d` (2026-10-18);
their code pointers were re-read and updated on 2026-12-08, and claims the later work changed are
revised in place. §11–§15 are the candidates from the optimizer arc of 2026-12-03 to 2026-12-07
(milestones P0.1–P7.2 of [../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md)). Their
prior-art searches were made on 2026-12-08 and are narrower than the verification of 2026-11-06: each
entry lists what was checked.

---

## Not new, and not to be claimed

These are central to the design, and each has clear prior art. Present them as the design's
foundations, with citations:

| element | prior art |
|---|---|
| Keeping the native stack so debuggers and profilers see the program | Pettyjohn et al. 2005, §1 and §6 |
| Signalling a capture by returning a sentinel, not by throwing | Marshall 2009; proposed by Loitsch 2007 (footnote 3); used since in Skulpt, Kotlin coroutines and Stopify |
| Lazy capture on the native stack (frames saved only when a capture unwinds) | Sekiguchi et al. 2001, Tao 2001, Pettyjohn et al. 2005, Loitsch 2007, Stopify 2018 |
| Separate re-entry code for each procedure | proposed by Loitsch 2007 §4.3; per call site in Pettyjohn et al.; a CPS twin in js_of_ocaml's double translation |
| Tail calls made directly while there is stack room, then trampolined | Schinz and Odersky 2001; Gambit-JS's branch-destination calls; js_of_ocaml's `tc_depth` |
| Moving frames off the JavaScript stack when it gets deep | Pyret; Stopify's deep stacks; natively, Clinger, Hartheimer and Ost 1999 |
| Assignment conversion; flat closures from factories ("lambda lifting"); `letrec` recovered as a fix form | Orbit, Dybvig 1987, Cardelli 1984; Waddell, Sarkar and Dybvig 2005 |
| Equality on trees then graphs | Adams and Dybvig 2008 |
| A permanent interpreter beneath a compiler tier | common practice: Gambit's interpreter and compiler; every JavaScript engine's tiers |
| Deoptimizing compiled code for the debugger | Hölzle, Chambers and Ungar 1992 |
| A self-hosted Scheme compiler | most Schemes: Gambit, Chez, Guile, Racket, CHICKEN, Scheme2Js, Spock |
| Closed-world assumptions for a unit that imports | Gambit's `block` and `standard-bindings`; Racket modules; Chez top-level programs |
| *Added 2026-12-08, from the optimizer arc:* | |
| A body's lambda definitions bound as `letrec` groups, one per strongly connected component (P4.1) | Ghuloum and Dybvig 2009, "Fixing Letrec (reloaded)", which partitions by Tarjan's algorithm; Waddell, Sarkar and Dybvig 2005 for the simple/lambda classes. At `224bf8b` the code cites the 2005 paper only; an uncommitted edit of 2026-12-08 adds the 2009 one ([bibliography.md](bibliography.md)) |
| `call-with-values` of two lambdas run where the call is, nothing allocated (P4.2) | Ashley and Dybvig 1994 §3.1 |
| `case` as a `switch` on a code point or small integer, symbols through a map to a clause index (P2.4) | Clinger 2006, three-level dispatch |
| Iterative `force` relinking a shared box, for `delay-force` in bounded space (P1.3) | SRFI 45 (van Tonder 2004) |
| Library higher-order procedures given a lambda rewritten as loops before compiling (P5.1) | Chez Scheme's `cp0`, which does so at optimize level 3 (§13 below) |
| Variables addressed by depth and slot in an interpreter (P7.2) | Dybvig 1987 §3.5, and interpreters generally |
| Floating-point values held unboxed between operations | Chez Scheme's local unboxing of floating-point operations (release notes 9.9.9 §2.3, the same text in the 10.0 notes §2.4, `chez-release-notes-v10`); unboxed floats in ML compilers (Leroy's POPL 1992 paper, named from memory, not verified here); JIT compilers' speculation generally. §14 below is about what is particular here |

---

## 1. Convention B as a whole, in a Scheme→JavaScript compiler — medium

**Claim.** One compiler combines all of the following:

- non-tail calls as native JavaScript calls, so one live Scheme frame is one JavaScript frame that
  DevTools shows;
- lazy multi-shot `call/cc`, signalled by a sentinel returned through every compiled frame;
- re-entry through a separate state-machine copy of each procedure;
- bounded direct tail calls;
- deep frames moved to an interpreter's heap stack;
- source procedures that are plain JavaScript functions;
- a full R7RS numeric tower;
- an interpreter tier beneath the compiler.

**In the code:**

- [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L1), header: the two forms and the
  sentinel;
- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L1), header: the
  four-step capture protocol;
- [../../src/core/interpreter/frames.js](../../src/core/interpreter/frames.js#L1371): `MovedFrames`;
- [design.md](design.md) §3–§8.

**Evidence:**

- the Stage 2a bake-off (R10–R14);
- the canonical suite and the corpus run under every tier ([results.md](results.md));
- multi-shot programs (`btsearch`, `threads`) correct under every configuration.

**Prior art.** Every element separately, as in the table above. The closest single system is Stopify,
which has the native stack, lazy capture, deep stacks and source maps. It differs in four ways:

- it signals by a global flag;
  - *Revised 2026-12-08:* this difference has narrowed. Since P5.3 (2026-12-06) a call site here tests
    one boolean on the stack's record, `compiledStack.unsettled`, before it looks at what its callee
    returned, which is close to Stopify's test of a mode flag after each call. The sentinel is still
    what every frame returns, and the boolean also covers pending tail calls (§12);
- it re-enters through restore branches in the one body;
- it resumes deep stacks as its own continuation;
- it is a general JavaScript-to-JavaScript pass, not a Scheme compiler with an interpreter tier.

**What is new.** The combination. No system found has the returned sentinel, the separate
whole-procedure twin, multi-shot `call/cc` and migration into an interpreter's stack together.

**Say it as:** "To our knowledge, Scheme-JS is the first Scheme-to-JavaScript compiler to combine
native-stack calls, which keep the Scheme stack visible to the browser's own debugger, with full
multi-shot continuations captured lazily by a returned sentinel, as in Marshall's interpreter, and
re-entered through a separate resumable form of each procedure."

## 2. The bake-off result: on V8, the native stack beat the explicit stack overall — high

**Claim.** Two prototypes were built from one front end and measured on the same eight programs.
Native-stack calls with sentinel capture (B) ran faster overall than Gambit-JS's explicit frame stack
(A): 17.5 times the interpreter in geometric mean, against 13.0, and up to 3.3 times faster on the
normal path. A was faster only on capture-heavy programs, by 1.2–1.5 times. B also showed 13 Scheme
frames on the JavaScript stack for a 12-deep recursion, where A showed 1.

**In the code:** [../../experiments/stage2a/](../../experiments/stage2a/) (`backend_a.js`,
`backend_b.js`, `backend_b_resume.js`, `summary.js`).

**Evidence:** R10 (timings, median of 7), R11 (stack shape), R12 (code size: B 4.09 times A), R13 (where
each pays for re-entry). Re-measured 2026-11-07 at the bake-off's commit (`e62530a`) in 20 separate
processes ([bakeoff-variance-2026-11-07.md](../../benchmarks/results/bakeoff-variance-2026-11-07.md)): A 13.0x (12.6–13.2 across processes, 95% interval of the median 12.9–13.0), B 17.7x
(17.3–18.0; 17.6–17.7), B over A 1.33–1.40 process by process, every program on the same side as in
R10.

**Prior art:**

- Thivierge and Feeley chose the explicit stack and measured it against Scheme2Js's exception-based
  native stack, not against a sentinel-based one.
- Marshall measured the sentinel in an interpreter on the CLR, not against a compiled explicit stack.
- Stopify measured its strategies against each other, not against an explicit stack.

**What is new.** A head-to-head of the two designs on a modern JIT. It reverses the expectation the
project began with: the plan expected to trade speed for debuggability.

**Caveats.**

- Prototypes, not the final compiler.
- Eight small programs at `quick` sizes.
- One engine (V8, 2026), one machine.
- Variance is now measured (above); larger sizes are not.

**Say it as:** "On V8, the native-stack design was faster than the explicit-stack design overall,
losing only on capture-heavy programs. Debuggability cost no speed."

## 3. The whole-procedure resumable twin, built and measured — medium

**Claim.** Each procedure is emitted twice by one emitter with a mode:

- a straight-line fast form with no restore code, which on a capture saves its live locals to a frame
  made by a per-shape constructor and returns the sentinel;
- a state-machine twin, `name$r($pc, $f, $r)`, that resumes at any suspension point.

Both forms allocate names in the same order, so the frame the fast form fills is the frame the twin
reads.

**In the code:**

- [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L1), header, and the mode-driven emitter;
- [../../src/compiler/liveness.scm](../../src/compiler/liveness.scm#L1): liveness over the twin's
  statements as data, as SRFI 151 bit sets;
- [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L681): frame constructors (`frame-constructor`).

**Evidence of the cost:**

- 4.09 times the code of the explicit-stack prototype (R12);
- about half the generated code today (R132);
- generating twins is about half of compiling under the tier (R167);
- liveness took frame literals from 57% of generated code down, and the corpus from 12.75 to 5.93 MB
  (task 14).

**Evidence of the benefit:** the fast form is the code the normal path runs, and B's normal path won
the bake-off (§2).

**Prior art:**

- Loitsch 2007 §4.3 proposed exactly this: a version of each function without restoration code, with
  the full version used only to restore. He measured about 2 times on `tak` and did not build it,
  fearing code growth.
- js_of_ocaml's double translation keeps a direct and a CPS version.
- Pettyjohn et al. re-enter through per-call-site fragments.

**What is new:**

- Loitsch's proposal built, for multi-shot `call/cc`, as a state machine re-entered from saved frames;
- liveness computed over the twin's own statements, since temporaries the IR does not name can be live
  across a capture;
- its costs measured over a whole system.

**Say it as:** "We implement the two-version scheme Loitsch proposed but did not build, and measure what
it costs: about half the generated code, and half the compile time under the tier."

## 4. Compiled frames migrated into the interpreter's own frame stack — medium-high

**Claim.** When the JavaScript stack nears its limit, a compiled procedure entered without room
records itself as a pending call and returns the sentinel. The capture protocol then moves every
compiled frame beneath it into the interpreter's heap stack, as one linked `MovedFrames`, and each frame
later finishes in its twin.

- **Room is a budget of estimated slots,** stored before each call and shared by a segment, not a
  depth counter. *Revised 2026-12-08:* since task 170 the budget is not a fixed 65,536 but measured
  as the runtime loads, by two recursions shaped as compiled procedures, at three quarters of the
  lesser depth (64,422 slots in Node, 32,818 in a Chrome Worker), because the frame estimate
  understates each engine's frames (R190).
- **Alternating tiers stay deep.** A nested interpreter run continues its caller's segment, so
  recursion that alternates between tiers reaches 100,000 levels.

**In the code:**

- [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L622): frame size and room (`depth-entry`);
- [../../src/compiler/runtime.js](../../src/compiler/runtime.js#L1422): `R.flush`;
- [../../src/core/interpreter/frames.js](../../src/core/interpreter/frames.js#L1371): `MovedFrames`;
- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L250): the limit and
  segments.

**Evidence:**

- R74: compiled code overflowed at about 5,900 levels before the move.
- R75: room-not-depth costs 1–4% against 5–12%, and moving frames one at a time ran out of memory.
- Compiled `map` with an interpreted procedure runs 100,000 elements in 110 ms and a million in 0.8 s,
  where the interpreter takes 4.5 s (for the million, as design.md's wording most likely means) ([design.md](design.md) §7).

**Prior art.** Pyret and Stopify move frames off the JavaScript stack, but resume them as compiled
code. Natively, Clinger, Hartheimer and Ost describe stack overflow into the heap.

**What is new.** The frames go into an **interpreter's** frame stack, using the same protocol as a
capture, so one mechanism serves both continuations and deep recursion.

**Say it as:** "Deep recursion reuses the capture protocol: compiled frames that would overflow the
JavaScript stack are moved into the interpreter's own stack and resumed from there."

## 5. Interpreted and compiled frames alternating inside one multi-shot continuation — medium

**Claim.**

- **Capture.** A capture can pass through any number of alternations of compiled code and nested
  interpreter runs. Each run that compiled code called adds its frames and passes the sentinel on, and
  the first run that cannot pass it on stacks everything in order.
- **Re-entry.** Invoking the continuation runs interpreter frames and `CompiledFrame`s (twins) in one
  stack.
- **JavaScript callers.** A JavaScript caller that is not compiled code bounds the capture, which then
  works as an escape, exactly as with no compiled code at all.

**In the code:**

- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L1), header, step 4;
- `Interpreter.unwindsOut` in [../../src/core/interpreter/interpreter.js](../../src/core/interpreter/interpreter.js#L294);
- `completeCapture` in `unwind.js`.

**Evidence:**

- Task 30 removed the refusal past one boundary, which was reachable with no user code compiled: an
  interpreted procedure passed to the compiled `for-each`.
- Each tier test file runs twice, interpreted and under the tier, and a differential fuzzer found an
  error in the resume context ([design.md](design.md) §6, §25).

**Prior art.**

- Gambit's interpreter and compiled code share one continuation representation, natively and in
  Gambit-JS, but there the frames are explicit in both.
- No JavaScript system was found that mixes native-stack compiled frames and interpreter frames in one
  multi-shot continuation.

**Say it as:** "A continuation may span any number of alternations between interpreted and compiled
code; compiled frames join the interpreter's frame stack only when a capture or a deep stack requires
it."

## 6. Switching a procedure back by its ratio of resumes to saves — medium-low

**Claim.** Procedures that capture are compiled by default. The runtime counts each procedure's saved
and resumed frames. Once resumes reach both 1,024 and four times the saves, the procedure is switched
back to its interpreted closure for good, because re-entered (backtracking) code runs faster
interpreted than through repeated resumes. The compiler's Scheme is asked only at the resumes where the
answer could change.

**In the code:**

- [../../src/compiler/tier.scm](../../src/compiler/tier.scm#L484): `re-entered?`,
  `next-resume-to-ask`, `note-resume`;
- `reify` and `noteResume` in [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L149).

**Evidence:**

- Declining every capturing procedure statically won on 3 programs and lost on 5, by up to 21 times
  (R90).
- The thresholds come from the programs: `btsearch` resumes each frame 200 times; the programs where
  compiling pays, once.
- Asking at every resume cost `ctak` 9%.

**Prior art.** Adaptive deoptimization in JIT compilers in general. No system was found that chooses
the tier of a procedure by how its continuation frames are re-entered. This was not searched as
specifically as §1–§5.

**Say it as:** "Whether compiling a capturing procedure pays is decided at run time, from how often its
saved frames are resumed against how often they are saved."

## 7. Running compiled code as its closures where it is debugged, without on-stack replacement — low as an idea, medium as a mechanism

**Claim.**

- **What switches.** While a program is debugged, each procedure that holds a breakpoint runs as its
  interpreted closure, and every procedure does while a step is in progress or the program is paused.
  The closure object is switched in place, so every holder of it sees the change: identity is preserved.
- **Pausing in a nested run.** A breakpoint hit in an interpreted callback beneath a compiled library
  procedure (`map`) pauses where it is hit. The compiled frames beneath the synchronous nested run are
  moved to the heap, and the step is taken again by the asynchronous run.
- **Cost.** A program with one breakpoint runs in 0.15 s, against 1.6 s when the whole program was
  switched.

**In the code:**

- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L469):
  `beginStepAgain`;
- `interpret-compiled-over!` in `src/core/scheme/library_system.scm`;
- [design.md](design.md) §22, [../compiler_design.md](../compiler_design.md), *Running compiled code as
  its closures where it is debugged*.

**Prior art.** Hölzle, Chambers and Ungar 1992 deoptimize for the debugger. The idea is theirs.

**What is new.** The mechanism is particular to this design: per-procedure, at the next call, no
on-stack replacement, and the capture protocol's frame move reused to let a synchronous nested run
pause.

**Say it as:** "As in Self's dynamic deoptimization, debugged code runs unoptimized; here, the switch is
per procedure and per closure, with no on-stack replacement, and pausing inside a nested run reuses the
continuation machinery."

## 8. The engineering findings about V8 — high, as results

These are not novel techniques. They are measured, reproducible facts about compiling a dynamic
language to V8, each found by a falsified belief, and useful to anyone building such a compiler
([influences.md](influences.md) §5; [results.md](results.md)):

- **OSR exits (R120).** A call or box in a never-taken branch of a hot loop slows the loop about 7
  times.
- **TurboFan's inlining budget (R154).** It refuses nearly every procedure a program spends its time in.
  Allowing it changed little.
- **Function context specialization (R163, task 137).** A library procedure made three times, in three
  registries, ran slower than one made once.
- **Allocation-site pretenuring (R164).** It made frames built by object literals slower than frames
  built by constructors.
- **Slow-path calls in a loop (R165).** They keep TurboFan from compiling it as plain JavaScript.
- **Ceilings measured before designs** (task 138: 1.03 times; task 139: 1.08; R153: 1.31 at most), and
  ideas not built because of them.
- *Added 2026-12-08:* the findings from tasks 145–185 and the optimizer arc, on V8 and on the other
  engines, are in §15.

**Say it as:** a section of measured lessons, each with its finding number.

## 9. Smaller design points that may be new — low

These need a specific literature search before any claim:

- **Exact integers as plain JavaScript numbers, only integral inexacts boxed** (task 43,
  `src/core/interpreter/number_representation.js`). An inexact real with a non-integral value is a plain
  number, so most float code allocates nothing, while exact 1 and inexact 1.0 stay distinguishable.
  - Gambit-JS keeps fixnums as numbers and *all* flonums as objects.
  - Scheme2Js and Spock have only JavaScript numbers.
- **Closed or open decided by whether a program begins with import declarations,** with a cell per
  primitive name kept intact by the interpreter, so a guard is one load. Code falls back to interpreted
  closures when the debugger assigns an import (task 123).
- **A speculative raw-double copy of a loop** that falls back mid-loop (`emit-loop-copy!` in
  `src/compiler/emit.scm`, line 4099 at `224bf8b`). Since 2026-12-06 it is one of a family, with entries
  on raw doubles for whole procedures, complex numbers as pairs of doubles, and vector-writing loops
  that read first: see §14.
- **ECMA-426 source-map scopes written for compiled Scheme** so DevTools shows Scheme's variables. Since
  task 144 (2026-11-07) the compiler writes the current draft (`scopes` per source, `ranges` apart), and
  Chrome 157's Scope pane shows Scheme's names and scopes with the browser feature
  `DevToolsSourceMapScopesInSourcesPanel` on, off by default ([bibliography.md](bibliography.md),
  correction 12).
- **The compiler's own tier policies written in Scheme,** called by the JavaScript evaluator through
  public interop, so the compiler is its own benchmark. As `sjscompiler` it runs at 3.1 times Chez's
  time per iteration compiled up front, and 2.7 times built ahead of time (R155, 2026-10; `sjscompiler`
  is each commit's own compiler, so the figure is not comparable across dates).

## 10. Process contributions — not research novelty, but publishable

A month-long, AI-assisted build of a self-hosted compiler, with the record kept to make it checkable
(as of 2026-12-08 the work has run eleven weeks, 2026-09-18 to 2026-12-08):

- an append-only log of beliefs that turned out false, each with its measurement: 167 at the snapshot,
  223 (R1–R223) by 2026-12-08;
- an externally written optimization plan (2026-12-03) executed as a set of hypotheses, each
  milestone gated by a hand-built ceiling: of its beliefs, counted for this dossier, 28 were
  contradicted by a measurement and 15 held ([considered_and_rejected.md](considered_and_rejected.md)
  §11);
- faithful plain-JavaScript translations of 44 benchmark programs, written to stated rules and each
  reviewed by a second agent, used as per-program ceilings (`benchmarks/r7rs/plain_js/README.md`);
- a plan that ranks work only by cited evidence;
- ceilings measured before designs;
- two step-back assessments, the first written by a different model from the one doing the work;
- a Scheme-first rule enforced by a hook and an audit.

See [method.md](method.md) and [ai_assisted_process.md](ai_assisted_process.md). This is an experience
report, and its claims are about what happened, not about what is new.

---

*§11–§15 were added on 2026-12-08, from the optimizer arc of 2026-12-03 to 2026-12-07. Their searches
were made that day. Each was narrower than the verification of 2026-11-06, and each entry says what
was checked.*

## 11. Escape-only `call/cc` compiled as a region, the escape returned rather than thrown — medium as a mechanism, low-medium as an idea

**Claim.** A site `(call/cc (lambda (k) body))` whose `k` is only ever called within the call's
extent is compiled as a region, not a capture:

- **The analysis.** It is a region when every use of `k` is a call, or is an argument for an
  escape-only parameter of one of the unit's procedures (a fixpoint, as with `fibc`'s `c` passed
  through `addc`). The use must also be reached only through lambdas that run within the extent:
  receivers of `call/cc` inside it, `with-exception-handler`'s handler and thunk, and
  `dynamic-wind`'s thunks.
- **The escape.** `(k v)` goes back to the region's winds and handlers, records its token and value,
  and returns the unwind sentinel. Each compiled frame it passes through hands the sentinel on without
  saving itself, and the region's own frame takes it. No frame is saved and none is resumed.
- **The heap case.** A region that a capture or a move has saved to the heap is a frame of its own
  there, found by its token.
- **Crossing other JavaScript.** Where JavaScript that is not compiled code lies between the escape
  and its region, the escape is thrown past it.
- **`guard`.** Because `guard` is `call/cc` around `with-exception-handler`, a `guard` becomes a
  region too, without any change to its R7RS expansion.

**In the code:**

- [../../src/compiler/escape.scm](../../src/compiler/escape.scm#L1), header (lines 1–38):
  `escape-only-parameter?` (line 318) and `escape-sites` (line 445);
- [../../src/compiler/ir.scm](../../src/compiler/ir.scm#L1038): `lower-call-cc`;
- [../../src/compiler/runtime.js](../../src/compiler/runtime.js#L1285): `callWithEscape`, then
  `settleRegion` and `raisedInRegion`;
- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L1075): the escape
  section, `EscapeToken`, `takeEscape`, `saveRegion`, `EscapeJump` and `beneathRegion`.

**Evidence** (P6.2; R217–R219; built ahead, A-B-B-A):

- **Programs.** `fibc` ran 9.84x faster and `ctak` 2.44x; `puzzle` 1.11x and `symbolic-rewriter`
  1.05x. Under the tier, `fibc` ran 9.47x faster and `ctak` 2.19x.
- **Codegen benchmark.**
  - A `guard` whose body returns: 1.72x faster.
  - One that raises: 8.41x faster.
  - One entered 20 calls deep: 3.88x faster.
  - An `async-lambda` with no wait: 4.99x faster.
- **The throw design, measured by hand before anything was built (R217).** `(k v)` as a JavaScript
  `throw` caught by a `try` made `fibc` 8 times *slower*. Each escape cost 840 ns, rising to 4,280 ns
  after the first 200,000.
- **The return design, by hand.** `fibc` ran 14x faster and `ctak` 18x faster.
- **What separates the hand figures from the built ones.** The built `ctak` is below its ceiling
  because R7RS calls a receiver in tail position. A site whose receiver ends in a call stays a capture
  (R219, task 184). For `fibc`, the difference between 9.84x and the hand-built 14x was not measured
  apart.

**Prior art, and what was checked:**

- **Escape forms the programmer chooses:** Racket's and Guile's `call/ec`, Bigloo's `bind-exit`, and
  Common Lisp's `block` and `return-from`. Here the programmer writes `call/cc` and the compiler
  decides.
- **One-shot continuations.** Bruggeman, Waddell and Dybvig 1996 (`bruggeman1996oneshot`), Chez
  Scheme's `call/1cc`. These too are chosen by the programmer, and are a cheaper capture, not a
  capture avoided. The optimizer plan cited this paper for P6.2. The code does not, and the mechanism
  built is not theirs.
- **Chez Scheme's compiler**, read from GitHub on 2026-12-08:
  - `cp0.ss` (`define-inline 2 (call/cc call/1cc call-with-current-continuation)`) drops a `call/cc`
    whose receiver never refers to its continuation.
  - `cpnanopass.ss` compiles `(call/cc (lambda (k) ...))` in tail position as `continuation-get`.
  - No analysis of escape-only use was found in the parts read. Capture is cheap there anyway,
    because the stack is segmented (Hieb, Dybvig and Bruggeman 1990).
- **Vardoulakis and Shivers**, "Pushdown Flow Analysis of First-Class Control", ICFP 2011,
  doi:10.1145/2034773.2034785. It analyses CFA2 with `call/cc` and names, among its applications,
  that continuations which "may not escape upward" need not copy the stack to the heap. It is an
  analysis, with no compiler that uses it. It is not yet in [references.bib](references.bib).
- **Not checked:** Orbit's escape analysis (Kranz's 1988 thesis; its contents were not read), Gambit,
  Larceny and MIT Scheme.

**What is new.** The idea of compiling a non-escaping `call/cc` without a capture is named in
Vardoulakis and Shivers' list of applications, and may well be older than that. What may be
particular here:

- the mechanism on a JavaScript host: the escape returns through the same sentinel and call-site
  test that a capture uses, so it costs the call sites nothing they did not already pay;
- a region that can itself be saved to the heap by a multi-shot capture, and still be found by its
  token;
- the escape thrown only across JavaScript that is not compiled code;
- the measured reason to return rather than throw (§15).

**Say it as:** "A `call/cc` whose continuation is only called within its extent is compiled as a
region. Its escape returns the same sentinel a capture does, which every compiled frame passes on, so
`guard` and early exits cost no capture. On V8, a `throw` would have cost more than the capture it
replaced."

## 12. One boolean on the stack's record, tested at every call site, for every answer other than a value — low as a technique, high as a measurement

**Claim.** A callee may answer with something other than a value: a pending tail call it had no room
to make, a primitive's pending call, or the unwind sentinel. Whatever produces such an answer sets
one boolean, `compiledStack.unsettled`. A call site tests that boolean, and looks at the value only
when it is set. Before, each call site tested the value itself: its class (`instanceof TailCall`) and
against the sentinel.

**In the code:**

- `settle-call!` in [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L2724), whose comment
  records the measurement;
- `compiledStack` in [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L318);
- `settleAt` in [../../src/compiler/runtime.js](../../src/compiler/runtime.js#L1487).

**Evidence** (P5.3, R215; 27 canonical programs built ahead):

- Removing both tests, unsoundly, gave a ceiling of 1.107x.
- The prototype reached 1.092x, and the built form 1.074x. Under the tier the canonical programs ran
  1.058x faster.
- What did not help:
  - moving the `TailCall` loop out of line: 1.004x;
  - that, plus no unwind test: 1.025x;
  - comparing a sentinel with `===` instead of `instanceof`: 1.03x.

  A call site meets values of every type, and V8 keeps both kinds of test in their general form
  there.
- What the plan proposed instead, an effect analysis to drop the tests where they were proved
  needless, was not built ([considered_and_rejected.md](considered_and_rejected.md) §11.8).

**Prior art.**

- Stopify's checked-return tests a global mode flag after every call (`baxter2018stopify`).
- Kilim tests an `isPausing` flag.
- Asyncify checks global state after calls.
- Xie and Leijen 2021 bubble a "yielding" flag up through returns.
- Marshall 2009 returns a distinguished value, which a caller compares against.

See [related_work.md](related_work.md) §3, and
[sources/verification_continuations_and_js.md](sources/verification_continuations_and_js.md).

**What is new.** Little, as a technique. Here the flag sits beside a returned sentinel rather than
replacing it, and it also stands for pending tail calls. The result worth reporting is the
measurement: on V8, testing what a call returned at every call site cost 7–11% across 27 programs,
however the test was written, and one boolean recovered most of it.

**Say it as:** "As in Stopify, a call site tests one flag rather than the value it was given. On V8
this was worth 1.07x across the canonical programs."

## 13. Library higher-order procedures rewritten as loops, safely, with a fallback to interpreted closures — medium-low

**Claim.** Before a procedure is lowered, cp0.scm rewrites certain calls when the environment binds
the procedure for good to the library's own:

- the 28 compositions of `car` and `cdr`;
- `map` and `for-each` of one list, SRFI 1's `filter`, `filter-map`, `any`, `every` and `fold`, and
  SRFI 133's `vector-fold`, each given a lambda written in place.

Each becomes the library procedure's own loop, with the lambda applied where the loop calls it. The
rewrite keeps:

- the library's tests, in its order;
- its errors, raised by calling the library procedure itself;
- its result.

Small procedures that the program defines are copied too, with a budget of 8 forms and a depth of 3
(P5.2). "For good" is decided as follows:

- **Under the tier,** by the expander's notes of what any code expanded so far assigns. Code expanded
  later that assigns one of these names (a form the tier has not reached yet, an `eval`, the debugger)
  makes what was compiled from the rewrite run as interpreted closures, made from the form as
  written.
- **Built ahead,** from the whole program.

**In the code:**

- [../../src/compiler/cp0.scm](../../src/compiler/cp0.scm#L1), header (lines 1–41) and *Small
  procedures* (around line 318);
- `usable-reference?` and `unit-procedures` in
  [../../src/compiler/driver.scm](../../src/compiler/driver.scm#L425);
- `rewritten-lambdas` in [../../src/compiler/ir.scm](../../src/compiler/ir.scm#L786).

**Evidence:**

- **P5.1 (R213), built ahead.**
  - Programs: `deriv` 1.46x, `peval` 1.18x, `modular-adt` 1.12x, `sjscompiler` 1.09x; the geometric
    mean of the four is 1.21x.
  - Codegen: `map` of a lambda 3.07x, `fold` 4.99x.
- **P5.2 (R214).** `simplex` 1.70x, `compiler` 1.30x. In the budget sweep, at 6 forms `simplex` ran
  0.61x as fast as at 8, and at 20 `modular-adt` ran 0.93x as fast (cp0.scm, around line 370).

**Prior art:**

- **Chez Scheme's `cp0`**, the pass this one is named after (Waddell and Dybvig 1997; the name only,
  cp0.scm lines 36–41). Read from GitHub on 2026-12-08: at optimize level 3, which is unsafe,
  `cp0.ss` rewrites `for-each`, `fold-left`, `fold-right`, `vector-map`, `vector-for-each` and
  `string-for-each` as named-let loops when the code is likely to be compiled. At levels 2 and 3 it
  unrolls `map` and `for-each` over a constant list or a call of `list`. It has no loop case for `map`
  at all: a comment there says its `map` must not "get sick" if an input list is mutated.
- **The Chez manual's description of `cp0`** (`chez-csug-cp0`) and Racket CS's schemify layer
  (`flatt2019rebuilding`). Schemify's own inlining of `map` was not checked.
- **Speculative inlining with deoptimization** in JIT compilers generally (`holzle1992debugging` is
  the nearest entry in the bibliography).

**What is new.** The rewriting itself is Chez's at level 3. What differs:

- it is done in safe code, keeping the library's checks, order and errors;
- `map` gets a loop;
- the assumption that the library procedure stays bound is taken in an open world, at the expander's
  word, and undone by switching to interpreted closures rather than by deoptimizing on the stack.

The last point is close to §7's mechanism and to JIT practice. Confidence is medium-low because the
search covered Chez only.

**Say it as:** "As Chez's `cp0` does at its unsafe optimization level, library higher-order procedures
given a literal lambda are rewritten as loops. Here this is done in safe code, preserving the library's
checks, and the assumption that the library binding is fixed falls back to interpreted closures if a
later expansion assigns it."

## 14. Raw doubles: entries across procedures, complex numbers as pairs, reads hoisted above vector writes — low-medium

**Claim.** Three speculative copies, all run on raw doubles, each falling back to the ordinary code on
a value it does not take:

- **Entries across procedures (P6.4, part 1).** A procedure that only computes has a second entry,
  `$proc$d`, in which values are typed `d`, `q`, `s` or `b`. Entries call one another under a key
  naming the arity, `$raw<n>`, read through the callee's global at every call, with a mask saying
  which arguments are raw. A failure throws (`R.rawMiss`), and the fast form makes the call the
  ordinary way. Failures are throttled (`raw-failure-rate`, 256), because each throw costs about
  4.4 µs.
- **Complex numbers as pairs of raw doubles (part 2).** In a loop's raw copy, a complex local becomes
  two part locals. Its arithmetic is done in the runtime's own order, so the copy computes the same
  doubles, bit for bit, as the ordinary loop.
- **Reads hoisted above vector writes (part 3).** A loop that writes a vector is rewritten for its raw
  copy so that every element read used in arithmetic comes before the iteration's first write.
  Before a read moves above a write, the two indices must be proved distinct, either by a constant
  difference or by locals tested once on entry, and the two vectors must not be one object. The copy
  can then leave for the ordinary loop before anything it did can be seen.

**In the code:**

- [../../src/compiler/raw.scm](../../src/compiler/raw.scm#L1), header (lines 1–90) and
  `raw-failure-rate` (line 119);
- [../../src/compiler/complex.scm](../../src/compiler/complex.scm#L1) (lines 1–35);
- [../../src/compiler/writes.scm](../../src/compiler/writes.scm#L1) (lines 1–41);
- the loop copy they extend: `emit-loop-copy!` in
  [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L4099).

**Evidence** (built ahead, A-B-B-A):

- `ray` ran 4.43x faster; the hand ceiling was 4.9x.
- `mbrotZ` ran 5.72x faster, and the other 24 programs' generated code was byte-identical.
- `fft` ran 3.45x faster; a hand-written copy beside it was 0.046 s against the built 0.049 s.
- Two beliefs fell along the way:
  - **R221:** raw doubles alone gave `ray` only 3.0x of its 4.9x ceiling. The rest came from reading
    each value once.
  - **R222:** under the tier no entry-to-entry call had ever been made, and only a counting test
    found it.
- By the ninth stocktake, built ahead, floats take 0.49–0.66 of the time of Racket, Chez and
  Gambit-C, but still 2.63 times that of the plain-JavaScript translations
  ([../r7rs_benchmark_results.md](../r7rs_benchmark_results.md)). The other phases contributed to
  those figures too.

**Prior art:**

- **Chez Scheme** "locally unboxes floating-point operations" (release notes 9.9.9, §2.3, the same text in the 10.0 notes §2.4, `chez-release-notes-v10`, read
  2026-12-08). That is within an expression or a procedure; the notes describe nothing across
  procedures.
- **Unboxed floats in ML compilers** (Leroy, POPL 1992), named from memory and not verified.
- **JIT compilers** speculate on number types and deoptimize as a matter of course.
- **Not checked:** Gambit's flonum unboxing, Stalin's representation analysis, and the loop-versioning
  literature for the hoisted reads.

**What is new.** Speculative unboxing is standard. What may be particular here is narrow:

- typed entries between procedures, reached through a key read from the callee's global, so the
  caller needs nothing of the callee at compile time;
- splitting complex numbers so that the copy computes exactly what the generic code computes;
- moving reads above writes so that a speculative copy can still give up mid-iteration.

Each is an engineering point, and none has been searched for as specifically as §1–§5.

**Say it as:** "Procedures that only compute get a second entry on raw doubles, called from other
such entries through a key read from the callee's global. Loop copies hold complex numbers as their
parts and read vector elements before writing any, so that they can always fall back."

## 15. Engine findings from the optimizer arc and tasks 145–185 — high, as results

As in §8, these are measured facts about engines, not techniques, each recorded by a falsified
belief:

- **A `throw` costs V8 microseconds in deep code (R217).** The figures:
  - A throw caught one frame up, in compiled Scheme, cost 840 ns for the first 200,000 and 4,280 ns
    after that, in every V8 tier, `--no-opt` included, with the heap steady.
  - The same program written in plain JavaScript showed the same step, 325 ns rising to 790.
  - A throw out of a flat loop cost about 200 ns.
  - A `try` whose throw is never taken costs 4 ns.

  This is why escapes return (§11), and why raw entries throttle their failures (§14). No search was
  made for a published measurement of this step, and its cause inside V8 was not found.
- **A throw of anything but an `Error` costs about twice as much while the DevTools protocol's
  `Runtime` domain is enabled** (task 151): 27.5 µs against 11.8, from 200 frames deep. Puppeteer
  enables that domain on every page, so it made `ctak` built ahead 3.9 times slower in a harness.
- **V8 keeps one type record per function, for every caller in the process (R185).** So a runtime
  helper inlined into a program carried the compiler's own types: `puzzle`, given its own copy of the
  runtime, ran 2.49 s against 2.67.
- **ARM64 loads reach 255 bytes of a closure context in one instruction (R188),** about 29 variables.
  Two variables added to a unit moved `triangl`'s cells past that limit.
- **JavaScriptCore's inlining limits (R192).** A function stops being inlined into when it is over
  10,000 bytes of bytecode, and over 60,000 it is not compiled by FTL at all. Placing loops inline cost
  `fft` 25% on JavaScriptCore.
- **Safari's JavaScriptCore computed `%` on doubles in `fmod` (R186)** where the shell did not, so a
  shell does not stand for Safari.
- **SpiderMonkey made an `arguments` object on every call for the arity test, `arguments.length`
  (R184).** This happened because the script was loaded classic, not strict, so the object was
  aliased to the parameters. V8 never made one.
- **The stack each engine gives (R190).** It differs by more than the emitter's estimate of a frame.
  The budget is now measured at load: 64,422 slots in Node, 32,818 in a Chrome Worker.
- **V8 inlines at most 460 bytes of bytecode (R207).** A two-clause `case-lambda`, at 1,732 bytes, is
  over that limit however it dispatches.

**Say it as:** a section of measured lessons, each with its finding number, next to §8's.
