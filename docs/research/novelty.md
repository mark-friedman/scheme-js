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
- [../../src/core/interpreter/frames.js](../../src/core/interpreter/frames.js#L989): `MovedFrames`;
- [design.md](design.md) §3–§8.

**Evidence:**

- the Stage 2a bake-off (R10–R14);
- the canonical suite and the corpus run under every tier ([results.md](results.md));
- multi-shot programs (`btsearch`, `threads`) correct under every configuration.

**Prior art.** Every element separately, as in the table above. The closest single system is Stopify,
which has the native stack, lazy capture, deep stacks and source maps. It differs in four ways:

- it signals by a global flag;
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
- [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L632): frame constructors.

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
  depth counter.
- **Alternating tiers stay deep.** A nested interpreter run continues its caller's segment, so
  recursion that alternates between tiers reaches 100,000 levels.

**In the code:**

- [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L526): frame size and room;
- [../../src/compiler/runtime.js](../../src/compiler/runtime.js#L508): `R.flush`;
- [../../src/core/interpreter/frames.js](../../src/core/interpreter/frames.js#L989): `MovedFrames`;
- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L257): the limit and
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
- `Interpreter.unwindsOut` in [../../src/core/interpreter/interpreter.js](../../src/core/interpreter/interpreter.js#L218);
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

- [../../src/compiler/tier.scm](../../src/compiler/tier.scm#L436): `re-entered?`,
  `next-resume-to-ask`, `note-resume`;
- `reify` and `noteResume` in [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L146).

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

- [../../src/core/interpreter/unwind.js](../../src/core/interpreter/unwind.js#L399):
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
- **A speculative raw-double copy of a loop** that falls back mid-loop (`src/compiler/emit.scm`,
  around line 2442).
- **ECMA-426 source-map scopes written for compiled Scheme** so DevTools shows Scheme's variables. Since
  task 144 (2026-11-07) the compiler writes the current draft (`scopes` per source, `ranges` apart), and
  Chrome 157's Scope pane shows Scheme's names and scopes with the browser feature
  `DevToolsSourceMapScopesInSourcesPanel` on, off by default ([bibliography.md](bibliography.md),
  correction 12).
- **The compiler's own tier policies written in Scheme,** called by the JavaScript evaluator through
  public interop, so the compiler is its own benchmark. As `sjscompiler` it runs at 3.1 times Chez's
  time per iteration compiled up front, and 2.7 times built ahead of time (R155).

## 10. Process contributions — not research novelty, but publishable

A month-long, AI-assisted build of a self-hosted compiler, with the record kept to make it checkable:

- an append-only log of 167 beliefs that turned out false, each with its measurement;
- a plan that ranks work only by cited evidence;
- ceilings measured before designs;
- two step-back assessments, the first written by a different model from the one doing the work;
- a Scheme-first rule enforced by a hook and an audit.

See [method.md](method.md) and [ai_assisted_process.md](ai_assisted_process.md). This is an experience
report, and its claims are about what happened, not about what is new.
