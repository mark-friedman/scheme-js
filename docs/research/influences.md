# Influences on the compiler's design and implementation

The papers, implementations and documents that shaped the compiler, and what was taken from each.
Every entry carries a provenance tag, because an article must not claim an influence that wasn't
one. The evidence for each tag — where the reference came up, when, and in whose words — is in
[sources/transcript_harvest.md](sources/transcript_harvest.md) and
[sources/web_lookups.md](sources/web_lookups.md). Full citations are in
[bibliography.md](bibliography.md); the key after each heading is its BibTeX key in
[references.bib](references.bib). Where a doc and the code disagree, the code is cited.

| tag | meaning |
|---|---|
| `adopted` | the technique is in the design as described |
| `adapted` | in the design, changed; the change is stated |
| `rejected` | weighed for this design and not used; why is in [considered_and_rejected.md](considered_and_rejected.md) |
| `consulted` | read during the work, as background, a source of facts or a yardstick, without being adopted or rejected |
| `compared` | an implementation measured against, or compared with, Scheme-JS |
| `recalled` | named in conversation or in a document from memory, never read during the work |

**Snapshot.** Brought to HEAD `224bf8b`, 2026-12-08. The file was written at `4f6d37d` (2026-11-06).
The update of 2026-12-08 adds the influences of tasks 145–185 and of the optimizer arc of 2026-12-03
to 2026-12-07 (milestones P0.1–P7.2), and §9, on the optimizer plan itself. Each tag follows
[bibliography.md](bibliography.md): a reference the plan named counts as an influence by what its
phase did with it, `adopted` or `adapted` if built and `rejected` if closed at its gate. Where the code
does not cite a reference, the entry says so.

## At a glance

| influence | tag | what it gave the compiler |
|---|---|---|
| Pettyjohn et al. 2005, generalized stack inspection | `adapted` | capture by unwinding the native stack frame by frame, re-entry by separate code; the argument that a debugger needs the native stack |
| Marshall 2009, *An Unexceptional Implementation of First-Class Continuations* | `adopted` | signal the unwind by returning a sentinel, not by throwing; a separate re-entry method per procedure; assignment conversion as step 1 |
| Thivierge and Feeley 2012 (Gambit-JS) | `rejected` as a design, `adopted` as a yardstick | convention A, built and beaten in the bake-off; the first benchmark set; the first comparison system |
| Waddell, Sarkar and Dybvig 2005, "Fixing Letrec" | `adopted` (in principle) | `letrec` as a core form whose unassigned lambda bindings a compiler can call directly |
| Adams and Dybvig 2008 | `adopted` | `equal?` as a bounded tree walk falling back to union-find graph comparison |
| Flatt 2016; Dybvig, Hieb and Bruggeman 1993; Kohlbecker et al. 1986; Clinger and Rees 1991; Clinger 1991 | `adopted` (interpreter era) / `consulted` | the hygiene model the shared front end implements; the fact that every system resolves bindings during expansion |
| ECMA-426 source maps and the scopes proposal | `adopted` | compiled frames shown and stepped as Scheme in DevTools |
| `ecraven/r7rs-benchmarks` (Larceny, from Gabriel and Gambit) | `adopted` | the canonical suite, vendored and pinned |
| Gambit, Chez/Petite, Racket CS, Chibi, Guile, Kawa, BiwaScheme, LIPS | `compared` | the stocktake's columns; and, for Gambit, Racket and Chez, the precedent for closed units |
| Chibi, Gauche, Guile | `adopted` (a policy) | a procedural macro's procedure runs in the defining library, one instance, no phases |
| Lazy BBV; Stopify; Loitsch 2007; WebAssembly/Hoot; Feeley and Lapalme 1987; self-optimizing AST interpreters | `rejected` or deferred | see [considered_and_rejected.md](considered_and_rejected.md). Feeley and Lapalme moved from deferred to `rejected` on 2026-12-07, on a profile (P7.2) |
| V8's behaviour (OSR, TurboFan's inlining limit, function context specialization, hidden classes) | `consulted` (measured) | the platform model every code-generation decision was measured against; since 2026-11-24, SpiderMonkey's and JavaScriptCore's too (§5) |
| *Added 2026-12-08:* | | |
| The optimizer plan of 2026-12-03 ([../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md)) | its milestones `adopted` as the work's order; its beliefs tested, 28 of them contradicted (§9) | a week's work: cp0.scm, escape regions, raw doubles, the one-boolean call ending, the faster interpreter, and eleven references |
| Ashley and Dybvig 1994; Clinger 2006; Tarjan 1972; SRFI 45; Dybvig 1987 §3.5 | `adapted` / `adopted` | `call-with-values` in place; `case` as a `switch`; `letrec` groups by strongly connected component; iterative `force`; locals in slots (§3) |
| Fluet and Weeks 2001; Maranget 2008; Tail Modulo Cons; Flatt et al. 2019 | `rejected` | contification, decision trees, tail-filling builders, cross-library summaries: each closed at its gate by a measurement (§3) |
| SRFIs 2, 26, 133, 241 | `adopted` | the modern-Scheme toolkit the compiler's Scheme is now written in (§7) |
| Hoot; plain-JavaScript translations of 44 programs | `compared` | stocktake columns since 2026-11-24 and 2026-12-06 (§6) |

## Ranked by importance to the final design

How much each influence shaped the compiler as built. This is not the order to cite them in: a
paper's related work leads with the closest prior art, which had no influence at all (see
[related_work.md](related_work.md), *Citation priority*).

**How ranked.** Three tests, in order of weight:

1. **The counterfactual.** How different would the compiler be without it?
2. **What it decided.** Which decisions it changed, by finding (R*n*) or task.
3. **How much rests on it.** Counted on 2026-11-06 over the 168 findings in
   [../compiler_findings.md](../compiler_findings.md), the lines of
   [../compiler_design.md](../compiler_design.md), and the source files under `src/`.

The counts are a check on the judgement, not the ranking itself. A technique named everywhere by its
own terms, like the capture protocol, is undercounted by its authors' names; one decisive change, like
`letrec` as a core form, is undercounted by any count. Within a tier the order is a judgement.

**Re-ranked 2026-12-08.** The counts were not redone. A rank with a letter was added on 2026-12-08 and
placed without renumbering the rest. What changed:

- **Up.** Marshall 2009 (rank 2) now carries more of the design. Escapes return its sentinel (P6.2),
  and a call site detects the sentinel by testing one boolean (P5.3).
- **Up.** The engines (rank 5) took in SpiderMonkey and JavaScriptCore, which the earlier ranking
  did not have, and the arc's engine findings (R185, R188, R192, R207, R215, R217).
- **New, Tier 2.** The optimizer plan (rank 6a).
- **New, Tier 3.** The techniques built from the plan's references (ranks 18a–18f).
- **Down.** Feeley and Lapalme 1987 moves from deferred to `rejected` (Tier 4): P7.2 weighed its
  closure generation and a profile chose otherwise.
- **Unchanged.** Waddell and Dybvig 1997 stays `recalled`. cp0.scm takes only its name from Chez's
  pass (cp0.scm, lines 36–41), and what it rewrites came from the plan and from measurement, not
  from the paper.

### Tier 1 — the architecture

Without any one of these, the compiler would have a different shape.

| rank | influence | tag | why this rank | evidence |
|---|---|---|---|---|
| 1 | Pettyjohn et al. 2005, generalized stack inspection | `adapted` | The model the compiler is built on: ordinary calls on the native stack, the stack reified lazily, only when a capture unwinds it. It also gives the argument that a debugger needs the native stack. Without it the compiler would have been my first recommendation, Gambit-JS's explicit stack. | The capture-protocol lineage (`UNWIND`, the resumable twin, `reify`, unwinding) appears in 27 of 168 findings, 48 lines of the design document, and 19 of the 52 compiler and interpreter source files, with 328 mentions. It is convention B itself (R10–R14). |
| 2 | Marshall 2009, *An Unexceptional Implementation of First-Class Continuations* | `adopted` | It turns Pettyjohn's model into the mechanism actually used: the returned sentinel, a separate re-entry method, and assignment conversion as step 1. Ranked below Pettyjohn only because it refines that model. *Since 2026-12-06* its sentinel also carries escapes (P6.2: an escape returns it rather than throwing, R217), and a call site detects it by testing one boolean (P5.3, R215). | Named in 11 findings, 11 design lines and 8 source files, including [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L30)'s header. The 3,800-times throw cost was the cost argument for B. |
| 3 | R7RS-small | `adopted` (normative) | It made the problem hard: full multi-shot `call/cc`, proper tail calls, `dynamic-wind`, the numeric tower. With escape-only continuations, the compiler could have been plain JavaScript functions, as RacketScript is. | 18 findings, 9 design lines, 74 source files. "A refused capture is not acceptable in a shipped tier" ([../compiler_plan.md](../compiler_plan.md), *Decided*). |
| 4 | Thivierge and Feeley 2012 (Gambit-JS) | `rejected` as the design; `adopted` as a yardstick | The alternative the design was measured against. The bake-off that settled the architecture (R10–R13) was built around it, and it supplied the first benchmark set and the case against exceptions (R1). | 7 findings, including R1, R10–R13, R20–R22, and `experiments/stage2a/backend_a.js`. |
| 5 | V8's measured behaviour; since 2026-11-24, SpiderMonkey's and JavaScriptCore's | `consulted` (measured) | The machine every code-generation decision after the design was fitted to: OSR exits, TurboFan's inlining budget, function context specialization, allocation-site pretenuring, slow paths in loops. It is not a reference, but no outside work shaped more of the code. *Since 2026-11-24:* the other engines' limits too (JavaScriptCore's inlining sizes, R192; SpiderMonkey's `arguments` objects, R184), and the cost of a `throw`, which decided P6.2's design (R217). | 24 findings (R120, R154, R163, R164, R165 among them), 22 design lines, 12 source files, 25 plan lines. |
| 6 | Source maps (ECMA-426, its scopes proposal) and DevTools | `adopted` | The goal that made B's second advantage decisive, a Scheme stack in the browser's debugger (R11). Also how that goal is delivered: frame names, source positions, Scheme's variables, ignore-listing. | 9 findings, 26 design lines, 13 source files (`sourcemap.scm`, `scopes.scm`); tasks 39 and 84. |

### Tier 2 — major subsystems and priorities

These shaped a subsystem, a policy, or the order of the work.

| rank | influence | tag | why this rank | evidence |
|---|---|---|---|---|
| 6a | The optimizer plan of 2026-12-03 ([../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md)) | its milestones `adopted` as the order of work; each belief tested before it was built (§9) | It chose the week's work and named its references. Of its milestones, three built new subsystems: cp0.scm (P5.1, P5.2), escape regions (P6.2) and raw doubles across procedures (P6.4). P5.3 built the one-boolean call ending, and P7.2 the faster interpreter. Most of its mechanisms did not survive their gates: 28 of its beliefs were contradicted, and what was built often differs from what it proposed. | All 32 findings R192–R223 came from its milestones, including the work they led to (task 179's R212, task 185's R223). 18 of them contradict a belief stated in its text; [considered_and_rejected.md](considered_and_rejected.md) §11; [../compiler_plan_completed.md](../compiler_plan_completed.md), rows P0.1–P7.2. |
| 7 | `ecraven/r7rs-benchmarks` (Larceny, from the Gabriel and Gambit benchmarks) | `adopted` | It decided what got optimized. Workload classes, reported per class, ranked the plan once the first suite was found overfitted. | 17 findings (R20, R22, R25 and on), 16 plan lines; every stocktake. |
| 8 | Chez, Gambit and Racket | `compared` | The yardsticks that set the targets ("distance to Chez"), and the precedent for the closed-unit rule: Gambit's `block`, Racket's modules, Chez's top-level programs. | 18 findings, 10 design lines, 20 plan lines; the closed-unit decision of 2026-10-14; R153. |
| 9 | Waddell, Sarkar and Dybvig 2005, "Fixing Letrec", and the practice it names | `adopted` | One decisive change. With `letrec` back as a core form, every named `let` and `do` loop became compilable, which overturned the belief that the tier was only a control-flow optimizer (R39). | Only 2 findings and 2 source files, but the effect was large. Tier over interpreter by class: fixnum 1.01 → 11.95 times, flonum 1.30 → 8.94, vector 1.01 → 4.32 ([results.md](results.md) §3.1). |
| 10 | The hygiene literature: Flatt 2016; Dybvig, Hieb and Bruggeman 1993; Kohlbecker et al. 1986; Clinger 1991 | `adopted` (interpreter era) / `consulted` | It settled that binding resolution completes during expansion (R38). So the compiler lowers the expander's output, with both tiers sharing one front end (R16): "the single cheapest decision in the project". | 7 findings, 9 source files (the expander and syntax objects). |
| 11 | The WebAssembly proposals, and Hoot as the working example | `rejected` | They decided the target by absence. With no stack-switching primitive, and a boundary on every interop call, the compiler targets JavaScript. If stack switching had shipped, the design question would have been different. | [../compiler_design.md](../compiler_design.md), *Target*; both assessments (§4.1, §D). |
| 12 | Marshall 2025, the blog post | `adopted` (interpreter) | It shaped the interpreter's register machine and trampoline, which the compiler hands frames to and shares continuations with. Its influence on the compiler is indirect. | `docs/core-interpreter-implementation-citations.md`; [interpreter_foundations.md](interpreter_foundations.md) §1. |
| 13 | Assignment conversion (Marshall's step 1; standard since Orbit and Dybvig's thesis) | `adopted` | A correctness requirement of re-entry, found by the bake-off. It is small in code but non-negotiable. | 5 findings (R14, R49); `lift.scm` decides which locals are boxed. |
| 14 | Chibi, Gauche and Guile: macro procedures with no phase of their own | `adopted` (a policy) | It decided how the Scheme expander runs procedural macros (2026-10-05). That matters to the front end more than to the compiler. | [../../src/core/scheme/expander.scm](../../src/core/scheme/expander.scm#L259); plan, *Decided*. |

### Tier 3 — local techniques

Each is used in one place, and could be swapped out without changing anything else.

| rank | influence | tag | note |
|---|---|---|---|
| 15 | Flat closures made by factories ("lambda lifting") | `adopted` (technique; no source consulted) | Large in the code (`lift.scm`; 6 findings, 15 design lines) but drawn from general knowledge. The papers that describe it (Johnsson, Cardelli, Dybvig 1987) were not read. |
| 16 | SRFI 151 | `adopted` | Bit sets for liveness (task 80): compiling a tenth faster, two fifths for a large procedure. |
| 17 | Adams and Dybvig 2008 | `adopted` | `equal?` (task 117); the printer's cycle detection. |
| 18 | The other SRFIs implemented: 1, 125, 128, 152 | `adopted` | Libraries the compiler's Scheme and the system use. |
| 18a | Ashley and Dybvig 1994, §3.1 | `adapted` | `call-with-values` of two lambdas run in place, nothing allocated (P4.2; `lower-values-in-place`, `src/compiler/ir.scm`, line 1150; not cited there). Its value registers were not built. |
| 18b | Clinger 2006 | `adapted` | `case` as a `switch` on a code point or small integer, symbols through a `Map` to a clause index (P2.4; `plan-case-dispatch`, `src/compiler/emit.scm`, line 1901; not cited there). |
| 18c | Tarjan 1972 | `adopted` | Strongly connected components for P4.1's `letrec` groups (`src/compiler/ir.scm`, around line 2023; cited there). |
| 18d | SRFI 45 | `adopted` | Iterative `force` relinking a shared box, so `delay-force` runs in bounded space (P1.3; `src/core/scheme/lazy.scm`, line 3; cited there). |
| 18e | Dybvig 1987, §3.5 | `adopted`, through the plan | P7.2's locals in slots, a reference compiled to a depth and a slot. The plan named it (§G2). `src/core/interpreter/environment.js` does not cite it, so it would be fair to call this a technique the plan pointed at rather than a paper read. |
| 18f | SRFIs 2, 26, 133, 241 | `adopted` | Shipped on 2026-12-03 with the rules for modern Scheme (`6c00dcc`). P4.4's `match` clause chain is SRFI 241's, and cp0.scm rewrites SRFI 133's `vector-fold`. |

### Tier 4 — weighed, and no effect on the design

Read during the work and set aside: Stopify and Loitsch 2007 (assessment §E), lazy basic block
versioning (§C), Feeley and Lapalme and the self-optimizing AST interpreters (§F, deferred), Node
snapshots (§G), js_of_ocaml and wasm_of_ocaml (§D), the V8 code review on closure counting (it
explained R163 and changed nothing). See [considered_and_rejected.md](considered_and_rejected.md).

*Added 2026-12-08.* The optimizer plan's references that its gates closed, each `rejected` with a
finding:

- Fluet and Weeks 2001 (R216);
- Maranget 2008 (R209);
- Bour, Clément and Scherer 2021 (R220, and task 185's R223);
- Flatt et al. 2019, for cross-library summaries (R214).

Feeley and Lapalme 1987 is now `rejected` too. After P7.2's three steps, a profile showed the
trampoline's dispatch, which closure generation would keep
([considered_and_rejected.md](considered_and_rejected.md) §8.1).
Bruggeman, Waddell and Dybvig 1996 was named by the plan for P6.2, but the mechanism built is not
theirs, and the dossier counts it `related-new`.

### Tier 5 — no influence

The `recalled` and `related-new` entries of [bibliography.md](bibliography.md): 54 on 2026-11-06,
63 on 2026-12-08. Several are nonetheless essential related work. Among those added since are:

- Waddell and Dybvig 1997, whose pass cp0.scm is named after;
- Ghuloum and Dybvig 2009, whose partition P4.1 arrived at independently;
- Appel 1992, Shivers 1991, Wright and Jagannathan 1998 and Siskind 1999, named in the plan's §5;
- the Chez manual's account of `cp0`;
- Bruggeman et al. 1996.

---

## 1. Continuations on a host that hides its stack

This is the lineage the compiler's central design comes from. Mark brought it: his founding prompt
(2026-09-18, session `fde7a519`) attached the three documents below. The interpreter had drawn on them
since 2025 (see [interpreter_foundations.md](interpreter_foundations.md) and
[../core-interpreter-implementation-citations.md](../core-interpreter-implementation-citations.md)).

### Pettyjohn, Clements, Marshall, Krishnamurthi and Felleisen, ICFP 2005 — `adapted`
Key `pettyjohn2005continuations`.

- **What it is.** A program transformation that lets code capture and restore its own stack on a
  machine with no stack primitives, the JVM and the CLR. The steps are A-normal form, procedure
  fragmentation, continuation marks, and an exception that each frame catches to save its state on
  the way out.
- **What was taken:**
  - **The model.** The native stack is used for ordinary calls, and the stack is materialized only
    when a capture happens.
  - **Saving each frame on the way out.**
  - **Fragmentation.** It became each procedure's resumable form: a state machine over its call
    sites. Its fast form stays straight-line JavaScript.
  - **The argument for the native stack** (§1, §6): a heap-allocated control stack hides the program
    from steppers, debuggers and profilers. Convention B's bake-off measured exactly this (R11).
- **A misattribution to correct.** R14 and the bake-off's front end
  ([../../experiments/stage2a/frontend.js](../../experiments/stage2a/frontend.js#L401)) say Pettyjohn et
  al. list assignment conversion as step 1. Their paper never mentions it: the six steps that begin
  with "Assignment Conversion" are Marshall's. The requirement itself was found by the bake-off, whose
  `threads` returned 0 instead of 4000 until mutable locals were boxed (R14).
- **What was changed:**
  - Marshall's sentinel replaced the exception (next entry).
  - ANF was not used: the compiler lowers a normalized tree (R16).
  - Continuation marks were not used.
- **Where:**
  - [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L30) (the module header names both
    papers);
  - [../compiler_design.md](../compiler_design.md), *Calling convention B* and *The capture protocol*;
  - [../../experiments/stage2a/README.md](../../experiments/stage2a/README.md#L15).

### Marshall, *An Unexceptional Implementation of First-Class Continuations* (ILC 2009) — `adopted`
Key `marshall2009unexceptional`. The PDF in `docs/` is a February 2009 preprint with the shorter title
*An Unexceptional Implementation of Continuations*.

- **What it is.** A variation on Pettyjohn et al. that signals the unwind by returning a distinguished
  value instead of throwing. On the CLR it brought a stack-based interpreter level with a C
  interpreter that managed its continuations on the heap.
- **What was taken:**
  - The rule itself: the unwind is signalled by returning `UNWIND`, never by throwing.
  - The second, re-entrant copy of each procedure: Marshall's separate `Continue` method, which R12
    names.
  - **Assignment conversion**, the first of the preprint's six steps (credited to Pettyjohn et al. in
    R14). It is standard much earlier: Orbit (`kranz1986orbit`) and Dybvig's thesis (`dybvig1987three`
    §4.5).
  - The cost argument for convention B: a throw costs about 3,800 times a return on the CLR, and stack
    beats heap by up to 3 times. My first answer used these figures on 2026-09-18, and the bake-off
    measured B on V8 (R10).
- **What was refused instead of answered.** One `throw` survived: a `ContinuationUnwind` that was an
  `Error`. Task 96 replaced it with a plain object (R139).
- **Where:**
  - [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L30);
  - [../compiler_findings.md](../compiler_findings.md) R12 and the Stage 2b plan ("Marshall's rule of
    signalling control transfer with a distinguished return value").

### Marshall, *A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted)* (2025) — `adopted` (interpreter)
Key `marshall2025method`.

- **What it is.** A blog post by Joe Marshall on *Abstract Heresies*, 28 October 2025. The 16-page PDF
  in `docs/` is an export of it. The post says at the start that Marshall explained the method to an
  AI and had it help write the post, and its second half is introduced as an AI-written summary.
- **What it describes:** the interpreter's `Step(out ans, ref ctl, ref env)` protocol, the per-call-site
  trampoline, the cooperative unwind on an `UNWIND` sentinel, and the **rewind protocol** for
  re-entering a continuation, which the 2009 paper doesn't describe.
- **What it influenced:** the interpreter's architecture
  ([../core-interpreter-implementation-citations.md](../core-interpreter-implementation-citations.md)),
  started three and a half weeks after the post appeared (first commit 2025-11-21). It influenced the
  compiler only through the interpreter.
- **How to cite it.** Cite the 2009 paper for the technique, and the post only for the rewind protocol,
  as an AI-assisted blog post. The phrases the project's citations document quotes as Marshall's
  ("Three Sacred Registers", "Law 3: The Hop", "beating heart") come from the AI-written summary. The
  project's docs call it a paper "available via lisp.org", and place it between 2005 and 2009; all
  three are wrong ([bibliography.md](bibliography.md), correction 1).

### Thivierge and Feeley, Scheme Workshop 2012 — `rejected` as a calling convention; `adopted` as a yardstick
Key `thivierge2012efficient`.

- **What it is.** How Gambit's JavaScript backend compiles tail calls and continuations: one function
  per lambda, Scheme frames in a JavaScript array, `heapify` on capture and `underflow` on return,
  intermittent polling. It is measured against Scheme2Js and Spock.
- **How it came in:**
  - Fetched on 2026-09-18, the compiler's first day.
  - It was **my first recommendation** ("the target is the Gambit-JS model").
  - It became **convention A** in the bake-off ([../../experiments/stage2a/backend_a.js](../../experiments/stage2a/backend_a.js#L7)),
    which convention B beat on speed and on stack visibility (R10, R11).
- **What was kept:**
  - **Its benchmark set** (`fib35`, `nqueens12`, `oddeven`, `ctak`, `contfib30`, `btsearch2000`,
    `threads10`). It was the first suite, and was later replaced by the canonical suite (R20, R22).
  - **Its measurements as the case against exceptions** (18.5–96 times on capture-heavy code, R1).
  - **Gambit-JS as a column** in the comparisons.
- **What was dropped.** The Stage 2b plan's instruction to "follow Thivierge/Feeley's optimizations —
  branch-destination inlining, branch-destination call, intermittent polling" belonged to the model
  that lost the bake-off. Under convention B tail calls are direct while there is stack room, and a
  deep stack moves to the heap (see [design.md](design.md)).
- **Where:** [../performance_baseline.md](../performance_baseline.md#L26),
  [../compiler_findings.md](../compiler_findings.md) R1, R10–R14, R20–R22.

### Loitsch 2007; Baxter et al. (Stopify) 2018 — `consulted`
Keys `loitsch2007exceptional`, `baxter2018stopify`.

- **What the second assessment said** (§E). It grouped both with "every procedure made resumable on
  every call" and set them aside.
- **What they actually do.** Both capture **lazily on the native stack**, the family convention B
  belongs to. Their re-entry code sits inside each function's one body, where B has a separate
  resumable form.
- **What they anticipated.** Loitsch proposed both B's returned sentinel (footnote 3) and its twin
  (§4.3), two years before Marshall's paper. Stopify is the closest published system. See
  [related_work.md](related_work.md) and [considered_and_rejected.md](considered_and_rejected.md) §2.5.
- **They were not influences on B,** which was settled on 2026-09-19, a month before either was read.
  Cite them as prior art.
- **Stopify for debugging.** Stopify had already been read for the debugger's design: execution
  control, pausing, stepping ([../debugger_research.md](../debugger_research.md), references 9–10).
- **Scheme2Js** (Loitsch's compiler) came up only as the example of "native JS stack + exception
  capture" in the first answer. Key `loitsch2007hop`; `recalled`.

---

## 2. The Scheme→JavaScript landscape

These systems were surveyed on the first day ([sources/web_lookups.md](sources/web_lookups.md) §1),
mostly through two sources:

- the post *State of Scheme to JavaScript* (Julian Herrera, call-with.cc, 2021; key `herrera2021state`; `consulted`);
- Thivierge and Feeley's comparison table.

| system | tag | role in the work |
|---|---|---|
| Gambit's JavaScript backend (`gsc -target js`) | `rejected` (its model, as convention A); `compared` | the nearest prior design; a column in the stocktake |
| Spock (CHICKEN) | `recalled` | the CPS-everywhere option ([considered_and_rejected.md](considered_and_rejected.md) §1.3), known through Thivierge and Feeley's table |
| Scheme2Js / Hop | `recalled` | the exception-capture option (§1.4 there) |
| Whalesong | `recalled` | cited, with Spock and Scheme2Js, as evidence that Scheme→JS compilers are self-hosted (2026-09-19) |
| BiwaScheme, LIPS | `compared` | JavaScript-hosted Scheme interpreters; stocktake columns; BiwaScheme also in the code-size comparison |
| Guile Hoot | `rejected` (the WebAssembly route) | the working example of Scheme on WasmGC; [considered_and_rejected.md](considered_and_rejected.md) §1.2 |
| js_of_ocaml / wasm_of_ocaml | `consulted` | another language's route to continuations in WebAssembly (effects, JSPI), 2026-10-18 |
| Pyodide, Brython, Skulpt | `compared` (size) | yardsticks for in-browser runtime size ([../compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md) §E) |
| ClojureScript, Dart | `recalled` | their use of Chrome's custom object formatters, cited when proposing them for Scheme values (2026-09-18); implemented in [../../src/extras/primitives/devtools.js](../../src/extras/primitives/devtools.js) |

---

## 3. Compiler techniques

| technique | tag | source as the work had it | where |
|---|---|---|---|
| **Assignment conversion** (boxing assigned locals) | `adopted` | the first of Marshall's six steps (credited to Pettyjohn et al. in R14, wrongly); standard since Orbit (`kranz1986orbit`) and Dybvig's thesis (`dybvig1987three`); found necessary by the bake-off (R14) | `src/compiler/lift.scm` decides; [design.md](design.md) §12 |
| **"Lambda lifting"** (each nested procedure a top-level factory over its free variables) | `adopted` | named so in the project; no paper consulted. What it builds is flat closures made by factories, closer to Cardelli 1984 (`cardelli1984compiling`) and Dybvig 1987 §4.4 than to Johnsson's lambda lifting (`johnsson1985lambda`), all `related-new` | `src/compiler/lift.scm`; R47, R51 |
| **Loop contification** (a `letrec` loop entered once in tail position emitted inline as a JavaScript loop) | `adopted` | named as a technique; no paper consulted | task 18; `src/compiler/ir.scm`, `src/compiler/emit.scm` |
| **Liveness analysis** over the resumable form's blocks, with SRFI 151 bit sets | `adopted` | standard dataflow; SRFI 151 read for its signatures (2026-10-02) | `src/compiler/liveness.scm`; task 80 |
| **Primitive inlining guarded by the binding's cell** (`W.intact`), and closed units that let the guard go | `adapted` | no paper consulted; the closed-unit rule follows Gambit's `block`/`standard-bindings`, Racket modules and Chez top-level programs | `src/compiler/inline.scm`; [../compiler_design.md](../compiler_design.md), *Inlined primitives* and *What a unit may assume* |
| **`letrec` as a core form**, recovering what the list-based `letrec` erased (Kiselyov's `letrec^^`, long credited to Petrofsky in the code and findings; corrected 2026-11-06) | `adopted` | Waddell, Sarkar and Dybvig 2005 (key `waddell2005fixing`); Guile's `<fix>`, whose pass also cites Ghuloum and Dybvig 2009 (`ghuloum2009fixing`) | [../../src/core/scheme/macros.scm](../../src/core/scheme/macros.scm#L62), [../../src/core/scheme/expander.scm](../../src/core/scheme/expander.scm#L936) |
| **ANF / CPS over a CFG** | `rejected` | Flanagan et al. 1993 (key `flanagan1993essence`), via Pettyjohn et al. and the original plan's "in the manner of Gambit's GVM or Guile's CPS-SSA" | R16 |
| **Equality on trees and graphs** | `adopted` | Adams and Dybvig 2008 (key `adams2008efficient`) | [../../src/core/scheme/equality.scm](../../src/core/scheme/equality.scm#L6), [../../src/core/scheme/printer.scm](../../src/core/scheme/printer.scm#L54); task 117 |
| **Defunctionalized frames** | `adopted` (interpreter era) | Reynolds 1972 (key `reynolds1972definitional`), through Pettyjohn et al. | the interpreter's frame classes; [../continuation_implementation_techniques.md](../continuation_implementation_techniques.md) |
| *Added 2026-12-08, from the optimizer arc:* | | | |
| **Library procedures written at the call site; small procedures copied** (P5.1, P5.2) | `recalled` (the name) | Waddell and Dybvig 1997 (key `waddell1997fast`), through the plan's §E1, which cited it as ICFP (it is SAS). cp0.scm takes only the name: "Named after Chez Scheme's pass", and it copies only bodies "small enough to need no score". What it rewrites, and how it stays safe, came from the plan and from measurement. The Chez manual (`chez-csug-cp0`) is `related-new` | [../../src/compiler/cp0.scm](../../src/compiler/cp0.scm#L36), lines 36–41 |
| **`letrec` groups by strongly connected component** (P4.1) | `adopted` | Waddell, Sarkar and Dybvig 2005 for the simple and lambda classes; Tarjan 1972 (`tarjan1972depth`) for the components. The partition itself is Ghuloum and Dybvig 2009's (`ghuloum2009fixing`, `related-new`), arrived at without reading it. At `224bf8b` the comment gives the 2005 paper's venue as JFP 15(4); an uncommitted edit of 2026-12-08 corrects it to HOSC and adds the 2009 paper | `src/compiler/ir.scm`, around lines 1690 and 2023 |
| **`call-with-values` of two lambdas run in place** (P4.2) | `adapted` | Ashley and Dybvig 1994 §3.1 (`ashley1994efficient`), named by the plan. Its value registers (§3.2–3.3), the plan's `R.MV`, were not built. After fusion, two values from a call cost 12.4 ns against 3.2 for one, and with registers every caller that does not destructure would have to make the object ([considered_and_rejected.md](considered_and_rejected.md) §11.3) | `lower-call-with-values`, `lower-values-in-place` in `src/compiler/ir.scm` (lines 1081, 1150), not cited there |
| **`case` as a `switch`** (P2.4) | `adapted` | Clinger 2006 (`clinger2006rapid`), named by the plan: dispatch on type, then a map to a clause index | `plan-case-dispatch`, `src/compiler/emit.scm` (line 1901), not cited there |
| **Iterative `force`** (P1.3) | `adopted` | SRFI 45 (`srfi45`), named by the plan | `src/core/scheme/lazy.scm`, lines 3 and 40 |
| **Locals in slots in the interpreter** (P7.2) | `adopted`, through the plan | Dybvig 1987 §3.5 (`dybvig1987three`), named by the plan's §G2; the plan's closure generation (Feeley and Lapalme) not built | `FrameShape` and `LocalFrame`, `src/core/interpreter/environment.js` (around line 259), not cited there |
| **Escape-only `call/cc` as a region** (P6.2) | none (the mechanism); the plan named Bruggeman et al. 1996 | Bruggeman, Waddell and Dybvig 1996 (`bruggeman1996oneshot`, `related-new`): the plan cited it for "upward-escape control specialization", but the paper has no escape-only analysis ([bibliography.md](bibliography.md), item 18) and the code does not cite it. What the code cites is Marshall's sentinel, which the escape returns | `src/compiler/escape.scm`; `callWithEscape` in `src/compiler/runtime.js` |
| **Contification by dominators** (P6.1) | `rejected` | Fluet and Weeks 2001 (`fluet2001contification`) | R216 |
| **Decision trees for `match`** (P4.4) | `rejected` | Maranget 2008 (`maranget2008compiling`). The clause chain built instead is SRFI 241's expansion without the closures | R209; `prepare-clause` in `src/extras/scheme/match.scm` |
| **Tail modulo cons** (P6.3, task 185) | `rejected` | Bour, Clément and Scherer 2021 (`bour2021tmc`; the plan had "Bour, Basile & Scherer", JFP) | R220, R223 |
| **Cross-library summaries** (P5.2) | `rejected` | Flatt et al. 2019 (`flatt2019rebuilding`), for schemify. The closer precedent is Chez's `enable-cross-library-optimization` (`chez-csug-cp0`) | R214 |
| **CPS with Cheney on the M.T.A.; whole-program flow analysis** (the plan's §5) | `recalled` | Appel 1992 (`appel1992compiling`), named in the plan for both, though Cheney on the M.T.A. is Baker's (`baker1995cheney`); Shivers 1991, Wright and Jagannathan 1998, Siskind 1999, named for 0CFA, k-CFA and Stalin | [considered_and_rejected.md](considered_and_rejected.md) §11.15 |

The compiler's other mechanisms have no outside source in the record:

- each procedure emitted twice, as a fast form and a resumable form;
- deep recursion moving compiled frames to the interpreter's heap stack;
- direct tail calls within a stack budget;
- switching a procedure back to its closure by its ratio of resumes to saves;
- running compiled code as its closures where it is debugged;
- *added 2026-12-08:* one boolean on the stack's record, tested at every call site (P5.3; Stopify's
  checked-return is the close neighbour, found by the dossier, not during the work);
- entries on raw doubles across procedures, complex numbers as pairs of doubles, and reads hoisted
  above vector writes (P6.4);
- the escape region's own mechanism (P6.2), as the row above says.

Whether any is new is the subject of [novelty.md](novelty.md) (§11–§14 for the arc's).

---

## 4. The front end: macros, hygiene and phases

The compiler lowers the expander's output, so the front end's design is an influence on the
compiler by inheritance (R16). The expander was ported to Scheme in task 45. Its model:

- **Hygiene by marks represented as sets of scopes.** Each expansion makes a fresh scope;
  resolution finds the binding whose scopes are a subset of the identifier's
  ([../../src/core/interpreter/syntax_object.js](../../src/core/interpreter/syntax_object.js#L4),
  [../../src/core/scheme/syntax_rules.scm](../../src/core/scheme/syntax_rules.scm#L7),
  [../hygiene.md](../hygiene.md)).
  - [../hygiene.md](../hygiene.md) cites Flatt 2016 (key `flatt2016binding`) and Dybvig, Hieb and
    Bruggeman 1993 (key `dybvig1993syntactic`); the code comments say "Dybvig-style".
  - Both are `adopted`, from the interpreter era.
- **Explicit renaming** for procedural macros: Clinger 1991 (key `clinger1991hygienic`), `adopted`
  ([../../src/core/scheme/explicit_renaming.scm](../../src/core/scheme/explicit_renaming.scm#L3),
  [../../src/extras/scheme/procedural-macros.sld](../../src/extras/scheme/procedural-macros.sld#L4)).
- **That binding resolution completes during expansion.** Every system in the hygiene literature does
  so: Kohlbecker et al. 1986, Clinger and Rees 1991, Dybvig et al. 1993, Flatt 2016 (keys
  `kohlbecker1986hygienic`, `clinger1991macros`).
  - This was `consulted` on 2026-09-19 to settle whether syntax objects should reach the compiler.
    They should not, and the compiler never sees one ([../compiler_findings.md](../compiler_findings.md)
    around line 1081; session `fde7a519`, 2026-09-19).
- **Macro procedures with no phase of their own**, as in Chibi, Gauche and Guile. `adopted` as a
  policy, decided with Mark on 2026-10-05 ([../../src/core/scheme/expander.scm](../../src/core/scheme/expander.scm#L259)).
- **Racket's macro stepper** (its documentation and Culpepper's page, keys `racket-macro-debugger` and
  `culpepper2006macrostepper`; the paper is `culpepper2007debugging`), and Guile's and Gambit's
  stepping. `consulted` on 2026-10-08, when designing how compiled and macro-expanded code is
  debugged ([sources/web_lookups.md](sources/web_lookups.md) §5).

---

## 5. The JavaScript engine as the target machine

No paper on V8 was read. What shaped code generation was V8's measured behaviour on this code,
recorded as findings. These are `consulted` in the sense that the engine was the reference, and each
is a fact an article can report with its measurement:

- **On-stack replacement and loop exits.** A call or box in a never-taken branch of a hot loop slowed
  the loop about 7 times, because V8 inlines it at the OSR exit. Loops on raw doubles therefore break
  out and box afterwards (R120).
- **TurboFan's inlining budget.** It refuses nearly every procedure a program spends its time in,
  which demoted the compiler's own inliner (R154).
- **Function context specialization.** V8 specializes optimized code to a function's closure only when
  the function has one closure. So a library procedure made three times, in three registries, ran
  slower in-process than built ahead of time (R163; task 137). Researched on 2026-10-18 (the Chromium
  code review in [../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md), *Sources*).
- **Hidden classes and inline caches.** Saved frames are made by constructors, not object literals
  (task 135). Each record type gets a class of its own, declared under its own name so V8 inlines it (task 118).
  This took `gcbench` from 6.5 s to 1.33 s.
  No source from the Self lineage was cited; this is engine knowledge applied directly.
- **The slow-path calls in a loop** keep TurboFan from compiling it as plain JavaScript (task 136, R165).
- **Node's compile cache and V8's code cache** for start-up; heap snapshots weighed and set aside
  ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §G).

*Added 2026-12-08.* Since 2026-11-24, SpiderMonkey and JavaScriptCore shells, and the three browsers,
have been measured too. Their findings shaped code as V8's had ([novelty.md](novelty.md) §15):

- **A `throw` costs microseconds in deep code (R217).** In compiled Scheme it costs 840 ns for the
  first 200,000 throws, then 4,280 ns. So P6.2's escapes return the sentinel rather than throwing,
  and raw entries throttle their failures (`raw-failure-rate`, `src/compiler/raw.scm`).
- **The value tests at every call site cost 7–11% (R215).** Hence the one boolean
  (`settle-call!`, `src/compiler/emit.scm`).
- **V8 keeps one type record per function, for every caller (R185).** Hence `vector-ref` inline,
  with one record at each site.
- **ARM64 reaches 255 bytes of a closure context in one load (R188).**
- **JavaScriptCore's inlining sizes (R192).** Nested loops are lifted to helpers of their own (task
  171).
- **SpiderMonkey's `arguments` object (R184).** Builds are strict.
- **Safari's `fmod` (R186).**
- **Each engine's stack (R190).** The budget is measured at load.
- **V8's 460-byte inlining limit (R207).** A `case-lambda` is over it.
- **The DevTools protocol's `Runtime` domain doubles the cost of a non-`Error` throw (task 151).**
  The browser columns run with nothing attached.

No paper on any of these engines was read. JavaScriptCore's own options
(`--reportCompileTimes`, `--printEachDFGFTLInlineCall`) and macOS's `sample` were the sources.

---

## 6. Benchmarks and the implementations measured against

- **`ecraven/r7rs-benchmarks`** — `adopted`, key `ecraven-r7rs-benchmarks`.
  - Its 51 programs, "taken with kind permission from the Larceny project, based on the Gabriel
    and Gambit benchmarks", were vendored on 2026-09-19 at a pinned commit
    ([../../benchmarks/r7rs/README.md](../../benchmarks/r7rs/README.md)).
  - This happened after the project's own eight-program suite was found overfitted (R20).
  - Gabriel 1985 (key `gabriel1985performance`) and Larceny (key `larceny`) are the lineage: `consulted`
    through the suite, not read.
  - The suite's `compiler` program is an old version of Feeley's Gambit compiler. The stocktake added
    Scheme-JS's own compiler as a 52nd program, `sjscompiler`.
- **The comparison implementations** — `compared`.
  - Gambit (`gsi`, `gsc`, `gsc -target js`), Chez and Petite Chez, Racket CS (three modes), Chibi,
    Guile, Kawa, BiwaScheme and LIPS, plus plain JavaScript kernels.
  - Gambit and Racket were on the machine from the start; the others were installed for the
    stocktakes, with Mark approving downloads one package at a time.
  - Versions and results are in [results.md](results.md) and
    [../r7rs_benchmark_results.md](../r7rs_benchmark_results.md).
- **Workload classes reported per class, never blended, with a Pareto ship rule** (improve one class,
  regress none). This is the project's own method, not borrowed; see [method.md](method.md).
- *Added 2026-12-08.*
  - **Hoot 0.10.0** (`hoot`) — `compared`, a stocktake column since 2026-11-24, on V8, SpiderMonkey
    and JavaScriptCore. It is also still `rejected` as a route. Its four wins at the fifth stocktake
    led to tasks 142, 148, 149 and 88.
  - **Gambit 4.9.8** replaced 4.9.5 from the fifth stocktake on.
  - **Faithful plain-JavaScript translations** of 44 programs (2026-12-06,
    `benchmarks/r7rs/plain_js/README.md`), each reviewed by a second agent. They replaced the seven
    hand-written kernels as the plain-JavaScript column, and serve as per-program ceilings for the
    optimizer arc's gates. They are the project's own, not an outside influence.

---

## 7. Standards

- **R7RS-small** (key `r7rs`) — normative. Appendix A decides which library each procedure lives in
  (`CLAUDE.md`). Conformance is a stated constraint of the compiler: refusing valid R7RS is a bug
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **SRFIs** implemented in full as libraries, under the *Scheme first* rule that general helpers are
  SRFIs. These include 1, 125, 128, 151 and 152, and, since 2026-12-03, 2, 26, 133 and 241, shipped
  with the project's rules for modern, idiomatic Scheme (`6c00dcc`). SRFI 45 is the model for
  `(scheme lazy)` (P1.3). The full list with citations is in [bibliography.md](bibliography.md).
- **ECMA-426 (Source Map format) and its scopes proposal** (key `ecma426`) — `adopted`.
  [../../src/compiler/sourcemap.scm](../../src/compiler/sourcemap.scm#L237) and
  [../../src/compiler/scopes.scm](../../src/compiler/scopes.scm#L4) write the proposal's `scopes`, so
  DevTools shows Scheme's variables in compiled frames. The format they write has since been revised:
  `scopes` and `ranges` split, and DevTools' codec changed. Check current Chrome before claiming it
  ([bibliography.md](bibliography.md), correction 12). `x_google_ignoreList` hides the runtime from
  stepping.
- **WebAssembly proposals** (stack switching, JSPI, GC, tail calls) — `consulted`; the basis of the
  WebAssembly decision.

---

## 8. Names that appear in the record but were not influences

These were mentioned in passing and should not be cited as having shaped the work:

- SICP's `analyze`, used only to describe the interpreter's analyzer;
- the Self lineage of inline caches;
- PyPy, Truffle and Graal beyond the self-optimizing-interpreter idea;
- Common Lisp's branch cuts, consulted for complex `asin` and `acos`.

The well-known Scheme-compiler literature that does **not** appear in the record at all is listed in
[sources/transcript_harvest.md](sources/transcript_harvest.md#names-that-matched-nothing): Rabbit,
Orbit, Appel, Kelsey, Shivers, Ghuloum, nanopass, Keep et al. on closures, Cheney on the M.T.A.,
*Lisp in Small Pieces*. Citing any of them in an article is related work, not influence.

*Revised 2026-12-08.* That list was made at 2026-11-06. Since then the optimizer plan has named some
of these names, each as a technique to avoid, without reading them:

- Appel 1992 and Cheney on the M.T.A. (§5);
- Shivers, with Wright and Jagannathan and Stalin (§5).

Ghuloum and Dybvig 2009 is now cited in a comment in `src/compiler/ir.scm`, a correction of
2026-12-08 made from this dossier's finding. None of them shaped the work. The rest of the list still
does not appear.

---

## 9. The optimizer plan of 2026-12-03

*Added 2026-12-08.*

- **What it is.** [../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md), "Next-Generation
  Optimization Design & Implementation Plan for Scheme-JS".
  - It is dated 2026-12-03, with the seventh stocktake and task 176 as its baseline.
  - It ran to 431 lines as committed, and has 442 at `224bf8b`.
  - Mark committed it in `19cae2e` on 2026-12-03 at 10:49, as an external design document. By
    Mark's account (2026-12-08, [notes_for_writing.md](notes_for_writing.md) question 10) it "was
    written by Gemini Carbon and then provided with comments by Claude Fable 5.2", in Google
    Antigravity; the review is Claude Code session `d1fc3204`, the day before the commit, and the
    committed plan's ceiling rule and keep bar answer it ([ai_assisted_process.md](ai_assisted_process.md)
    §9).
  - Fifty-five minutes later, `6c00dcc` made it a living document in the project's rules, and shipped
    SRFIs 2, 26, 133 and 241 with the rules for modern Scheme.
- **What it proposed.**
  - Eight phases, P0 to P7, of milestones P0.1 to P7.2, each with a gate. Its gains are stated as
    "engineering hypotheses".
  - Eleven references for implementers (its §8).
  - A list of techniques to avoid on JavaScript engines (its §5).
- **How it was used: `adopted` as a work order, its beliefs tested as hypotheses.**
  - The milestones were taken in its order, under its own rule: before polishing a milestone of
    medium or large effort, run an unsound ceiling by hand wherever one takes about twenty minutes.
  - Counted for this dossier, 28 of its beliefs were contradicted by a measurement, 15 held, and 6
    held in part or were not tested ([considered_and_rejected.md](considered_and_rejected.md) §11).
  - Findings R192–R223 came from its milestones.
- **What it gave, as built:**
  - cp0.scm (P5.1, P5.2);
  - the one-boolean call ending (P5.3), in place of its effect analysis;
  - escape regions (P6.2), redesigned at the gate from its `throw`;
  - raw doubles across procedures, complex numbers as pairs, and reads hoisted above vector writes
    (P6.4), in place of its `Float64Array`s;
  - the interpreter's slots and primitives in place (P7.2), in place of its closure generation;
  - many smaller changes from Phases 0–4: the differential benchmark harness (P0.1), `case` as a
    `switch` (P2.4), `letrec` groups (P4.1), `call-with-values` in place (P4.2), and the `match`
    clause chain (P4.4).
- **Its references,** as this file tags them:
  - `adopted`: SRFI 45, Dybvig 1987 (named in its text, not its list of references), and Waddell,
    Sarkar and Dybvig 2005 (adopted before the plan);
  - `adapted`: Ashley and Dybvig 1994, Clinger 2006;
  - `rejected`: Fluet and Weeks, Maranget, Bour et al., Flatt et al. 2019, Feeley and Lapalme;
  - `recalled`: Waddell and Dybvig 1997;
  - `related-new`: Bruggeman et al. 1996.

  Four of its citations were wrong in author, venue or year: Waddell and Dybvig 1997, Fixing Letrec,
  Tail Modulo Cons, and Cheney on the M.T.A. ([bibliography.md](bibliography.md), items 15–21).
- **Where it ranks.** Tier 2 (rank 6a). It chose the work and the sources, but most of what was built
  differs from what it proposed, and its thesis was contradicted
  ([considered_and_rejected.md](considered_and_rejected.md) §11). The thesis was that the gap was a
  set of compiler techniques the literature already had.
