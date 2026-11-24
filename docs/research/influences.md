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
| Lazy BBV; Stopify; Loitsch 2007; WebAssembly/Hoot; Feeley and Lapalme 1987; self-optimizing AST interpreters | `rejected` or deferred | see [considered_and_rejected.md](considered_and_rejected.md) |
| V8's behaviour (OSR, TurboFan's inlining limit, function context specialization, hidden classes) | `consulted` (measured) | the platform model every code-generation decision was measured against |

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

### Tier 1 — the architecture

Without any one of these, the compiler would have a different shape.

| rank | influence | tag | why this rank | evidence |
|---|---|---|---|---|
| 1 | Pettyjohn et al. 2005, generalized stack inspection | `adapted` | The model the compiler is built on: ordinary calls on the native stack, the stack reified lazily, only when a capture unwinds it. It also gives the argument that a debugger needs the native stack. Without it the compiler would have been my first recommendation, Gambit-JS's explicit stack. | The capture-protocol lineage (`UNWIND`, the resumable twin, `reify`, unwinding) appears in 27 of 168 findings, 48 lines of the design document, and 19 of the 52 compiler and interpreter source files, with 328 mentions. It is convention B itself (R10–R14). |
| 2 | Marshall 2009, *An Unexceptional Implementation of First-Class Continuations* | `adopted` | It turns Pettyjohn's model into the mechanism actually used: the returned sentinel, a separate re-entry method, and assignment conversion as step 1. Ranked below Pettyjohn only because it refines that model. | Named in 11 findings, 11 design lines and 8 source files, including [../../src/compiler/emit.scm](../../src/compiler/emit.scm#L30)'s header. The 3,800-times throw cost was the cost argument for B. |
| 3 | R7RS-small | `adopted` (normative) | It made the problem hard: full multi-shot `call/cc`, proper tail calls, `dynamic-wind`, the numeric tower. With escape-only continuations, the compiler could have been plain JavaScript functions, as RacketScript is. | 18 findings, 9 design lines, 74 source files. "A refused capture is not acceptable in a shipped tier" ([../compiler_plan.md](../compiler_plan.md), *Decided*). |
| 4 | Thivierge and Feeley 2012 (Gambit-JS) | `rejected` as the design; `adopted` as a yardstick | The alternative the design was measured against. The bake-off that settled the architecture (R10–R13) was built around it, and it supplied the first benchmark set and the case against exceptions (R1). | 7 findings, including R1, R10–R13, R20–R22, and `experiments/stage2a/backend_a.js`. |
| 5 | V8's measured behaviour | `consulted` (measured) | The machine every code-generation decision after the design was fitted to: OSR exits, TurboFan's inlining budget, function context specialization, allocation-site pretenuring, slow paths in loops. It is not a reference, but no outside work shaped more of the code. | 24 findings (R120, R154, R163, R164, R165 among them), 22 design lines, 12 source files, 25 plan lines. |
| 6 | Source maps (ECMA-426, its scopes proposal) and DevTools | `adopted` | The goal that made B's second advantage decisive, a Scheme stack in the browser's debugger (R11). Also how that goal is delivered: frame names, source positions, Scheme's variables, ignore-listing. | 9 findings, 26 design lines, 13 source files (`sourcemap.scm`, `scopes.scm`); tasks 39 and 84. |

### Tier 2 — major subsystems and priorities

These shaped a subsystem, a policy, or the order of the work.

| rank | influence | tag | why this rank | evidence |
|---|---|---|---|---|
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

### Tier 4 — weighed, and no effect on the design

Read during the work and set aside: Stopify and Loitsch 2007 (assessment §E), lazy basic block
versioning (§C), Feeley and Lapalme and the self-optimizing AST interpreters (§F, deferred), Node
snapshots (§G), js_of_ocaml and wasm_of_ocaml (§D), the V8 code review on closure counting (it
explained R163 and changed nothing). See [considered_and_rejected.md](considered_and_rejected.md).

### Tier 5 — no influence

The 54 `recalled` and `related-new` entries of [bibliography.md](bibliography.md). Several are
nonetheless essential related work.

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

The compiler's other mechanisms have no outside source in the record:

- each procedure emitted twice, as a fast form and a resumable form;
- deep recursion moving compiled frames to the interpreter's heap stack;
- direct tail calls within a stack budget;
- switching a procedure back to its closure by its ratio of resumes to saves;
- running compiled code as its closures where it is debugged.

Whether any is new is the subject of [novelty.md](novelty.md).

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

---

## 7. Standards

- **R7RS-small** (key `r7rs`) — normative. Appendix A decides which library each procedure lives in
  (`CLAUDE.md`). Conformance is a stated constraint of the compiler: refusing valid R7RS is a bug
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **SRFIs** implemented in full as libraries, under the *Scheme first* rule that general helpers are
  SRFIs. These include 1, 125, 128, 151 and 152. The full list with citations is in
  [bibliography.md](bibliography.md).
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
