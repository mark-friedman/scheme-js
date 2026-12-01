# Ideas considered and not used

The approaches the compiler work weighed and did not adopt, with where each came from, why it was set
aside, the evidence, and what the record says would reopen it. A paper's design section is more
convincing when it shows the alternatives and why they lost, and several of these are negative
results worth reporting in their own right (see [notes_for_writing.md](notes_for_writing.md)).

**What counts here.** An idea is listed if it was proposed or seriously weighed and then not built,
built and removed, or built as a prototype and not kept. Each entry gives:

- **Source** — where the idea came from: a paper, another implementation, Mark, or me.
- **Why not** — the reason, with its evidence: a finding (R*n*, in
  [../compiler_findings.md](../compiler_findings.md)), a task (in [../compiler_plan.md](../compiler_plan.md)
  or [../compiler_plan_completed.md](../compiler_plan_completed.md)), an assessment, a decision made
  with Mark, or a session transcript (session id and date; see
  [sources/transcript_harvest.md](sources/transcript_harvest.md#sessions)). Where no reason was recorded
  this says so.
- **Reopen if** — the condition the record gives for revisiting it, or "none recorded".

**Not here:** procedures the compiler declines to compile. That is a feature of the design, described
in [design.md](design.md) and in [../compiler_design.md](../compiler_design.md), *What is declined*.

---

## 1. What kind of compiler

Mark's founding prompt (2026-09-18, session `fde7a519`) named three options he had thought about:
a bytecode VM perhaps with a JIT, WebAssembly, and transpiling to JavaScript. It asked for others.
The first answer, the same day, recommended JavaScript source and ruled out the other two.

### 1.1 A bytecode VM, perhaps with a JIT

- **Source:** Mark's founding prompt.
- **Why not:** on this platform the VM's dispatch loop would itself be JavaScript that V8 cannot
  optimize well. It would be written to avoid emitting JavaScript, which V8 *can* optimize: "self-defeating
  on this platform" ([../compiler_design.md](../compiler_design.md), *Target: JavaScript source*; session
  `fde7a519`, 2026-09-18). No bytecode prototype was built. The argument rests on the measured cost of the
  existing AST interpreter's dispatch (R0, R4–R7) and was not measured separately.
- **Reopen if:** none recorded.

### 1.2 A WebAssembly backend

- **Source:** Mark's founding prompt; Guile Hoot as the working example.
- **Why not, 2026-09-18:**
  - Wasm's stack-switching proposal had not shipped, so Wasm offered no continuation primitive. The
    same capture machinery would have to be built anyway.
  - Every call to JavaScript would cross a boundary, against constraint 1, interop. Checked against
    `webassembly.org/features` and the proposals repository that day
    ([sources/web_lookups.md](sources/web_lookups.md) §1).
- **Upheld:**
  - The first assessment: "Revisit only if stack switching ships and constraint 1 can be preserved
    across it" ([../compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md) §4.1).
  - Re-examined in the second, which weighed:
    - stack switching at phase 3, behind a flag in Chrome and Node;
    - JS Promise Integration shipped;
    - Hoot's explicit stack and `tailify` pass "at a cost in time and space";
    - a second backend to maintain;
    - DevTools showing WebAssembly instead of Scheme
    ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §D).
- **What it would buy:** the continuation class, where Scheme-JS is 34 times Chez's time and "nothing
  on JavaScript can" reach (same, §D).
- **Reopen if:** stack switching ships unflagged. Then a spike on a few kernels and on a page's
  interop (same, §D and *What to do next* item 4).

### 1.3 Compiling to JavaScript closures with CPS everywhere and heap continuations

- **Source:** one of the two routes listed in the codebase survey that opened the work (session
  `fde7a519`, 2026-09-18): "compile to JS with a CPS/heap-continuation calling convention (correct,
  ~5–20× faster, big rewrite)". It is the strategy of CHICKEN's Spock (Cheney on the M.T.A.); see
  [related_work.md](related_work.md).
- **Why not:** not pursued past that survey. The first recommendation, the same day, cited Thivierge and
  Feeley's measurement that the Gambit-JS model ran 2.9–6.8 times faster than the CPS-based Spock.
- **Reopen if:** none recorded.

### 1.4 Native stack with exception-based capture (Pettyjohn et al. as published; Scheme2Js)

- **Source:** the technique of Pettyjohn et al. 2005, one of Mark's three attached papers. Loitsch's
  Scheme2Js captures continuations by exceptions too.
- **Why not as published:** throwing to unwind is the technique's known weakness.
  - Marshall measured a throw on the CLR at about 3,800 times the cost of a return
    ([../continuation_implementation_techniques.md](../continuation_implementation_techniques.md), Paper 3).
  - Thivierge and Feeley measured the exception-based approach at 18.5–96 times slower on
    capture-heavy code (R1; session `fde7a519`, 2026-09-18).
- **What was used instead:** the technique was **adapted**, not dropped. Marshall's variant returns a
  distinguished value (`UNWIND`) through every frame instead of throwing
  ([../../src/compiler/emit.scm](../../src/compiler/emit.scm#L30)).
- **One `throw` that remained, and was removed:**
  - Invoking a continuation across compiled code threw a `ContinuationUnwind` that was a JavaScript
    `Error`, so it took a stack trace: half of `ctak`'s time.
  - Since task 96 it is a plain object, and `ctak` and `fibc` run compiled 1.8 and 4.3 times faster
    than interpreted (R139; [../compiler_design.md](../compiler_design.md), *What is declined*).
- **Reopen if:** not applicable; it was superseded.

### 1.5 Calling convention A: Gambit-JS's explicit frame stack (Thivierge and Feeley 2012)

- **Source:** Thivierge and Feeley 2012, read on 2026-09-18. It was **my first recommendation**
  (session `fde7a519`, 2026-09-18): one JavaScript function per lambda, Scheme frames in a JavaScript
  array, `heapify` on capture and `underflow` on return.
- **Why not:** the Stage 2a bake-off. Both conventions were built from one front end, and both ran
  all eight benchmarks, including the two with multi-shot continuations
  ([../../experiments/stage2a/](../../experiments/stage2a/)).
  - **Speed, R10.** Convention B was faster overall: 17.5 times the interpreter in geometric mean,
    against A's 13.0. B was up to 3.3 times faster on the normal path (`fib`, `tak`). A won only on
    three of the four capture-heavy programs, by 1.2–1.5 times.
  - **Visibility, R11.** For a Scheme recursion 12 deep, the JavaScript stack showed 1 Scheme frame
    under A and 13 under B. A debugger's call stack is rendered from the JavaScript stack, and a
    source map cannot invent frames.
  - **Where the costs fall, R13.** A needs a procedure to be resumable at every non-tail call, so it
    pays on the normal path. B pays only where a capture is possible, and pays in code size: B's
    output was 4.09 times A's (R12).
- **The plan's expectation, reversed.** The plan expected B to trade speed for debuggability. It said
  B would win "if its overhead is under ~2x"; there was no trade (R10;
  [../compiler_findings.md](../compiler_findings.md), Stage 2a decision).
- **A correction to the record:**
  - In a later question-and-answer session (`9c671d3a`, 2026-10-09) I said convention A "measured
    faster" and was rejected only for debugging. That contradicts R10.
  - [../compiler_design.md](../compiler_design.md) (*Calling convention B*) called A "the faster-measured
    design in the published literature" and said it "was rejected for a reason that is not about
    speed". That read as if the bake-off favoured A. It was corrected on 2026-11-06 to give both
    reasons.
  - The bake-off's own record is that B won on both counts. A paper should cite R10–R13.
- **Reopen if:** the requirement that DevTools show Scheme frames is relaxed. The heap-frame design
  is the only route to native-speed continuations on JavaScript, "so that hill is closed unless you
  relax that choice" (session `89713c94`, 2026-10-14).

### 1.6 Frames advanced in place, or cloned at capture

- **Source:** the obvious optimization of the interpreter's one-frame-per-call work in Stage 1.
- **Why not, R6:**
  - Frames are shared with every continuation captured during the call. Mutating them would let a
    multi-shot continuation see arguments evaluated after its capture.
  - Cloning at capture fails because `dynamic-wind` finds the common ancestor of two stacks by frame
    **identity**.
  - `tests/core/scheme/number_tests.scm` pins the behaviour, and the bake-off's prototypes had to pass it.
- **Reopen if:** not applicable; it is a semantic constraint.

---

## 2. The intermediate representation and optimizations

### 2.1 ANF or CPS over a control-flow graph

- **Source:** the original Stage 2b plan: "ANF or CPS over a control-flow graph, in the manner of
  Gambit's GVM or Guile's CPS-SSA", as what makes contification, inlining and unboxing expressible
  ([../compiler_findings.md](../compiler_findings.md), appendix, Stage 2b).
- **Why not, R16:**
  - The first increment lowered the interpreter's analyzed AST to a normalized tree. That tree
    records only tail position and local-versus-global reference: what code generation needs.
  - The tree inherits expansion, hygiene, renaming and internal-define hoisting, so both tiers agree
    on meaning by construction. The first assessment called this "the single cheapest decision in the
    project" ([../compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md) §4.1).
  - A CFG was deferred "until an optimization actually needs it".
- **Later.** The note after the canonical suite (R29, R30) put the IR argument "back on the table". The
  passes that came later — lambda lifting, liveness, loop contification, primitive inlining — were
  built over the tree IR in `src/compiler/ir.scm` (see [design.md](design.md)).
- **Reopen if:** an optimization needs a CFG. None has yet.

### 2.2 Direct calls to known procedures

- **Source:** the Stage 3 list in the original plan ("direct calls to statically known procedures").
- **Why not:** measured three times, and each time the ceiling was too low.
  - **2026-09-24.** Once global reads went through cells, "nothing measurable is left to save" (session
    `fde7a519`).
  - **Task 54(d).** Measured at 5–9%, and not built.
  - **R153, globals.** A closed world's gain on the call path is small; its gain is in the primitive
    guards.
  - **Task 138, local procedures (2026-10-18).** An unsound ceiling — direct raw-entry calls, no
    procedure test — gained 1.01–1.06 times on seven programs, 1.03 in geometric mean, and 1.04 on
    `earley`, whose time is in exactly such calls.
- **Reopen if:** none recorded. The ceiling says "not worth building for speed"
  ([../compiler_plan_completed.md](../compiler_plan_completed.md), 138).

### 2.3 An inliner of the compiler's own

- **Source:** task 121, *Inlining*, planned as a pass over the IR between lowering and generation.
- **Why not:** demoted on 2026-10-15 by task 115 (R154).
  - TurboFan refuses to inline nearly every procedure a program spends its time in, as over its
    bytecode limit.
  - Allowed to, V8 gained `nboyer` 1.5% and lost `deriv` 3% and `earley` 12%.
  - Our inliner could add only what V8 cannot prove, worth about 2% each in stack room and capture
    checks (R153).
- **Partly wrong, found 2026-11-30 (R191).** The library's higher-order procedures, placed at a call
  with a `lambda` written there, its body in the procedure's loop, gained `deriv` 1.18x, `sjscompiler`
  1.14-1.16x and `peval` 1.08-1.12x. V8 does not do this itself even where each call site has a loop of
  its own (1.014x). Over the suite it is 1.035x, so the rejection stands for inlining in general.
- **Reopen if:** a program whose procedures, inlined, would let the compiler remove something more
  ([../compiler_plan.md](../compiler_plan.md), 121). Met by task 172 for those procedures; building
  it is not yet decided.

### 2.4 Lazy basic block versioning

- **Source:** Chevalier-Boisvert and Feeley (ECOOP 2015, 2016); Saleil and Feeley for Scheme; the
  static form of Melançon, Feeley and Serrano (ECOOP 2024). Raised in the second assessment as "the
  standard answer to type tests".
- **Why not:** V8 already specializes our type tests once they have a form it can type.
  - Task 124 found the arithmetic's tests cost little.
  - `sum` with no test at all gained only 1.09 times, against 1.28 for the 32-bit test.
  - "Not worth its machinery on V8" ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §C).
- **Reopen if:** none recorded.

### 2.5 Continuations by generators or CPS, and the instrumentation systems grouped with them

- **Source:** the second assessment's §E. It grouped three systems as "every procedure made resumable
  on every call":
  - Stopify (Baxter et al., PLDI 2018), which the debugger research had also read
    ([../debugger_research.md](../debugger_research.md));
  - Loitsch's exceptional continuations (2007);
  - Thivierge and Feeley 2012.
- **Why not, as recorded:** "slower on the calls that matter; not an improvement", where convention B
  pays only at a capture ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §E).
- **The record is partly wrong, found while verifying this dossier**
  ([related_work.md](related_work.md); [bibliography.md](bibliography.md), correction 10):
  - **Generators and CPS** do fit the description. Stopify itself measured them about 2 and 3 times
    slower than its default strategy (§3), so the rejection stands for them.
  - **Loitsch 2007 and Stopify's default checked-return strategy** capture *lazily on the native
    stack*, the family convention B belongs to. They were not alternatives to B but earlier members of
    its family. Each puts restore code inside the function's one body, where B keeps a separate
    resumable form. Loitsch proposed B's twin (§4.3) and its sentinel (footnote 3).
  - **Thivierge and Feeley** is convention A, rejected in §1.5 on other grounds.
- **Reopen if:** none recorded. The correction changes the reason, not the decision.

### 2.6 Dropping each procedure's resumable form when it cannot capture

- **Source:** proposed by the bake-off itself (R12): an effect analysis proving that a procedure can never
  capture would drop most twins.
- **Status:** not rejected; **re-scoped twice**.
  - **For speed,** demoted by R153: no stack-room check measured 1.02 times, and no suspension check
    1.02 times. It remains a code-size task, since resumable forms are about half the generated code
    (R132; task 120).
  - **Re-scoped by task 140** (2026-10-18). Under the tier, generating resumable forms is half the
    compiling (R167). So task 143 is to make a resumable form when it is first needed.
  - **The constraint on that.** The CSP decision allows it only "as long as the eager form remains the
    CSP fallback" ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** already open, as 120 and 143.

### 2.7 Declining every procedure that can capture

- **Source:** the first decline policy. A procedure was declined if it could transitively reach
  `call/cc` or a control form ([../../src/compiler/safety.scm](../../src/compiler/safety.scm), whose old
  rule survives for `declineCaptures`).
- **Why not:** measured both ways (`--decline-captures`).
  - Declining won on three programs: `btsearch` 4.5 times, `fibc` 1.8, `ctak` 1.1–1.2.
  - It lost on five, by more: `quicksort` 21 times, `puzzle` 4, `maze` 3.8, `contfib` 2.9, `threads` 1.35.
  - Real libraries' captures are nearly all escapes: 98% of the corpus's control-form declines ended
    at `call/cc` ([../corpus_decline_results.md](../corpus_decline_results.md)).
  - The first assessment also warned that the reachability rule would hold back far more of a real
    program than of a benchmark.
- **What replaced it, task 37(a), R86, R90:** every procedure is compiled. One whose frames are resumed
  at least four times as often as they are saved, after a thousand resumes, is switched back to its
  interpreted closure for good ([../compiler_design.md](../compiler_design.md), *What is declined*).
- **Not built.** The escape fast path, task 37(b), would cover 9 of the corpus's 77 captures (R111),
  and its motivating cases already ran fast after task 96 (R139).
- **Reopen if:** none recorded.

### 2.8 Removing the reader's source span from every pair

- **Source:** the original Stage 2b list ("dropping the `source` field from every runtime-allocated
  `Cons`").
- **Why not:** task 53 measured it.
  - `earley` gained about 5%.
  - `sboyer` lost about 3%.
  - Nine other list programs were level.
  - Closed "not worth doing" ([../compiler_plan_completed.md](../compiler_plan_completed.md), 53).
- **Reopen if:** none recorded.

---

## 3. Value representation

### 3.1 Every inexact boxed, or exact integers kept as `BigInt`

- **Source:** the alternatives to task 43's representation.
- **Why not:** decided with Mark on 2026-10-05 and kept on 2026-10-06
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
  - **Boxing every inexact** would make every float operation allocate.
  - **Keeping `BigInt`** leaves fixnum loops at `BigInt`'s floor, 12 times a loop on numbers.
  - **What was chosen:** an exact integer is a JavaScript number in the safe range, and a `BigInt`
    beyond it. An inexact real is a number, or a `Flonum` box when its value is integral.
  - **Its costs, recorded:** `fibfp`, `fft`, start-up, and a few percent on the tier's sets (task 88, R121).
- **Reopen if:** task 88 waits for code outside the benchmarks that does heavy integral inexact
  arithmetic.

### 3.2 Strict Content-Security-Policy as a design constraint

- **Source:** raised by the first assessment (§4.2 I).
- **Why not:** decided on 2026-09-26 that strict CSP is not a stated target. It is kept as graceful
  degradation, which already worked: prebuilt tables install compiled libraries without generating
  code, and user code runs interpreted ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** not applicable. Any option needing `new Function` must keep an eager CSP fallback.

---

## 4. Interop and the runtime boundary

### 4.1 Conversion at the JavaScript boundary chosen by a setting

- **Source:** the existing `js-auto-convert` parameter.
- **Why not:** removed in task 81 (2026-10-01). A parameter would make one JavaScript call return
  different kinds of value as the Scheme beneath it changed, and would cost every call to a JavaScript
  function a look-up. Conversion is chosen by the entry JavaScript calls
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** none recorded.

### 4.2 Wrapping a compiled procedure only where it leaves Scheme

- **Source:** one of two designs weighed for task 72 (2026-09-30).
- **Why not:** "each exit it missed would be the bug again".
  - Instead, a compiled procedure's plain call faces JavaScript, as a closure's does, and compiled
    code calls its raw entry.
  - It is kept as the fallback ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
  - Its cost reappeared later: making a closure costs 15 ns compiled, where plain JavaScript's costs a
    few, because each compiled procedure is two functions (assessment of 2026-10-18, §B). Task 139
    measured the ceiling of a closure as one function at 1.08 times on the list class, and its sound
    version is task 142, open.
- **Reopen if:** already reopened, as 142.

### 4.3 The system's Scheme run through the program's interpreter

- **Source:** one of two designs for task 74 (2026-10-01).
- **Why not:** called directly, through `callSchemeProcedure`, the tier's Scheme runs compiled, outside
  the program's debugger. Applied through the program's interpreter, it would run there (R95)
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** a mode letting the debugger pause in the system's own code, which is wanted later (task 62).

---

## 5. Which language: the Scheme-first decisions

### 5.1 Write the compiler in JavaScript now, port it to Scheme once the design settles

- **Source:** my own argument. On 2026-09-20 I argued for deferring the port because "the design is
  *still moving*" (session `fde7a519`); three increments in a row then added about 900 lines of
  JavaScript to the compiler on that ground.
- **Why not:** R56. The argument "was sound every time it was made and the port receded every time".
  - It was decided on 2026-09-23 that new compiler code starts in Scheme.
  - On 2026-09-29 Mark widened that to the whole system
    ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*; `CLAUDE.md`, *Scheme first*).
- **Reopen if:** not applicable.

### 5.2 The primitives ported to Scheme

- **Source:** task 61 (strings, lists, vectors and others above their cores) and task 65 (the numeric
  tower's dispatch).
- **Why not:**
  - **Strings, R113.** Over only `string-length`, `string-ref`, `string-set!` and `make-string`,
    compiled Scheme made `string-append` 66 times slower, `substring` 22 and `string=?` 40. A string
    keeps its JavaScript text until changed, and a character loop gives that up.
  - **Numbers, R119.** The tower's dispatch was at most about 15% of the bignum programs, so the port
    would buy no speed and risk the fixnum and flonum classes.
  - Decided with Mark on 2026-10-03 and 2026-10-05. The rule became "the primitives stay JavaScript;
    what is above them is Scheme".
- **Reopen if:** none recorded.

### 5.3 The evaluator in Scheme

- **Source:** task 68, following the system-wide Scheme-first rule.
- **Why not:** built, and closed with Mark on 2026-10-11. `(scheme-js evaluator)` ran every suite as
  the default interpreter but:
  - took 1.06 times the JavaScript evaluator's time on the ceiling's kernels, 1.23 on the canonical
    suite interpreted, and up to 1.9 on `parsing`;
  - added about 0.7 MB to the bundle;
  - hit V8 optimization cliffs and needed a bootstrap of its own, "for no user-visible gain"
    ([../compiler_plan_completed.md](../compiler_plan_completed.md), 68; findings R148–R151).
- **Where it is kept:** the branch `evaluator-in-scheme-investigation`, unmerged, for reference.
- **Reopen if:** Mark reopens task 68.

### 5.4 Library-system bootstraps

- **Source:** three designs for task 64 (2026-10-03).
- **Why not the two alternatives:**
  - **A compiled seed image installed without running source** would have required building that
    mechanism first.
  - **The library system written in the subset of Scheme that exists before `(scheme core)` loads**
    — no `cond`, `case` or records — was rejected "as not idiomatic".
- **Chosen:** a seed loader of about 60–100 lines of JavaScript
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **What the estimate missed, R109.** It was 5–10 ms a start; the start grew by 77–118 ms. The
  chosen design accepted reading and running the library system's source at every start until tables
  install without running source (tasks 69, 63).
- **Reopen if:** none recorded.

### 5.5 Liveness without importing SRFI 151

- **Source:** two alternatives for task 80. Liveness could call the library's internal `%` primitives
  without importing it, or use lists until starting a library was cheap.
- **Why not:** the first would have the compiler use what is internal to a library; the second was
  slower. Bit sets cut compiling by a tenth, and by two fifths for a large procedure, at 6.5–11 ms on
  every start of the compiler ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** not applicable.

### 5.6 Regular expressions as a capability the compiler's Scheme needs

- **Source:** the list of capabilities to build as Scheme libraries.
- **Why not:** deliberately left off. The compiler only needed text scanning because the emitter produced
  strings, and a Scheme emitter producing data removes the need (same section).
- **Reopen if:** not applicable.

---

## 6. Macros

### 6.1 Procedural macros with phase separation

- **Source:** two alternatives for increment 4 of task 45 (2026-10-05):
  - a fixed, fresh `(scheme base)` environment for every transformer;
  - R6RS's `(import (for lib expand))`.
- **Why not:**
  - **A fresh `(scheme base)`** keeps phases apart but leaves a library no way to use its own helpers.
  - **R6RS's `for … expand`** needs a second instance of each library, beyond R7RS.
  - **Chosen:** the one-instance model of Chibi, Gauche and Guile. The price is that expansion can see
    the library's state as it runs ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*;
    [../../src/core/scheme/expander.scm](../../src/core/scheme/expander.scm#L259)).
- **Reopen if:** none recorded.

### 6.2 `letrec` by a list-based macro

- **Source:** the earlier `macros.scm`, where `letrec` was defined by a macro that binds through
  `(let ((temp (list init ...))) …)`. That is a technique for writing `letrec` in a Scheme that lacks
  it.
  - **Who wrote it.** The code and findings credit it to Al Petrofsky, but it is Oleg Kiselyov's
    `letrec^^`, posted on 21 May 2001 in a comp.lang.scheme thread Petrofsky started
    ([bibliography.md](bibliography.md), correction 4).
- **Why not:** it erased the binding structure a compiler needs. Compilers deliberately recover that
  structure: Waddell, Sarkar and Dybvig's "Fixing Letrec", and Guile's `<fix>`.
  - `letrec` became a core form, and unassigned lambda bindings became directly callable
    ([../compiler_findings.md](../compiler_findings.md) around line 1186;
    [../../src/core/scheme/macros.scm](../../src/core/scheme/macros.scm#L62)).
  - Petrofsky's pitfall 8.1, which is his, remains a test (`tests/core/scheme/r7rs-pitfalls.scm`).
- **Reopen if:** not applicable.

---

## 7. Tiering policy

### 7.1 When the tier compiles

- **Source:** the alternatives for task 80, measured on 2026-10-02 and again on 2026-10-06 (task 91) on
  `run_tier.js --set all`, with today's policy run twice as a control.
- **Why not:**
  - **A library's procedures compiled at their first call** made 21 of the corpus's 22 test programs
    slower than with no tier.
  - **Waiting a hundred calls** cost one program 31%.
  - **For a program's own procedures,** no simple change won. Compiling at definition only what
    loops cost the page programs 35–41%, and `cpstak`, `quicksort` and `graphs` 2–4 times.
  - **Chosen:** a library's procedures wait ten calls; a program's keep their rule
    ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** none recorded.

### 7.2 Debugging compiled code by deoptimizing it, before the tier ships

- **Source:** the plan before the first assessment, which gated enabling the tier (task 30) on a
  per-procedure deoptimization mechanism (task 29).
- **Why not:** the assessment proposed a v1 policy instead: "debugger enabled ⇒ user code runs
  interpreted". It satisfied full fidelity at almost no cost and unblocked the tier
  ([../compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md) §1). What shipped
  generalized it: closures switched back while debugged
  ([../compiler_design.md](../compiler_design.md), *Running compiled code as its closures where it is
  debugged*).
- **Reopen if:** not applicable.

### 7.3 Code compiled on an import's primitive when the import changes

- **Source:** two alternatives for task 123 (2026-10-15):
  - keep the guard tests in code compiled while the program could be debugged;
  - withdraw the debugger's exemption to assign a closed unit's imports.
- **Why not:** Mark chose the third option instead: such code falls back to interpreted closures
  ([../compiler_plan.md](../compiler_plan.md), *Decided, so not open*).
- **Reopen if:** none recorded.

### 7.4 What compiled code may assume about a global

- **Source:** how other systems settle it.
  - **Recompile what assumed a binding when the binding changes.** This is how V8 treats JavaScript's
    globals.
  - **Let the change happen and the compiled code miss it.** This is Guile's declarative modules and
    Gambit's `block` declaration.
  - **Treat a page's scripts as one program.**
- **Why not, each in turn** ([../compiler_design.md](../compiler_design.md), *What a unit may assume:
  closed and open*):
  - **Recompiling** needs every binding to keep a record of the code that relied on it. A frame
    already running would keep the old assumption, with no on-stack replacement to move it. It
    waits for a need to patch running programs.
  - **Letting compiled code miss the change** fails silently.
  - **One program per page** doesn't fit how a page loads: scripts arrive one at a time, and the
    console can add to the environment at any moment.
- **Chosen,** decided with Mark on 2026-10-14 and 2026-10-15:
  - A unit that begins with import declarations is **closed**: assigning one of its imports is an
    error when the assignment is expanded, as in Racket and Chez.
  - Every other unit stays **open**, as the REPL is.
  - The precedent was that every native compiler in the comparisons is told as much: Gambit's
    `block` and `standard-bindings`, Racket's modules, Chez's top-level programs, and R7RS 5.6.1.
- **What it bought** (ceiling, R153): leaving out the test that an inlined primitive's global still
  holds the primitive gained 1.16 times. Calling known procedures directly gained nothing.
- **Reopen if:** a need to patch running programs, for recompilation.

---

## 8. Evaluator and start-up

### 8.1 A closure-compiling or self-specializing evaluator

- **Source:** Feeley and Lapalme 1987, as Gambit's interpreter and Petite Chez do it; Würthinger et al.'s
  self-optimizing AST interpreters, 2012 ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §F).
- **Status:** not rejected, **deferred on evidence**. Task 125 waits until interpreted time is shown to
  matter. Task 140 (2026-10-18) found the evaluator is 2–16% of a program's first run under the tier
  ([../compiler_plan.md](../compiler_plan.md), 125).
- **Reopen if:** cold code, start-up or debugging show that interpreter speed matters to users.

### 8.2 Start-up from a V8 heap snapshot

- **Source:** Node's `--build-snapshot` / `--snapshot-blob`.
- **Why not now:** it works only for a single bundled script, not yet ES modules. With the compile cache
  on, a one-line program already starts in 0.255 s. A page's repeat visits get V8's code cache anyway
  ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §G).
- **Reopen if:** the CLI's start-up comes to matter.

---

## 9. Tools and method

### 9.1 The Chrome DevTools extension debugger

- **Source:** the project's earlier work (the `debugger-take-3` branch: a standalone extension window,
  probes and a CDP bridge).
- **Why not:** Mark stated on 2026-09-26 that the extension is not a goal; source maps were to obviate it.
  On 2026-10-04 he decided the branch is ignored ([../compiler_plan.md](../compiler_plan.md), *Decided,
  so not open*).
  - **What made this possible:** convention B. One live Scheme frame is one JavaScript frame, so
    DevTools itself can show and step Scheme (R11; task 84).
- **Reopen if:** not applicable.

### 9.2 The project's own eight benchmark programs as the measure of progress

- **Source:** Stage 0. I wrote eight programs, "four" of them described as Thivierge and Feeley's.
- **Why not:**
  - **R20.** The suite was overfitted to the optimizations it measured. 98.0% of its calls were on a
    primitive the compiler inlines, against 34.2% in the repository's own Scheme test files. The tier's
    speedup was about 12 times on the suite and 1.39 times on those files.
  - **R22.** Two errors in its description. The paper's set is seven, not four, and the project's
    `threads` was written from a description and is not the paper's `threads10`.
- **What replaced it:** the canonical `ecraven/r7rs-benchmarks` suite (Larceny, from Gabriel and Gambit),
  vendored at a pinned commit and reported per workload class, never blended. Mark's caution came
  with it (2026-09-19, session `fde7a519`): the repository's own test files are "code for a particular
  purpose which might not generalize", so they should count without being over-weighted.
- **Reopen if:** not applicable.

### 9.3 Smaller ideas measured and not built

The project's habit is to measure an unsound upper bound — a *ceiling* — before designing, and to
drop an idea whose ceiling is too low. Each ceiling here is in [results.md](results.md) §6 with
its numbers.

| idea | why not | source | reopen if |
|---|---|---|---|
| Lexical addressing in the interpreter (Stage 1, item 3) | variable lookup was about 15% of run time, so at most about 1.17 times | R4 | none recorded |
| The optimization the profile suggested next, in Stage 2 | a 7% regression | R19 | none recorded |
| Skipping the lookup of a callee's raw entry | one call-path cost was worth 1.5 times, this one nothing | R66 | none recorded |
| Direct calls to known procedures in an open world | nothing left to save once global reads were cells | R68 | none recorded |
| Hash tables for the lowering's environments | the lists average 1.85 entries (`assq`) and 6.8 (`memq`) | task 17 | none recorded |
| A vector access's checks inlined | slower than calling the primitive | R72 | none recorded |
| Unbounded direct tail calls | not always cheaper than the trampoline, and overflowed the stack on two programs | R73 | kept, with a stack budget |
| Type and range inference for small integers | not needed: a 32-bit test was enough to skip their tests | R162 | none recorded |
| Omitting the resumable forms that can never run | 1.9% of the generated code | R132 | the remaining lever is not making resumable forms at all (2.6) |
| The inner loops of procedures the tier declines | few procedures stay declined since 37(a); 9 of the corpus's 2,422 definitions | task 58 | none recorded |
| Compiling top-level forms eagerly | the test files went from 1,678 to 2,671 ms | task 112 | none recorded |
| A program's library code apart from the compiler's | the list class 2% at most, against 23 ms more for a page | task 95, R138 | a remedy proportional to use, if it comes to matter |
| Sharing one library instance between registries | not a contained change; a per-program copy costs 65 ms of start-up | task 137 | Mark's choice, open |
| Remainder by division in the division primitives | 15% slower in Node | task 104 | none recorded |

### 9.4 Deciding on kernels alone

- **Source:** the canonical suite's kernels: a handful of procedures and one hot loop each.
- **Why not:** on the tier's policy "they pointed the wrong way" (task 80). Decided on 2026-10-02 with
  Mark: decisions about compiling, and about ports, are also measured on the repository's test files,
  the corpus's test programs and synthetic page-shaped programs (`run_tier.js --set all`)
  ([../compiler_plan.md](../compiler_plan.md), preamble).
- **Reopen if:** not applicable.

---

## 10. Code generation and runtime details

The smaller alternatives weighed inside the design, mostly recorded in module headers. Each was tried
or measured, and the measurement decided. Paths are relative to the repository root. Line numbers are
as of the snapshot.

| idea | why not | source |
|---|---|---|
| Copying assigned locals into a saved frame | wrong: an assignment made after a capture must be visible when the continuation is invoked again, and to every closure over the variable. Boxing costs 2–7% | R14, R49, task 8; `docs/compiler_design.md` *Boxing, and why copying was wrong* |
| Declining every procedure with an assigned local, instead of boxing | 16.05 times on the declining-cost vector, against 4.40 for boxing | `docs/compiler_design.md`, same section |
| Emitting each nested procedure inside both forms of its parent | the code grew by about 2 times per level of nesting (the twin of a twin) | R44; `src/compiler/lift.scm` header |
| Lambda lifting as the cure for the code-size blow-up | the wrong cause: the blow-up was `let`. Lifting came later, for its own reasons (R51) | R47 |
| Saving every local at every suspension point | quadratic; frame literals were 57% of the generated code in the benchmark corpus | `src/compiler/liveness.scm:5-9` |
| Liveness computed over the IR | misses temporaries the IR has no name for, live across a call | `src/compiler/liveness.scm:11-16` |
| Liveness sets as lists | most of the analysis: a large procedure has hundreds of locals live across its call sites | `src/compiler/liveness.scm:26-30`; SRFI 151 bit sets kept despite 6.5–11 ms at start |
| Saved frames as object literals | V8 pretenured them | R164, task 135 |
| Saved frames as classes | 7 ms at start-up, against 2 ms for constructor functions | `src/compiler/emit.scm:642-649` |
| Copying the frame on each resume | frames are shared instead, which multi-shot re-entry allows because a resume never changes them | `docs/compiler_design.md`, *The capture protocol* |
| A depth bound counted in calls, or reset per chain of tail calls | it does not bound the stack | R73 |
| Direct tail calls in the resumable form too | code size | `src/compiler/emit.scm:513-516` |
| The tail call's fallback written out in full at each site | 9% larger code | `src/compiler/emit.scm:2182-2186` |
| Testing the callee before the stack room | `earley` slower | `src/compiler/emit.scm:2178-2181` |
| Counting depth by adding before and subtracting after each call | 5–12%, against 1–4% for storing an estimate before the call | R75 |
| A stack-room limit at a quarter of the stack | `earley` a fifth slower | `src/core/interpreter/unwind.js:257-268` |
| Moving frames to the heap one at a time | memory blow-up | R75 |
| Finishing a move to the heap in the driver | `earley` 23% slower, all of it garbage collection | R140 |
| Asking the environment on every primitive use, or caching per procedure | replaced by a cell per primitive name, kept intact by the interpreter, so a guard is one load | R61; `src/core/primitives/primitive_bindings.js` header; `docs/compiler_design.md` *Inlined primitives* |
| Taking a box inline in every generic numeric operation | slower on `fft`, the program made of boxes | R121 |
| The 32-bit test as a separate conditional | `triangl` 3–5% slower | `src/compiler/inline.scm:113-118` |
| The non-procedure check inside the call expression, or by `try`/`catch` | `divrec` 9% slower; interpreted callees 15% slower | `src/compiler/emit.scm:1939-1953` |
| Libraries as closed units | 1.00–1.03 times once the primitive guards were gone | task 122, R153 |
| The lowering kept in JavaScript | fast, but it "told us nothing" about Scheme as a language for compilers, which is part of why the compiler is in Scheme | `src/compiler/lowering.js:14-20` |
| Compiling every definition as it is bound | 0.5–2.5% slower | R144 |
| A ten-call threshold for unnamed closures | the corpus 12% slower | task 130 |
| Compiling top-level forms that only make procedures | leaves no closure for the debugger to switch back to | `src/compiler/tier.scm:378-399` |
| Sharing the library registry with the compiler | keeps the program's and the compiler's library states apart, for a cost tasks 95 and 137 later measured | `docs/compiler_design.md` (self-hosting section) |
| Setting a function's `name` after creating it | forces dictionary-mode properties | R110 |
| A prebuilt table's staleness checked by parameter names | renaming varies from one interpreter instance to the next; arity and a source fingerprint (FNV-1a) are checked instead | `src/compiler/prebuilt.js:41-51, 83` |
| Compiling the standard library at bootstrap | about 20 ms of 71 at start-up, and needs `new Function`; prebuilt tables instead | `src/compiler/prebuilt.js:11-22` |
| A string kept as JavaScript text until first changed | impossible: identity must hold across the change | R89 |
| An escape-by-throw design for every exception form (proposed by the first assessment) | wrong for most of them: a handler runs before anything unwinds, `raise-continuable` returns, and `dynamic-wind` must re-enter | `docs/compiler_plan.md` (task 37's evidence); `docs/compiler_design.md` *What is declined* |
| A macro's expansion as a source-map scope, to step into | DevTools steps by mappings, not scopes | R147 |
| Switching the whole program to interpreted while it is debugged | 1.6 s against 0.15 s for switching only what is needed | `docs/compiler_design.md`, *Running compiled code as its closures where it is debugged* |
