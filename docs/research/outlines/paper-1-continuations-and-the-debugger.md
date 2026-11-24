# Paper 1 — First-class continuations without hiding the stack

**Type.** Systems paper: design, implementation, evaluation.

**Working titles.**
- *One Frame per Frame: Compiling Scheme's First-Class Continuations to JavaScript Without Hiding the
  Stack*
- *Keeping the Browser's Debugger: Multi-shot Continuations on the Native JavaScript Stack*
- *Unexceptional Continuations for JavaScript*: a nod to Marshall, though it may read as a claim on his
  idea.

**Thesis, in one sentence.** A Scheme compiler targeting JavaScript can make each live Scheme frame one
JavaScript frame, so that the browser's own debugger shows and steps the Scheme stack, and still
support full multi-shot `call/cc` and proper tail calls. On V8 this is faster overall than the
explicit-stack design that hides the stack, and it gives up speed only on capture-heavy programs.

**Audience.** Scheme and Lisp implementers, and people who compile other languages to JavaScript.

**Venue and format.** In order of fit (details in [README.md](README.md), *Venues*):
- **the Scheme and Functional Programming Workshop:** 6-12 pages, two-column. Thivierge and Feeley
  appeared there;
- **MPLR's research track:** 12 pages;
- **ELS:** 8 pages, as a shorter version.

DLS, the old home of Whalesong, no longer runs. The section lengths below assume about 12 pages; for
ELS, cut §4.4, §5's detail and §6.3.

**Running example** (Thivierge and Feeley's device). Carry one small procedure through every stage:
- the Scheme;
- its fast form;
- its resumable form;
- a capture through it;
- the DevTools screenshot of it paused.

`fib` is too simple for the capture. Use the `inner`/`middle`/`outer` program of
[../design.md](../design.md) §6, or a three-procedure generator.

**Status of the evidence.** Most of it exists. Re-measure the bake-off and the stocktake before
submission (see *Before writing*).

---

## The argument in five points

1. **The problem.** Every Scheme→JavaScript system so far either hides the Scheme stack or pays on
   every call.
   - An explicit frame array or heap continuations: Gambit-JS, Whalesong.
   - CPS: Spock.
   - Instrumenting every function, or exceptions on every capture: Scheme2Js, Stopify.
   - The cost is debugging: a source map can relabel JavaScript frames but cannot invent them.
2. **The design.** Pettyjohn et al.'s lazy native-stack capture, with Marshall's returned sentinel,
   compiled rather than interpreted:
   - a fast form per procedure that is plain JavaScript;
   - a separate resumable state machine per procedure, used only on re-entry;
   - deep stacks moved into the interpreter's heap stack by the same protocol;
   - the compiler as a tier over a permanent interpreter, sharing one continuation representation.
3. **The measured choice.** Built from one front end, the native-stack design beat the explicit-stack
   design overall on V8, and showed 13 Scheme frames on the JavaScript stack where the other showed 1.
4. **The whole system** runs the R7RS suite within 2.05–6.04 times Chez's time on most workload
   classes, and faster than Gambit's JavaScript backend in every class. Continuations are the price,
   31.7 times Chez's time, and the paper should say so.
5. **The costs are measured,** and they are where the design said they would be: code size and
   compile time for the resumable forms, and work per frame at each capture.

---

## Section by section

### 1. Introduction (about 1.5 pages)

**Points to make:**
- **The motivating constraint.** Scheme in the browser should interoperate with JavaScript, keep
  R7RS's control features, and be debuggable with the tools developers already use.
- **The conflict.** JavaScript has no way for a program to read or reinstate its own stack, so every
  Scheme→JavaScript system so far chose a representation that either hides the stack from the debugger
  or adds work to every call.
- **The question:** can one keep native frames *and* full multi-shot continuations *and* be fast?
- **The answer, with two or three headline numbers** (from *Evidence* below): B against A overall; the
  13-against-1 stack shape; the distance to Chez and to Gambit-JS.
- **Contributions** (each phrased "to our knowledge"; see [../novelty.md](../novelty.md)):
  1. the design as a whole (§3–§5);
  2. a head-to-head comparison of native-stack and explicit-stack designs for full continuations on a
     modern JIT (§6.1);
  3. moving compiled frames into an interpreter's own stack, so one mechanism serves capture and deep
     recursion, and interpreted and compiled code alternate in one continuation (§4.3–§4.4);
  4. an evaluation against nine implementations, with the design's costs measured (§6.2–§6.4).

**Reasoning.** The contributions must not claim any single element as new. Each has prior art
([../related_work.md](../related_work.md) §3). State the novelty as the combination, plus the twin
built and measured, plus migration into the interpreter, plus the measurements.

**Evidence:** R10, R11 ([../results.md](../results.md) §3.1); stocktake of 2026-11-07
([../results.md](../results.md) §4.1).

**Figure 1.** A DevTools screenshot of a paused compiled Scheme program: the call stack with Scheme
procedure names, the source pane on the `.scm` file. Taking it is a to-do (see *Before writing*).

### 2. Background (about 1.5 pages)

**Points to make:**
- **What `call/cc` demands of a representation.**
  - Multi-shot re-entry, including capture during argument evaluation.
  - `dynamic-wind` finds the common ancestor of two continuations by frame identity, so frames can be
    neither mutated nor cloned at capture (R6).
  - Proper tail calls.
- **What JavaScript offers.** A native stack with no reification. Exceptions that are costly to
  throw. ES2015 proper tail calls, which only Safari implements. No stack switching outside WebAssembly
  proposals.
- **The design space,** as a table: approach / normal-path cost / capture cost / stack visible to the
  debugger / examples. Rows: CPS everywhere (Spock); explicit frame stack (Gambit-JS, Whalesong);
  exception-based lazy capture (Scheme2Js; Pettyjohn et al.); flag-checked lazy capture with
  single-body restore (Stopify); generators; WebAssembly with an explicit stack (Hoot).
- **Pettyjohn et al.'s idea and Marshall's refinement,** in half a page: frames save themselves as a
  capture unwinds them, and the unwind is signalled by returning a sentinel rather than throwing. A
  throw on the CLR costs about 3,800 times a return.

**Reasoning.** The table sets up the contribution. Every row either hides the stack or pays on every
call, and the reader should see the empty cell before §3 fills it.

**Evidence:**
- [../related_work.md](../related_work.md) §1–§2;
- [../sources/verification_continuations_and_js.md](../sources/verification_continuations_and_js.md),
  for the page and section pointers into each paper.

**Cite:** the must-cite list of [../related_work.md](../related_work.md) §5, items 1–6.

### 3. The design: calling convention B (about 3 pages)

**3.1 Two forms of every procedure.**
- **The fast form** is straight-line JavaScript. A non-tail call is a JavaScript call; a tail call is
  made directly while there is stack room, and otherwise returned to a trampoline as a `TailCall`.
- **The resumable form** is the same body as a `switch`-based state machine over its suspension points.
- **One emitter with a mode** produces both, with names allocated in the same order, so the frame the
  fast form fills is the frame the twin reads.
- **Figure 2.** `fib`'s fast form beside its twin, from [../design.md](../design.md) §5. Use a smaller
  example than a real benchmark.
- **Evidence:** [../../src/compiler/emit.scm](../../../src/compiler/emit.scm#L1) header; [../design.md](../design.md) §5.

**3.2 The capture protocol.**
1. `call/cc` above compiled frames abandons its interpreter run.
2. Each compiled caller tests for `UNWIND` after its non-tail call and saves its live locals.
3. It returns `UNWIND` itself, so each frame beneath does the same.
4. The interpreter stacks the saved frames into the continuation.
- A capture made by compiled code itself throws nothing.
- **Figure 3.** The `inner`/`middle`/`outer` example of [../design.md](../design.md) §6: the generated
  `R.capture`, `R.reify` and `return $UNWIND`.
- **Evidence:** [../../src/core/interpreter/unwind.js](../../../src/core/interpreter/unwind.js#L1) header
  (the four steps).

**3.3 What a frame saves.**
- **Liveness over the twin's statements, not the IR.** Temporaries the IR has no name for can be live
  across a call.
- **Bit sets.** Liveness sets are SRFI 151 bit sets.
- **Frame constructors.** Saved frames are made by a per-shape constructor, not an object literal,
  because V8 pretenured literals into the old generation (R164).
- **Evidence:** liveness took generated code for the corpus from 12.75 to 5.93 MB (task 14);
  [../design.md](../design.md) §6.

**3.4 Multi-shot correctness.**
- **Frames are never changed after saving.** The twin reads them and never writes them, so a
  continuation invoked again finds its frames as saved.
- **Assigned variables are boxed**, so their assignments are shared across re-entries.
  - Cite Marshall's step 1 and Orbit, **not** Pettyjohn ([../bibliography.md](../bibliography.md),
    correction 3).
- **The bug that showed it.** `threads` returned 0 instead of 4000 until boxing (R14).

**3.5 Tail calls.**
- **Direct while there is room.** A tail call is made directly within a stack budget counted in
  estimated slots. A budget counted in calls does not bound the stack (R73).
- **Room, not depth.** Storing the room left before each call costs 1–4%, against 5–12% for counting
  depth up and down (R75).
- **Prior art.** Cite Schinz and Odersky, Gambit-JS's branch-destination calls, and js_of_ocaml's
  `tc_depth`.

**Reasoning for §3 overall.** Show the mechanism through generated code; reviewers of Thivierge and
Feeley's and of Stopify's papers expect it. Keep the semantics argument (§3.4) explicit, because
multi-shot correctness is the hard part.

### 4. Integrating with an interpreter tier (about 2 pages)

**4.1 Why an interpreter beneath at all.** It is the CSP-safe mode, the differential oracle, the
debugger's full-fidelity tier, and the compiler's own bootstrap ([../design.md](../design.md) §22,
[../../docs/compiler_plan.md](../../compiler_plan.md) *Decided*).

**4.2 Alternating tiers inside one continuation.**
- **Passing the unwind on.** A nested interpreter run that compiled code called adds its own frames and
  passes `UNWIND` on (`Interpreter.unwindsOut`).
- **Finishing the capture.** The first run that cannot pass it on stacks everything in order.
- **JavaScript callers bound the capture.** A JavaScript caller that is not compiled code bounds the
  capture, which then works as an escape, exactly as with no compiled code.
- **Evidence.** Task 30 removed a refusal reachable with no user code compiled ([../novelty.md](../novelty.md) §5).

**4.3 Deep recursion by the same protocol.**
- **Moving frames.** A procedure entered with no room records a pending call and returns `UNWIND`.
  The frames beneath move into the interpreter's stack as one linked `MovedFrames`, and each finishes
  later in its twin.
- **The numbers:**
  - before the move, compiled code overflowed at about 5,900 levels (R74);
  - compiled `map` with an interpreted procedure now runs 100,000 elements in 110 ms and a million in
    0.8 s, where the interpreter takes 4.5 s;
  - alternating-tier recursion reaches 100,000 levels.
- **Evidence:** [../design.md](../design.md) §7; [../novelty.md](../novelty.md) §4.
- **Prior art.** Pyret and Stopify move frames off the stack too, but resume them as compiled code.

**4.4 When compiling a capturing procedure doesn't pay.**
- **The switch-back rule.** The runtime counts saves and resumes per procedure. Once resumes reach both
  1,024 and four times the saves, the procedure switches back to its interpreted closure.
- **Why at run time.** Declining capturing procedures statically won 3 programs and lost 5, by up to
  21 times (R90).
- **Evidence:** [../../src/compiler/tier.scm](../../../src/compiler/tier.scm#L436); [../novelty.md](../novelty.md) §6.

**Reasoning.** This section is what no prior JavaScript system has. Spend the space here, rather than
on the tail-call details.

### 5. Debugging compiled code (about 1 page)

**Points to make:**
- **What the engine needs to show Scheme frames** (task 39):
  - frame names via keyed function literals (setting `name` later makes properties slow, R110);
  - `sourceURL`;
  - source maps from the reader's spans through expansion and lowering;
  - ignore-listing of the runtime, so a step goes from Scheme to the page's JavaScript and back
    (task 84).
- **Scheme variables via ECMA-426's scopes proposal**, written by `scopes.scm`.
  - **State the limit honestly.** Chrome 157's Scope pane shows them only with the browser feature
    `DevToolsSourceMapScopesInSourcesPanel` on, off by default; Chrome 146's never asked for them
    (R146), and drops a map in the current format ([../bibliography.md](../bibliography.md),
    correction 12).
- **What a source map cannot do.** It cannot resurrect a binding optimized away, so a debugged procedure
  runs as its interpreted closure. The idea is Hölzle, Chambers and Ungar's (1992). The mechanism here
  is per procedure, without on-stack replacement.
  - **Pausing inside a nested run.** A breakpoint inside a synchronous nested run is honoured by moving
    the compiled frames beneath it to the heap.
  - **The measured cost:** 0.15 s against 1.6 s for switching the whole program.
- **Evidence:** [../design.md](../design.md) §19, §22; R146, R147; `tests/devtools/` drives DevTools' own
  front end headless.

**Reasoning.** This is the payoff the whole design is for. Without it, convention B is only a speed
result. Show the screenshot.

### 6. Evaluation (about 3–4 pages)

**Methodology, as bullets** (Serrano and Findler's layout):
- **Machine and runtime.** Apple M1 Pro; Node v24.11.1.
- **The suite.** `ecraven/r7rs-benchmarks` at commit `85f6acdc`: 51 programs plus Scheme-JS's own
  compiler as a 52nd, `sjscompiler`.
- **Workload classes,** reported per class and never blended.
- **The protocol** of `compare_r7rs.js`: calibrate a count, take samples, report the median, with each
  program's answer checked before its time is kept.
- **The comparison configurations,** and the modes chosen for them (Kawa `--full-tailcalls`, Racket CS
  three ways).
- **Comparability rules,** in the manner of Marr et al.'s *Are We Fast Yet?*: the same sources for
  every implementation, upstream's preludes, R7RS-required tail calls, the declarations each native
  compiler was given.
- **Statistics.** Report geometric means with a geometric standard deviation or bootstrap confidence
  intervals. Thivierge and Feeley's tables had no variance, and today's reviewers would not accept that.
- **Evidence:** [../results.md](../results.md) §1.

**6.1 RQ1: native stack against explicit stack.** Frame it, as Thivierge and Feeley did, as a
comparison of *approaches, not compilers*: both prototypes come from one front end, neither has
inlining or unboxing, and both were checked for correct answers before timing.
- **Table 1.** R10's eight programs.
  - Geometric mean over the interpreter, medians of 20 processes: B 17.7 times (17.3–18.0 across
    processes), A 13.0 times (12.6–13.2); R10's single run gave 17.5 and 13.0
    ([../../../benchmarks/results/bakeoff-variance-2026-11-07.md](../../../benchmarks/results/bakeoff-variance-2026-11-07.md)).
  - B up to 3.2 times faster on calls; A 1.2–1.5 times faster on three of four capture-heavy programs.
- **Table 2.** Stack shape: 13 frames against 1 (R11).
- **Code size.** B 4.09 times A (R12). The cost is where R13 predicts: A pays on the normal path, B in
  code size.
- **Reasoning.** This is the result most likely to be new to readers, because Thivierge and Feeley's
  comparison had no sentinel-based native-stack design in it.
- **Caveat.** These are prototypes, with no inlining in either, eight small programs at `quick` sizes.
  Variance is measured; run at larger sizes, and consider a third prototype, a single-body restore like
  Stopify and Loitsch, to isolate the twin's contribution (see *Before writing*).

**6.2 RQ2: the full system against other implementations.**
- **Table 3.** Built ahead of time against Chez, Racket CS, Gambit→C, Gambit→JS and plain JavaScript,
  by class ([../results.md](../results.md) §4.1):
  - call 5.26 times Chez, list 6.04, flonum 2.05, fixnum 2.62, vector 3.61, string 3.38;
  - bignum 0.90;
  - continuation 31.7;
  - Gambit→JS 0.015–0.78 of its time in every class;
  - plain JavaScript 1.15 (calls), 1.90 (small integers), 1.62 (floats);
  - each with its 95% interval from the noise between runs, most within 1–2%.
- **Optionally, Table 4.** The tier against Racket's JIT mode, Guile and Kawa (§4.2 there).
- **Figure 4.** A log-scale ratio to Chez per class, one bar per implementation, from
  `stock-2026-11-07.jsonl`, the intervals as error bars.
- **Points to make:**
  - On the JavaScript engine, the explicit-stack design (Gambit→JS) and convention B are closest on
    continuations (B 0.78 of its time), and B is far ahead elsewhere.
  - Against native compilers the remaining distance is spread over every call's protocol, not in any
    one construct ([../results.md](../results.md) §4.6).

**6.3 RQ3: what the design costs.**
- **Code size.** Resumable forms are about half of the generated code (R132).
- **Compile time.** Under the tier, generating them is half of compiling, and compiling is 41–64% of
  a short program's first run (R167).
- **Captures.** Every capture saves every compiled frame beneath it, which is the 31.7 times on
  continuations. It had been 33.8 in the third stocktake, partly V8 pretenuring, fixed by task 135;
  the fourth measures the fix (continuations 1.31x faster under the tier, 1.07x built ahead of time).
  Compare Racket at 7.40 and Gambit→C at 8.98.
- **The switch-back policy's effect** (R90 table).

**6.4 RQ4: debugging cost.**
- Scopes cost about 30% more to generate and map.
- Switching only what is debugged: 0.15 s against 1.6 s.

**6.5 Generalizability** (Marr et al.). Which results depend on V8, and which on Scheme. Say what
running the kernels on SpiderMonkey and JavaScriptCore showed, if done.

**Threats to validity.** One engine (V8); one machine; kernels against programs (R20); comparison
modes; side-by-side copies (R142); the first-iteration and count distortions (R155, R166). Copy from
[../results.md](../results.md) §7.

### 7. Related work (about 1.5 pages)

**Organize by mechanism, not by system:**
- native-stack lazy capture;
- the signal (exception, flag, returned value);
- re-entry code (fragments, single body, twin, CPS twin);
- bounded direct tail calls;
- deep stacks;
- debugging compiled code.

Use the table of [../related_work.md](../related_work.md) §3. Give Stopify a paragraph of its own,
point by point (§2 there). Say plainly that Loitsch proposed the sentinel and the twin.

**Reasoning.** Reviewers who know Stopify or Loitsch will look for exactly these sentences. Saying them
first is what makes the combination claim credible.

### 8. Limitations and future work (about 0.5 page)

- **Continuations, 31.7 times Chez:**
  - native-speed continuations need heap frames, which this design gives up by intent;
  - WebAssembly stack switching may change that ([../considered_and_rejected.md](../considered_and_rejected.md) §1.2).
- **Code size.** Resumable forms made only when first needed (task 143).
- **A closure as one function** (task 142, a ceiling of 1.08 times on lists).
- **Other engines.**
- **DevTools scopes support.**

### 9. Conclusion

Restate the thesis and the one number a reader should remember.

---

## Claims to avoid, or to hedge

- Don't present the returned sentinel, the twin, bounded direct tail calls, deep-stack migration or the
  native-stack debugger argument as new. Each has prior art
  ([../novelty.md](../novelty.md), the table at the top).
- Don't say "DevTools shows Scheme variables" without the version and the experiment flag.
- Don't compare the 2012 published Gambit-JS figures with today's numbers. Use the stocktake's own
  Gambit→JS column.
- Don't blend classes into one overall speedup; the project never does.

## Before writing

1. **Re-run the bake-off at the benchmarks' full sizes.** Its variance was measured on 2026-11-07
   (`experiments/stage2a/variance.js`, 20 processes).
2. **Consider a third prototype:** a single-body restore, Stopify- and Loitsch-style, so the twin's
   effect on the normal path is measured rather than argued. Loitsch reported about 2 times on `tak`
   for the version without restore code.
3. **Re-run the stocktake on a quiet machine** (the `r7rs-stocktake` skill). Report the load and the
   versions.
4. **Check DevTools' current support for the scopes format** and update `scopes.scm` if needed. Take
   the Figure 1 screenshot.
5. **If possible, run the canonical suite on SpiderMonkey and JavaScriptCore,** even in a shell, to
   answer "is this V8-specific?".
6. **Decide on the artifact.** Do the repository and the benchmark records go public with the paper?

## Model papers and borrowed structure

- **Thivierge and Feeley 2012:**
  - one example carried through every stage;
  - "approaches, not compilers";
  - the benchmark sources in an appendix.

  Not its missing variance.
- **Stopify (PLDI 2018):**
  - numbered contributions, each pointing at its section;
  - a worked example early;
  - related work by topic.
- **Marr et al. 2016:** comparability rules and a *Generalizability* section, for §6.
- **Serrano and Findler (MPLR 2025):** the protocol as bullets; geometric means with geometric
  standard deviation.

Details: [README.md](README.md), *Model papers and posts*.
