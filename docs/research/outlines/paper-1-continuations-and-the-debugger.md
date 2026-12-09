# Paper 1: First-class continuations without hiding the stack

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
explicit-stack design that hides the stack, and it gives up speed only on capture-heavy programs; a
continuation used only to escape returns through the same sentinel and saves nothing.

**Audience.** Scheme and Lisp implementers, and people who compile other languages to JavaScript.

**Venue and format.** In order of fit (details in [README.md](README.md), *Venues*):
- **the Scheme and Functional Programming Workshop:** 6 to 12 pages, two-column. Thivierge and Feeley
  appeared there;
- **MPLR's research track:** 12 pages;
- **ELS:** 8 pages, as a shorter version.

DLS, the old home of Whalesong, no longer runs. The section lengths below assume about 12 pages; for
ELS, cut §4.4, §5's detail, §3.6's heap-save detail and §6.3.

**Running example** (Thivierge and Feeley's device). Carry one small procedure through every stage:
- the Scheme;
- its fast form;
- its resumable form;
- a capture through it;
- the DevTools screenshot of it paused.

`fib` is too simple for the capture. Use the `inner`/`middle`/`outer` program of
[../design.md](../design.md) §6, or a three-procedure generator.

**Status of the evidence.** Most of it exists. The draft's figures are the ninth stocktake's
(2026-12-07, [../results.md](../results.md) §4). Re-measure the bake-off at full sizes and run the
other engines again before submission (see *Before writing*).

---

## The argument in six points

1. **The problem.** Every Scheme to JavaScript system so far either hides the Scheme stack or pays on
   every call.
   - An explicit frame array or heap continuations: Gambit-JS, Whalesong.
   - CPS: Spock.
   - Instrumenting every function, or exceptions on every capture: Scheme2Js, Stopify.
   - The cost is debugging: a source map can relabel JavaScript frames but cannot invent them.
2. **The design.** Pettyjohn et al.'s lazy native-stack capture, with Marshall's returned sentinel,
   compiled rather than interpreted:
   - a fast form per procedure that is plain JavaScript, with one test of a boolean after each call;
   - a separate resumable state machine per procedure, used only on re-entry, generated after the
     fast form and, under the tier, only when first needed;
   - deep stacks moved into the interpreter's heap stack by the same protocol;
   - the compiler as a tier over a permanent interpreter, sharing one continuation representation.
3. **The measured choice.** Built from one front end, the native-stack design beat the explicit-stack
   design overall on V8, and showed 13 Scheme frames on the JavaScript stack where the other showed 1.
4. **Escapes as regions.** A `call/cc` whose continuation only escapes becomes a region the escape
   returns to through the same sentinel, saving no frame; on V8 a `throw` cost more than the capture
   it would replace (R217).
5. **The whole system** runs the R7RS suite at 1.53 to 3.59 times Chez's time on five workload
   classes, below Chez on floats and bignums, and faster than Gambit's JavaScript backend in every
   class. Continuations are the price, 7.32 times Chez's time (31.7 at the fourth stocktake), and the
   paper should say so.
6. **The costs are measured,** and they are where the design said they would be: code size and
   compile time for the resumable forms, and work per frame at each capture.

---

## Section by section

### 1. Introduction (about 1.5 pages)

**Points to make:**
- **The motivating constraint.** Scheme in the browser should interoperate with JavaScript, keep
  R7RS's control features, and be debuggable with the tools developers already use.
- **The conflict.** JavaScript has no way for a program to read or reinstate its own stack, so every
  Scheme to JavaScript system so far chose a representation that either hides the stack from the debugger
  or adds work to every call.
- **The question:** can one keep native frames *and* full multi-shot continuations *and* be fast?
- **The answer, with two or three headline numbers** (from *Evidence* below): B against A overall; the
  13-against-1 stack shape; the distance to Chez and to Gambit-JS.
- **Contributions** (each phrased "to our knowledge"; see [../novelty.md](../novelty.md)):
  1. the design as a whole (§3 to §5);
  2. a head-to-head comparison of native-stack and explicit-stack designs for full continuations on a
     modern JIT (§6.1);
  3. moving compiled frames into an interpreter's own stack, so one mechanism serves capture and deep
     recursion, and interpreted and compiled code alternate in one continuation (§4.2, §4.3);
  4. escape-only continuations compiled as regions through the capture's own sentinel, found by a
     token once saved to the heap, with the measured cost of a `throw` (§3.6). The idea is older
     (Vardoulakis and Shivers 2011); claim the mechanism on a JavaScript host at
     [../novelty.md](../novelty.md) §11's confidence, medium for the mechanism, low to medium for
     the idea;
  5. an evaluation against ten other implementations, with the design's costs measured, and each
     change to the cost of continuations measured as it was made (§6.2 to §6.4).

**Reasoning.** The contributions must not claim any single element as new. Each has prior art
([../related_work.md](../related_work.md) §3). State the novelty as the combination, plus the twin
built and measured, plus migration into the interpreter, plus regions, plus the measurements.

**Evidence:** R10, R11 ([../results.md](../results.md) §3.1); stocktake of 2026-12-07
([../results.md](../results.md) §4.1, §4.4, §4.7).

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
  throw: on V8, 840 ns caught one frame up in compiled Scheme, 4,280 ns after 200,000 throws (R217). ES2015 proper tail calls, which only JavaScriptCore implements (`saboff2016ptc`, `compattable_es6`); V8 built them and held them back for the debugger's sake (`v8team2016modern`). No stack switching outside WebAssembly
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
- [../related_work.md](../related_work.md) §1, §2;
- [../sources/verification_continuations_and_js.md](../sources/verification_continuations_and_js.md),
  for the page and section pointers into each paper.

**Cite:** the must-cite list of [../related_work.md](../related_work.md) §5, items 1 to 6.

### 3. The design: calling convention B (about 3 pages)

**3.1 Two forms of every procedure.**
- **The fast form** is straight-line JavaScript. A non-tail call is a JavaScript call; a tail call is
  made directly while there is stack room, and otherwise returned to a trampoline as a `TailCall`.
- **The resumable form** is the same body as a `switch`-based state machine over its suspension points.
- **One emitter with a mode** produces both, with names allocated in the same order, so the frame the
  fast form fills is the frame the twin reads. The fast form is generated first; liveness runs over
  its own structured JavaScript, and the twin resumes at its numbered sites (task 143).
- **Global reads** through a cell, `(C2.v ?? G2())`, resolved at first read (task 179).
- **Figure 2.** `fib`'s fast form beside its twin, from [../design.md](../design.md) §5, with `/* … */`
  cuts.
- **Evidence:** [../../src/compiler/emit.scm](../../../src/compiler/emit.scm#L1) header; [../design.md](../design.md) §5.

**3.2 The capture protocol.**
1. `call/cc` above compiled frames abandons its interpreter run.
2. Each compiled caller reads one boolean, `$stack.unsettled`, after its non-tail call; only when it
   is set does `$settle` look at the value, finishing a pending tail call or finding `UNWIND`, and the
   caller saves its live locals.
3. It returns `UNWIND` itself, so each frame beneath does the same.
4. The interpreter stacks the saved frames into the continuation.
- A capture made by compiled code itself throws nothing.
- **The test after each call.** Before P5.3 two tests of the value, which meet every type. Unsound
  ceiling 1.107x over 27 programs, the boolean 1.074x, code 2.7 to 3.7% smaller (R215). Close to
  Stopify's flag; here it sits beside the sentinel and also stands for pending tail calls.
- **Figure 3.** The `inner`/`middle`/`outer` example of [../design.md](../design.md) §6: `inner`'s
  generated `R.capture`, `R.reify` and `return $UNWIND`, the receiver made once, and `middle` and
  `outer` copied into the top-level form (P5.2).
- **Evidence:** [../../src/core/interpreter/unwind.js](../../../src/core/interpreter/unwind.js#L1) header
  (the four steps).

**3.3 What a frame saves.**
- **Liveness over the emitted statements, not the IR.** Temporaries the IR has no name for can be live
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
- **Room, not depth.** Storing the room left before each call costs 1 to 4%, against 5 to 12% for
  counting depth up and down (R75).
- **The tail-call line** of [../design.md](../design.md) §8.
- **Prior art.** Cite Schinz and Odersky, Gambit-JS's branch-destination calls, and js_of_ocaml's
  `tc_depth`.

**Reasoning for §3 overall.** Show the mechanism through generated code; reviewers of Thivierge and
Feeley's and of Stopify's papers expect it.

**3.6 Continuations used only to escape** (new since the outline's first version).
- **Which sites.** `k` only called, or passed to the unit's own procedures that only call it; every
  lambda that sees it runs before the `call/cc` returns (a nested receiver, a handler or thunk of
  `with-exception-handler`, a `dynamic-wind` thunk, a local procedure only called).
- **The region.** `R.callWithEscape` makes a token recording the winds and handlers in force; the
  escape unwinds them, records token and value, sets the boolean and returns `UNWIND`; frames between
  return it and their `R.reify` does nothing; the token matches at the region. Show `first-negative`
  and the two excerpts of [../design.md](../design.md) §31.
- **When the region is not on the stack.** After a capture or a move to the heap, the region is saved
  as a frame of its own and found by its token; across non-compiled JavaScript the escape is thrown
  (`EscapeJump`).
- **Why not `throw`.** `fibc` by hand 8x slower by throw (3.76 s against 0.47 s), 14x faster by
  return; `ctak` 18x by return (R217).
- **The tail-position rule.** A site in tail position whose receiver ends in a call stays a capture,
  since a region keeps a frame (R219); task 184 would admit a tail callee that can't lead back.
- **Evidence:** [../design.md](../design.md) §31; R217, R219; [../novelty.md](../novelty.md) §11. Keep the semantics argument (§3.4) explicit, because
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
- **The budget.** Three quarters of the stack measured at load, at most 65,536 slots (task 170, R190);
  the move test needs the whole room (R170).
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

- **The escape region's link.** A region saved to the heap is the same mechanism (§3.6).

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

### 6. Evaluation (about 3 to 4 pages)

**Methodology, as bullets** (Serrano and Findler's layout):
- **Machine and runtime.** Apple M1 Pro; Node v24.11.1; Gambit 4.9.8 and Hoot 0.10.0 from the fifth
  stocktake on.
- **The suite.** `ecraven/r7rs-benchmarks` at commit `85f6acdc`: 51 programs plus Scheme-JS's own
  compiler as a 52nd, `sjscompiler`. The five modern programs are reported apart and left out of the
  paper's tables.
- **Plain JavaScript** is now faithful translations of 39 canonical programs, not the old kernels.
- **The stocktake.** The ninth, 2026-12-07, commit `d2f8d86`, 7,383 runs, load 1.5 at the median.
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
  - Geometric mean over the interpreter, medians of 20 processes: B 17.7 times (17.3 to 18.0 across
    processes), A 13.0 times (12.6 to 13.2); R10's single run gave 17.5 and 13.0
    ([../../../benchmarks/results/bakeoff-variance-2026-11-07.md](../../../benchmarks/results/bakeoff-variance-2026-11-07.md)).
  - B up to 3.2 times faster on calls; A 1.2 to 1.5 times faster on three of four capture-heavy
    programs.
- **Table 2.** Stack shape: 13 frames against 1 (R11).
- **Code size.** B 4.09 times A (R12). The cost is where R13 predicts: A pays on the normal path, B in
  code size.
- **Reasoning.** This is the result most likely to be new to readers, because Thivierge and Feeley's
  comparison had no sentinel-based native-stack design in it.
- **Caveat.** These are prototypes, with no inlining in either, eight small programs at `quick` sizes.
  Variance is measured; run at larger sizes, and consider a third prototype, a single-body restore like
  Stopify and Loitsch, to isolate the twin's contribution (see *Before writing*).

**6.2 RQ2: the full system against other implementations.**
- **Table 3.** Built ahead of time against Chez, Racket CS, Gambit to C, Gambit to JS, Hoot and plain
  JavaScript, by class ([../results.md](../results.md) §4.1):
  - call 3.59 times Chez, list 3.58, vector 2.55, fixnum 1.56, string 1.53;
  - flonum 0.59, bignum 0.86;
  - continuation 7.32;
  - Gambit to JS 0.014 to 0.40 of its time in every class (continuations 0.18); Hoot 0.0084 to 0.28;
  - plain JavaScript's translations 1.43 to 2.70 (calls 1.57, small integers 1.63, floats 2.63), not
    comparable with the old kernels' 1.15 to 1.90;
  - each with its 95% interval from the noise between runs.
- **In the text.** The tier against Racket's JIT mode, Guile and Kawa (calls 2.73, 1.21, 0.42;
  continuations 1.86, 0.22, 0.13); the tier within 1.05 of up front except calls, 0.92 (`diviter`).
- **Figure 4.** A log-scale ratio to Chez per class, one bar per implementation, from
  `stock-2026-12-07.jsonl`, the intervals as error bars.
- **Points to make:**
  - On the same engine convention B is faster than the explicit-stack design (Gambit to JS) in every
    class, continuations included; Hoot faster only on `cpstak`.
  - Floats faster than all three native compilers (0.49 to 0.66).
  - Against native compilers the remaining distance on calls and lists was found spread over every
    call's protocol at the fourth stocktake ([../results.md](../results.md) §3.4.6, R153); between
    the fourth and ninth calls went 5.26 to 3.59 and lists 6.04 to 3.58.

**6.3 RQ3: what the design costs.**
- **Code size.** Resumable forms are about half of the generated code (R132, October); the libraries'
  twins as stubs would take a page's bundle from 7,854 KB to 5,117 (measured, not built).
- **Compile time.** Under the tier, generating them was half of compiling, and compiling 41 to 64% of
  a short program's first run (R167). Since task 143 the tier makes twins at first resume: sets 1.06
  to 1.18x faster, compiling 1.30 to 1.37x; canonical 1.18 against the unsound ceiling's 1.44.
- **Captures.** Every capture saves every compiled frame beneath it. Table 4: continuations against
  Chez over the nine stocktakes, 36.3 to 7.32. Table 5: the changes as each was measured (frame
  constructors, task 135; a nested closure as one function, task 142, 1.123x; the boolean, P5.3,
  1.019x on continuations; regions, P6.2, `fibc` 9.84x and `ctak` 2.44x; the stocktake's 3.16x
  between the eighth and ninth). Not a decomposition of Table 4.
- **Regions elsewhere.** `guard` returning 1.72x, raising 8.41x; `async-lambda` 4.99x.
- **`ctak`.** 14.3 times Chez: three of four sites regions, the fourth in tail position (R219).
  Compare Racket CS at 1.72 and Gambit to C at 2.40.
- **The switch-back policy's effect** (R90 table).

**6.4 RQ4: debugging cost.**
- Scopes cost about 30% more to generate and map.
- Switching only what is debugged: 0.15 s against 1.6 s.
- DevTools' `Runtime` domain makes a non-`Error` throw from 200 frames 27.5 µs against 11.8, and
  `ctak` built ahead 3.9x slower; the jump kept a plain object (task 151).

**6.5 Generalizability** (Marr et al.). Which results depend on V8 (pretenuring, `name`, the cost of a
`throw`, the boolean's low cost), and which on Scheme. The November 2026 runs on SpiderMonkey,
JavaScriptCore and three browsers ([../results.md](../results.md) §5.5), before the December changes;
to be run again.

**Threats to validity.** One engine (V8); one machine, load 1.5; kernels against programs (R20);
`ctak`'s two states; comparison modes; side-by-side copies (R142); V8's feedback per function; the
first-iteration and count distortions (R155, R166); Gambit's version change at the fifth stocktake;
per-change figures against stocktake ratios. Copy from [../results.md](../results.md) §7.

### 7. Related work (about 1.5 pages)

**Organize by mechanism, not by system:**
- native-stack lazy capture;
- the signal (exception, flag, returned value);
- re-entry code (fragments, single body, twin, CPS twin);
- bounded direct tail calls;
- deep stacks;
- escapes: Vardoulakis and Shivers 2011 §2.2; `call/ec` in Racket and Guile; Bruggeman et al.'s
  one-shot continuations as a different thing; Chez's cp0 and segmented stack;
- debugging compiled code.

Use the table of [../related_work.md](../related_work.md) §3. Give Stopify a paragraph of its own,
point by point (§2 there), with its flag beside our boolean. Say plainly that Loitsch proposed the
sentinel and the twin.

**Reasoning.** Reviewers who know Stopify or Loitsch will look for exactly these sentences. Saying them
first is what makes the combination claim credible.

### 8. Limitations and future work (about 0.5 page)

- **Continuations, 7.32 times Chez:**
  - a capture still saves every frame; regions only where the continuation escapes;
  - a tail-position site whose tail callee can't lead back (task 184), not `ctak`'s shape;
  - native-speed continuations need heap frames, which this design gives up by intent;
  - WebAssembly stack switching may change that ([../considered_and_rejected.md](../considered_and_rejected.md) §1.2).
- **Code size.** Twins lazy under the tier (task 143), eager in shipped libraries and builds.
- **Escape analysis** looks at one unit; elsewhere a site stays a capture.
- **Other engines** after the December changes.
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
3. **Re-run the stocktake on a quiet machine** if the compiler has moved since 2026-12-07 (the
   `r7rs-stocktake` skill). Report the load and the versions.
4. **Check DevTools' current support for the scopes format** and update `scopes.scm` if needed. Take
   the Figure 1 screenshot.
5. **Run the canonical suite on SpiderMonkey and JavaScriptCore again,** after the December changes,
   to answer "is this V8-specific?" for regions and the boolean.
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
