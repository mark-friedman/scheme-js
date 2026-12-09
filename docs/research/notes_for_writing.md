# Notes for writing

Things that don't belong to any one topic but matter when writing an article or paper: what could
be written, for whom, what to be careful of, and what is still to settle. The facts here are sourced
in the other files of this dossier, which this file links to rather than repeats.

**Brought to HEAD `224bf8b`, 2026-12-08.** Written 2026-11-06 against `4f6d37d`; the additions cover
tasks 145-185 and the optimizer arc of [../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md)
(2026-12-03 to 2026-12-08), told in [method.md](method.md), sections 13-14, and
[ai_assisted_process.md](ai_assisted_process.md), section 9. Passages not marked as added are as
written then.

## Possible pieces

Each is a different story the same material supports. They overlap, so pick an emphasis per venue.
Seven of them have detailed outlines, with current venues and model papers, in
[outlines/README.md](outlines/README.md).

1. **Keeping the JavaScript debugger while compiling first-class continuations.**
   - **The systems paper.** Convention B: native stack for ordinary calls, capture by returning a
     sentinel through every frame (Pettyjohn et al. with Marshall's change), and a resumable twin per
     procedure.
   - **What else to cover:**
     - deep recursion moved to the interpreter's heap stack;
     - tiering under an interpreter that shares one continuation with compiled code;
     - DevTools showing and stepping Scheme through source maps and their scopes.
   - **The evidence:**
     - the bake-off (R10–R14): faster than the Gambit-JS model overall, and 13 visible frames against 1;
     - the stocktakes;
     - [novelty.md](novelty.md) and [related_work.md](related_work.md).
   - **Venues:** the Scheme and Functional Programming Workshop; the European Lisp Symposium; MPLR or
     VMIL. The Dynamic Languages Symposium has not run since 2023.
2. **A self-hosted Scheme compiler in a month, built with an AI pair.**
   - **The experience report.** Scale, division of labour, decisions with Mark, the guardrails
     (findings log, plan rules, the Scheme-first hook, audits, memory), and the failure modes caught
     ([ai_assisted_process.md](ai_assisted_process.md), [method.md](method.md)).
   - **Venues:** a software-engineering experience track; Onward! essays; or a long-form blog post,
     which suits it best.
3. **What V8 does to a Scheme compiler.**
   - **A measurement paper or blog series.** Ceilings measured before building:
     - direct calls to known procedures 1.03 times (138);
     - a closure as one function 1.08 times (139);
     - an inliner of our own about 2% (R153, R154);
     - lazy BBV not worth its machinery (assessment §C).
   - **And the engine behaviours that decided the code:** OSR exits (R120), TurboFan's inlining budget
     (R154), function context specialization (R163), slow-path calls in loops (R165).
   - **Venues:** a workshop on VMs, or a practitioner blog.
4. **Negative results** (see the next section): useful as a section of piece 1 or 3, or as their own short paper.
5. **A method piece: the log of falsified beliefs.**
   - Keep an append-only record of only what was believed and turned out false, and rank work in a
     separate living plan whose every entry cites its evidence.
   - Short essay material ([method.md](method.md)).
6. **The stocktake as a benchmark report.** Scheme-JS's configurations against Gambit, Chez, Racket CS,
   Chibi, Guile, Kawa, BiwaScheme and LIPS on the R7RS suite, by workload class, with the compiler
   itself as a 52nd program ([results.md](results.md)). Since 2026-11-24 also Hoot, three engines,
   three browsers, five modern programs and plain JavaScript translated faithfully (method.md,
   section 13).

*Added at `224bf8b`, from the optimizer arc and tasks 145-185:*

7. **A design plan as a set of hypotheses: what measurement kept.**
   - **The method piece.** An outside plan (431 lines, phases P0-P7, estimated gains, a spike rule, a
     keep bar, five gates) executed in five days under its own rule that "Estimated speedups are
     hypotheses". Counted belief by belief: 28 contradicted, 15 held, 6 partly or untested; its
     thesis -- whole-unit simplification, contification and effect analysis as the levers -- measured
     as not the lever three times, while the gaps closed by other means. 32 findings, R192-R223, 18
     against the plan's text and 6 against the arc's own artifacts (method.md, section 14).
   - **Venues:** an experience or essays track (Onward! essays), or a long blog post; it pairs with
     piece 2.
8. **Escape-only `call/cc` as a region an escape returns to.**
   - A `call/cc` whose continuation is only called, or handed to a procedure of the unit's that only
     calls it, compiled as a region; `(k v)` returns the sentinel every compiled frame already passes on
     without saving itself; a region saved to the heap by an unrelated capture is found by its token;
     R7RS's tail call of the receiver keeps tail-position sites as captures (`src/compiler/escape.scm`,
     R217-R219).
   - **The evidence:** the planned `throw` measured 8x slower on `fibc` (a throw caught one frame up
     840 ns, 4,280 after ~200,000); built, `fibc` 9.84x and `ctak` 2.44x faster built ahead, `guard`
     1.72-8.41x, `async-lambda` 4.99x ([CHANGES.md:20509-20609](../../CHANGES.md#L20509)). A second
     instance of the project's earlier choice of a returned sentinel over exceptions
     ([considered_and_rejected.md](considered_and_rejected.md), §1.4). Nearest prior work to check
     before claiming it: Racket's escape continuations, Bigloo's `bind-exit`, Scheme2Js's exceptions,
     one-shot continuations (Bruggeman, Waddell and Dybvig).
   - **Venues:** as piece 1, or a section of it.
9. **What cp0-style rewriting buys on V8.** Library procedures (`map`, `filter`, `fold`, the c[ad]r
   compositions) written at the call site as the library's own code, errors and order kept, where the
   environment binds the global for good to the library's procedure (`cp0.scm`, P5.1: `deriv` 1.46x);
   a unit's procedures of at most 8 forms copied where called (P5.2: `simplex` 1.70x, budget sweep in
   `cp0.scm`); against which cross-library inlining measured 1.00x (R214) and V8's own inlining refuses
   most hot procedures (R154). Named after Chez's pass but without its scoring (bibliography,
   `waddell1997fast`, `recalled`). Material for piece 3.
10. **Raw doubles across procedures, complex numbers as pairs, vector-writing loops reading first**
    (P6.4: `raw.scm`, `complex.scm`, `writes.scm`): `ray` 4.43x, `mbrotZ` 5.7x, `fft` 3.45x, and
    built-ahead code at 0.49-0.66 of Racket's, Chez's and Gambit's C time on floats
    ([../compiler_plan.md:872-887](../compiler_plan.md#L872)). Nearest prior work not yet checked:
    float unboxing in OCaml, Gambit, Chez and speculative JITs.
11. **Negative results on V8, from the arc** (see the next section): contification, TRMC, effect
    analysis, closed-world records, `case-lambda` dispatch, Maranget trees, cross-library inlining,
    native `async`, escape by `throw` -- each with a ceiling or a measurement. A short paper or a section of
    piece 3.
12. **Faithful plain-JavaScript translations as a yardstick.** 44 programs under written rules, each
    reviewed against its Scheme by a second agent, the rules tightened where a translation was
    cheaper than the algorithm; the translations ran 1.30-1.74x faster than the seven kernels they
    replaced (method.md, section 13). Method material for piece 6.

## Negative results worth reporting

Each is in [considered_and_rejected.md](considered_and_rejected.md) with its evidence.

- **The heap-frame design (Gambit-JS model) lost to the native stack.** On V8 it lost on speed as well
  as on visibility, which reverses the published expectation (R10). It still won the capture-heavy
  programs by 1.2–1.5 times.
- **"Write it in JavaScript now, port it later" never ported anything (R56).**
- **The evaluator ported to Scheme was 1.23 times slower and was stopped (task 68).**
- **Porting string primitives to Scheme made `string-append` 66 times slower (R113).**
- **Declining every procedure that can capture lost to compiling it**, on five programs out of eight,
  by up to 21 times.
- **Direct calls, inlining, BBV and dropping pair spans: each measured as a ceiling and not built.**
- **The first benchmark suite was overfitted.** It had 98% inlined-primitive calls, against 34% in
  real code, and gave about a 12-times speedup against 1.39 (R20).

*Added at `224bf8b`, from the optimizer arc* (method.md, section 14.3-14.4):

- **Contification gained nothing on `parsing`.** Its 31 lexer states merged by hand into one
  `switch`: 0.749 s against 0.750; the states are made once a file (R216).
- **Tail modulo cons kept no guarantee for free.** A clone at resume fails task 176's test; `nboyer`
  1.016x by hand; `cpstak` reaches the trampoline 22 times an iteration (R220). Tail-filling `map`
  under R7RS's guarantee: `deriv` 1.04x built ahead, 1.32x slower with nothing compiled, not kept
  (R223, task 185).
- **Effect analysis to strip call-site tests holds only for self-looping procedures**, since a tail
  call without room returns a `TailCall`; the cost was the tests at every site, not their bytecode.
  One boolean on the stack's record built instead, 1.074x over 27 programs (R215).
- **Closed-world inline records made `gcbench` slower**, 1.69 s against 1.21 (R200).
- **A `case-lambda` form of its own** would save 0.8 ns of dispatch; its loss is V8's 460-byte
  inlining limit (R207).
- **Maranget decision trees for `match`** were no faster than clauses as a chain without closures
  (R209).
- **Cross-library inlining** of `modular-adt`'s helpers, by hand: 0.765-0.768 s against
  0.768-0.772 as written (R214).
- **Native `async`** would save at most 100-160 ns a wait; the `guard` is most of a call (R202).
- **Escape by `throw`** is slower than the capture it replaces (R217).

## Threats to validity to address

- **One engine.** Every number is V8: Node, and Chrome for page measurements. The browser constraint
  covers Firefox and Safari, whose JITs behave differently. Code-generation choices tuned to TurboFan
  (R120, R154, R163, R165) may not carry over. *(At `224bf8b`:* SpiderMonkey and JavaScriptCore shells
  and Chrome, Firefox and Safari have been measured since 2026-11-24, but by the user's rule V8
  decides ([../compiler_plan.md:963](../compiler_plan.md#L963)), the optimizer arc measured almost
  wholly on Node: only P1.5's entry in `CHANGES.md` gives JavaScriptCore or SpiderMonkey timings. Ours
  compiled is 1.55-2.40 times as slow on SpiderMonkey as on V8 outside bignums and strings, where
  Gambit's is 0.90-1.54 ([../r7rs_benchmark_results.md](../r7rs_benchmark_results.md), *On three
  engines, 2026-11-29*).)
- **One machine.** darwin/arm64, Node v24, measured during development, sometimes with the machine
  loaded. The memory notes record a suite that flakes under load. The stocktake was re-run on
  2026-11-07 at load 1.6 at the median run (2.3 or less for nine runs in ten); `slatex` raised the load
  to 15 while macOS indexed its files, and the cells measured through it were measured again and agreed
  to 2%. Still one machine.
- **Kernels against programs.** The canonical suite is kernels sized for native implementations. The
  project learned this costs (R20, task 80) and measures policy on corpus and page-shaped sets too,
  but those sets are small: 22 corpus programs and three synthetic ones.
- **Comparison configurations.** Each comparison system's mode is a choice:
  - Kawa with `--full-tailcalls` (slower, but R7RS-correct);
  - Racket CS in three modes;
  - Gambit's preludes declaring `block` and `standard-bindings`.

  Some preludes are the project's own, not upstream's (the Kawa one is unconfirmed against
  upstream).
- **Side-by-side copies.** Comparing a change against the repository itself moved `fibc` by a fifth.
  Before-and-after must be two copies alike but for the change (R142).
- **Who measured.** Most measurements were taken and recorded by the assistant during the work, with
  checks (controls run twice, side-by-side copies). The stocktake was re-run on 2026-11-07 with 95%
  intervals, and the bake-off in 20 processes, but by the same harness on the same machine; an
  independent re-run is still the obvious step before a paper.
- *(Added at `224bf8b`.)* **The plan's estimates against the measured.** The optimizer plan's gains
  were estimates; built gains were smaller where both exist (P1.3 "~3x" against 1.29x; P6.4's own
  ceilings 4.9x, 8.7x, 4.3x against 4.43x, 5.7x, 3.45x), and its estimates of JavaScript were low in
  every case but one (method.md, section 14.4). A paper quoting the plan must quote the measured
  figure.
- *(Added.)* **The arc's own artifacts, falsified.** Six measurements, ceilings or designs the arc
  made were wrong and corrected (R206, R208, R212, R219, R222, R223): every `symbolic-rewriter` figure
  before `7b21f5a` measured an error path, P1.3's heap figures used a column that is not allocation,
  P1.1's comparison used a baseline that was not its parent's. Use only figures recorded after each
  correction, and say that the corrections exist.
- *(Added.)* **Two kinds of commits, two agents.** The arc's first 15 commits carry no
  `Co-Authored-By` trailer and the next 42 do ([ai_assisted_process.md](ai_assisted_process.md),
  section 9). Mark says the first 15 were made by Google Antigravity, in which Gemini Carbon wrote the plan, and
  the 42 by Claude Code (question 11 below). A process paper describes two agents, and the trailer is
  the only mark of the difference in the repository: say that the attribution rests on Mark's word.
- *(Added.)* **Programs written for the purpose.** The five modern and two host-JavaScript programs
  were written for the plan, one or two per class, and the plain-JavaScript translations by the same
  project; one of the modern programs measured its own error path for two days (R208).
- *(Added.)* **Two-state cells.** `diviter` up front (182), `lattice` under the tier (174), `quicksort`
  (154) and `ctak` since the ninth stocktake run in one of two V8 states by process, causes unknown;
  such cells are read by their samples.
- **Novelty is checked against a finite literature.** See [novelty.md](novelty.md) for which papers
  each claim was checked against.
- **DevTools shows Scheme's variables only behind a feature.** The compiler writes the current scopes
  draft (task 144), and Chrome 157's Scope pane shows Scheme's variables and scopes, but only with the
  browser feature `DevToolsSourceMapScopesInSourcesPanel` on, which is off by default. Chrome 146 and
  earlier drop a map in the current format whole ([bibliography.md](bibliography.md), correction 12).

## Open problems the work leaves

From [../compiler_plan.md](../compiler_plan.md) and the 2026-10-18 assessment:

- **The continuation class.** Continuations stay about 32 times Chez's time (31.7 in the stocktake of
  2026-11-07, 33.8 before task 135). Native-speed
  continuations need heap frames, which would give up DevTools' Scheme stack, or WebAssembly stack
  switching.
- **The distance between built code and what users run.** Tasks 134–137.
- **A closure as one function.** Task 142, the sound version of 139's 1.08-times ceiling.
- **Resumable forms made on first need.** Task 143: half of the compiling under the tier (R167).
- **A faster evaluator.** Task 125, only on evidence. The evaluator is 2–16% of a first run (task 140).
- **Smaller generated code.** Task 41, not urgent by decision.
- **R7RS gaps the compiler adds.** A capture beneath a redefined inlined primitive is refused, as is
  `raise-continuable` passed as a value.

*At `224bf8b`:* 142 and 143 are built (closures as one function; resumable forms made at first
resume), 125 is built as P7.2, and the continuation class built ahead of time is 7.32 times Chez's
time (`ctak` 14.3), from 31.7 ([../compiler_plan.md:872-887](../compiler_plan.md#L872)). Open now:

- **`lazy-streams` in bounded space** (183). A stream pipeline over 50,000 elements does not run in
  a 64 MB heap, though P1.3 made `delay-force` chains run in constant space; the cause is not found.
- **A tail-position `call/cc` whose receiver ends in a call that cannot lead back** (184): R7RS's
  tail call keeps it a capture; where the callee cannot reach the site again, a region would keep a
  bounded frame (`run_codegen.js`'s `captures` group has the shape).
- **P7.1, twin-free bundles** (task 41's lever: 5,117 KB against 7,854, 715 KB gzipped against 890,
  40 ms import against 60, measured 2026-11-27), set aside by the user
  ([../compiler_plan.md:885-887](../compiler_plan.md#L885)).
- **The compiler's table lambdas run interpreted** (180); **what copying small procedures costs the
  tier's compiling** (181, the tier 0.975x on the canonical set); **two-state cells** (174, 182).
- **The *Fixing Letrec* attribution.** At `224bf8b` the optimizer plan and `src/compiler/ir.scm:1690`
  credited P4.1's grouping by strongly connected components to Waddell, Sarkar and Dybvig 2005, as
  "JFP 15(4)"; that paper appeared in *Higher-Order and Symbolic Computation*, and the component
  partition is Ghuloum and Dybvig's "Fixing Letrec (reloaded)", 2009 ([bibliography.md](bibliography.md)).
  Both were corrected on 2026-12-08, with this update, and `CHANGES.md` annotated
  ([bibliography.md](bibliography.md), corrections 15 and 16).

## Candidate figures

These can be computed from data already in the repository; [results.md](results.md) names the files.

- **The bake-off.** Per-program bars for conventions A and B, plus the stack-depth panel: 1 frame
  against 13 (R10, R11).
- **Scheme-JS against the field.** By workload class, a ratio to Chez on a log scale for each
  configuration and each other implementation (the stocktakes).
- **Progress over time.** The canonical suite's geometric mean by class, per milestone
  (`benchmarks/history.json`; [timeline.md](timeline.md)).
- **Ceilings measured against their cost.** Each idea's unsound upper bound beside whether it was built.
- **A screenshot of DevTools** showing a compiled Scheme stack with Scheme names and source.
- **Generated code.** A short procedure's fast form beside its resumable form ([design.md](design.md)).

*Added at `224bf8b`:*

- **The plan against the record.** Each of the optimizer plan's milestones as estimated against
  measured, with its outcome -- built, partly, replaced, closed at the gate, set aside -- and the
  finding that decided it (method.md, sections 14.3-14.4; the checklist rows,
  [../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md) lines 372-414).
- **Ceiling beside built.** P6.2 (`fibc` 14x by hand, 9.84x built; `ctak` 18x, 2.44x), P6.4 (4.9/8.7/4.3x
  against 4.43/5.7/3.45x), P5.3 (1.107x unsound, 1.092x prototype, 1.074x built), R220 against R223.
- **A throw's cost over time** (R217): 840 ns for the first 200,000, then 4,280 ns, compiled Scheme
  and plain JavaScript (325 then 790 ns).
- **Fourth against ninth stocktake** by class and configuration, the references unchanged within 1%
  ([results.md](results.md)), and the configuration ladder showing the interpreter's gain from P7.2.
- **Engines and browsers.** Each Scheme on SpiderMonkey and JavaScriptCore over itself on V8, by
  class ([../r7rs_benchmark_results.md](../r7rs_benchmark_results.md), *On three engines*).

## Reproducing

These commands, from the repository root, regenerate the measurements. Commands for the cross-implementation stocktake are in
the project's `r7rs-stocktake` skill, which runs every configuration and every installed Scheme and
writes the records.

```bash
node experiments/stage2a/summary.js
```

```bash
npm run benchmark:r7rs
```

```bash
npm run benchmark:r7rs-implementations
```

```bash
npm run benchmark:tier
```

```bash
npm run benchmark:codegen
```

```bash
npm run benchmark:self-host
```

```bash
npm run benchmark:startup
```

```bash
npm run audit:languages -- e62530a
```

*Added at `224bf8b`:* the optimizer arc's harnesses (script names checked in `package.json`).

```bash
npm run benchmark:quick
```

```bash
npm run benchmark:task -- --base-dir ../copy-of-the-tree-before
```

```bash
npm run benchmark:phase
```

```bash
npm run benchmark:modern
```

```bash
npm run benchmark:host-js
```

```bash
npm run audit:languages -- 19cae2e
```

`benchmark:quick`, `task` and `phase` are `benchmarks/run_fast.js` with its three presets; `--base-dir`
names the copy to compare against (its other options are in the file's header). The engine and
browser columns, Hoot and plain JavaScript run under the `r7rs-stocktake` skill; the plain
translations are in `benchmarks/r7rs/plain_js/`.

## Headline numbers

The ten numbers [results.md](results.md) would put in an abstract, each with its source there:

1. **The starting gap.** `fib(30)` took 6,524 ms interpreted, against 10 ms in plain JavaScript (650
   times), and about 95% of it was interpretive overhead (R0).
2. **Built ahead of time against `main`'s interpreter**, by class: calls 310 times faster, small
   integers 662, floats 345, lists 294, continuations 36.3, bignums 147, strings 1.70 (stocktake of
   2026-11-07; 95% intervals in [results.md](results.md) §3.4.4).
3. **Against plain JavaScript,** on seven kernels: 1.15 times its time on calls, 1.90 on small
   integers, 1.62 on floats (1.77 on small integers in the third stocktake, before task 135 pushed
   `sum`'s timed thunk past V8's inlining limit).
4. **Against Chez:**
   - 2.05–6.04 times its time on calls, small integers, floats, lists, vectors and strings;
   - 31.7 times on continuations;
   - 0.90 times on bignums.
5. **Against Gambit's JavaScript backend:** faster in every class, at 0.015–0.78 of its time.
6. **The interpreter alone:** 0.41–0.74 of BiwaScheme's time, and 0.0013–0.098 of LIPS's.
7. **The compiler as a benchmark.** `sjscompiler` compiled up front runs 3.1 times Chez's time per
   iteration once the first iteration is accounted for, and 2.7 times built ahead of time. Compiling
   is worth 35 times on the compiler itself (R155).
8. **Microbenchmarks don't transfer.** About 12 times on the project's first microbenchmarks became
   1.39 times on its own Scheme (R20).
9. **Where a first run goes under the tier.** The tier's hooks take 41–64% of it, half of that
   generating resumable forms (R167). The evaluator takes 2–16% (task 140).
10. **The closed world's ceiling:** 1.31 times at most, nearly all of it from dropping primitive
    guards (1.16). Known calls gave 1.00 (R153).

Classes are never blended into one overall number in this project, so none is given.

*At the ninth stocktake* (2026-12-07, committed in `28fc945`;
[../compiler_plan.md:872-887](../compiler_plan.md#L872), [results.md](results.md)) the figures above
have moved: built ahead of time is 0.49-0.66 of Racket's, Chez's and Gambit's C time on floats;
1.43-2.70 times plain JavaScript's translations by class (from 1.47-5.83, as the plan's note gives it);
with nothing compiled the interpreter takes 0.17-0.60 of BiwaScheme's time by class; Hoot is faster than
built-ahead code on one program, `cpstak`; the furthest from Chez built ahead are `ctak` 14.3,
`modular-adt` 9.4, `cpstak` 9.0 and `dynamic` 7.3. Plain-JavaScript ratios before 2026-12-06 are against
seven hand kernels and do not share an axis with these.

## Discrepancies found in the project's own documents

Found while gathering this dossier. Each is a place where a document disagrees with the code, with
another document, or with the measurements. Fix them before quoting either side:

- *(Corrected 2026-11-06.)* **Convention A's rejection.** [../compiler_design.md](../compiler_design.md), *Calling convention
  B*, reads as if A was the faster design and lost only on debugging. The bake-off found B faster
  overall too (R10). See [considered_and_rejected.md](considered_and_rejected.md) §1.5.
- **"The first run is thrown away."** [../r7rs_benchmark_results.md](../r7rs_benchmark_results.md)
  and a comment in `benchmarks/run_r7rs.js` say this. In the code only too-short calibration runs are
  discarded ([results.md](results.md) §1.7).
- **Stale comments.**
  - `benchmarks/r7rs_harness.js` says the import form is removed, but programs run closed since task 132.
  - `benchmarks/run_ahead.js` says an AOT program has no reader, but task 100 changed that.
  - [../performance_baseline.md](../performance_baseline.md) says "45 of 52" programs; it is 46.
- **Stocktake summary against its report.**
  - The 2026-10-17 summary gives Gambit-JS's range as 0.16–0.88; the report's bignum figure is 0.016.
  - It gives BiwaScheme's as 0.41–0.70; the report's continuation figure is 0.73. (The 2026-11-07
    summary has both right: 0.015–0.78 and 0.41–0.74.)
  - Task 113 says eighteen columns ran `sjscompiler`; its report shows seventeen.
- **Stage 0's `fib(25)`** is recorded as 564.5, 591.7 and 593 ms in three places. `history.json`'s
  Stage 1 commit `044aa69` is on no branch.
- **`ROADMAP.md`'s delivered table is stale against the stocktakes.**
  - It gives "2.5x plain JS on calls" (now 1.15) and "1.7x" against Gambit-JS (now 0.30).
  - Its per-class figures against the interpreter have no recorded method.
- **Three ratio conventions coexist:** ours over theirs, times faster, and new over old. "Against the
  interpreter" changed meaning on 2026-10-12, so September's 126 times and the stocktakes' 130 times
  are not one series.
- **`CLAUDE.md` points browser testing at `ui.html`,** which does not exist; the page is `web/tests.html`.
- **The findings log links back to the plan and the design document** in a few places, against its own
  one-way rule ([method.md](method.md)).
- **`benchmarks/run_codegen.js` prints `TIERS DISAGREE` but still reports the figure,** despite its
  header. The plan says 22 corpus programs where the manifest has 23.
- **Stale statements in the design document and code comments** ([design.md](design.md), last section):
  - [../compiler_design.md](../compiler_design.md) names `assigns-an-import?`, which doesn't exist (the
    check is `closed-unit-importing` in `expander.scm`).
  - It says saved frames are copied, though the code shares them.
  - It says a JavaScript function's integral result reads as inexact on a direct call, though since
    task 47 it reads as exact.
  - It lists three R7RS deviations that no longer hold: `equal?` on cycles, `read-char`, and the file
    procedures.
  - `src/compiler/runtime.js` says an exact integer is a `BigInt`, stale since task 43.
  - `src/compiler/ahead.scm` says `dynamic-wind`, `guard` and `parameterize` refuse a build, stale
    since tasks 106 and 108.
- **Stale statements in the interpreter-era documents** ([interpreter_foundations.md](interpreter_foundations.md),
  last section):
  - [../hygiene.md](../hygiene.md) says "pure marks, no renaming", but the expander renames every local.
  - [../core-interpreter-implementation.md](../core-interpreter-implementation.md) says "four registers"
    and lists five.
  - [../numeric_tower_discussion.md](../numeric_tower_discussion.md) recommends `BigInt` for exact
    integers, superseded by task 43 without a note.
- **Earlier stocktakes' `compiler` figures are suspect.** They may have run beside Gambit's GCC
  build of the same program ([results.md](results.md) §3.2).

*Added at `224bf8b`*, from the optimizer plan (details and line numbers in method.md's table of
disagreements):

- **The plan's gates name things that no longer exist:** `ui.html` in gate 1, a "22-library corpus"
  in gate 4.
- **The plan calls itself living beside `compiler_plan.md`,** which the project's rules make the
  only place that ranks compiler work; the arc's milestones were ranked in the plan's own checklist.
- **The *Fixing Letrec* citation** in the plan and in `src/compiler/ir.scm:1690` (see *Open
  problems*).
- **P1.1's checklist row** compares with 24.2 ns, which was not its parent's figure (15.1, R212);
  **P1.4's 4.03x** on `symbolic-rewriter` measured an error being raised and caught (R208). Both rows
  are annotated.

## Questions for Mark

These are things the record can't settle, and an article should.

1. **The "(AI assisted)" continuation document — answered by verification.** It is Joe Marshall's
   blog post of 28 October 2025, which he wrote with an AI's help, not a paper
   ([bibliography.md](bibliography.md), correction 1). Was the interpreter, begun 2025-11-21, started
   from that post? That would be worth telling in the history.
2. **The interpreter era's tools.** The repository shows Gemini 2.5/3.0 (`04a069d`), Antigravity
   (`01b5dcb`, the `.agent/` layout) and 16 commits by `google-labs-jules[bot]` before the compiler
   work, which was all Claude Code. How was the interpreter's work divided among them? Did the
   `walkthrough.md` convention come from Antigravity? Should the process article cover both eras?
3. **How to describe the assistant's part.** Venues differ on AI authorship and disclosure.
   [ai_assisted_process.md](ai_assisted_process.md) gives the facts, but the framing is yours.
4. **Corrections in the repository's own documents and code comments — done 2026-11-06.**
   - [bibliography.md](bibliography.md) lists fourteen citation errors, for example:
     - the AI-assisted blog post treated as a 2005–2009 paper;
     - assignment conversion credited to Pettyjohn et al. (R14);
     - Kiselyov's `letrec^^` credited to Petrofsky (`macros.scm`, findings);
     - Dybvig, Hieb and Bruggeman dated 1992;
     - the second assessment's account of Loitsch and Stopify.
   - The list under *Discrepancies* above adds the design document's account of convention A, and the
     stale statements.
   - The append-only findings log can only be annotated, not rewritten.

   You chose to fix them. The citation errors are corrected in the rewritable documents and the two
   code comments, and annotated in the append-only and point-in-time ones; R168 records them. The
   stale statements under *Discrepancies* that are not citations are untouched.
5. **Publishing transcripts.** Some claims about the process rest on session transcripts that live
   only on this machine. Would you quote them, or publish excerpts?
6. **The first assessment's reviewer.** The 2026-09-26 assessment was written by a different model
   (Claude Fable 5.1) from the one doing the work. Was that a deliberate independent review? It is
   worth saying so in a process article if it was.
7. **Mutable strings.** Your idea of Proxy-backed strings (session `fde7a519`, 2026-09-28) was not
   taken up, and the record doesn't say why. Should the reason be recorded?
8. **Raw data.** `benchmarks/history.json` stopped after two snapshots, and no run records were kept
   from 2026-09-19 to 2026-10-12. Does anything exist elsewhere?
9. **Machine and Node version.** Did either change during the work? R0 records Node v24.11.1 on
   darwin/arm64.

*Added at `224bf8b`, about the optimizer arc:*

10. **Who wrote the optimizer plan, and with what tool?** It arrived whole in `19cae2e` (2026-12-03),
    431 lines, and no session file on this machine has a record from 2026-12-03T00:53Z to
    2026-12-05T00:22Z. An article on the plan as hypotheses
    (piece 7) needs to say where it came from.
    *Answered 2026-12-08:* "The optimizer plan was originally developed by the Google Antigravity
    (using the Fable model) and modified based on comments from Claude Code."
    *Corrected by Mark the same day:* "I misspoke. The plan was written by Gemini Carbon and then
    provided with comments by Claude Fable 5.2." He thought the comments came before the first commit,
    and the record agrees: the review is Claude Code session `d1fc3204` (a worktree, `claude-fable-5-2`,
    2026-12-02T21:50Z to 2026-12-03T00:53Z), and the draft it reviewed, 517 lines dated 2026-12-02,
    is kept verbatim in [sources/optimizer_plan_draft_2026-12-02.md](sources/optimizer_plan_draft_2026-12-02.md). What the review said and what changed between
    the draft and the commit are in [ai_assisted_process.md](ai_assisted_process.md), section 9.
    *Why Antigravity, and why back* (Mark, 2026-12-08): he "suspected that Claude Code might be being too
    conservative or limited in trying potential optimizations", and wanted to try Google's new Gemini
    model, Gemini Carbon; he switched back to Claude Code at P3.1 when he "ran out of quota on
    Antigravity". On first reading the plan he "was excited that there still appeared to be more
    opportunities for significant optimizations that Claude Opus hadn't discovered or considered".
11. **The fifteen commits without a trailer.** `19cae2e` through `576f5f8` (2026-12-03 18:49Z to
    2026-12-04 20:52Z) carry no `Co-Authored-By` line; from `a44cba9` on, every commit of the arc does.
    The repository does not say who or what made the first fifteen; the gap in session records above
    covers them. A process article has to describe them one way or the other.
    *Answered 2026-12-08:* they are by Google Antigravity. The arc therefore had two agents: Antigravity
    wrote the plan, with Gemini Carbon, and built P0.1-P2.4, and Claude Code built P3.1-P7.2. Mark did
    not say which model Antigravity ran for the fifteen commits.
12. **May the plan and its outcomes be described in a paper?** In particular the count of its beliefs
    that measurement contradicted (method.md, section 14.4), which reads as a judgement of the plan's
    author.
    *Answered 2026-12-08:* yes. "It's useful to be able to judge the success of AI generated plans and
    designs." The count is then the point, not a hazard: it measures how an AI-written plan held up
    against measurement ([sources/plan_beliefs.md](sources/plan_beliefs.md)).

