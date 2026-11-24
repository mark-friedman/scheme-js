# Notes for writing

Things that don't belong to any one topic but matter when writing an article or paper: what could
be written, for whom, what to be careful of, and what is still to settle. The facts here are sourced
in the other files of this dossier, which this file links to rather than repeats.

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
   itself as a 52nd program ([results.md](results.md)).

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

## Threats to validity to address

- **One engine.** Every number is V8: Node, and Chrome for page measurements. The browser constraint
  covers Firefox and Safari, whose JITs behave differently. Code-generation choices tuned to TurboFan
  (R120, R154, R163, R165) may not carry over.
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

## Headline numbers

The ten numbers [results.md](results.md) would put in an abstract, each with its source there:

1. **The starting gap.** `fib(30)` took 6,524 ms interpreted, against 10 ms in plain JavaScript (650
   times), and about 95% of it was interpretive overhead (R0).
2. **Built ahead of time against `main`'s interpreter**, by class: calls 310 times faster, small
   integers 662, floats 345, lists 294, continuations 36.3, bignums 147, strings 1.70 (stocktake of
   2026-11-07; 95% intervals in [results.md](results.md) §4.4).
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
