# Timeline

Dated milestones of Scheme-JS, sparse before the compiler effort and dense from its start on 2026-09-18.
Raw material for a paper's narrative; the measured results behind each entry are in
[results.md](results.md).

**Dates** are commit author dates (US Pacific) from `git log`, unless an entry says otherwise. From
2026-09-18 to 2026-09-21 the work landed in four large commits, so the finer dates for those days come from
the private memory file kept beside the project
(`~/.claude/projects/-Users-mark-code-scheme-js-4/memory/compiler-investigation.md`, cited as *memory* with
its line), which dates each increment; the findings log itself carries no dates for them.

**References**: a commit hash; *task N*, a row of [compiler_plan_completed.md](../compiler_plan_completed.md)
or [compiler_plan.md](../compiler_plan.md); *RN*, an entry of [compiler_findings.md](../compiler_findings.md);
*D*, a decision in the plan's *Decided, so not open* section.

Entries marked **turning point** changed the direction of the work, not only its figures.

As of 2026-11-06 the branch `compiler-investigation` is at `4f6d37d`, dated 2026-10-18 17:13; nothing has
been committed since.

---

## Before the compiler: the interpreter (2025-11-21 to 2026-04-03)

| date | event | reference |
|---|---|---|
| 2025-11-21 | Initial check-in: a Scheme interpreter in JavaScript, with JavaScript interop tests from the first day | `04a069d`, `a5a8bcf` |
| 2025-11-25 | Macros begin; `syntax-rules` | `532b425`, `64cc8d0` |
| 2025-11-26 | Vectors; interop reworked to call JavaScript functions directly; records, strings, equality; the REPL page apart from the test page | `29626f2`, `65c6383`, `3294da9` |
| 2025-12-07 | `dynamic-wind` | `aa92b98` |
| 2025-12-08 | `define-library` | `e0ae233` |
| 2025-12-10 | Hygiene added to macros; an R7RS roadmap file | `798ea1d`, `24cfbdf` |
| 2025-12-21 | Fully hygienic macros | `3fb4192` |
| 2025-12-23 | Chibi's R7RS compliance tests added | `3ad99c5` |
| 2025-12-25 | Bytevectors, `letrec*`, multiple values; more of the numeric tower | `8ec0fa5`, `5bc19c6` |
| 2025-12-29 | A Node REPL | `70bf902` |
| 2025-12-30 | The full numeric tower, on a branch | `ffe5a72` |
| 2026-01-13 | The REPL as a web component | `2c7a33d` |
| 2026-01-27 | The numeric tower merged with `BigInt` exact integers | `e856bd3` |
| 2026-01-30 to 02-07 | The debugger: design documents, core infrastructure, `runAsync`, REPL debuggers in Node and the browser, merged | `d07db9b`, `37f469d`, `0b8305e`, `23212c1`, `b1dcf0b` |
| 2026-02-06 | The REPL served as a GitHub Page | `54e3b51` |
| 2026-02-11 | `debugger-take-3` branches off `main`: the Chrome-extension debugger (31 commits, to 2026-04-03) | `0ff36e8` … `031d8a1` |
| 2026-02-24 | `define-macro` (merged 2026-03-20) | `173fe39`, `fd08480` |
| 2026-03-24 | Last commit on `main` before the compiler effort (GitHub Actions on Node 24) | `0e334f3` |
| 2026-04-03 | Last commit on `debugger-take-3` | `031d8a1` |
| 2026-04-04 to 09-17 | No commits on any branch | `git log --all` |

---

## The compiler (2026-09-18 to 2026-10-18)

### 2026-09-18: measurement, the bake-off, a first tier, and the correction

| date | event | reference |
|---|---|---|
| 2026-09-18 | **Turning point: the founding analysis.** `fib(30)` 6,524 ms against plain JavaScript's 10 ms (650x) and Gambit's interpreter's ~240 ms; ~95% of the run interpretive overhead; a compiler to JavaScript judged very likely to pay, under four constraints (JavaScript interop, browser and CLI, REPLs, debuggers) plus full `call/cc` and R7RS-small | R0, commit `e62530a` ("Stage 0, 1 and 2a") |
| 2026-09-18 | Stage 0: the measurement gate; eight programs after Thivierge and Feeley; step counts; the R7RS audit (7 identifiers missing, 2 stubs) | `cfa2d17` (history snapshot), [performance_baseline.md](../performance_baseline.md), R1-R3 |
| 2026-09-18 | Stage 1, the interpreter's representation: 2.57x, where 10-30x had been predicted; gap to `gsi` ~26x → ~8x; lexical addressing skipped as worth ~1.17x | R4-R9 |
| 2026-09-18 | **Turning point: the calling-convention bake-off.** Two prototype compilers; convention B (native JavaScript stack, trampolined tail calls, cooperative unwinding for captures) beats an explicit frame stack 17.5x to 13.0x over the interpreter, and shows 13 Scheme frames on the JavaScript stack against 1; costs 4.09x in code size | R10-R14, [D](../compiler_plan.md#L397) |
| 2026-09-18 | Stage 2b increment 1: the first tier, compiling the analyzed AST; 5.35x; declining procedures that mention `call/cc` found unsound (`btsearch` wrong answer); tier opt-in and off | R15-R17 |
| 2026-09-18 | Increment 1b, primitives inlined: ~12x; a guarded self-call 7% slower, removed ("profile to find candidates, A/B to decide") | R18, R19 |
| 2026-09-18 | **Turning point: the benchmark-validity review.** The ~12x is 1.39x on the repository's own Scheme; the suite was fitted to the optimizations. Decision to take programs nobody here chose | R20-R22 |
| 2026-09-18/19 | **Turning point: the canonical R7RS suite** vendored from `ecraven/r7rs-benchmarks` and run against Gambit and Racket. It finds four conformance gaps (R25), wrong answers at the tier boundary (R26), and that the tier is "either unsound or vacuous": the sound guard compiles nothing in 0 of 41 programs (R28). R29 concludes the tier is only a control-flow optimizer | R23-R31, [r7rs_benchmark_results.md:3](../r7rs_benchmark_results.md#L3), memory L174 |

### 2026-09-19 to 2026-09-21: soundness, coverage, and the compiler moving to Scheme

| date | event | reference |
|---|---|---|
| 2026-09-19 | Increment 2a: the boundary conversion fixed; it had also been suppressing speed (call class 4.17x → 6.69x) | R32, memory L224 |
| 2026-09-19 | 2b′: a call-graph guard; all 41 programs correct under the tier for the first time | R35, memory L267 |
| 2026-09-19 | 2c: hygiene resolved at expansion time | R38, memory L301 |
| 2026-09-19 | **Turning point: `letrec` a core form (2c′).** Every named-`let` loop had been uncompilable; fixnum 1.01x → 11.95x. **R29 overturned** | R39, task 2, memory L336 |
| 2026-09-19 | **Turning point: compiled frames take part in continuations.** Resumable twins and the capture protocol (2b.2a-2c); the guard becomes a speed heuristic, not a soundness device | R40-R43, task 3, memory L422-L516 |
| 2026-09-19 | Twin code grows 2.06x per nesting level | R44 |
| 2026-09-20 | **Turning point: the symbolic-code weakness was an interpreted standard library.** The lowering pass ported to Scheme as an experiment: 10.8x from compiling the library under it; every figure argued against self-hosting was measuring that | R45, task 4, memory L546 |
| 2026-09-21 | The standard library compiled ahead of time; `apply` unblocked by a one-line fix (coverage 623 → 807 of 1,089); `let` chains (R47); `values` (R48); compiled `call/cc` and the boxing bug (R49); build-time AOT (R50, CSP-safe); letrec-aware lambda lifting (R51) | tasks 5-10, `01ef22e` |
| 2026-09-21 | **Turning point: the compiler compiles itself.** `ir.js` deleted; the lowering pass is `ir.scm`; the bootstrap terminates in the interpreter; ~18x slower than the JavaScript it replaced | R52, task 11 |
| 2026-09-21 | The canonical programs become tests in `npm test` (82 assertions) | R53, task 12 |
| 2026-09-21 | `main` receives its last commit, `00e8359`, later the stocktakes' `sjs-main` | `00e8359` |

### 2026-09-22 to 2026-09-27: code generation in Scheme, an assessment, the tier on by default

| date | event | reference |
|---|---|---|
| 2026-09-22 | The strategy document split into findings (append-only), design and plan | `c68680f`, [compiler_findings.md:3](../compiler_findings.md#L3) |
| 2026-09-23 | Liveness for frame spills: generated code 12.75 → 5.93 MB | task 14, R55, `e319b38` |
| 2026-09-23 | SRFI 125 and 128 | task 15, `760b5a6` |
| 2026-09-23 | **Decision: new compiler code starts in Scheme** ("write it in JavaScript now, port later never ported anything") | [D](../compiler_plan.md#L499), R56 |
| 2026-09-24 | **Turning point: the emitter in Scheme** (with `lift.scm`, `liveness.scm`, `inline.scm`), byte-identical on >10,000 procedures; code generation 7.5x slower than the JavaScript | task 20, R64, `9b6e786` |
| 2026-09-24 | The compiler a Scheme library, split out of the page bundle; every page had been running the compiler at start-up | task 21, R65, `dc5e6bd` |
| 2026-09-24 | Globals read through cells (call class 1.63-1.67x); `case`, and a profile that re-ranked the plan | tasks 22-23, R66-R71, `9b45274` |
| 2026-09-25 | Flonum fast paths (flonum 7.51x), inline vector access, tail calls between procedures | tasks 24-26, `4d348cf`, `80b5069`, `a0bb098` |
| 2026-09-26 | Deep recursion past the JavaScript stack | task 27, `a175285` |
| 2026-09-26 | Per-class table of the tier over the interpreter after tasks 18-27 (flonum 126x … string 1.04x) | `803ed49`, [r7rs_benchmark_results.md:1108](../r7rs_benchmark_results.md#L1108) |
| 2026-09-26 | **Turning point: the first step-back assessment.** "The design is right"; but twenty-seven tasks in, the tier "has still reached no user". Decisions: the tier's first user is this implementation; the Chrome extension is not a goal; strict CSP degrades gracefully | [compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md), [D](../compiler_plan.md#L375), [D](../compiler_plan.md#L385), [D](../compiler_plan.md#L391) |
| 2026-09-26 | Errors raised in compiled code; conformance suites in `npm test` in both library configurations; captures unwind through nested interpreters; a differential fuzzer (R81); debugging compiled code by running its closures | tasks 28-31, 33; `ff047a2`, `964bacd`, `8e2bac6`, `3ab7bae`, `dcdb1f4` |
| 2026-09-27 | **Turning point: compiled code against other Schemes for the first time.** Level with Gambit's JavaScript on calls, faster on flonums and strings, behind on continuations; 2.5x plain JavaScript on calls | task 36, R83, `b94f67c` |
| 2026-09-27 | Real R7RS code (the corpus): 98% of control-form declines end at `call/cc`, nearly all escapes | R86, `e339bd6`, `cbf297a`, [corpus_decline_results.md](../corpus_decline_results.md) |
| 2026-09-27 | Top-level expressions compiled: `nboyer` 16.1 → 0.23 s | task 35, R84, `3599970` |
| 2026-09-27 | Decision: no CI for this branch until it merges | [task 32](../compiler_plan.md#L313) |
| 2026-09-27 | **Turning point: the tier policy and the tier on by default** in the CLI, the browser and both REPLs: a procedure that loops or makes procedures compiled when bound, any other on its second call; `fib(30)` from the CLI 1,821 → 64 ms | task 34, `43e9a54`, `439d79d` |

### 2026-09-28 to 2026-10-06: the system moves to Scheme

| date | event | reference |
|---|---|---|
| 2026-09-28 | Mutable strings (newly made strings may change) | task 49, R89, `a05eabe` |
| 2026-09-28 | Procedures that capture compiled; those re-entered far more than saved switched back | task 37(a), R90, `438459a` |
| 2026-09-29 | **Turning point: "As much of the interpreter and compiler as can be is Scheme."** The rule widened from the compiler to the whole system | [D](../compiler_plan.md#L431), `44c6db2` |
| 2026-09-29 | The compiler's driver and the tier's policies in Scheme | task 50, `778d990` |
| 2026-09-30 | The Scheme-first rule in one place, with a hook and a language count; compiled code with no interpreter beneath it a goal, ranked low | `55a4e7d`, [D](../compiler_plan.md#L427) |
| 2026-09-30 | Gambit compiled to C joins the comparison | `1f09d8c`, `f798ffe` |
| 2026-10-01 | The interpreter calls the tier's Scheme directly; compiled procedures callable from JavaScript like closures; calling Scheme from JavaScript is public interop; `js-auto-convert` removed | tasks 71, 74, 72, 47, 78, 81; `0b64bb5`, `d7fedba`, `4e899c6`; [D](../compiler_plan.md#L400)-[D](../compiler_plan.md#L420) |
| 2026-10-02 | **Turning point: compiling is measured on more than kernels.** `run_tier.js` gains the test-file, corpus and page sets, on which a library's procedures are made to wait ten calls; compiling the canonical programs 3,859 → ~1,280 ms | task 80, R94, `056afce`, `1e50eec`, [D](../compiler_plan.md#L476), [D](../compiler_plan.md#L491) |
| 2026-10-02 | SRFI 151; liveness on its bit sets | `0e8785a`, `af17447` |
| 2026-10-03 | The library system in Scheme (a start grew 77-118 ms, where 5-10 ms had been estimated); tables that restore a library without running its source; a compiled closure keeps its identity; one thin door into the compiler | tasks 64, 69, 83, 75; R109, R110; `9a3abdb`, `55363fa`, `6e92a45`, `a1d6576` |
| 2026-10-03 | **Decision: the primitives stay JavaScript** (string procedures over four primitives in Scheme: `string-append` 66x slower) | task 61, R113, `e0b42f0`, [D](../compiler_plan.md#L445) |
| 2026-10-03 | Source maps: compiled Scheme in the browser's DevTools | task 39, `0623666` |
| 2026-10-03 | The escape fast path moved down: escapes are rare in programs | R111, `8b463c7` |
| 2026-10-04 | The rest of R7RS-small's identifiers; dot notation against R7RS identifiers; imports define what a program sees; `syntax-error`, `include` | tasks 55-57, 48, 85-87 |
| 2026-10-04 | The debugger's logic in Scheme; the reader in Scheme; per-procedure deoptimization for debugging | tasks 67, 63, 40; `0190cd5`, `bf233a8`, `553ffdf` |
| 2026-10-04 | Decision: the `debugger-take-3` branch is ignored | [D](../compiler_plan.md#L385) |
| 2026-10-05 | **Turning point: the expander in Scheme; the JavaScript analyzer deleted** (the two agreed on 2,021,312 forms); a procedural macro's procedure runs where the macro is defined | task 45, `5d28ec6`, `251f709`, [D](../compiler_plan.md#L367) |
| 2026-10-05 | Bignums profiled: 98% was one primitive's algorithm (`pi` 560 → 2.0 ms); the numeric primitives stay JavaScript | task 42, R119, `893a62d`, `ea5e930`, [D](../compiler_plan.md#L457) |
| 2026-10-06 | **Turning point (representation): small exact integers as JavaScript numbers, integral inexacts boxed**, prototyped 2026-10-05, kept: fixnum 0.59x the time, `fibfp` 1.81x | task 43, R120, R121, `2433b40`, [D](../compiler_plan.md#L355) |
| 2026-10-06 | Chibi's tests as Chibi wrote them (1,225); the printer in Scheme; the build steps as Scheme programs; JavaScript calling compiled Scheme through its entry (460 → 48 ns) | tasks 89, 90, 66, 76, 92 |
| 2026-10-06 | Twins that can never run measured at 1.9% of the code | task 41, R132, `41c74b7` |

### 2026-10-07 to 2026-10-11: ahead of time, DevTools, and a stop

| date | event | reference |
|---|---|---|
| 2026-10-07 | `threads10` transcribed from Thivierge and Feeley's Figure 15; `threads` found to measure `append` | R133, `95c5b3a` |
| 2026-10-07 | Gambit's `compiler` vendored as a canonical program; it finds a compiler defect | task 44, R134, `70f396b` |
| 2026-10-07 | The harness runs programs as a program runs (R136); a program's own library code measured and not shipped (R138); unwinds no longer `Error`s (`ctak` 152 → 68 ms) | tasks 94, 95, 96 |
| 2026-10-07 | Decision: page load and size acceptable for now | [task 41](../compiler_plan.md#L306) |
| 2026-10-07 | Compiled code finishes its own captures; the runtime apart from the interpreter | tasks 77, 97; `3a9e3f1`, `ca10b27` |
| 2026-10-07 | **Turning point: whole programs compiled ahead of time**, run with no interpreter, expander, reader or library system | task 98, `cf87a3f` |
| 2026-10-08 | `node repl.js --build PROGRAM -o OUT`: one ES module, ~1 MB (160 KB gzipped), 45-50 ms from spawn to exit | task 99, `f1e0aed` |
| 2026-10-08 | Generated code reads the runtime fast when bundled (`nboyer` 1.92x through the bundle) | task 101, R141, `e38a749` |
| 2026-10-08 | Programs that read; the suite through the page bundle; `this`; exact division (and R142: a copy of the repository runs code differently); winds, `parameterize`, handlers ahead of time; tasks 53 and 58 closed on measurement | tasks 100, 102-108, 38, 53, 58 |
| 2026-10-08/09 | Scheme and JavaScript debugged together in DevTools; source map scopes (which DevTools' Scope pane does not read) | task 84, R144-R147, `fccde66` |
| 2026-10-10 | Inline type tests, record accessors, optional arguments; records made inline; a jump from an inline loop to the loop around it | tasks 54, 109, 110 |
| 2026-10-10 | The evaluator in Scheme's ceiling measured; built on a branch | `4cc6092`, `d33334c` (branch `evaluator-in-scheme-investigation`) |
| 2026-10-11 | **Turning point (stop): the evaluator stays JavaScript.** In Scheme it ran 1.23x the JavaScript evaluator's time on the canonical suite interpreted and added ~860 KB to a page; branch kept unmerged for reference | task 68, R148-R151, `a363a6c`, `80e7712` |

### 2026-10-12 to 2026-10-18: the stocktakes and the closed world

| date | event | reference |
|---|---|---|
| 2026-10-12 | Temporaries dead where saved no longer saved | task 111, R152, `adb00ec` |
| 2026-10-12 | **Turning point: the first stocktake.** Every configuration of ours and every Scheme installable, 51 programs, 6,215 runs kept. Built ahead of time 1.7-10x the native compilers by class but continuations (8.5-36x); faster than Gambit's JavaScript in every class; the interpreter the fastest of the three Schemes in JavaScript | `2f6dfc4`, `353fdcc`, `ccd7dfa`, [r7rs_benchmark_results.md:717](../r7rs_benchmark_results.md#L717) |
| 2026-10-14 | The stocktake as a page of charts; the `r7rs-stocktake` skill; Kawa joins | `9feb5ff`, `105037f`, `11cfc42` |
| 2026-10-14 | **Turning point: the compiler as a benchmark (`sjscompiler`)**, run by 17 columns: compiled up front 4.94x Chez's time an iteration (3.1x past the first, R155); compiling worth 35x on the compiler itself | task 113, `9266bb4`, `31463bf` |
| 2026-10-14 | **Decision: outside the REPL, a definition never assigned in its unit may be compiled as a constant**, as every native compiler compared is told | `91efc19`, [D](../compiler_plan.md#L339) |
| 2026-10-15 | **Turning point: the closed-world rule** (a program that begins with imports is closed; assigning an import is a syntax error), and its ceiling measured before building: 1.31x at most, nearly all of it the primitive guards | tasks 114, 115; R153, R154; `ad4c8bf`, `2a9aa56` |
| 2026-10-15 | `sjscompiler` profiled; list searches; `equal?` (10.4 → 1.91 s); `gcbench` was records (6.5 → 1.33 s); the tier's lag on four programs; guards dropped ahead of time (1.21x) and under the tier (1.20x); the harness runs programs closed; hot unnamed closures compiled | tasks 116, 127, 117, 118, 112, 126, 123, 132, 131, 130; R155-R160 |
| 2026-10-16 | **The second stocktake** (21 columns, closed programs, 6,622 runs): compiled code 1.05-2.4x faster by class than four days before | `9645659`, [r7rs_benchmark_results.md:261](../r7rs_benchmark_results.md#L261) |
| 2026-10-17 | Self tail calls loop in-process (call class 1.15x under the tier); small-integer sums tested as 32-bit integers first (fixnum 1.10-1.11x); three closures of each library procedure diagnosed; Node's compile cache on in the CLI | tasks 133, 124, 137; R161-R163; `5b65e5c`, `e02a31d`, `66f746e`, `829dad6` |
| 2026-10-17/18 | **The third stocktake** at `829dad6` (load 1.7), LIPS added the next day | `7372a61`, `f52e80f`, [r7rs_benchmark_results.md:152](../r7rs_benchmark_results.md#L152) |
| 2026-10-18 | **Turning point: the second assessment, "Where the compiler stands".** Within its design the code generator is "nearly" at a local maximum; proposed next: the distance between generated code and what users get, then two ceilings, then the share of time interpreted | [compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md), `7372a61` |
| 2026-10-18 | Saved frames made by constructors (V8 pretenuring; continuation class 1.28x under the tier); `sum`'s loop diagnosed (a never-taken call keeps V8 from compiling it as plain JavaScript); the tier as fast as up front once warm on `compiler` | tasks 135, 136, 134; R164-R166; `7ca8f21`, `32fa9be`, `f019dd8` |
| 2026-10-18 | Ceilings: known local calls 1.03x (not worth building), a closure as one function 1.08x on lists (planned as task 142) | tasks 138, 139, `40156f2` |
| 2026-10-18 | Where a first run goes: the evaluator 2-16%, the tier's hooks 41-64%, half of that generating resumable forms (planned as task 143) | task 140, R167, `4f6d37d` (HEAD) |
| 2026-10-19 to 11-06 | No commits | `git log` |
| 2026-11-07 | Source map scopes moved to the current ECMA-426 draft, the tests to Chrome 157, whose Scope pane shows Scheme's variables behind a browser feature; the bake-off re-measured in 20 processes (A 13.0x, B 17.7x) | task 144, `87f5d5a`, `3470f85` |
| 2026-11-07 | **The fourth stocktake** at `3470f85` (load 1.6, 5,974 runs), every ratio with a 95% interval: built ahead of time 2.05-6.04 times Chez outside bignums and continuations, 31.7 on continuations (from 33.8, task 135's frames); faster than Gambit's JavaScript in every class (0.015-0.78); the tier within 1.08x of up front in every class; `sum` 0.87x built ahead of time (135 past V8's inlining limit, task 141 the remedy) | `044b0e0`, [r7rs_benchmark_results.md:24](../r7rs_benchmark_results.md#L24) |

---

## The task numbers' order

Task numbers name tasks and never change, so they are not chronological: task 34 (tier on by default)
finished on 2026-09-27, after task 36; task 37 was closed on 2026-10-08 after 106 and 108; task 43 (2026-10-06)
came after 64-69 ([compiler_plan.md:11-17](../compiler_plan.md#L11)). The completed file lists tasks in the
order they finished ([compiler_plan_completed.md](../compiler_plan_completed.md)), which is the order used
above. The findings log's R-numbers, by contrast, are in the order the beliefs were falsified.
