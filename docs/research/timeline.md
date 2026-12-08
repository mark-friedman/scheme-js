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

First written 2026-11-06, when the branch `compiler-investigation` was at `4f6d37d`, dated 2026-10-18
17:13. Brought up to date 2026-12-08, the branch at `4ba11f0`, dated 2026-12-08 13:01.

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

## The compiler (2026-09-18 to 2026-12-08)

### 2026-09-18: measurement, the bake-off, a first tier, and the correction

| date | event | reference |
|---|---|---|
| 2026-09-18 | **Turning point: the founding analysis.** `fib(30)` 6,524 ms against plain JavaScript's 10 ms (650x) and Gambit's interpreter's ~240 ms; ~95% of the run interpretive overhead; a compiler to JavaScript judged very likely to pay, under four constraints (JavaScript interop, browser and CLI, REPLs, debuggers) plus full `call/cc` and R7RS-small | R0, commit `e62530a` ("Stage 0, 1 and 2a") |
| 2026-09-18 | Stage 0: the measurement gate; eight programs after Thivierge and Feeley; step counts; the R7RS audit (7 identifiers missing, 2 stubs) | `cfa2d17` (history snapshot), [performance_baseline.md](../performance_baseline.md), R1-R3 |
| 2026-09-18 | Stage 1, the interpreter's representation: 2.57x, where 10-30x had been predicted; gap to `gsi` ~26x → ~8x; lexical addressing skipped as worth ~1.17x | R4-R9 |
| 2026-09-18 | **Turning point: the calling-convention bake-off.** Two prototype compilers; convention B (native JavaScript stack, trampolined tail calls, cooperative unwinding for captures) beats an explicit frame stack 17.5x to 13.0x over the interpreter, and shows 13 Scheme frames on the JavaScript stack against 1; costs 4.09x in code size | R10-R14, [D](../compiler_plan.md#L1023) |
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
| 2026-09-23 | **Decision: new compiler code starts in Scheme** ("write it in JavaScript now, port later never ported anything") | [D](../compiler_plan.md#L1125), R56 |
| 2026-09-24 | **Turning point: the emitter in Scheme** (with `lift.scm`, `liveness.scm`, `inline.scm`), byte-identical on >10,000 procedures; code generation 7.5x slower than the JavaScript | task 20, R64, `9b6e786` |
| 2026-09-24 | The compiler a Scheme library, split out of the page bundle; every page had been running the compiler at start-up | task 21, R65, `dc5e6bd` |
| 2026-09-24 | Globals read through cells (call class 1.63-1.67x); `case`, and a profile that re-ranked the plan | tasks 22-23, R66-R71, `9b45274` |
| 2026-09-25 | Flonum fast paths (flonum 7.51x), inline vector access, tail calls between procedures | tasks 24-26, `4d348cf`, `80b5069`, `a0bb098` |
| 2026-09-26 | Deep recursion past the JavaScript stack | task 27, `a175285` |
| 2026-09-26 | Per-class table of the tier over the interpreter after tasks 18-27 (flonum 126x … string 1.04x) | `803ed49`, [r7rs_benchmark_results.md:2805](../r7rs_benchmark_results.md#L2805) |
| 2026-09-26 | **Turning point: the first step-back assessment.** "The design is right"; but twenty-seven tasks in, the tier "has still reached no user". Decisions: the tier's first user is this implementation; the Chrome extension is not a goal; strict CSP degrades gracefully | [compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md), [D](../compiler_plan.md#L1001), [D](../compiler_plan.md#L1011), [D](../compiler_plan.md#L1017) |
| 2026-09-26 | Errors raised in compiled code; conformance suites in `npm test` in both library configurations; captures unwind through nested interpreters; a differential fuzzer (R81); debugging compiled code by running its closures | tasks 28-31, 33; `ff047a2`, `964bacd`, `8e2bac6`, `3ab7bae`, `dcdb1f4` |
| 2026-09-27 | **Turning point: compiled code against other Schemes for the first time.** Level with Gambit's JavaScript on calls, faster on flonums and strings, behind on continuations; 2.5x plain JavaScript on calls | task 36, R83, `b94f67c` |
| 2026-09-27 | Real R7RS code (the corpus): 98% of control-form declines end at `call/cc`, nearly all escapes | R86, `e339bd6`, `cbf297a`, [corpus_decline_results.md](../corpus_decline_results.md) |
| 2026-09-27 | Top-level expressions compiled: `nboyer` 16.1 → 0.23 s | task 35, R84, `3599970` |
| 2026-09-27 | Decision: no CI for this branch until it merges | [task 32](../compiler_plan.md#L903) |
| 2026-09-27 | **Turning point: the tier policy and the tier on by default** in the CLI, the browser and both REPLs: a procedure that loops or makes procedures compiled when bound, any other on its second call; `fib(30)` from the CLI 1,821 → 64 ms | task 34, `43e9a54`, `439d79d` |

### 2026-09-28 to 2026-10-06: the system moves to Scheme

| date | event | reference |
|---|---|---|
| 2026-09-28 | Mutable strings (newly made strings may change) | task 49, R89, `a05eabe` |
| 2026-09-28 | Procedures that capture compiled; those re-entered far more than saved switched back | task 37(a), R90, `438459a` |
| 2026-09-29 | **Turning point: "As much of the interpreter and compiler as can be is Scheme."** The rule widened from the compiler to the whole system | [D](../compiler_plan.md#L1057), `44c6db2` |
| 2026-09-29 | The compiler's driver and the tier's policies in Scheme | task 50, `778d990` |
| 2026-09-30 | The Scheme-first rule in one place, with a hook and a language count; compiled code with no interpreter beneath it a goal, ranked low | `55a4e7d`, [D](../compiler_plan.md#L1053) |
| 2026-09-30 | Gambit compiled to C joins the comparison | `1f09d8c`, `f798ffe` |
| 2026-10-01 | The interpreter calls the tier's Scheme directly; compiled procedures callable from JavaScript like closures; calling Scheme from JavaScript is public interop; `js-auto-convert` removed | tasks 71, 74, 72, 47, 78, 81; `0b64bb5`, `d7fedba`, `4e899c6`; [D](../compiler_plan.md#L1026)-[D](../compiler_plan.md#L1046) |
| 2026-10-02 | **Turning point: compiling is measured on more than kernels.** `run_tier.js` gains the test-file, corpus and page sets, on which a library's procedures are made to wait ten calls; compiling the canonical programs 3,859 → ~1,280 ms | task 80, R94, `056afce`, `1e50eec`, [D](../compiler_plan.md#L1102), [D](../compiler_plan.md#L1117) |
| 2026-10-02 | SRFI 151; liveness on its bit sets | `0e8785a`, `af17447` |
| 2026-10-03 | The library system in Scheme (a start grew 77-118 ms, where 5-10 ms had been estimated); tables that restore a library without running its source; a compiled closure keeps its identity; one thin door into the compiler | tasks 64, 69, 83, 75; R109, R110; `9a3abdb`, `55363fa`, `6e92a45`, `a1d6576` |
| 2026-10-03 | **Decision: the primitives stay JavaScript** (string procedures over four primitives in Scheme: `string-append` 66x slower) | task 61, R113, `e0b42f0`, [D](../compiler_plan.md#L1071) |
| 2026-10-03 | Source maps: compiled Scheme in the browser's DevTools | task 39, `0623666` |
| 2026-10-03 | The escape fast path moved down: escapes are rare in programs | R111, `8b463c7` |
| 2026-10-04 | The rest of R7RS-small's identifiers; dot notation against R7RS identifiers; imports define what a program sees; `syntax-error`, `include` | tasks 55-57, 48, 85-87 |
| 2026-10-04 | The debugger's logic in Scheme; the reader in Scheme; per-procedure deoptimization for debugging | tasks 67, 63, 40; `0190cd5`, `bf233a8`, `553ffdf` |
| 2026-10-04 | Decision: the `debugger-take-3` branch is ignored | [D](../compiler_plan.md#L1011) |
| 2026-10-05 | **Turning point: the expander in Scheme; the JavaScript analyzer deleted** (the two agreed on 2,021,312 forms); a procedural macro's procedure runs where the macro is defined | task 45, `5d28ec6`, `251f709`, [D](../compiler_plan.md#L993) |
| 2026-10-05 | Bignums profiled: 98% was one primitive's algorithm (`pi` 560 → 2.0 ms); the numeric primitives stay JavaScript | task 42, R119, `893a62d`, `ea5e930`, [D](../compiler_plan.md#L1083) |
| 2026-10-06 | **Turning point (representation): small exact integers as JavaScript numbers, integral inexacts boxed**, prototyped 2026-10-05, kept: fixnum 0.59x the time, `fibfp` 1.81x | task 43, R120, R121, `2433b40`, [D](../compiler_plan.md#L981) |
| 2026-10-06 | Chibi's tests as Chibi wrote them (1,225); the printer in Scheme; the build steps as Scheme programs; JavaScript calling compiled Scheme through its entry (460 → 48 ns) | tasks 89, 90, 66, 76, 92 |
| 2026-10-06 | Twins that can never run measured at 1.9% of the code | task 41, R132, `41c74b7` |

### 2026-10-07 to 2026-10-11: ahead of time, DevTools, and a stop

| date | event | reference |
|---|---|---|
| 2026-10-07 | `threads10` transcribed from Thivierge and Feeley's Figure 15; `threads` found to measure `append` | R133, `95c5b3a` |
| 2026-10-07 | Gambit's `compiler` vendored as a canonical program; it finds a compiler defect | task 44, R134, `70f396b` |
| 2026-10-07 | The harness runs programs as a program runs (R136); a program's own library code measured and not shipped (R138); unwinds no longer `Error`s (`ctak` 152 → 68 ms) | tasks 94, 95, 96 |
| 2026-10-07 | Decision: page load and size acceptable for now | [task 41](../compiler_plan.md#L897) |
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
| 2026-10-12 | **Turning point: the first stocktake.** Every configuration of ours and every Scheme installable, 51 programs, 6,215 runs kept. Built ahead of time 1.7-10x the native compilers by class but continuations (8.5-36x); faster than Gambit's JavaScript in every class; the interpreter the fastest of the three Schemes in JavaScript | `2f6dfc4`, `353fdcc`, `ccd7dfa`, [r7rs_benchmark_results.md:2414](../r7rs_benchmark_results.md#L2414) |
| 2026-10-14 | The stocktake as a page of charts; the `r7rs-stocktake` skill; Kawa joins | `9feb5ff`, `105037f`, `11cfc42` |
| 2026-10-14 | **Turning point: the compiler as a benchmark (`sjscompiler`)**, run by 17 columns: compiled up front 4.94x Chez's time an iteration (3.1x past the first, R155); compiling worth 35x on the compiler itself | task 113, `9266bb4`, `31463bf` |
| 2026-10-14 | **Decision: outside the REPL, a definition never assigned in its unit may be compiled as a constant**, as every native compiler compared is told | `91efc19`, [D](../compiler_plan.md#L965) |
| 2026-10-15 | **Turning point: the closed-world rule** (a program that begins with imports is closed; assigning an import is a syntax error), and its ceiling measured before building: 1.31x at most, nearly all of it the primitive guards | tasks 114, 115; R153, R154; `ad4c8bf`, `2a9aa56` |
| 2026-10-15 | `sjscompiler` profiled; list searches; `equal?` (10.4 → 1.91 s); `gcbench` was records (6.5 → 1.33 s); the tier's lag on four programs; guards dropped ahead of time (1.21x) and under the tier (1.20x); the harness runs programs closed; hot unnamed closures compiled | tasks 116, 127, 117, 118, 112, 126, 123, 132, 131, 130; R155-R160 |
| 2026-10-16 | **The second stocktake** (21 columns, closed programs, 6,622 runs): compiled code 1.05-2.4x faster by class than four days before | `9645659`, [r7rs_benchmark_results.md:1958](../r7rs_benchmark_results.md#L1958) |
| 2026-10-17 | Self tail calls loop in-process (call class 1.15x under the tier); small-integer sums tested as 32-bit integers first (fixnum 1.10-1.11x); three closures of each library procedure diagnosed; Node's compile cache on in the CLI | tasks 133, 124, 137; R161-R163; `5b65e5c`, `e02a31d`, `66f746e`, `829dad6` |
| 2026-10-17/18 | **The third stocktake** at `829dad6` (load 1.7), LIPS added the next day | `7372a61`, `f52e80f`, [r7rs_benchmark_results.md:1849](../r7rs_benchmark_results.md#L1849) |
| 2026-10-18 | **Turning point: the second assessment, "Where the compiler stands".** Within its design the code generator is "nearly" at a local maximum; proposed next: the distance between generated code and what users get, then two ceilings, then the share of time interpreted | [compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md), `7372a61` |
| 2026-10-18 | Saved frames made by constructors (V8 pretenuring; continuation class 1.28x under the tier); `sum`'s loop diagnosed (a never-taken call keeps V8 from compiling it as plain JavaScript); the tier as fast as up front once warm on `compiler` | tasks 135, 136, 134; R164-R166; `7ca8f21`, `32fa9be`, `f019dd8` |
| 2026-10-18 | Ceilings: known local calls 1.03x (not worth building), a closure as one function 1.08x on lists (planned as task 142) | tasks 138, 139, `40156f2` |
| 2026-10-18 | Where a first run goes: the evaluator 2-16%, the tier's hooks 41-64%, half of that generating resumable forms (planned as task 143) | task 140, R167, `4f6d37d` (HEAD) |
| 2026-10-19 to 11-06 | No commits | `git log` |
| 2026-11-07 | Source map scopes moved to the current ECMA-426 draft, the tests to Chrome 157, whose Scope pane shows Scheme's variables behind a browser feature; the bake-off re-measured in 20 processes (A 13.0x, B 17.7x) | task 144, `87f5d5a`, `3470f85` |
| 2026-11-07 | **The fourth stocktake** at `3470f85` (load 1.6, 5,974 runs), every ratio with a 95% interval: built ahead of time 2.05-6.04 times Chez outside bignums and continuations, 31.7 on continuations (from 33.8, task 135's frames); faster than Gambit's JavaScript in every class (0.015-0.78); the tier within 1.08x of up front in every class; `sum` 0.87x built ahead of time (135 past V8's inlining limit, task 141 the remedy) | `044b0e0`, [r7rs_benchmark_results.md:1721](../r7rs_benchmark_results.md#L1721) |
| 2026-11-08 to 11-23 | No commits: the next after `044b0e0` (2026-11-07 22:19) is `d9001a7` (2026-11-24 07:42) | `git log` |

### 2026-11-24 to 2026-12-02: other engines, the browsers, and tasks 141-176

| date | event | reference |
|---|---|---|
| 2026-11-24 | SpiderMonkey's and JavaScriptCore's shells and Hoot added as columns; this research dossier first committed; Gambit 4.9.8 with its SRFIs linked as Gambit built them (until then 4.9.5, its SRFIs interpreted) | `d9001a7`, `2678edf` |
| 2026-11-24 | **The suite on three engines** (task 145): ours interpreted faster off V8; ours compiled 1.5-2.6 times its V8 time on SpiderMonkey outside bignums and strings; built ahead faster than Gambit's JavaScript in every class but continuations, and than Hoot in every class, on all three; the one thing another engine breaks is the stack budget | `42f85d2`, [r7rs_benchmark_results.md:1605](../r7rs_benchmark_results.md#L1605) |
| 2026-11-24/25 | **The fifth stocktake** at `246c912`, with Hoot: nothing of ours moved; Gambit 4.9.8's interpreter 1.16-1.39x faster than 4.9.5's | `42f85d2`, [r7rs_benchmark_results.md:1474](../r7rs_benchmark_results.md#L1474) |
| 2026-11-25 | Where Hoot is faster (closures, complex numbers, nested loops); every open compiler task reassessed and reordered | `7454139`, `e4d156a` |
| 2026-11-25 | **Decision: Chrome and V8 decide; Firefox and Safari weigh in but cannot overrule** (the user): no change that slows V8 beyond the noise on any class; no code generated per engine | task 147, [D](../compiler_plan.md#L963) |
| 2026-11-25 | **The suite in the browsers** (task 147): headless is what users see; Firefox is its shell, Safari its shell a fifth slower, so the shells stay the routine tool. Continuations built ahead 3.3 times slower in Chrome were the harness's: Puppeteer's `Runtime` domain made `ctak` 3.9 times slower (task 151); Chrome is run with nothing attached from then on | tasks 147, 151; `4ac24d5`, [r7rs_benchmark_results.md:1322](../r7rs_benchmark_results.md#L1322) |
| 2026-11-26 | The stack budget kept at 65,536 (146); loops placed inside their procedure (149, list class 1.04-1.05x); inexact complex arithmetic before the tower (148); loops on small integers (141, `sum` 2.3-2.4x); resumable forms made when first needed under the tier (143, `run_tier.js`'s sets 1.06-1.18x) | tasks 146, 149, 148, 141, 143; R170-R175; `c474028`, `ee75893`, `8f4eb58` |
| 2026-11-27 | A closure as one function (142, its ceiling reached soundly); SRFI 151 without `BigInt` within 32 bits (152); the shipped libraries made once for the process and shared (137); control primitives as values in compiled code (153); procedures on raw doubles (88, `fibfp` 3.2x); `js-opaque` (59); the system's own Scheme open to the debugger (62); task 41's lever measured for the user | tasks 142, 152, 137, 153, 154, 88, 59, 62; R176-R181; `4e408e6`, `a5f3869`, `2b132e0`, `ffe3953`, `b885da0`, `05988c9`, `421f59b` |
| 2026-11-27 | Three days of compiler work timed as a whole, A B B A (`4ac24d5` against `9fb33e5`): run once as a page runs them, classes 1.19-1.45x; built ahead 1.006-1.359x by class | `cf2883b`, [r7rs_benchmark_results.md:1286](../r7rs_benchmark_results.md#L1286) |
| 2026-11-28 | **The sixth stocktake** at `cf2883b`: fixnums and floats about 1.3x in every compiled column (`fibfp` 3.2, `sum` 2.3-2.4) | `5888ae1`, [r7rs_benchmark_results.md:1126](../r7rs_benchmark_results.md#L1126) |
| 2026-11-28 | Kawa runs `sjscompiler` (158); the seed's libraries closed again (156); two constructs slower since 142 and 59 (157); `case` on integers by `===` (159); a build strict however it is loaded (R184); task 150 closed, Firefox's remaining gap left as it is by the user's decision | tasks 158, 156, 157, 159, 150; R182-R184; `f1190b3`, `aca34be`, `80b5291`, `7adb087` |
| 2026-11-28/29 | Up front against built ahead (160): what differed was what the code calls, V8 keeping one record of each function for every caller (R185); `maze` in Firefox and Safari (161); `vector-set!`, a global `set!`, the signs and parities inline (162-167) | tasks 160-167; R185-R188; `0659deb`, `26e8332`, `aa9511b` |
| 2026-11-29 | **The seventh stocktake** at `aa9511b` (load 2.5): classes 0.97-1.08x; `maze` 1.44-1.60x, `nucleic` 1.23-1.31x | `8297a93`, [r7rs_benchmark_results.md:973](../r7rs_benchmark_results.md#L973) |
| 2026-11-29/30 | `triangl`'s loss diagnosed (168) and fixed (169); the suite on three engines again, after 146-167 (V8 1.16-1.52x built ahead, JavaScriptCore 1.16-1.95x); the compiled stack budget measured on the engine as it loads (170); a changed string's range joined alone (`parsing` 3.4-3.8x); library procedures inlined, a ceiling (172, 1.035x) | tasks 168-172; R189-R191; `ac0b719`, `674285e`, `4082cdf`, `b5acf31`, `9bf7f08`, `031e20f`, [r7rs_benchmark_results.md:818](../r7rs_benchmark_results.md#L818) |
| 2026-12-01 | No commits | `git log` |
| 2026-12-02 | Lists built in loops (173); `map`'s reversal (175); **decision: `reverse` a JavaScript primitive** (176), the user deciding that *Scheme first* takes it in | tasks 173, 175, 176; `bfefd80`, `85e99d7`, `9ca719b` |

### 2026-12-03 to 2026-12-08: the optimizer plan

| date | event | reference |
|---|---|---|
| 2026-12-03 | **Turning point: the optimizer plan.** [new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md): phases P0-P7 of milestones, their estimated gains hypotheses, a ceiling or prototype before the larger ones, a keep bar (a targeted class 5% or programs 15%, nothing on V8 slower) | `19cae2e` |
| 2026-12-03 | Modern-Scheme rules; SRFIs 2, 26, 133 and 241 shipped | `6c00dcc` |
| 2026-12-03 | Phase 0: `run_fast.js` (P0.1); the modern and host-JavaScript programs (P0.2) | `230fe51`, `fc37a36` |
| 2026-12-03 | Phase 1: `'()` global cells (P1.1), the interop `WeakMap` (P1.2), `delay-force` in bounded space (P1.3), the control forms compiled under the tier (P1.4) | `09db0ad`, `d21e4ae`, `9a32226`, `45835f5` |
| 2026-12-04 | JavaScriptCore's `fft` and `simplex` (P1.5, task 171, R192); Phase 2, inline primitives, SRFI 151, the reader's bulk scanning, `case` as `switch` (P2.1-P2.4), its checkpoint finding `mbrotZ` 0.73x and fixing it; P3.1, interop at call sites | `6f2801f`, `e3d7444`, `fa04373`, `5a536ff`, `5313774`, `576f5f8`, `a44cba9` |
| 2026-12-05 | Tasks 177 and 178; P3.2-P3.4 (methods compiled, `dom-scene` 9.4x; `async-lambda`); Phase 4, *Fixing Letrec* (P4.1), multiple values (P4.2), `apply` (P4.3), `match` (P4.4), the expander (P4.5); `symbolic-rewriter` found to have measured an error raised and caught (R208); the modern programs join the suite | R193-R211; `32e68cc`, `03e4dd8`, `3950b8e`, `7be6418`, `6f2d391`, `a1d0a68`, `7b21f5a`, `e9bd1dc`, `fcb7c32`, `fd748ce` |
| 2026-12-05/06 | **The eighth stocktake** at `e6a1c7e`, the canonical and modern programs reported apart and together: strings 1.9x compiled (`parsing` 5.7-6.0x, `read1` 2.1x); a regression in calls and fixnums found and bisected to P1.1 (R212) | `037a3ff`, [r7rs_benchmark_results.md:493](../r7rs_benchmark_results.md#L493) |
| 2026-12-06 | P1.1's regression undone (179); Phase 5, library procedures and a unit's own written where called (P5.1, P5.2), a call's ending one test (P5.3) | tasks 179, R212-R215; `fab9853`, `b476025`, `290a80d`, `3815a7b` |
| 2026-12-06 | **Plain JavaScript as faithful translations** of 44 programs; the old kernels had flattered us (the translations 1.30-1.74x faster) | `4326e87`, `86a5785`, [r7rs_benchmark_results.md:388](../r7rs_benchmark_results.md#L388) |
| 2026-12-06 | **Closed at the gate: P6.1** (contification, its ceiling level; R216) **and P6.3** (tail-filling builders, trampoline registers, lighter closures; R220) | `c54ed5f`, `958b2be` |
| 2026-12-06 | **P6.2's design replaced at its gate**: an escape by `throw` 8x slower (R217); built as regions an escape returns to, `fibc` 9.84x, `ctak` 2.44x | R217-R219; `a0b3f9b`, `a4ed34c`, `0f4ab61` |
| 2026-12-06/07 | P6.4: procedures on raw doubles (`ray` 4.43x), complex loops as pairs of doubles (`mbrotZ` 5.72x), vector-writing loops reading first (`fft` 3.45x) | R221, R222; `7494659`, `ca5826a`, `d03856d` |
| 2026-12-07 | Task 185, `map` filling its tails under R7RS's guarantee: built, measured and not kept, the user keeping task 176's reversing `map` | R223, `206835d` |
| 2026-12-07 | **Decision: P7.1 set aside, P7.2 built**, the user asking for a faster interpreter (task 125's demand): interpreted 1.41-3.08x on ten programs | `d2f8d86`, [compiler_plan.md:858](../compiler_plan.md#L858) |
| 2026-12-07/08 | **The ninth stocktake** at `d2f8d86`: floats built ahead faster than Chez, Racket and Gambit's C (0.49-0.66); continuations 7.32x Chez from 23.2; interpreted 1.4-2.8x faster in every class | `28fc945`, [r7rs_benchmark_results.md:24](../r7rs_benchmark_results.md#L24) |
| 2026-12-08 | The dossier's bibliography: Fleming and Wallace 1986, Smith 1988 on summarizing benchmarks; the stocktake report follows each configuration of ours against Chez across all nine stocktakes | `224bf8b`, `4ba11f0` |
| 2026-12-08 | This dossier brought up to date from the optimizer plan, findings R169-R223, the completed log, `CHANGES.md`, the stocktakes and the code | [README.md](README.md) |

---

## The task numbers' order

Task numbers name tasks and never change, so they are not chronological: task 34 (tier on by default)
finished on 2026-09-27, after task 36; task 37 was closed on 2026-10-08 after 106 and 108; task 43 (2026-10-06)
came after 64-69 ([compiler_plan.md:11-17](../compiler_plan.md#L11)). The completed file lists tasks in the
order they finished ([compiler_plan_completed.md](../compiler_plan_completed.md)), which is the order used
above. From 2026-12-03 the optimizer plan's milestones are named by phase, P0.1 to P7.2, not numbered,
while what they found went on as numbered tasks (177-185); the completed file lists both in the order they
finished. The findings log's R-numbers, by contrast, are in the order the beliefs were falsified.
