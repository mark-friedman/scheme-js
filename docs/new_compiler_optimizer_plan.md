# Next-Generation Optimization Design & Implementation Plan for Scheme-JS

**Date:** 2026-12-03  
**Baseline:** Commit / Task #176 ([compiler_plan.md](compiler_plan.md), seventh stocktake [stock-2026-11-29.md](../benchmarks/results/stock-2026-11-29.md))  
**Scope:** Benchmarking infrastructure, compiler passes, core macros/libraries, runtime boundaries, JS interoperability, cold-start/bundle delivery, and idiomatic Scheme scaling.

---

## 1. Executive Summary, Architectural Invariants & Process Rules

Scheme-JS already outperforms other JavaScript- and WebAssembly-hosted Scheme implementations across the canonical R7RS suite as a whole. Yet two large sources of unrealized performance remain:

1. **Against native Scheme compilers on canonical benchmarks:** While part of the gap (~1.5x–2.5x on pure recursion and pair allocation) reflects V8's intrinsic frame and object-header floor, the **4x–37.5x gaps** on `compiler` (13.7x Chez), `deriv` (8.9x), `lattice` (7.7x), `peval` (6.9x), `ray` (5.3x Chez / 9.0x Gambit-C), `parsing` (22.9x), `read1` (16.7x), `cpstak` (9.9x), `ctak` (35.3x), and `fibc` (37.5x) are structural artifacts of compiling one procedure at a time directly from core AST to JavaScript without whole-unit simplification, contification, or effect analysis.
2. **On real-world Scheme-JS applications and idiomatic modern Scheme:** The 52 canonical R7RS kernels are 1980s single-file, synchronous, pure-R4RS/R5RS micro-programs. They never cross the JS interop boundary, never touch DOM callbacks or Promises, never use `define-class`, rarely use `guard` or `parameterize`, avoid `let-values` / `case-lambda` / `(scheme lazy)` / SRFI 125 hash tables / multi-library `define-library` modularity, and barely exercise macro expansion. Several of those paths currently suffer **5x–300x** cliffs that the canonical benchmark suite never sees.

### Living Document & Coordination with `compiler_plan.md`

- **Primary tracker for this optimizer arc:** This document (`docs/new_compiler_optimizer_plan.md`) is the living design specification and checklist for Phases 0–7. Check off items directly here (`- [ ]` $\rightarrow$ `- [x]`) with the commit/outcome date, and keep the designs in Sections 3–7 up to date whenever experiments falsify or refine them.
- **Historical & append-only logs stay synchronized:** [compiler_plan.md](compiler_plan.md) can link to this file for the optimizer roadmap while continuing to hold orthogonal items (`32`, `155`, `174`). Whenever a milestone completes, append a one-line summary row to [compiler_plan_completed.md](compiler_plan_completed.md), append the walkthrough to [CHANGES.md](../CHANGES.md), and record any falsified assumption in [compiler_findings.md](compiler_findings.md).

### Architectural Invariants (Non-Negotiable Rules)

Every milestone must preserve four project invariants ([rules.md](../.agent/rules/rules.md), [compiler_design.md](compiler_design.md), [compiler_plan.md](compiler_plan.md#L740-L770)):

> [!IMPORTANT]
> 1. **Scheme First:** All new compiler passes, AST/IR transformations, macro compilation, and higher-level library logic **must be written in idiomatic Scheme** (`src/compiler/*.scm`, `src/core/scheme/*.scm`, `src/extras/scheme/*.scm`). JavaScript under `src/` is permitted *only* for: the existing evaluator, value representations and whole-value host primitives (`String`, `Array`, `TypedArray`, `BigInt`, `Map`), [runtime.js](../src/compiler/runtime.js), `new Function` / save-and-resume plumbing, and host I/O or reflection. Every completed task must report `npm run audit:languages -- <base>` and cite the sanctioned category for any JS lines added.
> 2. **Transparent JS <-> Scheme Interoperability:** Plain JS callers must be able to invoke Scheme procedures as ordinary JS functions; JS reading a Scheme record or object field holding an integer must continue to see an unboxed JS `number` (not a box—decided 2026-11-28); exactness of integral `Flonum`s (`2.0`) and `js-opaque` identity must hold across boundaries.
> 3. **Full R7RS Semantics, Debuggability & CSP Fallback:** Multi-shot `call/cc`, `dynamic-wind`, `with-exception-handler`, `guard`, Chrome DevTools source maps + live closure deoptimization (`record-compiled-over!`), and graceful fallback to the interpreter under strict Content-Security-Policy (`new Function` forbidden) must remain 100% intact.
> 4. **V8-First JIT Harmony & Public Calling Convention:** Chrome/V8 is the primary engine target. Be careful that optimizations do not interfere with what V8's JIT wants to do (Ignition bytecode inlining budgets, monomorphic ICs, Hidden Classes, Maglev/TurboFan register allocation) unless the Scheme-level optimization is powerful enough to clearly outweigh any JIT loss; no change that regresses a workload class on V8 ships. Interfering with JavaScriptCore or SpiderMonkey is much less of a problem when the V8 improvement is significant (and JSC/SM improvements are taken whenever V8-neutral or V8-positive). The public `$raw` calling convention keeps callee-side `arguments.length` checking (decided 2026-11-28); unchecked entries (`$fn$u`) are added *beside* `$raw` exclusively for statically verified known calls.

### Pre-Implementation Spike Rule, Keep Bar & Verification Protocol

- **Estimated speedups are hypotheses, not pre-measured ceilings:** Gain figures stated below (e.g., `1.4x–2.5x`, `5x–20x`) are engineering hypotheses prior to implementation.
- **Spike/Ceiling Rule before polishing M or L milestones:** Before committing to full engineering polish (source maps, debugger fallback, edge cases) on any **M** or **L** milestone:
  - Where a construct-level ceiling can be hand-edited in generated JS in ~20 minutes (e.g., `P6.1` state switch on `parsing`, `P2.4` `case` ranges), run that unsound ceiling first.
  - Where the optimization is structural (`cp0` + *Fixing Letrec* + effect analysis), hand-editing JS cannot measure it; instead build a **minimal vertical-slice Scheme prototype** (e.g., ~150–250 lines on a scratch branch without twin/source-map polish) and time it using the fast harness (`P0.1`).
- **Keep Bar:** An optimization merges only if it passes correctness across all suites and either: (a) improves a targeted workload class by >= 5% or targeted benchmarks by >= 15%, (b) reduces bundle/compile latency materially, or (c) closes an R7RS/tier gap (`A3`, `A4`) without regressing any class on V8. Otherwise revert/record the negative result in [compiler_findings.md](compiler_findings.md).
- **Five verification gates (in A-B-B-A side-by-side directory copies, never in-place at differing path lengths):**
  1. `node --expose-gc run_tests_node.js` and headless Chrome browser suite (`http://localhost:8080/ui.html`).
  2. Construct-specific microbenchmarks in [run_codegen.js](../benchmarks/run_codegen.js) (`npm run benchmark:codegen`)—written *before* implementing the optimization, timed in both compiled and interpreted tiers.
  3. Three-tier whole-program suite (`benchmark:quick` / `benchmark:task` / `benchmark:phase`, see §3).
  4. Tier & real-program suite (`node benchmarks/run_tier.js --set all`)—test files, 22-library corpus, and page-shaped apps ([events.scm](../benchmarks/tier_programs/events.scm), [render.scm](../benchmarks/tier_programs/render.scm)).
  5. Compiler self-host (`npm run benchmark:self-host`) and language audit (`npm run audit:languages -- <base>`), after regenerating prebuilt library and compiler tables.

---

## 2. Diagnosis: The VM Floor, Why R153/R154 Looked Flat, and Benchmark Blind Spots

### 2.1 Separating V8's Intrinsic Floor from Compiler-Recoverable Gaps

From the seventh stocktake ([stock-2026-11-29.md](../benchmarks/results/stock-2026-11-29.md)), comparing `sjs-ahead` against Chez Scheme 10.4, Racket CS 8.6, Gambit-C, Guile Hoot, and hand-written `plain-js`:

| Category | Representative Benchmarks (`sjs-ahead` vs. Chez) | Root Cause |
|---|---|---|
| **Ahead of or at parity with Chez** | `sum` (`0.45x`), `sumfp` (`0.21x`), `mbrot` (`0.18x`), `fibfp` (`0.60x`), `string` (`0.16x`), `bignum` (`0.89x`) | Tight unboxed loops (`emit-loop-copy!`), `$proc$d`, V8's C++/SIMD string & GMP-class `BigInt` primitives |
| **V8's intrinsic native floor (~1.5x–2.5x)** | `ack` (`5.0x` Chez, but `1.02x` `plain-js`), `fib` (`2.9x` Chez, `1.2x` `plain-js`), `tak` (`2.7x` Chez, `1.1x` `plain-js`) | V8 JS stack frame setup, interrupt checks, and 24–32-byte JS object headers vs. Chez's bump-pointer 16-byte pairs and zero-prologue register calls |
| **Compiler-recoverable general/list/call gaps (4x–14x)** | `compiler` (`13.7x`), `deriv` (`8.9x`), `lattice` (`7.7x`), `scheme` (`7.3x`), `peval` (`6.9x`), `conform` (`6.9x`), `matrix` (`6.3x`), `sboyer` (`5.9x`), `destruc` (`5.7x`), `nboyer` (`4.8x`), `sjscompiler` (`4.1x`) | Per-procedure compilation wall; un-inlined `cxr` & small helpers; `[fn]` array boxing on local `letrec`/`define` procedures; 7-statement call-site bloat preventing V8 inlining; `'()` global-cell lookup bug |
| **Compiler-recoverable numeric/float gaps (2.7x–9x)** | `ray` (`5.3x` Chez, `9.0x` Gambit-C), `simplex` (`4.9x`), `mbrotZ` (`3.0x` Chez, `2.1x` Hoot), `fft` (`2.7x`) | Missing inline `/`, unary `-`, `min`/`max`, `sqrt`, transcendentals; single-procedure `$proc$d` limit; per-iteration `Complex` boxing; `Flonum` `0.0` de-optimizing JS `PACKED_DOUBLE_ELEMENTS` arrays |
| **Dispatch, I/O & string representation outliers (16x–23x)** | `parsing` (`22.9x` Chez, `28.6x` Gambit-C), `read1` (`16.7x` Chez) | 42 un-contified lexer state closures + 66-way `if (===)` chains + `Array<string>` mutable `SchemeString` (`parsing`); character-by-character unbuffered port reads (`read1`) |
| **Continuation & trampoline outliers (10x–38x)** | `ctak` (`35.3x`), `fibc` (`37.5x`), `cpstak` (`9.9x` Chez, `3.5x` Hoot) | Full stack-unwinding `call/cc` + twin execution for upward escapes (`ctak`, `fibc`); 2 heap allocations per trampoline bounce (`cpstak`) |

### 2.2 Why R153 & R154 Measured Isolated Emitter Switches, Not Whole-Unit + `cp0`

In [compiler_assessment_2026-10-18.md](compiler_assessment_2026-10-18.md) and findings `R153` and `R154` ([compiler_findings.md](compiler_findings.md#L4040-L4075)), testing closed-world call switches together gained `1.31x` (`1.16x` of which was primitive guards, later taken in Task 126), and stripping the full call protocol on `deriv` (including the `TailCall` loop) gave `1.25x` with V8 free to inline afterward. Raising V8's inlining threshold alone (`R154`) yielded `+1.5%` on `nboyer` and `-12%` on `earley`.

Why those ceilings understated what whole-unit `cp0` + *Fixing Letrec* + effect-stripped calls actually unlock:

1. **Cross-library opacity stayed intact in R153:** In `deriv`, calls to `(cadr a)`, `(caddr a)` (~2.5 ns/call overhead measured directly), and `(map (lambda (x) (deriv x)) (cdr a))` remained opaque calls into separate `make(R, E, K)` library closures (`cxr.scm`, `list.scm`). Look at what the separately measured pieces on `deriv` alone already show: `1.25x` (call strip) x `1.18x` (`map` + `lambda` fusion, Task 172) x `1.10x` (zero-capture closure singleton hoisting) x `1.05x` (inline `list`) x `cxr` inlining—compounding to ~`1.75x–2.0x` once combined inside a single simplifying pass!
2. **R153 only bypassed global lookup—missing `nboyer`, `sboyer`, `earley`, and `compiler`:** As [compiler_assessment_2026-10-18.md](compiler_assessment_2026-10-18.md#L63-L68) noted, `R153` skipped local procedures. Because `nboyer`, `sboyer`, and `earley` define their entire hot functions inside `(let () (define ...) ...)`, 100% of their calls stayed boxed in `[fn]` heap arrays. Meanwhile `compiler.scm` (13.7x Chez, packed with 1-line ADT accessors and constants that Chez's `cp0` collapses) wasn't even among R153's 15 benchmarks.
3. **Bytecode bloat & TurboFan cliffs:** Every non-tail call site in [emit.scm](../src/compiler/emit.scm#L2215-L2243) still emits 7 statements (~55–70 bytes of Ignition bytecode) including a `while ($r instanceof $TailCall)` loop and `if ($r === $UNWIND) { R.reify(..., new $S0(...)); return $UNWIND; }`. Forcing V8 to inline unsimplified procedures (`R154`) inlined all of those `$TailCall` loops and frame allocators together, thrashing TurboFan's register allocator.
4. **Recursive callers *do* benefit from `can-unwind?`:** Even though recursive functions (`deriv`, `rewrite`) themselves can unwind if they overflow `$stack.room`, most of the *callees* inside them (`cadr`, `assq`, `memq`, `length`, AST predicates/accessors) have bounded call depth (`!can-unwind?` and `!can-return-tailcall?`), stripping `$TailCall` loops, `$UNWIND` branches, and liveness spills from the vast majority of call sites *inside* recursive code.

### 2.3 What Existing Benchmarks Miss Altogether

1. **Host/Runtime Interop Cliffs:** `obj.prop`, `obj.method(...)`, and `#{...}` compile to generic primitive calls into [interop.js](../src/extras/primitives/interop.js), collapsing all property/method accesses in an application onto **one megamorphic V8 lookup site** and deep-cloning JS arrays via `schemeToJsDeep`. DOM/Promise callbacks allocate two temporary JS arrays on every event (`fitToParameters` + rest args). `define-class` routes construction and `this` through dynamic wrappers and `WeakMap` checks.
2. **Live-Tier (`sjs-tier`) Declines:** While `--build` compiles `guard`, `with-exception-handler`, `parameterize`, `dynamic-wind`, and `raise`, the default runtime tier ([tier.scm](../src/compiler/tier.scm), [driver.scm](../src/compiler/driver.scm#L104-L140)) **still declines every procedure naming them**, silently dropping real-world error-handled or parameterized procedures into the tree-walking interpreter (**80x–300x slower**).
3. **Idiomatic Modern Scheme Constructs:** Internal `define`s (boxed and un-contified), `letrec*` (still expanded via `set!`), `let-values` / `define-values` (7 heap allocations per bind), `case-lambda` (variadic list dispatch), `(scheme lazy)` `delay-force` (retaining `O(N)` heap frames/pairs rather than `O(1)` space), cross-library `define-library` calls, `quasiquote` constant tails, and `O(N^2)` `syntactic-env` chains on macro-generated code.

### Target Compilation Pipeline Overview

```mermaid
flowchart TD
    A["1. Reader & Buffered Ports (reader.scm, string_port.js)"] --> B["2. Hygiene Expander (Contour-Rib/Hash syntactic-env, Quasiquote Sharing)"]
    B --> C["3. Core Form Normalization (Fixing Letrec, Multi-Entry case-lambda, Inline call-with-values)"]
    C --> D["4. Whole-Unit & Cross-Library cp0 (Constant/Copy Prop, cxr/Small Inlining, Combinator Fusion)"]
    D --> E["5. Control & Escape Passes (Dominator Contification, Flush-Safe Escape call/cc, Lazy-Clone TRMC)"]
    E --> F["6. Interprocedural Effect & Type Specialization (TailCall/Unwind Bits, Raw-Double Workers, Complex Split)"]
    F --> G["7. JS Emission (Unchecked Known Calls, Site-Local Interop ICs, Switch/Range case, Late Twins)"]
```

---

## 3. Benchmarking Architecture: Closing Blind Spots & Making Runs 10–20x Faster (Phase 0)

### 3.1 Why Current Benchmarking Takes 15–25 Minutes per Task

Inspecting [run_r7rs.js](../benchmarks/run_r7rs.js) and [compare_r7rs.js](../benchmarks/compare_r7rs.js) exposes four concrete bottlenecks:
1. **`--tier both` runs the pure interpreter on every compiler task:** When neither the interpreter, reader, nor expander changed, re-running all 52 programs interpreted (`nboyer` and `sboyer` alone take ~82s) wastes minutes every iteration.
2. **350–500 serial cold `execFileSync` spawns per suite run:** `calibrate()` spawns 3–5 fresh Node processes sequentially on a **single CPU core** for each benchmark just to binary-search repetition counts (`~75s+` of Node boot and parsing 11 MB of prebuilt tables before timing even starts).
3. **Zero-Diff Re-Timing:** On a targeted compiler change (e.g., `case` or `sqrt`), 70%–90% of benchmarks emit **byte-for-byte identical JavaScript**. Re-timing identical AOT builds only measures machine noise.
4. **Stocktake precision used for every inner-loop check:** Measuring every benchmark for 5 rounds x 1.0s during development is unnecessary to catch regressions or verify a task change.

### 3.2 Five Fast-Harness Mechanisms (`P0.1`)

1. **Zero-Diff Codegen Hashing (`SHA-256`):** Compile all benchmark builds for A and B in one warm Node process (`< 1.5s`), hash `(emitted JS + reachable prebuilt library JS + runtime.js)`, and automatically skip any program whose hash is unchanged between A and B during `quick` / `task` runs.
2. **Cached Fixed Repetition Counts (`benchmarks/cache/counts.json`):** Store calibrated counts per hardware profile so `quick`/`task` runs launch **one timed invocation per variant** (with 1 discarded warm-up iteration inside the process) at identical counts for A and B—eliminating 3–4 cold calibration spawns per benchmark and guaranteeing apples-to-apples V8 tiering (see `R155`). Auto-recalibrate only if measured time falls below `50 ms`.
3. **Multi-Core Paired Worker Pool (`floor(perfCores / 2)` workers):** Run independent benchmarks concurrently across half the machine's performance cores (leaving headroom against thermal/scheduler noise), while always running **A and B back-to-back on the exact same worker** (A-B-B-A interleaved) so core/frequency drift cancels.
4. **Automatic Tier Scoping:** Default `--tier compiled` whenever `git diff` touches only compiler/library files; require `--tier both` automatically when interpreter, reader, or expander files change.
5. **Three-Tier Measurement Funnel + Adaptive Early Stopping:**
   - **`npm run benchmark:quick` (~8–12s, inner dev loop):** Affected `run_codegen.js` group + non-zero-diff programs + 8 class sentinels (`fib`, `sum`, `fibfp`, `deriv`, `array1`, `parsing`, `ctak`, `modular-adt`) at `--target 0.2s`, 2 rounds.
   - **`npm run benchmark:task` (~30–60s, task sign-off):** All non-zero-diff programs across canonical + `modern-scheme` + `host-js` + `run_tier.js --set page,tests`, using **adaptive early stopping** (stop after 2 A-B-B-A rounds if `spread < 1.03` and delta is clearly decisive `> 4%` or clearly neutral `< 1.5%`; extend to 5 rounds only on noisy/borderline cells).
   - **`npm run benchmark:phase` (~2–3m parallelized, phase checkpoints):** Full un-skipped suite (all 52 canonical + new suites + `run_tier.js --set all` + `benchmark:self-host`).

### 3.3 New Classified Whole-Program Benchmark Suites (`P0.2`)

Following the manifest rule in [manifest.js](../benchmarks/r7rs/manifest.js) (*never blend workload classes into one number*), add two new workload classes alongside the 8 canonical classes:

1. **`modern-scheme`** — *Portable R7RS/SRFI benchmarks (runnable unmodified on Chez, Racket, and Gambit for cross-implementation validity):*
   - **`modular-adt`:** Multi-library `(define-library ...)` geometry/AST package exporting records, `case-lambda` constructors with optional arguments, and small ADT predicates/accessors across 4 libraries.
   - **`values-pipeline`:** Numeric/state pipeline written with `let-values`, `define-values`, internal `(define (loop ...) ...)`, and `letrec*`.
   - **`lazy-streams`:** Iterative `(scheme lazy)` `delay-force` stream sieve and filter over 100,000 elements (measures both speed and `O(1)` memory retention).
   - **`hash-text`:** SRFI 125 (`eq?`, `string=?`, `equal?`) symbol/AST table lookups + SRFI 152 string splitting/searching + N-ary `string-append` HTML/JSON generation.
   - **`symbolic-rewriter`:** AST simplifier using `quasiquote`, literal `equal?`/`member`, pattern matching, `guard`/`parameterize` around parse/error recovery, and a macro-generated 80-clause state/tag dispatcher.
2. **`host-js`** — *Scheme-JS host interop benchmarks (compared directly against equivalent idiomatic `plain-js` programs):*
   - **`dom-scene`:** Virtual/mock DOM + Canvas 2D scene updater exercising `.prop` (`js-ref`), `(set! obj.prop v)` (`js-set!`), `obj.method(...)` (`js-invoke`), `#{...}` (`js-obj`), `define-class` node hierarchy, and typed/plain JS array passing.
   - **`event-loop`:** High-frequency 0–3 argument JS -> Scheme callbacks (`dispatchEvent`, `Array.prototype.map`), `async-lambda` Promise resolution chains, and `guard`/`parameterize` inside `sjs-tier`-compiled handlers.

---

## 4. Detailed Technical Designs by Subsystem (Subsystems A–G)

### Subsystem A: Immediate Runtime, Bug & Live-Tier Cliffs (Phase 1)

#### A1. Fix the `'()` (`null`) Global-Cell Trap & Eager Cell Resolution in Closed Units
- **Files:** [runtime.js](../src/compiler/runtime.js#L592-L602), [emit.scm](../src/compiler/emit.scm#L1023-L1026), [emit.scm](../src/compiler/emit.scm#L4965-L4991).
- **Problem (Confirmed & Timed):** Global reads emit `(C0.v ?? G0())`. Because Scheme's `'()` is JavaScript `null`, every read of a global holding `'()` (`unify-subst` in `nboyer`, `*world*` in `ray`, `*opnd-table*` in `compiler`) fails `??` and calls `G0()` -> `R.globalCell(E, name)` -> `env.findEnv(name)`. Micro-measurement confirmed `1.15s` reading an `'()` global vs `0.57s` reading `#f` (**~6 ns penalty per read**).
- **Design:**
  1. Export `export const UNRESOLVED_VALUE = Symbol('unresolved');` in [runtime.js](../src/compiler/runtime.js), with `UNRESOLVED = { v: UNRESOLVED_VALUE }`.
  2. For lazy cells (REPL / open units), emit `(C0.v === $U ? G0() : C0.v)` where `const $U = R.UNRESOLVED_VALUE;`.
  3. For **closed units** (prebuilt libraries, AOT `--build` units after top-level binding registration, and `library-globals` already bound in `E`), emit `const C0 = R.globalCell(E, "name");` **once in `make(R, E, K)`**, reducing every global read to `C0.v` and removing `G0` slots from the unit's `Context` (staying within ARM64's <= 29-slot single-instruction context reach, `R188`).

#### A2. Guard `storedToScheme` `WeakMap` Lookups Without Boxing Record Integers
- **Files:** [js_interop.js](../src/core/interpreter/js_interop.js#L315-L340), [emit.scm](../src/compiler/emit.scm#L1980-L1981).
- **Problem & Constraint:** Inline record field reads emit `R.storedToScheme(rec, key, val)` to recover integral `Flonum`s (`2.0`) via the `schemeFlonums` `WeakMap`. Boxing `Flonum`s inside records was rejected on 2026-11-28 ([compiler_plan.md](compiler_plan.md#L755-L759)) so JS reading Scheme records continues to see unboxed numbers—leaving integer record reads at `8.1 ns` vs `3.8 ns` for symbols.
- **Design:** Track `let anyFlonumStored = false;` in [js_interop.js](../src/core/interpreter/js_interop.js), set to `true` only when `noteSchemeStore` actually inserts an integral `Flonum` into `schemeFlonums`. In `storedToScheme`, fast-path `if (typeof val === 'number') { if (!Number.isInteger(val)) return val; if (!anyFlonumStored) return Object.is(val, -0) ? new Flonum(-0) : val; ... }`, skipping `WeakMap.get` completely unless an integral `Flonum` has been stored onto an object.

#### A3. Space-Safe `delay-force` & Single-Record Promises in `(scheme lazy)`
- **Files:** [lazy.sld](../src/core/scheme/lazy.sld#L16-L30), [lazy.scm](../src/core/scheme/lazy.scm#L14-L49).
- **Problem (Space Safety + Allocation):** Currently `(delay-force expr)` expands to `(cons (cons 'promise-tag #f) (lambda () (force expr)))`, and `force` invokes `((cdr promise))` in **non-tail position**. Note that Convention B's stack-budget flush absorbs deep recursion onto the heap rather than throwing JS `RangeError`, so deep `delay-force` chains flush frames and retain **`O(N)` `SavedFrame`s and intermediate `Cons` promises in heap memory**, violating R7RS §4.2.5 / SRFI 45 iterative `O(1)` space safety. Each `delay` also allocates two pairs plus a closure.
- **Design (100% Scheme in `lazy.scm` / `lazy.sld`):**
  - Use the R7RS §7.3 / SRFI 45 single `<promise>` record holding a mutable box pointing to `(done? . thunk-or-val)`:
    - `(delay-force expr)` -> `(make-promise-lazy (lambda () expr))` (thunk returns a *promise*, without wrapping it in `force`).
    - `(delay expr)` -> `(delay-force (make-promise-eager expr))`.
    - `force` calls `((promise-value p))` in tail logic, updates/relinks `p`'s box to share `p*`'s box when not yet done, and tail-calls `(force p)` in `O(1)` stack and `O(1)` heap space.

#### A4. Unblock `guard`, `with-exception-handler`, `parameterize`, `dynamic-wind`, and `raise` in `sjs-tier`
- **Files:** [winds.scm](../src/core/scheme/winds.scm), [handlers.scm](../src/core/scheme/handlers.scm), [winders.js](../src/core/interpreter/winders.js), [driver.scm](../src/compiler/driver.scm#L104-L140), [tier.scm](../src/compiler/tier.scm).
- **Problem:** While `--build` (`sjs-ahead`) compiles `dynamic-wind`, `parameterize`, `with-exception-handler`, `guard`, and `raise` via `(scheme-js winds)` and `(scheme-js handlers)`, `sjs-tier` still lists `control-globals` as declined—forcing any user procedure containing `guard` or `parameterize` into the interpreter (80x–300x slower).
- **Design:** Unify the JS evaluator's wind/exception-handler stacks (`winders.js`/`frames.js`) with `(scheme-js winds)`/`(scheme-js handlers)` via shared context state cells so `sjs-tier` compiles them without capture declines, verifying frequency on both existing corpus code and new `symbolic-rewriter` / `event-loop` benchmarks.

---

### Subsystem B: Complete Primitive Inlining, Numeric Tower & Port/Text Fast Paths (Phase 2)

#### B1. Missing Core Numeric, Pair/List, Bytevector & N-ary String Inlines
- **Files:** [inline.scm](../src/compiler/inline.scm), [numbers.scm](../src/core/scheme/numbers.scm#L42-L78), [runtime.js](../src/compiler/runtime.js).
- **Additions to `inline.scm`:**
  1. **Division `/` and Unary `-`:**
     - Unary `(- x)`: `(typeof x === 'number' ? (x === 0 ? 0 : -x) : x instanceof R.Flonum ? new R.Flonum(-x.value) : R.neg(x))` (preserving exact `+0` vs inexact `Flonum(-0)`).
     - Binary `(/ a b)` and unary `(/ b)`: Inline IEEE division + `R.inexactReal(...)` when either operand is inexact; `R.divExact(a, b)` when both are exact integers.
  2. **`min` and `max` (2+ arguments):** Replace two-rest-list `apply m-max` recursion in [numbers.scm](../src/core/scheme/numbers.scm#L42-L78) with inline `number`/`Flonum` comparisons preserving R7RS exactness contagion via `R.inexactReal`.
  3. **`(scheme inexact)` & Rounding/Predicates:** Inline `sqrt` (`x >= 0` real fast path via `R.inexactReal(Math.sqrt(v))`), `sin`, `cos`, `tan`, `atan`, `exp`, `log`, `abs`, `floor`, `ceiling`, `truncate`, `round` (half-to-even), `inexact`, `exact`, `number?`, `real?`, `inexact?`, `exact?`, `eof-object?`.
  4. **Fixed-arity `(list e1 ... ek)` (`k <= 8`) & Pair/Bytevector ops:** Expand `(list e1 e2 e3)` directly to nested `new R.Cons(e1, new R.Cons(e2, new R.Cons(e3, null)))` (measured **1.05x** on `deriv`!). Inline `set-car!`, `set-cdr!`, `bytevector?` (`x instanceof Uint8Array`), `bytevector-length`, `bytevector-u8-ref`, and `bytevector-u8-set!`.
  5. **N-ary `string-append` (3+ arguments):** Extend binary `string-append` inlining to arbitrary fixed N-ary calls via chained JS `+`, letting V8 build `O(1)` `ConsString` ropes (`render.scm`, `hash-text`).

#### B2. SRFI 151 Bitwise Inlining, Direct `%bit-set?`, & Tower Binary Slow-Path Helpers
- **Files:** [inline.scm](../src/compiler/inline.scm), [bitwise.js](../src/extras/primitives/bitwise.js), [bitwise.scm](../src/extras/scheme/bitwise.scm#L83-L220), [rational.js](../src/core/primitives/rational.js#L98-L135).
- **Design:**
  1. **Inline 32-bit SMI fast paths for SRFI 151:** Emit `(a | 0) === a && (b | 0) === b ? (a & b) : R.bitAnd2(a, b)` for 2-arg `bitwise-and`, `bitwise-ior`, `bitwise-xor`, unary `bitwise-not`, and bounded `arithmetic-shift`.
  2. **Dedicated `%bit-set?` primitive:** Replace `(odd? (%arithmetic-shift i (- index)))` in [bitwise.scm](../src/extras/scheme/bitwise.scm#L202-L205) so testing bit `index` of a `BigInt` never allocates a shifted `O(n)` `BigInt` copy.
  3. **Fixed 2-arg tower slow-path helpers (`R.add2`, `R.sub2`, `R.mul2`, `R.eq2`, `R.lt2`, `R.le2`, `R.gt2`, `R.ge2`):** Eliminate rest-array allocations when binary arithmetic/comparison misses the inline `number` fast path (`BigInt`, `Rational`, `Flonum`, `Complex`).
  4. **Unboxed safe-integer `Rational` fast path:** Store `numerator`/`denominator` in [rational.js](../src/core/primitives/rational.js#L98-L135) as safe JS `number`s when `< 2^53` with fast integer Euclidean GCD and `Rational.raw(...)` when factors are pre-cancelled, promoting to `BigInt` only past `2^53`.

#### B3. Buffered Port Scanning, `Uint16Array` `SchemeString`, `makeChar` Factory, SRFI 152, & Rapid `case` Dispatch
- **Files:** [string_port.js](../src/core/primitives/io/string_port.js), [file_port.js](../src/core/primitives/io/file_port.js), [reader.scm](../src/core/scheme/reader.scm#L134-L209), [string_class.js](../src/core/primitives/string_class.js), [char_class.js](../src/core/primitives/char_class.js), [string_lib.scm](../src/extras/scheme/string_lib.scm), [emit.scm](../src/compiler/emit.scm).
- **Design:**
  1. **Port Buffer Window for `reader.scm` (`read1`):** Expose `%port-buffer-string`, `%port-buffer-pos`, `%port-buffer-advance!` on `StringInputPort` and `FileInputPort` (returning `#f` on unbuffered/custom ports) so `reader.scm` uses its bulk `%string-skip-any`/`%string-find-any` scanners instead of per-character `read-char` + `open-output-string` loops.
  2. **`Uint16Array` Mutable BMP `SchemeString` + `makeChar` Factory (`parsing`):** Back mutated BMP strings in [string_class.js](../src/core/primitives/string_class.js#L49-L140) with a `Uint16Array` (falling back to `Int32Array` only for astral code points `> 0xFFFF`), inline `string-length`/`string-ref`/`string-set!`, and export `makeChar(cp)` in [char_class.js](../src/core/primitives/char_class.js#L26-L40) to eliminate returning `ASCII_CHARS[cp]` from `new Char(cp)`.
  3. **SRFI 152 Host String Fast Paths:** Delegate unshared full-string `string-contains`, `string-prefix?`, `string-suffix?`, `string-split`, and `string-join` in [string_lib.scm](../src/extras/scheme/string_lib.scm) to `String.prototype` primitives.
  4. **Compile `case` to JS `switch` and Contiguous Ranges (Clinger 2006):** Lower character `case` chains (`parsing.scm`'s 66-char lexer) to `const $cp = key instanceof R.Char ? key.codePoint : -1;`, collapsing contiguous character runs (`#\a..#\z`) into range tests and discrete clauses into JS `switch ($cp)`; emit JS `switch (key)` for symbol/exact-integer `case` with >= 4 datums.

---

### Subsystem C: First-Class JS Interop, Callbacks, `define-class`, Async & SRFI 125 (Phase 3)

#### C1. Site-Local Inline `js-ref` (`.prop`), `js-set!`, `js-invoke`, `js-obj` (`#{...}`), `js-new` & Copy-on-Write `schemeToJsDeep`
- **Files:** [interop.js](../src/extras/primitives/interop.js), [js_interop.js](../src/core/interpreter/js_interop.js#L118-L161), [inline.scm](../src/compiler/inline.scm), [emit.scm](../src/compiler/emit.scm).
- **Design:**
  1. Inline `(js-ref obj "prop")` (valid JS identifier) to `R.storedToScheme($obj, "prop", $obj.prop)` and `(js-set! obj "prop" val)` to `$obj.prop = R.storable($val)` + `R.noteStore`—giving each call site its own **monomorphic V8 inline cache**. Inline `js-null?`, `js-undefined?`, `js-typeof`.
  2. Inline literal-method `(js-invoke obj "method" args...)` to direct `$obj.method($a0, ...)` (checking `!R.takesScheme($fn)` before avoiding `...args` and `.apply`), and compile `(js-obj 'k1 v1 'k2 v2)` with literal keys to JS object literals `{ k1: R.storable($v1), k2: R.storable($v2) }`.
  3. Make `schemeToJsDeep` copy-on-write on JS `Array`s (scan first; clone only from the first element modified) and short-circuit scalar JS primitives.

#### C2. Zero-Allocation Fixed-Arity JS -> Scheme Callback Wrappers
- **Files:** [values.js](../src/core/interpreter/values.js#L120-L245), [runtime.js](../src/compiler/runtime.js).
- **Design:** Per `fitToParameters` in [values.js](../src/core/interpreter/values.js#L120-L140), JS callers intentionally receive JS argument-fitting semantics (extra arguments like `(index, array)` in `Array.prototype.map` are dropped; omitted args are `undefined`). For compiled procedures with `!hasRest` and `arity` in `0..3`, emit a fixed-parameter JS wrapper (`() => ...`, `(a0) => ...`, `(a0, a1) => ...`, `(a0, a1, a2) => ...`) instead of `(...jsArgs) => ...`, implementing `fitToParameters` via JS's own parameter binding with zero array allocations.

#### C3. Direct `$self` ES6 `define-class` Methods & Syntactic Closed-World Records
- **Files:** [class.js](../src/core/primitives/class.js), [macros.scm](../src/core/scheme/macros.scm#L226-L381), [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm).
- **Design:**
  1. Syntactically recognize `(define-record-type ...)` in whole-unit compilation so AOT (`--build`) and local scopes (`gcbench`, `R158`) generate direct `new $Rec(...)` and `$r instanceof $Rec` code without inspecting live runtime globals.
  2. Give compiled `define-class` methods a direct `$self` first parameter so ES6 class prototype methods pass `this` in a parameter register rather than via `R.thisAt`/`R.thisOf`.

#### C4. Compiler-Lowered `async-lambda` (General `await` + Native JS `async` Fast Path)
- **Files:** [promise.scm](../src/extras/scheme/promise.scm), [promise.js](../src/extras/primitives/promise.js), [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm).
- **Design:** Upgrade `async-lambda` from its limited `syntax-rules` top-level `let` transformer (which currently also has a rule-ordering bug in `async-body` where catch-all `((async-body expr) ...)` shadows `(let ((var (await ...))) ...)`) to a general Scheme ANF normalizer supporting `await` inside conditionals, loops, and nested expressions (eliminating extra `Promise.resolve` microtask ticks on synchronous expressions), and emit native JS `async function` / `await` when no `call/cc` escapes across an `await` boundary.
- **Outcome (`P3.4`):** the normalizer is built, as a procedural macro in `promise.scm` rather than in `ir.scm`, since it needs nothing of the compiler and the interpreter runs the same expansion. Native `async` is not: a call's fixed cost is the `guard` that makes a raise a rejection, which an `async` function would need too (R202).

#### C5. SRFI 125 Hash-Table Monomorphic Fast Paths
- **Files:** [hash_table.scm](../src/extras/scheme/hash_table.scm), [hash_table.js](../src/extras/primitives/hash_table.js).
- **Design:** Remove rest-list `. optional` overhead on hot `hash-table-ref/default` and `hash-table-set!` paths, specialize direct `Map` reads/writes for `eq`/`symbol`/`string` stores, and fast-path atomic keys (symbols, numbers, strings, booleans, chars) in `equal?` tables before falling back to FNV-1a + `Cons` buckets on compound keys.

---

### Subsystem D: Idiomatic Scheme Forms, Symbolic Computing & Macro Scaling (Phase 4)

#### D1. Unified *"Fixing Letrec"* Across `letrec`, `letrec*`, and Internal `define`s
- **Files:** [macros.scm](../src/core/scheme/macros.scm#L95-L110), [expander.scm](../src/core/scheme/expander.scm#L836-L995), [ir.scm](../src/compiler/ir.scm#L869-L921), [lift.scm](../src/compiler/lift.scm#L250-L332).
- **Reference:** Waddell, Sarkar & Dybvig, *"Fixing Letrec"*, JFP 2005.
- **Problem:** `letrec*` still expands via `syntax-rules` into `(set! var init)`, boxing every binding and killing `ir-callable?` and contification. Internal `define`s ([lift.scm](../src/compiler/lift.scm#L310-L316)) box every defined variable mentioned by any nested lambda (even self-recursive `(define (loop i) ...)` and constant bindings) and never contify internal `define` loops—hurting both idiomatic code and `(let () (define ...) ...)` wrappers (`nboyer`, `sboyer`, `earley`).
- **Design (100% Scheme):** Make `letrec*` a core form, normalize internal `define` blocks to `letrec*`, and run dependency-SCC partitioning: unassigned sequential bindings become `let`s; unassigned tail-only `lambda`s feed `inline-loop?` / `contify`; escaping unassigned `lambda`s in top-level thunks (`nboyer`, `sboyer`) hoist cleanly without `[0]` array boxes.

#### D2. Zero-Allocation Multiple Return Values (`let-values`, `define-values`, `call-with-values`)
- **Files:** [control.scm](../src/core/scheme/control.scm#L79-L169), [ir.scm](../src/compiler/ir.scm#L1012-L1039), [emit.scm](../src/compiler/emit.scm), [runtime.js](../src/compiler/runtime.js).
- **Reference:** Ashley & Dybvig, LFP 1994.
- **Design:** Beta-reduce `(call-with-values (lambda () prod) (lambda (v1 ... vk) body))` inline in `ir.scm` without allocating closures or tainting `state-calls-unknown!`; fuse `(values e1 ... ek)` and multi-value primitives (`floor/`, `truncate/`, `exact-integer-sqrt`) directly into JS locals; pass 0 or 2..8 dynamic return values via `R.MV` + preallocated registers `R.mv0..R.mv7` in `runtime.js` (materializing `Values` only on frame save). Keep what task 178 added: an operand that is not a `lambda` written in place is checked before the producer is called, with the primitive's message (`procedure-check` in `ir.scm`, `emit-argument-check!` in `emit.scm`; `tests/tiers/call_with_values_check_tests.scm`).

#### D3. First-Class Multi-Entry `case-lambda` & Fast Inline `$apply`
- **Files:** [case_lambda.scm](../src/core/scheme/case_lambda.scm), [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm), [runtime.js](../src/compiler/runtime.js).
- **Design:** Compile `case-lambda` as a core IR form emitting arity-specific entry functions (`$fn$1`, `$fn$2`, `$fn$3`) alongside the `switch (arguments.length)` dispatcher so known-arity calls (including inter-clause delegation) skip rest-list parsing; add `R.applyFast` unrolling proper lists of length 0–4 without `toArray`.

#### D4. Symbolic Scheme: `quasiquote` Constant Sharing, Partial-Evaluated `equal?`, & Decision-Tree `match`
- **Files:** [expander.scm](../src/core/scheme/expander.scm#L1109-L1200), [inline.scm](../src/compiler/inline.scm), [241.sld](../src/extras/scheme/241.sld), [match.scm](../src/extras/scheme/match.scm).
- **Design:** Share unquote-free `quasiquote` subtrees and list tails via `(list 'lit ...)` constants (R7RS §4.2.8); partial-evaluate `(equal? x 'datum)` (<= 12 acyclic nodes) and `(member x '(...))` / `(memv x '(...))` (<= 8 items) inline; optimize `(srfi 241)` (`match`, already shipped in pure Scheme alongside `(srfi 2)`, `(srfi 26)`, and `(srfi 133)`) by compiling patterns to **Maranget (2008) decision trees**.

#### D5. Macro-Scale Expander & Liveness Scaling
- **Files:** [expander.scm](../src/core/scheme/expander.scm#L99-L179), [syntax_rules.scm](../src/core/scheme/syntax_rules.scm#L71-L96), [liveness.scm](../src/compiler/liveness.scm).
- **Design:** Replace `env-extend-all`'s `N`-deep chain of 1-binding `syntactic-env` records with one rib per lexical contour (switching to `%make-hash-store 'eq` keyed by symbol name above 12 bindings); pre-compile `syntax-rules` patterns/templates at macro definition time; represent liveness bitsets above 53 locals as a compact Scheme vector of 30-bit fixnums so compiling large macro-generated procedures avoids `BigInt` churn.

---

### Subsystem E: Whole-Unit Simplification, `cp0` & Effect-Guided Call Specialization (Phase 5)

> [!TIP]
> **Incremental Slicing Strategy:** Rather than building all three Phase 5 pieces dark before measuring, Phase 5 is sliced into three independently verifiable stages (`E1` -> `E2` -> `E3`), each measured on its own *and* together as they compound:

#### E1. Intra-Unit `cp0` Online Simplifier + `cxr` / Small Inlining + Zero-Capture Closure Singletons + Combinator Fusion
- **Files:** New `src/compiler/cp0.scm` (plus `cxr.scm`, `list.scm`, `emit.scm`, `driver.scm`; subsumes Tasks 121 & 172).
- **References:** Waddell & Dybvig, *"Fast and Effective Procedure Inlining"*, ICFP 1997.
- **Design (Measurable Standalone First):**
  1. Fold immutable unit/library constants, copies, and boolean/type conditions (`(if (pair? x) ...)`).
  2. Inline small helpers within a strict size budget (<= 15 IR nodes—eliminating all 28 `cxr` library calls and 1-line AST accessors).
  3. **Hoist zero-free-variable closures (`CompiledLambda` with 0 captures) to once-per-unit singletons** (measured `1.10x` on `deriv`), eliminating repeated `lambda` allocation inside loops and `map` calls.
  4. Specialize `map`, `for-each`, `string-for-each`, `vector-for-each`, and SRFI 1 `fold`/`filter`/`any`/`every` when passed a literal `(lambda ...)` (expanding inline and beta-reducing the body—Task 172 ceiling).

#### E2. Whole-Unit Compilation, Cross-Library Export Summaries & Batched `sjs-tier` `new Function`
- **Files:** [ahead.scm](../scripts/lib/ahead.scm), [driver.scm](../src/compiler/driver.scm), [emit.scm](../src/compiler/emit.scm), [tier.scm](../src/compiler/tier.scm), [library_system.scm](../src/core/scheme/library_system.scm), [prebuilt.js](../src/compiler/prebuilt.js) (subsumes Task 122).
- **Design:** Compile closed R7RS libraries, `--build` programs, and finished `sjs-tier` file/library batches as one shared JS `(R, E, K)` unit sharing one constant pool, global-cell header, and direct intra-unit visibility (`$f$raw`, `$f$u`, `$f$d`) while keeping per-procedure DevTools source maps and `record-compiled-over!` fallback. Attach compact cross-library metadata (<= 15-node inlineable IR, exported record descriptors, arities, and effect bits, exploiting R7RS §5.6.1 import immutability and guarded by `--debug-system`).

#### E3. Two-Bit Interprocedural Effect Analysis & Unchecked Known-Call Entries (`$fn$u`)
- **Files:** New `src/compiler/effects.scm` + [emit.scm](../src/compiler/emit.scm#L2215-L2243) (subsumes Tasks 119 & 120).
- **Design:** Compute least fixed points over unit + cross-library call graphs:
  1. **`can-return-tailcall?(f)`**: `false` when no tail path of `f` can return a `TailCall` bounce (stack overflow returns `$UNWIND`, not `TailCall`) $\rightarrow$ **omit `while ($r instanceof $TailCall)` at call sites**.
  2. **`can-unwind?(f)`**: `false` when `f` has no `capture`, no unknown calls, and bounded call depth (leaf/loop procedures such as `assq`, `memq`, `length`, `mag`, `minroot`) $\rightarrow$ **omit `if ($r === $UNWIND) { R.reify(...); return $UNWIND; }`** at call sites (even inside recursive callers like `deriv` and `rewrite`!), omit dead `$S` frame classes, and skip resumable twins when no caller site can unwind.
  3. **Unchecked entry `$fn$u(p0, p1, ..., $d)`** beside `$fn$raw`: bypasses `arguments.length`, `typeof !== 'function'`, `$RAW` lookup, and `$stack.room` writes on statically verified intra-unit calls, shrinking remaining non-tail leaf calls from ~65 bytes of Ignition bytecode to **`const $t1 = $fn$u($x, $y, $d - 1);`** (~10 bytes) so TurboFan can inline freely without register spills.

---

### Subsystem F: Advanced Control, Allocation & Numeric Unboxing Passes (Phase 6)

#### F1. Dominator-Based Mutual Contification
- **Files:** New `src/compiler/contify.scm` + [ir.scm](../src/compiler/ir.scm#L549-L564) + [emit.scm](../src/compiler/emit.scm).
- **Reference:** Fluet & Weeks, *"Contification Using Dominators"*, ICFP 2001.
- **Design:** Generalize `inline-loop?` to arbitrary mutually tail-calling `fix` SCCs whose non-escaping calls share one return continuation (tail or common dominator join point), emitting a single `for (;;)` + `switch ($state)` loop with local JS state variables. Collapses `parsing.scm`'s 42 mutually recursive state procedures (`state0`..`state41`) into one zero-allocation loop.

#### F2. Interprocedural Static Escape Analysis for `call/cc` (`EscapeToken` — Stack-Flush Safe)
- **Files:** `src/compiler/effects.scm`, [emit.scm](../src/compiler/emit.scm), [runtime.js](../src/compiler/runtime.js).
- **Design & Correctness Fix for Stack Flushes:**
  - Identify upward-only `call/cc` continuations `k` (called only, or passed solely into upward-only parameter slots of known procedures, covering `ctak`, `fibc`, `guard`, and `ir.scm`'s `lower-top-lambda`).
  - Emit a native JS `try { ... } catch ($e) { if ($e === $esc) return $esc.value; throw $e; }` using an `EscapeToken` `$esc`, **explicitly guarded against Convention B stack flushes**:
    - Register `$esc` on the active segment/wind frame spine. If a deep recursion inside `try` hits `$d < 0` (`$UNWIND` stack flush) while `$esc` is active, **do not mark `$esc` dead in `finally`**! Mark `$esc.flushed = true` pointing to its saved segment boundary instead:
      - If `$esc.flushed === false` when `(k v)` runs (normal shallow escape), `k` runs any intervening `dynamic-wind` `after` thunks and throws `$esc` directly (zero frame reification, zero twin resume).
      - If `$esc.flushed === true` (stack was flushed past `try`), `k` throws `NativeJump` to the saved segment boundary cleanly—preventing the false-error hole if `$d` overflows mid-escape.
      - Only when control returns *normally* from the `call/cc` expression (neither returning `$UNWIND` nor throwing `$esc`) does `finally` set `$esc.active = false`.

#### F3. Novel Technique — Continuation-Safe Lazy-Clone TRMC, Zero-Alloc Trampoline & Clean Closures
- **Files:** `src/compiler/trmc.scm`, [emit.scm](../src/compiler/emit.scm), [runtime.js](../src/compiler/runtime.js).
- **References:** Bour, Basile & Scherer, *"Tail Modulo Cons"*, JFP 2021.
- **Design:**
  1. **Continuation-Safe Lazy-Clone TRMC:** Convert self-recursive `(cons <head> (<self> ...))` builders (`nboyer`'s `rewrite-args`/`apply-subst-lst`, `compiler.scm`'s `merge`/`split`, `map`/`list-copy`) into single-pass `N`-allocation loops (`const $c = new R.Cons($head, null); $tail.cdr = $c; $tail = $c;`). When `!can-unwind?(<head>)`, unconditionally sound; when `<head>` can unwind (`map` over unknown callbacks), `$head === $UNWIND` captures the accumulated prefix in `$S` and clones only if a saved frame resumes—preserving all multi-shot `map` continuation tests at zero fast-path cost.
  2. **Zero-Alloc Trampoline Registers:** Pass `0..6` trampoline arguments via `R.tcFn`, `R.tcArity`, `R.tc0..R.tc5` + `R.TAIL_SENTINEL` instead of `new TailCall(fn, [...])` (`cpstak`).
  3. **Closure Property Minimization:** Use named arrow closures where `this`/`arguments` are unused and keep closure descriptors on shared prototypes/weak metadata where net faster across V8 and SpiderMonkey.

#### F4. Multi-Procedure `$proc$d` Float Unboxing, Complex Scalar Split & Float Vectors
- **Files:** [emit.scm](../src/compiler/emit.scm#L3968-L4261), `cp0.scm`, `effects.scm`.
- **Design:** Generalize `$proc$d` (`raw-double-function`) across unit-internal float helpers (`sq`, `mag`, `distance`, `minroot` in `ray.scm`); scalar-replace `Complex` loop variables in `emit-loop-copy!` into raw `($re, $im)` doubles (`mbrotZ`); store non-escaping inexact-only vectors in `Float64Array` (`fft`, `simplex`) to prevent boxed `Flonum(0.0)` from degrading V8 `PACKED_DOUBLE_ELEMENTS` arrays.

---

### Subsystem G: Production Bundles & Optional Cold/Debug Interpreter (Phase 7)

#### G1. Twin-Free Production Bundle (`scheme.prod.js`) & Lazy SRFI Table Boot (Task 41)
- **Files:** `scripts/`, [compiled_libraries.js](../src/packaging/compiled_libraries.js), [prebuilt.js](../src/compiler/prebuilt.js).
- **Design:** Omit the 911 prebuilt library twins (~43% of `compiled_libraries.js`, saving ~2.7 MB raw / ~175 KB gzipped and ~20 ms parse time) in a production build variant, materializing them lazily via Task 143 if a frame ever suspends; defer instantiating non-bootstrap SRFI tables (1, 125, 128, 151, 152, debugger, devtools) until `(import ...)`.

#### G2. Optional Interpreter Upgrade (Task 125 — Gated on `--no-compile` / REPL Debugger Demand)
- **Files:** [environment.js](../src/core/interpreter/environment.js), [assembler.js](../src/core/interpreter/assembler.js), [interpreter.js](../src/core/interpreter/interpreter.js).
- **References:** Feeley & Lapalme (1987); Dybvig (1987).
- **Design:** Compute `[depth, slot]` lexical coordinates for local variables and compile assembled nodes to Feeley & Lapalme closure-threaded thunks (`(regs) => ...`).

---

## 5. Anti-Patterns: Classic Scheme Optimizations to **Avoid** on JavaScript VMs

| Classic Technique | Origin | Why It Fails on JS VMs (Evidence) |
|---|---|---|
| **Full CPS Conversion / Cheney on the M.T.A.** | Appel (1992); Chicken; Spock | Destroys the native JS stack (breaking Chrome DevTools stepping/stack traces and CPU return-address branch predictors) and allocates every continuation frame on the JS heap. Loses 3x–7x on V8. |
| **Explicit Heap Stack + Virtual Registers** | Gambit GVM (`gambit-js`); Hoot `tailify`; Stage 2a Convention A | Hiding locals in a JS `stack[]` array blinds V8's Maglev/TurboFan SSA allocator, turning register reads into bounds-checked memory loads (`gambit-js`, Stage 2a bake-off). |
| **Size-Blind Procedure Inlining or Loop Unrolling** | Native C/Fortran/Scheme backends | V8 enforces hard Ignition bytecode limits (~460 B for inlining, plus OSR cliffs). `R154` & `R174` proved bytecode bloat triggers severe regressions (`-12%` on `earley` and `mbrotZ`). Keep `cp0` strictly size-bounded. |
| **Lazy Basic Block Versioning (LBBV)** | Chevalier-Boisvert & Feeley (2015); Saleil & Feeley (2015) | Duplicates basic blocks at Scheme level for type tests that V8's Maglev/TurboFan *already* hoist once slow-path calls stay out of hot loops (Tasks 124, 141; `R162`, `R165`). |
| **Whole-Program `0CFA`/`kCFA` Monomorphization** | Wright & Jagannathan; Stalin | Breaks separate R7RS libraries, live `sjs-tier` compilation, and browser bundle size. Unit-level `cp0` + cross-library summaries (`E1`–`E3`) + local contification (`F1`) capture the wins cleanly. |

---

## 6. Prioritized Implementation Roadmap (Phases 0–7, Interactive Checklist)

Phases are ordered **Phase 0 -> Phase 7** so fast differential benchmarking and real-world/idiomatic test suites guide every subsequent optimization pass.

```mermaid
flowchart LR
    P0["Phase 0: Fast Harness & New Suites (P0.1-P0.2)"] --> P1["Phase 1: Runtime Cliffs (P1.1-P1.5)"]
    P1 --> P2["Phase 2: Inlines, Numerics & I/O (P2.1-P2.4)"]
    P1 --> P3["Phase 3: JS Interop, Class & Async (P3.1-P3.4)"]
    P1 --> P4["Phase 4: Idiomatic Scheme & Macros (P4.1-P4.5)"]
    P2 --> P5["Phase 5: cp0, Whole-Unit & Effects (P5.1-P5.3)"]
    P4 --> P5
    P5 --> P6["Phase 6: Contify, Escape call/cc, TRMC, Floats (P6.1-P6.4)"]
    P5 --> P7["Phase 7: Bundles & Cold Path (P7.1-P7.2)"]
```

| Phase | Theme | Milestones | Primary Goal |
|---|---|---|---|
| **Phase 0** | **Benchmark Speed & Coverage** | `P0.1`–`P0.2` | Cut benchmark cycle time ~10–20x and eliminate canonical blind spots (`modern-scheme`, `host-js`) |
| **Phase 1** | **Runtime Cliffs & Correctness** | `P1.1`–`P1.5` | Fix `'()` global-cell bug, `WeakMap` read tax, space-unsafe `delay-force`, `sjs-tier` declines, JSC regression |
| **Phase 2** | **Inlines, Numerics, Ports & `case`** | `P2.1`–`P2.4` | Inline `/`, `-`, `min`/`max`, `list`, `sqrt`, SRFI 151, buffered ports, `Uint16Array` strings, `switch` `case` |
| **Phase 3** | **Real-World JS Interop & Runtime** | `P3.1`–`P3.4` | Site-local ICs for `.prop`/`js-invoke`/`#{...}`, 0–3 arg callbacks, ES6 `define-class`, native `async`, SRFI 125 |
| **Phase 4** | **Idiomatic Scheme & Macro Scaling** | `P4.1`–`P4.5` | *Fixing Letrec* (`define`/`letrec*`), zero-alloc `let-values`, multi-entry `case-lambda`, `quasiquote`/`match`, contour ribs |
| **Phase 5** | **Incremental Core Compiler Leap** | `P5.1`–`P5.3` | Intra-unit `cp0` + closure singletons + combinators, whole-unit + library summaries, 2-bit effects + `$fn$u` |
| **Phase 6** | **Control, Allocation & Floats** | `P6.1`–`P6.4` | Dominator contification, flush-safe `EscapeToken` `call/cc`, Lazy-Clone TRMC + `R.tail`, `$proc$d` / `Complex` split |
| **Phase 7** | **Delivery & Cold/Debug Path** | `P7.1`–`P7.2` | Twin-free `scheme.prod.js` + lazy SRFI instantiation, optional closure-threaded interpreter |

### Phase 0: Fast Differential Benchmarking & Blind-Spot Suites
- [x] **P0.1 — Build 3-tier fast benchmark runner (`benchmark:quick`, `benchmark:task`, `benchmark:phase`) (§3.2)** *(Completed 2026-12-03)* | Effort: **M** | Depends on: — | Files: [run_fast.js](../benchmarks/run_fast.js), [fast_harness_logic.js](../benchmarks/lib/fast_harness_logic.js), [counts_cache.js](../benchmarks/lib/counts_cache.js), [r7rs_hasher.js](../benchmarks/lib/r7rs_hasher.js), [fast_worker.js](../benchmarks/lib/fast_worker.js), [package.json](../package.json) (*benchmark tooling JS*) | Verified: Warm-cache `npm run benchmark:quick` finishes in **4.08s** (cold 8.95s), differential `--base-dir` hashes all 46 programs in **3.94s** and completes in **11.57s** with zero-diff skipping + paired multi-core workers + adaptive early stopping.
- [x] **P0.2 — Add `modern-scheme` and `host-js` classified benchmark suites + `run_codegen.js` groups (§3.3)** *(Completed 2026-12-03)* | Effort: **M** | Depends on: `P0.1` | Files: [benchmarks/modern/](../benchmarks/modern/), [benchmarks/host_js/](../benchmarks/host_js/), [run_modern.js](../benchmarks/run_modern.js), [run_host_js.js](../benchmarks/run_host_js.js), [run_codegen.js](../benchmarks/run_codegen.js), [run_fast.js](../benchmarks/run_fast.js) (Scheme benchmarks + JS harness, **0 lines under `src/`**) | Baselines recorded: `modern-scheme` (`6.54x` tier vs interp; `lazy-streams` **56,055 KB** heap), `host-js` (`dom-scene` **79.9x** and `event-loop` **86.9x** vs `plain-js`, `1.49x` tier gain due to `guard`/`parameterize` decline), `run_codegen.js` (`globals` `()` `12.5 ns` vs `#f` `1.3 ns`, `min/max` `349.6 ns`, exact `/` `168.9 ns`, `let-values` `186.1 ns`).

### Phase 1: High-ROI Correctness, Live-Tier Cliffs & Surgical Runtime Fixes
- [x] **P1.1 — Fix `'()` (`null`) global-cell trap + keep closed-unit eager resolution queued (§A1)** *(Completed 2026-12-03)* | Effort: **S** | Depends on: — | Files: [emit.scm](../src/compiler/emit.scm) (**9 Scheme lines, 0 JS lines**) | Verified: Switched cell init to `let C<i> = null;` and reads to `(C<i> ? C<i>.v : G<i>())`; `globals` `'()` read dropped from **12.5 ns -> 2.5 ns** (`later cells` neutral `24.2 -> 23.9 ns`), `audit:languages` `0` JS added, `11201 passed`. (Note: eager closed-unit header hoisting moves to whole-unit `P5.2` once context-slot counts are bounded.)
- [x] **P1.2 — Guard `storedToScheme` & `noteSchemeStore` `WeakMap` lookups with `anyFlonumStored` (§A2)** *(Completed 2026-12-03)* | Effort: **S** | Depends on: — | Files: [js_interop.js](../src/core/interpreter/js_interop.js) (+12/-6 lines JS, value boundary) | Verified: Integer record read dropped **18.3 ns -> 6.9 ns** (`records`), integer record write **15.0 ns -> 5.0 ns**, `dom-scene` `99.49 -> 93.70 ms`, `modular-adt` `40.4 -> 39.3 ms`; `11202 passed`.
- [x] **P1.3 — Space-safe SRFI 45 `delay-force` & single-record promises in `(scheme lazy)` (§A3)** *(Completed 2026-12-03)* | Effort: **S** | Depends on: — | Files: [lazy.sld](../src/core/scheme/lazy.sld), [lazy.scm](../src/core/scheme/lazy.scm), [lazy_streams.scm](../benchmarks/modern/lazy_streams.scm) (**0 lines JS**, `+68/-44` Scheme) | Verified: Single `<promise>` record + shared mutable `Cons` `(state . val)` box with inline macro construction and iterative box-relinking `force`; `11209 passed, 0 failed` (including 7 SRFI 45 / 100k-chain tests); `run_codegen.js --only lazy` `force-cached 15.0 ns` (vs `19.3`), `force-fresh 53.6 ns` (vs `54.6`), `20-step delay-force 1396.5 ns` (vs `1352.5`; `P2.1` `set-car!`/`set-cdr!` inlining will recover the ~3% box-write delta); `lazy-streams` `90.1 ms` (`17.19x`, `heap(tier) 48,209 KB` vs `56,055`, checksum `400079902`).
- [x] **P1.4 — Compile `guard`, `with-exception-handler`, `parameterize`, `dynamic-wind` & `raise` in `sjs-tier` (§A4)** *(Completed 2026-12-03)* | Effort: **M** | Depends on: `P0.2` | Files: [ir.scm](../src/compiler/ir.scm), [core.sld](../src/core/scheme/core.sld), [winds.sld](../src/core/scheme/winds.sld), [handlers.sld](../src/core/scheme/handlers.sld) (Scheme); evaluator/unwind boundary in [unwind.js](../src/core/interpreter/unwind.js), [frames.js](../src/core/interpreter/frames.js), [interpreter.js](../src/core/interpreter/interpreter.js), [values.js](../src/core/interpreter/values.js), [ast_nodes.js](../src/core/interpreter/ast_nodes.js), [handlers.js](../src/core/primitives/handlers.js), [ahead.js](../src/compiler/ahead.js), [scheme_debug_runtime.js](../src/debug/scheme_debug_runtime.js) (`audit:languages`: `+24/-34` Scheme, `+230/-57` JS in evaluator/unwind/primitive/debug boundary) | Verified: Removed `dynamic-wind`, `with-exception-handler`, `raise`, `raise-continuable`, `guard`, `parameterize` from `control-globals` and moved `(scheme-js winds)`/`(scheme-js handlers)` into `(scheme core)`, giving **`0` declines** across `scheme.core` (137 procs), `scheme-js.expander` (122), `scheme-js.reader` (70), `scheme-js.library-system` (75), and `compiler` (439); `symbolic-rewriter` **`4.03x`** (`133.4 -> 33.1 ms`), `event-loop` **`3.17x`** (`81.00 -> 25.57 ms`, `34.0x` vs `plain-js` down from `86.9x`), `11216 passed, 0 failed, 8 skipped`.
- [x] **P1.5 — Resolve `fft` & `simplex` JavaScriptCore regression (§4 / Open Task 171)** *(Completed 2026-12-04)* | Effort: **S** | Depends on: — | Files: [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm), [inline.scm](../src/compiler/inline.scm), [scopes.scm](../src/compiler/scopes.scm) (**0 lines JS**, `+249/-72` Scheme) | Verified: Bisection falsified the 160/162/164/166 hypothesis — placing nested value-position loops inline (`3fd39cd`) inflated `four1` past JSC's 10,000-byte `maximumInliningCallerBytecodeCost` (killing FTL inlining of `$mul`/`$sub`/`$add`) and `simplex` past JSC's 60,000-byte `maximumFTLCandidateBytecodeCost`. Lifted nested value-position loops as flat unit-level direct-parameter helpers (zero closure allocation, zero context slots, no suspension protocol when pure), factored duplicated `typeof x === 'number'` checks once in `numeric-arithmetic`, and switched `vector-index-test` to `typeof i === 'number' && (i >>> 0) === i`. 3-engine A-B-B-A verification: `fft` JSC **1.228x** vs base (**1.084x** vs `2026-11-24`), V8 **1.012x** (**1.201x** vs Nov 24), SM **1.054x** (**1.293x** vs Nov 24); `simplex` JSC **1.538x** vs base (**1.487x** vs Nov 24), V8 **1.176x** (**1.622x** vs Nov 24), SM **1.184x** (**1.818x** vs Nov 24); `array1` V8 **1.069x**, SM **1.150x**; `11230 passed, 0 failed, 8 skipped`, `audit:languages` `0` JS added.

### Phase 2: Complete Primitive Inlining, Numeric Tower & Port/String/Case Upgrades
- [x] **P2.1 — Inline `/`, unary `-`, `min`/`max`, `(scheme inexact)`/rounding, `list` (<= 8 args), `set-car!`/`set-cdr!`, bytevectors & N-ary `string-append` (§B1)** *(Completed 2026-12-04)* | Effort: **M** | Depends on: `P1.5` | Files: [inline.scm](../src/compiler/inline.scm), [emit.scm](../src/compiler/emit.scm), [driver.scm](../src/compiler/driver.scm), [numbers.scm](../src/core/scheme/numbers.scm) (`+386/-177` Scheme); [runtime.js](../src/compiler/runtime.js) (`+70/-2` JS), [math.js](../src/core/primitives/math.js) (`+45/-0` JS, `min`/`max` primitives) | Verified: `run_codegen.js` `min/max` **49.0x** (`372.1 -> 7.6 ns`), exact `/` **31.1x** (`168.0 -> 5.4 ns`), unary `-` **3.7x** (`5.6 -> 1.5 ns`), `(list x x x)` **1.94x**, flonum `/` **1.50x**, `lazy` 20-step chain **1.25x**; paired A-B-B-A `benchmark:task`: `destruc` **1.724x**, `bv2string` **1.366x**, `nboyer` **1.228x**, `simplex` **1.194x**, `mbrot` **1.108x**, `earley` **1.105x**, `string` **1.102x**, `deriv` **1.096x**, `sjscompiler` **1.088x** (`list` **1.075x**, `vector` **1.065x**, `flonum` **1.057x**, `string` **1.040x**); `modern-scheme` **6.50x -> 7.56x** (`values-pipeline` `89.0 -> 61.1 ms`); self-host `70.4 -> 67.6 ms` (`112.24x`); `compiled_compiler.js` `-240 KB`; Node `11284 passed, 0 failed`, browser `10697 passed, 0 failed`.
- [x] **P2.2 — SRFI 151 bitwise inlining, direct `%bit-set?`, fixed 2-arg tower slow paths & safe-integer `Rational` fast path (§B2)** *(Completed 2026-12-04)* | Effort: **M** | Depends on: `P2.1` | Files: [inline.scm](../src/compiler/inline.scm), [emit.scm](../src/compiler/emit.scm), [151.sld](../src/extras/scheme/151.sld), [bitwise.scm](../src/extras/scheme/bitwise.scm) (`+109/-27` Scheme); [bitwise.js](../src/extras/primitives/bitwise.js), [rational.js](../src/core/primitives/rational.js), [number_representation.js](../src/core/interpreter/number_representation.js), [math.js](../src/core/primitives/math.js), [index.js](../src/core/primitives/index.js), [runtime.js](../src/compiler/runtime.js) (`+551/-110` JS across value representations/primitives/`runtime.js`) | Verified: `rational + and <` **4.21x** (`207.3 -> 49.2 ns`), `rational and flonum` **3.85x** (`63.6 -> 16.5 ns`), `bit-set? up to 2^53` **3.41x** (`20.8 -> 6.1 ns`), `bit-set? beyond 2^53` **3.08x** (`90.0 -> 29.2 ns`), `bitwise-ior up to 2^53` **3.06x** (`24.5 -> 8.0 ns`), `bit-set? 32-bit` **2.70x** (`10.0 -> 3.7 ns`), `bitwise-and 32-bit` **2.23x** (`8.9 -> 4.0 ns`); paired A-B-B-A `sjscompiler` **1.024x**, `maze` **1.024x**, `primes` **1.028x**, zero regressions; Node `11307 passed, 0 failed`, browser `10720 passed, 0 failed`.
- [x] **P2.3 — Buffered port bulk scanning in `reader.scm` + `makeChar` factory + `Uint16Array` `SchemeString` + SRFI 152 fast paths (§B3.1–3)** *(Completed 2026-12-04)* | Effort: **M** | Depends on: — | Files: [reader.scm](../src/core/scheme/reader.scm), [152.sld](../src/extras/scheme/152.sld), [string_lib.scm](../src/extras/scheme/string_lib.scm), [inline.scm](../src/compiler/inline.scm) (`+114/-61` Scheme); [string_class.js](../src/core/primitives/string_class.js), [char_class.js](../src/core/primitives/char_class.js), [char.js](../src/core/primitives/char.js), [string.js](../src/core/primitives/string.js), [port_primitives.js](../src/core/primitives/io/port_primitives.js), [string_port.js](../src/core/primitives/io/string_port.js), [stdin_port.js](../src/core/primitives/io/stdin_port.js), [runtime.js](../src/compiler/runtime.js) (`+283/-29` JS) | Verified: Paired A-B-B-A `read1` **2.232x** (`5.52 -> 2.48 ms`), `parsing` **1.33x** (`6.15 -> 4.62 ms`), `string` class **1.300x**, `sjscompiler` **1.261x** (`256.0 -> 203.0 ms`), `hash-text` **6.10x** (`29.9 -> 4.9 ms`, `modern-scheme` **7.36x -> 9.48x**); Node `11344 passed, 0 failed`, browser `10757 passed, 0 failed`.
- [x] **P2.4 — Compile `case` to JS `switch` jump tables & character code-point ranges (§B3.4)** *(Completed 2026-12-04)* | Effort: **S** | Depends on: — | Files: [emit.scm](../src/compiler/emit.scm), [liveness.scm](../src/compiler/liveness.scm) (**0 lines JS**, `+461/-48` Scheme) | Verified: `run_codegen.js --only case` character 8-clause **1.65x** (`3.3 -> 2.0 ns`), symbol 3-data **1.17x** (`4.9 -> 4.2 ns`), symbol 8-clause else **1.23x** (`3.2 -> 2.6 ns`); paired serial A-B-B-A `parsing` **1.048x** (`3.98 -> 3.80 ms`), `read1` 1.01x (`2.16 ms`), `sjscompiler` 1.01x (`175 ms`), zero regressions; Node `11366 passed, 0 failed`, browser `10779 passed, 0 failed`.

### Phase 3: Real-World Scheme-JS Interop, Callbacks, `define-class`, Async & Hash Tables
- [x] **P3.1 — Site-local inline `js-ref` (`.prop`), `js-set!`, `js-invoke`, `js-obj` (`#{...}`), `js-new` & copy-on-write `schemeToJsDeep` (§C1)** *(Completed 2026-12-04)* | Effort: **M** | Depends on: `P0.2`, `P1.2` | Files: [inline.scm](../src/compiler/inline.scm), [emit.scm](../src/compiler/emit.scm) (Scheme); [js_interop.js](../src/core/interpreter/js_interop.js) + [runtime.js](../src/compiler/runtime.js) | Verified: `run_codegen.js --only interop` compiled: property read **8.9x** (`16.0 -> 1.8 ns`), write **8.3x**, 2-arg method call **4.75x** (`51.3 -> 10.8 ns`), object literal **8.6x** (`42.8 -> 5.0 ns`), `js-new` **8.3x** (`60.5 -> 7.3 ns`); `host-js` `dom-scene` under the tier **1.39x** (`90.66 -> 65.02 ms`), `event-loop` neutral; serial A-B `benchmark:task` zero regressions. **Deviation:** `schemeToJsDeep` scans an array first and returns `slice()` when nothing in it converts, not the array itself: [Interoperability.md](Interoperability.md) promises JavaScript a copy of a vector, which the tier tests check. **Found:** 65% of what is left of `dom-scene` is `define-class` methods run through the interpreter although the tier compiled them (R193, `P3.3`).
- [x] **P3.2 — Zero-allocation fixed-arity (0–3 arg) JS -> Scheme callback wrappers (§C2)** *(Completed 2026-12-05)* | Effort: **S** | Depends on: `P0.2` | Files: [values.js](../src/core/interpreter/values.js) (value boundary), one line of [runtime.js](../src/compiler/runtime.js) | Verified: `run_codegen.js --only callbacks` compiled A-B-B-A, a call: no arguments **1.53x** (`47.5 -> 31.0 ns`), one **1.47x**, two **1.67x**, three **1.84x** (`70.7 -> 38.5 ns`), `Array.prototype.map` three-for-one **1.49x**; `run_tier.js --set page` **1.025x**; `event-loop` neutral (1.02x), `benchmark:task` and self-host neutral. Both an interpreted closure and a compiled procedure take the same fixed parameters, so JavaScript reads `length` 0–3 for them in either tier (documented in [Interoperability.md](Interoperability.md)). **Found:** a rest-parameter procedure called after fixed-arity ones in the same process is 0.90x (`64.9 -> 72.1 ns`), unchanged alone; `event-loop` does not exercise the fixed wrappers (R194).
- [x] **P3.3 — Syntactic closed-world `define-record-type` + direct `$self` ES6 `define-class` methods (§C3)** *(Completed 2026-12-05)* | Effort: **M** | Depends on: `P1.2` | Files: [emit.scm](../src/compiler/emit.scm), [inline.scm](../src/compiler/inline.scm) (Scheme); [runtime.js](../src/compiler/runtime.js), [interpreter.js](../src/core/interpreter/interpreter.js), [values.js](../src/core/interpreter/values.js) | Verified: a compiled `define-class` method called as a method runs compiled (R193), read `this` by plain JavaScript calls, and called from compiled code by its entry, the receiver dynamic state the caller sets and its frame from the caller's room, so a recursion through methods moves to the heap (R196). `run_codegen.js --only methods`, compiled, against `32e68cc`: a method reading a field **39x** (`428.5 -> 10.9 ns`), calling another on `this` twice **40x** (`1,464 -> 36.8 ns`), a `super` call **20x** (`920.6 -> 46.2 ns`), and, against the first checkpoint, recursing on `this` 20 deep **3.2x** (`777.9 -> 243.6 ns`); `dom-scene` under the tier **9.4x** (`67.3 -> 7.15 ms`), `event-loop` level; `benchmark:task`, `run_tier.js --set all` and self-host level at both checkpoints. **Deviations:** no `$self` parameter (§C3.2): at 10.9 ns a method reading a field is within 5 ns of the accessor's field read, which is all a register could save, and a parameter would change every method's arity as JavaScript sees it. No closed-world records (§C3.1): its premise, R158's 60% of `gcbench`, went with R158's own fix -- built ahead of time `gcbench` takes 1,235 ms against 1,203 under the tier -- and making records inline is slower than calling a record type's procedures (`gcbench` with its record type at the top level 1.69 s inline, 1.32 s not, 1.21 s as written, local and called), so a local record type keeps its procedures (R200). **Found:** R195-R200; in passing, `super.m` in a subclass with no constructor clause fails, and a grandchild's method is not the one called in a hierarchy of three.
- [x] **P3.4 — General ANF `async-lambda` + native JS `async` fast path + SRFI 125 monomorphic/atomic fast paths (§C4, §C5)** *(Completed 2026-12-05)* | Effort: **M** | Depends on: `P3.2` | Files: [promise.scm](../src/extras/scheme/promise.scm), [comparator.scm](../src/extras/scheme/comparator.scm), [hash_table.scm](../src/extras/scheme/hash_table.scm) (Scheme); [promise.js](../src/extras/primitives/promise.js), [errors.js](../src/core/interpreter/errors.js), [values.js](../src/core/interpreter/values.js) | Verified: SRFI 125 (§C5, first checkpoint): the rest lists the plan named were already gone; the time was in tables of other equalities (R201). The default comparator's equality walks values rather than ranking and ordering them, `default-hash` takes no rest argument and hashes a list's atoms in its loop, `combine` and the table checks are syntax, an `equal?` table searches its buckets with `equal?` itself, and an `equal?` table stays native, an `eqv` store, until a key with parts arrives. `run_codegen.js --only "hash tables"` compiled A-B-B-A: an `equal?` table of symbols **3.29x** (`132.1 -> 40.2 ns`), the default comparator **2.21x** (`630.4 -> 285.9 ns`), a list in an `equal?` table **1.23x**, `eq?` and `string=?` 1.06-1.12x; `hash-text` under the tier **1.19x** (`4.20 -> 3.53 ms`); `benchmark:task`, `run_tier.js --set all` and self-host level. `async-lambda` (§C4): a procedural macro that turns its body into continuation-passing style over promises, so that `await` may appear wherever the body computes a value -- bindings, arguments, tests, `cond`/`case`/`and`/`or`, `do` and named-`let` loops, `guard` -- and values cross a wait unconverted; 66 tests, in both tiers. `run_codegen.js --only async`, compiled: no wait 868 ns, two waits 1,059 against 270 written with `js-promise-then`, five 1,731-1,761, ten in a named `let` 2,335, once `callSchemeProcedure` entered compiled code as the plain call does (two waits 1,640 -> 1,059, ten 6,267 -> 2,335, R203); `benchmark:task`, `run_tier.js --set all` and self-host level. **Deviations:** no native `async` (§C4's fast path): a call's fixed cost is its `guard`, about 700 of 870 ns, which an `async` function would need too, and a wait costs 145-215 ns where an `await` costs 53, less the entry into compiled code either would make (R202); the lever is a cheaper compiled `guard`, `P6.2`. JavaScript, against the 0 lines planned: the two reactions an expansion attaches (`%async-then`, `%async-catch`), an error that keeps what was raised (`SchemeUnhandledRaise`), and `callSchemeProcedure`'s direct entry (+92/-6). The transformer compiled adds 755 KB to `compiled_libraries.js` (8.12 -> 8.87 MB). **Found:** R201-R203.

### Phase 4: Idiomatic Scheme Core Forms, Symbolic Computing & Macro Scaling
- [x] **P4.1 — Unified *"Fixing Letrec"* across `letrec`, `letrec*`, and internal `define`s (§D1)** *(Completed 2026-12-05)* | Effort: **L** | Depends on: `P0.2` | Files: [ir.scm](../src/compiler/ir.scm), [macros.scm](../src/core/scheme/macros.scm), [lift.scm](../src/compiler/lift.scm) (**0 lines JS**, `+461/-47` Scheme) | Verified: a body's definitions whose values are lambdas, never assigned and defined once, are bound as `letrec` groups, one for each strongly connected component (Tarjan), each placed just before the first of the body's other forms that needs it; a literal never assigned that nothing before it mentions is bound by `let`; the rest stay definitions. `letrec*` is a body of definitions. `run_codegen.js --only "internal define loops"` compiled A-B-B-A: a loop of 100 defined inside **7.8x** (`424 -> 54.5 ns`, a named `let` 54.6), a procedure passed on **1.85x** (`23.0 -> 12.4 ns`), a helper called twice **1.20x** (`25.0 -> 20.9 ns`), a group of two level; paired `benchmark:task` classes 0.991-1.026x (`vector` **1.026x**, `list` **1.019x**; `lattice` **1.17x**, `array1` **1.11x**, `quicksort` **1.08x**), the six below 0.98x rerun serially 0.98-1.01x, `sjscompiler`'s 0.97x its own program grown (1.01x with the same program); `hash-text` under the tier **1.18x** (`4.5 -> 3.8 ms`), `values-pipeline` level (`41.9 -> 41.1 ms`, heap `1.7 -> 1.0 MB`); `run_tier.js --set all` level within 1% but the corpus's compiling, 3-5% dearer; the lowering itself **1.13x slower** (`55.0 -> 61.9 ms` a pass, the same corpus; first written 1.48x, cut by lowering at once a body that defines nothing, walking each form once, and searching a procedure for `this` once); Node `11985 passed, 0 failed`, browser `11398 passed, 0 failed`. **Deviations:** no change to the expander, `emit.scm` or a core `letrec*` form: the arrangement is in the lowering, which already had `letrec` groups, `inline-loop?` and the boxing decisions in `lift.scm` to hand them to, and `letrec*` became a body of definitions in `macros.scm`. No contification beyond what `letrec` already had (`inline-loop?`): a group of several procedures stays closures, as `letrec`'s do -- `even?`/`odd?` 213 ns either way (`P6.1`). **Found:** R204 -- two bodies of one procedure defining the same name shared one JavaScript variable, and the tier gave wrong answers; fixed by renaming the inner definition. R205 -- of the programs the plan named, `earley` has no definitions P4.1 changes and `nboyer`/`sboyer` gain 1.01-1.06x for a third fewer box reads; the gain is in loops and closures, and `values-pipeline`'s loop waits on `let-values` (`P4.2`).
- [ ] **P4.2 — Zero-allocation `let-values` / `define-values` / `call-with-values` + `R.MV` registers (§D2)** | Effort: **M** | Depends on: `P0.2` | Files: [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm), [control.scm](../src/core/scheme/control.scm) (Scheme); `mv0..mv7` slots on [runtime.js](../src/compiler/runtime.js) (~15 lines JS) | Gate: Drops `(let-values (((q r) ...)))` from 7 heap allocations to 0; measure on `run_codegen.js` and `values-pipeline`. **Found by P4.1:** `values-pipeline`'s `loop`, a `letrec` group since P4.1, is still not placed inline, because its looping call is inside a `let-values` consumer, a `lambda` passed to `call-with-values`; a consumer lowered in place would make it a tail call of the loop's body.
- [ ] **P4.3 — First-class multi-entry `case-lambda` & fast inline `$apply` (§D3)** | Effort: **M** | Depends on: `P0.2` | Files: [case_lambda.scm](../src/core/scheme/case_lambda.scm), [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm) (Scheme); `applyFast` helper in [runtime.js](../src/compiler/runtime.js) | Gate: Direct `$fn$1`/`$fn$2`/`$fn$3` arity jumps & 0–4 elem `applyFast`; measure on `modular-adt` and `run_codegen.js`.
- [ ] **P4.4 — `quasiquote` constant sharing, partial-evaluated `equal?`/`member`, & Maranget `match` optimization (§D4)** | Effort: **M** | Depends on: `P0.2` | Files: [expander.scm](../src/core/scheme/expander.scm), [inline.scm](../src/compiler/inline.scm), [match.scm](../src/extras/scheme/match.scm) (**0 lines JS**) | Gate: Zero runtime `Cons` alloc on constant quasiquote tails; inline `equal?` against literals; measure on `symbolic-rewriter` & `benchmark:self-host` (using shipped `(srfi 241)` `match`).
- [ ] **P4.5 — Contour-rib/`HashStore` `syntactic-env`, pre-compiled `syntax-rules`, & multi-word liveness bitsets (§D5)** | Effort: **M** | Depends on: `P2.2` | Files: [expander.scm](../src/core/scheme/expander.scm), [syntax_rules.scm](../src/core/scheme/syntax_rules.scm), [liveness.scm](../src/compiler/liveness.scm) (**0 lines JS**) | Gate: Eliminates `O(N^2)` expansion cliff and `BigInt` churn > 53 locals (`compare_macro.js`, macro-heavy `symbolic-rewriter`, `benchmark:self-host`).

### Phase 5: Incremental Core Compiler Leap (Sliced & Measured Stage by Stage)
- [ ] **P5.1 — Intra-unit `cp0` online simplifier + `cxr` / small inlining + zero-capture closure singletons + combinator fusion (§E1; *unites Tasks 121, 172*)** | Effort: **L** | Depends on: `P2.1`, `P4.1` | Files: `src/compiler/cp0.scm`, [driver.scm](../src/compiler/driver.scm), [emit.scm](../src/compiler/emit.scm) (**0 lines JS**) | Spike/Gate: Prototype `cxr` inlining + zero-capture closure singleton hoisting (~1.10x `deriv`) + literal-`lambda` `map` fusion (~1.18x `deriv`) first; must clear >= 10% across `deriv`/`sjscompiler`/`peval`/`modular-adt`.
- [ ] **P5.2 — Whole-unit compilation, cross-library export summaries & batched `sjs-tier` loads (§E2; *unites Task 122*)** | Effort: **L** | Depends on: `P1.1`, `P5.1` | Files: [ahead.scm](../scripts/lib/ahead.scm), [driver.scm](../src/compiler/driver.scm), [emit.scm](../src/compiler/emit.scm), [tier.scm](../src/compiler/tier.scm), [library_system.scm](../src/core/scheme/library_system.scm), [prebuilt.js](../src/compiler/prebuilt.js) | Gate: Shared `(R, E, K)` unit, cross-library <= 15-node inlining (`modular-adt`), batched `new Function` in `sjs-tier` (also addresses Task `174` tier nondeterminism).
- [ ] **P5.3 — Two-bit interprocedural effect stripping (`can-return-tailcall?`, `can-unwind?`) + unchecked `$fn$u` entries (§E3; *unites Tasks 119, 120*)** | Effort: **L** | Depends on: `P5.1`, `P5.2` | Files: `src/compiler/effects.scm`, [emit.scm](../src/compiler/emit.scm) (**0 lines JS**) | Spike/Gate: Prototype 2-bit fixed point + `$fn$u` on non-escaping leaf/bounded callees; shrinks call-site bytecode ~80%, kills `arguments.length` on known calls (V8 + Firefox), omits dead `$S` frames/twins, and unlocks TurboFan inlining (`compiler`, `deriv`, `peval`, `nboyer`, `sjscompiler`).

### Phase 6: Advanced Control, Allocation & Cross-Procedure Float/Complex Passes
- [ ] **P6.1 — Dominator-based mutual contification (§F1)** | Effort: **L** | Depends on: `P4.1`, `P5.2` | Files: `src/compiler/contify.scm`, [ir.scm](../src/compiler/ir.scm), [emit.scm](../src/compiler/emit.scm) (**0 lines JS**) | Spike/Gate: Hand-edit a `switch ($state)` ceiling on `parsing.scm`'s 42 lexer states first; clear strong speedup on `parsing` and `symbolic-rewriter` before building general dominator pass.
- [ ] **P6.2 — Flush-safe interprocedural static escape analysis for `call/cc` (`EscapeToken` `try`/`catch`) (§F2)** | Effort: **M** | Depends on: `P5.2`, `P5.3` | Files: `src/compiler/effects.scm`, [emit.scm](../src/compiler/emit.scm) (Scheme); `openEscape`/`fireEscape` + segment registration in [runtime.js](../src/compiler/runtime.js) | Spike/Gate: Explicitly handle `$d < 0` stack-flush interaction (and measure CDP-detached per Task 151); verify on deep-recursion + escape tests, `ctak`, `fibc`, `guard`, and `ir.scm`'s `lower-top-lambda`. `async-lambda`'s fixed cost is its `guard`, about 700 ns of a call's 870 (R202), so the gate includes `run_codegen.js --only async`.
- [ ] **P6.3 — Continuation-Safe Lazy-Clone TRMC + zero-alloc `R.tail` trampoline + clean closure marks (§F3)** | Effort: **L** | Depends on: `P5.3` | Files: `src/compiler/trmc.scm`, [emit.scm](../src/compiler/emit.scm) (Scheme); `tc0..tc5` slots in [runtime.js](../src/compiler/runtime.js) | Spike/Gate: Must pass all Task 176 multi-shot `map` continuation tests; verify `N`-alloc single-pass wins (`nboyer`, `compiler`, `map`) and `cpstak` trampoline savings.
- [ ] **P6.4 — Cross-procedure `$proc$d` float unboxing, `Complex` loop scalar split & `Float64Array` vectors (§F4)** | Effort: **L** | Depends on: `P2.1`, `P5.3` | Files: [emit.scm](../src/compiler/emit.scm), `effects.scm` (**0 lines JS**) | Spike/Gate: Hand-test scalar `($re, $im)` split on `mbrotZ` and multi-proc doubles on `ray`; measure `ray`, `mbrotZ`, `fft`, `simplex`.

### Phase 7: Production Bundle Footprint & Optional Cold/Debug Interpreter
- [ ] **P7.1 — Twin-free production bundle (`scheme.prod.js`) & lazy SRFI table boot (§G1; *Open Task 41*)** | Effort: **M** | Depends on: `P5.3` | Files: `scripts/`, [compiled_libraries.js](../src/packaging/compiled_libraries.js), [prebuilt.js](../src/compiler/prebuilt.js) | Gate: ~43–60% smaller browser bundle and ~50–70% faster startup restoration (`run_startup.js`, `run_bundle.js`).
- [ ] **P7.2 — Lexical `[depth][slot]` addressing + closure-threaded interpreter (§G2; *Open Task 125*)** | Effort: **L** | Depends on: User demand | Files: [environment.js](../src/core/interpreter/environment.js), [assembler.js](../src/core/interpreter/assembler.js), [interpreter.js](../src/core/interpreter/interpreter.js) (~150 lines evaluator JS) | Gate: Build only if `--no-compile` / REPL-debugger speed becomes a user priority.

---

## 7. Implementer's Playbook: Engine Quirks & Codebase Pitfalls

1. **ARM64 V8 Context-Slot Reach & Unit Variable Mutation (`R187`, `R188`, Tasks 168–169):** Always declare hot cells (`C<i>`, `S<i>`, `W<i>`) ahead of cold resolver/assigner closures (`G<i>`, `A<i>`) in generated units so hot variables stay within ARM64's <= 29-slot single-instruction context reach. Never let a hot procedure write directly to a unit-level `let` variable; route lazy initialization through a helper closure (`G<i>` / `A<i>`) instead.
2. **Exactness & Signed-Zero Fidelity (`Flonum` Boundary):** Exact integers up to `2^53 - 1` are bare JS `number`s, while integral inexact reals and `-0.0` are boxed `R.Flonum` instances. Any newly inlined primitive returning an inexact result that might be integral or `-0` (`floor`, `round`, `/`, `min`, `max`, `sqrt`, `sin`) **must** return `R.inexactReal(v)` (never a bare JS integer, which `equal?` or `exact?` would read as exact!). Exact unary `-` on `0` must yield `+0`, whereas `(- 0.0)` yields `new R.Flonum(-0)`.
3. **Fast/Twin Temporary Alignment (`check-temporaries!`):** Any fast-form code emitted across a potential `$UNWIND` suspension point must keep temporary numbering identical to the resumable twin. Fast-only temporaries and unchecked operations are legal only inside proven unsuspended regions (`emit-loop-copy!`, `!can-unwind?` call sites, or synchronous inline expressions).
4. **Stack Flushes Under `try`/`catch` (`P6.2` Lesson):** Native JS `try`/`catch`/`finally` executes `finally` whenever `$d < 0` flushes the stack via `return $UNWIND`. Never invalidate escape tokens in `finally` unconditionally—track active escapes on the segment spine so flushed escapes transition seamlessly to `NativeJump`.
5. **V8 Function Shapes & Constructor Return Traps (`R110`, Task 157):** Never assign `fn.name` or properties dynamically after closure creation (forces dictionary mode); never `return cachedObj` inside an ES6 `constructor` (use factory functions like `makeChar`); test entry marks with `!== undefined` rather than truthiness on `boolean | Object` tags.
6. **Cross-Tier V8 Feedback Sharing (`R137`, `R185`):** Because `sjs-tier` runs inside the user's V8 isolate, compiler execution shares type feedback with user code on `runtime.js` helpers and shipped libraries. Keep polymorphic/megamorphic fallbacks inside cold runtime helpers so user loops keep monomorphic/bimorphic ICs.
7. **Benchmarking & Prebuilt Hygiene (Task 151):** Never benchmark `throw`-based control transfers (`NativeJump`, `EscapeToken`) with Puppeteer/CDP `Runtime` or `Debugger` domains attached (~3.9x distortion on non-`Error` throws; use `benchmarks/lib/r7rs_chrome.js` with CDP detached). Always rebuild prebuilt library and compiler tables after any `src/compiler/*.scm` or library edit before running tier or browser timings.

---

## 8. Key References for Implementers

1. **Waddell & Dybvig (1997)** — *"Fast and Effective Procedure Inlining"*, ICFP 1997 (`cp0` online simplification, size-bounded polyvariant inlining, combinator specialization — Phase 5 / `P5.1`).
2. **Waddell, Sarkar & Dybvig (2005)** — *"Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct"*, JFP 15(4) (unifying `letrec`, `letrec*`, and internal `define`s via Tarjan SCC partitioning — Phase 4 / `P4.1`).
3. **Fluet & Weeks (2001)** — *"Contification Using Dominators"*, ICFP 2001 (turning mutually tail-calling local procedures into single loops — Phase 6 / `P6.1`).
4. **Bruggeman, Waddell & Dybvig (1996)** — *"Representing Control in the Presence of One-Shot Continuations"*, PLDI 1996 (upward-escape control specialization — Phase 6 / `P6.2`).
5. **Ashley & Dybvig (1994)** — *"An Efficient Implementation of Multiple Return Values in Scheme"*, LFP 1994 (zero-allocation producer/consumer fusion and register-passed multiple values — Phase 4 / `P4.2`).
6. **Bour, Basile & Scherer (2021)** — *"Tail Modulo Cons"*, JFP 31 (TRMC transformation, extended here with Convention B `$UNWIND` lazy prefix cloning — Phase 6 / `P6.3`).
7. **Clinger (2006)** — *"Rapid Case Dispatch in Scheme"*, Scheme & Functional Programming Workshop 2006 (`switch` jump tables and range tests for `case` — Phase 2 / `P2.4`).
8. **Maranget (2008)** — *"Compiling Pattern Matching to Good Decision Trees"*, ML Workshop 2008 (decision-tree compilation for `match` — Phase 4 / `P4.4`).
9. **Flatt (2019)** — *"Rebuilding Racket on Chez Scheme"*, ICFP 2019 (`schemify` cross-module summary extraction and closed-unit specialization — Phase 5 / `P5.2`).
10. **SRFI 45 (van Tonder, 2004) & R7RS §4.2.5 / §7.3** — *Primitives for Expressing Iterative Lazy Algorithms* (box-relinking iterative `delay-force` — Phase 1 / `P1.3`).
11. **Feeley & Lapalme (1987)** — *"Using Closures for Code Generation"*, Computer Languages 12(1) (closure-threaded interpretation — Phase 7 / `P7.2`).
