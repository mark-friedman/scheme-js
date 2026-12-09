<!--
The draft of the optimizer plan that Claude Fable 5.2 reviewed in Claude Code session d1fc3204
(2026-12-02T21:50Z to 2026-12-03T00:53Z), as Gemini Carbon wrote it in Google Antigravity: a verbatim
copy of compiler_optimization_design_and_plan.md (517 lines, dated 2026-12-02), kept from Mark's
machine on 2026-12-08. Nothing below this comment is changed; its file:/// links point into the
author's checkout and do not resolve here. The plan as committed the next day, after the review, is
docs/new_compiler_optimizer_plan.md at 19cae2e. See ../ai_assisted_process.md, section 9.
-->

# Next-Generation Optimization Design & Implementation Plan for Scheme-JS

**Date:** 2026-12-02  
**Baseline:** Commit / Task #176 ([compiler_plan.md](file:///Users/mark/code/scheme-js-4/docs/compiler_plan.md), seventh stocktake [stock-2026-11-29.md](file:///Users/mark/code/scheme-js-4/benchmarks/results/stock-2026-11-29.md))  
**Scope:** Compiler passes, core macros/libraries, runtime boundaries, JS interoperability, cold-start/bundle delivery, and idiomatic Scheme scaling.

---

## 1. Executive Summary & Architectural Invariants

Scheme-JS already outperforms other JavaScript- and WebAssembly-hosted Scheme implementations across the canonical R7RS suite as a whole. Yet two large sources of unrealized performance remain:

1. **Against native Scheme compilers on canonical benchmarks:** While part of the gap (~1.5x–2.5x on pure recursion and pair allocation) reflects V8's intrinsic frame and object-header floor, the **4x–37.5x gaps** on `compiler` (13.7x Chez), `deriv` (8.9x), `lattice` (7.7x), `peval` (6.9x), `ray` (5.3x Chez / 9.0x Gambit-C), `parsing` (22.9x), `read1` (16.7x), `cpstak` (9.9x), `ctak` (35.3x), and `fibc` (37.5x) are structural artifacts of compiling one procedure at a time directly from core AST to JavaScript without whole-unit simplification, contification, or effect analysis.
2. **On real-world Scheme-JS applications and idiomatic modern Scheme:** The 52 canonical R7RS kernels are 1980s single-file, synchronous, pure-R4RS/R5RS micro-programs. They never cross the JS interop boundary, never touch DOM callbacks or Promises, never use `define-class`, rarely use `guard` or `parameterize`, avoid `let-values` / `case-lambda` / `(scheme lazy)` / SRFI 125 hash tables / multi-library `define-library` modularity, and barely exercise macro expansion. Several of those paths currently suffer **5x–300x** cliffs that the canonical benchmark suite never sees.

### Architectural Invariants (Non-Negotiable Rules for Implementers)

Every task in this plan must preserve four project invariants ([rules.md](file:///Users/mark/code/scheme-js-4/.agent/rules/rules.md), [compiler_design.md](file:///Users/mark/code/scheme-js-4/docs/compiler_design.md), [compiler_plan.md](file:///Users/mark/code/scheme-js-4/docs/compiler_plan.md#L740-L770)):

> [!IMPORTANT]
> 1. **Scheme First:** All new compiler passes, AST/IR transformations, macro compilation, and higher-level library logic **must be written in idiomatic Scheme** (`src/compiler/*.scm`, `src/core/scheme/*.scm`, `src/extras/scheme/*.scm`). JavaScript under `src/` is permitted *only* for: the existing evaluator, value representations and whole-value host primitives (`String`, `Array`, `TypedArray`, `BigInt`, `Map`), [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js), `new Function` / save-and-resume plumbing, and host I/O or reflection. Every completed task must report `npm run audit:languages -- <base>` and cite the sanctioned category for any JS lines added.
> 2. **Transparent JS $\leftrightarrow$ Scheme Interoperability:** Plain JS callers must be able to invoke Scheme procedures as ordinary JS functions; JS reading a Scheme record or object field holding an integer must continue to see an unboxed JS `number` (not a box—decided 2026-11-28); exactness of integral `Flonum`s (`2.0`) and `js-opaque` identity must hold across boundaries.
> 3. **Full R7RS Semantics, Debuggability & CSP Fallback:** Multi-shot `call/cc`, `dynamic-wind`, `with-exception-handler`, `guard`, Chrome DevTools source maps + live closure deoptimization (`record-compiled-over!`), and graceful fallback to the interpreter under strict Content-Security-Policy (`new Function` forbidden) must remain 100% intact.
> 4. **Engine Rule & Public Calling Convention:** Chrome/V8 is the primary gate—no change that regresses a workload class on V8 ships. SpiderMonkey (Firefox) and JavaScriptCore (Safari) improvements are taken whenever V8-neutral. The public `$raw` calling convention keeps callee-side `arguments.length` checking (decided 2026-11-28); unchecked entries (`$fn$u`) are added *beside* `$raw` exclusively for statically verified known calls.

### Measurement & Verification Protocol for Implementers

- **Two side-by-side directory copies, A-B-B-A interleaved:** Never benchmark a branch in-place against a copy at a different filesystem path (path length alone shifted `fibc` by 20% in R142).
- **Five required checks per task:**
  1. `node run_tests_node.js` and headless Chrome browser suite (`http://localhost:8080/ui.html`).
  2. Construct-specific microbenchmarks in `benchmarks/run_codegen.js` (`npm run benchmark:codegen`)—write the group *before* implementing the optimization, timing both compiled and interpreted tiers.
  3. Canonical suite (`npm run benchmark:r7rs`)—must improve targeted benchmarks/classes and regress none.
  4. Tier & real-program suite (`node benchmarks/run_tier.js --set all`)—covers repository test scripts, the 22-library corpus, and synthetic page apps ([events.scm](file:///Users/mark/code/scheme-js-4/benchmarks/tier_programs/events.scm), [render.scm](file:///Users/mark/code/scheme-js-4/benchmarks/tier_programs/render.scm)).
  5. Compiler self-host (`npm run benchmark:self-host`) and language audit (`npm run audit:languages -- <base>`).
- **Documentation hygiene:** Update [compiler_plan.md](file:///Users/mark/code/scheme-js-4/docs/compiler_plan.md) before and after each task, append completed rows to [compiler_plan_completed.md](file:///Users/mark/code/scheme-js-4/docs/compiler_plan_completed.md), append walkthroughs to `CHANGES.md`, update [compiler_design.md](file:///Users/mark/code/scheme-js-4/docs/compiler_design.md) / [architecture.md](file:///Users/mark/code/scheme-js-4/docs/architecture.md) when cross-cutting designs move, and append to [compiler_findings.md](file:///Users/mark/code/scheme-js-4/docs/compiler_findings.md) *only* when an experiment falsifies a prior belief.

---

## 2. Diagnosis: The VM Floor, The Coupled-Ceiling Trap, and The Benchmark Blind Spot

### 2.1 Separating V8's Intrinsic Floor from Compiler-Recoverable Gaps

From the seventh stocktake ([stock-2026-11-29.md](file:///Users/mark/code/scheme-js-4/benchmarks/results/stock-2026-11-29.md)), comparing `sjs-ahead` against Chez Scheme 10.4, Racket CS 8.6, Gambit-C, Guile Hoot, and hand-written `plain-js`:

| Category | Representative Benchmarks (`sjs-ahead` vs. Chez) | Root Cause |
|---|---|---|
| **Ahead of or at parity with Chez** | `sum` (`0.45x`), `sumfp` (`0.21x`), `mbrot` (`0.18x`), `fibfp` (`0.60x`), `string` (`0.16x`), `bignum` (`0.89x`) | Tight unboxed loops (`emit-loop-copy!`), `$proc$d`, V8's C++/SIMD string & GMP-class `BigInt` primitives |
| **V8's intrinsic native floor (~1.5x–2.5x)** | `ack` (`5.0x` Chez, but `1.02x` `plain-js`), `fib` (`2.9x` Chez, `1.2x` `plain-js`), `tak` (`2.7x` Chez, `1.1x` `plain-js`) | V8 JS stack frame setup, interrupt checks, and 24–32-byte JS object headers vs. Chez's bump-pointer 16-byte pairs and zero-prologue register calls |
| **Compiler-recoverable general/list/call gaps (4x–14x)** | `compiler` (`13.7x`), `deriv` (`8.9x`), `lattice` (`7.7x`), `scheme` (`7.3x`), `peval` (`6.9x`), `conform` (`6.9x`), `matrix` (`6.3x`), `sboyer` (`5.9x`), `destruc` (`5.7x`), `nboyer` (`4.8x`), `sjscompiler` (`4.1x`) | Per-procedure compilation wall; un-inlined `cxr` & small helpers; `[fn]` array boxing on local `letrec`/`define` procedures; 7-statement call-site bloat preventing V8 inlining; `'()` global-cell lookup bug |
| **Compiler-recoverable numeric/float gaps (2.7x–9x)** | `ray` (`5.3x` Chez, `9.0x` Gambit-C), `simplex` (`4.9x`), `mbrotZ` (`3.0x` Chez, `2.1x` Hoot), `fft` (`2.7x`) | Missing inline `/`, unary `-`, `min`/`max`, `sqrt`, transcendentals; single-procedure `$proc$d` limit; per-iteration `Complex` boxing; `Flonum` `0.0` de-optimizing JS `PACKED_DOUBLE_ELEMENTS` arrays |
| **Dispatch, I/O & string representation outliers (16x–23x)** | `parsing` (`22.9x` Chez, `28.6x` Gambit-C), `read1` (`16.7x` Chez) | 42 un-contified lexer state closures + 66-way `if (===)` chains + `Array<string>` mutable `SchemeString` (`parsing`); character-by-character unbuffered port reads (`read1`) |
| **Continuation & trampoline outliers (10x–38x)** | `ctak` (`35.3x`), `fibc` (`37.5x`), `cpstak` (`9.9x` Chez, `3.5x` Hoot) | Full stack-unwinding `call/cc` + twin execution for upward escapes (`ctak`, `fibc`); 2 heap allocations per trampoline bounce (`cpstak`) |

### 2.2 Why Single-Lever Experiments Hit a False "Local Maximum" (The Coupled-Ceiling Trap)

In [compiler_assessment_2026-10-18.md](file:///Users/mark/code/scheme-js-4/docs/compiler_assessment_2026-10-18.md) and findings R153, R154, and Task 138 ([compiler_findings.md](file:///Users/mark/code/scheme-js-4/docs/compiler_findings.md)), individual closed-world optimizations were tested **one lever at a time** and appeared nearly flat:
- Raising V8's `--max-inlined-bytecode-size` alone (R154) yielded `+1.5%` to `-12%`.
- Direct calls to known globals/locals alone (R153, Task 138) yielded `1.00x–1.03x`.

**Why they failed in isolation:** those levers are **multiplicatively coupled** through V8 TurboFan's inlining and register-allocation heuristics:
1. Every non-tail call site in [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L2215-L2243) currently emits **7 statements (~55–70 bytes of Ignition bytecode)**: callee function check, `$RAW` lookup, `$stack.room = $d`, raw call, **`while ($r instanceof $TailCall)` trampoline loop**, and **`if ($r === $UNWIND) { R.reify(..., new $S0(...)); return $UNWIND; }`**.
2. Every callee prologue emits `arguments.length` check, optional `$fb.which` check, `$d = $stack.room - N`, and `if ($d < 0 ...) return $flush(...)`.
3. Because of that ~5x bytecode expansion, any Scheme procedure making 6–7 calls—even to 1-line helpers like `cadr` or `node-tag`—exceeds TurboFan's ~460-byte bytecode inlining budget. When R154 forced V8 to inline those unsimplified functions, TurboFan inlined dozens of `while (instanceof $TailCall)` loops and `new $S(...)` allocations into callers, blowing out SSA graph size and spilling hardware registers!
4. Conversely, testing direct calls *without* stripping `$TailCall` loops, `$UNWIND` handlers, `arguments.length`, and 1-line wrappers saved two pointer reads while leaving all the control-flow bloat intact.

Native Scheme compilers (Chez, Orbit, Gambit, Racket CS, Guile) succeed because **whole-unit compilation + `cp0` simplification + *Fixing Letrec* + effect-guided call stripping** happen *together before code generation*.

### 2.3 What Existing Benchmarks Miss Altogether

1. **Host/Runtime Interop Cliffs:** `obj.prop`, `obj.method(...)`, and `#{...}` compile to generic primitive calls into [interop.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/interop.js), collapsing all property/method accesses in an application onto **one megamorphic V8 lookup site** and deep-cloning JS arrays via `schemeToJsDeep`. DOM/Promise callbacks allocate two temporary JS arrays on every event. `define-class` routes construction and `this` through dynamic wrappers and `WeakMap` checks.
2. **Live-Tier (`sjs-tier`) Declines:** While `--build` compiles `guard`, `with-exception-handler`, `parameterize`, `dynamic-wind`, and `raise`, the default runtime tier ([tier.scm](file:///Users/mark/code/scheme-js-4/src/compiler/tier.scm), [driver.scm](file:///Users/mark/code/scheme-js-4/src/compiler/driver.scm#L104-L140)) **still declines every procedure naming them**, silently dropping real-world error-handled or parameterized procedures into the tree-walking interpreter (**80x–300x slower**).
3. **Idiomatic Modern Scheme Constructs:** Internal `define`s (boxed and un-contified), `letrec*` (still expanded via `set!`), `let-values` / `define-values` (7 heap allocations per bind!), `case-lambda` (variadic list dispatch), `(scheme lazy)` `delay-force` (currently **not tail-iterative / space-safe**!), cross-library `define-library` calls, `quasiquote` constant tails, and `O(N^2)` `syntactic-env` chains on macro-generated code.

### Target Compilation Pipeline Overview

```mermaid
flowchart TD
    A["1. Reader & Buffered Ports (reader.scm, string_port.js)"] --> B["2. Hygiene Expander (Contour-Rib/Hash syntactic-env, Quasiquote Sharing)"]
    B --> C["3. Core Form Normalization (Fixing Letrec, Multi-Entry case-lambda, Inline call-with-values)"]
    C --> D["4. Whole-Unit & Cross-Library cp0 (Constant/Copy Prop, cxr/Small Inlining, Combinator Fusion)"]
    D --> E["5. Control & Escape Passes (Dominator Contification, Static Escape call/cc, Lazy-Clone TRMC)"]
    E --> F["6. Interprocedural Effect & Type Specialization (TailCall/Unwind Bits, Raw-Double Workers, Complex Split)"]
    F --> G["7. JS Emission (Unchecked Known Calls, Site-Local Interop ICs, Switch/Range case, Late Twins)"]
```

---

## 3. Detailed Technical Designs by Subsystem

### Subsystem A: Immediate Runtime, Bug & Live-Tier Cliffs (Phase 1)

#### A1. Fix the `'()` (`null`) Global-Cell Trap & Eager Cell Resolution in Closed Units
- **Files:** [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js#L592-L602), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L1023-L1026), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L4965-L4991).
- **Problem:** Global reads emit `(C0.v ?? G0())`. Because Scheme's `'()` is represented as JavaScript `null`, JavaScript's nullish coalescing operator `??` triggers whenever a global variable legitimately holds `'()`! Every read of any `'()`-valued global (`unify-subst` in `nboyer`, `*world*` in `ray`, `*opnd-table*` and dozens of global lists in `compiler.scm`) re-executes `G0()` $\rightarrow$ `R.globalCell(E, name)` $\rightarrow$ `env.findEnv(name)`, walking the `Environment` `Map` chain on every single access.
- **Design:**
  1. Introduce a dedicated `export const UNRESOLVED_VALUE = Symbol('unresolved');` in [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js), with `UNRESOLVED = { v: UNRESOLVED_VALUE }`.
  2. For lazy cells (REPL / open units where forward references may not yet be bound), emit `(C0.v === $U ? G0() : C0.v)` where `const $U = R.UNRESOLVED_VALUE;`.
  3. For **closed units** (prebuilt libraries, AOT `--build` units after top-level binding registration, and `library-globals` whose bindings already exist in the target `Environment`), emit `const C0 = R.globalCell(E, "name");` **once in `make(R, E, K)`**, reducing every global read in the body to a single property load `C0.v` and eliminating `G0` closures from the unit's `Context` (preserving ARM64's $\le 29$-slot single-instruction context reach discovered in Task 168 / R188).
- **Language note:** `UNRESOLVED_VALUE` (2 lines in `runtime.js`); emitter changes in Scheme (`emit.scm`).

#### A2. Guard `storedToScheme` `WeakMap` Lookups Without Boxing Record Integers
- **Files:** [js_interop.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/js_interop.js#L315-L340), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L1980-L1981).
- **Problem & Prior Decision Context:** Inline record field reads emit `R.storedToScheme(rec, key, val)` because an integer-valued `Flonum` (`2.0`) stored on a JS object/record is unwrapped to JS `number` `2` and recorded in the `schemeFlonums` `WeakMap`. On 2026-11-28 ([compiler_plan.md](file:///Users/mark/code/scheme-js-4/docs/compiler_plan.md#L755-L759)), boxing `Flonum`s inside records was rejected so JS code reading a Scheme record continues to see plain JS numbers—leaving integer record reads at `8.1 ns` vs. `3.8 ns` for symbols due to `schemeFlonums.get(obj)` (`WeakMap` hash lookup) on every integer read.
- **Design:**
  1. Add a module-local boolean `let anyFlonumStored = false;` in [js_interop.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/js_interop.js), set to `true` inside `noteSchemeStore` **only** when `val instanceof Flonum && Number.isInteger(val.value)` actually inserts into `schemeFlonums`.
  2. In `storedToScheme(obj, prop, val)`:
     ```js
     if (typeof val === 'number') {
       if (!Number.isInteger(val)) return val;
       if (!anyFlonumStored) return Object.is(val, -0) ? new Flonum(-0) : val;
       // existing WeakMap check...
     }
     ```
  3. Furthermore, inspect [record.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/record.js): Scheme `record-constructor` and `record-modifier` store `Flonum` instances directly unless written via `js-set!`. With `!anyFlonumStored`, 99.9% of programs execute zero `WeakMap` lookups while preserving unboxed JS numbers on every record and object!

#### A3. Fix Space-Unsafe `delay-force` & Compact Promises in `(scheme lazy)`
- **Files:** [lazy.sld](file:///Users/mark/code/scheme-js-4/src/core/scheme/lazy.sld#L16-L30), [lazy.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/lazy.scm#L14-L49).
- **Problem (Correctness / Space-Safety + Speed):** Currently `(delay-force expr)` expands to `(cons (cons 'promise-tag #f) (lambda () (force expr)))`, and `force` evaluates `(let ((result ((cdr promise)))) ...)` in **non-tail position**. Forcing an iterative lazy stream (e.g., `stream-filter` skipping 100,000 items) pushes 100,000 stack frames and retains all intermediate promises in memory, violating R7RS §4.2.5 / SRFI 45 iterative space-safety. Each `delay` also allocates two `Cons` cells plus a closure.
- **Design (100% Scheme in `lazy.scm` / `lazy.sld`):**
  - Define a `define-record-type <promise>` holding a single mutable `box` pointing to a 2-field state `(done? . thunk-or-val)` (the standard R7RS §7.3 / SRFI 45 representation):
    - `(delay-force expr)` $\rightarrow$ `(make-promise-lazy (lambda () expr))` (note: thunk returns a *promise*, without calling `force` inside the thunk!).
    - `(delay expr)` $\rightarrow$ `(delay-force (make-promise-eager expr))`.
    - `force` runs an explicit tail-recursive loop: when `(not (promise-done? p))`, call `(let ((p* ((promise-value p)))) ...)`; if `(not (promise-done? p))`, copy `p*`'s state into `p`, relink `p*`'s box to `p`'s box, and tail-call `(force p)`!
  - Iterative streams now run in `O(1)` stack and `O(1)` heap space, and `promise?` becomes a single `instanceof` record predicate check.

#### A4. Unblock `guard`, `with-exception-handler`, `parameterize`, `dynamic-wind`, and `raise` in `sjs-tier`
- **Files:** [winds.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/winds.scm), [handlers.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/handlers.scm), [winders.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/winders.js), [driver.scm](file:///Users/mark/code/scheme-js-4/src/compiler/driver.scm#L104-L140), [tier.scm](file:///Users/mark/code/scheme-js-4/src/compiler/tier.scm).
- **Problem:** Tasks 106 and 108 implemented `dynamic-wind`, `parameterize`, `with-exception-handler`, `guard`, and `raise` in Scheme for `--build` (`sjs-ahead`), **but `sjs-tier` (the live compiler tier used by CLI runs, REPLs, and browser pages) still lists `control-globals` as uncompilable**! Any user or library procedure containing a single `(guard (e ...) ...)` or `(parameterize ((...)) ...)` is silently declined by `sjs-tier` and runs 80x–300x slower in the interpreter.
- **Design:**
  1. Share one canonical wind-stack and exception-handler stack per `Interpreter` / run context between the JS evaluator (`winders.js` / `frames.js`) and the compiled `(scheme-js winds)` / `(scheme-js handlers)` procedures (via tiny state-accessor primitives on the active `Context`).
  2. Remove `dynamic-wind`, `with-exception-handler`, `raise`, `raise-continuable`, `error`, and `parameterize` from `control-globals` in [ir.scm](file:///Users/mark/code/scheme-js-4/src/compiler/ir.scm) so `sjs-tier` compiles procedures mentioning them identically to `--build`.

---

### Subsystem B: Complete Primitive Inlining, Numeric Tower & Port/Text Fast Paths (Phase 2)

#### B1. Missing Core Numeric, Mutation, Bytevector & N-ary String Inlines
- **Files:** [inline.scm](file:///Users/mark/code/scheme-js-4/src/compiler/inline.scm), [numbers.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/numbers.scm#L42-L78), [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js).
- **Target Benchmarks & Workloads:** `ray`, `simplex`, `fft`, `nucleic`, `destruc`, `conform`, `bv2string`, [render.scm](file:///Users/mark/code/scheme-js-4/benchmarks/tier_programs/render.scm), [events.scm](file:///Users/mark/code/scheme-js-4/benchmarks/tier_programs/events.scm).
- **Additions to `inline.scm`:**
  1. **Division `/` and Unary `-`:**
     - Unary `(- x)`: `(typeof x === 'number' ? (x === 0 ? 0 : -x) : x instanceof R.Flonum ? new R.Flonum(-x.value) : R.neg(x))` (careful: `-0` cannot exist as an exact `number`, whereas `(- 0.0)` is `Flonum(-0)`!).
     - Binary `(/ a b)` and unary `(/ b)`: When either operand is an inexact float (`typeof === 'number' && !Number.isInteger` or `instanceof R.Flonum`), compute IEEE `aVal / bVal` inline and wrap via `R.inexactReal(...)`; when both are exact integers, call `R.divExact(a, b)` (returning exact integer if `a % b === 0`, else `Rational`).
  2. **`min` and `max` (2+ arguments):** Currently [numbers.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/numbers.scm#L42-L78) allocates *two* rest lists and recursively calls `apply m-max`! Inline 2-arg (and left-folded N-arg) `min`/`max` for `number`/`Flonum` operands, preserving R7RS exactness contagion (if either input is inexact, wrap integer result in `R.inexactReal`).
  3. **`(scheme inexact)` & Rounding/Predicates:** Inline `sqrt` (`x >= 0` real fast path via `R.inexactReal(Math.sqrt(v))`; negative falls back to complex `sqrt`), `sin`, `cos`, `tan`, `atan` (1 & 2 args), `exp`, `log`, `abs`, `floor`, `ceiling`, `truncate`, `round` (half-to-even), `inexact`, `exact`, `number?`, `real?`, `inexact?`, `exact?`, `eof-object?` (`x === R.EOF`).
  4. **Pair Mutators & Bytevectors:** Inline `set-car!`, `set-cdr!` (`p instanceof R.Cons ? (p.car = v, undefined) : ...`), `bytevector?` (`x instanceof Uint8Array`), `bytevector-length` (`bv.length`), `bytevector-u8-ref` (`bv[k]` with bounds check `(k >>> 0) < bv.length`), `bytevector-u8-set!` (`(v & 255) === v`).
  5. **N-ary `string-append` (3+ arguments):** Currently `inline.scm` only handles 2-argument `string-append`. Templating code ([render.scm](file:///Users/mark/code/scheme-js-4/benchmarks/tier_programs/render.scm#L90-L109)) uses 4–8 argument `string-append` constantly. Fold N-ary `string-append` inline into chained JS `+` (`s0 + s1 + s2 + ...`, extracting `.toString()` on `SchemeString`s), letting V8 construct `O(1)` `ConsString` ropes in C++.

#### B2. SRFI 151 Bitwise Inlining, Direct `%bit-set?`, & Tower Binary Slow-Path Helpers
- **Files:** [inline.scm](file:///Users/mark/code/scheme-js-4/src/compiler/inline.scm), [bitwise.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/bitwise.js), [bitwise.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/bitwise.scm#L83-L220), [rational.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/rational.js#L98-L135).
- **Design:**
  1. **Inline 32-bit SMI fast paths for SRFI 151:** Emit `((a | 0) === a && (b | 0) === b ? (a & b) : R.bitAnd2(a, b))` for 2-arg `bitwise-and`, `bitwise-ior`, `bitwise-xor`, unary `bitwise-not` (`(a | 0) === a ? ~a : R.bitNot(a)`), and bounded `arithmetic-shift` (`k` in `-31..30` when shift stays in 32-bit signed range).
  2. **Dedicated `%bit-set?` primitive:** Replace `(odd? (%arithmetic-shift i (- index)))` in [bitwise.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/bitwise.scm#L202-L205), which allocates a shifted `O(n)` `BigInt` on the heap just to inspect 1 bit! Test `(i & (1 << idx)) !== 0` for 32-bit, `high(i)` for 32–53-bit, and direct bit-test for `BigInt`.
  3. **Fixed 2-arg tower slow-path helpers (`R.add2`, `R.sub2`, `R.mul2`, `R.eq2`, `R.lt2`, `R.le2`, `R.gt2`, `R.ge2`):** Stop routing binary slow-path misses through variadic `(...args)` primitives in `math.js` (eliminating rest-array allocation on every `BigInt`, `Rational`, `Flonum`, or `Complex` operation).
  4. **Unboxed safe-integer `Rational` fast path:** Allow `Rational` in [rational.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/rational.js#L98-L135) to hold safe JS `number`s (`< 2^53`) for `numerator` and `denominator` (computing Euclidean GCD on doubles/SMIs with zero `BigInt` allocations), promoting to `BigInt` only when cross-products exceed $2^{53}$, plus an internal `Rational.raw(n, d, exact)` constructor when arguments are already coprime.

#### B3. Buffered Port Scanning, `Uint16Array` `SchemeString`, `Char` Factory, SRFI 152, & Rapid `case` Dispatch
- **Files:** [string_port.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/io/string_port.js), [file_port.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/io/file_port.js), [reader.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/reader.scm#L134-L209), [string_class.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/string_class.js), [char_class.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/char_class.js), [string_lib.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/string_lib.scm), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm).
- **Target Benchmarks & Workloads:** `read1` (16.7x Chez), `parsing` (22.9x Chez), `sjscompiler`, text/JSON/HTML apps.
- **Design:**
  1. **Port Buffer Window for `reader.scm` (`read1`):** `StringInputPort` and `FileInputPort` *already* hold decoded JS strings in memory (`this._string`, `this._pos`), yet `(read port)` falls off the fast `%string-skip-any` / `%string-find-any` path in [reader.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/reader.scm#L134-L209) onto character-by-character `read-char` + `open-output-string` per token! Expose 3 tiny primitives (`%port-buffer-string`, `%port-buffer-pos`, `%port-buffer-advance!`) returning `#f` on custom/unbuffered ports so `reader.scm` runs its bulk string scanners on buffered ports too (~8x–12x speedup on `read1` and faster source loading).
  2. **`Uint16Array` Mutable BMP `SchemeString` + `ASCII_CHARS` Factory (`parsing`):**
     - In [string_class.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/string_class.js#L49-L140), mutating a BMP string currently splits it into an `Array` of 1-char strings and calls `String.fromCodePoint` on every `string-set!`. Back BMP mutated strings with a `Uint16Array` (`u16[i] = cp`), falling back to code-point `Int32Array` only if an astral character (`cp > 0xFFFF`) is present or inserted. Inline `string-length`, `string-ref`, and `string-set!` in `inline.scm`.
     - In [char_class.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/char_class.js#L26-L40), `new Char(cp)` uses `return ASCII_CHARS[cp]` inside a `constructor`—a notorious V8 anti-pattern (returning an existing object from `new` allocates `this` or hits a slow stub). Export `makeChar(cp)` (`cp < 128 ? ASCII_CHARS[cp] : new Char(cp)`) and call it everywhere instead of `new Char`.
  3. **SRFI 152 Host String Fast Paths:** In [string_lib.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/string_lib.scm), delegate full-string / unshared `string-contains`, `string-prefix?`, `string-suffix?`, `string-split` / `string-tokenize` (common delimiters), and `string-join` to thin JS `String.prototype` primitives (`indexOf`, `startsWith`, `endsWith`, `join`).
  4. **Compile `case` to JS `switch` and Contiguous Ranges (Clinger, *Rapid Case Dispatch in Scheme*, Scheme Workshop 2006):**
     - Recognize `eqv?` chains over a bound variable in `ir.scm` / `emit.scm` (or lower `case` to a `case` IR node):
       - **Character clauses** (`parsing.scm`'s 66-char lexer): extract `$cp = key instanceof R.Char ? key.codePoint : -1;` once, collapse contiguous ranges (`#\a..#\z` $\rightarrow$ `97 <= $cp && $cp <= 122`), and emit a JS `switch ($cp)` jump table for discrete characters.
       - **Symbol / Safe-Integer clauses**: emit JS `switch (key)` when $\ge 4$ datums are present.

---

### Subsystem C: First-Class JS Interop, Callbacks, `define-class`, Async & SRFI 125 (Phase 3)

#### C1. Site-Local Inline `js-ref` (`.prop`), `js-set!`, `js-invoke`, `js-obj` (`#{...}`), `js-new` & Copy-on-Write `schemeToJsDeep`
- **Files:** [interop.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/interop.js), [js_interop.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/js_interop.js#L118-L161), [inline.scm](file:///Users/mark/code/scheme-js-4/src/compiler/inline.scm), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm).
- **Problem:** Routing every `obj.prop`, `(set! obj.prop v)`, and `obj.method(x)` through the single `obj[prop]` / `obj[method]` expressions inside [interop.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/interop.js#L80-L140) turns those sites **megamorphic** across the entire application, allocates rest/mapped arrays, and calls `schemeToJsDeep`—which unconditionally clones every JS `Array` via `val.map(...)`. Meanwhile `(js-obj 'a 1 'b 2)` loops dynamically over `...args`, defeating V8 Hidden Class literal boilerplates.
- **Design:**
  1. **Inline literal-identifier `js-ref` and `js-set!` in `inline.scm`:**
     - `(js-ref obj "prop")` (valid JS identifier) $\rightarrow$ `R.storedToScheme($obj, "prop", $obj.prop)` (throwing `SchemeError` via a cold helper if `$obj == null`). Each Scheme expression now owns its own **monomorphic V8 Inline Cache (IC)**!
     - `(js-set! obj "prop" val)` $\rightarrow$ `($obj.prop = R.storable($val), R.noteStore($obj, "prop", $val), undefined)`.
     - Inline `js-null?` (`x === null`), `js-undefined?` (`x === undefined`), and `js-typeof`.
  2. **Inline literal-method `js-invoke` and `js-new`:**
     - Emit a site-local method lookup `const $fn = $obj.method;` so V8 caches the prototype method per call site. If `R.takesScheme($fn)` is false (standard DOM/JS host method), invoke `$obj.method($a0, $a1)` directly with fixed arguments under `suspendFlush`/`restoreFlush` (no `...args` rest array, no `func.apply`!).
  3. **Compile `js-obj` (`#{...}`) with literal symbol/string keys to JS Object Literals:**
     - `(js-obj 'class c 'id n)` $\rightarrow$ `({ class: R.storable($c), id: R.storable($n) })`. V8 allocates a pre-transitioned boilerplate Hidden Class in one instruction.
  4. **Make `schemeToJsDeep` Copy-on-Write on JS `Array`s ([js_interop.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/js_interop.js#L130-L138)):**
     - Scan elements; allocate a new `Array` *only* starting at the first index `i` where `schemeToJsDeep(arr[i]) !== arr[i]`. Passing a 10,000-number JS array or typed data buffer to a JS library drops from `O(n)` allocation to zero allocations when clean, and add shallow scalar fast checks (`typeof v === 'number' || typeof v === 'string' || typeof v === 'boolean'`).

#### C2. Zero-Allocation Fixed-Arity JS $\rightarrow$ Scheme Callback Wrappers
- **Files:** [values.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/values.js#L160-L245), [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js).
- **Problem:** `facingFunction` / `createCompiledProcedure` wraps every compiled procedure in `(...jsArgs) => ...`, allocating a `jsArgs` rest array and a `fitToParameters` array on every DOM event (`mousemove`), `requestAnimationFrame`, `Array.prototype.map`, or Promise `.then`.
- **Design:** Per `fitToParameters` in [values.js](file:///Users/mark/code/scheme-js-4/src/core/interpreter/values.js#L120-L140), JavaScript callers intentionally get JS argument-fitting semantics (extra arguments such as `index, array` in `Array.prototype.map` are dropped, and omitted parameters receive `undefined`). When `!hasRest` and `arity` is `0`, `1`, `2`, or `3` (covering >98% of JS callbacks), generate a fixed-parameter JS function (`() => ...`, `(a0) => ...`, `(a0, a1) => ...`, `(a0, a1, a2) => ...`) instead of `(...jsArgs) => ...`:
  ```js
  // Example for arity === 1, !hasRest:
  (a0) => {
    const s0 = jsToScheme(a0);
    // openCompiledSegment + raw(s0) + fast scalar return check
  }
  ```
  JavaScript's own parameter binding implements `fitToParameters` for free—eliminating `...jsArgs` rest allocation, `new Array(required)` copying, and `jsArgs.map(jsToScheme)` on every event, frame, or `.map` iteration!

#### C3. Native ES6 `class` Codegen for `define-class` & Syntactic Closed-World Records
- **Files:** [class.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/class.js), [macros.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/macros.scm#L226-L381), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm).
- **Design:**
  1. **Syntactic `define-record-type` recognition in whole units:** Currently AOT (`--build`) and local `define-record-type` forms (`gcbench`) miss inline record specialization because `driver.scm` inspects already-evaluated live globals. Recognize `(define-record-type T ...)` syntactically during unit lowering so AOT and local records emit direct `new $T(f0, f1)` and `$r instanceof $T ? $r.f0 : ...` without dynamic `$READS`/`$RTYPE` guard checks.
  2. **Direct `$self` receiver parameter for `define-class` methods:** Give compiled class methods a dedicated `$self` first parameter on a method entry `$m$method($self, a, b)` so ES6 prototype stubs (`method(a, b) { ... }`) pass `this` in a register instead of pushing/reading `R.thisAt` / `R.thisOf`, and replace `Wrapper` `Reflect.construct` indirection where possible.

#### C4. Compiler-Lowered `async-lambda` (General `await` + Native JS `async` Fast Path)
- **Files:** [promise.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/promise.scm), [promise.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/promise.js).
- **Problem:** `async-lambda` in [promise.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/promise.scm#L36-L69) only handles top-level `(let ((v (await e))) ...)` patterns (failing on `await` inside `if`, `cond`, loops, or nested calls) and wraps non-`let` statements in `(js-promise-then (js-promise-resolve expr) (lambda (_) ...))`, adding unnecessary microtask ticks and closure allocations.
- **Design:**
  1. Write a general Scheme ANF normalizer for `async-lambda` that lifts arbitrary nested `(await expr)` occurrences into sequential `let`-bindings and transforms `if`/`cond` branches and tail loops cleanly into `js-promise-then` continuations without extra `Promise.resolve` ticks on synchronous expressions.
  2. **Compiler fast path:** When an `async-lambda` body contains no `call/cc` capture across an `await` and no `TailCall` bounce across `await`, emit a native JS `async function` using native `await`—leveraging V8's C++ `JSAsyncFunctionObject` generator frames and preserving native Chrome DevTools async stack traces.

#### C5. SRFI 125 Hash-Table Monomorphic Fast Paths
- **Files:** [hash_table.scm](file:///Users/mark/code/scheme-js-4/src/extras/scheme/hash_table.scm), [hash_table.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/hash_table.js).
- **Design:**
  1. Specialize `hash-table-ref/default` and `hash-table-set!` so they avoid allocating an `. optional` rest list on every lookup, and inline `%hash-store-ref` / `%hash-store-set!` for `eq` / `symbol` / `string` stores (`store.direct.get(key)`).
  2. For `equal?` tables (`table-kind = general` with `default-hash` and `equal?`), fast-path atomic keys (symbols, numbers, strings, booleans, chars) directly into the native `eqv`/`string` `Map` without computing FNV-1a in Scheme or consing bucket chains, reserving hashed `Cons` buckets strictly for compound keys (pairs, vectors, bytevectors, records).

---

### Subsystem D: Idiomatic Scheme Forms, Expander Scaling & Symbolic Computing (Phase 4)

#### D1. Unified *"Fixing Letrec"* Across `letrec`, `letrec*`, and Internal `define`s
- **Files:** [macros.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/macros.scm#L95-L110), [expander.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/expander.scm#L836-L995), [ir.scm](file:///Users/mark/code/scheme-js-4/src/compiler/ir.scm#L869-L921), [lift.scm](file:///Users/mark/code/scheme-js-4/src/compiler/lift.scm#L250-L332).
- **Reference:** Waddell, Sarkar & Dybvig, *"Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct"*, JFP 2005.
- **Problem:**
  - `letrec*` ([macros.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/macros.scm#L95-L110)) still expands via `syntax-rules` into `(let ((var 'undefined) ...) (set! var init) ...)`, marking every `letrec*` binding as mutated (`assigned-locals`), heap-boxing it in `[val]`, and destroying `ir-callable?` and contification!
  - Internal `define`s ([lift.scm](file:///Users/mark/code/scheme-js-4/src/compiler/lift.scm#L310-L316)) box *every* internal definition referenced by any nested lambda (even self-recursion `(define (loop i) ... (loop (+ i 1)))`!), never contify internal `define` loops, and box every procedure in `nboyer.scm`, `sboyer.scm`, and `earley.scm` (whose entire bodies sit inside `(let () (define ...) ...)`!).
- **Design (100% Scheme):**
  1. Make `letrec*` a core form in `expander.scm` and normalize internal `define` prefixes in `lambda`/`let` bodies to `letrec*` (per R7RS §5.3.2), alpha-renaming internal definitions properly just like `let`/`letrec` locals.
  2. Implement the *Fixing Letrec* dependency-SCC transformation over `letrec` / `letrec*`:
     - **Unassigned non-recursive simple/complex bindings** that do not depend on later bindings become ordinary sequential `let` bindings (unboxed, eligible for constant propagation and raw-double unboxing!).
     - **Unassigned `lambda` SCCs (`fix` groups)** never mutate after creation:
       - Single/mutual tail-only groups feed directly into contification (`inline-loop?` / Subsystem F1)—so internal `(define (loop i) ...)` compiles to the exact same unboxed JS `while` loop as `(let loop ((i 0)) ...)`!
       - Escaping/non-tail unassigned `lambda` groups inside a top-level `(let () ...)` thunk (`nboyer`, `sboyer`) hoist to unit-level functions with **zero `[0]` array boxes**; nested groups share a single closure-environment record rather than `N` separate 1-element `[fn]` arrays.
     - Only genuinely `set!`-mutated variables or recursive value cycles keep `[undefined]` boxes.

#### D2. Zero-Allocation Multiple Return Values (`let-values`, `define-values`, `call-with-values`)
- **Files:** [control.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/control.scm#L79-L169), [ir.scm](file:///Users/mark/code/scheme-js-4/src/compiler/ir.scm#L1012-L1039), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm), [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js).
- **Reference:** Ashley & Dybvig, *"An Efficient Implementation of Multiple Return Values in Scheme"*, LFP 1994.
- **Problem:** `(let-values (((q r) (floor/ x y))) ...)` currently lowers to `(%apply consumer (%values->list (producer)))`, allocating **two closures, a `Values` object, a `Cons` list, and a JS `Array`**, plus calling `state-calls-unknown!`.
- **Design:**
  1. **Direct producer/consumer beta-reduction in `ir.scm`:** When `call-with-values` has `(lambda () prod)` and `(lambda (v1 ... vk) body)` (every `let-values`, `let*-values`, and fixed `define-values`!), lower `prod` directly without closures and without tainting `state-calls-unknown!`.
  2. **Compile-time `values` / primitive fusion:** When `prod`'s tail expression(s) are `(values e1 ... ek)` or an inlineable multi-value primitive (`floor/`, `truncate/`, `exact-integer-sqrt`), bind `v1 = e1 ... vk = ek` directly in JS locals (`0` heap allocations!).
  3. **Register-passed multiple values at runtime (`R.MV`):** Replace `new Values([...])` allocation on compiled `values` returns (for 0 or 2..8 values) with a singleton sentinel `R.MV` and preallocated registers `R.mvCount`, `R.mv0`..`R.mv7` on `runtime.js` (materializing a `Values` object only if a continuation unwinds/saves across a multi-value return). Unpack `R.MV` inline at `call-with-values` sites in 3 register reads.

#### D3. First-Class Multi-Entry `case-lambda` & Fast Inline `$apply`
- **Files:** [case_lambda.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/case_lambda.scm), [ir.scm](file:///Users/mark/code/scheme-js-4/src/compiler/ir.scm), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm), [apply.js](file:///Users/mark/code/scheme-js-4/src/core/primitives/apply.js).
- **Design:**
  1. Lower `(case-lambda ((x) ...) ((x y) ...) ((x y z) ...))` as a core `case-lambda` IR node emitting a fast arity `switch (arguments.length)` on `$raw` **plus** direct clause functions `$fn$1(x)`, `$fn$2(x, y)`, `$fn$3(x, y, z)`. Any known-arity call—especially self-delegation `(f x)` $\rightarrow$ `(f x 0 (string-length x))`—jumps straight to `$fn$3` with zero dispatch or rest-list checks.
  2. Add an inline/runtime helper `R.applyFast(fn, prefix..., list)` that unrolls proper `Cons` lists of length 0–4 directly into `raw(...)` calls without allocating an intermediate `toArray(list)` JS `Array`.

#### D4. Symbolic Scheme: `quasiquote` Constant Sharing, Partial-Evaluated `equal?`, & Decision-Tree `match`
- **Files:** [expander.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/expander.scm#L1109-L1200), [inline.scm](file:///Users/mark/code/scheme-js-4/src/compiler/inline.scm), new `(scheme-js match)` / SRFI 241 library.
- **Design:**
  1. **`quasiquote` constant subtree & tail sharing (`expander.scm`):** In `quasi` / `quasi-list`, whenever a subtemplate or remaining list tail has zero active `unquote`/`unquote-splicing` at `depth = 0`, emit `(list 'lit (syntax->datum sub))` instead of nested `cons`/`list`/`vector` calls. `` `(call ,fn (x y)) `` pulls `'(x y)` from the constant pool `K[i]` with zero runtime `Cons` allocations (valid per R7RS §4.2.8).
  2. **Compile-time specialization of `equal?`, `member`, `memv`, `assoc`, `assv` (`inline.scm`):** Unfold `(equal? x 'datum)` when `'datum` is an acyclic literal ($\le 12$ nodes) into inline `===`, `string=?`, and `instanceof R.Cons` checks; unfold `(member x '(...))` / `(memv x '(...))` on short literal lists ($\le 8$ items) into chained inline equality tests.
  3. **Decision-tree pattern matcher library:** Ship a standard `match` library compiled via **Maranget (2008) decision trees** (*"Compiling Pattern Matching to Good Decision Trees"*, ML Workshop 2008), binding each inspected path once and emitting `case` over tags/symbols.

#### D5. Macro-Scale Expander & Liveness Scaling
- **Files:** [expander.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/expander.scm#L99-L179), [syntax_rules.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/syntax_rules.scm#L71-L96), [liveness.scm](file:///Users/mark/code/scheme-js-4/src/compiler/liveness.scm).
- **Design:**
  1. **Contour-Rib / `HashStore` `syntactic-env`:** Replace `env-extend-all`'s `N`-deep chain of 1-binding `syntactic-env` records with **one `syntactic-env` record per lexical contour** (`lambda`, `let`, `letrec`). Store $\le 12$ bindings as an alist rib; above 12 bindings, index by `(identifier-name id)` (`Symbol`) in `%make-hash-store 'eq`, eliminating `O(N^2)` variable lookup on macro-generated procedures.
  2. **Pre-compiled `syntax-rules` clauses:** Compile pattern/template clauses once when `syntax-rules-transformer` is constructed (pre-identifying constant un-substituted subtemplates and ellipsis variables, and skipping `%reregister-library!` when the active registry is unchanged).
  3. **Multi-word fixnum liveness bitsets above 53 locals (`liveness.scm`):** Keep plain unboxed safe integers for procedures with $\le 53$ locals, and switch to a small Scheme vector of 30-bit fixnums above 53 locals so SRFI 151 `bitwise-ior` never allocates heap `BigInt`s during compilation ([bitwise.js](file:///Users/mark/code/scheme-js-4/src/extras/primitives/bitwise.js#L134-L136)).

---

### Subsystem E: The Core Compiler Leap — Whole-Unit Compilation, `cp0`, Cross-Library Summaries & Effect-Guided Call Specialization (Phase 5)

> [!WARNING]
> **Critical Implementation Rule (Lesson of R153 & R154):** Do **not** evaluate E1, E2, E3, or E4 in isolation on the canonical benchmark suite and discard one because its standalone delta looks small! Direct calls (Task 119), non-capturing call-site stripping (Task 120), `cp0` inlining (Task 121), and closed-library units (Task 122) are **multiplicatively coupled**: `cp0` eliminates tiny wrapper calls (`cxr`, accessors), effect stripping shrinks every remaining call site from ~65 bytes of bytecode to ~12 bytes, and only *then* do medium-sized Scheme procedures drop below V8 TurboFan's ~460-byte inlining cliff without register-spilling CFG bloat. Build E1 $\rightarrow$ E2 $\rightarrow$ E4 as one staged arc and measure the combined gate.

#### E1. Whole-Unit Compilation (Closed Libraries, `--build`, and Batched `sjs-tier` Units)
- **Files:** [ahead.scm](file:///Users/mark/code/scheme-js-4/scripts/lib/ahead.scm), [driver.scm](file:///Users/mark/code/scheme-js-4/src/compiler/driver.scm), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm), [tier.scm](file:///Users/mark/code/scheme-js-4/src/compiler/tier.scm), [prebuilt.js](file:///Users/mark/code/scheme-js-4/src/compiler/prebuilt.js).
- **Design:**
  1. Compile all compilable top-level definitions of a closed R7RS library or closed import-headed program together in **one shared JS module factory** `(R, E, K) => { ... }` sharing one constant pool `K`, one global-cell header, and mutual lexical visibility of all unit procedures (`$f$raw`, `$f$u`, `$f$d`), while still registering each exported/top-level procedure individually for DevTools source maps and `record-compiled-over!` debugger fallback!
  2. **Batched `new Function` in `sjs-tier`:** When a user file or non-prebuilt library finishes loading (or when multiple procedures become due together), batch-compile its eligible definitions in a single `new Function` call—cutting V8 C++ parser/Ignition overhead, shrinking `Script` metadata in V8, and giving Chrome DevTools one clean script per library/file instead of dozens of tiny per-procedure scripts.

#### E2. Online `cp0` Optimizer & Higher-Order Combinator Fusion
- **Files:** New `src/compiler/cp0.scm` (wired into `compiler.sld` & `driver.scm`; subsumes Tasks 121 & 172).
- **References:** Waddell & Dybvig, *"Fast and Effective Procedure Inlining"*, ICFP 1997; Flatt, *"Rebuilding Racket on Chez Scheme"* (`schemify`), ICFP 2019.
- **Design (100% Scheme over IR):**
  1. **Single-pass online simplifier with fuel/size budget:**
     - Propagates immutable unit-level constants, copies, and type/truthiness facts (`(if (pair? x) ...)`).
     - Inlines small deterministic procedures within a strict AST node budget ($\le 15$ IR nodes—covering **all 28 `cxr` procedures** `caar`..`cddddr` in [cxr.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/cxr.scm), record/AST wrappers, predicate aliases, and single-call helpers in `compiler.scm`, `peval.scm`, `sjscompiler`).
     - Respects V8's bytecode cliff: never inline large recursive bodies unless call-site specialization eliminates a `lambda` allocation or folds a branch!
  2. **Higher-order combinator specialization:** When `map`, `for-each`, `string-for-each`, `vector-for-each`, `vector-map`, or SRFI 1 `fold`, `filter`, `filter-map`, `any`, `every`, `find`, `count` is called with a literal `(lambda ...)` (or small known unit procedure) on 1 or 2 sequence arguments, expand to an inline loop at the call site (using Task 173/176's continuation-safe loop shape or Subsystem F3's Lazy-Clone TRMC) and beta-reduce the `lambda` body in place—eliminating closure allocation and indirect per-element calls (`deriv`, `sjscompiler`, `peval`, `lattice`, `render.scm`).

#### E3. Cross-Library Export Summaries (`define-library` Optimization Metadata)
- **Files:** [driver.scm](file:///Users/mark/code/scheme-js-4/src/compiler/driver.scm), [prebuilt.js](file:///Users/mark/code/scheme-js-4/src/compiler/prebuilt.js), [library_system.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/library_system.scm) (subsumes Task 122).
- **Design:** Because [expander.scm](file:///Users/mark/code/scheme-js-4/src/core/scheme/expander.scm#L1031-L1050) enforces R7RS §5.6.1 import immutability on closed units, attach a compact summary table to each compiled library:
  - Small-IR unfolding ASTs for exports $\le 15$ nodes (so `(scheme cxr)`, `(srfi 1)` combinators, and user library ADT accessors inline across `(import ...)` boundaries!).
  - Exported record-type descriptors (for cross-library inline `instanceof` / field access).
  - Fixed arities and two-bit effect summaries (`can-return-tailcall?`, `can-unwind?`).
  - Guarded by the existing `--debug-system` / debugger-active check so live breakpoints inside library procedures still deoptimize cleanly when debugging is turned on.

#### E4. Two-Bit Interprocedural Effect Analysis & Unchecked Known-Call Entries (`$fn$u`)
- **Files:** New `src/compiler/effects.scm` + [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L2215-L2243) (subsumes Tasks 119 & 120).
- **Design:**
  1. Compute two least fixed points over the unit's call graph (seeded with imported library summaries from E3):
     - **`can-return-tailcall?(f)`**: `false` iff every tail expression of `f` is a non-call value, an inlined primitive, a self/contified loop jump, or a direct call to a known `g` with `can-return-tailcall?(g) == false`. *(Note: stack-room exhaustion returns `$UNWIND`, not `TailCall`, so stack overflow never violates this!)*
     - **`can-unwind?(f)`**: `false` iff `f` contains no `capture` (`call/cc`), makes no unknown calls, and has bounded call depth (e.g., leaf/loop procedures like `assq`, `memq`, `length`, `mag`, `minroot` that decrement no stack room or check stack room at entry before pure loops).
  2. **Emit unchecked entry `$fn$u(p0, p1, ..., $d)`** for known intra-unit procedures (keeping `$fn$raw` unchanged for external/unknown callers!):
     - Skips `arguments.length` check (eliminating SpiderMonkey's `ArgumentsObject` allocation on known calls too—R184!), skips `typeof !== 'function'` and `$RAW` lookup, passes `$d - 1` in a parameter register instead of writing/reading `$stack.room` memory on every call, and when `!Debugger.active` (single boolean check or deopt hook), runs straight into the body.
  3. **Strip call sites in `emit.scm`:**
     - If `!can-return-tailcall?(callee)`: **omit `while ($r instanceof $TailCall) { ... }`**.
     - If `!can-unwind?(callee)`: **omit `if ($r === $UNWIND) { R.reify(...); return $UNWIND; }`**, omit liveness spill variables for that site, and if no site in `caller` can unwind, omit `caller`'s `$S` frame classes and resumable twin completely!
     - A non-tail call to a known leaf/loop helper shrinks from 7 statements (~65 bytes) to **`const $t1 = $helper$u($x, $y, $d - 1);`** (~10 bytes), unlocking V8 TurboFan inlining across the entire program!

---

### Subsystem F: Advanced Control, Allocation & Numeric Unboxing Passes (Phase 6)

#### F1. Dominator-Based Mutual Contification
- **Files:** New `src/compiler/contify.scm` + [ir.scm](file:///Users/mark/code/scheme-js-4/src/compiler/ir.scm#L549-L564) + [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm).
- **Reference:** Fluet & Weeks, *"Contification Using Dominators"*, ICFP 2001; Kranz et al., *ORBIT*, 1986.
- **Target Benchmarks & Workloads:** `parsing` (22.9x Chez — 42 mutually recursive `state0`..`state41` lexer procedures!), state-machine lexers/parsers, finite automata, CPS-written user code.
- **Design:** Generalize `inline-loop?` from single-procedure `letrec` loops to **arbitrary mutually recursive local procedure groups (`fix` SCCs)** where every call to every member of the SCC is a non-escaping call sharing a single return continuation (either tail of the enclosing procedure, or returning to one dominator join point as in Task 149):
  - Compile the entire SCC inside the enclosing procedure as a `for (;;)` + `switch ($state)` dispatcher (with parameters assigned to local JS variables before `$state = k; continue;`), and as state blocks in the resumable twin.
  - On `parsing.scm`, all 42 lexer states collapse into one zero-allocation JS `switch` loop—eliminating ~60 array boxes and ~60 closure allocations per `parse-string` call!

#### F2. Interprocedural Static Escape Analysis for `call/cc` (`EscapeToken` Native `try`/`catch`)
- **Files:** `src/compiler/effects.scm` (or `escape.scm`), [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm), [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js).
- **Target Benchmarks & Workloads:** `ctak` (35.3x Chez), `fibc` (37.5x Chez), `ir.scm`'s own `lower-top-lambda` abort continuation ([ir.scm](file:///Users/mark/code/scheme-js-4/src/compiler/ir.scm#L1459)), `guard` exits, backtracking search escapes.
- **Why Task 37(b) missed this earlier:** Task 37(b) only checked *intraprocedural syntactic* `(call/cc (lambda (k) ...))` where `k` never left the lambda, missing `ctak` and `fibc` where `k` is passed downward as an argument to `ctak-aux` ([ctak.scm](file:///Users/mark/code/scheme-js-4/benchmarks/r7rs/src/ctak.scm#L5-L21)).
- **Design:**
  - Mark a continuation parameter `k` **non-escaping (upward-only)** if within the unit `k` is only ever called in operator position `(k val)` or passed into parameter slot `i` of a known unit procedure whose slot `i` is itself upward-only (never stored in data, never returned, never captured by an escaping closure).
  - Emit upward-only `(call/cc (lambda (k) body))` as:
    ```js
    const $esc = R.openEscape(E); // saves current windList depth, active = true
    try {
      return ...; // k is lightweight fn: (v) => R.fireEscape($esc, v)
    } catch ($e) {
      if ($e === $esc) return $esc.value;
      throw $e;
    } finally {
      $esc.active = false;
    }
    ```
  - If `fireEscape` sees `$esc.active === false` (impossible when static analysis succeeded, kept as safety belt), it throws an error; if `windList` changed between `openEscape` and `fireEscape` (`dynamic-wind` `after` thunks), `fireEscape` runs the intervening `after` thunks before throwing `$esc`!
  - **Payoff:** Untaken `call/cc` (`lower-top-lambda`, `guard`) drops from a full stack-unwinding `R.capture` to **~2 ns**; taken escapes (`ctak`, `fibc`) execute **zero `$S` frame allocations and zero `switch ($pc)` twin resumes**. *(Note per Task 151: benchmark without Puppeteer `Runtime` domain attached.)*

#### F3. Novel Technique — Continuation-Safe Lazy-Clone Tail Modulo Cons (TRMC), Zero-Alloc Trampoline & Zero-Property Closures
- **Files:** `src/compiler/trmc.scm`, [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm), [runtime.js](file:///Users/mark/code/scheme-js-4/src/compiler/runtime.js).
- **References:** Bour, Basile & Scherer, *"Tail Modulo Cons"*, JFP 2021 — adapted novely to Convention B's explicit `$UNWIND` protocol.
- **Design:**
  1. **Continuation-Safe Lazy-Clone TRMC (`nboyer`, `sboyer`, `compiler`, `sjscompiler`, `map`):**
     - Recognize self-recursive functions whose recursive step is `(cons <head> (<self> <args>...))` (such as `nboyer`'s `rewrite-args` and `apply-subst-lst`, `compiler.scm`'s `merge`/`split`/`set-map`, and `list-copy`/`map`).
     - Transform into a single-pass loop appending `const $cell = new R.Cons($head, null); $tail.cdr = $cell; $tail = $cell;`:
       - **Case 1 (`!can-unwind?(<head>)`):** Unconditionally sound! Runs in **1 pass, `N` allocations (instead of `2N` for reverse+reverse), and `O(1)` stack**!
       - **Case 2 (`can-unwind?(<head>)`, e.g. `map` with unknown `f`):** On the normal path where `$head !== $UNWIND`, runs in **1 pass with `N` allocations**! Inside the `if ($head === $UNWIND)` handler, save `$accHead` and `$tail` in the `$S` frame; if a captured continuation ever resumes that frame, the twin **clones the prefix `$accHead .. $tail`** on entry before continuing—preserving 100% R7RS multi-shot continuation purity (passing all Task 176 multi-return `map` tests!) at zero cost when continuations aren't captured!
  2. **Zero-Allocation Trampoline Registers (`cpstak`):**
     - Replace `return new TailCall(fn, [a0, a1, a2])` (2 heap allocations per stack-budget bounce) with preallocated registers on `R` (`R.tcFn = fn; R.tcArity = 3; R.tc0 = a0; R.tc1 = a1; R.tc2 = a2; return R.TAIL_SENTINEL;`) for arities $0..6$, falling back to an array only for $\ge 7$ arguments.
  3. **Named Arrow Closures & Prototype-Inherited Marks:**
     - Emit nested closures without `this` or `arguments` needs using named arrow syntax (`const $fn = { [name]: ($a) => { ... } }[name]`, or clean function expressions where V8 prefers) and evaluate moving `$RAW` / `$PRIM` defaults to a shared prototype/descriptor where possible to avoid per-closure out-of-object `PropertyArray` allocation ([emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L4793-L4796)).

#### F4. Multi-Procedure `$proc$d` Float Unboxing, Complex Scalar Split & Float Vectors
- **Files:** [emit.scm](file:///Users/mark/code/scheme-js-4/src/compiler/emit.scm#L3968-L4261), `cp0.scm` / `effects.scm`.
- **Target Benchmarks & Workloads:** `ray` (5.3x Chez / 9.0x Gambit-C), `mbrotZ` (3.0x Chez), `simplex` (4.9x Chez), `fft` (2.7x Chez), plus Task 171 (JavaScriptCore `fft`/`simplex` regression check).
- **Design:**
  1. **Cross-procedure `$proc$d` inside whole units:** Extend `raw-double-function` (`$proc$d`) from single self-recursive leaf functions (`fibfp`) to any unit-internal procedure whose parameters/returns in known call sites are unboxed doubles (`sq`, `mag`, `unit-vector`, `distance`, `minroot` in [ray.scm](file:///Users/mark/code/scheme-js-4/benchmarks/r7rs/src/ray.scm)), expanding `double-operators` to include `/`, unary `-`, `sqrt`, `abs`, `min`, `max`, `sin`, `cos`, `atan`, `exp`, `log`.
  2. **Complex scalar replacement in `emit-loop-copy!` (`mbrotZ`):** Split loop variables initialized and updated exclusively by inexact complex `+`, `-`, `*`, `/`, `make-rectangular`, `real-part`, `imag-part` into pairs of raw `double` JS locals `($z_re, $z_im)`, eliminating the two `new Complex(...)` allocations per inner loop iteration (`mbrotZ` drops from `9.55 ms` to `~3–4 ms`, beating Hoot's `4.6 ms`).
  3. **Non-escaping float vectors & JSC float guard (`fft`, `simplex`, Task 171):** Profile Task 171's `typeof x === 'number' || x instanceof R.Flonum` check on JSC first; for vectors allocated inside a closed unit (`make-vector n 0.0`) that never escape to unknown/JS functions and only ever receive provably inexact real writes, store them in a `Float64Array` (wrapping integer values in `R.inexactReal` on escape-free reads only when boxed) so storing `0.0` (`Flonum`) never transitions V8 `PACKED_DOUBLE_ELEMENTS` arrays into boxed pointer arrays!

---

### Subsystem G: Cold-Start, Production Bundles & Optional Interpreter Upgrade (Phase 7)

#### G1. Twin-Free Production Bundle & Lazy SRFI Table Instantiation (Task 41)
- **Files:** `scripts/` build pipeline, [compiled_libraries.js](file:///Users/mark/code/scheme-js-4/src/packaging/compiled_libraries.js), [prebuilt.js](file:///Users/mark/code/scheme-js-4/src/compiler/prebuilt.js).
- **Design:**
  1. Ship a production `dist/scheme.prod.js` variant that omits the 911 prebuilt resumable twins (~43% of `compiled_libraries.js`, saving ~2.7 MB uncompressed / ~175 KB gzipped and ~20 ms parse time, already measured in Task 41's 2026-11-27 note), materializing a library procedure's twin lazily via Task 143's mechanism if a continuation ever suspends across it.
  2. Lazily instantiate non-bootstrap prebuilt library tables (SRFI 1, 125, 128, 151, 152, debugger, devtools) on first `(import ...)` rather than eagerly executing all factory functions at page startup.

#### G2. Optional Interpreter Upgrade (Task 125 — Gated on REPL Debugger / `--no-compile` Demand)
- **Files:** `src/core/interpreter/environment.js`, `assembler.js`, `interpreter.js`.
- **References:** Feeley & Lapalme, *"Using Closures for Code Generation"*, Computer Languages 1987; Dybvig, *Three Implementation Models for Scheme*, 1987.
- **Design (Only if cold/REPL-debugger speed becomes a user priority):**
  1. Compute `[depth, slot]` lexical coordinates for local variables during assembly so interpreted local lookups index flat JS arrays `env.ribs[depth][slot]` instead of walking `Map` chains by string name.
  2. Replace `ctl.step(registers)` megamorphic AST-node dispatch with Feeley & Lapalme closure-threading (each assembled core AST node returns a `(regs) => ...` execution closure).

---

## 4. Anti-Patterns: Classic Scheme Optimizations to **Avoid** on JavaScript VMs

An implementer familiar with native Scheme compiler literature may be tempted by several classic architectures that **actively backfire on V8, SpiderMonkey, and JavaScriptCore**:

| Classic Technique | Origin | Why It Fails on JS VMs (Evidence) |
|---|---|---|
| **Full CPS Conversion / Cheney on the M.T.A.** | Appel (1992); Chicken; Spock | Destroys the native JS call stack (breaking Chrome DevTools stepping/stack traces and CPU return-address branch predictors) and allocates every continuation frame on the JS heap. Loses 3x–7x on V8. |
| **Explicit Heap Stack + Virtual Registers** | Gambit GVM (`gambit-js`); Hoot `tailify`; Stage 2a Convention A | Hiding locals inside a JS `stack[]` array blinds V8's Maglev/TurboFan SSA register allocator, turning register reads into bounds-checked heap memory loads. Already proven slower by `gambit-js` and Stage 2a's bake-off. |
| **Size-Blind Procedure Inlining or Loop Unrolling** | Native C/Fortran/Scheme backends | Native compilers emit flat machine code; V8 enforces hard Ignition bytecode cliffs (~460 bytes for inlining, plus OSR limits). R154 & R174 proved that inflating bytecode size causes severe V8 regressions (`-12%` on `earley` and `mbrotZ`). Keep `cp0` strictly size-bounded! |
| **Lazy Basic Block Versioning (LBBV)** | Chevalier-Boisvert & Feeley (2015); Saleil & Feeley (2015) | Duplicates basic blocks at Scheme level to eliminate dynamic type checks that V8's Maglev/TurboFan *already* hoist and eliminate once slow-path calls are kept out of hot loops (Tasks 124, 141; R162, R165). Bloats JS code size for near-zero gain on V8. |
| **Whole-Program `0CFA`/`kCFA` Monomorphization** | Wright & Jagannathan; Stalin | Incompatible with separate R7RS library compilation, live `sjs-tier` compilation, and reasonable browser bundle sizes. Whole-unit `cp0` + cross-library summaries (E1–E4) + local contification (F1) capture the practical wins cleanly. |

---

## 5. Prioritized Implementation Roadmap (Phases 1–7)

Milestones are organized into seven dependency-ordered phases ranked by **ROI = (Expected Real-World & Benchmark Gain) / (Implementation Risk & Surface Area)**, while strictly adhering to *Scheme First*. Effort tags: **S** (1–2 days), **M** (3–5 days), **L** (1–2 weeks). Related open items in [compiler_plan.md](file:///Users/mark/code/scheme-js-4/docs/compiler_plan.md) (`41`, `119`–`122`, `125`, `171`, `174`) are cross-referenced for traceability.

```mermaid
flowchart LR
    P1["Phase 1: Runtime Cliffs (P1.1-P1.5)"] --> P2["Phase 2: Inlines, Numerics & I/O (P2.1-P2.4)"]
    P1 --> P3["Phase 3: JS Interop, Class & Async (P3.1-P3.4)"]
    P1 --> P4["Phase 4: Idiomatic Scheme & Macros (P4.1-P4.5)"]
    P2 --> P5["Phase 5: Whole-Unit, cp0 & Effects (P5.1-P5.3)"]
    P4 --> P5
    P5 --> P6["Phase 6: Contify, Escape call/cc, TRMC, Floats (P6.1-P6.4)"]
    P5 --> P7["Phase 7: Production Bundles & Cold Path (P7.1-P7.2)"]
```

### Phase 1: High-ROI Correctness, Live-Tier Cliffs & Surgical Runtime Fixes
*Low risk, small surface area, immediate benchmark and real-world impact.*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P1.1** | **Fix `'()` (`null`) `C.v ?? G()` global-cell trap + eager cell resolution in closed units** (§A1) | **S** | — | `runtime.js` (2 lines: `UNRESOLVED_VALUE` symbol); `emit.scm` (Scheme) | Eliminates `Environment` `Map` walk on every read of `'()`-valued globals (`nboyer`, `ray`, `compiler`) and cuts unit `Context` slots in half. Gate: `run_codegen.js` (`null-global-read`), `benchmark:r7rs`. |
| **P1.2** | **Guard `storedToScheme` `WeakMap` lookup with `anyFlonumStored`** (§A2) | **S** | — | `js_interop.js` (~6 lines JS at value-representation boundary) | Cuts integer record/object field reads from `8.1 ns` to `~3.8 ns` while keeping unboxed JS numbers on records. Gate: `run_codegen.js` (`record-int-ref`), `benchmark:r7rs`. |
| **P1.3** | **Space-safe SRFI 45 `delay-force` & single-record promises in `(scheme lazy)`** (§A3) | **S** | — | `lazy.sld`, `lazy.scm` (**0 lines JS**, 100% Scheme) | Fixes `O(n)` stack overflow / memory leak on iterative R7RS lazy streams; ~3x faster `delay`/`force`. Gate: new 100k-element `delay-force` stream test + `run_codegen.js`. |
| **P1.4** | **Compile `guard`, `with-exception-handler`, `parameterize`, `dynamic-wind` & `raise` in `sjs-tier`** (§A4) | **M** | — | `winds.scm`, `handlers.scm`, `ir.scm`, `driver.scm` (Scheme); minimal state-cell accessor in `winders.js` | Eliminates **80x–300x** interpreter fallback in CLI/browser tier for error-handled and parameterized procedures. Gate: `run_tier.js --set all` + tier continuation/handler tests. |
| **P1.5** | **Resolve `fft` & `simplex` JavaScriptCore float-check regression** *(open Task 171)* | **S** | — | `emit.scm`, `inline.scm` (**0 lines JS**, 100% Scheme) | Restores JSC parity (`0.89x` $\rightarrow$ `1.0x+`) before expanding float inlining in Phase 2. Gate: JSC shell + Safari + V8. |

### Phase 2: Complete Primitive Inlining, Numeric Tower & Port/String/Case Upgrades
*Directly attacks the 3x–23x gaps on `ray`, `simplex`, `fft`, `destruc`, `read1`, `parsing`, and `render.scm`.*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P2.1** | **Core numeric, mutator, bytevector & N-ary `string-append` inlines** (§B1) | **M** | P1.5 | `inline.scm` (Scheme); tiny binary helpers (`neg`, `divExact`) in `runtime.js` | `/`, unary `-`, `min`/`max`, `sqrt`/transcendentals, `round`/`floor`/`ceiling`/`truncate`, `inexact`/`exact`, `set-car!`/`set-cdr!`, bytevectors, 3+-arg `string-append` $\rightarrow$ `+`. Expected **1.5x–2.5x** on `ray`, `simplex`, `render.scm`. |
| **P2.2** | **SRFI 151 bitwise inlining, `%bit-set?`, fixed 2-arg numeric slow paths & safe-int `Rational`** (§B2) | **M** | P2.1 | `inline.scm`, `bitwise.scm` (Scheme); `%bit-set?` in `bitwise.js`, safe-int fast path in `rational.js`, 2-arg helpers in `runtime.js` | 32-bit inline `&`/`\|`/`^`/`~`/`>>`; `O(1)` `bit-set?` on `BigInt`; zero rest-array alloc on `BigInt`/`Rational` ops; **5x–15x** faster small `Rational`s; faster compiler liveness. |
| **P2.3** | **Buffered port bulk scanning in `reader.scm` + `makeChar` factory + `Uint16Array` `SchemeString` + SRFI 152 fast paths** (§B3) | **M** | — | `reader.scm`, `string_lib.scm`, `inline.scm` (Scheme); buffer accessors on port classes, `Uint16Array` inside `SchemeString`, `makeChar` | **~8x–12x** on `read1`; **2x–4x** on `parsing` string ops & SRFI 152 text workloads. |
| **P2.4** | **Compile `case` to JS `switch` jump tables & character code-point ranges** (§B3.4) | **S** | — | `ir.scm`, `emit.scm` (**0 lines JS**, 100% Scheme) | Collapses 66-way `if (===)` lexer chains into `O(1)` `switch` + range tests (`parsing`, `sjscompiler`). |

### Phase 3: Real-World Scheme-JS Interop, Callbacks, `define-class`, Async & Hash Tables
*Transforms browser DOM/Canvas/WebGL, Node I/O, OOP, and hash-table-heavy applications.*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P3.1** | **Site-local inline `js-ref` (`.prop`), `js-set!`, `js-invoke`, `js-obj` (`#{...}`), `js-new` & copy-on-write `schemeToJsDeep`** (§C1) | **M** | P1.2 | `inline.scm`, `emit.scm` (Scheme); copy-on-write array check in `js_interop.js` + `runtime.js` helpers | Restores **monomorphic V8 ICs** on JS properties/methods, literal Hidden Classes on `#{...}`, and zero-copy JS array passing (**5x–20x** on DOM/Canvas interop). Gate: `run_interop.scm` + new interop codegen suite. |
| **P3.2** | **Fixed-arity (0–3 arg) JS $\rightarrow$ Scheme callback wrappers** (§C2) | **S** | — | `values.js` (specialized JS-facing wrapper templates) | Eliminates 2 array allocations per DOM event, Promise `.then`, `requestAnimationFrame`, and `Array.prototype.map` callback. |
| **P3.3** | **Syntactic closed-world `define-record-type` + direct `$self` ES6 `define-class` methods** (§C3) | **M** | P1.2 | `ir.scm`, `emit.scm`, `macros.scm` (Scheme); minimal prototype hook in `class.js` | Unlocks inline record construction/access in `--build` and local scopes (`gcbench`), and direct register `this` in `define-class`. |
| **P3.4** | **General ANF `async-lambda` + native JS `async function` fast path + SRFI 125 fast paths** (§C4, §C5) | **M** | P3.2 | `promise.scm`, `hash_table.scm`, `ir.scm`, `emit.scm` (**0 lines JS**, 100% Scheme) | Supports `await` in conditionals/loops, emits native V8 `async`/`await` when escape-free, and speeds up SRFI 125 `hash-table-ref/default` & atomic-key `equal?` tables by **4x–10x**. |

### Phase 4: Idiomatic Scheme Core Forms, Symbolic Computing & Macro Scaling
*Eliminates abstraction penalties on modern R7RS / SRFI / macro-heavy Scheme code.*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P4.1** | **Unified *"Fixing Letrec"* across `letrec`, `letrec*`, and internal `define`s** (§D1) | **L** | — | `expander.scm`, `macros.scm`, `ir.scm`, `lift.scm`, `emit.scm` (**0 lines JS**, 100% Scheme) | Unboxes unassigned local `lambda`s & internal `define` constants, hoists `(let () (define ...))` groups (`nboyer`, `sboyer`, `earley`), and contifies internal `(define (loop ...) ...)`. |
| **P4.2** | **Zero-allocation `let-values` / `define-values` / `call-with-values` + `R.MV` registers** (§D2) | **M** | — | `ir.scm`, `emit.scm`, `control.scm` (Scheme); `mv0..mv7` slots on `runtime.js` (~15 lines JS) | Drops `(let-values (((q r) ...)))` from **7 heap allocations** to **0 allocations** (`run_codegen.js` + SRFI 1/125/numeric callers). |
| **P4.3** | **First-class multi-entry `case-lambda` & fast inline `$apply`** (§D3) | **M** | — | `case_lambda.scm`, `ir.scm`, `emit.scm` (Scheme); `applyFast` helper in `runtime.js` | Direct arity-indexed jumps `$fn$1`/`$fn$2`/`$fn$3` on optional-arg procedures; zero-`Array` `apply` for 0–4 element lists. |
| **P4.4** | **`quasiquote` constant sharing, partial-evaluated `equal?`/`member`, & Maranget `match` library** (§D4) | **M** | — | `expander.scm`, `inline.scm`, `src/extras/scheme/match.*` (**0 lines JS**, 100% Scheme) | Zero runtime `Cons` alloc on constant quasiquote tails; inline `equal?` against literals; fast decision-tree pattern matching. |
| **P4.5** | **Contour-rib/`HashStore` `syntactic-env`, pre-compiled `syntax-rules`, & multi-word liveness bitsets** (§D5) | **M** | P2.2 | `expander.scm`, `syntax_rules.scm`, `liveness.scm` (**0 lines JS**, 100% Scheme over `%make-hash-store`) | Eliminates `O(N^2)` macro-expansion lookup cliff and eliminates `BigInt` churn in liveness above 53 locals (`benchmark:self-host`, `compare_macro.js`). |

### Phase 5: The Core Compiler Leap (Measure Together as One Cohesive Arc)
*Breaks the Coupled-Ceiling Trap (subsuming & uniting open `compiler_plan.md` items `119`, `120`, `121`, `122`, and `174`).*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P5.1** | **Whole-unit compilation for closed libraries, `--build`, and batched `sjs-tier` loads** (§E1; *unites Task 122*) | **L** | P1.1, P4.1 | `ahead.scm`, `driver.scm`, `emit.scm`, `tier.scm` (Scheme); minimal table wiring in `prebuilt.js` | Shared unit scope, shared constant/cell header, amortized `new Function` in `sjs-tier` (also stabilizes V8 tier compilation order relevant to Task `174`). |
| **P5.2** | **Online `cp0` optimizer + higher-order combinator fusion (`map`/`for-each`/SRFI 1) + cross-library summaries** (§E2, §E3; *unites Tasks 121, 172*) | **L** | P5.1 | `src/compiler/cp0.scm`, `driver.scm`, `library_system.scm` (**0 lines JS**, 100% Scheme) | Inlines all 28 `cxr` ops, small unit & cross-library helpers ($\le 15$ nodes), and literal-`lambda` combinators with zero closure allocation. |
| **P5.3** | **Interprocedural `can-return-tailcall?` & `can-unwind?` effect stripping + unchecked `$fn$u` entries** (§E4; *unites Tasks 119, 120*) | **L** | P5.1, P5.2 | `src/compiler/effects.scm`, `emit.scm` (**0 lines JS**, 100% Scheme) | Shrinks known call sites by ~80% (~65 B $\rightarrow$ ~10 B bytecode), eliminates `arguments.length` on known calls (V8 + Firefox), omits dead `$S` frames/twins, and unlocks V8 TurboFan inlining (**1.4x–2.5x** across `compiler`, `deriv`, `peval`, `nboyer`, `sjscompiler`, `list`, `call`). |

### Phase 6: Advanced Control, Allocation & Cross-Procedure Float/Complex Passes
*Eliminates the remaining outlier gaps (`parsing`, `ctak`, `fibc`, `cpstak`, `mbrotZ`, `ray`, `fft`).*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P6.1** | **Dominator-based mutual contification** (§F1) | **L** | P4.1, P5.1 | `src/compiler/contify.scm`, `ir.scm`, `emit.scm` (**0 lines JS**, 100% Scheme) | Compiles mutually recursive local state machines (`parsing.scm`'s 42 states) into one zero-allocation JS `switch` loop (**3x–8x** on `parsing`). |
| **P6.2** | **Interprocedural static escape analysis for `call/cc` (`EscapeToken` `try`/`catch`)** (§F2) | **M** | P5.1, P5.3 | `effects.scm`, `emit.scm` (Scheme); `openEscape`/`fireEscape` (~25 lines JS in `runtime.js`) | **5x–15x** speedup on upward escapes (`ctak`, `fibc`, `guard`, `ir.scm` `lower-top-lambda`) with ~2 ns untaken setup. |
| **P6.3** | **Continuation-Safe Lazy-Clone TRMC + zero-alloc `R.tail` trampoline + named arrow closures** (§F3) | **L** | P5.3 | `src/compiler/trmc.scm`, `emit.scm` (Scheme); preallocated `tc0..tc5` fields on `runtime.js` | Single-pass `N`-allocation recursive list construction (`nboyer`, `compiler`, `map`) with full multi-shot continuation safety + **1.5x–2.5x** on `cpstak`. |
| **P6.4** | **Cross-procedure `$proc$d` float unboxing, `Complex` loop scalar split, & non-escaping `Float64Array` vectors** (§F4) | **L** | P2.1, P5.3 | `emit.scm`, `effects.scm` (**0 lines JS**, 100% Scheme) | Unboxes `ray.scm` vector/math helpers across calls, eliminates `new Complex` in `mbrotZ` (**2x–3x**), and keeps `fft`/`simplex` float vectors unboxed. |

### Phase 7: Production Bundle Footprint & Optional Cold/Debug Interpreter
*User-experience polish for browser deployments and pure-interpreter debugging.*

| ID | Milestone | Effort | Depends On | Primary Files & Language Split (*Scheme First*) | Expected Gain & Verification Gate |
|---|---|---|---|---|---|
| **P7.1** | **Twin-free production bundle (`scheme.prod.js`) & lazy SRFI table boot** (§G1; *open Task 41*) | **M** | P5.3 | `scripts/`, `compiled_libraries.js`, `prebuilt.js` (minimal loader hook in JS) | Cuts browser bundle size by ~43–60% and startup library restoration time by ~50–70% (`run_startup.js`, `run_bundle.js`). |
| **P7.2** | **Lexical `[depth][slot]` addressing + closure-threaded interpreter** (§G2; *open Task 125*) | **L** | User demand | `environment.js`, `assembler.js`, `interpreter.js` (sanctioned evaluator JS, ~150 lines) | **3x–8x** faster `--no-compile` / REPL-debugger stepping if cold/debug speed becomes a priority. |

---

## 6. Implementer's Playbook: Engine Quirks & Codebase Pitfalls

Before writing code for any phase above, keep these seven empirically discovered Scheme-JS constraints front of mind:

1. **ARM64 V8 Context-Slot Reach & Unit Variable Mutation (`R187`, `R188`, Task 168–169):** Always declare hot cells (`C<i>`, `S<i>`, `W<i>`) ahead of cold resolver/assigner closures (`G<i>`, `A<i>`) in generated units so hot variables stay within ARM64's ~29-slot single-instruction context reach. Never let a hot procedure write directly to a unit-level `let` variable (even on a rare branch); route lazy initialization through a helper closure (`G<i>` / `A<i>`) instead.
2. **Exactness & Signed-Zero Fidelity (`Flonum` Boundary):** Exact integers up to $2^{53}-1$ are bare JS `number`s, while integral inexact reals and `-0.0` are boxed `R.Flonum` instances. Any newly inlined primitive returning an inexact result whose value might be integral or `-0` (`floor`, `round`, `/`, `min`, `max`, `sqrt`, `sin`) **must** return `R.inexactReal(v)` (never a bare JS integer, which downstream `equal?` or `exact?` will observe as exact!). Exact unary `-` on `0` must yield `+0`, whereas `(- 0.0)` yields `new R.Flonum(-0)`.
3. **Fast/Twin Temporary Alignment (`check-temporaries!`):** Whenever fast-form code emits across a potential `$UNWIND` suspension point, temporary numbering must match the resumable twin exactly so restored frames read the right variables. Fast-only temporaries and unchecked operations are only legal inside proven unsuspended regions (`emit-loop-copy!`, `!can-unwind?` call sites, or synchronous inline expressions).
4. **V8 Function Shapes & Constructor Return Traps (`R110`, Task 157):**
   - Never assign `fn.name = ...` or arbitrary properties dynamically after closure creation—that forces V8 dictionary-mode property storage. Attach fixed properties in one deterministic order (or prefer prototype/descriptor properties when avoiding out-of-object `PropertyArray`s in P6.3).
   - Never `return cachedObj` from an ES6 class `constructor` (use a factory function such as `makeChar` in P2.3).
   - Check entry marks with `!== undefined` rather than JavaScript truthiness when testing `boolean | Object` tags (`R142`/`Task 157`).
5. **Cross-Tier V8 Feedback Sharing (`R137`, `R185`):** Because `sjs-tier` compiles inside the same V8 isolate that runs user code, calls executed *by* the compiler pollute V8 type feedback for shared `runtime.js` helpers and standard-library functions. Keep polymorphic slow paths and megamorphic dispatch isolated inside cold runtime helpers so hot user loops keep monomorphic/bimorphic V8 inline caches.
6. **Benchmarking Control Transfers Without CDP Distortion (Task 151):** Never measure `throw`-based control optimizations (`NativeJump`, P6.2 `EscapeToken`) with Puppeteer/CDP `Runtime` or `Debugger` domains attached—Chrome's `Runtime` domain slows non-`Error` `throw`s by ~3.9x. Run Chrome continuation/control timings via `benchmarks/lib/r7rs_chrome.js` with CDP detached.
7. **Regenerate Prebuilt Tables Before Timing Tiers or Browsers:** Whenever `src/compiler/*.scm` or shipped `.scm` libraries change, rebuild the prebuilt library and compiler tables before running `run_tier.js --set all`, `benchmark:self-host`, or the browser suite so in-process and AOT runs match the modified compiler source.

---

## 7. Key References for Implementers

1. **Waddell & Dybvig (1997)** — *"Fast and Effective Procedure Inlining"*, ICFP 1997 (`cp0` online simplification, size-bounded polyvariant inlining, combinator specialization — Phase 5 / P5.2).
2. **Waddell, Sarkar & Dybvig (2005)** — *"Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct"*, JFP 15(4) (unifying `letrec`, `letrec*`, and internal `define`s via Tarjan SCC partitioning — Phase 4 / P4.1).
3. **Fluet & Weeks (2001)** — *"Contification Using Dominators"*, ICFP 2001 (turning mutually tail-calling local procedures into single loops — Phase 6 / P6.1).
4. **Bruggeman, Waddell & Dybvig (1996)** — *"Representing Control in the Presence of One-Shot Continuations"*, PLDI 1996 (one-shot / upward-escape control specialization — Phase 6 / P6.2).
5. **Ashley & Dybvig (1994)** — *"An Efficient Implementation of Multiple Return Values in Scheme"*, LFP 1994 (zero-allocation producer/consumer fusion and register-passed multiple values — Phase 4 / P4.2).
6. **Bour, Basile & Scherer (2021)** — *"Tail Modulo Cons"*, JFP 31 (TRMC transformation, extended here with Convention B `$UNWIND` lazy prefix cloning — Phase 6 / P6.3).
7. **Clinger (2006)** — *"Rapid Case Dispatch in Scheme"*, Scheme & Functional Programming Workshop 2006 (`switch` jump tables and range tests for `case` — Phase 2 / P2.4).
8. **Maranget (2008)** — *"Compiling Pattern Matching to Good Decision Trees"*, ML Workshop 2008 (automaton/tree compilation for `match` — Phase 4 / P4.4).
9. **Flatt (2019)** — *"Rebuilding Racket on Chez Scheme"*, ICFP 2019 (`schemify` cross-module summary extraction and closed-unit specialization — Phase 5 / P5.2).
10. **SRFI 45 (van Tonder, 2004) & R7RS §4.2.5 / §7.3** — *Primitives for Expressing Iterative Lazy Algorithms* (box-relinking iterative `delay-force` — Phase 1 / P1.3).
11. **Feeley & Lapalme (1987)** — *"Using Closures for Code Generation"*, Computer Languages 12(1) (closure-threaded interpretation — Phase 7 / P7.2).
