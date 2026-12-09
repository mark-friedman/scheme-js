# Compiler findings

**Formerly `docs/compiler_strategy.md`.** References to "R25", "R20–R22" and the like elsewhere in
the repository point here. It was split because one file was doing three jobs with three different
lifetimes: the current design now lives in [compiler_design.md](compiler_design.md), which can be
rewritten, and the ranked task list in [compiler_plan.md](compiler_plan.md), which changes constantly. What is
left is the part that must never be rewritten.

## What this is

An append-only record of **what we believed that turned out to be false**, and the measurement that
proved it. Not a history of what was built — that is [../CHANGES.md](../CHANGES.md) — and not a
record of what works, which is the design doc.

The distinction matters because the two read very differently. `CHANGES.md` says "lambda lifting
made generated code linear in nesting." R51 says "it is a size change, not a speed change, and the
remaining outlier turned out to be something else entirely." The second is the one that changes
what you do next.

## Adding an entry

Add one whenever a measurement contradicts something written in the design doc, a gate is missed,
or a technique is used that the plan did not anticipate. **If an entry does not correct a belief or
record an unanticipated technique, it belongs in `CHANGES.md` instead** — a rule worth enforcing,
because entries R50 through R53 each carry a real falsification wrapped in increment narrative that
duplicates the walkthrough.

Entries are numbered, append-only, and never edited away — including the ones that correct earlier
entries in this same log. Annotate a superseded passage with a callout pointing at the entry rather
than rewriting it, so the reasoning that led to a wrong call stays legible.

What makes this worth the effort is visible in R4 and R8: both estimates failed the same way, by
reasoning about which structures *looked* expensive instead of measuring, and by comparing numbers
taken at one benchmark size against a target set at another. Neither pattern would have been
apparent from the corrected document alone.

Nothing here should link out to the design doc or `compiler_plan.md`. Those move; this does not. Links run
the other way.

---

## R0 — the founding analysis, and the beliefs everything since was measured against

This is the opening analysis of the compiler effort, kept verbatim as the baseline the numbered
entries below correct. Several of its claims have since been overturned; where that happened, the
entry that did it says so. It is `R0` rather than prose at the top of a design document because
that is what it is — the first set of beliefs, not a description of what exists.

### Context

The Scheme implementation in this repo is an interpreter, and the concern is that its runtime
performance is structurally limited. The question asked: how likely is it that a compiler-based
approach yields significant runtime gains while preserving (1) high JS interoperability,
(2) browser + CLI operation, (3) REPLs in both, and (4) full-featured debuggers in both?

**Answer: very likely — the measured headroom is roughly 100–600x, and almost none of it is
being spent on actual Scheme semantics.** The constraints are satisfiable, and notably the
existing evaluator is already the *right shape* for the recommended target, so this can be an
evolution of the current machine rather than a rewrite — though nothing below depends on that.

Two constraints were subsequently relaxed: debugger hook points may be redesigned for compiled
code, and any part of the implementation may change provided the four high-level constraints hold
and the result is a fully compliant R7RS-small Scheme. The second of those has a consequence
worth stating up front — see *R7RS compliance* below, the implementation is not fully compliant
today and the deviation is deliberate.

This document records the evidence and a staged plan. It is analysis and planning only —
no implementation is proposed for this pass.

#### Measured baseline (this machine, Node v24.11.1, Apple Silicon)

`fib(30)`, the same naive definition in each system:

| System | fib(30) | vs scheme-js-4 |
|---|---|---|
| Racket CS (compiled) | 6.3 ms | 1000x faster |
| Plain JavaScript on V8 | 10 ms | 650x faster |
| JS with every value heap-boxed + allocated | 23 ms | 280x faster |
| JS with BigInt arithmetic throughout | 28 ms | 230x faster |
| Gambit `gsi` — an *interpreter* | ~240 ms | 27x faster |
| **scheme-js-4** | **6,524 ms** | — |

Gambit's interpreter is the important row: being an interpreter is worth maybe 25x of the gap,
but the remaining ~25x is self-inflicted. The two boxing rows matter too — they show the full
numeric tower and heap-allocated values cost only about 3x, so the numeric-tower optimizations
currently queued in `ROADMAP.md:400-417` are aimed at a ~3x problem while a ~200x problem sits
next to them.

> *Annotation, not a rewrite:* that line reference no longer resolves — the numeric-performance
> section has moved to the `Planned` section of `ROADMAP.md`, carrying this finding with it as the
> reason it is deferred. Line-number citations into other files are the one kind of reference an
> append-only log cannot keep true, which is an argument for citing sections by name.

#### Where the time actually goes

CPU profile of `fib(25)` (`node --cpu-prof`), self time:

| Share | Function |
|---|---|
| 23.2% | `AppFrame.step` — [frames.js:270](../src/core/interpreter/frames.js:270) |
| 12.0% | `Interpreter.step` megamorphic dispatch — [interpreter.js:408](../src/core/interpreter/interpreter.js:408) |
| 11.5% | `TailAppNode.step` + other AST node steps — [ast_nodes.js:341](../src/core/interpreter/ast_nodes.js:341) |
| 6.9% | `Interpreter.run` trampoline — [interpreter.js:234](../src/core/interpreter/interpreter.js:234) |
| 5.9% | `Environment.lookup` — [environment.js:58](../src/core/interpreter/environment.js:58) |
| 4.5% | `Environment.extendMany` — [environment.js:38](../src/core/interpreter/environment.js:38) |
| 3.6% | garbage collector |
| 1.8% | `pushJsContext` — [interpreter.js:195](../src/core/interpreter/interpreter.js:195) |
| **~2.3%** | **actual arithmetic** (`+`, `-`, `%num<` in `primitives/math.js`) |

**Roughly 95% of runtime is interpretive overhead and ~2% is the program's real work.** That
ratio is the whole answer to the question: a compiler removes precisely the 95%.

#### Why it is this slow — specific, fixable causes

A two-argument call `(f a b)` currently costs:

- **O(n²) argument accumulation.** `AppFrame.step` rebuilds `[...this.argValues, value]` and
  `this.argExprs.slice(1)` and allocates a *fresh `AppFrame`* per argument
  ([frames.js:270-286](../src/core/interpreter/frames.js:270)). `TailAppNode.step` additionally
  rebuilds `[funcExpr, ...argExprs]` and slices it again on every invocation
  ([ast_nodes.js:342-355](../src/core/interpreter/ast_nodes.js:342)) — re-deriving at runtime
  what the analyzer already knew.
- **No lexical addressing.** The analyzer alpha-renames to `x_$147` but computes no slot or
  depth, so every variable reference is a string hash walking a parent chain of `Map`s
  ([environment.js:58](../src/core/interpreter/environment.js:58)). Globals walk the chain to the root.
- **Three `Map`s + an `Environment` allocated per call.** `extendMany` builds `bindings` and
  `nameMap`, and the constructor allocates a third `Map` that is immediately discarded
  ([environment.js:38-50](../src/core/interpreter/environment.js:38)). `nameMap` exists solely for
  the debugger, and is built on every call whether or not anyone is debugging.
- **Megamorphic dispatch on every step.** ~30 distinct classes reach `ctl.step`, so V8 cannot
  form an inline cache at [interpreter.js:418](../src/core/interpreter/interpreter.js:418). The
  debug-hook check on `ctl.source` also runs on every step even with debugging off.
- **`<`, `>`, `=`, `<=`, `>=` are Scheme-level variadic procedures with rest parameters**
  ([numbers.scm:32](../src/core/scheme/numbers.scm:32)), so one integer comparison becomes four
  nested applications plus rest-list construction.

That last one is measurable on its own. Swapping `(< n 2)` for the existing binary primitive
`(%num< n 2)` in `fib`, changing nothing else:

```
fib(25) with Scheme variadic  <     : 584 ms
fib(25) with binary primitive %num< : 303 ms   -> 1.93x
```

**One operator is worth 1.93x.** This is why the plan starts before the compiler.

#### What is *not* a problem

- **Startup.** 52 ms module import + ~30 ms to parse/analyze/evaluate all 2,295 lines of
  bootstrap Scheme. No AST caching needed yet.
- **The numeric tower.** ~3x, per the BigInt row above. Worth fixing, not the story.

> [!NOTE]
> **Revised after the canonical suite (R29).** That 3x was measured on `fib`, whose values fit in a
> machine word, and it does not generalize. Bignums are now our **worst** workload class at 52.8x
> Gambit's interpreter (`pi` alone at 94x), and small-integer code gets **0.98x** from the compiler
> tier because BigInt arithmetic — not dispatch — is what dominates it. The tower is not the story
> for call-heavy code and *is* the story for everything numeric.
- **The overall machine design.** The register machine
  (`[ANS, CTL, ENV, FSTACK, THIS]`) with an explicit frame stack and a trampoline is exactly
  the architecture the attached papers advocate and exactly what the fastest published
  Scheme→JS compiler uses. The *encoding* is the problem, not the *model*.

#### R7RS compliance: a pre-existing gap that collides with a stated constraint

`string-set!` and `string-fill!` **throw unconditionally**
([string.js:191](../src/core/primitives/string.js:191), [string.js:323](../src/core/primitives/string.js:323)),
with the message *"strings are immutable in this implementation for JavaScript interoperability."*
Scheme strings are JS strings, which are immutable. R7RS-small §6.7 requires mutable strings.

This is a deliberate trade of compliance for interop, not a bug — but it means "fully compliant
R7RS-small" and "high JS interoperability" are in direct tension at exactly this point, and the
implementation currently resolves it against compliance. Since both are now stated requirements,
this needs an explicit decision, and a re-architecture is the natural moment to take it.

**Agreed resolution:** a `SchemeString` wrapper holding a mutable character array with a cached
JS-string projection, converted lazily at the interop boundary — cheap for the read-mostly case,
correct for the mutating case. This is a value-representation change, so it is scheduled alongside
the other representation work in Stage 2b rather than as a separate exercise.

A compliance audit in Stage 0 should establish whether this is the only such deviation.

> [!NOTE]
> **Revised after Stage 0 — see [R3](#revision-log).** It is not. The audit found 7 required
> identifiers missing, 2 stubs and 2 libraries not importable. `string-copy!` is missing for the
> same reason as the two stubs, so this cluster is **three** procedures. Full results in
> [performance_baseline.md](performance_baseline.md#r7rs-small-conformance).
>
> **Added after Stage 1 — see [R9](#revision-log).** Rational comparison was also broken: `<` was
> comparing `Rational` objects as strings and `=` by identity, so `(= 1/2 1/2)` returned `#f`. Fixed
> in Stage 1. A binding-level audit could not have seen this, which argues for extending the audit
> with behavioural checks.

---

#### Known-broken things found along the way *(all three since fixed — see R0a)*

These are pre-existing and should be **fixed, not preserved** — the goal is a debugger that works
as intended, not conformance to a buggy implementation. Worth fixing early, in Stage 0 or 1, so
that "does the debugger still work?" is a meaningful question later:

- `parse()` never threads a filename — `tokenize` is called with no second argument
  ([reader/index.js:36](../src/core/interpreter/reader/index.js:36)), so every `source.filename` is
  the literal string `'<unknown>'` and file-scoped breakpoints can never match.
- `StackTracer.replaceFrame` has no caller anywhere in `src/`, so the advertised TCO-aware stack
  tracking is not actually wired up; tail calls never push a `DebugExitFrame` either.
- `pauseOnException` reads `registers.env` ([scheme_debug_runtime.js:242](../src/debug/scheme_debug_runtime.js:242))
  but `registers` is an array indexed by `ENV = 2`, so that value is always `undefined`.

---

## R0a — the three "known-broken things" R0 listed are all fixed

R0 closed with three defects to be "fixed, not preserved". All three were, and the document went on
listing them as broken for months, which is the clearest single piece of evidence for splitting a
living design out of an append-only log:

| R0 claimed | actually |
|---|---|
| `parse()` threads no filename, so every `source.filename` is `'<unknown>'` | fixed — `reader/index.js:39` passes `options.filename` to `tokenize` |
| `StackTracer.replaceFrame` has no caller in `src/` | fixed — called from `frames.js:238` |
| `pauseOnException` reads `registers.env` on an array indexed by `ENV` | fixed — `scheme_debug_runtime.js:245` uses `registers[ENV]` |

---

## Revision log

Each entry records a claim in this document that measurement later changed, what the measurement
was, and what followed from it. Entries are append-only; the superseded text stays where it was,
with a callout pointing here.

### After Stage 0 — measurement infrastructure

**R1. Continuation cost was assumed to be a liability. It is the opposite.**
The [calling-convention section](#calling-convention-the-pivotal-decision) treated the cost of our
explicit frame stack as a live risk, and cited Thivierge & Feeley's finding that capture-heavy code
punishes the wrong design by 18.5–96x. Cross-implementation measurement showed that against Racket
CS our ratio *falls* from ~1400x on `fib` to 40–140x on the continuation benchmarks. Our
continuations are relatively less bad than our ordinary evaluation.
*Consequence:* the performance argument for calling convention (B) is weaker than stated. The
DevTools-call-stack argument for (B) is untouched, so the bake-off still stands — but the prior
going into it should be neutral, not tilted toward (B) on continuation grounds.

**R2. One of the three "known-broken" debugger items was materially worse than described.**
It was recorded as "TCO-aware stack tracking is not wired up", i.e. a reporting gap. Measurement
showed that **enabling the debugger broke tail-call optimization outright**: each procedure entry
pushed a `DebugExitFrame` that survived until the whole chain returned, so a tail loop reached frame
depth 806 for 800 iterations against 4 with debugging off. A long-running tail-recursive program
would have exhausted memory under the debugger and not otherwise. Fixed in Stage 0.
*(Only for loops whose tail call is not the last expression of a sequence; see R58.)*
*Consequence:* none for the plan's direction, but it is a reminder that "implemented" and "working"
were not the same thing in the debugger, which is worth carrying into Stage 2b's hook redesign.

**R3. The R7RS compliance gap is wider than mutable strings.**
The [compliance section](#r7rs-compliance-a-pre-existing-gap-that-collides-with-a-stated-constraint)
named `string-set!` and `string-fill!`. The audit found 7 required identifiers missing, 2 stubs and
2 libraries not importable. `string-copy!` is missing for the same reason as the two stubs, so the
string-mutability cluster is three procedures, not two. `(scheme inexact)` has no `.sld` although
all twelve of its procedures are bound globally — a packaging gap, not a functionality one.
*Consequence:* the Stage 2b value-representation work covers three procedures, and there is a
separate small cleanup task that does not depend on it.

### After Stage 1 — interpreter representation

**R4. The 10–30x Stage 1 estimate was wrong. Actual: 2.57x.**
This is the largest correction in the document. Two distinct errors produced it.

*First, the item list was wrong about what mattered.* Stage 1 named lexical addressing as
"probably the biggest single win available". After the other changes landed, profiling put the
entire cost of variable lookup — `Environment.lookup`, `extendManyFrom` and `VariableNode` dispatch
combined — at about **15% of runtime**, so perfect elimination would have been worth ~1.17x. It was
deliberately skipped rather than attempted: it would have required reworking `SyntacticEnv` (which
has one binding per frame, against one runtime frame per lambda), the environment representation,
`StateInspector` and the REPL's `:eval`, for a sixth of the benefit the plan attributed to it.

*Second, the item that produced most of the win was not in the plan at all.* See R5.

*Consequence:* the estimate's failure mode is instructive for Stage 2 — it came from reasoning about
which structures *looked* expensive rather than from measuring where time went after each change.
Stage 2's gates should require a profile between changes, not only at the end.

*Annotated 2026-12-08:* the price put on lexical addressing here is superseded by P7.2 (2026-12-07),
which built it. Its profile of ten canonical programs, interpreted, put looking names up through
frames that were maps at 5-23% of their time, and locals in slots alone made those programs 1.1-2.0x
faster (`earley` 3.39 s to 1.69 s, `deriv` 2.10 s to 1.86 s), more on the larger figures than
removing lookup's share could give. The change did more than lookup: a call's frame became the array
its operator and operands were evaluated into, so binding its arguments allocates nothing, where a
map of bindings had been made for each call. Nor did it need the rework listed above. The expander's
`SyntacticEnv` was left alone, the assembler lays out each frame's slots, and whatever reads a frame
by name -- `set!` and `define`, the debugger's `:eval` and its locals, compiled code reading a
closure's variables -- reads a frame of slots through `ownValue`, `hasOwn` and `setOwn`. The
consequence drawn above stands, and P7.2 followed it: each of its three changes was chosen by a
profile of the last.

**R5. A technique not in the original plan produced most of Stage 1's gain.**
**A literal or a variable reference cannot capture a continuation.** There is therefore no
suspension point inside one, so it can be evaluated in place instead of being suspended into a frame
and bounced through the trampoline. Applied to operators, operands and `if` tests, this took `fib`
from 268 ms to 141 ms on its own and cut evaluator dispatches by ~5x overall.
*Consequence for Stage 2:* the compiler should make the same distinction, statically. Classifying
subexpressions by whether they can capture a continuation determines which call sites need a
continuation frame at all — which is precisely the information the calling-convention designs in 2a
are organised around. A procedure containing no capturing subexpressions needs no frame machinery
whatever, under either convention.

**R6. Frames cannot be made mutable, and this constrains Stage 2b.**
The obvious form of "one frame per call" — advancing a single frame in place — is unavailable.
`call/cc` captures the frame stack by copying the array, so frames are shared with every
continuation captured during a call, and mutating one would let a captured continuation observe
operands evaluated after its capture. Cloning at capture is not a workaround either: `dynamic-wind`
finds the common ancestor of two stacks by frame **identity**, so cloning would run the wrong
`before`/`after` thunks.
*Consequence:* this is a hard constraint on any continuation representation Stage 2b chooses, not
just on the interpreter. Tests pinning the behaviour were written first, in
`tests/core/scheme/number_tests.scm`.

**R7. Stage 1's gate — "close the gap to Gambit `gsi` to roughly parity" — was not met.**
The gap closed from ~26x to **~8x**, not to parity.
*Consequence:* combined with R4, this says an AST-walking interpreter over a reified frame stack has
a floor meaningfully above a bytecode interpreter like `gsi`. Closing the last ~8x is a change of
execution model, which is Stage 2. Primitive work rose from 2.8% of runtime to 8.5% across Stage 1,
so the work-to-overhead ratio improved about 3x; the remaining ~55% is frame machinery that cannot
be removed without changing the model.

*Annotated 2026-12-08:* "cannot be removed without changing the model" is contradicted by P7.2
(2026-12-07). An operand, or an `if`'s test, that applies a primitive to literals, variables and
other such applications is now applied inside the step that needs its value, with no frame of its
own and no bounce through the trampoline: R5's distinction carried one level further, since nothing
in such an application can capture a continuation. That change alone made ten canonical programs,
interpreted, up to 2.3x faster (`nqueens`; `conform` unchanged), and with locals in slots and a
`let` applied as its lambda, 1.41-3.08x. The model stayed: a trampoline over heap frames, the frame
stack copied by `call/cc`. The floor itself stands in part. After P7.2 a profile is the
trampoline's own dispatch, which the closure-threaded interpreter it set aside would keep, and in
the ninth stocktake (2026-12-07, `d2f8d86`) Scheme-JS with nothing compiled took 4.7-12.7 times
Gambit's interpreter's time by workload class, from 9.3-18.2 in the stocktake before.

**R8. The Stage 1 gate was missed on its own yardstick too, not just on the suite average.**
An earlier draft of this log claimed `fib` had landed inside the gate's predicted 250–650 ms band
and that only the multiplier was missed. That was wrong: the band was stated for `fib(30)`, and the
benchmark suite runs `fib` at size 25. Measured directly, `fib(30)` is **1,650 ms** — 3.95x better
than the 6,524 ms baseline, and 2.5–6.6x above the predicted band.
*Consequence:* none for the plan, but it is the second time in this document that a number was
quoted at one benchmark size against a target set at another (the first being the estimate in R4).
Sizes are recorded with every result in
[performance_progress.md](performance_progress.md) for exactly this reason, and comparisons there
are refused across differing sizes rather than silently drawn.

**R9. Rational comparison was broken, found while optimizing it.**
`<`, `>`, `<=`, `>=` bottomed out in JavaScript's `<` applied to `Rational` objects, which have no
`valueOf`, so they were compared **as strings**; `=` used `===` and compared by identity.
`(= 1/2 1/2)` returned `#f`. Fixed in Stage 1.
*Consequence:* adds to R3's picture. It also suggests the conformance audit should be extended from
"is this identifier bound and does it throw?" to behavioural checks, since this bug was invisible to
a binding-level audit.

### After Stage 2a — calling-convention bake-off

**R10. Convention B wins, and by more than expected: it is faster on the normal path *and*
faster overall.**
Both prototypes were built from a shared front end and both pass all eight benchmarks, including
the two that require multi-shot continuations. Measured (median of 7, `quick` sizes):

| Benchmark | capture | A explicit stack | B native stack | winner |
|---|---|---|---|---|
| `fib` | no | 16.4 ms | 5.1 ms | **B 3.2x** |
| `tak` | no | 4.7 ms | 1.4 ms | **B 3.3x** |
| `oddeven` | no | 2.7 ms | 2.7 ms | B 1.0x |
| `nqueens` | no | 2.3 ms | 1.3 ms | **B 1.8x** |
| `ctak` | yes | 9.0 ms | 11.0 ms | A 1.2x |
| `contfib` | yes | 2.8 ms | 4.2 ms | A 1.5x |
| `btsearch` | multi-shot | 5.9 ms | 8.8 ms | A 1.5x |
| `threads` | multi-shot | 17.4 ms | 11.4 ms | **B 1.5x** |

Geometric mean speedup over the current interpreter: **A 13.0x, B 17.5x.**

The plan's stated prior was that B would win "if its overhead is under ~2x". B has no overhead to
excuse: it is ahead on the normal path by up to 3.3x and ahead overall, and only gives up 1.2–1.5x
on the capture-heavy programs. [R1](#revision-log) had already weakened the performance case for B;
the measurement reversed it.

**R11. The DevTools question is settled, and it is one-sided.**
A debugger's call-stack panel is rendered from the JavaScript stack, and a source map relabels
those frames but cannot invent frames that are not there. Probing a Scheme recursion 12 frames
deep:

| Convention | Scheme frames visible on the JavaScript stack |
|---|---|
| A — explicit frame stack | **1** |
| B — native JavaScript stack | **13** (12 levels plus the entry call) |

Under B the Scheme call stack *is* the JavaScript call stack. Under A the frames live in an array
the debugger cannot see, so a custom stack view has to survive no matter how good the source maps
are.

*Caveat, stated plainly:* what was measured is the stack **shape** — that one live Scheme frame is
one live JavaScript frame. Relabelling those frames with Scheme names and positions via a source
map is a separate, mechanical step that was **not** verified end to end in DevTools. That
verification belongs in Stage 2b before `extension/` is actually deleted.

**R12. Supporting `call/cc` everywhere costs code size, not speed — 4.09x in the prototype.**
Convention B's fast path is straight-line JavaScript; to be re-enterable after a capture it needs a
second, state-machine copy of each procedure (Marshall's separate `Continue` method). Generated
code across the suite: **A 23,244 bytes, B 95,008 bytes.**

The prototype emits a twin for *every* procedure, which is conservative. An effect analysis that
proves a procedure can never capture would let most twins be dropped, and that is now a concrete
Stage 2b task rather than a speculative optimization. Code size matters for browser delivery in a
way it does not for a server, so this is the one real cost of the recommended convention.

**R13. Both conventions need the same re-entry machinery; they differ in where it is paid.**
Not anticipated by the plan, which framed fragmentation as a cost unique to B. Convention A needs a
procedure to be resumable at *every non-tail call*, because control leaves through the trampoline
each time. Convention B needs it only where a capture is possible. A pays on the normal path; B
pays in code size. That is the whole trade, and it is why A's straight-line speed is worse despite
its much smaller output.

**R14. Assignment conversion is required by both, for a reason the plan did not record.**
A procedure that can be re-entered restores its locals from a frame, creating a *fresh* JavaScript
binding; a closure made before that point still refers to the old one, so assignments through one
are invisible to the other. The `threads` benchmark returned 0 instead of 4000 until local mutable
variables were boxed. Pettyjohn et al. list this as step 1 of their transformation and Marshall
keeps it; it is a requirement of first-class continuations, not a property of either convention.

*Annotated 2026-11-06:* the step is Marshall's, not Pettyjohn et al.'s. Their paper does not mention
assignment conversion; it is the first of the six steps in Marshall's "An Unexceptional
Implementation of First-Class Continuations" (R168).

### After Stage 2b increment 1 — the compiler tier

**R15. Declining individual procedures that mention `call/cc` is unsound. The `btsearch`
benchmark returned a wrong answer, not an error.**
The first compiler tier declined any procedure that referenced a control-transferring global and
compiled the rest. That looked safe and was not. In `btsearch`, `in-range` was correctly declined,
but `btsearch` and `enumerate` were compiled — and both sit in the *dynamic extent* of the capture
and must be re-entered when the search backtracks. A compiled frame cannot be re-entered, so the
program silently produced the wrong pair instead of failing.

The property that actually matters is not "does this procedure mention `call/cc`" but **"can a
capture occur within this frame's dynamic extent"**, which per-procedure inspection cannot answer.

*Consequence:* the rule is now coarser — if *any* definition in a compilation unit references a
control global, the whole unit is left interpreted. That is sound for a self-contained unit and is
what the four non-continuation benchmarks need. It is still not sound in general, because a
compiled procedure can call into another unit that captures within its extent. **Until compiled
frames are re-enterable the tier is opt-in and off by default**, and making them re-enterable via
the unwind protocol chosen in Stage 2a is now the top of increment 2.

The differential suite had passed before this was found, because its cross-tier cases used `apply`
rather than `call/cc`. `btsearch` is now a test, alongside one that bypasses the guard and asserts
the result goes wrong — so the guard cannot be weakened later by someone who sees no consequence.

**R16. Compiling the analyzed AST rather than source was the right call, and it replaced the IR the
plan asked for.**
[Stage 2b](#stage-2b--the-compiler-tier) called for lowering to "ANF or CPS over a control-flow
graph". Increment 1 instead consumes the output of `src/core/interpreter/analyzer.js` and lowers it
to a normalized tree that records only the two things code generation actually needs: **tail
position** (which the analyzer does not track — every application is a `TailAppNode`) and
**local versus global** reference.

Consuming the analyzed AST means macro expansion, hygiene, alpha-renaming and internal-definition
hoisting are inherited rather than reimplemented, so the two tiers agree on what a program *means*
by construction instead of by two front ends being kept in step. That is worth more than an
optimizer-ready IR is at this stage.

*Consequence:* the CFG/CPS form is deferred until an optimization actually needs it. The warning in
Stage 2b — that direct AST-to-JavaScript codegen "supports almost no real optimization" — still
stands and still applies to the increment *after* continuation support.

**R17. Reusing the interpreter's own `TailCall` as the tail-call signal made interoperation free.**
Not anticipated by the plan. A compiled tail call returns the interpreter's `TailCall`, which the
interpreter already knows how to continue, and a compiled trampoline already knows how to continue
one returned by an interpreted procedure. Mixed-tier mutual tail recursion therefore works in both
directions with no boundary code, and a compiled procedure marked `SCHEME_PRIMITIVE` is called by
the interpreter without argument conversion — so exact integers stay exact across the boundary.

**Measured:** **5.35x geometric mean** over the Stage 1 interpreter on the four benchmarks the tier
accepts (`fib` 5.8x, `tak` 8.4x, `nqueens` 8.3x, `oddeven` 2.0x). Cumulatively `fib` has gone from
**593 ms at the Stage 0 baseline to 25 ms** — about **23x**. `npm run benchmark:compiled`.

### After Stage 2b increment 1b — primitive inlining

**R18. Inlining primitives more than doubled the tier, from 5.35x to ~12x.**
Profiling the tier put **25% of its runtime in primitive calls and only 17% in the generated code
itself**, plus 11% in resolving globals. A call such as `(+ a b)` was going through a variadic
primitive that allocates a rest array, type-checks each argument and dispatches across the numeric
tower — to add two integers.

Two changes followed, both contained in the compiler:

- **Global resolution** now caches the *frame* holding a binding and reads it with one hash lookup,
  instead of walking the environment chain on every reference. Caching the frame rather than the
  value keeps a later `define` or `set!` observable, because both mutate that frame's map in place,
  and Scheme has no way to remove a binding. (`fib` 25.1 → 20.4 ms.)
- **Primitives are expanded inline** with an exact-integer fast path and a fallback to the real
  primitive, so the numeric tower is preserved rather than approximated — a rational, a flonum, a
  complex or a wrong type all take the fallback and behave exactly as interpreted. Every expansion
  is guarded on the binding, since Scheme allows `+` to be redefined after compilation. The largest
  single part of this was inlining primitives **in tail position**: `(+ ...)` closing a procedure
  body was allocating a `TailCall` for something that cannot tail-call. (`fib` 20.4 → 8.0 ms.)

Result: **~12x geometric mean** where the tier applies, and primitives now measure **0.0%** of the
compiled profile. `fib` has gone from **593 ms at the Stage 0 baseline to about 8 ms — roughly
70–75x.**

**R19. The next optimization the profile suggested was a 7% regression, and the profile was the
reason.**
With primitives inlined, the profile attributed 9.3% to the global accessor, and `fib`'s recursive
self-call looked like the obvious target: call the compiled function directly, guarded on the
binding. Implemented and A/B measured at a larger size, it was **slower** — `fib(30)` 82.7 ms
against 76.7 ms, `tak(22)` 21.3 against 20.5. The accessor is already a single hash lookup that V8
inlines, and the guard's conditional callee costs more than it saves. **It was removed**, with the
reason recorded at the site so it is not tried again.

*Consequence, and a correction to how this document reads profiles:* that profile was taken at a
**9 ms wall time, where the sampling profiler's own overhead was 66% of samples** and inflated
every remaining share. This is the third time in this log that an estimate failed by reasoning from
what looked expensive rather than from an A/B measurement ([R4](#revision-log),
[R8](#revision-log)). The rule going forward: **profile to find candidates, A/B to decide**, and
distrust any profile whose own overhead is a large fraction of the run.

### After the benchmark-validity review

**R20. The benchmark suite was overfitted to the optimizations, and the reported speedups do not
transfer. Measured.**
Prompted by the question "how do we know these are the right benchmarks", a coverage comparison and
a macro-benchmark on the repository's own Scheme gave the answer: they are not, and we do not.

| | microbenchmarks | the repo's own `.scm` test files |
|---|---|---|
| distinct callables exercised | **16** | **136** |
| share of calls on a primitive the compiler inlines | **98.0%** | **34.2%** |
| compiler tier speedup | **~12x** | **1.39x** per-file geometric |

Every optimization since Stage 0 was chosen by measuring against eight microbenchmarks that *I*
wrote in Stage 0, so the suite and the optimizations were fitted to each other. The fifteen
primitives inlined in increment 1b account for 98% of primitive calls in those benchmarks and 34%
in real code. `fib` is literally `<`, `+`, `-` on small integers.

*Consequence:* **the ~12x figure should be read as an upper bound on hot numeric loops, not as what
a program will see.** The fast paths only fire when both operands are `bigint`, so a flonum- or
rational-heavy program gets close to none of it — and nothing in the suite would have revealed that.
Stage 1's gains are better founded, because the *evaluator node-type* distributions do match real
code closely (`TailAppNode` 44% against 45%, `IfNode` 11% against 18%), and Stage 1 targeted
dispatch mechanics rather than particular primitives.

**R21. The macro-benchmark's first two versions were both wrong, in instructive ways.**
- Version one swept the environment and compiled the *standard library* before running the
  workload. It reported **0.92x — the tier looking 8% slower than the interpreter.** The cause was
  structural: the workload defines its own hot procedures at run time, after the sweep, so they
  stayed interpreted. Compiling definitions as they appear, the way a tiered runtime would, changed
  the same measurement to 3.79x.
- Version two reported that 3.79x as the headline. But **one file, `tco_tests.scm`, is 95% of the
  total** — a space-usage test running a million-iteration tail loop. The "macro-benchmark" was
  reporting a microbenchmark. Per-file speedups with a geometric mean give every file equal weight
  and yield **1.39x**, with dominant files named so the total can still be read.

*Consequence:* a total over a suite of unequal files reports the biggest file. The benchmark now
reports both, plus the per-file table, and flags any file over 20% of the total.

**R22. Two documentation errors, both found by being asked a direct question.**
- This document and `CHANGES.md` said "four" benchmarks came from Thivierge & Feeley. Their set is
  **seven** (`fib35`, `nqueens12`, `oddeven`, `ctak`, `contfib30`, `btsearch2000`, `threads10`), and
  we have all seven, plus `tak` which I added from the Gabriel set. `CHANGES.md` said "four" and
  then listed six.
- **Our `threads` is not their `threads10`.** Theirs (their Figure 15) uses a vector-based
  doubly-linked queue with a `graft`/`boot` continuation pattern and runs 10 threads × 100,000
  yields, about a million context switches. Mine is a list-based scheduler doing 4,000 yields. Its
  numbers are not comparable to their published table, and it misses the vector coverage theirs
  would have given. Comparability to their tables also requires `canonical` sizes, which nothing
  reported so far has used.

*Consequence:* the canonical sources should come from `ecraven/r7rs-benchmarks`, the Larceny/Gabriel
lineage the paper drew from, rather than from transcribing figures out of a PDF — the program count
was already mis-read off those tables once.

### After running real code across implementations

**R23. The microbenchmarks are unrepresentative of *which optimizations help*, but they are
accurate about *where we stand*. These are different questions and the suite is fit for one of
them.**
Running the repository's own Scheme test files under Gambit and Racket -- the same workload as the
macro-benchmark, timed inside the program with R7RS `current-jiffy` so process startup is excluded:

| measure | microbenchmarks | real code |
|---|---|---|
| slower than Gambit `gsi` | 7–14x | **13.8x** (geometric mean over 21 files, range 4.9–42.4x) |
| compiler tier speedup | ~12x | 1.39x |

So the suite's *standing* against an external implementation transfers almost exactly, while its
*sensitivity to our optimizations* does not. That is the sharpest available statement of what went
wrong: the eight programs are a reasonable sample of Scheme's cost structure in aggregate, and a
poor sample of the specific operations increment 1b optimized.

*Consequence for methodology:* cross-implementation measurement is not only a comparison, it is a
**validity check on the benchmark**. If a program is relatively expensive for us *and* for Gambit
and Racket, the benchmark is measuring something intrinsic to the program; if it is expensive only
for us, it is measuring our implementation. A single-implementation number cannot tell those apart,
which is why every future benchmark should be run cross-implementation before its numbers are
trusted.

**R24. Three measurement bugs in building that comparison, each of which would have produced a
confidently wrong number.**
- **Process timing could not resolve the workload.** Subtracting a measured 21 ms startup from files
  doing 1–3 ms of work clamped every result to zero. Fixed by timing *inside* the program with
  `current-jiffy` and repeating the body 100 times.
- **We were charged for work the others do once.** Our side re-ran `analyze` on every repetition
  while Gambit and Racket ran already-compiled code. That inflated our figure several-fold. Fixed by
  analyzing before the timed region.
- **Racket's clock cannot measure this workload.** Its `jiffies-per-second` is 1,000 against
  Gambit's 1,000,000 — 10 µs of effective resolution per iteration against 0.01 µs — so most files
  were being measured in one to three ticks. The comparison now probes each implementation's clock
  and labels the figure LOW CONFIDENCE rather than presenting arithmetic as measurement.

*Consequence:* all three were found by checking whether a number was plausible rather than by the
measurement failing. A benchmark that produces a number is not a benchmark that produced the right
number.

**R25. The canonical suite found four R7RS conformance gaps on its first run, three of them
previously unknown.**

Step 2 of the benchmark-validity plan vendored the Gabriel/Gambit/Larceny programs from
`ecraven/r7rs-benchmarks` into `benchmarks/r7rs/`. Fifty-one programs were imported; six cannot run
here, for four distinct reasons:

| Gap | Programs blocked | Status before this |
|---|---|---|
| Identifiers containing `.` are rejected by the reader's **extended dot notation**, which turns `foo.bar` into a JavaScript property access. `(define x.y 1)` fails, though R7RS §7.1.1 permits the dot. | `gcbench`, `matrix`, `slatex` | the feature was known, documented and tested; its conformance cost was not |
| `read-char` and `peek-char` return JavaScript strings, not Scheme characters, so `(char? (read-char p))` is `#f`. | `parsing`, `read0` | unknown |
| `equal?` does not terminate on circular structure, which R7RS §6.1 requires. Gambit runs the program in 0.08 s; we hang at every size. | `equal` | unknown |
| `string-set!` throws unconditionally. | `compiler` (not vendored) | known, documented as a deliberate interop trade |

*Consequence:* the conformance audit run in Stage 0 was a survey of what we had implemented, not a
test of whether it behaved. Forty-odd programs written by people with no knowledge of this
implementation found three behavioural gaps in an afternoon.

The dotted-identifier one is the most consequential, and it needs stating precisely: extended dot
notation is a deliberate, documented and tested interop feature
([Interoperability.md](Interoperability.md), `tests/extras/scheme/dot_access_tests.scm`). This is
therefore the *second* instance of the `string-set!` pattern — a trade of R7RS conformance for
JavaScript interop, made on purpose, whose conformance cost was never written down. Both constraints
are now stated requirements, so both trades need an explicit decision rather than an inherited
default. A plausible resolution for this one is narrower than for `string-set!`: dot notation could
fire only where the head is bound to a JavaScript object, leaving `foo.bar` as an ordinary
identifier otherwise. That is a reader change, and it should be measured against the dot-access
tests before being adopted.

**R26. The compiler tier silently returns wrong answers when compiled code calls an interpreted
closure. Single root cause, found by the first run of an independent suite.**

Nine of the forty-one programs failed under the compiler tier while passing under the interpreter:
`pi`, `chudnovsky`, `lattice`, `puzzle`, `destruc`, `earley`, `array1`, `bv2string`, `string`, plus
`maze` with an out-of-range vector index. The minimal reproduction, using only project APIs:

```scheme
(define (hide r x)                       ; from the benchmark suite's common.scm
  (call-with-values
    (lambda () (values (vector values (lambda (x) x)) (if (< r 100) 0 1)))
    (lambda (v i) ((vector-ref v i) x))))
(define (probe) (list (exact? (hide 1 33)) (hide 1 33)))
```

| | `(probe)` |
|---|---|
| interpreter | `(#t 33)` |
| compiler tier, `hide` left interpreted | `(#f 33.0)` |

A value returned from an interpreted closure into compiled code has **JavaScript auto-conversion
applied**: exact integers become inexact JS numbers, and a `BigInt` outside the safe integer range
throws outright, which is what `pi` and `chudnovsky` hit. Everything downstream follows —
`(case k ((33) ...))` stops matching in `lattice`, `equal?` comparisons fail in `destruc` and
`earley`, and a computed vector index goes negative in `maze`.

*Consequence, and the reason this is the most important entry in the log so far:* **none of this
was detectable by the existing suite.** All 2,152 tests pass. All eight microbenchmarks pass. They
pass because those eight programs are self-contained — every procedure they call is one they
defined and the compiler accepted, so nothing ever crosses back from the interpreter — and because
their result checks use numeric `=`, under which `75025.0` and `75025` are indistinguishable. The
canonical programs cross the boundary constantly and check with `equal?`.

This is the R15 shape for a third time: the failure mode of this tier is a *wrong answer*, not an
error. It is also the second time a benchmark found what the tests missed. Fixing it is now the
first item of Stage 2b increment 2, ahead of re-enterable frames, because there is no point making
the tier enableable while it is unsound at the boundary.

**R27. Two harness bugs while building the suite, both caught before they reached a result.**
- The `read` shim took no port argument, so `dynamic`, `read0`, `read1` and `sum1` — which open
  their own data files — silently read the wrong stream and returned wrong answers instead of
  failing. Fixed by accepting an optional port.
- The compiler tier was being pointed at the harness's own prelude, which made `sum` and `tak`
  report inexact results. That is a real compiler defect (the same one as R26) but not one this
  benchmark should be provoking: the prelude is scaffolding, and compiling it would have meant
  reporting a measurement of the test rig as the workload. The prelude is now evaluated
  uncompiled.

Also: `takl` was first sized from the "old inputs" documented in its canonical input file, which
turn out to be `tak(32,16,8)` and did not finish in two minutes here. That looked like an
implementation pathology and was reported as one for about ten minutes. It was a sizing mistake.
Re-sized to 18/12/6, `takl` runs in 880 ms and is the compiler tier's best result on the whole
suite at 27.8x.

*Consequence:* three of the last five measurement errors in this project have been in the
measuring apparatus rather than in what was measured. The suite now runs each program in a child
process under a wall-clock budget, so a hang is reported as a hang.

**R28. The compiler tier has no shippable configuration today, and every speedup this project has
quoted for it was measured in the unsound one.**

R15 established that declining *individual* procedures that reference `call/cc` is unsound —
`btsearch` returned a wrong answer because procedures in the dynamic extent of a capture must be
re-enterable and a compiled frame is not. The recorded fix was a **unit-level** guard: if any
definition in the unit touches a control global, the whole unit stays interpreted.

That guard lives only in `compileProgram`. `tryCompileDefinition` — the incremental entry point —
has no continuation guard at all; it declines only when IR lowering fails, and `lowerLambda`
declines a lambda that references a control global, which *is* the per-procedure rule R15 proved
unsound. Both `benchmarks/run_macro.js` and `benchmarks/lib/r7rs_harness.js` use that path.

Measured, on the canonical suite:

| guard | programs compiling anything |
|---|---|
| per-definition (`tryCompileDefinition`) — **unsound** | 41 of 41 |
| unit-level (`compileProgram`) — **sound** | **0 of 41** |

Zero. `CONTROL_GLOBALS` includes `values`, `call-with-values` and `apply`, and the benchmark
suite's shared `common.scm` defines `hide` in terms of `call-with-values`. One such form anywhere in
a unit disables the tier for the whole program, and `values`/`apply` appear in nearly all real
Scheme.

*Consequences, and this is the most important entry in the log:*

1. **The tier is either unsound or vacuous.** There is no setting in between. "Opt-in and off by
   default" understated this: the configuration that is on is the wrong one, and the configuration
   that is correct does nothing.
2. **Every tier number this project has published was taken in the unsound mode** — the ~12x on
   microbenchmarks (R18), the 1.39x transfer figure (R20), and the per-class figures from the
   canonical suite. They are not fabrications: none of the failing programs capture a continuation,
   so per-procedure declining did not actually mis-execute them. But they were measured in a
   configuration that cannot ship, and every one of them must be re-taken once the guard is sound.
3. **Increment 2 is not "next", it is a prerequisite to measuring the tier at all.** Re-enterable
   compiled frames are what let the guard be both sound and useful. Until then, further codegen work
   is optimizing something whose performance cannot be honestly reported.

*How this was missed:* the unit-level guard was written, documented at length in
`src/compiler/index.js`, and tested — and then the benchmarks were pointed at a different entry
point that does not use it. The doc comment describing the soundness argument sits above a function
neither benchmark calls.

**R29. The compiler tier is a control-flow optimizer, and five of seven workload classes are not
control-flow-bound.**

> [!WARNING]
> **Overturned by R39.** The measurements were taken while named `let`, `do` and internal
> definitions could not be compiled at all, so the hot loop of every fixnum, flonum and vector
> program was interpreted. With `letrec` a core form, fixnum goes 1.01x → **11.95x** and flonum
> 1.30x → **8.94x**. Only the bignum finding survives. The resequencing this entry justified is
> withdrawn.

Per-class, from the canonical suite:

| Class | tier speedup | what dominates once calls are cheap |
|---|---|---|
| call | **4.17x** (`takl` 25.6x) | — this is what it removes |
| flonum | 1.35x | generic primitive dispatch; inline fast paths guard `bigint` only |
| list | 1.34x | allocation and standard-library calls |
| continuation | 1.04x | compilation largely declined |
| fixnum | **0.98x** | BigInt arithmetic itself |
| string | 0.97x | already at or ahead of the references |

The cleanest evidence is a matched pair and a matched contrast. `fib` gets 5.60x and `fibfp` 7.06x —
same shape, different numeric type, both win, because both are call-bound. `sumfp` 0.99x, `mbrot`
1.02x and `fft` 1.02x are loops where arithmetic dominates and calls do not. `sum` at 0.98x is the
purest case: its body is already entirely inlined primitives, so what remains is V8's BigInt
addition, which no amount of better code generation touches.

*Consequence:* the plan's premise — that removing ~95% interpretive overhead is broadly valuable —
holds for call-heavy code and not elsewhere. **Value representation moves ahead of further codegen
work**: fixnums as JS numbers with checked promotion, and flonum fast paths in `inline.js`, are what
unblock the non-call classes. Two cheap follow-ons are implied:

- The founding profile (`AppFrame.step` 23%, "~95% overhead, ~2% real work") was taken on `fib`,
  one program from the suite later shown to be overfitted. **Re-profile per workload class.** A
  `sumfp` or `pi` profile almost certainly looks nothing like it.
- `graphs` measured **0.84x** — a real regression under the tier. Under the Pareto rule adopted for
  this project (ship when at least one class improves and none regresses), the list class does not
  currently pass.

**R30. Mixed-tier execution is the steady state, not a transition, so the tier boundary is a
component that has to be designed.**

Compilation coverage is low and uneven — `puzzle` 1/21 definitions, `graphs` 3/18, `mbrot` 1/6,
`nboyer` 3/7 — and high coverage does not rescue the result: `scheme` compiles 86 of 112 for 1.03x,
`dynamic` 145 of 232 for 1.01x. Two independent problems: not enough is compiled, and what is
compiled often does not help (R29).

This reframes R26. The compiled→interpreted edge was built as a *JavaScript* boundary, reusing
`createClosure`'s JS-callable wrapper with its `unpackForJs` conversion, while the tail-call edge got
a proper Scheme boundary via the `TailCall` reuse celebrated in R17. There are two boundaries and
only one was designed. With most programs 5–20% compiled that edge is crossed constantly — it is the
common case, not an edge case. Note also that *every* canonical program routes its result through
the interpreted `hide`, which is exactly why a single conversion defect took out ten of them.

*Consequences:*

- Compiled code needs its own internal calling path to interpreted closures that never reaches
  `unpackForJs`. Correctness first; then measure the boundary's **cost**, which nobody has.
- **AOT-compiling the standard library (increment 5) rises in value.** Symbolic code leans on `map`,
  `assoc` and `append`, all interpreted Scheme, so each is a boundary crossing. This may matter more
  for the list class than any codegen change.
- **Compilation coverage becomes a reported metric**, with a histogram of decline reasons — we have
  printed "N/M compiled" since increment 1 and never acted on it. Better still, report the share of
  *runtime* spent in compiled code rather than the share of definitions.
- Convention B's 4.09x code-size cost buys re-enterable twins for capture, and the continuation
  class currently returns 1.04x. That is not a reason to revisit B, whose rationale was DevTools
  stack fidelity — but it is a reason to generate the twin **lazily** rather than eagerly for every
  procedure.

**R31. The string representation is a measured advantage, which changes what increment 4 should
build.**

We are **faster than both references** on `string`, at 0.3x of Gambit and 0.5x of Racket — the only
class where we lead. The cause is the representation: Scheme strings are JavaScript strings, so V8's
rope representation makes `string-append` close to free.

That is the *same* decision that makes `string-set!` throw. Increment 4 proposes a mutable
`SchemeString` holding a character array, which done naively trades away the one class where we are
ahead.

*Consequence:* the design should be **immutable-until-mutated** — keep the JavaScript string as the
representation and explode to a mutable character array only on first `string-set!`. Read-mostly
code, which is nearly all Scheme string code, keeps today's performance; the cost is paid only by
programs that actually mutate. The earlier framing of this as "a `SchemeString` wrapper with a
mutable char array and a cached JS-string projection" has the default backwards.

**R32. The boundary conversion was fixed, and it had been corrupting the *measurements* as well as
the answers.**

Increment 2a. Compiled code now reaches an interpreted closure through a new raw entry point
(`SCHEME_RAW_CALL` in `values.js`, `R.invoke` in `src/compiler/runtime.js`) that converts nothing,
instead of through the closure's JavaScript-facing wrapper. Nine of the ten failing canonical
programs recovered; `maze` did not, and is a separate defect — see below.

The surprise was the performance. Fixing a correctness bug made the compiler tier **substantially
faster**:

| | before | after |
|---|---|---|
| `fib` | 5.60x | **23.67x** |
| `tak` | 9.35x | **29.78x** |
| `ack` | 8.53x | **23.63x** |
| call class | 4.17x | **6.69x** |

The mechanism is worth stating because it generalises. Every canonical program passes its input
through the interpreted `hide`, so every program's working value was being converted from `BigInt`
to a JavaScript number on the way in. The inline fast paths in `src/compiler/inline.js` are guarded
on `typeof x === 'bigint'`. A converted input fails that guard **on every operation for the whole
run**, so the entire program fell back to the generic tower primitives. The bug was not just
returning wrong answers; it was quietly disabling the single optimization the tier depends on.

*Consequence:* a correctness defect at a type boundary can masquerade as a performance ceiling. The
per-class table in R29 was measured through it and has been re-taken.

**R29 survives the correction, and sharpens.** The revised classes:

| Class | tier speedup | range |
|---|---|---|
| call | **6.69x** | 1.02x – 29.78x |
| flonum | 1.34x | 0.98x – 6.59x |
| list | 1.27x | 0.96x – 3.68x |
| bignum | 1.11x | 0.99x – 1.24x |
| continuation | 1.07x | 0.98x – 1.16x |
| string | 1.05x | 0.99x – 1.13x |
| fixnum | 1.01x | 0.98x – 1.05x |
| vector | 1.01x | 0.98x – 1.04x |

The gap between the call class and everything else *widened*, from 4.17-against-1.35 to
6.69-against-1.34. The conclusion that value representation must precede further codegen work
therefore stands unchanged, and the resequencing in `ROADMAP.md` stands with it. The `graphs`
regression noted in R29 is gone (0.84x → 1.04x); `earley` is now the mildest regression at 0.96x.

*Also worth recording:* the fix is Pareto-positive by the rule this project adopted — one class
improved by 60%, none regressed.

**R33. `maze` fails under the tier for a second, unrelated reason, still open.**

> [!NOTE]
> **Wrong — corrected by R34.** It is not a second reason and it is not unrelated. It is the
> continuation unsoundness of R15/R28, reproduced in the wild. The narrowing below is accurate; the
> conclusion drawn from it was not.

Narrowed but not solved, recorded so the next attempt does not start over:

- Three definitions each cause it alone: `make-maze`, and `pmaze` and `run`, which call it. So the
  defect is in `make-maze`.
- The **generated code is correct** on inspection: `let*` initialisers are emitted in source order
  and the body ends with `return new R.TailCall(G10(), [cells, entrance, exit])`, `G10` being
  `vector`.
- Calling the compiled `make-maze` directly and driving its tail-call chain by hand **produces the
  right answer** — nine hops ending in `vector` with three arguments.
- It fails only when called from interpreted code, which reaches it through
  `continueApplication`'s `TailCall` branch.

So the defect is in how a tail-call chain returned by a compiled procedure is driven by the
interpreter, not in what the compiler generated. Two candidate suspects, neither confirmed: the
chain passes through a two-argument inner `let` (`$fn8`), and it terminates in a *primitive* rather
than a closure.

A hypothesis that was tested and **disproved**, so nobody repeats it: `make-maze` rebinds `walls` in
an inner `let*` that shadows an outer one, which looked like an obvious culprit. Five shadowing and
ordering cases were written against both tiers and all five agree.

**R34. `maze` is not a compiler defect. It is R28's unsoundness producing a wrong answer in the
default benchmark configuration, on a program that never mentions `call/cc`.**

R33 concluded that the defect lay "in how a tail-call chain returned by a compiled procedure is
driven by the interpreter." That was wrong, and it was wrong because the investigation stopped at
the point where the evidence was still consistent with two explanations.

What the evidence actually was: the same compiled `make-maze`, in the same environment, returns the
right maze when its tail-call chain is driven by hand or by `R.settle`, and `#f` when driven by the
interpreter. R33 read that as a defect in the interpreter's driving. Tracing the interpreter's
tail-call branch showed something else — the chain simply *stops* three hops in, and the next thing
to run is `call-with-current-continuation`:

```
[TC] from make-maze  -> anonymous  args 1     ; $fn0(cells)
[TC] from anonymous  -> anonymous  args 1     ; $fn1(walls)
[TC] from anonymous  -> anonymous  args 0     ; $fn2()  -- calls dig-maze, and stops
[TC] from call-with-current-continuation -> anon args 0
```

`dig-maze` wraps its loop in `call/cc` and aborts early with `(quit #f)`
(`benchmarks/r7rs/src/maze.scm:277`). Compiled `make-maze` returns `#f` — the escape value itself.
The escape unwinds past `make-maze`'s compiled JavaScript frame, which has no representation on the
interpreter's frame stack and so cannot be resumed, and `#f` becomes `make-maze`'s result instead of
`dig-maze`'s.

Minimal reproduction, now a test:

```scheme
(define (escaper n)
  (call/cc (lambda (quit) (if (> n 0) (quit 'escaped)) 'normal)))
(define (caller n) (cons (escaper n) '(tail)))
(caller 1)
```

| | result |
|---|---|
| interpreted | `(escaped tail)` |
| `caller` compiled | `escaped` |

When the escape is not taken both tiers agree, which isolates it precisely.

*Why this matters more than a compiler bug would.* `caller` does not mention `call/cc`, so
`lowerLambda` compiles it without hesitation — the per-procedure rule R15 proved unsound. This is
the **second** instance after `btsearch`, and it is more damning than the first for three reasons:

1. It is an **escape**, not a re-entry. R15 was explained in terms of re-entering a frame when a
   search backtracks, which reads like an exotic case. Escaping early from a loop is not exotic; it
   is what `call/cc` is mostly used for in ordinary Scheme.
2. It is happening **right now**, in the configuration both benchmark harnesses use, and it is the
   only remaining wrong answer on the canonical suite.
3. The compiled procedure is two call levels away from the capture. No local inspection of
   `make-maze` would suggest it is unsafe.

*Consequence:* there is no fix for `maze` short of increment 2b. The remaining wrong answer on the
suite is the guard, not the compiler, and R28's "unsound or vacuous" is now a measured statement
about a real program rather than an argument about `CONTROL_GLOBALS` membership.

**One option worth weighing before increment 2b**, because it is small and strictly better than
either current mode: replace the whole-unit veto with **call-graph reachability**. `lowerLambda`
already returns each procedure's global references, so a fixpoint can decline any procedure that
reaches a control global transitively. `make-maze` would be declined (it reaches `dig-maze`); `fib`
would still compile. It is not sound in general — a callee arriving as an argument is invisible to
it — so it would not permit enabling the tier by default. But it would make the tier simultaneously
useful and far harder to trip, which neither current setting manages, and it would make the
benchmark numbers mean something in the meantime.

*Process note:* R33 was published as a finding after the narrowing but before the mechanism was
established. The narrowing was sound and is preserved above; the conclusion was a guess dressed as
a result. The tell was available at the time — "correct by hand, wrong through the interpreter" has
at least two explanations, and only one of them had been checked.

**R35. The continuation guard is now a call-graph closure. The tier compiles 88% of what the unsound
rule compiled, and both known unsound shapes are caught.**

Increment 2b′, the interim before re-enterable frames. `src/compiler/safety.js` decides which
definitions a continuation could be captured inside, by closing the control-global rule over the
call graph rather than over one procedure's text or over the whole unit.

A procedure is declined if it can reach a control global: directly, through another definition in
the same unit, through an interpreted closure already in the environment (which reaches into the
standard library), or — under `strict`, the default — by calling a callee it cannot name, because a
parameter may be anything. Reasons are paths, which makes them checkable by a reader:

```
run -> pmaze -> make-maze -> dig-maze -> references 'call-with-current-continuation'
```

**Measured on the canonical suite**, definitions compiled out of 754:

| rule | compiles | sound against `maze` | sound against `btsearch` |
|---|---|---|---|
| per-definition (`tryCompileDefinition`) | 425 | no | no |
| reachability, `strict: false` | 418 | **yes** | no |
| **reachability, `strict: true`** | **375** | **yes** | **yes** |
| whole-unit veto (`compileProgram`, before) | **0** | yes | yes |

So the cost of catching both shapes is **12% of compiled definitions** against the unsound rule, and
the gain against the sound one is everything, because the sound one compiled nothing. R28's "unsound
or vacuous" no longer describes the tier.

`maze` now returns the right answer — the last wrong answer on the canonical suite — at 1.42x with
46 of its 69 definitions compiled. `fib` is unaffected at 26.5x.

**What this is not.** It is not soundness, and it must not be read as permission to enable the tier
by default. A global rebound *after* compilation to something that captures is invisible to an
analysis that ran before it, and compiled code resolves globals through a live accessor, so it would
call the new binding. That hole is closed only by re-enterable frames — increment 2b — which remains
the real fix and makes this module unnecessary. There is a test asserting this limitation so that
nobody mistakes the analysis for a proof.

*Consequence for the numbers:* both benchmark harnesses now compile through this guard, so figures
taken from here on are measured in a configuration that is at least defensible. The macro transfer
test moved 1.39x → **1.43x**, which is to say the unsound rule was not buying anything on real code
either.

*Consequence for the tests:* `CONTINUATION_CASES` previously asserted that the whole unit was
declined and that **nothing** was compiled. That contract was satisfiable only by a rule that never
compiles anything, which is how it hid R28. It now names, per case, the procedures that must be
declined — and deliberately does *not* list `fail` in the backtracking case, because `fail` captures
nothing, reaches nothing that does, and compiling it is correct.

**R36. The compiler cannot lower a named `let`, a `do` loop, a `letrec` or a `case`. This, not the
continuation guard, is the largest cause of low compilation coverage.**

> [!NOTE]
> **Diagnosis corrected by R38.** The finding — that these forms cannot be lowered, and that this
> dominates the guard as a cause — is right. The framing, "extend the IR over `ScopedVariable`", is
> wrong: it is not a missing syntactic case but deferred hygiene resolution, and the fix belongs in
> the expander, not the IR.

Found while tuning R35's guard, by checking a suspicion instead of acting on it. `sum` compiles none
of its hot code and returns 1.00x under every configuration tried; the guard looked responsible.
It is not. `lowerLambda` reports `unsupported node: ScopedVariable` for all of these:

| form | lowers? |
|---|---|
| plain recursion, `let`, `let*`, `cond`, `when`/`unless`, `and`/`or`, internal defines | yes |
| **named `let`** | **no** |
| **`do`** | **no** |
| **`letrec`** | **no** |
| **`case`** | **no** |

Across the canonical suite, definitions the compiler refuses for reasons *other* than the guard:

| reason | definitions |
|---|---|
| **`unsupported node`** | **150** |
| not a procedure (a `define` of a value) | 129 |
| names a control global | 50 |

So `sum`'s loop was never compiled, `lattice`'s `case` dispatch was never compiled, and the
`fixnum` class's 1.00x has been measuring the interpreter all along. Named `let` and `do` are among
the most common loop forms in Scheme, and `letrec` is what several macros expand into.

*Consequence:* extending the IR over `ScopedVariable` is now the highest-value coverage work, ahead
of anything in code generation, and it should be done before the per-class table is read as evidence
about what compilation is worth. It is queued in `ROADMAP.md` as increment 2c.

*Process note:* this is the second time in two days that a plausible cause was nearly recorded as a
finding without being checked (see R34). The check took one script: lower eleven common forms and
print which ones fail.

**R37. The guard's cost is real reachability, not false positives.**

Two refinements were made to R35 after measuring, both aimed at *not* declining things needlessly:

- A call to a local bound to a lambda in the same lowering — what a named `let` and an internal
  procedure definition produce — is a callee the pass can name, so it no longer counts as unknown.
  Knownness is computed during lowering and carried on the IR node, so it follows through `if`,
  `seq`, `let` and `letrec` rather than being a special case at the call site.
- A local that is both called and `set!` is unknown again, because the binding that was lowered is
  not necessarily what the call reaches.

Neither changed the suite total, which is the useful part of the result: **375 of 425 both before
and after**, so the 12% the guard costs is genuine reachability rather than imprecision. The
breakdown of what it declines:

| reason | definitions |
|---|---|
| calls a callee it cannot name | 95 |
| reaches a control global transitively | 51 |
| names one directly | 50 |

**R38. Increment 2c: hygiene resolution moved to expansion time, where the literature says it
belongs. Lowering is now unblocked completely — and that exposed a blind spot in the safety
analysis that had been flattering its coverage.**

R36 framed `ScopedVariable` as four missing cases in the IR. It is not a syntactic gap at all. The
analyzer creates one at a single site (`analyzer.js:229`) for a **free reference that still carries
its hygiene scope marks**, and `ScopedVariable.step` re-runs the sets-of-scopes resolution *on every
evaluation*.

Every system in `docs/hygiene.md`'s own reference list completes resolution during expansion —
Kohlbecker et al. (1986), Clinger and Rees (1991), Dybvig et al. (1992), Flatt (2016). The universal
pipeline is `expander → fully-expanded core language → compiler`, and the compiler never receives a
syntax object. That document already describes "Resolution" as step 3 of *The Expansion Process*.
Only the code disagreed.

*Annotated 2026-11-06:* that reference list holds Clinger's "Hygienic Macros Through Explicit
Renaming" (1991), not Clinger and Rees's "Macros That Work" (1991), and Dybvig, Hieb and Bruggeman's
article is dated 1993, not 1992. Every one of the papers resolves during expansion, so the conclusion
stands (R168).

Measured before changing anything:

| | |
|---|---|
| `ScopedVariable` evaluations across the whole 2,188-test suite | **3,966** |
| resolutions that found a scoped binding | **0** |
| identifiers involved | `car`, `cdr`, `list`, `memv` — ordinary stdlib globals from macro templates |

The misses are not luck. Locals are alpha-renamed, so a plain name can only denote a global, and the
runtime fallback was `env.lookup(name)` — exactly `VariableNode(name)`. Referential transparency was
verified to still hold under local shadowing.

So `analyzeVariable` now resolves at analysis time and emits a `VariableNode` on a miss. The path
that *does* resolve is left resolving at run time, deliberately: it has never been observed to fire,
and an unobserved path is not one to move on the strength of an argument.

**Result: the `unsupported node` category is gone.** Definitions the compiler can lower went
**425 → 573** of 754. Named `let`, `do`, `letrec` and `case` all lower.

**And the count of definitions actually compiled fell, 375 → 282.** That is not a regression; it is
the removal of a blind spot. `unsafeDefinitions` **skipped every definition it could not lower**
(`if (facts !== null) local.set(...)`), so 150 procedures were invisible to the reachability
analysis — they could neither be flagged unsafe nor propagate unsafety to their callers. R35's
"375, and both known unsound shapes caught" was true about those two shapes but rested on an
incomplete call graph. **282 is the honest number.**

The canonical suite remains fully correct, and per-class the tier is flat to slightly down: call
5.42x → 5.16x, list 1.13x → 1.09x, flonum 1.36x → 1.30x, fixnum 0.99x → 1.01x.

**What still blocks the coverage win**, and it is not hygiene any more: a named `let` expands to
`((letrec ((tag (lambda ...))) tag) val ...)`, and `letrec` expands by Petrofsky's list-based method

```scheme
(let ((var 'undefined) ...)
  (let ((temp (list init ...)))
    (begin (set! var (car temp)) (set! temp (cdr temp))) ...
    (let () . body)))
```

so the loop variable is bound to `'undefined` and receives its lambda through `(car temp)`. No local
analysis can see that the callee is the lambda two forms up — the laundering through a list defeats
it by construction. `sum`, `nqueens` and `puzzle` therefore still compile nothing.

*Two diagnoses were wrong on the way here and both were caught by measuring rather than reasoning:*
that `ScopedVariable` was a missing syntactic form (R36), and that the assignment-poisoning rule was
what declined named `let` — removing it changed the suite total by exactly zero. Third time in two
days (R33, R36, this). The measurement is cheap; the reasoning is not reliable.

**R39. `letrec` is a core form again, and it overturns R29. The compiler tier is not a
control-flow optimizer — it looked like one because every hot loop in the suite was uncompilable.**

Increment 2c′, taken as option (a): stop implementing `letrec` and `let` as library macros and let
the native analyzer handlers produce them, with `LetRecNode` rebuilt as a multi-binding node that
survives into the IR.

**The headline is a reversal.** R29 concluded, on measurements, that "the compiler tier is a control
flow optimizer, and five of seven workload classes are not control-flow-bound", and that value
representation must therefore precede further code generation. That conclusion was drawn while
named `let`, `do` and internal definitions **could not be compiled at all**, so the hot loop of
every fixnum, flonum and vector program in the suite was running interpreted. The tier was not being
measured; the interpreter was.

| Workload class | R29 / after 2c | after 2c′ |
|---|---|---|
| fixnum | 1.01x | **11.95x** |
| flonum | 1.30x | **8.94x** |
| vector | 1.01x | **4.32x** |
| list | 1.09x | **1.60x** |
| call | 5.16x | 5.55x |
| string | 1.05x | 1.24x |
| bignum | 1.11x | 1.11x |
| continuation | 1.06x | 1.06x |

Programs: `sum` 0.99x → **5.71x**, `nqueens` 0.97x → **27.0x**, `puzzle` 1.01x → **5.83x**,
`browse` 0.99x → **23.5x**, `array1` → **18.8x**. All 41 still correct.

*What survives from R29:* bignums stay flat at 1.11x, so "BigInt arithmetic dominates and code
generation cannot reach it" is right **for actual arbitrary-precision work**. What does not survive
is the generalisation to small-integer code — `sum` was the flagship example of it and now gets
5.71x. **The resequencing R29 justified — value representation ahead of codegen — is no longer
supported by its own evidence** and is withdrawn pending re-measurement. The worst classes are now
continuation (1.06x), bignum (1.11x) and string (1.24x).

*The interpreter got faster too*, which was not the goal: `lattice` 18.7 → 10.7 ms, `graphs` 1.00 s
→ 662 ms, `earley` 2.10 → 1.59 s, `destruc` 521 → 432 ms. That is the removed cost of the old
expansion — a `ScopedVariable` registry lookup per reference, plus allocating and walking a list to
deliver each lambda.

*Annotated 2026-11-06:* the list-based `letrec` is Oleg Kiselyov's `letrec^^`, posted in May 2001 in
a comp.lang.scheme thread Al Petrofsky started, not Petrofsky's (R168). The same holds for the next
paragraph.

**Why this was a library/core boundary problem, not a language-choice problem.** `letrec` is a core
form in every serious Scheme — Chez, Racket, Guile — and their expanders are written in Scheme.
R7RS §4.2 *specifies* the derived forms by macro definitions, but implementations are free to
implement them natively, and the ones that compile well all do. Petrofsky's list-based `letrec` is a
**portability** technique: it achieves R7RS `letrec` semantics using only `let`, `set!` and list
operations, which is exactly what you want when your Scheme lacks `letrec` and exactly what you do
not want inside the implementation of one. Routing every lambda through `(list ...)` and
`(car temp)` erases the binding structure the compiler needs.

Compilers go further and deliberately *recover* that structure: Waddell, Sarkar and Dybvig, "Fixing
Letrec" (2005), classifies `letrec` bindings so unassigned lambdas become directly callable, and
Guile's `<fix>` node is that analysis. The multi-binding `LetRecNode` here is the same treatment.

**The rule this leaves behind**, and the answer to "what else has this problem": a macro may expand
into core forms, but it must not **encode binding structure in runtime data**. Audited across every
derived form, after this change: `and`, `or`, `let*`, `letrec*`, `cond` (including `=>`), `case`,
`when`, `unless`, `do`, named `let`, `let-values` and `delay`/`force` are all clean.
`parameterize` and `guard` are not, and correctly so — they involve continuations by nature.
`case-lambda` is genuinely higher-order. Only `define-record-type` is worth revisiting.

**Two latent bugs surfaced, both invisible while the macros shadowed the handlers:**

- `analyzeLetRec` read its body with `cdddr` instead of `cddr`, dropping the first body expression.
  Nothing had ever reached it.
- `analyzeLet` desugared a named `let` to `(letrec ((tag ...)) (tag val ...))`, putting the
  initializers **inside** the scope of the loop name. R7RS puts them outside —
  `((letrec ((tag ...)) tag) val ...)` — and the difference is observable: `(let - ((n (- 1))) n)`
  called the loop instead of negating. That is Al Petrofsky's pitfall 8.1, and
  `tests/core/scheme/r7rs-pitfalls.scm` caught it immediately.

Thirteen behavioural tests were written **before** the change, pinning R7RS `letrec` against
`letrec*` — `(letrec ((a 1) (b a)) b)` must not yield 1 — plus init ordering, mutual recursion,
named `let`, `do`, and `call/cc` inside an initializer. They passed against the macro
implementation first, which is what made them a contract rather than a description.

**R40. Increment 2b, first half: a capture that crosses a compiled frame is now refused instead of
answered wrongly. The tier's failure mode is no longer silent.**

Investigating 2b turned up a problem the Stage 2a prototype did not have, because that prototype was
compiled-only. In the real system the two tiers must share **one** continuation representation, and
they do not:

- A continuation *is* the interpreter's frame stack — `createContinuation(registers[FSTACK])`.
- Compiled procedures are not in it. They run in JavaScript stack frames.
- When compiled code calls interpreted code, `runWithSentinel` starts a nested run over
  `[...parent, SentinelFrame]`, and `filterSentinelFrames` drops that marker from any continuation
  copied out of it.

So a capture below the boundary produces a continuation from which **everything the compiled caller
had left to do is simply absent**. That is precisely how `maze` returned `#f` (R34) and `btsearch`
returned the wrong pair (R15). Both produced a plausible value rather than failing.

Full re-entry needs a capture protocol that propagates *outward* through the boundary before the
continuation can be built — the compiled caller must reify its own frame and return an unwind
sentinel, repeatedly, up to the outermost compiled entry, which then hands the collected frames to
the interpreter to splice in. That, plus a resumable twin of every emitted function, is the second
half and is a substantial piece of work.

This entry is the first half, and it is worth having on its own. The sentinel now records whether it
marks a *compiled* boundary, and `CallCCNode.step` scans for one before capturing. If it finds one
it throws, naming the cause. Measured on the reproduction from R34:

| | before | after |
|---|---|---|
| guard on | `(escaped tail)` | `(escaped tail)` |
| guard bypassed | **`escaped`** — silently wrong | refused, with an explanation |

*Why this matters beyond tidiness.* The call-graph guard of R35 is explicitly **not sound**: a
global rebound after compilation is invisible to it, and so is a callee that arrives as an argument
where the strict rule cannot see it. Those holes previously produced wrong answers. They now produce
errors. **The tier's remaining unsoundness has been converted from silent to loud**, which is the
difference between a bug you find and a bug you ship.

It does *not* let the tier be enabled by default. Refusing a valid R7RS program is not an acceptable
end state, so the guard still has to decline. That is what the second half buys.

*Also fixed on the way:* `filterSentinelFrames` matched on `constructor.name === 'SentinelFrame'`,
so any sentinel carrying extra information would have stopped being filtered and would have been
executed while restoring a continuation. It now matches on a property.

**R41. The resumable form of every compiled procedure now exists and is verified against the fast
form. Code size is 2.21x, not the 4.09x the bake-off predicted, and runtime speed is unchanged.**

The second half of increment 2b has two parts: a resumable copy of every procedure, and the capture
protocol that suspends into it. This entry is the first part.

**Why a second copy at all.** A compiled procedure is straight-line JavaScript, which is what makes
it fast and also what makes it impossible to re-enter half-way through — a JavaScript function
cannot be resumed at a statement in the middle of its body. So each procedure is emitted twice: once
in the fast form, and once as a state machine over its own call sites, entered as `($pc, $f)`. The
state machine runs only while a continuation is being reinstated, so it can be slow; the cost is
code size, paid once at compile time, rather than speed, paid on every call.

**Structure.** `src/compiler/resume.js` subclasses the fast-path emitter and overrides *only*
control flow. Everything about expressions — inlined primitives, global accessors, temporaries, rest
arguments — is inherited, so the two forms cannot drift apart in what they compute. Making that work
needed one extraction: `ProcedureEmitter` moved to `src/compiler/emitter.js` so that `codegen.js` and
`resume.js` could both import it without a cycle.

Two things had to differ beyond `if` and calls, and both were found by running the twin rather than
by reading it:

- A **rest parameter** must not be rebuilt from a JavaScript argument array. The twin takes no
  argument list; everything arrives in `$f`, already converted.
- A **nested procedure** must be emitted as an assignment, not a declaration. A function declaration
  inside a `switch` case only takes effect when that case runs, and resuming jumps straight to a
  later block — so the name would have been undefined. As an assignment to a declared variable it is
  spilled and restored like anything else.

That second one matters more than it sounds. A `let` body, a named `let`'s loop and every anonymous
procedure become nested procedures, so **most call sites in a program are inside one**. Without
their own resumable forms, a continuation captured in the commonest place in a program could not be
resumed.

**Measured:**

| | |
|---|---|
| code size, fast form + twin against fast form alone | **2.21x** (the bake-off predicted 4.09x) |
| `fib` / `nqueens` / `sum` compiler-tier speedup | 26.98x / 28.27x / 5.72x — unchanged |
| tests | 2,216 passing |

The size came in better than predicted because the emitted code is already factored into nested
procedures, so a twin duplicates a body rather than a whole monolithic state machine.

**Verification.** Ten differential cases run each procedure's fast form and its twin from block 0
and require the same answer — recursion with two call sites, tail recursion, named `let`, nested
conditionals, allocation, a call in a `let` initializer, `let*`, mutual recursion, and a rest
parameter with and without extra arguments. Entered at block 0 with its arguments in a frame, a twin
is just another way to call the same procedure, which makes this a cheap and direct check that the
two copies agree.

**Still to come**, and it is what actually turns the tier on: the capture protocol. `call/cc`
currently refuses when it finds a compiled frame. It must instead begin an unwind — returning the
sentinel out through the compiled/interpreted boundary, each compiled frame reifying itself on the
way out, up to the outermost compiled entry, which splices the collected frames into the
interpreter's stack as frames that resume through `$resume`. The runtime side of that (`UNWIND`,
`reify`, the frame record) is in place and the generated code already calls it; nothing produces an
`UNWIND` yet.

**R42. The capture protocol is built on the interpreter side and stops one step short on the
compiler side, for a reason worth recording.**

The design, now implemented in `src/core/interpreter/unwind.js`:

1. `call/cc` finds a compiled boundary beneath it, records what it needs to finish later
   (`{lambdaExpr, fstack, env, boundary}`), and throws `CaptureUnwind` to abandon the nested run.
2. `run` catches it and returns the `UNWIND` sentinel to whoever called in — compiled code.
3. Compiled code checks for `UNWIND` after every non-tail call, spills its locals and resume point
   with `reify`, and returns `UNWIND` so its own caller does the same.
4. `continueApplication` sees `UNWIND` from a compiled callee, splices the reified frames in where
   the boundary sat — outermost first, since the interpreter pops from the end — and applies the
   receiver to a continuation built from the completed stack.
5. Reinstating runs those frames through `CompiledFrame`, which calls the procedure's resumable form
   with the slots **copied**, so a second invocation cannot see what the first assigned.

Steps 1, 2, 4 and 5 are implemented and the protocol is layered correctly: the interpreter owns it,
and `src/compiler/runtime.js` only re-exports `UNWIND` and `reify` so generated code can reach them.

**Step 3 is not finished, and the obstacle is naming.** The resumable form restores its locals with
`({ a, b, $t7, ... } = $f)`, so the fast form must spill under *those* names. It does not: temporaries
are allocated from a counter shared across both emissions, so the fast form holds a value in `$t3`
where the twin expects `$t13`. The two forms traverse the same IR in the same order and would agree
on names if each allocated temporaries from its own counter — but `branch()` and the value-position
`if` create sub-emitters that must share their parent's counter, and a nested procedure must not
share it, so this is a small, careful change rather than a one-liner.

Until it lands, a compiled procedure that sees `UNWIND` **throws**, naming the limitation. That
keeps the previous guarantee: the tier's remaining unsoundness is loud, never silent. An
intermediate state where the sentinel leaked into a result was briefly present during this work and
was caught by running the escape case -- `(Symbol(scheme.unwind) tail)` where `(escaped tail)` was
expected -- which is exactly the failure mode all of this exists to prevent.

*What is verifiably true now:* 2,216 tests, 219 chapter-conformance tests and 982 chibi-conformance
tests pass; the compiler tier's measured speedups are unchanged (`fib` 19.4x, `sum` 5.78x, `maze`
2.36x); and every piece of the protocol except the fast form's spill is in place and layered so that
the interpreter does not depend on the compiler.

**R43. The capture protocol is finished, and relaxing the guard it was built to replace turned out
to be a performance decision rather than a correctness one.**

Step 3 of R42 — the fast form spilling its locals under the names the resumable form restores — is
done, and the naming problem was worse than R42 described. Two things had to line up, not one:

*Temporary numbering.* Each **emission** now counts from zero (`procedureScope` in
`src/compiler/emitter.js`), so the fast form and the resumable form reach the same name for the
same value. Sub-emitters for a branch or a value-position `if` share their parent's counter; a
nested procedure gets a fresh one. The first attempt shared one counter object between a
procedure's two emissions, so the second continued the first's numbering — visible immediately as
`$t4` in one form against `$t0` in the other.

*Procedure naming.* Counting from zero per procedure made nested procedure names **collide across
nesting levels**: every first nested lambda was `$fn0`, including one directly inside another. A
procedure names its own resumable form when it suspends, so a nested `$fn0$r` shadowed exactly that
reference and a frame reified into the wrong twin — resuming a different procedure at a block
number that meant nothing there. Names are now paths (`$fn2_0` is the first procedure inside the
third), which is unique by construction without a shared counter.

*The frame layout is the resumable form's to decide.* It is generated first, and records both the
resume block per call site and the final set of slot names; the fast form reads both. Having the
fast form derive the names itself would have been a second implementation of the same rule, which
is the kind of agreement that holds until it quietly does not.

**A third bug was found by testing, not by reasoning.** `CompiledFrame.step` drives the resumed
procedure to completion, and a capture can happen *during* that — a loop that captures on every
turn does it every time. It set `ANS` to the sentinel and returned, on the stated assumption that
whoever called it would finish the capture. Nothing did, and the sentinel flowed into an ordinary
frame as a value. `CompiledFrame` now completes the capture itself, which is correct because the
frame has already been popped and its remaining work went into the reified frames on the way out.
It moved to `frames.js` to do so, and `completeCapture` takes the interpreter's vocabulary —
building a frame, a continuation, an application — as a hooks object, so `unwind.js` still knows
nothing about the compiler.

**Then the measurement overturned the plan.** The roadmap said "align temporary naming, then
enable", meaning relax the safety guard. With the guard fully off, all eight continuation
benchmarks are **correct** — including `btsearch`, the shape that motivated the guard in the first
place. But `btsearch` ran at **0.50x**, half the interpreter's speed. A procedure that a capture
repeatedly unwinds through pays to suspend and resume on every capture, and that costs more than
interpreting it.

So the guard survives, with its justification replaced. What was removed is `strict` — the rule
declining any procedure that calls a callee it cannot name, which existed *solely* to catch the
`btsearch` shape and is now redundant. It is off by default:

| policy | `btsearch` | `oddeven` | `threads` | correct |
|---|---|---|---|---|
| reachability + `strict` (the old default) | 1.00x | 1.61x | 1.05x | yes |
| **reachability only (the new default)** | **1.82x** | **2.56x** | **1.11x** | yes |
| nothing declined | 0.50x | 2.81x | 1.17x | yes |

The reachability closure, written as a soundness device, turns out to be a decent *performance*
heuristic: do not compile what a capture will unwind through. That is not why it was built, and it
is worth being explicit that its original purpose is gone — a reader who assumes the guard is load
bearing for correctness will draw the wrong conclusion about what is safe to change.

**What is still refused rather than answered:** a capture crossing more than one boundary between
compiled and interpreted code, and a capture beneath a *redefined* inlined primitive — an inline
expansion is not a call site the resumable form splits at, so there is no point to resume from.
Both throw with an explanation. The inline fallback also went through `invoke`/`settle` in this
change, closing a path where a redefined primitive that was an interpreted closure had its
arguments converted at the JavaScript boundary and its tail calls left undriven.

*Verified:* 2,234 tests, 219 chapter-conformance and 982 chibi-conformance tests pass; nine capture
shapes match the interpreter, including a continuation invoked twice, a capture inside a
`dynamic-wind`, and a capture on every turn of a compiled loop; `fib` 15.2x, `nqueens` 13.3x,
`btsearch` 1.82x, all eight compiled benchmarks correct.

**R44. Emitting every procedure twice costs 2.06x *per level of nesting*, not 2.21x overall. R42's
code-size measurement was taken on programs too shallow to show it.**

R42 reported the twin at 2.21x code size against a predicted 4.09x, and put the happy result down
to the emitted code already being factored into nested procedures. That reading was wrong, and it
was wrong because every case measured was two or three levels deep.

A procedure's fast form emits both forms of each procedure nested inside it, and so does its
resumable form. A lambda at nesting depth *d* is therefore emitted **2^d times**. Measured on a
chain of `let`s, each of which lowers to a nested procedure:

| depth | generated characters | ratio |
|---|---|---|
| 0 | 409 | |
| 4 | 24,658 | 2.16 |
| 8 | 462,386 | 2.06 |
| 12 | 8,349,234 | 2.07 |

2.21x was the ratio at the depth those cases happened to reach. The real figure is an exponent.

Seven of the 52 canonical benchmarks — `earley`, `equal`, `graphs`, `nucleic`, `parsing`, `peval`,
`simplex` — exceed JavaScript's maximum string length while the source is still being assembled.
That surfaced only when compiling every definition in each program; under the default decline policy
those procedures are held back for other reasons and the limit is never reached. It was found by
sweeping the whole benchmark corpus through the compiler, not by running it.

Worse than the size was the failure mode: the exception escaped `compileProgram`, so one
over-large procedure **aborted compilation of the entire program** rather than being declined.
A compiler that throws part-way through cannot be run across a unit at all. It now declines per
definition, which is the difference between 567 and 818 definitions compiled across the corpus.

The cap is a containment measure, not a fix. Emitting each nested procedure once, with its free
variables passed in rather than closed over, would make this linear -- that is lambda lifting, and
it is a change to how closures are generated rather than a limit to be tuned. Until then, a
procedure nested deeply enough is interpreted.

**R45. The tier's weakness on symbolic code was mostly an interpreted standard library, and every
figure used to argue against self-hosting was measuring that instead.**

`src/compiler/ir.js` was ported to Scheme (`experiments/ir_in_scheme/`) to settle the
self-hosting question with a measurement rather than an inference from two benchmarks. The port is
close rather than idiomatic — same traversal, same scope discipline, same mutable state — so the
comparison is between two implementations of one algorithm.

Correctness first: every `define` of a procedure across all 52 canonical benchmarks and the
standard library, 952 lambdas, lowered by both implementations and compared field by field
including the globals set and the `callsUnknown` flag. All three Scheme configurations produce
**identical IR on all 952**.

| | per pass | vs JavaScript |
|---|---|---|
| JavaScript | 3.8 ms | 1.0x |
| Scheme, interpreted | 1162 ms | 305x |
| Scheme, compiled by the tier | 808 ms | 212x |
| **Scheme, + standard library compiled** | **75 ms** | **19.6x** |

**The third row and the fourth differ by 10.8x, and only the standard library changed.** `ir.scm`
calls `memq` and `assq` on every scope lookup and every global it records, and those are themselves
Scheme, in `src/core/scheme/list.scm`. With them interpreted, a compiled module crosses into the
interpreter on its hottest path and the tier is worth 1.44x. With them compiled, the tier is worth
**15.5x on the same code**.

That invalidates the reasoning recorded in ROADMAP's *Revisiting the Scheme-port decision*, and the
argument built on it in this session: that `peval` at 1.21x and `scheme` at 1.30x showed the tier
to be weak on the symbolic work a compiler does, and that self-hosting was therefore off the table
until code generation improved. Those programs are not slow because code generation is weak on
symbolic code. They are slow because they spend their time inside an interpreted standard library.
The `list` class at 1.92x against `vector` at 17x is the same artefact, not a property of the
workload.

The error has a shape worth naming, because it is the third time in this log: a number was
attributed to the thing being studied without checking what else differed between the two sides
being compared. R29 did it with hot loops that could not be compiled, R28 with the unsound guard,
and this with the library underneath. In each case the measurement was real and the attribution was
wrong.

**Consequences.** AOT-compiling the standard library was roadmap item 5a, ranked eighth, on the
grounds that mixed-tier crossing was "less acute than R30 judged it". On symbolic code it is worth
about 10x, and it should be re-measured across the whole canonical suite before anything else is
prioritised — every class figure in this document is suspect for the same reason.

On self-hosting itself the experiment gives a number rather than a verdict: a Scheme-hosted
lowering is **19.6x** slower than the JavaScript one with everything compiled, and 305x with the
tier off. Whether that is affordable depends on what the compiler is asked to do — 75 ms to lower
952 procedures is not a REPL problem, while the interpreted fallback at 1.16 s is. Two costs the
port surfaced that a rewrite in the abstract would not have: the tier declines any procedure using
`apply` or `values`, so self-hosting means writing in the accepted subset; and R7RS-small has no
hash tables, so sets are association lists. Neither was decisive on this corpus.

**R46. Compiling the standard library, and the one-line change that unblocked most of the corpus.**

R45 predicted about 10x on symbolic code from compiling the library. Measured across the whole
canonical suite, by workload class, tier against interpreter:

| class | before | after | |
|---|---|---|---|
| `list` | 1.92x | **4.61x** | 2.40x better |
| `call` | 5.70x | **12.47x** | 2.19x better |
| `continuation` | 1.00x | **2.86x** | 2.86x better |
| `fixnum` | 10.52x | 10.01x | unchanged |
| `flonum` | 2.95x | 2.75x | unchanged |
| `vector` | 17.12x | 16.46x | unchanged |
| `bignum` | 1.07x | 1.07x | unchanged |
| `string` | 1.19x | 1.05x | unchanged |

Exactly the three classes that spend their time in the library moved; the numeric classes, which
do not, did not. Individual programs: `divrec` 1.40x → 17.74x, `destruc` 1.73x → 16.91x, `dynamic`
1.00x → 8.10x, `lattice` 1.54x → 11.18x, `mazefun` 3.40x → 19.30x, `peval` 1.21x → 6.96x,
`scheme` 1.30x → 6.54x.

**`peval` and `scheme` are the two figures R45 said were measuring the wrong thing, and they moved
by 5.8x and 5.0x.** They were used, in this session, to argue that the tier was weak on the
symbolic work a compiler does and that self-hosting was therefore not viable. Neither claim
survives.

**The larger part of the win was not the library itself.** Compiling it reached only 49 of 61
procedures, and the twelve it missed were `map`, `for-each`, `vector-map`, `string-map`, `max`,
`min`, `gcd` and `lcm` -- the ones that matter most. All twelve were declined for the same reason:
they reference `apply`.

`apply` was on the control-global list because it returns a `TailCall` rather than a value. That
was the wrong reason. It transfers control to an ordinary procedure with ordinary arguments, which
a compiled trampoline can continue perfectly well. What actually blocked it was the *shape* of the
`TailCall` it returned: `TailCall(expression, environment)`, for the interpreter to evaluate, where
compiled code has no evaluator and expects `TailCall(procedure, arguments)`. Both shapes were
already accepted by `continueApplication`, so returning the second was a one-line change to
`applyPrimitive`.

A decline-reason histogram over the corpus is what found it, and it should have been run long ago
-- it has been a roadmap item since increment 1 and the ratio has been printed since then without
anyone acting on it. Of 466 declines, 229 were top-level definitions that are not procedures at
all, and of the ~237 real ones the overwhelming majority traced to `apply`, mostly indirectly
through `map` and `for-each`. Removing it took corpus coverage from **623 of 1089 to 807 of 1089**,
and library coverage from 49 of 61 to **61 of 61**.

The remaining declines are now: 20 too-large generated source (R44), 20 reaching `call/cc`, 13
reaching `values`/`call-with-values`.

**Four programs got slower**, and this is worth recording rather than averaging away: `earley`
1.00x → 0.87x, `takl` 25.66x → 20.93x, `sum` 5.62x → 4.05x, `sumfp` 3.35x → 2.17x. `earley`
compiles only 4 of 8 definitions, so its interpreted procedures now call *compiled* library code
and pay the boundary in the other direction. The tier-crossing cost is symmetric, and compiling
more of the library makes partially-compiled programs worse. That is an argument for raising
coverage further, not for reverting.

**Where it runs.** `compileEnvironment` compiles procedures where they already sit, which is the
only way to reach a library that exists as values by the time anything considers compiling it. It
is on by default in `src/packaging/scheme_entry.js`, costing about 22 ms of a 76 ms bootstrap. It
probes `new Function` once and, where a Content-Security-Policy forbids code generation, reports
that and leaves everything interpreted -- correct and merely slower, which is what the interpreter
being a permanent tier is for.

*Verified:* 2,272 tests pass; the full suite passes again with `SCHEME_AOT_STDLIB=1`, as do both
conformance suites -- 219 and 982 -- against a compiled library, which is the strongest correctness
evidence available for the tier, since the library is the most heavily exercised code in the system.

**R47. The code-size blow-up was not a closure-conversion problem. It was `let`.**

R44 measured generated code doubling with every level of lambda nesting and concluded that the fix
was lambda lifting -- emitting each nested procedure once with its free variables passed in. The
roadmap carried that as the second priority. It was the wrong fix, because it was aimed at the
wrong cause.

**The analyzer expands every `let` into an immediately-applied lambda.** A chain of bindings is
therefore a chain of nested procedures, and `let*` produces one level per clause. The deepest
procedure in the canonical corpus was **29 levels**, of which almost none were closures in any
meaningful sense -- they were bindings wearing a lambda.

Reducing `((lambda (a b) body) x y)` back to bindings during lowering (`lower-direct-application`
in `src/compiler/ir.scm`, then `lowerDirectApplication` in `src/compiler/ir.js`) is sound because the operator is a literal lambda applied exactly there: it
cannot be called from elsewhere and nothing can capture it. The only part needing care is that the
body inherits the *call's* tail position rather than being a procedure body, so that a call in the
body produces a value when the caller wants one.

| | before | after |
|---|---|---|
| deepest nesting in the corpus | 29 | **7** |
| nested-`let` growth per level | 2.06x | **quadratic overall**: depth 40 is 127 KB |
| depth-12 binding chain | 8.3 MB | 25 KB |
| declined for over-large source | 20 | **0** |
| corpus coverage | 807/1089 | **827/1089** |

It is also a straightforward speed win, since each reduced binding removes a closure allocation and
a call. Every workload class improved and none regressed:

| class | AOT only | with the reduction | |
|---|---|---|---|
| `list` | 4.61x | **9.85x** | 2.14x |
| `flonum` | 2.75x | **8.26x** | 3.01x |
| `call` | 12.47x | **14.28x** | 1.15x |
| `fixnum` | 10.01x | **11.41x** | 1.14x |
| `vector` | 16.46x | 16.66x | 1.01x |
| `continuation` | 2.86x | 2.95x | 1.03x |
| `bignum` | 1.07x | 1.22x | 1.14x |
| `string` | 1.05x | 1.11x | 1.06x |

`earley` went **0.87x → 21.41x**, which is the R46 regression removed and then some -- its coverage
rose from 4 of 8 definitions to 6 of 8. `paraffins` 1.38x → 23.33x, `fft` 1.00x → 12.21x, `mbrotZ`
1.05x → 13.10x, `simplex` 1.14x → 13.59x, `graphs` 5.50x → 22.80x, `peval` 6.96x → 16.11x. Four
programs moved down by 4-11% (`fibfp`, `tak`, `array1`, `ack`); re-run at a five-times-longer
measurement target they are unchanged, so that is run-to-run variance on short benchmarks.

**Lambda lifting was then measured rather than built, and the measurement says not yet.** Of 799
genuinely nested lambdas in the corpus, 533 could be lifted to a top-level factory taking their free
variables, 238 are `letrec` initializers that refer to themselves or their siblings, and 28 close
over a variable that is assigned -- the last two being unliftable without boxing or a group factory.

But the liftable ones only reach **depth 5**, and everything at that depth compiles comfortably. The
worst remaining case is `earley.scm:make-parser` at **3.6 MB of generated source** -- 11% short of
the 4 MB bound -- and its depth-7 nesting is `letrec`-bound, so the simple lift would not touch it.
Lifting the 533 easy cases would reduce total generated source (24.4 MB across the corpus) without
addressing the one procedure that is actually near the limit.

So the residual is real but narrow, and the fix that would address it is specifically
**letrec-aware** lifting: a single-binding `letrec` -- which is what a named `let` is -- can be
lifted by declaring its name inside the factory and assigning the procedure to it before returning,
so self-reference resolves lexically. Mutual recursion needs a group factory. That is worth doing
when a program is actually declined for size, and it is worth knowing that the cheap version of it
would not have helped.

**R48. `values` was never a control operation; `call-with-values` needed rewriting rather than
implementing; and the boundary between the tiers was dropping values on the way out.**

Three things, one of which was a bug.

**`values` did not belong on the control-global list at all.** The primitive builds a `Values`
object and returns it. It transfers control nowhere and needs no interpreter. It was declined
because it sits beside `call-with-values` in the same file.

**`call-with-values` genuinely could not be called from compiled code**, and neither of the obvious
fixes works. The primitive returns a `TailCall` carrying an expression for the interpreter to
evaluate, which compiled code has no evaluator for -- the same shape problem `apply` had in R46.
But unlike `apply`, it cannot simply return a procedure-shaped `TailCall`, because it has to call
the producer *first* and then do something with the result. Making it a plain Scheme procedure has
the mirror-image problem: the pending consumer application would sit in a JavaScript frame that a
captured continuation could not restore.

So it is rewritten during lowering into `(apply consumer (%values->list (producer)))`. Every part is
something the compiler already emits, and the producer call becomes an ordinary call site -- which
is what gives a capture inside the producer somewhere to resume, for free, rather than by new
machinery. `%values->list` is a new primitive whose only subtlety is that a non-`Values` result
counts as exactly one value, including the unspecified value, because that is what
`CallWithValuesFrame` does and the two tiers have to agree.

The rewrite fires only on a direct two-argument call, and deliberately does not record the name as
referenced -- so `call-with-values` stays on the control-global list and a reference to it by any
other route still declines. That is asserted as a test, because the primitive would break a
compiled trampoline if it were ever reached.

**The bug.** `unpackForJs` collapsed a `Values` to its first value *before* checking the conversion
mode, so it did so even in `raw` mode -- which is the mode the compiled/interpreted boundary uses.
An interpreted producer returning two values handed compiled code the first one, silently:
`(call-with-values p +)` returned 4 where the interpreter returned 9. Collapsing several values to
one is a JavaScript-interop behaviour, because a JavaScript caller can only receive one, and `raw`
means the caller is not one. This is the third defect found at that boundary, after R26's numeric
conversion and R46's `apply` shape, and all three had the same character: a conversion applied
where no conversion was wanted.

It was found by a test asserting the two tiers agree, not by a benchmark -- the benchmarks were
passing.

**Coverage and effect.** 827 → **839 of 1089**. The entire remaining decline list is 229 top-level
definitions that are not procedures and 21 reaching `call/cc`.

| class | before | after | |
|---|---|---|---|
| `call` | 14.28x | **22.01x** | 1.54x |
| `fixnum` | 11.41x | **15.22x** | 1.33x |
| `flonum` | 8.26x | **10.93x** | 1.32x |
| `list` | 9.85x | **10.49x** | 1.06x |
| `string` | 1.11x | 1.28x | 1.15x |
| `continuation` | 2.95x | 3.11x | 1.05x |
| `vector` | 16.66x | 16.05x | 0.96x |
| `bignum` | 1.22x | 1.21x | 1.00x |

The `call` class moving by 1.54x from *multiple-values* support wants explaining. The canonical
suite's shared prelude defines `hide`, the idiom that stops a compiler folding a benchmark's input
away, and it is written with `call-with-values`. All 51 programs reference it. One declined
procedure in `common.scm` was holding down every program that called it. `earley` now compiles
**8 of 8** definitions at 23.65x.

**A negative result worth as much as the rest.** R29's surviving claim was that bignum performance
is BigInt-bound and code generation cannot reach it, and the roadmap has carried "profile bignums"
on that basis. It was tempting to think otherwise once `pi` turned out to compile 0 of 9
definitions, all of them blocked by `values` -- a coverage explanation for what had been read as an
arithmetic one, which is exactly the mistake R45 and R46 were. But `pi` now compiles **9 of 9** and
measures **1.00x**. The coverage explanation is wrong and R29's claim stands: for this class the
arithmetic really is the work.

**R49. `call/cc` compiles, and building it exposed a soundness bug that had been in the tier since
the capture protocol landed: a spilled frame copied assigned locals instead of sharing them.**

Three findings, in the order they arrived.

**First, `read1` was a real defect and not a harness problem.** It was the only canonical benchmark
whose compiled run produced no answer, failing with "read: port is closed", and it had been deferred
for several increments. `call-with-input-file` read `try { return proc(port); } finally {
port.close(); }`. A *compiled* procedure signals a tail call by returning a `TailCall` rather than a
value, so when `proc` ended in a tail call the port closed before the call ran. Four io primitives
had the shape; `settleTailCalls` in `values.js` fixes them. `read1` now compiles 4 of 4 and answers,
so every canonical benchmark is correct under the tier.

**Second, compiled `call/cc` works.** A capture is emitted as a call site that suspends: the
procedure records what the capture needs, spills its locals, and reports the unwind outward. That is
the protocol a capture made by an interpreted callee already used, entered from this end instead of
beneath, so it needed no new runtime machinery -- `beginCompiledCapture` records no frame stack and
no boundary, and `completeCapture` reads the interpreter frames from the registers and puts the
compiled frames directly inside them. The captured value arrives at the resume point rather than
from the call, so everything after the capture is emitted once and serves every invocation.

Building it turned up a **latent bug in the resumable form**: `statement` intercepted every `if`
node and emitted it as a *tail* `if`, including ones whose value is discarded. The fast form
allocates a temporary for such an `if`'s result and the resumable form did not, so the two
disagreed about which temporary held what -- a frame spilled by one was restored wrongly by the
other. It was invisible while every capturing procedure was declined.

**Third, and the important one: a spilled frame copied assigned locals.** `CompiledFrame` copies
its slots, and the note added with it said that copying is "what makes a continuation multi-shot
rather than one-shot". That reasoning was wrong. In Scheme a continuation *shares* the environment,
so an assignment made after a capture is visible when the continuation is invoked again, and to any
closure over the same variable. Copying is right for temporaries, which are always written before
they are read, and wrong for a variable the program can name. Reduced:

```scheme
(define (f) (let ((n 0)) (capturer) (set! n (+ n 1)) n))
```

driven three times through the captured continuation, the interpreter answers `(3 2 1)` and compiled
code answered `(1 1 1)`. The `threads` benchmark has the same shape in a counter shared between a
scheduler and the threads it runs, and returned a wrong total -- which is how this was found, by a
benchmark's own correctness check rather than by any test.

This was **reachable in the default configuration** and not only with `call/cc` compiled: it needs a
capture in the dynamic extent of a compiled procedure that assigns a local, and `strict` being off
means a capture arriving through an unknown callee is not declined.

Declining such procedures was measured first and is far too expensive -- only 13 of 891 lowerable
definitions assign a local, but they are in hot loops:

| class | copying (unsound) | declining | **boxing** |
|---|---|---|---|
| `vector` | 16.05x | 4.40x | **15.19x** |
| `flonum` | 10.93x | 6.96x | **10.18x** |
| `list` | 10.49x | 8.54x | **10.14x** |
| `fixnum` | 15.22x | 14.89x | **16.18x** |
| `call` | 22.01x | 22.09x | 21.79x |
| `string` | 1.28x | 1.11x | 1.22x |

So an assigned local is held in a one-element array and the frame copies the array's *reference*,
which is what an environment does in the interpreter. That costs 2-7% against the unsound baseline
rather than the 20-73% declining cost, and it is correct. Only assigned locals are boxed; an
unassigned one cannot tell a copy from the original.

**`call/cc` is nonetheless declined by default, on measurement.** Compiling a capture means every
capture unwinds and reifies the frames between it and the interpreter, and a program that captures
in a loop pays it each time: `btsearch` goes from 2.00x faster to **2x slower**, `ctak` from 0.99x
to 0.69x. Two programs improve -- `contfib` 1.03x to 1.92x, `threads` 1.12x to 1.66x -- so it is a
default rather than a rule, lifted by `allowCaptures`. By the project's own Pareto ship rule
(improve one class, regress none) it does not qualify, so the capability ships tested and off.

That means this increment **raised coverage by nothing**: 839 of 1089, unchanged. What it delivered
was a correctness fix, a soundness fix, and a capability waiting on a reason to enable it. Worth
stating plainly, because the increment was chosen on the expectation of the 21 declines going away.

**R50. The standard library is compiled at build time. The time saving is small; the point is that
nothing generates code at run time.**

`scripts/generate_compiled_stdlib.js` writes `src/packaging/compiled_stdlib.js`: one factory per
library procedure, holding the JavaScript the compiler used to produce at startup. Which procedures
are compiled is decided by `generateEnvironment`, the same function the runtime path uses, so the
bundle cannot disagree with the runtime about what was compiled.

**What it is worth, measured rather than predicted.** I expected about 20 ms of a 71 ms bootstrap.
The real figures: compiling at run time is 12 ms (median of six), installing prebuilt code is
**0.1 ms**, the fingerprint check is 0.5 ms, and importing the 736 KB generated module costs 6.9 ms.
So the saving is roughly **5 ms**, not 20. Production bootstrap went from ~72 ms to ~67 ms.

The two things that do matter are not about time:

- **Nothing calls `new Function` at run time.** With `Function` made to throw, 61 procedures still
  install and runtime compilation correctly reports itself unavailable. A page with a strict
  Content-Security-Policy now gets the *compiled* library, where before it got an interpreted one.
- **Compile speed is decoupled from deployment**, which is the precondition for writing the compiler
  in something slower than JavaScript. A Scheme-hosted compiler at 17x would have added ~200 ms to
  every startup; now it adds nothing, because nothing compiles at startup.

**The cost is bundle size, and it is substantial.** `dist/scheme.js` goes from 773 KB to **1513 KB**,
or 207 KB gzipped against about 172 KB -- so +740 KB raw and +35 KB over the wire. Generated code
compresses about 20:1, which is why the gzipped figure is tolerable and the raw one is not pretty.
Four procedures account for 35% of it: `map` 67 KB, `vector-map` 59 KB, `for-each` 56 KB,
`string-map` 55 KB. They are large for the reason R47 identified and deferred -- nested closures are
emitted in both forms of each parent, so a `letrec` nested three deep multiplies its bodies by about
sixty. Letrec-aware lambda lifting would cut this directly, and bundle size is now a second reason
to do it besides the 4 MB generation cap.

**A staleness guard, and a mistake in the first version of it.** Prebuilt code that no longer matches
its source would be the worst kind of wrong, so the table records a fingerprint of the library
sources and installs nothing if it does not match what was loaded.

The first version also compared each procedure's *renamed parameter names* against the live closure's,
on the theory that a mismatch meant the code and the source disagreed. That was wrong twice over.
Useless, because generated code names locals only inside itself -- its only external references are
`globalAccessor(E, "name")`, `currentBinding` and `E.set`, and all three use the source name, never a
renamed one; I checked, and there are zero renamed global references in the generated module. And
harmful, because renaming comes from a counter that advances as the analyzer works, so a *second*
interpreter in the same process sees different names for identical source. It rejected all 61
procedures the moment a measurement script bootstrapped twice. The check is now on arity, which is
renaming-independent, and a test asserts that a later bootstrap still installs.

**What is not prebuilt.** The library's source still loads and is still interpreted first -- that is
what creates the macros the analyzer needs and the closures this replaces -- which is the remaining
27 ms. Skipping it too would mean separating each file's macro definitions from its procedure
definitions. Worth doing, but larger than this, and it is interpreter time rather than compiler
time, so it does not affect the self-hosting question.

*Verified:* 2,345 tests pass in both modes; both conformance suites pass both ways; the compiled
benchmarks are unchanged and all correct.

**R51. Lambda lifting makes generated code linear in nesting instead of exponential. It is a size
change, not a speed change -- and the remaining outlier turned out to be something else entirely.**

Each nested procedure is now emitted once, at the top level, as a factory over its free variables
(`src/compiler/lift.js`). Nothing about variable *references* changes, which is what makes it cheap:
the inner function closes over the factory's parameters, and those already have the names its body
used.

Two things that were prerequisites, both arrived by accident:

- **Boxing solves mutation.** An assigned free variable is already a one-element array (R49), so
  passing it by value passes the array and sharing is preserved. Without R49 this would have needed
  its own answer.
- **`letrec` needed the "aware" part.** A `letrec`-bound lambda refers to names the group is still
  defining. Self-reference needs nothing -- the factory declares the name and assigns the procedure
  before returning, so a named `let` loop stays a direct call. Only a name a *sibling* refers to is
  boxed. That distinction is what makes `map` liftable: its `loop` reads `any-null?`, `all-cars` and
  `all-cdrs`, so those three are boxed while `loop` is not.

| | before | after |
|---|---|---|
| nested closures, per level | 4.2x | **linear** |
| sixteen levels deep | 138,801,809 chars | **11,478** |
| generated source, whole corpus | 24.36 MB | **12.80 MB** |
| compiled standard library module | 736 KB | **437 KB** |
| `dist/scheme.js` | 1513 KB | **1235 KB** |

**Performance is flat**, and that is the expected result rather than a disappointment: `vector`
+10%, `fixnum` -8%, everything else within 3%. Lifting removes nothing from the hot path and adds
one call per closure creation. It was done for size and it delivered size.

**The wire size barely moved** -- about 206 KB gzipped either way. Generated code compresses roughly
20:1 and gzip was already deduplicating what lifting removed. Bundle size was one of the two
motivations for doing this, and on that measure it was worth 280 KB of parse-and-memory rather than
anything a user downloads. The other motivation, no longer being able to exceed what can be
generated, is met completely.

**A separate 21% came free.** A fifth of the generated library was one repeated string: the "captured
beneath a redefined primitive" message, inlined at 676 sites. Moving it into a runtime function took
the module from 535 KB to 437 KB. Worth noting how it was found -- by attributing the remaining bytes
rather than assuming they were all structural.

**And the remaining outlier is not nesting at all.** `nucleic.scm:make-relative-nuc` is still 3.25 MB,
and **94% of that is `reify` frame literals**: 550 call sites each spilling about 476 names, because
a suspended frame conservatively saves every declared variable. That is quadratic in procedure size
and completely independent of lifting. A liveness analysis -- spill only what is live across each
suspension point -- is the fix, and it is now the largest single source of generated code in the
corpus.

**Three bugs of my own, all found by measurement rather than by the test suite.**

The first was the free-variable scan binding internal `define` names *as* the sequence was scanned
rather than before it. Internal definitions are in scope throughout a body -- that is what lets two
of them refer to each other -- so a self-recursive one was reported as *free* of the procedure
containing it, which put its name in the enclosing factory's parameter list and left the caller
passing a variable it had never declared. Four benchmarks failed with `s_check is not defined` and
friends.

The second was creating boxes for internal definitions by walking only the node kinds I had thought
of -- `seq`, `let`, `letrec` -- which missed `if`. A definition inside a conditional branch is
ordinary Scheme, and `peval` has one. It is now a general walk that stops at nested procedures,
because enumerating kinds is exactly the mistake that produced the bug.

The third was process, not code: I edited compiler sources while a benchmark was running in child
processes, so half its workers picked up a partly-applied refactor. Five programs "failed" for that
reason and five for real ones, and I could not tell which until I re-ran cleanly. Benchmarks that
spawn processes read the source at spawn time; edits during a run make the results meaningless.

*Verified:* 2,344 tests in both modes, both conformance suites both ways, 952 of 952 on the port
differential, every canonical benchmark producing an answer.

**R52. The lowering pass is Scheme, the JavaScript one is deleted, and the compiler now compiles
itself. The bootstrap terminates in the interpreter.**

R45 measured the cost of a Scheme lowering and left the decision open; the duplicate then sat in
`experiments/` being kept in step with a module under active development, which cost two
divergences and bought nothing after it had answered its question. It is promoted:
`src/compiler/ir.scm` is the pass, `src/compiler/lowering.js` is the door into it, and
`src/compiler/ir.js` no longer exists.

Before deleting it, the differential was run once more and the two agreed on all 952 lambdas — but
only after the harness was taught to compare `captures`, which it never had. The Scheme side had
never reported that field, and `control-globals` still listed `values` and `apply` months after
R48 removed them from the JavaScript. Both are the same lesson: *a differential test compares the
fields it renders, and a field it leaves out is a field two implementations may disagree about
silently.*

**The chain.** A compiler written in the language it compiles has to start somewhere, and here it
starts in the interpreter, which runs `ir.scm` from source with no compiler at all:

| step | produces | why it is in this order |
|---|---|---|
| the interpreter runs `ir.scm` | a working, slow compiler | needs nothing |
| it compiles the standard library | `compiled_stdlib.js` | — |
| that compiles `ir.scm` | `compiled_compiler.js` | lowering spends its time in `memq` and `assq`, which are themselves Scheme |

The last column is the whole reason the order matters and not a detail. Compiling `ir.scm` against
an interpreted library is worth **1.45x**; against a compiled one, **13.68x**. `npm run prebuild`
does all three in **0.62 s from nothing**, and both generated tables come out byte-identical to the
ones they replace, so the bootstrap is reproducible rather than merely repeatable.

**What had to be built that the library did not need.** `generate_compiled_stdlib.js` had been
leaving out any procedure with a pooled constant, on the stated grounds that no library procedure
had one. `ir.scm` has 144, in 11 procedures including `lower-node` and `lower-lambda` — the hot
ones — so the exception swallowed the point of the exercise. All 144 turned out to be **symbols**,
which are the one interned value that survives being written down: `intern("lambda")` read back
gives the same object, so the identity the pool exists to preserve is preserved by reconstructing
it. A pair would not be, and `serializeConstants` still refuses one, leaving that procedure
interpreted — the same answer it gave before, for a reason that is now stated rather than assumed.

**What it cost.** About **18x** against the JavaScript it replaced: 70 ms a pass over the corpus
against 3.8 ms, plus 7 ms of marshalling. Almost none of that is on a path anyone waits on — the
library is lowered at build time and a program's definitions are lowered once each — and it is not
visible in either suite's wall time (`npm test` 28 s unchanged; the program pass 8.2 s → 8.8 s).
What it did cost is **535 KB** on `dist/scheme.js`, for a compiled compiler that only a page
compiling at run time needs. That is a code-splitting problem and is on the roadmap as one.

**What it bought.** The tier's own performance is now the project's performance, and there is a
number for it: `npm run benchmark:self-host` lowers 993 lambdas under all three configurations,
checks that they agree about every one of them, and reports the ratio. That agreement check is the
differential the port used to provide, pointed at something that still exists: the interpreted run
is the reference semantics, so a disagreement means the tier changed the meaning of the compiler.

*Verified:* 2,426 tests in both modes, 82 of 82 on the new whole-program pass, 952 of 952 on the
final JavaScript-to-Scheme differential, 993 of 993 across tiers afterwards, and a build from an
empty `src/packaging/` reproducing both tables byte for byte.

**R53. The benchmark programs were a correctness corpus sitting outside `npm test`, and three
compiler bugs had already escaped through the gap.**

Every canonical benchmark carries an expected result and prints `INCORRECT` when it does not match,
so the suite has been checking 41 real programs all along — and none of those checks ran in
`npm test`. R51's three defects were all found there and missed by 2,344 unit tests, because each
needed a procedure shaped in a way no unit test happened to build.

The obstacle was never principle, only time: the timed suite calibrates each program to a second of
work and repeats it. Correctness needs one iteration, and being correctness-only buys two things
timing forbids. Runs go **in parallel** — an answer is the same answer whether or not seven other
processes are busy — and sizes can **shrink**: `nboyer` and `sboyer` at their benchmark size are 82
of the suite's 141 seconds and exercise the same code at size 0, whose expected value came from
Gambit for the same reason every other expected value did.

Result: 41 programs, both tiers, 82 assertions, **8.2 s**, in `npm test`. `tests/programs/` also
runs alone with `npm run test:programs`, and `--slow` adds the four programs that take no size
parameter for 26 s total. Two findings fell out of writing it: `ray` had been failing on a missing
`outputs/` directory rather than anything in the implementation, and the manifest's note claiming
`maze` returns a wrong answer under the compiler tier was stale — the whole-program continuation
analysis declines the escape route, 60 of 69 definitions compile, and both tiers answer correctly.



**R54. The compiler and the debugger have no relationship at all, and a breakpoint inside a compiled
procedure silently never fires.**

The plan said debugger hook points would be "redesigned for compiled code", and treated that as
scheduled work. It was never done, and the shape of what is missing is larger than a redesign:

- generated code carries **no source locations, no line information, no debug points** — nothing;
- `src/debug/` contains **zero** references to `$compiled`, `markProcedure`, or compiled procedures
  in any form;
- the single debug hook is `interpreter.js:455`, inside the interpreter's step loop and gated on
  `ctl.source`. A compiled procedure never enters that loop.

So `setBreakpoint` succeeds, and the breakpoint never fires. Not an error, not a warning — a no-op.
Stepping steps over the whole procedure and the stack tracer shows nothing.

Nobody had noticed because the tier compiles only the standard library, and people do not set
breakpoints inside `assq`. That also means this is presently harmless, and stops being harmless the
moment user code is compiled.

**What makes it a finding rather than a task** is what it says about how the work was ranked.
"Full-featured debuggers in both environments" is one of the project's four stated constraints;
performance is not among them and was added later. Fourteen increments of compiler work went by with
every ranked list measuring speed, and the constraint quietly moved further from satisfied at each
one — while the obvious next step, enabling the tier for user code, is precisely the step that would
break it. Ranking by the thing that is easiest to measure is not the same as ranking by what matters,
and nothing in the process caught the difference.

This is also the entry that argued for splitting these documents. It was found by grep in the middle
of answering an unrelated question, not by reading a plan, because no plan recorded it.

**R55. Saving every local at every suspension point was "never on a path that matters". It was 57%
of all generated code.**

The resumable form's own comment justified spilling every declared name: suspension happens only
while a continuation is captured or reinstated, "so the waste is never on a path that matters".
True of *time*, false of *size*. Every call site carried a literal naming every local, so a
procedure with *n* locals and *n* call sites wrote *n²* names. Measured over the corpus, frame
literals were **7.21 MB of 12.75 MB** generated, and 94% of the largest procedure,
`nucleic:make-relative-nuc` at 3.18 MB.

Backward liveness over the resumable form's blocks fixed it: each suspension point saves only what
is live where it resumes. Corpus **12.75 MB → 5.93 MB**, frame literals **7.21 → 0.40 MB**,
`make-relative-nuc` **3.18 → 0.27 MB**, `compiled_compiler.js` **548 → 271 KB**, `dist/scheme.js`
**1.84 → 1.53 MB**.

Two further beliefs fell on the way, both mine, both worth keeping.

**"The spill placeholder is not a read."** Written into the first draft of the analysis's tests,
and wrong. A capture has no ordinary edge to the code after it — it spills and returns — so the
frame is the *only* path by which its variables reach that code, and the spill must be treated as
reading exactly what is live there. Without that, resuming at an earlier call site and running
forward into a capture spills `undefined` for anything read only after the capture. Breaking the
rule deliberately makes the ctak shape return a wrong answer; nothing else in the suite noticed.

**"The assigned-local test guards the box-write rule."** An assigned local is a one-element array,
and `x[0] = v` reads `x`. The test written for that rule assigned `(set! acc (cons v acc))` — which
reads `acc` on the right-hand side, keeping it live however the write was classified. Breaking the
rule on purpose left all 258 compiler tests passing. The test that actually guards it needs a
local whose next mention after the capture is a pure write. Each of the analysis's four rules was
then broken in turn and a test confirmed to fail, which is the only way to know a soundness test
tests anything.

On speed, nothing moved that could be attributed to the change. The continuation class, the only
one where spills execute, improved 1.09x (`dynamic` 1.19x). A single-run comparison showed four
classes slightly below 1.0; interleaved reruns put every one within run-to-run spread, measured at
up to 13% on identical code. `array1` kept a 2.5% shift across six paired runs, and its executed
code was then verified **byte-identical** before and after — only literals inside never-taken
`UNWIND` branches differ — so the residual is either noise or V8 treating differently sized
functions differently.

**R56. "Write it in JavaScript now, port it once the design settles" never ported anything.**

After the decision to move the compiler to Scheme, three consecutive increments added JavaScript to
it — roughly 900 lines — and each was justified the same way: the code was still changing, so porting
it would mean porting a moving target. The argument was sound every time it was made and the port
receded every time, because a compiler under active development always has code that is still
changing. Liveness for frame spills (R55) was written in JavaScript *after* the direction had been
settled, next to its JavaScript caller, without the choice being weighed at all.

The one module that did move, `ir.scm`, moved because it had been written as Scheme first — as an
experiment, then promoted (R52). Nothing written in JavaScript was ever ported.

The belief that failed is not about any one module; it is that deferring the language choice is
free. It costs a port that never happens. So the policy is inverted: **new compiler code starts in
Scheme**, and where Scheme lacks something the compiler needs — hash tables, first — that capability
is built as a Scheme library over the minimum JavaScript. Interop is what makes this workable
mid-migration: Scheme code can call the unported emitter directly, and the emitter reaches Scheme
through `src/compiler/lowering.js`, so a new module never has to wait for its neighbours.

**R57. "The standard library is compiled" was true for the global environment only. Every library
kept the interpreted closures.**

R46 and R50 measured the compiled standard library through code evaluated in the global
environment, and the start-up comment in `scheme_entry.js` describes the library as compiled without
qualification. But importing copies values. `(scheme base)`'s export map, and the environment of
every library that imported it, captured `map`, `equal?`, `assoc` and the rest while they were still
interpreted closures; installing the prebuilt table replaced the *global* bindings and nothing else.
So a library loaded after start-up imported the interpreted versions — `(eq? map probe-map)` was
`#f` between a library and the code that loaded it — and so did the procedures of every library
loaded during start-up. Library code paid the interpreter boundary R45 measured at 10x on exactly the
calls the prebuilt table exists to speed up.

It surfaced as a correctness bug, not a speed one: SRFI 125 recognises `equal?` by identity to choose
a hash function, and the library's `equal?` was not the user's. Both install paths now pass what they
replaced to `substituteLibraryValues`, which updates export maps and library environments.

How much library code the old behaviour slowed was never measured and now cannot be without undoing
the fix. The broader lesson is the one R45 already taught, one level up: a speedup measured from one
environment says nothing about code that reaches the same procedures by another path.

**R58. The interpreter did not run tail recursion in constant space when the tail call ended a
sequence.**

`compiler_design.md` says tail calls go through a trampoline, "so tail recursion runs in constant
space", and R2 recorded the debugger's version of this bug as fixed. Both held only when the tail
call was not the last expression of a sequence. `BeginFrame.step` pushed a frame for the remaining
expressions even when none remained, so the last expression of every `begin`, every procedure body of
two or more expressions, and everything that expands to them -- `when`, `unless`, `cond` clauses,
`do` -- ran with an exhausted frame beneath it. A loop through any of them gained a frame per
iteration: `array1` peaked at 100,007 frames, `quicksort` at 10,008, `fft` at 8,198. Under the
debugger it was worse, because the exhausted frame hid the procedure's `DebugExitFrame` from R2's
tail-call detection, so the shadow call stack grew too. And since re-entering Scheme from JavaScript
copies the frame stack, a loop calling a `define-class` method was quadratic: 6 us a call at 2,000
iterations, 40 us at 20,000.

Nothing caught it because the space test, `tests/core/scheme/tco_tests.scm`, loops through `if`
branches with a single-expression body -- the one shape that was right -- and so did R2's test.

*Consequence:* the interpreter baseline every compiled-tier ratio was measured against carried this
cost. Fixed, it takes 0-9% fewer dispatches per benchmark and roughly 5-12% less time on the list,
vector and string classes, so those classes' compiled-tier ratios measured before the fix read
correspondingly high. No ranking in `compiler_plan.md` depended on a margin that size.

**R59. `ir.scm`'s lists were not slow because they grow. They are short, and every compiled loop
pays about 70-100 ns per iteration to the trampoline.**

The plan ranked "hash tables in `ir.scm`, where lists measurably cost" on the premise that the
outliers -- `earley:make-parser` at 335 locals and 27 levels, `make-relative-nuc` at 65 globals --
were slow because their lists grew. Counted over the 993 lambdas of `benchmark:self-host`, a scope
lookup's `assq` scans **1.85** entries on average and a `memq` on the lowering state **6.8**; even
`earley:make-parser` averages 2.5. Yet replacing the compiled standard-library `assq` and `memq`
with native JavaScript versions of the same scan took the corpus from **66.5 to 40.4 ms** a pass,
`earley:make-parser` from 7.0 to 3.2 ms, and `make-relative-nuc` from 1.5 to 0.74 ms. So 39% of
lowering was spent in those two procedures, and almost none of it scanning.

The cost is in the generated code. A self tail call compiles to `return new R.TailCall(G(), [args])`:
an allocation, an argument array and a trip back through the trampoline on every iteration.
`benchmarks/run_hash_tables.js` puts an empty compiled named-`let` loop at about **95 ns per
iteration**, and compiled `assq` at about **49 ns per element scanned plus ~250 ns per call** -- the
`list?` check, a fresh closure for its internal `loop`, and the trampoline. A compiled `eq?` hash-
table lookup costs about **115 ns** at any size, so it beats `assq` from four keys up; but only
because `assq` is slow. A well-compiled scan of two to seven entries would beat the table.

*Consequence:* no list in `ir.scm` was replaced. The fix is compiling tail calls to the procedure
itself, and to its known local loops, as JavaScript loops -- which every compiled program reaches,
not just the compiler. R19 found a direct *non-tail* self-call slower than the global accessor; this
is a different change, since it removes an allocation and a trampoline round trip rather than a
lookup, and it has to be A/B measured the same way.

**R60. Looping the self tail calls bought almost nothing on the compiler, and removing the
trampoline from `assq` entirely left two-thirds of its cost in place.**

R59 attributed compiled `assq`'s ~300 ns a call to the trampoline, and the plan expected compiling
self tail calls as loops to recover most of the 1.65x that native `assq` and `memq` showed on
lowering. Two beliefs failed.

**"The per-iteration trampoline is the cost."** Not on short lists. Looping `assq`'s internal `loop`
left the lowering unchanged within noise (99-104 ms a pass against 103-114), because each `assq` call
still made a closure for `loop` and entered it through a `TailCall`, and at 1.85 entries a list the
entry is nearly the whole call. It took *contification* -- emitting a `letrec` loop inside the
procedure that enters it, when its name is only ever called, entered once in tail position and
otherwise only by its own looping calls -- to remove the entry. Only then did `assq` become one
JavaScript function with a labelled loop.

**"With the trampoline gone, `assq` approaches native."** Also not. With both changes, lowering
improved about 15% (107-115 ms to 92-95), and the native A/B on the new code still finds 17.6 ms of a
63.4 ms pass in `assq` and `memq`, down from 26.8. `benchmarks/run_hash_tables.js` puts compiled
`assq` at 196 ns on four keys, from 277, and 30 ns an element, from 43. The rest is per-operation
guarding -- every primitive in the loop calls its global accessor and compares the binding, because
Scheme permits redefining `car` -- plus the generic call path for `list?` and for the call into
`assq` itself. Those are code-generation costs of a different kind, and no loop transformation
reaches them.

Across the canonical suite the change was still broadly worth it: compiled tier, geometric mean per
class, `fixnum` 1.41x, `vector` 1.25x, `call` 1.24x, `list` 1.21x, `continuation` 1.10x, `flonum`
1.04x, `bignum` 1.02x. `string` read 0.93x on the first pair of runs and 1.00-1.09x on three reruns.
`fibfp` read 0.93x consistently, and its generated code is **byte-identical** with and without the
change -- only the harness's own loop around it differs -- so, like `array1` in R55, the shift is
outside the code being measured.

**R61. The first code-generation target was not a job for an analysis over the IR, and the guard was
about half of what compiled code did.**

`compiler_plan.md` framed the next stage as "Scheme analyses that run on the IR" and named the first
target: every inlined primitive re-reads its global and compares it with the primitive on each use.
Measured before designing anything, by emitting the fast path with no guard at all -- unsound, a
ceiling only -- the guard cost `call` 1.96x, `fixnum` 1.93x, `list` 1.56x, `vector` 1.28x.

An analysis cannot recover that. A binding can change whenever code runs, which in compiled code
means at any call, so a guard checked once can be trusted only until the procedure's next call --
and in recursive code such as `fib` a primitive sits between every pair of calls. What does recover
it is reversing the question: the interpreter records, in one cell per primitive's name, whether
that name has ever been bound to anything else anywhere, and compiled code reads the cell --
`W.intact || G() === P`. With the per-expansion capture check also moved to the slow path, the
compiled tier measured `call` 2.28x, `fixnum` 2.24x, `list` 1.73x, `vector` 1.32x, `continuation`
1.19x, `flonum` 1.05x, `bignum` 1.01x, `string` 1.01x on reruns; above the ceiling, because the
ceiling kept the capture check. The interpreter tier, which pays the check on every `define` and
`set!`, measured 1.00x. The compiler's own lowering went from 98.9 to 68.1 ms a pass.

*Consequence:* the rest of code generation is still planned as analyses, but the first target was a
runtime representation. The costs that remain -- the global accessor on every call, the generic
call path -- should be ceiling-measured the same way before anything is designed for them.

**R62. A primitive redefined before a procedure was compiled was ignored by it.**

The guard compared the global with *whatever it was bound to at compile time*, and an expansion was
emitted whenever that binding was a function. So after `(define (car x) 'mine)`, compiling
`(define (g l) (car l))` inlined the primitive's `car` behind a guard that passed: `(g '(1 2))` gave
`1`. `inline.js` said a redefinition could not be ignored, and it could, as long as it came first.
Unreachable today only because user code is never compiled. The guard now compares with the
primitive itself, taken from its cell.

**R63. The resumable form lost values across a call inside a branch or an operator.**

"The resumable twin matches the fast form" is tested directly, and a continuation captured inside a
call in either branch of an `if` whose value is used -- `(+ 1 (if x (grab x) 2))` -- still resumed
with the wrong value, and one inside a call in operator position failed outright. The twin emitted
`this.out.push(\`${result} = ${this.value(node.then)}\`)`: JavaScript binds `this.out` before it
evaluates the argument, and evaluating a call there moves the twin to a new block, so the assignment
landed in the old block after its jump and never ran. The frame then carried the variable's value
from before the call, `undefined`. Found by reading the code to rewrite it in Scheme, not by a test.

**R64. The resumable form's "save everything" fallback was not dormant.**

`resume.js` saved every local at every suspension point if the procedure contained an inline
function literal, with the comment "that does not happen today": every nested lambda is lifted into a
factory. The test was `/\bfunction\b/` over the emitted text, and a string constant is emitted
inline, so any procedure with the word *function* in a string literal -- an error message, say --
took the fallback. Three of the compiler's own procedures did, among them the emitter's own
`fast-form` and `twin-form`, whose frames at every call site listed every local they had. The
Scheme emitter marks locals in its statement data, has no text to scan, and has no fallback; with
it the compiled compiler went from 1,518 to 1,371 KB. Nothing in the standard library or the test
corpus was affected, which is how it went unseen: the differential between the two emitters found
exactly these three, and nothing else.

**R65. Every page ran the compiler at start-up, not only one that imported a library.**

The plan for splitting the compiler out of the bundle said the first compile in a page was when a
library was imported after start-up, through the load hook in `scheme_entry.js`. It was earlier:
start-up itself called `compileEnvironment` on the interaction environment, for whatever the
prebuilt table had not covered, and the table's hand-kept file list left out `parameter.scm`,
`lazy.scm`, `promise.scm` and the body of `eval.sld`. So seven procedures -- `make-parameter`,
`force`, `make-promise`, `promise?`, `environment` and two promise helpers -- were compiled at run
time on every page, and every page bootstrapped the compiler to do it: about 110 ms of a 193 ms
start-up. With a prebuilt table for every library the bundle ships, installed as each loads,
start-up is 61 ms and importing SRFI 125 takes 25 ms instead of 300, with no compiler loaded.

*Consequence:* the split could not simply defer loading the compiler; everything shipped had to be
prebuilt first. That brings SRFI 1, 125, 128 and 152's compiled code (1.1 MB) into the file every
page loads, so `dist/scheme.js` went from 2.97 to 2.67 MB (424 to 340 KB gzipped) rather than
losing the compiler's whole 1.5 MB. The generated code's own size is now what the page pays for.

**R66. Of the two call-path costs expected to matter, one was worth 1.5x and the other nothing.**

R61 named two costs left on every call, to be ceiling-measured before designing anything: the
global accessor, a hash lookup in the frame's map on each global read, and the generic call path --
the `SCHEME_RAW_CALL` lookup that decides whether the callee is an interpreted closure. Measured the
same way, by rewriting the generated code unsoundly: caching each global's value after its first
read was worth `call` 1.50x, `flonum` 1.24x, `vector` 1.20x, `list` 1.17x, `fixnum` 1.12x.
Skipping the raw-call lookup was worth nothing measurable wherever the answers stayed right, and in
seven programs they did not, because interpreted callees still reach compiled code there. So only
the first was built: each frame now hands out a cell per name, which every write to the binding
keeps current, and generated code reads the cell. Together with reading the runtime's per-call
values once per procedure instead of at every call site, the compiled tier measured `call`
1.63-1.67x, `flonum` 1.25x, `list` 1.20x, `vector` 1.14-1.24x, `fixnum` 1.09-1.17x,
`continuation` 1.10x; above the ceiling, which had not hoisted those values.

*Consequence:* the call path is not a target. The next code-generation costs are measured the same
way before anything is designed for them.

**R67. A prebuilt table matching its sources could still be wrong for the runtime.**

`prebuilt.js` said a stale build "costs speed and never correctness", guarded by a fingerprint of
the sources a table was compiled from. Renaming the runtime function generated code calls to read a
global made the build write empty tables for every library and report success. The library
sources had not changed, so the old tables' fingerprints still matched, and the compiler's own
bootstrap installed them into its libraries; their code called the removed function, the install
threw, the compiler could not start, and every procedure was declined -- which each build step
takes as "nothing to compile". A table now records a fingerprint of the runtime's interface, the
names generated code reaches through `R`, and is refused if it differs; and the build steps stop
with an error when the compiler cannot start. A changed meaning under an unchanged name is still
not caught.

**R68. A direct call to a known procedure had nothing left to save.**

The plan listed direct calls to statically known procedures as a code-generation target. Once a
global read was a cell, what a direct call would remove from a call site is the `SCHEME_RAW_CALL`
lookup and the indirection through a temporary. Measured as a ceiling on the canonical suite, by
calling every callee directly -- unsound, since an interpreted closure called that way converts its
arguments -- it was 1.00x on every class where the answers stayed right, and it broke `call` and
`fixnum` outright, where interpreted callees handed doubles back into compiled arithmetic. Not
built. The tail call, which allocates and trampolines, is a different cost and is measured
separately (R71).

**R69. `case` is not referentially transparent.**

The plan said `syntax-rules` "is already hygienic via sets-of-scopes, so the hard part is done". A
free identifier in a template is resolved by name where the macro is *used*: after
`(set! memv (lambda (k l) #f))`, `(case 'a ((a) 'a) (else 'other))` returns `other`, in both tiers,
because `case` expanded to a call to `memv`. It now expands to `eqv?`, and redefining `eqv?` does
the same. Renaming a macro's introduced identifiers away from the user's was done; resolving its
free identifiers in the macro's own environment, the other half of hygiene, was not.

**R70. The self-host benchmark is not comparable across a change to a macro.**

After the `case` change, `npm run benchmark:self-host` reported the compiler's lowering 7-9%
slower, in the interpreted configuration too, whose code had not changed. The compiler had not
slowed down: the benchmark lowers lambdas from the benchmark programs, several of which use `case`,
and the new expansion gave its corpus 4.9% more AST nodes -- more work, measured as a slower pass.
Reverting the macro alone removed the difference; lowering a fixed corpus through the shipped
compiler measured the same before and after. A per-pass figure from this benchmark compares two
compilers only when the macros are the same.

**R71. What compiled code spends its time on is not what the plan expected.**

After task 22 the plan's code-generation list was: `case` dispatch, direct calls, arity
specialization, unboxed fixnum paths and escape analysis. A CPU profile of the compiled tier on
fourteen canonical programs, run long enough that the benchmark and not the compiler dominates,
found none of the last four among its costs. What it found:

| cost | where |
|---|---|
| flonum arithmetic taking the slow path, since expansions fast-path `bigint` only | `fibfp`: 46% in tower primitives, 13% in `invoke`; `mbrot`: 37%, 17% |
| `vector-ref` and `vector-set!` as primitive calls with their own checks | `array1`: `assertIndex` 22%; `graphs` 14%; `earley` 7% |
| tail calls between procedures: a `TailCall` and an argument array each, run through `invoke` | `earley`: `invoke` 22%, collector 12%; `deriv` 8%; `mazefun` 7% |
| declined procedures, run interpreted | `puzzle` (7 of 21 compiled) 63%; `quicksort` (5 of 9) 66% |

*Consequence:* the plan's code-generation work was re-ranked from the profile: flonum fast paths,
then inline vector access, then tail calls between procedures; the three items with no evidence were
moved to the bottom until a profile shows them.

**R72. Inlining a vector access's checks made it slower, not faster.**

The plan said to expand `vector-ref` "like `car`'s: the index an exact integer inside the array, the
element read directly, the primitive otherwise". Written that way -- `Array.isArray(v) && typeof i
=== 'bigint' && i >= 0n && i < v.length ? v[Number(i)] : ...` -- it cost 26 ns an access in isolation
against the primitive's 17-21, and on the vector-heavy programs it caught 1.0-1.3x of a 1.4-2.1x
ceiling. Comparing a `bigint` with a number costs more in V8 than converting it once and comparing
numbers, which is what the primitive does. What caught nearly all of the ceiling was keeping the
primitive's order of work and removing the rest: the expansion calls a small runtime helper that
converts the index once, reads the array, and hands anything else to the primitive. Which part of
the old path cost most -- the generic call protocol around a primitive, or `assertIndex`, which many
primitives share -- was not separated.

*Consequence:* an expansion's fast path is measured against the primitive before it is kept. Doing
a primitive's checks inline is not automatically cheaper than calling it.

**R73. A tail call made directly is not always cheaper than trampolining it, and a limit counted in
calls does not bound the stack.**

The plan proposed measuring "a known compiled callee called directly while the stack is shallow".
Every tail call made as a plain JavaScript call, with no bound, was worth 1.2-1.4x on six canonical
programs, and three things the proposal assumed turned out false. A direct call is not always
cheaper: calling a continuation directly throws to get where it is going, where a returned `TailCall`
let the interpreter reinstate it without one, and `fibc` ran 2.6 times slower. "Shallow" cannot be
counted in calls: a chain through a procedure with 60 locals filled V8's whole stack in about 730
calls, and one with 200 overflowed in 400, so a limit that let `earley` gain -- about 1,000 calls --
would let a chain of large frames overflow where the trampoline never did. And counting per chain,
resetting at each non-tail call, does not bound the stack either: a program recursing through long
tail chains keeps every chain on the stack at once, and with a limit of 100 calls a chain it survived
132 levels where the trampoline survived 10,385.

*Consequence:* only a compiled procedure or a primitive is called directly; each call site charges
its own frame's size, known at compile time, to one budget shared by the whole stack, and gives it
back in a `finally`. A program that recurses deeply through tail calls spends the budget and gets
fewer of them: `earley` gains 1.2x of the 1.4x that no bound at all would give.

**R74. Compiled code recurses less than a sixteenth as deep as the interpreter, and the compiled
standard library inherits the limit.**

Calling convention B puts non-tail calls on the JavaScript stack. It was chosen for speed and for a
Scheme stack DevTools can show; how deep it could recurse was never measured. It is about 5,900
levels for a trivial procedure under Node's default stack, and fewer for larger frames; the
interpreter keeps its frames on the heap and recursed 100,000 deep without complaint. The standard
library the browser bundle installs is compiled, so there `make-list`, `map`, `list-copy` and
`equal?` all fail with "Maximum call stack size exceeded" on a list of 10,000 elements, which the
interpreter handles at 100,000. The 3,398 tests passed because none of them uses a list that long.
The CLI runs its libraries interpreted and is not affected; `append` overflows on 100,000 elements in
both tiers.

*Consequence:* recursion depth is a correctness property of the compiled tier, and it gets a plan
item of its own, ahead of compiling user code, which would extend the limit from the library to every
program.

**R75. Deep recursion's cost was not the counting the plan asked about, nor the move itself.**

The plan asked first what counting depth would cost on every non-tail call. That depended almost
entirely on how it was counted. Adding a frame before each call and taking it off after, with the
test at each call site, cost 5-12% on programs made of calls; storing the room left before each call
and taking the frame once on entry cost 1-4%, and 3 points of the difference on `tak` were comparing
with zero rather than reading a second field. Storing also needs no `finally`, so the one R73's design
used to give back tail-call stack went with it. Two costs nobody had asked about were larger. A move
itself is cheap, but each frame moved finishes in its procedure's resumable form: with the limit at a
quarter of the stack, `earley` moved 58 frames in four moves and ran a fifth slower. And frames moved
one at a time made the interpreter's frame stack as deep as the recursion, which every call from
compiled code into an interpreted procedure copies into a nested run: compiled `map` given an
interpreted procedure took a second on 20,000 elements and ran out of memory on 100,000.

*Consequence:* the limit is half the stack, and moved frames are held one interpreter frame per move,
linked. A change that deepens the interpreter's frame stack is measured with compiled code calling
interpreted code, since every nested run copies that stack.

*Annotated 2026-11-30:* "half the stack" is superseded by R190. The estimate understates frames
rather than overstating them, so 65,536 slots was about three quarters of V8's main thread, and more
than some engines' stacks hold; the limit is now measured on the engine (task 170).

**R76. The capture the tier refuses was believed unreachable until user code compiled. The compiled
standard library already reaches it.**

The design document said both refused capture shapes "are currently unreachable because user code
is never compiled", and the tier's own reasoning treated them as a question for the day user code
compiles. An outside assessment on 2026-09-26 repeated the belief; checking it disproved it. With
user code interpreted and the standard library compiled -- the browser's configuration -- an
interpreted procedure passed to `for-each`, which calls `map` with an interpreted procedure that
captures, crosses two boundaries between compiled and interpreted code, and `call/cc` refuses:

```scheme
(for-each (lambda (x)
            (map (lambda (y) (call/cc (lambda (c) (set! k c) y))) '(1 2)))
          '(a))
```

Under the interpreted standard library the same program answers. The belief held because every
test of the refusal compiled the procedures involved itself, and no test nested two higher-order
library calls with a capture inside.

*Consequence:* the refusal is a regression the browser already has, not a gate on a future feature,
and unwinding through nested interpreters is ranked as one. A limit described as reachable only
from compiled user code is checked against the compiled library with interpreted callers too.

**R77. Exactness is not preserved across the JavaScript boundary: it depends on how the function
was called.**

`ROADMAP.md` said conversion is "exactness-safe in both directions", and `Interoperability.md` that
Scheme numbers are raw JavaScript numbers, mapped one to one. Neither is true. Going out, an exact
`1`, an inexact `1.0` and even `1/2` all become JavaScript numbers, and an exact integer beyond
2^53 throws -- deliberately, since JavaScript cannot tell `1` from `1.0`. Coming back, the answer
depends on the path: `js-ref`, dot notation, `js-eval` and `js-invoke` read an integral-valued
number as exact, but calling a JavaScript function directly returns its result unconverted, so
`(exact? (id 1))` is `#f` where `(exact? (js-invoke o "f" 1))` is `#t`. The interpreter's direct call
converts the arguments and never the result. Compiled code agrees with the interpreter in every
case, so the compiler is not the cause. Arguments are converted shallowly with respect to pairs: a
list handed to JavaScript still holds `BigInt`s in its cars.

*Consequence:* the boundary's number rules are written down as they are, and the direct call is
made to agree with the other paths rather than documented as a second rule.

**R78. A raise compiled code could not perform needed no machinery of its own; and a test made on
every call costs according to where it sits, which neither an isolated measurement nor compiled
callees alone showed.**

The plan described `error` in compiled code as a pending raise the trampoline cannot run, and noted
that declining procedures that call `error` would decline most of the library -- as if the choice
were between the two. Neither was needed. Compiled frames never hold a handler or a `dynamic-wind`,
since a procedure that names one is not compiled, so everything in force where compiled code raises
is on the frame stack of the interpreter run beneath it. Throwing the raise to that run and letting
it run the `RaiseNode` is therefore exactly the interpreter's raise, including the debugger's pause
on an uncaught exception; the only part it cannot do is let a handler return, so
`raise-continuable` is refused.

Reporting a call to a non-procedure needs a test on every call whose value is wanted, and a `typeof`
of a value already in hand was expected to cost nothing. Where it sat decided the cost:

- written into the call expression, with the raw entry read by `?.` so that the empty list, `null`,
  does not throw first: `divrec` 9% slower, most of it the `?.`;
- as a statement ahead of the call: 1.6% on `divrec` measured in isolation, but 2-4.5% in the suite,
  on `fibfp`, `diviter`, `ack`, `divrec` and `dynamic`;
- a `try` around the call, testing only when it threw: nothing, on every procedure measured in
  isolation -- all of whose callees were compiled or primitive. A call into an *interpreted*
  procedure inside the `try` cost 15%, and `quicksort`, whose comparison procedure is interpreted,
  ran 9% slower. That is the call the compiled library makes to a program's callbacks, the
  browser's common case.

*Consequence:* the statement shipped. A change to the call site is measured in the suite as well as
in isolation, and with interpreted callees as well as compiled ones.

**R79. The conformance suites were taken as the net that would catch a missing standard procedure.
They do not test it.**

`call-with-port` is in `(scheme base)` and was never defined, found in 27 by writing a test that
needed it; the plan's entry for it guessed that the conformance suites, once inside `npm test`, would
presumably have caught it. With both suites running there, in both library configurations, all 1,201
tests pass -- and neither the chapter tests nor Chibi's R7RS tests, the original or the revised,
mentions `call-with-port`. `ROADMAP.md`'s "982 of 982 applicable" is a statement about the tests
the suite has, not about the procedures R7RS requires.

*Consequence:* completeness is checked separately, by comparing each library's exports with R7RS's
own listing of the identifiers each library provides.

**R80. Refusing a capture across more than one boundary did not keep captures across boundaries from
giving wrong answers, and unwinding through nested runs made alternation faster, not slower.**

The capture protocol refused a capture crossing more than one boundary between compiled and
interpreted code, on the stated ground that splicing the groups wrongly would give a wrong answer
rather than a failure. Two wrong answers were already there. A capture beneath a JavaScript
primitive that calls a procedure back, with compiled code beneath the primitive, counted as one
boundary: the unwind was handed to the primitive as a return value, and the run beneath completed
the capture without the frames between -- `(+ 1 (+ 100 (with-input-from-file ...)))` gave 11. And
a capture made by compiled code two boundaries down, reachable only with `allowCaptures`, gave
`(201 101 ...)` where the interpreter gave nested lists. Neither was refused; only the case that was
built out was.

Unwinding through nested runs was expected to cost: a move now copies every nested run's frames on
the way out, and the moved frames finish in resumable forms. The opposite was measured. Each nested
run starts on a copy of its parent's frame stack, which between moves grows by a sentinel a level,
so alternation was quadratic in its depth; moves reset it. A tree walk 400 deep through compiled
`map` went from 1.9 to 1.25 ms, and alternation 100 deep did not change.

*Consequence:* a run passes an unwind on only when its compiled caller can pass it on in turn, which
`flushable` already said; beneath a JavaScript caller the continuation leaves that caller out, as
the interpreter's always have; the one refusal left is beneath a redefined inlined primitive.

**R81. Compiled code evaluated a call's operands in an order of its own, and six thousand tests did
not notice.**

The differential fuzzer's first long run, 5,000 generated programs, found six the tiers answered
differently, all one cause. A call's value is a statement in generated code, but a global read, an
assigned local's read, or a sequence ending in one was an expression written into the call that
used it, so it was evaluated after every operand to its right, and the procedure itself was read
after its arguments. `(list g (f))`, with `f` assigning `g`, was `(5 10)` compiled and `(0 10)`
interpreted. R7RS leaves the order unspecified, so each answer is Scheme, which is presumably why no
test written by hand asked; but the interpreter is the reference semantics, and the whole-program
checks never assign what an earlier operand reads.

Fixing it cost nothing measurable in speed and 0.9% of the libraries' generated code, 3.8% of the
compiler's, most of it the procedure read into a temporary before arguments that make calls.

*Consequence:* operands go into temporaries in order when a later one could have an effect. The
fuzzer is how the next shape nobody wrote a test for is meant to be found; five bugs reintroduced
into the capture, moving, boxing and liveness machinery were each found within its first 27 programs.

**R82. The debugger's first policy could not leave the library compiled.**

The plan's first policy for debugging compiled code was to run the program's own code interpreted
while it was being debugged and leave the standard library compiled, and separately to fix or record
the pause a nested run ignores. They were one problem. The nested runs are made by compiled code
calling an interpreted procedure -- the compiled library's `map` calling the program's callback --
and a nested run is synchronous, so it cannot wait at a breakpoint: interpreting the program's code
while leaving the library compiled keeps every nested run it had. What fixes both is running the
library's compiled procedures as their interpreted closures too, which needed the closures, and
those were discarded on installing the compiled code. They are kept now, and the whole program is
switched while it is being debugged.

*Consequence:* declining to optimize comes first for the whole program, not per procedure, and
per-procedure declining is a refinement for speed under the debugger rather than the mechanism.
Code compiled in future must be compiled over a closure it keeps, or it cannot be debugged.

**R83. Against the other Scheme compiled to JavaScript, the calling convention the bake-off chose
wins on calls and loses on continuations, as it predicted -- and two programs are 40x behind for a
reason the compiler does not touch.**

The compiled tier had only ever been measured against the interpreter. Against Gambit compiled to
JavaScript, on the same V8, which uses the explicit frame stack the stage 2a bake-off rejected: calls
0.89x, fixnums 1.10x, flonums 0.27x, strings 0.04x, vectors 1.20x, lists 2.04x, bignums 1.65x,
continuations 2.59x -- our time over Gambit's. The bake-off's reasoning held: the native stack is at
least as fast for ordinary calls, and an explicit frame stack captures more cheaply. Against plain
JavaScript, calls are 2.0-2.9x, where the founding analysis measured `fib(30)` at 650x interpreted.

What nobody had seen, because class means hid it: `nboyer` and `sboyer` take 16 and 20 s compiled
against 21 and 24 s interpreted, 40x and 53x behind Gambit, most of the list class's gap. The ROADMAP's
"list 23x" is a geometric mean over programs one of which the compiler barely helps.

*Consequence:* the two are profiled with bignums, as what compiling barely speeds up; and a program
far from its class's mean is reported by name, not left inside the mean.

**R84. `nboyer` and `sboyer` were barely faster compiled because they were not compiled.**

R83 read their 16 and 20 s compiled, against 21 and 24 s interpreted, as something in them the
compiler does not speed up, and put them with bignums to be profiled. The profile said otherwise at
once: nearly all the time was the interpreter's own. Both programs define stub procedures and then
assign every real one from inside a single top-level `(let () ...)`, and the tier compiled top-level
procedure definitions only, so the whole benchmark ran interpreted in both tiers. `quicksort`
assigns its random number generator the same way. The coverage figure had hidden it too: "compiled
5 of 7 definitions" counted the stubs.

*Consequence:* top-level expressions, and definitions whose value is made by an expression, are
compiled as thunks called once where they make procedures or loop. `nboyer` went from 16.1 to 0.23 s
and `sboyer` from 19.7 to 0.22 s, ahead of Gambit compiled to JavaScript. A coverage figure counts
the code that runs, not the definitions that exist.

**R85. "982 of 982" counted three failures as passes.**

The Chibi suite's runner checks each result twice: with the Scheme harness's own comparison, and,
when that fails, by converting both values to JavaScript and comparing those -- meant for an exact
integer against the same integer as a JavaScript number. A test the second check passes is counted
as a pass. Three tests pass only that way, and each is a real difference: `read-char` and
`peek-char` return one-character strings where R7RS returns characters (`#\a` and `"a"` are both
`"a"` in JavaScript), found while writing a test of `call-with-port` that read a character;
`(inexact 1)` against the literal `1`; and a numeric literal in section 7.1 against the value it
reads as.

*Consequence:* the three are fixed or recorded as known deviations, and the suites run without the
rescue, so that a pass means what it says.

**R86. Real code is declined for `call/cc` used as an escape, not for exception handling -- and for
escapes the decline is the slower choice.**

The plan held that applications use `guard`, `parameterize` and the other control forms everywhere,
so that anyone trying the tier would meet those declines in the first program they wrote, and ranked
compiling the exception forms accordingly. The repository could not test that, since its Scheme
avoids them all. Measured instead on 1,855 procedures of SRFI reference implementations and
Snow-Fort packages: 406 are declined for a control form, and 399 of those end at `call/cc` -- 305
only by reaching a capture through another procedure. The exception forms, `parameterize` and
`dynamic-wind` together decline five. And the captures are almost all escapes, the continuation
called once before the capture returns, to leave a search or a fold early; only coroutine generators
and Schelog re-enter one. The default that declines captures was justified on `btsearch`, which
re-enters its continuations; on the escape shape (`benchmarks/run_escapes.js`) compiling the
captures is 1.5-3.9x faster than the default at every depth measured.

*Consequence:* the capture default and the reachability rule are measured again by shape before
anything else in 37; an escape fast path comes next; the exception forms last, once the libraries
that use them can be loaded at all.

**R87. Passing both conformance suites did not mean the reader and the library system conform.**

Loading the corpus for R86 found four bugs in code both suites run through on every test. A `rename`
import set crashed on the syntax R7RS gives it, `(rename set (from to) ...)`, because the parser read
the pairs as a flat list; nested import sets applied their filters in one fixed order, so `(only
(prefix lib p:) p:car)` imported nothing; a line comment ending in CR LF or CR swallowed the rest of
the file, so SRFI 41's reference implementation read as empty; and `#u8(#x41)` was rejected while
`#u8(65.5)` read as `#u8(65)`. The suites could not see them: the revised Chibi suite has its imports
stripped and the runner imports a fixed list of libraries whole; no test file has a CR in it; and the
bytevectors written in hex are all in the original Chibi file, which no runner loads, and which
could not have been read if one had. `(scheme inexact)`, which R3 called a packaging gap with a cleanup task to follow, had never
been importable, and the task had never been written down.

*Consequence:* the four are fixed and tested, `(scheme inexact)` exists, and what loading real
libraries found that is not fixed is in the plan: import filters that do not reach macros, the rest
of the audit's list, and dot notation against R7RS identifiers.

**R88. Task 33's debugger held in the CLI, and in the tests' setup, but not in the browser.**

Task 33 made compiled code run as its interpreted closures while a program is debugged, "so every
breakpoint fires in the CLI and the browser alike", and left the REPL's "will not fire" warning to
code compiled from its definition alone. Switching every user procedure to compiled code in 34
showed both claims to be narrower. The switch is made by the debug runtime once it is attached to
the interpreter (`setDebugRuntime`); the browser REPL and the development page assigned it to
`interpreter.debugRuntime` instead, so the runtime never knew its interpreter and nothing was
switched in the browser at all. The tests attach it properly, and the CLI does. And the warning
asked only whether a procedure was compiled, so a breakpoint set before `:debug on` -- as the CLI
starts -- was reported as never firing in every compiled procedure, the standard library's and every
procedure compiled over a closure included, which do fire; only the test that turns debugging on
first had been written.

*Consequence:* both pages attach the runtime, the warning skips procedures compiled over a closure,
and a test sets the breakpoint before debugging is on.

**R89. A string could not stay a JavaScript string until it was first changed.**

R31 corrected the first design for mutable strings -- a wrapper around a character array -- to
"immutable-until-mutated": keep the JavaScript string as the representation and turn it into a
mutable array only on the first `string-set!`. That cannot be done. `string-set!` is given the
string's value, not the places holding it, and a JavaScript string is a value with no identity:
every variable, pair and table holding it has its own copy, and two strings made separately with
the same characters are the same value, so there would be no telling which one the program
meant, or whether it was a literal. A string that may be changed has to be an object from the
moment it is made. What survives of R31 is inside that object: it holds a JavaScript string
until it is first changed, so a string never changed keeps V8's representation.

Implementing it found a second belief false. `Interoperability.md` said numbers cross to
JavaScript "the same in both tiers". They did not: the interpreter converts a JavaScript
function's arguments, and compiled code called one with the Scheme values as they were -- a
`BigInt` for an exact integer -- which, since task 34 compiles a program's own code by default,
is what a program met.

*Consequence:* a newly made string is a `SchemeString`, and every string crosses into JavaScript
as its characters; compiled code calls a JavaScript function through `callForeign`, which converts
as the interpreter does.

**R90. Declining procedures that capture is faster only when captures are frequent.**

The default that declines a procedure capturing a continuation, and every procedure that can
reach one, was kept on `btsearch`, where it was the difference between 2x faster and 2x slower,
and `ctak`. Measured with it on and off on all nine benchmark programs that capture, it is the
faster choice on three -- `btsearch` 4.5x, which re-enters its continuations to backtrack, and
`fibc` 1.8x and `ctak` 1.1-1.2x, which capture at every call -- and the slower on five, by far more:
`quicksort` 21x, `puzzle` 4x, `maze` 3.8x, `contfib` 2.9x, `threads` 1.35x; two are unchanged.
The losers of the default capture now and then, mostly to escape, which R86 found is nearly every
capture in real libraries; `run_escapes.js` agrees, 1.5-3.9x.

*Consequence:* the default cannot be justified on the programs it was chosen for, and cannot be
turned the other way without costing those. Which way it goes, or whether it is decided per
procedure as a program runs, is a decision for 37.

**R91. The re-entry counts are per procedure only for top-level procedures.**

The capture policy (37) was written, and documented in `unwind.js`, as counting "saves and resumes
of each procedure's frames, by its resumable form". A procedure nested in another has a resumable
form of its own for every closure made of it, so its counts are per closure: on `ctak`, 95,412
resumable forms each saved once and resumed once, where the source has three nested lambdas. Found
when the policy moved to Scheme and asked about each form at its first resume, which cost `ctak`
9%; the JavaScript policy compared two numbers inline at each resume and so never showed it.

*Consequence:* the policy is first asked at the resume its minimum names, which a closure resumed a
few times never reaches, and after that at the resume it names each time. Its decisions are
unchanged: only a procedure compiled over a closure, which is a top-level one, can be switched
back, and those have one resumable form each. A nested procedure's re-entries are still not
counted towards anything.

**R92. The tiers interoperate without conversion only when Scheme is the caller.**

`src/compiler/index.js` says that a compiled procedure keeps the interpreter's value representation
and calls its primitives, "so the two tiers interoperate without any conversion at the call
boundary". Between the tiers that holds. For a JavaScript caller it does not: a compiled procedure is
its own raw entry (`R.markProcedure`), with no entry facing JavaScript, so JavaScript calling it as a
plain function gets compiled code's own calling convention. The same definitions called from
JavaScript, interpreted and then compiled by the tier: `(define (five) 5)` returns `5` and then
`5n`; a string made in Scheme arrives as a string and then as a `SchemeString`; `(values 1 2)` as
`1` and then as a `Values`; tail calls 100,000 deep as their value and then as a pending `TailCall`
object; a recursion 100,000 deep as its value and then as a JavaScript stack overflow; and an
integer JavaScript passes in arrives exact and then as the JavaScript number, so the procedure
computes inexactly. A page meets all of it by default, since the tier compiles a procedure that
makes procedures when it is bound, and so the callbacks a page makes.

No test had combined the tier with JavaScript calling Scheme. The tests that run compiled code from
JavaScript go through the interpreter or `settle`, none called a compiled procedure as a plain
function, and the interop suites, which do call Scheme procedures that way, ran without the tier. The
raw entry was made for one direction (R32), compiled code calling an interpreted closure, and nothing
was made for the reverse.

*Consequence:* a compiled procedure's plain call is to face JavaScript as a closure's does, with the
raw entry beneath it for compiled code to call. Until it does, the tests in
`tests/tiers/js_caller_tests.scm` are expected to fail with the tier attached.

**R93. A procedure whose second call comes from compiled code is never compiled.**

`src/compiler/tier.scm` compiles a top-level procedure that neither loops nor makes procedures "on
its second call". Not when compiled code makes that call. A helper called only from a compiled loop
-- `(define (square x) (* x x))` from a looping `sum-of-squares` -- stays interpreted for good. The
call runs in an interpreter nested beneath the compiled code, where compiled frames may move to the
heap; the tier's hook calls `tier-due!` through `call` in `src/compiler/lowering.js`, which, unlike
every other JavaScript that calls Scheme, does not stop them moving first. Compiling runs
`emit-guarded` in `driver.scm`, left interpreted because its `guard` expands through `call/cc`; that
capture, in the compiler's own interpreter, finds moving allowed -- the permission is global, set
by the program's compiled code -- and unwinds out through the compiler's compiled frames to `call`,
which returns the unwind as `tier-due!`'s value. The tier ignores it. By then the closure has been
taken off the tier's waiting table and its count set to zero, so it is never tried again. Measured:
`tier-due!` returned the unwind every time it was called beneath compiled code, with over 65,000
slots of stack room left, and never when called from the top level. The unwind's state is left set;
the program's own captures and deep recursion afterwards still gave the right answers.

The suspicion recorded in task 71 was narrower: frames moving when the stack ran low. Any capture
moves them, and every compile captures.

*Consequence:* either `call` stops frames moving before it calls, as `callForeign` does (71), or the
interpreter applies the tier's hooks itself as Scheme, so that the capture unwinds into an
interpreter (74). `tests/tiers/tier_compiles_tests.scm` expects the failure until one of them lands.

---

**R94. Compiling is on the path a user waits on.**

R52 put the cost of the compiler's Scheme almost entirely off any path a user waits on, "the
library is lowered at build time and a program's definitions are lowered once each", and the header
of `src/compiler/lowering.js` said the same. Once each is not little. The canonical programs, at the
sizes the suite runs, were assembled as `run_r7rs.js` assembles them and run form by form through
`runTopLevel` with the tier attached, set up as `tests/run_tiered_scheme_tests_lib.js` sets up a
page, with the time in the tier's two hooks counted. Most of a short program's time went on
compiling it: `scheme` spent 355 of its 380 ms in the hooks, compiling 93 procedures, about 3.8 ms
each; `fib` spent 102 of 111 ms compiling 4, since the first compiles take about 25 ms each while the
compiler's own compiled code is cold. It was so before 71 as well -- `scheme` 312 of 342 ms -- so
this is not 71's doing; 71 has the tier compile more, 554 names against 411, which made programs
whose newly compiled procedures are not hot up to 20% slower (`string` 33 to 41 ms) and those whose
hot procedure it now compiles 1.4-5.75x faster. Nothing measured it: the canonical harness compiles
each definition as it appears, before the run it times, and the CLI's figure for the tier (34) was
`fib(30)`, which runs long enough to repay its compiling.

*Consequence:* what compiling costs a program under the tier is measured, and then reduced (80).

---

**R95. Applied by the program's interpreter, the tier's Scheme runs where the program's debugger can pause it.**

Task 74 was planned as the interpreter applying the tier's Scheme procedures itself, as it applies
any procedure, with the calls staying out of the program's debugger "as they are now". The two do
not go together. A prototype applied the hook for a waiting closure's calls running out that way,
through the interpreter's trampoline: every compile's capture, in the compiler's interpreted
`emit-guarded`, then unwound out through the compiled hook into the program's interpreter -- 302 of
302 compiles in one run, where called from JavaScript each stays within the compiler's own run -- and
the program's interpreter ran the rest of `emit-guarded`. An enabled debug runtime was asked whether
to pause at nodes of `driver.scm`. It costs nothing measurable either way: about 3 ms a compile, and
a compile beneath interpreted recursion 100,000 deep no slower than one at the top. So keeping the
compiler's Scheme out of the program's debugger takes either a direct call, with compiled frames
kept from moving, or a rule in the debugger that skips the system's code.

*Consequence:* the direct call (74, decided by the user); a mode in which the debugger may pause in
the system's code, wanted later, needs the other (62).

---

**R96. `js-auto-convert` controls nothing.**

`(scheme-js js-conversion)` exports `js-auto-convert`, a parameter its library describes as
controlling "whether automatic deep conversion happens at JS boundaries", `'deep`, `'shallow` or
`'raw`. Nothing reads it. What decides the conversion of a result JavaScript receives, and of the
arguments the interpreter passes to a JavaScript function, is a JavaScript property,
`interpreter.jsAutoConvert`, read in `unpackForJs` (`interpreter.js`) and in the interpreter's call
of a JavaScript function (`frames.js`), defaulting to `'deep'` and set nowhere in `src/`. So
`(parameterize ((js-auto-convert 'shallow)) ...)` changes no conversion. Found documenting the
conversions as public interop (72).

*Consequence:* `Interoperability.md` says so; whether the parameter is made to control the
conversions or is removed is a task of its own.

---

**R97. A closure a library makes at its top level, inside a `let` or a call, cannot go in a prebuilt table.**

`generate-environment` compiled every interpreted closure a library binds at top level, and a test
(`prebuilt_library_tests.js`) expected one made by `(define scaled (let ((k 3)) (lambda (x) (* k
x))))` to be in the library's table. Its code cannot work there. Compiled against the closure's own
environment, it reaches `k` by its name, and a local's name carries the counter the analyzer renamed
it with in that run (`k_$2164`); the run that installs the table gave it another, so the first call
fails with an unbound variable. Nothing caught it, because the shipped libraries made no such
closure at top level until 78 defined the current ports with `make-parameter`, whose closures
interpreted at load are exactly this, and `(scheme core)`'s table then failed to install. The tier
is not affected: it compiles a closure in the run that made it, where the names agree.

*Consequence:* `generate-environment` declines a closure not made at a program's or a library's top
level, saying why (78); a library that wants such a procedure compiled defines it at top level, as
the current ports now are.

---

**R98. Starting the rest of the compiler at its first compile needs JavaScript.**

Task 69's first candidate was to start only the tier's policy when the tier is attached, as a small
library, and the rest of the compiler at the first compile: "a rearrangement of the compiler's
Scheme libraries that adds no JavaScript". The second half cannot be written in Scheme as things
stand. The compiler's libraries load into a registry of their own (`withPrivateLibraries` in
`library_registry.js`), which is made for the one call that loads them and dropped when it returns;
loading the rest later, into the same libraries -- the tier's records and the compiler's must be one
`(scheme core)`'s -- needs that registry kept and entered again, and Scheme has no procedure to ask
for a library to be loaded at that point. Both are JavaScript: a change to `library_registry.js`,
which 64 is to port, and a procedure the compiler's host library would give. Measured, on the CLI,
the start costs about 166 ms: `(scheme core)` 41 (31 its source, 10 its table), SRFI 1 16, SRFI
152 19, and the compiler's own library 85 (53 and 32); the candidate would move about 120 ms of it to
the first compile, and save it outright only for a program that never compiles.

*Consequence:* 69's first candidate waits for 64, under *Scheme first*'s first criterion, or for a
decision to make the registry change before it.

---

**R99. Installing a library's prebuilt table is not invisible to the program.**

`src/compiler/prebuilt.js` moved "only the compilation step" to build time: a shipped library still
loads from its source, interpreted, and its table is then installed over the closures the source
made, in the library's bindings and, through `substituteLibraryValues`, wherever an import copied
them. That was taken to be every place a closure could be held. It is not: a library can make
values as it loads that hold its procedures, and those went on holding the closures. Found by two
of SRFI 128's tests, `(eq? default-hash (comparator-hash-function equal-cmp))` and the same of the
default comparator, which pass in the ordinary test runner, where libraries are interpreted, and
failed on every page and CLI run, where they are prebuilt. A search of everything the shipped
libraries' bindings reach found sixteen such references in two libraries: the four comparators SRFI
128 makes at its top level, records holding `any?`, `default-equality`, the default ordering and
`default-hash`; and the three current ports' parameter cells in `(scheme core)`, pairs holding their
converters. So a
procedure was not `eq?` to itself, and ran interpreted wherever it was reached through the value: a
hash table made from the default comparator, 20,000 list keys inserted and looked up, took 329-346
ms on a page against 78-80 once the comparator holds the compiled procedures. The compiler tier is
the same in kind: a program's procedure it compiles on its second call is replaced where its name is
bound, and a list the program made before then holds the closure.

*Consequence:* the library system substitutes inside the pairs, vectors and records the libraries'
bindings reach, whenever it substitutes (82); a program's own data under the tier is open (83).

**R100. A library's macro could not reach the library's own bindings.**

`docs/hygiene.md` says free variables in a template "resolve in their definition context", and the
analyzer's comment on the path that would do it called it never needed: across the test suite,
3,966 macro-introduced free identifiers were looked up in the scope registry and all 3,966 missed,
so each was taken to be a global of the program using the macro. The misses were the bug. A
library's top-level definitions are registered under the library's scope, and an identifier its
macro's template introduced carried only the expansion's scope, never the library's, so it could
not match: it was looked up where the macro was used. A program using an exported macro whose
template calls a procedure the library keeps to itself got "unbound variable". Found by Rapid
Scheme's `(rapid test)`, whose `test-assert` expands into `test-result-alist!`, an unexported record
modifier, and on which fifteen Snow-Fort packages' tests depend; also chibi's `test`, which expands
into `test-run`, where a library imports only `test`. No library in this repository exported such a
macro, which is why nothing failed here; every bundled macro's free identifiers name procedures the
program also imports.

*Consequence:* an identifier a library's macro introduces carries the library's scope, and resolves
to the library's binding wherever the use site does not hold that same procedure by name
(`libraryBindingEnv` in `syntax_object.js`); `tests/core/scheme/library_macro_tests.scm`.

**R101. Macros were one namespace for the whole process.**

The library loader implements R7RS libraries, and a library's procedures are its own; its macros
were not. `define-syntax` defined a macro by name in one registry for the process, an import of a
macro or keyword did nothing (the analyzer would find it by name), and so `rename`, `prefix`,
`only` and `except` did nothing to syntax either. Found three ways in the corpus: `(rapid match)`
imports `(rename (scheme base) (... ellipsis))` and `(rapid quasiquote)` imports `quasiquote` as
`scheme-quasiquote`, neither name then naming anything; `(rapid match)` and `(rapid rbtree)` each
define a `compile-pattern` of their own, so whichever loaded second expanded the other's patterns;
and `(rapid quasiquote)` defines `quasiquote`, which then expanded every later quasiquote in the
process -- `(scheme core)`'s, loaded afresh for the next program `benchmarks/run_tier.js` ran, among
them.

*Consequence:* each library, and a program's top level, binds the keywords it imports, under the
names it imports them as, and the macros it defines (`InterpreterContext.defineKeyword`), and the
analyzer looks a name up there before the process-wide registry, which remains for names nothing
binds (`tests/core/scheme/keyword_rename_tests.scm`). A library that binds a name only by defining
it for the process is still reached by it: `(scheme core)` imports no `quasiquote`, so it finds one
by name, which is why `run_tier.js` now puts the process's macros back after each program.

**R102. "(scheme base) [syntax] 40/40 complete" was not checked.**

`scripts/audit_r7rs.js` reports `(scheme base)`'s syntax complete, but assumes syntax present
rather than probing it ("syntax assumed present: 43"). `(scheme base)` exported none of `...`, `_`,
`=>`, `else`, `syntax-rules`, `include`, `include-ci` or `cond-expand`, all in Appendix A, so none
could be renamed or excluded; `(rapid match)`'s `(rename (scheme base) (... ellipsis))` renamed
nothing. They are exported now; `syntax-error` is not implemented at all.

**R103. Four of the corpus's seven test programs did not pass.**

`run_tier.js --set corpus` ran seven test programs, the ones that ran on this implementation, and
the rest were said to fail. "Runs" was not "passes": a corpus program counts as right whatever its
tests report, and the set compares the tier's output with the interpreter's. chibi-string failed 20
of 52 (it compares characters with `eq?`, which R7RS leaves unspecified and which was #f here),
chibi-term-ansi 4 (a closure called with an extra argument dropped it rather than signalling an
error), edn 22 (it compares records with `equal?`, which R7RS leaves unspecified and chibi makes
structural), and chibi-diff 2, whose colour tests pass only with `TERM` set. Characters are now one
object per code point and closures check how many arguments they are given, so the first two pass;
edn's and chibi-diff's are the programs' own assumptions.

**R104. The manifest said SRFI 48's repository holds only its specification.**

`benchmarks/corpus/manifest.json` gave that as why `(srfi 64)`'s `execution.sld` and
`test-runner-simple.sld` could not be loaded. SRFI 48's repository keeps its reference
implementation as `test/srfi-48.scm`, a file of definitions, which a wrapper now makes `(srfi 48)`;
SRFI 35's, from Taylan Kammer's collection, is pinned too. Neither was the obstacle that mattered:
`(srfi 64)`'s `source-info.sld` imports R6RS's `(rnrs syntax-case (6))`, so the corpus's SRFI 64,
and every test written against it, cannot be loaded by an R7RS-small implementation.

**R105. Code compiled at run time ran as the prebuilt tables' code does.**

It did not: the tables are ES modules, so their code is strict, while `instantiate` in
`src/compiler/host.js` made a run-time procedure with `new Function`, whose code is sloppy unless it
says otherwise. Nothing told the two apart until a procedure's code read `arguments` -- the arity
test the corpus fixes put at the head of every fast form -- where sloppy code makes an object
aliased to the parameters. Its frames grew past the stack room each procedure reserves, and fuzz
program 111, a compiled recursion 6,768 deep through a second procedure, ran out of JavaScript stack
before its frames moved to the heap, while the same code in a table would not have. Run-time code
is strict now, as the tables' is.

**R106. Scope 0 was the top level's.**

`GLOBAL_SCOPE_ID`, the scope the analyzer gives a program's top level, is 0, and so was the first
scope `freshScope` made; the first library a process loaded -- the CLI's `(scheme base)` -- was given
it. Its environment was then the top level's library environment (`lookupLibraryEnv(0)`), so every
top-level `syntax-rules` macro was taken for that library's: an identifier its template introduced
named that library's binding of the name wherever the use site held something else. On the CLI,
`(define (log . items) 'logged)` and a macro expanding into `(log x)` gave `0.0`, the `log` of
`(scheme primitives)`, which `(scheme base)` imports and does not export. And the library's
keywords were the top level's: a program saw `define-record-field`, `define-class-field` and
`define-class-method`, which it had not imported, and a top-level `define-syntax` unbound the
library's keyword of its name. A test process loads hundreds of libraries after its first, so
nothing here failed. Found designing R107's release of library scopes, which would have dropped
scope 0's library and changed the top level's expansions with it.

*Consequence:* no fresh scope is the top level's; scopes start at 1, after a reset too.

**R107. A table of `WeakRef`s did not release a library once nothing else held it.**

The tables keyed by a library's scope (`libraryScopeEnvMap`, `keywordBindings`) kept every library
loaded in a short-lived registry, and through its environment its program's global environment: the
tier benchmark grew by 10 MB a run of `messages` and ran out of a 4 GB heap. Holding the
environments through `WeakRef`s, with each macro holding its own library so that one kept by name
for the process still expanded as before, measured exactly as before: 10 MB a run. A heap snapshot's
retaining path ran from `weak_refs_keep_during_job`. ECMAScript keeps whatever a `WeakRef` refers
to alive until the job that made or read it ends, and `run_tier.js` runs every program in one job,
as a script run from start to end does; `FinalizationRegistry` callbacks too run only after it. A
test that awaited before collecting passed, since an `await` ends the job.

*Consequence:* within one job, only a `WeakMap` or an explicit removal lets go. The scope table holds
its libraries, and a registry made by `withPrivateLibraries` takes the entries made while it was
current with it when it ends; a macro holds the libraries its expansions name by scope and puts
their entries back when it expands where they have gone. A library's keywords are kept in a
`WeakMap` keyed by its environment. `tests/functional/library_release_tests.js` collects in the job
that dropped the libraries, watching them with a `FinalizationRegistry`, which keeps nothing alive.

**R108. The scope tables were not all that kept every run.**

They were found from a heap snapshot, as what retained a program's records, and taken to be the
rest of the tier benchmark's growth. With them fixed, `messages` kept 0.7 MB a run instead of 10, but
the corpus set alone still grew from 27 MB to 2.2 GB live, and `rapid-mapping` 48 MB a run: the
syntax intern cache (`syntaxInternCache`, a name and its scopes to the one syntax object for them)
kept every syntax object ever interned, and since each expansion makes a scope of its own, nearly
every one is new -- 137,000 a run of `rapid-mapping`. It holds no environment, so no retaining path
from a library reaches it. Over the whole benchmark it reached JavaScript's limit on a `Map`'s
size, about 16.7 million entries, and from then every expansion failed with "Map maximum size
exceeded": the last two corpus programs and all three page programs, which the report gave as
failing without the tier.

*Consequence:* a registry made by `withPrivateLibraries` takes with it the syntax objects interned
while it was current that hold a scope made since it began. A leak is measured by what grows,
object counts compared between snapshots, not only by what retains something already suspected.

---

## Appendix — the original staged plan

Kept because it is the plan the entries above were measured against, not because it is the plan.
The current one is [compiler_plan.md](compiler_plan.md). Stages 0, 1, 2a and 2b are done; Stage 3 was folded
into "code generation, for the first time".

### Plan of attack (historical)

Four stages, each independently valuable, each gated on measurement. Stage 1 is worth doing
whether or not Stage 2 ever happens, and it de-risks Stage 2 because the compiler emits code
against the same runtime.

### Stage 0 — Measurement and instrumentation

Make progress legible before changing anything.

- Extend `benchmarks/` beyond its current numeric-tower framing. Add the standard programs from
  the Thivierge/Feeley evaluation so results are comparable to published numbers: `fib35`,
  `nqueens12`, `oddeven`, plus the continuation-heavy set `ctak`, `contfib30`, `btsearch2000`,
  `threads10`. Consider pulling a subset of `ecraven/r7rs-benchmarks`.
- Add a cross-implementation harness. Gambit (`gsi`) and Racket are already installed on this
  machine; record their numbers alongside ours in `benchmarks/baseline.json`.
- Add a `--cpu-prof` profiling script and a per-node-type step counter behind a flag, so the
  cost of a change is attributable rather than guessed.
- Run an **R7RS-small conformance audit** to size the compliance gap before committing to a value
  representation — mutable strings are known; find the rest. A published conformance suite plus
  Appendix A of `docs/r7rs-small.pdf` is the reference.
- Key files: `benchmarks/run_benchmarks.js`, `benchmarks/save_baseline.js`,
  `benchmarks/compare_baseline.js`, `benchmarks/baseline.json`.

**Gate:** a reproducible table covering compute, allocation, `call/cc`, and interop, plus a
written list of compliance deviations.

> [!TIP]
> **Stage 0: done.** Delivered as planned, plus three things not in the plan: the three broken
> debugger behaviours were fixed (see [R2](#revision-log)); the step counter became
> `src/debug/instrumentation.js`, which wraps the interpreter rather than adding a hot-path branch;
> and `npm run benchmark:record` was added later, which regenerates
> [performance_progress.md](performance_progress.md) from an append-only history so results after
> each stage stay visible without hand-maintenance.
>
> Commands: `benchmark:standard`, `benchmark:steps`, `benchmark:profile`,
> `benchmark:implementations`, `benchmark:record`, `audit:r7rs`.

### Stage 1 — Fix the representation, no compiler

> [!IMPORTANT]
> **Stage 1: done, at 2.57x against a 10–30x estimate. See [R4](#revision-log)–[R7](#revision-log).**
> The item list below is preserved as written. Two things about it were wrong: it named lexical
> addressing (item 3) as the biggest available win when measurement put the whole cost of variable
> lookup at ~15% of runtime, and it omitted the technique that actually produced most of the gain —
> inlining subexpressions that cannot capture a continuation ([R5](#revision-log)). Items 3, 4 and 6
> were deliberately not done; what was done and why is in `ROADMAP.md` and `CHANGES.md`.
>
> Outcome: `fib` 593 → 136 ms, evaluator dispatches down 3.4–5.7x, gap to Gambit `gsi` from ~26x to
> ~8x, primitive work up from 2.8% to 8.5% of runtime.

All of this is interpreter work with no architectural change, and all of it is reused by the
compiler later. Ordered by measured impact per unit effort.

1. **Binary fast paths for arithmetic and comparison.** Make `<`, `>`, `=`, `<=`, `>=` native
   primitives with a 2-argument fast path and a variadic fallback; give `+`, `-`, `*` a
   `typeof a === 'bigint' && typeof b === 'bigint'` path ahead of the tower dispatch. Drop the
   `forEach`/`reduce` closure allocation in `math.js:305`. Files: `src/core/primitives/math.js`,
   `src/core/scheme/numbers.scm`, `src/core/interpreter/type_check.js`. *Measured: 1.93x from
   the comparison operators alone.*
2. **One `AppFrame` per call, not one per argument.** Evaluate arguments into a pre-sized array
   with an index; precompute the operator/operand layout at analysis time instead of rebuilding
   it per invocation. Kills the O(n²) copying and most of the 23% in `frames.js`. Files:
   `src/core/interpreter/frames.js`, `src/core/interpreter/ast_nodes.js`.
3. **Lexical addressing.** The analyzer already alpha-renames and already knows each lambda's
   parameter list — extend `SyntacticEnv` to compute `(depth, index)` for every `VariableNode`,
   and make environments flat arrays (`Rib { vals, parent }`) instead of `Map` chains. Keep a
   *static* `names[]` on the rib template for the debugger, replacing the per-call `nameMap`.
   Files: `src/core/interpreter/analyzer.js`, `src/core/interpreter/environment.js`,
   `src/debug/state_inspector.js`.
4. **Global value cells.** Resolve top-level and library references to a mutable cell at analysis
   time, so a global reference is `cell.v` rather than a walk to the root. Directly targets
   `symbol-lookup-100K` (1,506 ms today).
5. **Cheap allocation removals.** Drop the discarded `Map` in the `Environment` constructor;
   replace `Object.defineProperty(closure, 'name', ...)` in `createClosure`
   ([values.js:96](../src/core/interpreter/values.js:96)) with a plain property, which currently
   forces every closure into dictionary mode; make `pushJsContext`'s `[...fstack]` copy lazy so
   it is paid only when a closure or continuation actually escapes into JS.
6. **Unify `run` and `runAsync`.** They are hand-maintained near-duplicates
   ([interpreter.js:235](../src/core/interpreter/interpreter.js:235) and
   [interpreter.js:440](../src/core/interpreter/interpreter.js:440)), and only `runAsync` can
   actually pause. Every subsequent change otherwise has to be made twice.

**Gate:** re-run Stage 0. Expectation is **10–30x** (fib(30) from 6.5 s into the 250–650 ms
range, i.e. Gambit-interpreter territory). If it lands far below that, re-profile before
committing to Stage 2 — the compiler's win depends on the same costs being real.

> [!IMPORTANT]
> **Gate outcome: missed on both measures, and the gate's own instruction was followed.**
> The suite came in at **2.57x** geometric mean against a 10–30x target. On the gate's own
> yardstick, `fib(30)` went from 6,524 ms to **1,650 ms** — a 3.95x improvement, but well outside
> the predicted 250–650 ms band.
>
> The gate said: *"If it lands far below that, re-profile before committing to Stage 2."* That is
> what happened, and re-profiling produced [R4](#revision-log) and [R7](#revision-log): the
> remaining ~55% of runtime is frame machinery that cannot be removed without changing the
> execution model.
>
> **This does not weaken the case for Stage 2; it sharpens it.** The gate's worry was that "the
> compiler's win depends on the same costs being real". Those costs are real — they are simply not
> reachable from inside an AST-walking interpreter. Primitive work is now 8.5% of runtime, so
> ~90% of it remains interpretive overhead, and the measured headroom to Racket CS is still
> 300–600x on call-heavy programs.

### Stage 2a — Calling-convention bake-off

Before committing, settle the decision above with data. Build a throwaway compiler for a Scheme
subset (lambda, `if`, `let`, arithmetic, `call/cc`) under **both** conventions and measure:
normal-path speed on `fib35`/`nqueens12`/`oddeven`, capture-heavy speed on `ctak`/`contfib30`/
`threads10`, deep tail recursion, and — critically — **what the Chrome DevTools call stack and
scope panel actually show** for each, with a source map attached. That last item is a
30-minute experiment that decides whether the extension can be retired, and it should be run
early rather than assumed.

> [!NOTE]
> **Revised after Stages 0 and 1.** Three additions to this bake-off:
> - Go in **neutral** on continuation cost, not tilted toward (B) — [R1](#revision-log).
> - Have both prototypes classify subexpressions by whether they can capture a continuation, and
>   emit frames only where one can. This was worth ~5x in dispatch count in the interpreter and is
>   the same information both conventions are organised around — [R5](#revision-log).
> - Whatever continuation representation each prototype uses must tolerate capture-during-argument-
>   evaluation and multi-shot re-invocation; frame mutation and clone-at-capture are both ruled out
>   for the reasons in [R6](#revision-log). The tests in `tests/core/scheme/number_tests.scm` pin
>   the required behaviour and should be run against both prototypes.
>
> Budget the DevTools experiment first. It is cheap and it is the only input that decides whether
> `extension/` can be retired.

**Gate:** a written convention decision with numbers and DevTools screenshots behind it.

> [!IMPORTANT]
> **Decision: convention B — native JavaScript stack, trampoline for tail calls, cooperative
> unwind for capture.** See [R10](#revision-log)–[R14](#revision-log) for the measurements.
>
> Both prototypes were built from a shared front end and both pass all eight benchmarks, including
> the two requiring multi-shot continuations. Prototypes are in
> [`experiments/stage2a/`](../experiments/stage2a/); run `node experiments/stage2a/summary.js`.
>
> **Why B:**
> - Faster on the normal path by up to 3.3x, and faster overall — 17.5x over the interpreter
>   against A's 13.0x. The plan expected to be trading performance away for debuggability; there
>   is no trade.
> - One live Scheme frame is one live JavaScript frame, so the Scheme call stack is visible to any
>   JavaScript debugger. Under A it is one frame. This is what decides whether `extension/` can be
>   retired, and it is not close.
> - It gives up 1.2–1.5x on three of the four capture-heavy benchmarks, which is a small price for
>   the normal path that dominates real programs.
>
> **The cost, which is real:** B's generated code is **4.09x larger**, because a procedure needs a
> second, re-enterable copy to be resumed after a capture. Code size matters for browser delivery.
> The prototype emits that twin for every procedure; an effect analysis proving a procedure can
> never capture would drop most of them. That is now a named Stage 2b task.
>
> **Still to verify before deleting `extension/`:** the stack *shape* was measured, not the
> source-map relabelling of those frames in DevTools. That end-to-end check belongs in Stage 2b.

### Stage 2b — The compiler tier

Add a backend that emits JS source, reusing the Stage 1 runtime.

- **Introduce a real IR.** Since the implementation is open to change, do not compile the analyzed
  AST directly to JS. Lower it first to an explicit intermediate representation — ANF or CPS over a
  control-flow graph, in the manner of Gambit's GVM or Guile's CPS-SSA. Direct AST→JS codegen
  removes interpretive overhead but supports almost no real optimization; an IR is what later makes
  contification, inlining, unboxing, and closure elimination expressible at all. This is the
  difference between landing at ~10x native JS and approaching ~2x. The AST→IR lowering is also the
  natural place to do the tail-position analysis the current analyzer does not do (every call is a
  `TailAppNode` today; the name is vestigial).
> [!NOTE]
> **Revised after the canonical suite (R29, R30).** The ordering below is wrong. Value
> representation is listed as something to do "at the same time" as codegen; the measurements say it
> should come **first**, because the compiler tier is worth 4.17x on call-heavy code and 0.97–1.35x
> on every other workload class. Codegen improvements multiply a term that is not dominant in five
> of seven classes. The IR argument in the bullet above, which R16 walked back, is also back on the
> table for the same reason.

- **Revisit the value representation at the same time.** This is the only cheap moment to do it.
  Candidates: fixnums as JS numbers with a checked promotion to BigInt on overflow (the ~3x tower
  cost measured above), unboxed flonums, mutable `SchemeString` per the compliance note, and
  dropping the `source` field from every runtime-allocated `Cons`.
- **Codegen model:** one JS function per Scheme lambda, per the convention chosen in 2a. Tail calls
  become trampoline returns either way. Follow Thivierge/Feeley's optimizations — branch-destination
  inlining, branch-destination call, intermittent polling — and Marshall's rule of signalling
  control transfer with a distinguished return value rather than an exception.
> [!IMPORTANT]
> **Constraint discovered in Stage 1 — see [R6](#revision-log).** Whatever continuation
> representation is chosen must tolerate capture during argument evaluation and multi-shot
> re-invocation. Two tempting designs are ruled out: frames cannot be advanced in place, because
> `call/cc` shares them with every continuation captured during the call; and they cannot be cloned
> at capture, because `dynamic-wind` finds the common ancestor of two stacks by frame **identity**.
> `tests/core/scheme/number_tests.scm` pins the behaviour.

- **Continuations:** under (A), capture heapifies the frame array (their `heapify`/`underflow`),
  which maps closely onto today's `createContinuation`
  ([values.js:139](../src/core/interpreter/values.js:139)). Under (B), capture runs the unwind protocol
  and rewind rebuilds a fresh chain. Multi-shot works in both because frames are copied, not consumed.
- **Source maps** are emitted from the start, not retrofitted — including `x_google_ignoreList` for
  runtime files and column-accurate mappings for expression-level breakpoints.
- **Macro phase separation and explicit renaming** land here (see *Two design questions* below),
  since the expander and compiler must agree on phases.
- **Debug modes:** compile-time flag emitting `full` / `statement` / `off` debug points, with a
  side table mapping each point to `{filename, line, column}` and each rib to its variable names.
  `SchemeDebugRuntime`'s interface is redesigned around these emitted points rather than
  `ctl.source` — confirmed as acceptable. The debugger's current coupling to interpreter internals
  is the part to plan deliberately: `StateInspector` walks `Environment.parent`/`.bindings` as raw
  `Map`s, and the REPL's `:eval` reconstructs the analyzer's alpha-renaming from `nameMap`
  ([repl_debug_commands.js:206](../src/debug/repl_debug_commands.js:206)). Both need a defined
  replacement API rather than incidental access to whatever the runtime happens to expose.
- **Tiering and fallback:** the interpreter stays **permanently**, as the CSP-safe execution mode,
  the reference semantics for differential testing, and the maximum-fidelity debug tier.
- **Retire or shrink the DevTools extension** once source-map debugging is verified — a deliverable
  in its own right, not a side effect.
- **Loading:** AOT-compile `src/core/scheme/*.scm` into the bundle (extending
  `scripts/generate_bundled_libraries.js`, which today only inlines source text), so stdlib
  procedures like `map`/`assoc`/`append` stop being interpreted.

**Gate:** whole test suite green under both tiers, plus a differential harness asserting
interpreter and compiler agree on every test.

### Stage 3 — Optimization

Only once Stage 2 is correct and measured: direct calls to statically known procedures, primitive
inlining, arity specialization, unboxed fixnum paths guarded by tower fallback, and escape
analysis to stack-allocate environments for procedures whose closures never escape.

---

**R109. The library system in Scheme was to cost 5-10 ms a start.**

Task 64's design estimated what moving the library system to Scheme would cost a start: reading and
running its source, 5-10 ms, which it is (8). The start grew by 87 ms from the CLI without the tier,
118 with it, and 77 for a page. The estimate counted the library system's source and nothing it
does. Kept apart from programs, the library system loads its own `(scheme core)`, so a process
loads that twice, 24 ms counting the reader's and analyzer's warming up. And the loader itself is
interpreted: binding each of a library's exports, finding each export's value, taking each
`define-library` apart -- loops the JavaScript ran in microseconds -- took the CLI's imports from 48
ms to 100. The belief under the estimate, that loading libraries is a small cost beside a program's
own work, holds for a long program and is false at a start, which is mostly loading the standard
library; and for the corpus, whose libraries load from source, short programs took about 22 ms more
each, 1.45 times as long in the geometric mean.

*Consequence:* the library system has to run compiled. It has a prebuilt table, as every shipped
library does, which nothing installs while the seed loads it.

**R110. A closure run compiled was called as a compiled procedure is.**

Task 83's design had a closure the compiler compiles stay the object its holders have, unmarked as
a closure and given the compiled procedure's raw entry, "so neither tier asks anything more on a
call". The interpreter asked nothing more: `fib(27)` interpreted was as fast as before. But
compiled code calling it was slower: `fib(30)` under the tier went from 34 ms to 50. Compiled code
reads its callee's raw entry from the callee, and the callee was now the closure, whose properties
V8 kept in its slow dictionary form, and had since the closure was made: `createClosure` named the
function with `Object.defineProperty(closure, 'name', ...)`, which reconfigures a function's own
property. So every read of a closure's properties had been a hash lookup -- not only compiled
code's, but the interpreter's of its parameters, body and environment at each call. Named by the
key it is made under instead, a closure keeps fast properties, as a compiled procedure has: `fib(30)`
under the tier 34 ms again, `fib(27)` interpreted 455 to 402 ms, and making 300,000 closures 397 to
283.

*Consequence:* a function's own properties are not reconfigured after it is made. Whether an
object's properties are fast is measured (`%HasFastProperties`, under `--allow-natives-syntax`),
not assumed from how it is used.

**R111. An escape fast path was ranked first for a cost real programs barely pay.**

Task 37(b) -- a capture whose continuation is proved not kept, taken by a jump or a throw rather
than by unwinding the compiled frames -- was next in the plan, its scope recommended as *local*: the
receiver's parameter only ever the operator of a call, never captured by a closure, which the plan
said "covers the library escape pattern". Both beliefs were false.

The library pattern escapes from a callback. Of the 77 `(call/cc (lambda (k) ...))` in the corpus
(`benchmarks/corpus/manifest.json`), 56 call `k` from a nested lambda -- given to `for-each`, a
search, a fold -- 12 use `k` as a value, and 9 call it directly or from a loop of the receiver's own,
which is all the local scope covers. In the canonical programs the local shape is `puzzle`'s and
`quicksort`'s; `maze`'s is a callback.

And captures are rare where it would matter. Counted under the tier over `run_tier.js --set all`,
129 programs: besides `ctak` (63,615 captures) and `fibc` (21,898), which pass `k` on and so are
outside both scopes, the most is `rapid-mapping`'s 2,572 in a 547 ms run, then `puzzle`'s 2,016 and
`rapid-rbtree`'s 373, each unwinding about two compiled frames. Written without the capture,
`puzzle` runs in 0.42 s against 0.465 -- 10%, the most any scope could give it -- and `quicksort`
captures once per iteration, in its result check. The microbenchmark the ranking rested on,
`run_escapes.js`, is right that an escape costs several times what a jump would, 0.75 to 5.4 us
against about the search's own; programs just do not escape often.

*Consequence:* 37 and 38, which waits on it, move down beside 54, code generation without the
evidence to rank it higher. If they come back, the scope that matters is the callback's, which
needs to know what a callee does with its procedure argument, and the cost to beat is a few
milliseconds a program.

**R112. The plain call would not have reshaped the compiler's results.**

Task 75 expected that once `index.js` called the compiler's exports through the public interop,
"most of its reshaping of results goes with them": the plain call converts a result for
JavaScript. It converts a string, an exact integer and a vector, at any depth of vectors, and
leaves a pair and a record as they are -- and the compiler answers with records and lists of
records. So `index.js` still reads each record into the object its callers use, and calls the
exports with `callSchemeProcedure`, which converts nothing, as JavaScript holding Scheme values
should; only `js-name`, answering a string, is called plainly, by a test.

**R113. Most of `string.js` was the representation, not logic above it.**

Task 61 was to move `string.js` into Scheme, keeping as JavaScript only "the representation":
`string-length`, `string-ref`, `string-set!`, `make-string`, the boundary conversions and the case
tables. Measured under the tier, compiled, with 20- and 23-character strings: `string-append` written
over those in Scheme took 3,970 ns against the primitive's 60, `substring` 1,300 against 60, and
`string=?` 2,825 against 70. A string keeps its JavaScript text until it is changed, and the
operations on a whole string -- joining, slicing, comparing -- are JavaScript's own and cheap on
it; done a character at a time they give that up, and no code generation can win it back. Written
in Scheme around cores that keep those whole-string operations, `string-append` took 52 ns for two
strings and 112 for the n-ary form, and `substring` 142: what would move is the argument checking.

*Consequence:* decided with the user, the primitives stay JavaScript, and the rule says so; what
is above them, and anything that would call Scheme back from JavaScript, is Scheme.

**R114. Import filters hid no procedure either; and two of the three failures had gone.**

Task 55 said `only`, `except`, `prefix` and `rename` "apply to procedures and variables and to nothing
else", so that `(prefix (scheme base) b:)` gave no `b:let` and `(rapid match)`, which renames `...`,
could not load. Probed on 2026-10-04: `prefix` and `rename` work for macros -- the library system,
in Scheme since 64, binds a keyword it imports under the importer's name -- and `(rapid match)` and
`(rapid syntax)` load, `(rapid syntax)`'s tests passing. What fails is `only` and `except`, and for
procedures as much as macros: after `(import (only (scheme base) car))`, `cdr` and `assq` are bound,
as `when` is, in a program and in a library alike. Every library's environment and every program's
top level is inside the global environment, which holds every primitive, and an operator bound
nowhere in its scope is looked up among the macros defined for the whole process. So a filter can
only add a name under another; it can hide none.

What made real code fail was narrower, and was fixed: a top-level definition of a name lost to a
macro of the name, so a program or library defining its own `when`, `assert` or `match` -- having
left the macro out of its imports, or never imported it -- called the macro.

*Consequence:* 55 is done with that fix; imports defining what a program or library sees, which needs
their environments not to inherit the global one, is a task of its own (85).

**R115. The library system returning `#t` for SRFI 135's exports was the interpreter's fault, not the
compiler's.**

Task 86 recorded the library system run from its prebuilt table and run from its source disagreeing
on `(srfi 135)` -- compiled, `load-library` returned `#t`; interpreted, it raised "unbound variable:
textual-append" -- and took it for a bug in the compiled code. Both were one fault in the evaluator.
SRFI 135's body has a body-level `cond-expand` whose requirement is `(library (rnrs unicode))`;
analyzing it calls the library system, from JavaScript, on the interpreter that is in the middle of
loading the library; `library-available?` answers inside a `guard`, which captures a continuation
and escapes through it when the library is missing. A run that JavaScript starts has the Scheme
frames beneath its caller under its sentinel, so the continuation held the outer `load-library`'s
frames too, and invoking a continuation in any nested run unwound to the outermost run,
sentinels dropped: the JavaScript between -- the analyzer, the loader's `evaluate` -- was
abandoned, and the outer run carried the `guard`'s answer on in place of the body's result. Which
frames it went on with differed with the tier, hence two symptoms.

*Consequence:* a continuation captured in a run that is still going, invoked in it, now stays in it
(`invokeContinuationFrom` in `frames.js`). SRFI 135 loads, all 82 exports.

**R116. The R7RS-small audit said the libraries were complete; eleven names were missing from
them, and three keywords from the system.**

Task 56 closed on `scripts/audit_r7rs.js` reporting every identifier of every R7RS-small library
bound. It probed them all at one top level that imported every library -- and every top level sat
inside the global environment, which holds every primitive (R114) -- so a name a library failed to
export was found anyway, among the primitives. And it probed a keyword by quoting it, which
succeeds for any name. Once a library saw only what it imported (85), loading the libraries and
probing each in an environment of it alone found `(scheme char)` exporting none of its eight string
procedures (`string-ci=?` and the rest, `string-upcase`, `string-downcase`, `string-foldcase`), and
`(scheme base)` exporting neither `string-copy!`, `string-set!` and `string-fill!` nor `features`,
`file-error?` and `read-error?`: all bound as primitives, none reachable from a library or from an
environment of import sets. Probing a keyword by using it found `syntax-error` implemented nowhere,
and `include` and `include-ci` only as library declarations, not as the expression and definition
forms R7RS 4.1.7 makes them.

*Consequence:* the eleven are exported; the audit probes each library in `(environment 'L)` and each
keyword by a form using it; the three keywords are a task of their own (87).

**R117. The REPL debugger's `:eval` worked in a paused frame only for an expression of one step.**

`:eval` -- evaluate an expression in the selected frame of a paused program -- was tested, and passed:
`:eval debug-var` and `:eval (+ debug-var #e8)` gave 42 and 50. The test never paused the program;
it set the REPL backend's `paused` flag by hand, which `:eval` checked, while the runtime that the
evaluator's loop checks stayed running. In a real pause, `:eval` ran its expression with `runAsync`,
whose loop waits after every step while the runtime is paused -- for the pause the expression was
being evaluated within. An expression done in one step, a variable, answered; `(+ v 1)` never did,
nor any other.

*Consequence:* found by 67, whose tests pause the program, as the port moved the paused state into
the debugger's Scheme for both to read. `:eval` now runs its expression to its end, synchronously,
at no breakpoint, with the debugger set aside.

**R118. A breakpoint beneath compiled code did not need its callers interpreted.**

Task 40 was written to switch, besides the procedures a breakpoint is in, "the callers of an
interpreted procedure a breakpoint is in, since those make the nested runs that cannot pause" -- and
the switch made for the whole program (33) rested on the same belief: a run of the interpreter that
compiled code called sits beneath the compiled frames on the JavaScript stack, so it cannot wait, so
the compiled code above it must not be compiled. With higher-order callers that is every procedure
that calls one it cannot name, `map` first, which no call graph could list.

The run cannot wait, but it need not: the machinery that lets a continuation be captured beneath
compiled code already moves those frames to the heap, and a pause needs no continuation, only the
step taken again by the run that finishes the move, which can wait. Done so (`beginStepAgain`), the
callers stay compiled.

*Consequence:* 40 switches only the procedures a breakpoint is in, and every one while stepping or
paused; a program debugged with a breakpoint it does not reach ran ten times faster than with the
whole program switched.

**R119. The bignum class was not bound by BigInt arithmetic, nor by the tower's dispatch.**

R29 ranked the bignum class as the one place "BigInt arithmetic genuinely dominates", where code
generation could not help; once `pi` compiled every definition and still measured 1.00x, the
class's 53x behind Gambit's interpreter was put down to the numeric tower's dispatch (42), and the
tower's port to Scheme (65) was to be decided by profiling it. Profiled, `pi` spent 98% of its time,
and `chudnovsky` 98% of its, in one primitive: `exact-integer-sqrt`, whose Newton iteration started
from the integer itself and so took about half its bit length in steps -- thousands of divisions of
numbers thousands of bits long, for each root. Neither BigInt arithmetic as such nor dispatch was
measurable beside it. Started from the root of the leading bits and doubling its precision each step
(Mark Dickinson's algorithm, Python's `math.isqrt`), the root costs about two divisions: `pi` went
from 560 ms to 2.0 ms compiled, `chudnovsky` from 10 ms to 0.15 ms -- ahead of Racket CS (4.7 ms,
0.18 ms) and Gambit compiled to C -- and the class from 1.2x over the interpreter to 7x, since what
remains is the programs' own arithmetic, which compiled code does inline.

*Consequence:* a class that does not move when its code is compiled is profiled before it is
explained. What the bignum programs spend now is BigInt division and multiplication themselves; the
tower's dispatch is at most about 15% of `chudnovsky` and less of `pi`, so 65 is not a bignum
optimization, and is decided on other grounds.

**R120. A branch of a hot loop that never runs was not free.**

The loops 43 runs on raw doubles were written as if code that never runs costs nothing: at the head
of each iteration a test that the operators are still intact, whose branch boxes the variables and
leaves, and in the body the loop's ways out, each returning a value boxed where it is returned.
Neither runs while the loop does. Yet `sumfp`'s loop took 6.5 ns an iteration -- slower than the
same loop on boxed values before the change -- where the same loop with no call in any branch took
0.93. V8 compiles such a loop on the stack, as it runs (on-stack replacement), and once it has
inlined the boxing -- as it has in any program that made boxes before -- a box made, or any call
made, with the loop's variables in a branch inside the loop kept those variables from being held as
raw doubles; so did testing the guard as a Scheme value (`!== false`) rather than as JavaScript's
boolean, 2.2 ns against 0.93. The same function optimized from its start, not on the stack, ran at
1.3 ns.

*Consequence:* nothing inside a loop on raw doubles boxes or calls. A way out breaks out of the loop
and its return is made after it, a guard that fails breaks to a block whose end boxes the variables,
and the guard is a JavaScript test (`deferred-exits` and `emit-double-loop!` in `emit.scm`):
`sumfp` 0.94 ms, from 6.5, against 4.3 before 43. A code-generation change to a hot loop is measured
inside a program that has run other code first, as the canonical runner does: the same loop alone,
in a fresh process, was fast either way.

**R121. Taking a box inline in every generic operation did not help the program made of boxes.**

`fft`'s data are a vector of `0.0`, an inexact integer and so a box under 43's representation, and
every operation on them called the runtime's arithmetic out of line: 43% of its time, in `add`, `sub`
and `mul`. The obvious remedy was to take two boxes, or a box and a number, inline in every `+`,
`-` and `*`, after the test for two numbers. It made `fft` slower, 13.0 ms against 11.1 (9.3 before
43), and moved nothing else: the larger expansion, in every arithmetic operation of every program,
cost `four1` more than the calls it saved.

*Consequence:* the generic expansions keep one inline case, two numbers, and take a box inline only
against an inexact constant, where the result is known inexact and the expansion is short. What
`fft` and `fibfp` pay is boxes crossing calls and sitting in data, which an expansion cannot remove.

**R122. "994 of 994 applicable Chibi tests" did not mean Chibi's tests passed as Chibi wrote them.**

The revised copy of Chibi's R7RS tests was taken to be Chibi's tests, run on this implementation's
harness, with the few that could not apply skipped and counted out. Its number section said otherwise
in its header -- "a subset", since "full numeric tower tests require complex/rational support" -- and
held 99 of Chibi's 211 tests. Run as Chibi wrote them, compared as Chibi's harness compares an
inexact value, within an epsilon, 207 of the 211 passed already; the four that failed were real:
`(real? -2.5+0.0i)` was #t, and `numerator` and `denominator` of an inexact number raised an error.
The copy left out, too, exact integers past 2^53, which the conformance runner's reporter, converting
every value for JavaScript, could not have reported. Across the suite 156 of Chibi's 1,198 tests are
not in the copy, some reworded and some left out; the character and string sections, run as written,
fail 7.

*Consequence:* the number section is Chibi's again, compared as Chibi compares (89); the count is
1,108 of 1,108. The other sections are 90.

**R123. The skips our copy of Chibi's tests put down to JavaScript were not JavaScript's.**

Two kinds of test were skipped as JavaScript's limitations. A test of the geometric mean of four
numbers, "JS limitation: floating-point precision", expected a value Chibi writes to four digits,
which Chibi's harness compares within an epsilon and ours compared exactly: run with Chibi's
comparison it passes. And the eleven `test-precision` tests of how a double is written, "JS
limitation: number->string format differs": eight passed as they stood, JavaScript's shortest
round-trip digits being among those Chibi accepts, and three failed because our printer wrote the
smallest subnormal as `5e-324`, with no decimal point, where R7RS 6.2.7 asks for one wherever one
can be, and Chibi accepts `5.0e-324`. That was the printer's, and is fixed (90).

*Consequence:* a test is skipped for a reason that has been checked, and "JavaScript" is a reason
only with the JavaScript behaviour named. Our copy of Chibi's tests now skips two, in a browser,
which has no environment variables or file system.

**R124. `run_tier.js` did not set an interpreter up as a page does.**

`benchmarks/run_tier.js` says it runs each program "on an interpreter set up as a page sets one up:
every shipped library installed from its prebuilt table". It installs the tables through the library
system's load hook, which runs after a library has loaded -- read, expanded and run from its source --
and replaces its procedures with the compiled ones. A page, the CLI and `web/main.js` give the library
system a restorer as well (`libraryRestorer` in `src/compiler/prebuilt.js`), which binds a shipped
library's procedures from its table and reads none of its source. Importing `(scheme base)` and
`(scheme write)` into a fresh interpreter takes 22.5 ms through the hook and 1.8 ms through the
restorer. Found when adding the printer's 14 KB of Scheme to `(scheme core)` made every corpus program
about 7 ms slower under `run_tier.js` and the CLI start 3 ms slower: through the hook the printer's
source was read on every run, and with the restorer the corpus set took the same time with the
printer as without it. Every `run_tier.js` figure so far includes that reading: the corpus set takes
3.64 s with the hook and 2.83 s with the restorer, a run's share spent compiling is 24% against 30%,
and 20 of 23 corpus programs, not 22, are faster without the tier.

*Consequence:* a harness that claims to run code as a page runs it is checked against the page's own
set-up, not only against the same tables. The tier's policy was decided on these figures, with a
run's other costs overstated and its compiling not.

**R125. The self-host benchmark's last row timed the printer, not the lowering.**

`run_self_host.js` times `lower-lambda` over 1,022 lambdas in three configurations, and gave compiled
with the standard library compiled as 26-27x the interpreted lowering. Each timed call also rendered
the lowering's answer with `writeString`, to compare the configurations -- 1.7 MB of text a pass --
and that rendering was about 50 ms of the row's 68: the lowering alone takes 19.5 ms, 90x the
interpreted one. Found when the printer became Scheme, which renders the same text in nearly twice
as long there, and the row went from 68 ms to 111 with the lowering unchanged.

*Consequence:* only the lowering is timed; the rendering stays in the agreement check. A row that
moves when code it does not name changes is timing that code.

**R126. The tests that ran "as a page does" did not load libraries as a page does either.**

The tiered Scheme test runner and the conformance suites' compiled configuration each said it set
libraries up as the browser bundle does, `src/packaging/scheme_entry.js`, and each, like
`run_tier.js` (R124), gave the library system only the load hook: every shipped library was read,
expanded and run from its source, and its table installed over it, so that a value a library made as
it loaded held the closure until the table's procedures were substituted for it. A page restores the
library from its table -- its procedures bound from their code, its other forms run as the core forms
they expanded into -- and no test ran that path but `prebuilt_library_tests.js`. Run so, every
tiered test and all 1,445 conformance tests pass, with `(scheme core)`'s 130 procedures restored.

*Consequence:* the tiered tests, the conformance suites and `run_tier.js` load libraries through one
helper, `tests/harness/page_libraries.js`, made as a page makes its loader, and each fails a run in
which a shipped library was read from its source.

**R127. The self-host benchmark's corpus was not every procedure its files define.**

`run_self_host.js` lowered "every lambda from real source": each top-level procedure definition in
the canonical benchmarks, the core of the standard library and `ir.scm`, 1,022 of them. It read the
files with dot notation on, as a program is read, and `slatex.scm` names its procedures with dots, so
`slatex.foo` was read as a JavaScript property reference and the definitions failed to analyze and
were dropped: 2 of its 94 were measured. Read as R7RS, as a library's file is, the corpus is 1,116
lambdas (`gcbench.scm` and `matrix.scm` gain one each the same way).

*Consequence:* a corpus is read as the language it is written in; the Scheme program that replaced
the harness reads it so. Its figures before and after are of different corpora.

**R128. The compiler's harnesses were not a small step from Scheme programs.**

The plan put the build steps and the harnesses that drive the compiler -- `run_self_host.js`,
`decline_reasons.js`, `run_macro.js` -- together as one task whose JavaScript was small. The build
steps and the self-host benchmark became Scheme programs over a handful of doors into what only the
host has: a library registry of the program's own, loading a library with each form noted, expanding
a form, installing generated code. The other two reach further into the evaluator: `decline_reasons.js`
offers the compiler syntax-tree nodes from environments the standard library is installed into, and
reads its corpus through `benchmarks/lib/corpus_libraries.js`, which `run_tier.js` shares;
`run_macro.js` counts through the debugger's instrumentation. Each would add doors to `src/`, which
the *Scheme first* rule counts, to remove JavaScript outside it, which it does not.

*Consequence:* decided with the user, those two stay JavaScript, as analysis tools run by hand, and
`src/compiler/index.js` keeps the entry points they and other tests call.

**R129. A page did not start in about 60 ms.**

The roadmap said the libraries' being compiled at build time let a page start "in about 60 ms
without running the compiler", a figure with no measurement recorded beside it. Measured
(`benchmarks/run_startup.js`, headless Chrome, a page as pages are written, the bundle served
locally): the page's first `text/scheme` script runs 196 ms after its navigation starts, and the
compiler, which the bundle fetches once it has started, arrives at 281 ms. In a fresh Node process
the same start is 119 ms importing the runtime's modules, most of it parsing the prebuilt tables, 56
ms making an interpreter, which starts the library system, and 17 ms restoring `(scheme base)` and
`(scheme write)`; the CLI evaluates `1` in 231 ms with the tier off and 301 with it, the difference
starting the compiler.

*Consequence:* the roadmap gives the measured figure and the benchmark that measures it. Start-up
is an axis of its own, measured where a change could move it.

**R130. The canonical suite is nearly as concentrated on the compiler's inline expansions as the
programs it replaced.**

The canonical suite was adopted as the correction for the Stage 0 programs' overfitting (R20,
`benchmarks/r7rs/README.md`). It is broader: run once, interpreted, its 44 programs call 97 distinct
procedures where the eight called 16. But by R20's other measure it is not far from them: averaged
over its programs, 88.7% of their calls land on a primitive the compiler expands inline, against
91.1% for the eight and 55.6% for the repository's test files (`benchmarks/run_coverage.js`); pooled,
97.4%, 96.1% and 75.0%. Only its string class, 56.8%, looks like the test files. The classic kernels
are arithmetic, `car`, `cdr` and `eq?` as Stage 0's were, and the inline set has grown since R20's
fifteen.

*Consequence:* a gain measured on the canonical suite is still an upper bound on what code that is not
a kernel sees. The coverage report goes beside it, and the transfer checks -- `run_tier.js`'s test-file
and corpus sets, `run_macro.js` -- keep their weight in decisions.

*Annotated 2026-10-07:* the comparison with the test files is superseded by R135. Their 55.6% is the
share of test code, and the canonical suite's applications spread across the same range as its kernels.

**R131. A continuation captured and re-entered inside a compiled procedure that JavaScript called
did not stay in the call.**

`js_caller_tests.scm` said JavaScript calling a Scheme procedure saw the same whichever tier ran
it, and checked values, conversions, tail calls and deep recursion. It did not check a procedure
that captures a continuation and invokes it again before returning. Interpreted, that works: the
invocation is made in the run JavaScript started, which recognises the continuation as its own
(`withinRun` in `invokeContinuationFrom`). Compiled, the invocation comes from compiled code, which
calls a continuation through a run of its own; that run, not owning it, threw `ContinuationUnwind`
outward, and the run JavaScript had started, being nested in the test's own run, threw it on too, to
the JavaScript, as an exception. Found writing task 92's tests, on the code before 92.

*Consequence:* a run nested in another takes a continuation jump whose target holds its own
sentinel, invoking the continuation again from its own frames, and passes on only the others. The
tests now cover a procedure that leaves JavaScript's call by raising, by escaping through a
continuation captured outside, by re-entering one captured inside, and by a tail call to a procedure
still interpreted.

**R132. The resumable forms that can never run are not where the generated code's size is.**

Task 41 hoped to shrink the generated code by leaving out the resumable form of a procedure that can
never be suspended -- one none of whose callees can capture or recurse deep enough to move frames to
the heap. Measured on the tables (each function's twin, `function ($pc, $f)`): the twins are 47% of
the shipped libraries' generated code, 3,206 of 6,782 KB, and 49% of the compiler's, 1,876 of 3,830
KB; but a twin with no point to resume from -- no `reify` in it, so nothing can ever resume it -- is
224 of 974 functions and 130 KB, 1.9% of the libraries' code, and 1.3% of the compiler's. Nearly every
procedure calls something that can recurse or capture. Keeping each twin as text, to be made a
function when first needed, takes the libraries' module from 62.6 ms to 53.6 to import, and nothing
off the download: gzipped, the bundle is 0.94 MB either way, a little more with the twins as strings.

*Consequence:* the only large lever left is not shipping the twins at all -- making one, on a
procedure's first suspension, with the compiler a page fetches after it starts -- and that is a
decision about what a page loads, the user's.

**R133. `threads` did not measure context switches.**

The Stage 0 suite described `threads` as continuations stored and resumed out of order, and its
figures were read as what a context switch costs: compiling captures was "1.35x on `threads`".
Its scheduler keeps the ready queue as a list and enqueues with `append`, copying the queue at
every yield, and the queue is as long as there are threads, 400 at its `quick` size. Compiled,
the same 4,000 yields take 40 ms over 400 threads, 6.5 ms over 40 and 4 ms over 4: about 90% of
the time is `append`, a JavaScript primitive that costs the same in both tiers -- which is why
compiling the program gains it only 1.2x. Found on adding Thivierge and Feeley's `threads10`, whose
queue is a ring of vectors changed in place: 10,000 switches take 9.9 ms compiled against 109
interpreted, 11x.

*Consequence:* `threads10` is the measure of a context switch; `threads` stays in the suite for its
history, read as a list-copying program with a scheduler around it.

**R134. Nothing in a core form but a quoted datum looked like a core form.**

`assigned-names` in `ir.scm`, added with 43's constant bindings, searched a lambda for assignments by
walking every list in it whose head was a symbol as if it were a core form, skipping only `lit`, on
the belief its comment stated: that a quoted datum was the only data in a core form. But a lambda
keeps its parameters as written beside their renamed names, and a letrec its names, for a debugger:
`(lambda (set) set)` holds the list `(set)`, which the walk took for an assignment and failed on.
Under the tier, every procedure whose one parameter was named `set` stopped the program that
defined it the second time it was called, from 43 on. No test, test file, corpus program or canonical
program had one; the canonical `compiler` program, vendored for 44, has `(define (set->list set)
set)`.

Its failure also showed the tier passing a compiler error to the program: the error came out of
`compile-closure` through the tier and ended the run, where a procedure the compiler cannot handle
is otherwise left interpreted.

*Consequence:* the walk follows each core form's shape and searches only the parts that are forms
(expander.sld lists them), and a form the lowering does not lower is not searched, since its
procedure is declined. Whether a compiler error should leave the procedure interpreted instead of
ending the program is 93.

**R135. A high share of calls on the inline expansions did not mark a kernel.**

R20 and R130 read the share of a suite's calls landing on a primitive the compiler expands inline
against the repository's test files, taken as real code, and took a share far above theirs for a
suite fitted to the compiler: Stage 0's 98% against 34%, the canonical suite's 88.7% a program against
55.6%. `run_coverage.js` said so in its header. Vendoring `compiler` -- Gambit's compiler, 11,199 lines
and 1,346 definitions, an application by any measure -- tested that as nothing had: 92.0% of its calls
into the language are inline expansions. Program by program across the canonical suite, the share does
not follow size. Of the twelve programs over 600 lines, `slatex` has 58.1%, `maze` 76.8%, `parsing`
83.1%, `compiler` 92.0%, `dynamic` 97.0% and `scheme` 98.9%; the kernels under 50 lines range from
27.4% (`string`) to 100%. Programs spend their calls into the language on `car`, `cdr`, `eq?` and
`null?`, small or large. The test files' lower share fits what they are: code that calls the
library's procedures in order to test them.

Breadth tells kernels from applications better, if not cleanly. Counting the procedures each program
calls beyond the 33 the harness calls in every one, the programs under 250 lines call 1 to 11,
`compiler` 41, `parsing` 25, `slatex` 21, `matrix` and `maze` 20 -- but `scheme`, at 1,056 lines, 9.

*Consequence:* the share is read as how much of a workload's use of the language the inline
expansions decide, not as its fitness to them, and the test files' share as that of test code. R130's
conclusion, that a gain on the canonical suite is an upper bound on what other code sees, no longer has
the share to rest on; whether a gain transfers is what the transfer checks measure -- `run_tier.js`'s
sets and `run_macro.js` -- and they keep their weight. R20's transfer failure stands as measured: 12x on
the Stage 0 programs was 1.39x on the test files. `run_coverage.js` now lists each canonical program's
size, its breadth beyond the harness and its share, so that a suite fitted to a few operations shows as
narrow.

*Annotated 2026-10-07:* the figures above were counted under the benchmark harness of before 94, which
counted the standard library's calls to its own procedures as the program's (R136). Counted again with
the libraries imported, the conclusion stands and is sharper: of the programs over 600 lines, `slatex`
39.1%, `compiler` 76.1%, `scheme` 92.4% and `graphs` 99.8%; under 50 lines, 24.2% to 100%. Breadth
separates less cleanly than said: the programs under 250 lines call 0 to 15 procedures beyond the 17
the harness calls, `compiler` 44, but `graphs`, at 611 lines, 8.

**R136. The benchmark harness did not run a program as a user's program runs.**

The canonical suite's README said this implementation's runs differed from a user's in two respects,
the `import` form removed and `read` drawing from a string port. A third was the harness itself:
`benchmarks/lib/harness.js` read the standard library's files straight into the program's environment
rather than importing the libraries. Their macros were then defined for the whole process, with no
library behind them, and the expander resolves the free names in such a macro's expansion where it is
used, as plain globals: `parameterize` became a call of whatever the program's `param-dynamic-bind`
was, so a program defining its own took `parameterize` over, as it cannot under the CLI, the REPL or
`eval`. The compiled tier compiled that copy of the library as each run started, not the tables the
bundle ships. Every canonical timing, the correctness pass and the Stage 0 figures ran this way. Found
answering why task 93's tests could not use `parameterize`: the compiler's Scheme test runner expanded
each form in the compiler's environment after the compiler had started, when its library registry,
private to it, was no longer current, so the expander knew none of the compiler library's keywords and
fell back on the same process-wide macros.

It also skewed the coverage report: a library's procedures, being the program's globals, had their
calls to each other counted as the program's, where the test files, run with the libraries imported,
did not. So R130 compared the canonical suite counted one way with the test files counted another.

*Consequence:* the harness imports the standard libraries at the top level, as the REPL does, each run
in a registry of its own (`withBenchmarkInterpreter`): interpreted from source for the interpreted
tier, restored from the shipped tables for the compiled. The compiler's tests run inside a registry of
their own while its compiler is current (`withCompilerLibrary`). Measured against the code before, the
interpreted tier is unchanged (each class within 2%; `parsing` 23% faster), the Stage 0 programs and
their step counts unchanged, and the compiled list class 10% slower, which is R137.

**R137. A shipped library's procedures share their type feedback with the compiler's copies.**

Run under the new harness, compiled `destruc` took 4.3 ms an iteration where it had taken 3.5, `peval`
8.0 where 7.1, `scheme` 171 microseconds where 156, alternating between the trees. Profiled, the time
had moved into `length` and `zero?`, whose code was the same; but under the new harness they come from
the shipped table, as they do under the CLI and on a page. Each restoring of a table makes its
procedures' closures from the same function literal in `compiled_libraries.js`, so V8 keeps one set of
type feedback for every instance -- and the compiler, restored from the same table into a registry of
its own, calls `length` and `zero?` on its own data throughout. Restored from a second instance of
the table module instead, which the compiler does not use, `destruc` took 1.08 s for 300 iterations, as
before (1.084), against 1.30-1.33 s sharing it. The old harness compiled its library afresh each run,
which hid this. Under the CLI one module serves both; on a page the compiler's bundle imports the
tables from `dist/scheme.js`, so the sharing is there too, by the build's structure, unmeasured.

*Consequence:* a compiled program's calls into the library are slower, by up to a quarter on list
programs, for sharing code with the compiler. Task 95.

*Annotated 2026-10-07:* the compiler was not the sharer that mattered; the library system's own Scheme
is (R138).

**R138. The compiler was not what slowed a program's library code, and giving the program code of its
own costs more than it gains.**

R137 put the slowdown on the compiler's copies of the libraries. Giving them code of their own, each
library's procedures made anew from the tables' text with one `new Function`, changed nothing: compiled
`destruc` took 4.4-4.5 ms an iteration either way. The library system's seed restores `(scheme core)`
and the other libraries its expander, reader and library system are written with from the same tables,
and they call `length` and `zero?` on every form read and expanded; R137's experiment had separated the
program's copies from the seed's as well as from the compiler's. Giving the program's libraries code of
their own instead, as a page or the CLI restores them, brought `destruc` to 3.6 ms, `peval` to 7.2-7.4
and `scheme` to 156 microseconds, as before 94. But over the whole compiled suite the list class gained
2% and no other class moved, while a page ran its first script 23 ms later (237 against 212-215 ms) and
the CLI evaluated `1` without the tier 28 ms later: the copies are parsed -- about 12 ms for `(scheme
core)` -- and then compiled cold, where the shared code had been compiled already for the seed.

*Consequence:* not shipped, decided with the user: a start-up cost on every page for a few list
programs. A program's library procedures share their type feedback with the system's own Scheme, a
known cost of up to a quarter on programs that lean on `length` and `zero?`, and about 2% on the list
class. Were it to matter, the remedy to try is one whose cost follows use -- code of its own for only
the procedures a program calls, made when first called -- not remaking every library a program imports.

**R139. `ctak` and `fibc` were not slow compiled for capturing at every call.**

The plan and the design said `ctak` and `fibc` ran slower compiled than interpreted -- `ctak` 0.73x,
`fibc` 1.39x of the interpreter's speed -- because they capture a continuation at every call and
resume each saved frame once, which the capture policy cannot tell from an escape, and kept them as
the case for an escape fast path proved by a cross-procedure analysis (37(b)). Profiled while scoping
77, half of compiled `ctak`'s time was the constructor of `ContinuationUnwind`, thrown at every
invocation of a continuation across compiled code: it extended `Error`, so each one took a JavaScript
stack trace, through a deep stack. Made a plain object, as `CaptureUnwind` already was, compiled
`ctak` went from 152 to 68 ms an iteration and `fibc` from 104 to 36, alternating three rounds each;
interpreted they are unchanged, 120 and 155 ms, so compiled they now run 1.8 and 4.3 times faster.

*Consequence:* the continuation class is no longer the worst by these two programs, and the escape
fast path's case rests on escapes in real code, not on them. A thrown control signal is never an
`Error`.

**R140. The first check's driver did not carry over whole.**

Task 77's first check ran a prototype driver in place of the interpreter beneath compiled code and
measured `ctak` 2.4x, `fibc` 2.6x, escapes 2.85x and a million-deep recursion 1.7-1.9x faster. Built
into the system, with the interpreter's continuations, winds, nested runs and debugger to keep, three
things changed. Its first cut made each continuation with a getter for its frame stack and four
closures, and `ctak`, which captures 63,609 times an iteration, ran slower than before; made with two
closures and plain properties, it ran 1.65 times faster, not 2.4. Moves to the heap, finished in the
driver, made `earley` 23% slower, 15.8 to 19.5 ms, the whole difference garbage collection --
scavenges, the same 111 of them, took 383 ms against 163 -- because everything the moved frames go
on to do, the rest of the program, ran inside the driver; neither the closures it made at each step
nor what its continuations held was the cause, and the counts of frames saved and moved were the same
both ways. So moves stay with the interpreter, as `MovedFrames` already did for the same cost, and
the deep-recursion gain is not had. And `puzzle`, whose capture keeps its frames in the driver while
its whole search runs, is 7% slower, by the same effect at a smaller scale.

*Consequence:* the driver finishes captures made by compiled code only. A prototype measured in
isolation is an upper bound; what runs beneath a long-lived JavaScript frame is collected more
slowly, and a driver that keeps running costs that.


**R141. A page did not run compiled code as fast as Node does.**

Every figure for compiled code was taken in Node, from the source modules, the page programs
included (`run_tier.js` runs them as a page loads its libraries, but in Node), on the belief that a
page runs the same generated code at the same speed. It did not. Generated code reads the runtime as
properties of the `R` it is given -- `R.Cons`, `R.callBinding` -- and that was the namespace of
`src/compiler/runtime.js`, which V8 reads as fast as any property. Bundled by rollup, as
`dist/scheme.js` is, a namespace used as a value becomes `Object.freeze({__proto__: null, ...})`,
and V8 keeps an object written with a null prototype in dictionary mode, so every read was a hash
lookup. Found when a program compiled ahead of time and bundled ran `earley` 16% slower than the
same table run unbundled, with the same garbage collection. Through the page bundle in Node, before
and after giving generated code a copy made by spreading (`runtime_object.js`), per run: `nboyer`
1.56 to 0.81 s, `browse` 1.69 to 0.96, `deriv` 0.29 to 0.21, `earley` 1.13 to 0.92, `ctak` 0.98
to 0.90, `maze` 0.60 to 0.56, `string` 0.56 to 0.53; `tak`, `fib`, `puzzle` and `fft`, whose hot code
reads little of `R`, level.

*Consequence:* generated code is given a copy of the runtime made by spreading, bundled or not, and
`runtime_separation_tests.js` checks with V8's own test that the bundled copy keeps fast properties.
A figure taken from the source modules says what Node runs; what a page runs is measured through the
bundle, which no harness did (task 102).

**R142. A copy of the repository and the repository ran the same code differently.**

A before-and-after measurement had been made by running "before" from a copy of the repository in a
scratch directory and "after" from the repository itself, as task 101's and the first of task 105's
were, on the belief that the code alone decides a figure. It does not. Measuring 105, `fibc` --
which divides nowhere, and which none of the eight procedures 105 changed is reached by -- came out
about a fifth slower after, 18.8 to 22.0 ms against 15.7 to 16.4, consistently over six interleaved
runs. Then the repository's `src/` copied into the scratch directory, identical file for file, ran
it in 15.4 to 16.0 ms, while the repository ran it in 18.9 to 19.8; copies at a short path and at a
path eighty characters long ran it alike, so the path's length is not the cause, and nothing in the
code or Node's settings names the directory. The cause was not found. Measured again from two
copies of equal standing, `fibc` was level, 15.6 to 15.3 ms, and 101's figures, measured again so,
held: `nboyer` 1.62 to 0.84 s through the page bundle, `browse` 1.75 to 0.99.

*Consequence:* before and after are two copies side by side, alike but for the change, never a copy
against the repository (*Code-generation decisions are measured twice*, in compiler_plan.md).

**R143. A collection forced in the job did not free everything nothing reached.**

`tests/functional/library_release_tests.js` checks that a library registry's libraries go in the job
that dropped them, by forcing a collection straight after loading them and watching for their
finalization. It rested on the belief that a forced full collection frees whatever nothing reaches.
Under Node 24 (V8 13.6) it did not: once the suite had run far enough before it, and once one more
library was among the prebuilt tables -- `(scheme-js winds)`, or a trivial one added to the
committed code to check -- the two libraries outlived the collection, and every forced collection
after it in the job, two or three full ones or a young-generation one first, and were freed by any
collection in a later job. Nothing reached them: a heap snapshot taken at that point, with them held
by a marked object of the test's own, found no path to them but through it, and a snapshot's own
collection freed them. No `WeakRef` was the cause: none is made, and a snapshot does not free what
one keeps. Overwriting the stack with a JavaScript recursion 8,000 deep did not free them; a native
one, `JSON.stringify` of arrays nested 2,000 deep, did, but so did allocating some megabytes before
the forced collection, with no deep call at all. What V8 held them by was not found.

*Consequence:* the test allocates before collecting, which still fails it for a library held by a
`WeakRef` or held strongly, both checked. A test that observes collection in one job allocates
before it collects.

**R144. Compiling every definition as it is made does not cost a millisecond each.**

The tier compiles a procedure on its second call, unless it loops or makes procedures, because
"generating a procedure's code costs about a millisecond, so compiling every definition as it is
made would cost a page with five hundred of them half a second before anything ran"
(`src/compiler/tier.scm`). Measured with every procedure a program binds compiled as it is bound
(`benchmarks/run_tier.js --policies 2,bound`, best of three): the canonical suite's 45 programs
compiled 359 procedures more, and ran 20.6 ms longer in all, 4221.3 against 4200.7; the repository's
79 test files 227 more, 41.0 ms longer, 1677.0 against 1636.0, the most for one file 3.4 ms; the
corpus's 23 programs none more, their libraries' procedures waiting for calls however a definition is
compiled, 13.0 ms longer; the three page-shaped programs none more, all 51 of their procedures being
compiled either way. The procedures the rule leaves alone cost 0.08 to 0.19 ms each: five hundred,
40 to 95 ms. What a page pays for compiling as it defines is another thing: the compiler arrives
91 ms after the page's first script has run (`benchmarks/run_startup.js`, median of seven, 294.5
against 203.2 ms), and a page compiling its first definitions would wait for it.

*Consequence:* the rule stands, for what compiling everything would buy a program run normally is
nothing, but the reason is the order of magnitude smaller: the cost of compiling at definition is
the page's wait for the compiler, not the compiling.

**R145. A procedure called once is compiled if it binds with `let`.**

The tier compiles a procedure when it is bound only if its body loops or makes procedures, and any
other on its second call, "so a procedure called once is never compiled" (`src/compiler/tier.scm`).
But the expander makes a `let` an application of a `lambda`, `((lambda (y) ...) init)`, which the
lowering then compiles as a binding, allocating nothing; and the test of a body that makes procedures
(`makes-procedures-or-loops?` in `src/compiler/driver.scm`) looks for a `lambda` in it. So every
procedure that binds with `let`, `let*` or a body's definitions is compiled when it is bound, whether
it is called once or never: `(define (f x) (let ((y (* x 2))) (+ y 1)))` is, and `(define (f x) (+
(* x 2) 1))` is not. Found writing the DevTools test of a procedure never called, whose `let` had it
compiled with or without the switch under test.

*Consequence:* the measurements of the tier's policy (`benchmarks/run_tier.js`, R144) were of this
rule, not the one written down. Whether a `let`'s `lambda` should count is a question of the policy,
to measure before changing; the tests of the tier that rely on a procedure staying interpreted bind
with no `let`.

**R146. DevTools' Scope pane does not read a source map's scopes, experiment or not.**

Believed when stage (f) of task 84 was planned (`docs/compiler_plan.md`, 2026-10-09): that the DevTools of
Chrome 146 reads a source map's `scopes`, for a paused frame's variables by their source names and the
temporaries hidden, with its `use-source-map-scopes` experiment on. It reads them, and decodes ours
without complaint in its codec's strict mode, but the Scope pane never asks for them: it takes a
frame's scopes from a language plugin, for WebAssembly, or else the engine's, renaming identifiers by
the mappings' names (`NamesResolver.resolveScopeChain`); `SourceMap.resolveScopeChain`, which would
evaluate the bindings the map gives on the paused frame, is called by none of the 208 modules the
front end loads. What it does with scopes is name a frame by the scope at its function's start --
the function's location, not the pause's -- translate a stack trace, and hide an outlined frame.
Found when the DevTools test of the scopes saw the JavaScript's locals, and its frame names off by a
function: a range begun the line after a function's head left the head outside it.

*Consequence:* the scopes are made, and checked against DevTools' own resolver (`SourceMapScopesInfo`,
what the pane would show), for when the pane asks for them; meanwhile DevTools shows the readable
generated names. A function's range begins at its head's `function`. Since only a debugger reads
them, and they cost a unit 30% more to generate and map, they are made only while the tier compiles
for DevTools.

**R147. A macro's expansion cannot be stepped into as a procedure inlined at its use.**

Believed in stages (c) and (f) of task 84: that a source map's scopes, marking an expansion's code as
a template inlined at its use, would let DevTools step into a user's macro's template while a step
over the use still went past it, so that placing the template's code in the macro's definition need
not make a step over walk it. DevTools 146 computes the ranges a step over skips, for source-mapped
JavaScript, from the mappings alone -- the ranges mapped to the same source position
(`getLocationRangesForSameSourceLocation`) -- and adds inlined callees' ranges only for a language
plugin's code. A step over the use would stop in the template's code, as it does without scopes.

*Consequence:* an expansion stays placed at its use (`with-use-span` in `src/core/scheme/expander.scm`)
and is no scope of its own; stepping into templates waits for DevTools to step by scopes, or for a
viewer of its own, as Racket's macro stepper is.

*R148 to R151 were found on the branch `evaluator-in-scheme-investigation`, building task 68, which was closed
2026-10-11; the files they name are that branch's.*

**R148. The ceiling of an evaluator in Scheme did not predict the evaluator's speed.**

Believed after task 109: that the evaluator in Scheme, written to the design of `benchmarks/run_evaluator.scm`
that measured 1.27 to 1.31 times the JavaScript evaluator's time, would run at about that. Its first
working version, at task 68(a), ran 2.0 to 2.5 times slower, then 7 to 8 times once the first cause was
mended, for two reasons the ceiling's smaller loop did not meet. Its loop over an application's operands,
inside the machine's loop, ended by going round the machine's loop again, and a tail call from a loop
placed inline to the loop around it went through the trampoline: the machine's loop became a procedure of
its own, and every step a trip back to it. And once that call was a jump, the machine's loop was placed
inside its procedure, which then held every move written out where it was used -- the ceiling's moves
were macros too, in a loop a third the size -- and was over the size V8 optimizes a function at, about
60 KB of bytecode: run by its middle tier, it was four times slower.

*Consequence:* a tail call from an inline loop to a loop around it is a jump (task 110); the evaluator's
loop writes each move once, and its rare ones are procedures of their own, which brought it under the limit
at 1.27 to 1.51 times the JavaScript evaluator's time on the ceiling's kernels. A loop meant to stay fast
has to stay under V8's limit as it grows, which is a reason to keep what task 68 adds to it in procedures
of their own.

**R149. The evaluator in Scheme did not keep compiled code's protocol across two boundaries.**

Believed at task 68(b) and (c): that the evaluator in Scheme kept compiled code's protocol -- a capture
beneath compiled code, compiled frames moved to the heap -- wherever the JavaScript evaluator kept it, since
the library tests and the tiered runner's files passed on it. Across two or more alternations of compiled
and interpreted code, a capture was taken as a plain one, which leaves the compiled frames on the
JavaScript stack out of the continuation, so that resuming it once they had returned skipped them; and
recursion alternating between compiled and interpreted code overflowed the JavaScript stack, its compiled
frames never moved to the heap. A run that passes unwinds on continued the segment of compiled frames of
the code that called it on the assumption that the state of moving them was still its caller's
(`openCompiledSegment` in `src/core/interpreter/unwind.js`), which nothing changes during a run of the
JavaScript evaluator; but each call into the evaluator in Scheme stops moves while the evaluator's own
compiled procedures run, so in a nested run the compiled code it called could move nothing, and the next
run it called was no boundary an unwind could cross. No file then run on the evaluator in Scheme went two
boundaries deep; the compiler's tests and the fuzzer, which do, ran on the JavaScript evaluator only.

*Consequence:* a run keeps the state it found on entry, which a segment it continues takes again
(`enteredFlush` in `src/core/interpreter/scheme_interpreter.js`); and a program's interpreter is now the
evaluator in Scheme's by default, so that every suite runs on it (68(e)).

**R150. The evaluator in Scheme's loop ran a long run on code a fifth slower than its own.**

Believed through task 68(a) to (e): that the loop, which V8 reported optimized by TurboFan, ran at its
optimized speed, so that the kernels' 1.2 to 1.3 times the JavaScript evaluator's time, and the canonical
suite's 1.41, measured the loop's code. A run calls the loop once, and V8 gives a function its fully
optimized code at a call; within a call it can only replace the running code by code compiled for entering
the function mid-loop (on-stack replacement), and the loop, entered once a run, ran every run that took
long -- each canonical program, each kernel, a program the CLI runs -- on that, about 20% slower: `count-to`
of 100,000 took 120 ms in a process's first configuration and 102 in its second, and 99 in its first after
2,000 short runs had called the loop. The JavaScript evaluator, whose steps are small functions called once
a step, never met it.

*Consequence:* the plain loop returns its registers every 64 closures it enters and is called again
(`machine` in `src/core/scheme/evaluator.scm`); the kernels went from 1.20 to 1.08 times the JavaScript
evaluator's time by that alone, and every earlier measurement of the evaluator in Scheme is of the slower
code.

**R151. The JavaScript evaluator does not compute a primitive's application in place.**

Believed at task 68(e), and written into its outcome and the plan's next item: that the JavaScript
evaluator yields less often than the evaluator in Scheme, and runs faster, partly because it computes a
primitive's application to variables and literals within the step that needs the value. It evaluates only
a literal or a variable in place, as the evaluator in Scheme does (`continueApplication` in `frames.js`).
What its step count leaves out is any step that gives a value, an application of a primitive among them,
where the evaluator in Scheme counted the turn the application began on.

*Consequence:* item (e1) became what the profile showed instead: an application's values read in the order
they are collected, a literal or a variable evaluated in place by the loop itself, assignments in the
loop, and the loop called again every 64 closures (R150).

**R152. A frame did not save only what is live where it resumes.**

Believed since the emitter became Scheme, and written in `compiler_design.md` and `liveness.scm`: that a
frame saves only what can still be read after it resumes. Since fields were read inline (54) and records
made inline (109), each such read held the value it read, and each such make the record it filled in, in a
temporary written and read inside one expression. Liveness sees a write only as an assignment statement,
so it took each for a local read with nothing written before it: live where the procedure starts and at
every call before it, and in a loop at every call in every arm. The evaluator written in Scheme (68) saved
56 values at its loop's first call, 48 of them such temporaries, every one dead there; in the prebuilt
tables they were 2,474 of the compiler's 20,448 saved slots and 1,284 of the libraries' 14,324. Task 111
guessed the loop's back edge, or a temporary's scope taken as the whole procedure; it was neither.

*Consequence:* such a temporary is text in the expression rather than a local (`scratch!` in
`src/compiler/emit.scm`), which liveness does not follow, and no frame saves it.

**R153. A closed world gains little on the call path; its gain is the primitive guards.**

Believed when the closed world was planned (2026-10-14): that a call of a procedure known in a closed
world would gain by leaving out what a global callee needs in an open one -- the read of its cell, the
test that it is a procedure, the test for its raw entry and the test of its argument count -- and a
procedure that can reach no capture by leaving out its stack room and the check after each call for a
suspension. R66 had found the call path no target in an open world, where 54(d)'s direct entry had to
be reached through a wrapper; a closed world could give the callee an unchecked entry instead, and the
plan put known calls first. Measured by emitting each unsoundly, one switch at a time, in fifteen
canonical programs built ahead of time (`benchmarks/results/ceiling-2026-10-15/`): a known callee called
directly 1.00x, with its argument count untested too 1.03x (`fib` and `tak`, nothing but calls, 1.11x
and 1.09x); no stack room 1.02x; no check for a suspension 1.02x. What gained was the test that an
inlined primitive's global is still the primitive, `W.intact || G() === P` since R61: 1.16x alone,
1.78x on `array1` and 1.60x on `nqueens`. All five together gained 1.31x; with the type and range tests
of inlined arithmetic gone as well, 1.10x alone and 3.18x on `sum`, 1.45x, which brings the small-integer
kernels to 0.84-1.1x plain JavaScript's time. After every switch Chez is still 2x faster on `fib`,
3.3x on `earley`, 4.2x on `nboyer` and 9x on `deriv`.

*Consequence:* the closed world's first use is to drop the primitive guards, which task 114's rule makes
sound for what a closed unit imports, and its second is types and ranges. Known calls and procedures
without the protocol of capture are worth their smaller code, not speed. Nothing a closed world removes
reaches the `list` class's distance from the native compilers.

**R154. V8 refusing to inline our procedures is not what makes our calls slow.**

Believed when inlining was planned (2026-10-14), as what native compilers owe much of their lead on
calls to: that small procedures inlined would recover much of it. TurboFan refuses to inline nearly
every procedure a compiled program spends its time in, as over its 460-byte bytecode limit
(`--trace-turbo-inlining`; in `nboyer`, `rewrite`, `rewrite-args`, `one-way-unify1`, `apply-subst`),
which looked like the cause. With the limit raised to 4,000 bytes it inlines them, `rewrite` into
`rewrite-args` and `apply-subst` into `apply-subst-lst` among them, and built ahead of time `nboyer`
ran 1.5% faster, `deriv` 3% and `earley` 12% slower.

*Consequence:* an inliner of ours could add to V8's only what V8 cannot prove, and the stack room and
capture checks that leaves are worth 2% each (R153). Inlining waits for a program whose procedures,
inlined, would let the compiler remove something more.

**R155. Built ahead of time was not slower than compiling up front on the compiler.**

Believed from the comparison of the compiler as a program (2026-10-14): that `sjscompiler` built ahead
of time took 1.12 times as long an iteration as compiled up front, 73.3 ms against 65.2, where the
stocktake had found the build up to 1.25 times faster by class. At equal counts it is faster at every
count, by 1.15x past the first iteration (35.7 ms against 40.9). The first iteration takes 217 ms in
both, about 45 of it the program's check of its answer, made once a run inside the clock, and the rest
V8 running code it has not yet optimized; each column's run of about a second held a different share
of it, the build's calibrated at 7 iterations and up front at 11. The same first iteration put the
compiler at 4.9 times Chez's time compiled up front, where an iteration past the first is 3.1.

*Consequence:* where a program's first iteration costs several of the rest, as a large program's does
on V8, two columns are compared at the same count or by the cost of an iteration past the first, not
by each one's time a second's run.

**R156. `assq`'s time in `sjscompiler` was not its `list?` walk.**

Believed in the profile of `sjscompiler` (task 116): that most of the 13% of the compiler's time
`assq` took was the `list?` it called before searching, which walks the whole list and which V8
inlines into it, so that searching as the list was checked would take most of it back. With `list?`
gone from `assq`, `memq` and `reverse` altogether, unsoundly, the compiler ran 4-5% faster at most;
with the searches checking the list as they go, level within 2%. `list?`'s walk is a primitive's
JavaScript loop, about 1.2 ns an element; `assq`'s own search, compiled, about 6 ns an element on a
list of twenty, each step's `car`, `eq?` and `cdr` with its guard, and the time is that.

*Consequence:* the searches check as they go all the same, which an early hit in a long list repays
(20 ns against 1,620 at the third of 1,000 elements), but what is left of `assq` is the primitive
guards' (R153).

**R157. The `equal` benchmark compares no circular structure, and its native figures were a run
divided by a count it ignores.**

Believed since the stocktake of 2026-10-12, and written in `compiler_plan.md` and
`r7rs_benchmark_results.md`: that `equal` measured `equal?` on circular structure, and that Chez took
15 ms an iteration of it and Gambit 0.85 ms, where we took 10-12 s, 700 to 12,000 times as long. Its
circular case is commented out upstream. The program does its work once a run whatever the count: it
passes `run-r7rs-benchmark` a count of 1 of its own, and the count the harness supplies replaces its
first input, which only the circular case read. Calibration raised each fast Scheme's count until the
run looked long enough -- Chez's run took 0.45 s at counts 1, 2, 4, 9 and 20 alike -- and divided the
run by it: Chez's run is 0.43 s, Gambit's C's 0.24 s, where ours was 10.4 s built ahead of time, 24 and
43 times as long. The `list` class's means against the natives counted the wrong figures.

*Consequence:* the manifest marks `equal` as ignoring its count, and the harness runs it at one.
`equal?` was still 24 times Chez, and now interleaves comparing as trees and as graphs and walks
pairs without calling itself: 1.9 s a run, 4.4 times Chez's.

**R158. `gcbench`'s time was not allocation and collection.**

Believed since the stocktake of 2026-10-12, and written in the plan's task for it: that `gcbench`, 5.8
s an iteration compiled against Chez's 0.46, was slow at allocating and collecting, and might be V8's
collector, which nothing here could change. Profiled built ahead of time, the collector took 3% of
the run; the runtime's record procedures took 60%, the class that made every record type's records
38% alone. Its record type is made inside a procedure, so its procedures are local values, and
compiled code made and read its records only for a global it saw holding a record procedure when it
compiled -- which an ahead build, compiling before the program runs, never sees, so the record type
moved to the top level ran no faster. The generic procedures set and read a field by a name held in a
variable, one site for every record type, which V8 does not specialise.

*Consequence:* each record type's class and procedures are made from text for it where `new Function`
is allowed: 6.5 s to 1.33. What compiled code does itself for records stays, for the call it saves;
an ahead build still does not know the program's own record types.

**R159. A string literal in compiled code did not keep a character beyond the basic plane.**

Believed of the emitter's `js-string`, by its comment: that it wrote a string as a JavaScript literal,
escaped as `JSON.stringify` escapes one. It walked the string's positions with `string-for-each`, and a
string's positions count UTF-16 code units, so a character beyond the basic plane was met twice, the
second time as half of a surrogate pair, which `write-char` wrote as U+FFFD: `"😀b"` compiled read
as `"😀�b"`, four positions where three, in the tier and built ahead of time alike, and right
interpreted. Found when compiling top-level forms (task 112) put the literals of two test files in
compiled code; their tests, at top level, had never been compiled.

*Consequence:* `js-string` takes the characters `string->list` gives, and writes half of a surrogate
pair alone, which text cannot hold, as its escape.

**R160. The definitions a body's macro makes were not the body's to every pass.**

Believed of the lowering and of lifting: that a body's internal definitions are those among its
expressions. A macro used in a body that expands to definitions leaves them in a `begin` of their own,
nested in the body's sequence. The emitter declared them, finding definitions at any depth; but
lifting took them as free in the rest of the body, so a procedure made inside another was made by a
factory asked for them from a parent that had no such variables -- `ReferenceError: a is not defined`
-- and the lowering did not declare them before the body ran, so a procedure referring to one before
its definition read it as a global. Found running the test files under DevTools' tier, which compiles
their top-level forms, while measuring task 112; any compiled procedure of the shape had it.

*Consequence:* lifting and the lowering both take a nested sequence's definitions as the body's
(`sequence-definitions` in `lift.scm`, `predeclare-definitions!` in `ir.scm`).

**R161. A tail call through a procedure's own global looped only in a build ahead of time.**

Believed of the emitter, by its comment, that the procedure is "what a global self-call is compared
against, since it is what the global holds", and so believed by `compiler_design.md`, the loop tests
and `run_codegen.js`, each of which bound the global to the compiled procedure. A build does bind it
so; the tier and the libraries' prebuilt tables bind the closure, run compiled (`runCompiled`), whose
raw entry is the code. The test of identity never held for them, and every tail call to the
procedure's own global was a call -- direct while the stack had room, trampolined after -- in every
configuration but a build: `takl` under the tier took twice its time built ahead of time, `ack` 1.43
times, `tak` 1.24, `mazefun` 1.48, and 56 of the libraries' procedures were affected. Found when the
second stocktake listed the call-heavy programs on which compiling in-process trailed the build by as
much (task 133). Not task 116's libraries running 1.3 times slower in-process: `sjscompiler`, whose
profile found that, is unmoved.

*Consequence:* the test takes the procedure, then a callee whose raw entry is its code (`self-loop-test`
in `emit.scm`), and asks what the entry asks of a way back to the interpreter, since a loop does not
pass through it. Under the tier the call class is 1.15x faster, `takl` 1.70x; a build level
(`benchmarks/results/self-loops-2026-10-17/`). `run_codegen.js` binds procedures both ways in its
`self-loops` group, and the loop tests test a closure run compiled.

**R162. Small integers did not need types and ranges inferred to skip their tests; they needed a
cheaper test.**

Believed when task 124 was planned, and by R153's ceiling: that small-integer arithmetic stayed about
three times plain JavaScript's time because compiled code tested every sum for its operands' types and
its result's range, and that only types and ranges inferred over the closed world could leave the
tests out -- with every test gone, `sum` had run 3.18 times faster. Since the primitive guards went
(126, 123), leaving every test out of `sum` gains 1.09x, and testing first, within the same condition,
that both operands are integers of 32 bits, `(x | 0) === x`, gains 1.28x: what cost was the general
test's form, whose calls on the result kept V8 holding the values as doubles, where the 32-bit test
lets it hold them as 32-bit integers and check only for overflow, as it does plain JavaScript's. The
loop of `sum` alone ran at plain JavaScript's speed so, with no inference.

*Consequence:* a sum or difference has the 32-bit test as an alternative to the general one
(`numeric-arithmetic` in `inline.scm`): the fixnum class 1.10x under the tier and 1.11x built ahead of
time, vectors 1.05x and 1.06x, floats level (`benchmarks/results/small-integers-2026-10-17/`). Ranges
are still what a sum beyond 32 bits would want, and `sum` in the suite is still 1.9 times plain
JavaScript's time, for a reason not yet known.

**R163. The libraries were not slower in-process for what the system's own Scheme taught V8 about
them.**

Believed from task 116's profile: that compiled up front a program's calls into the libraries ran
slower than built ahead of time -- `sjscompiler`'s 2.6 s against 1.95 -- because the system's expander
and compiler had run the same procedures first, on their own data, and left V8's feedback for them
polymorphic. With that feedback deoptimized and cleared for the 111 procedures the program imported,
just before the timed run, an iteration past the 40th took 32.9 ms against 33.2, built ahead of time
27.9; the procedures' code is the same in the prebuilt table and the build, their inline caches
monomorphic in both, and each hot one deoptimized one to three times. What differs: in-process each
library procedure is made three times from the one table -- in the seed's registry, in the compiler's
private one and in the program's -- and V8 specializes optimized code to a function's closure context
only when the function has one closure. A build given two unused closures more of each procedure took
32.6 ms an iteration rather than 28.7; the program given an instance of the table's module of its own,
30.2 up front and 30.3 under the tier.

*Consequence:* the cost is the closures' count, not their history: a procedure the program calls
should be a function no other registry's procedure shares. A program's own copy of the libraries'
code gained the corpus's programs 20% and the test files 12%, and costs a parse of the table module, 65
ms of a CLI program's start-up (`benchmarks/results/library-closures-2026-10-17/`).

**R164. Compiled code in-process was not behind the build for how its captures were finished: V8 was
allocating its saved frames in the old generation.**

Believed when task 135 was opened, from 133: that `ctak` and `fibc`, which capture continuations, took
1.4-1.5 times their built time in-process because there the interpreter beneath compiled code finishes
moving their frames, where a build has a driver of its own (`runAhead` in `unwind.js`), and that
`puzzle`, which captures nothing, was another matter. Both drivers are the same code, and the built
`ctak` itself, run in a process that had loaded the system first, took 1.38 s against 0.98 alone. V8
keeps statistics by the place each object literal is made, its allocation site, and allocates in the old
generation everything made where nearly everything made has survived a scavenge. With the system
loaded, scavenges came while more saved frames were still held, and V8 decided so for the places that
save frames -- the runtime's record of each, the list a driver keeps of them, the locals each compiled
frame saves -- so every capture's frames went where only a full collection frees them. `puzzle` saves
frames too, each time its recursion runs out of room on the JavaScript stack. With that pretenuring
switched off (`--no-allocation-site-pretenuring`), `ctak` compiled up front took 0.705 s against 1.0.

Believed too, and written beside the code: that each resume had to copy the frame it resumed, so that a
continuation invoked a second time would not see what the first invocation assigned. The resumable form
reads its frame into locals of its own and never assigns it; the copy was there only to add the value
the call returned.

*Consequence:* no frame the save-and-resume protocol makes is an object literal. The runtime's records
are classes (`SavedFrame`, `FrameLink`), each compiled unit declares a constructor for each set of
locals its frames save (`frame-object` in `emit.scm`), and the resumable form is given the value
returned as an argument of its own, so a resume copies nothing. Under the tier `ctak` 1.63x, `fibc`
1.29x, `puzzle` 1.17x, the continuation class 1.28x; up front 1.25x; built ahead of time `ctak` 1.14x.
In-process, the three now take 1.05-1.13 times their built time, from 1.26-1.49
(`benchmarks/results/frame-constructors-2026-10-18/`).

**R165. `sum`'s generated loop did not run at plain JavaScript's speed alone; it ran inlined, given a
constant.**

Believed from task 124, and the premise of task 136: that the loop of `sum`, taken out of the runtime
and run alone, was within 5% of plain JavaScript's time, so that what slowed it in the runtime was
around it -- the values it was given, the code that called it. The machine code V8 makes for the loop is
the same in both. Taken out, it ran inlined into the caller that timed it, which passed it the constant
10,000, and from that V8 inferred the range of `i` and dropped the tests and the slow paths they guard.
Compiled alone with its argument unknown, as the runtime calls it, it takes 1.05 ns a step against plain
JavaScript's 0.57, and so does every form of it with a call in the loop: TurboFan keeps such a loop's
variables tagged, rechecking them at each step, and does not unroll it. Every inline arithmetic
expansion's slow path is a call, never made, and no way of reaching it -- through a constant, a property,
a variable, an array -- let V8 drop the branch. With a failed test leaving the loop by a return that calls
nothing, the same tests cost nothing: 0.51 ns a step.

*Consequence:* for a loop to be compiled as plain JavaScript's is, its slow paths have to leave it, which
task 141 proposes. And a loop timed alone has to be kept from being inlined with constants, or the time
is V8's range inference (`benchmarks/results/sum-loop-2026-10-18/`).

**R166. The tier was not two to two and a half times slower than compiling up front on `compiler`; the
stocktakes compared different counts.**

Believed from the stocktakes of 2026-10-16 and 2026-10-17, and the premise of task 134: that under the
tier the `compiler` program ran 2.55-2.64 times as long an iteration as compiled up front, whether from
code the tier left interpreted or from compiling. At equal counts the two take the same time an
iteration once warm, 4.96 and 4.95 ms; what differs is a fixed part of each run, 0.41 s under the tier
and 0.22 up front -- the tier's compiling, which up front does before the clock, and V8's warming of the
code either way. The stocktake calibrates each column's count, 28 iterations under the tier and 94 up
front, and so divided that fixed part by different counts. At 28 iterations each the tier takes 1.52
times as long, at 200 1.16. R155 found the same of `sjscompiler`.

*Consequence:* for a program whose timed run has a large part that is not per iteration -- `compiler`,
`sjscompiler` -- the stocktake's ratios are not per-iteration costs, and such a program is compared at
equal counts before a configuration is called slower; the stocktake's notes on reading results say so.
What is left on `compiler` is the tier's compiling, 1.5 s over the process, which is the compiler's own
speed (`benchmarks/results/compiler-counts-2026-10-18/`).

**R167. The resumable forms did not cost only code size; under the tier they are half of the
compiling, and compiling is most of a short program's first run.**

Believed since the resumable forms were introduced, and written in `docs/compiler_design.md`: the twin
runs only when a continuation is reinstated, so it may be slow, and what it costs is code size at
compile time rather than speed at run time. Under the tier, compile time is run time. Run once, as a
page runs it, a program of `run_tier.js`'s sets spends 41-64% of its time in the tier's hooks, and
generating the resumable forms is 49-57% of that (`twin-form`), against 16-23% for the code that runs
(`fast-form`). With none generated (unsound), the sets' programs that neither capture nor recurse past
the stack compile 1.6-2.0 times faster and run 1.11-1.44 times faster in all.

*Consequence:* the resumable form's cost is counted in run time wherever the tier compiles. Generating
it only when a frame is first saved is task 143
(`benchmarks/results/interpreted-share-2026-10-18/`).

**R168. Five attributions in this log and the project's documents were wrong.**

Believed, and written here and in `docs/`, until each source was checked against its original on
2026-11-06:

- **Assignment conversion** was "step 1" of Pettyjohn et al.'s transformation (R14). Their ICFP 2005
  paper never mentions it. The six steps beginning with assignment conversion are Marshall's, in "An
  Unexceptional Implementation of First-Class Continuations". The technique itself is standard in
  Scheme compilers since Orbit (Kranz et al., 1986), and Dybvig's 1987 thesis gives R14's own reason
  for it.
- **The list-based `letrec`** (R38-R39) was Al Petrofsky's. It is Oleg Kiselyov's `letrec^^`, posted
  in May 2001 in the comp.lang.scheme thread Petrofsky started; his reply proposed a different
  version. Pitfall 8.1 is Petrofsky's.
- **The hygiene references.** R38 said `docs/hygiene.md`'s reference list held "Clinger and Rees
  (1991)" and "Dybvig et al. (1992)". It holds Clinger alone, on explicit renaming, and Dybvig, Hieb
  and Bruggeman's journal article is 1993; 1992 is the year of their Indiana technical report.
- **The JVM/CLR document is a paper.** *A Method for Implementing First-Class Continuations on the JVM
  and CLR (AI assisted)*, in `docs/`, was treated as a paper of Marshall's, between 2005 and 2009. It
  is his blog post of 28 October 2025, written with an AI's help. The phrases quoted from it as his
  ("Three Sacred Registers", "Law 3: The Hop") are from its AI-written half. His 2009 paper was
  published as "An Unexceptional Implementation of *First-Class* Continuations", ILC 2009,
  pp. 36-40; the PDF in `docs/` is its February preprint.
- **Two systems' continuations.** The assessment of 2026-10-18 (§E) set aside Stopify and Loitsch's
  exceptional continuations as "every procedure made resumable on every call". Both capture lazily on
  the native stack, as convention B does, with restore code inside each function's one body.
  - Loitsch proposed both B's returned sentinel (footnote 3) and its separate resumable form (§4.3),
    two years before Marshall's paper.
  - Thivierge and Feeley, grouped with them, is convention A.
  - Generators and CPS, which do fit the description, Stopify measured slower than its own scheme.

*Consequence:* nothing in the compiler changes; the decisions stand on their measurements, which were
never these citations. What changes is what may be cited. Each passage above that rests on one of
these is annotated, and the sources' verified details are in the project's research bibliography.

**R169. A run over its budget was not stopped; on JavaScriptCore the engine went on running.**

Believed since the R7RS harness took a budget for each run: that when a run goes over it, the harness
stops the run, since `spawnSync`'s timeout kills what it started. jsvu's `jsc` is a shell script that
starts JavaScriptCore without `exec`, so what the harness started, and killed, was the script; the
engine ran on with nothing to stop it, a core each. In the engines run of 2026-11-24 the load was 3-6
from `fib` to `browse` where a quiet machine gives 1.5, and the 29 programs measured at that load came
out 1.061 times slower at the median than when measured again, 1.04-1.07 on every one of the 24
columns. Kawa's launcher has the same shape.

*Consequence:* the harness starts each run in a process group of its own and kills the group when the
run ends, however it ends (`runCommand` in `benchmarks/lib/r7rs_columns.js`, tested with a script that
leaves a child behind). A run's load is checked against the machine's quiet level before its cells are
trusted, as the stocktake's notes on reading results say; this one was found that way.

**R170. A fast form short of room did not always have it once the frames beneath it moved; given
more than the whole room, it moved forever.**

Believed since compiled frames first moved to the heap for deep recursion: that a fast form entered
without room for its frame runs once the frames beneath it have moved, because the interpreter then
calls it with the whole room, `compiledStack.limit`. A procedure that needs more than the whole room
never has it. Its fast form moved, was called again with the same room, and moved again, forever.
A rest parameter's arguments count towards its procedure's frame, since they arrive on the stack, so
at the limit of 65,536 slots `(apply f (make-list 70000 0))`, where `f` takes a rest parameter and
calls any procedure, never returned once `f` was compiled, under the tier or built ahead of time. It
was found by task 146's sweep of smaller limits. At 1,024 slots, the `compiler` program built ahead
of time, which has a procedure whose frame the emitter sizes at 1,498 slots, ran past its 180 s on
one iteration that takes 8.4 ms at the current limit.

*Consequence:* a fast form entered with the whole room runs whatever it needs, and moves frames
only when some are beneath it (`depth-entry` in `src/compiler/emit.scm`). The test is made only
after `$d < 0`, so a procedure with room never makes it. `tests/tiers/rest_list_tests.scm` applies
such a procedure to 70,000 and 100,000 arguments in both tiers.

**R171. Code emitted after a loop on raw doubles was not only code run after it; a frame saved in the
other arm of an `if` around the loop named the wrong temporaries.**

Believed since loops ran on raw doubles: that the temporaries only the fast form takes for the loop's
copy on raw doubles never reach a saved frame, because such a loop is in tail position and calls
nothing, so no frame is saved in it or after it. The fast form numbered them with the temporaries
both forms share and subtracted them from its count (`form-unshared`), so `check-temporaries!` found
the counts equal. Code that only comes after the loop in the text, though, the other arm of an `if`
around it, took numbers shifted by as many. A frame it saved at a call named its values by numbers
the resumable form gives to others, and resuming it read the wrong ones. In
`(if c (let loop ((i 0.) (s 0.)) ...) (+ (h) (g x)))`, with `g` capturing a continuation that is
taken again, compiled code added the procedure `h` to a number: "+: expected number at argument 1,
got procedure", where the interpreter gives the sums. Equal counts never proved the same order.

*Consequence:* the temporaries the fast form takes inside a loop on raw doubles are named `$u` and
numbered apart (`unshared-temp!` in `src/compiler/emit.scm`), so both forms number the rest alike.
`tests/tiers/double_loop_tests.scm` saves and resumes such a frame in both tiers.

**R172. `maze` built ahead of time did not fail on SpiderMonkey's shell for want of stack at run
time; the shell could not parse a long quoted list.**

Believed from task 145 until task 146's sweep: that `maze` built ahead of time stopped with "too much
recursion" on SpiderMonkey's shell, where V8 and JavaScriptCore run it, because compiled code takes
stack from a budget sized on V8. It failed at every budget, down to 1,024 slots. The error came from
building the program's constant pool, before any of its code ran: the build wrote a quoted list as a
constructor call for each pair, `new Cons(x, new Cons(y, ...))`, nested as deep as the list is long,
and the shell gives up parsing an expression nested between 500 and 1,000 deep. `maze`'s input, a
list the harness puts in the program, nests 673 deep. Firefox, on a bigger stack, parses it. V8 has
the same limit further out, and the build reached it first: a program holding a quoted list of 3,000
elements could not be built ahead of time, the bundler the build uses overflowing its stack, and one
of 5,000 crashed Node. The tier was never affected, since it hands its constants to the code it
makes as values rather than writing them down.

*Consequence:* a list of more than sixteen elements is written as an array of its elements, folded
into the list as the pool is built (`list-expression` in `scripts/lib/table_writer.scm`). `maze`
built ahead of time runs on SpiderMonkey's shell. `tests/scripts/table_writer_tests.scm` checks the
text, and `tests/functional/ahead_program_tests.js` builds and runs a program holding a quoted list
of 20,000 elements.

**R173. The test at the head of each iteration of a loop on small integers was not free; built ahead
of time, it cost `sum` half its speed.**

Believed from task 141's ceiling until its change was timed built ahead of time: that once a loop's
copy holds its integers as small integers, V8 keeps them untagged, and the test at the head of each
iteration -- that each is still a small integer -- costs nothing beside the loop. The ceiling
(`benchmarks/results/slow-paths-2026-11-26/`) was taken under the tier, where V8 inlines the
procedure holding the loop into the one calling it and so knows what the loop is given. Built ahead
of time, where it does not, `sum` gained nothing: the variables are shared with the general loop,
which assigns them whatever its slow paths return, so each test at the head is a real one. The
loop alone, 10,001 turns: 5.05 µs with V8's inlining, 10.37 without; with no test at the head, 5.05
either way.

*Consequence:* the copy makes its small variables 32-bit integers as it is entered, `i = i | 0`,
the same value, after which V8 drops the test (`emit-loop-copy!` in `src/compiler/emit.scm`).
`sum` built ahead of time is 2.41 times faster than before the task, as under the tier
(`benchmarks/results/small-loops-2026-11-26/`, with the loop alone in three shapes).

**R174. A copy of a loop that is never entered, or holds only a counter beside other arithmetic, was
not free; it cost `mbrotZ` 12% built ahead of time.**

Believed when task 141's change was made: that a copy of a loop costs nothing where it does not
help, since a copy whose entry test fails leaves for the loop as it was. Two things made `mbrotZ`'s
count loop, a small counter beside a complex number compared with a flonum bound, 12% slower built
ahead of time. The copy tested on entry every local from outside the loop that was an operand of
`+`, `-` or a comparison, whatever it was added to or compared with, and the bound, a `Flonum` box,
and `z0`, complex, failed the test every time; the same fault cost a loop on raw doubles comparing
with a flonum bound given to it its copy on doubles (483 ns before the task, 629 with it, in
`run_codegen.js`). With that fixed, a copy holding only the counter was entered and was still
slower, 3.18 s for 300 runs against 2.85, and level with V8's cumulative inlining budget raised: the
loop's body twice over took the budget that inlined something hotter.

*Consequence:* only the outside locals that an operation on small integers uses are tested on entry
(`small-operands`), and a loop whose body does other arithmetic gets no copy on small integers alone
(`other-arithmetic?`, both in `src/compiler/emit.scm`). `mbrotZ` built ahead of time is level with
before the task, and the loop with a flonum bound given takes 465 ns.
`tests/compiler/emit_tests.scm` checks both, and `tests/tiers/small_loop_tests.scm` runs such loops
in both tiers.

**R175. `sjscompiler` did not stand for the compiler where the compiler uses weak tables: a change
that made builds 2% slower made it 25% slower.**

Believed since `sjscompiler` was made (`benchmarks/r7rs/README.md`, *This implementation's compiler,
as a program*): that the compiler run as a program costs what the compiler costs, so a change to
the compiler moves the two alike. Task 143 had the fast form find its frames by liveness, which
numbers each local in a weak table, and as first committed it looked each local up once for every
frame of its procedure. In the compiler a weak table is a `WeakMap`; in `sjscompiler` it is an
association list searched with `assq`, R7RS-small having nothing keyed by identity
(`benchmarks/r7rs/sjscompiler/host.scm`), so each lookup walks the table. The 52 programs' builds
ahead of time took 2.0% longer; `sjscompiler` ran 0.72 of its time before under the tier and 0.75
built ahead of time, and on Chez, with the same tables, 0.95. Profiled, `assq` went from 66 ms of
the run to 158, and with it `list?`, which `assq` calls over the rest of any list longer than 32
before searching it, and the conversion to `BigInt` that SRFI 151's operations make of every
argument (`exactInteger`, 25 ms to 62).

*Consequence:* each local is now looked up once for all of a procedure's frames
(`numbered-locals` in `src/compiler/liveness.scm`), which brought `sjscompiler` to 0.79 and left
the builds where they were. A change that adds lookups in weak tables is judged on the compiler's
own builds or the tier's compiling, not on `sjscompiler`
(`benchmarks/results/late-twins-2026-11-26/`).

**R176. A microbenchmark's call site is not compiled code's: a closure with no raw entry, faster
there, cost three programs 7-9%.**

Believed while designing task 142: that a closure marked only by its lambda's descriptor, with no
raw entry, is the cheapest representation to call, and that giving it itself as its raw entry, as a
primitive has, would slow calls. `repr.mjs` (`benchmarks/results/closures-2026-11-27/`) made
closures in each representation and called them through a copy of compiled code's call path, with
a primitive and a top-level procedure at the same site: four calls took 31 ns with no raw entry and
45 with one, each representation run in its own process. Built so, `nboyer`, `sboyer` and `gcbench`
ran 7-9% slower than before the task in every pass, built ahead of time and under the tier, while
the rest of the suite gained. Compiled call sites load the callee's raw entry first and fall back to
the callee itself only when it has none (`($t9 = $t8?.[$RAW] ?? $t8)?.[$PRIM]`), so every call to a
closure missed that load; profiled, `nboyer`'s `rewrite` and `rewrite-args` went from 531 ms to 619.
Given itself as its raw entry, by hand in the built program and then by the emitter, `nboyer` took
1.414 s against 1.41 before the task and 1.505 without it. Run in one process with the other
representations it measures, the microbenchmark finds the two nearly level (77.4 and 75.6 ns): what
it reported was the state of its own call site. Why a missed load costs so much more in a program's
call sites, which see many more kinds of callee, was not measured.

*Consequence:* a closure is its own raw entry (`render-factory` in `src/compiler/emit.scm`), the
three programs are level with before the task, and making and calling a closure costs half a
nanosecond more for the store. A representation is judged on the suite, built ahead of time and
under the tier, before a microbenchmark's choice between two of them is built in.

**R177. Sharing the shipped libraries across the process's registries shares no state a registry
needs of its own: false of the primitives that answer for their interpreter.**

Believed while designing task 137 (`docs/shared_library_instances_2026-11-27.md`, *What it should
gain, and cost*): the libraries with top-level state -- `(scheme core)`'s dynamic environment and
current ports, record types, two of the expander's parameters, SRFI 128's comparators -- were every
risk of making each shipped library one instance for the process, and none of them was meant to be a
registry's. The state was listed right; the primitives were not looked at. `interaction-environment`,
`null-environment` and `%import-environment` close over the interpreter that made them
(`getControlPrimitives` in `src/core/primitives/control.js`), and a library made among the process's
imports the seed's. Built so, `(scheme repl)` answered every program's `(interaction-environment)`
with the library system's seed's global environment, which a test written first for the task showed
(`tests/functional/shared_libraries_tests.js`), and `(scheme eval)`'s `environment` would have made
its environments on the seed's interpreter.

*Consequence:* a library that chooses one of those primitives from `(scheme primitives)` with a
filtered import set, and every library importing it, is its registry's own (`interpreter-primitives`
in `src/core/scheme/library_system.scm`): `(scheme repl)`, `(scheme eval)`, `(scheme load)` and
`(scheme r5rs)`. A library that imports the primitives whole is taken to use none of them, which
holds of every shipped library and is the assumption to revisit if one ever does.

**R178. Which interpreter runs the shared libraries' procedures matters only to the primitives that
answer for their interpreter: false of every interpreted closure, which runs on the one that made
it.**

Believed while building task 137, once R177 was found: with the three primitives that answer for
their interpreter kept out, a shipped library made on the library system's seed's interpreter was
as good to a program as one made on its own. It was not. A closure the interpreter makes keeps that
interpreter, and its raw entry and its plain call -- how compiled code and JavaScript call it --
start a run of it (`createClosure` in `src/core/interpreter/values.js`); the procedures a library's
table leaves interpreted, those naming `dynamic-wind`, an exception handler or `parameterize`, and
`param-dynamic-bind` among them, were therefore closures of the seed's interpreter. Called from
compiled code -- `with-output-to-file`'s call to bind the current port -- each ran in a run of the
seed's own, nested in the program's, which was that interpreter's outermost and so took a
continuation the program took, invoked from inside it, as its own: it ran the rest of the
program's top-level form, and the program's run, once the call returned, ran it again. The same
held of any shared compiled procedure that JavaScript called, `vector-map` given a procedure that
escapes. The program's procedures such a call ran ran where the program's debugger does not look.
Found by the runs that timed the task, in which `port_tests` was wrong under `run_tier.js`; no test
had caught it, since the suites run `port_tests.scm` only against libraries read from source,
which are never shared, and the browser skips its file tests.

*Consequence:* a procedure of the seed's interpreter, called by compiled code or by JavaScript as a
procedure is called -- its raw entry, its plain call -- while another interpreter's run is in
progress, runs on that interpreter (`joinsRunInProgress` and `callHost` in
`src/core/interpreter/interpreter.js`), as the libraries' procedures did when each program made its
own. The system's own calls into its Scheme, by `callSchemeProcedure`, stay on the seed's: done for
every call, the first form of the fix ran the debugger's hooks on the program being debugged, which
stepped them and recursed without end. A run of the seed's that such a call starts while another
interpreter's run is in progress is nested in it, as a run of that interpreter would be: it starts
on the frames beneath that run's call out, and passes a continuation it does not hold on to it
(`nestedInAnother`); so JavaScript calling a shared procedure by `callSchemeProcedure`, which runs
it on the seed's, runs the rest of the form once too. `tests/tiers/continuation_tests.scm` escapes
from inside a shared procedure in both tiers; `tests/functional/shared_libraries_tests.js` escapes
from one called by `callSchemeProcedure`, and stops at a breakpoint in `with-output-to-file`'s
thunk.

**R179. A procedure that names a control primitive is left interpreted, so compiled code never
holds the expression such a primitive answers with: false of one reached as a value.**

Believed since the control globals were first declined (`control-globals` in `src/compiler/ir.scm`):
`call/cc`, `dynamic-wind`, `call-with-values`, `with-exception-handler` and `eval` answer a call
with an expression for the interpreter to evaluate, and since a procedure that names one is never
compiled, only the interpreter would ever be given that answer; `settleTailCalls` said as much,
returning such a call "as it arrived". But naming is not the only way to reach a procedure. Given
to `map`, which the shipped libraries' table has compiled, or applied by a procedure the tier
compiled, each was called by compiled code, which runs a pending call by calling its procedure
(`step` in `src/compiler/runtime.js`), and an expression is none: `(map with-exception-handler
...)` threw a JavaScript `TypeError` in the CLI, in both tiers, since before task 137. Met while
investigating 137 (R178).

*Consequence:* an expression in a pending call's place is evaluated in a run nested in the run in
progress, as an interpreted closure's raw entry runs its body, wherever code that is not the
interpreter meets one -- compiled code, a driver, a primitive settling a tail call
(`runPendingExpression` in `src/core/interpreter/values.js`); a continuation captured in it passes
out through the compiled frames beneath. `tests/tiers/control_values_tests.scm` gives each primitive
to `map`, `vector-map` and a procedure the tier compiled, escapes and re-entries included.

**R180. `quicksort` under the tier was slower after task 137 because the compiler, sharing the
program's library procedures, made V8 optimize them against its own use: false.**

The guess recorded with task 154: the compiler runs inside the timed loop under the tier and, since
137, calls the very closures of the library procedures the program calls. Made not to share, the
compiler leaves `quicksort` never slow -- but takes all of 137's gain with it, being the second
closure of every procedure. What the samples showed instead is two states by the process: with 137,
`quicksort` takes 3.0-3.2 ms an iteration, faster than before, or 4.0-4.2, in 8 of the 20
processes the suite ran, and `lattice` 0.044 ms, never reached before, or 0.060. Run alone with V8's
trace, the slow processes are those that deoptimize the program's own `helper` exactly once for a
wrong call target: the tier compiles a procedure by changing its raw entry, and a caller V8 had
already optimized against the interpreted entry is deoptimized and made again slower. 137 changes
when V8 and the tier each get there (`benchmarks/results/tier-feedback-2026-11-27/`).

*Consequence:* no change; a stable raw entry would cost every call an indirection for one program's
occasional slow process. A program whose cell is the median of a few processes in two states can
read either; such a cell is compared by its samples, not its median.

---

**R181. Nothing the tier compiled while a program was being debugged could stay compiled, so it
compiled nothing then: false since the debugger chose closures by breakpoint.**

`compiler_design.md` gave the tier's rule as "Nothing is compiled while the program is being
debugged, since it would be switched straight back", and `tier.scm` waited whenever the
interpreter said it was being debugged. That was true while debugging switched every closure run
compiled back to itself. Since the debugger runs as themselves only the closures holding a
breakpoint while only breakpoints are set (`debugger-interpretation` in
`src/core/scheme/debugger.scm`), a procedure compiled then that holds none stays compiled, and one
that holds one is switched back as it is recorded (`record-compiled-over!` in
`library_system.scm`), so its breakpoint still fires. Met building 62, where a breakpoint in the
compiler's `driver.scm` could never fire during a tier compile, because setting it stopped the tier
compiling.

*Consequence:* the tier waits only while the debugger runs every closure as itself -- a step in
progress, or paused (`interpreting-everything?`); a top-level form, which has no closure to go back
to, still waits whenever the program is being debugged. A program debugged with breakpoints now runs
its other procedures compiled, as it would undebugged.

---

**R182. The test at the head of each iteration of a loop's copy was not what `sum` cost in Safari:
false once JavaScriptCore inlined the loop.**

Recorded with task 150 (`benchmarks/results/boolean-tests-2026-11-27/`): reproduced in plain
JavaScript, `sum`'s loop was slow on JavaScriptCore only for its `if` testing a comparison's
temporary against `false`, "neither the test at the head of each iteration nor the conversions as
it is entered were the cost"; and of an iteration's 21 us in Safari the loop was at most 6.6, the
rest to be found outside it. Both were wrong. On JavaScriptCore's shell the first 20,000 iterations
took 14 us each and those after about 25: its optimizing tier, FTL, inlines `run` into the
benchmark's thunk (`--printEachDFGFTLInlineCall`), and with inlining off (`--maximumInliningDepth=1`)
the program took 7.5 us an iteration. Inlined, the copy's test at the head of each iteration was the
cost, whatever its form -- `(x | 0) === x` with or without `typeof`, a range comparison, the test
moved after the arithmetic -- for the copy shared its variables with the ordinary loop, which holds
the same locals as any exact integer, and JavaScriptCore predicts a variable's type from all its
uses. Given variables of its own, the copy ran as fast inlined as alone: `sum` 0.74 s for 100,000
iterations against 2.36, and with its comparisons tested as they are 0.34 s, in Safari 0.67 and 0.35
against 2.31. The micro-benchmark had missed it because nothing inlined its loop.

*Consequence:* the copy of a loop holds what it holds raw or small in variables of its own
(`copy-variable!` in `src/compiler/emit.scm`), and an `if` in it tests a comparison's value as it is
(`boolean-test?`), the change of commit 269e2bb, reverted when it gained nothing in Safari, made again.

---

**R183. `cpstak`'s cost in Firefox is its chains of direct tail calls: false.**

Task 146 found that on SpiderMonkey's shell a quarter of the compiled-code stack budget made
`cpstak` built ahead of time 2.22 times faster, where V8 gained 1.05, and left as 150's candidate a
shorter chain for direct tail calls alone. Made by hand -- each direct tail call charged four times
its frame, so that a chain of them gets a quarter of the depth and recursion keeps all of it -- the
program as generated overflows the shell's stack outright, `too much recursion`, and with the charge
it runs; but in Firefox, whose stack is larger, `cpstak` took 3.01-3.02 s against 3.04-3.06, and in
Chrome 0.75-0.76 against 0.78-0.79. Profiled in Firefox, its time is in making its continuations:
the prologues of the three procedures that make one, each capturing four to six of its parameters,
1.40 s against Chrome's 0.04 (`benchmarks/results/firefox-profiles-2026-11-27/`).

*Consequence:* no change to tail calls; Firefox's gap on the allocating programs is what making a
closure costs SpiderMonkey in them, to be found with its native frames symbolicated (150).

---

**R184. The prologues Firefox spent its time in were making the closure's environment: false. And
the shells and browsers measured the program built ahead of time as users run it: false.**

R183 left Firefox's gap on the allocating programs as what making a closure costs SpiderMonkey, in
the prologues of the procedures that make one. Named from Mozilla's symbols for that Firefox
(`benchmarks/results/firefox-symbols-2026-11-28/`), 70% of `deriv`'s samples in `map`'s loop were in
`ArgumentsObject::finishInlineForIonPure`, `CopyInlinedArgs` and `MaybeForwardToCallObject`: an
`arguments` object made on every call for the arity test each compiled procedure begins with,
`if (arguments.length !== N)`, which V8 never makes. And it was sloppy, aliased to the parameters:
built ahead of time a program is an ES module, strict, and the Node column runs it so, but the
engine and browser columns since 145 load it as a classic script, as a page's `<script>` without
`type="module"` does, where nothing made it strict. With the directive, the five allocating
programs ran 1.01-1.36 times faster in Firefox and 1.03-1.10 in Chrome: every figure for the
program built ahead of time on SpiderMonkey's and JavaScriptCore's shells and in Chrome, Firefox
and Safari, in `benchmarks/results/engines-2026-11-24.md`, `browsers-2026-11-25.md` and
`engine-gaps-2026-11-27/`, was of sloppy code no user runs. The ratios between Firefox and Chrome
were of two sloppy builds, so the gaps they showed stand in direction.

*Consequence:* a build opens with `'use strict';` (`banner` in `src/packaging/ahead_bundle.js`), so
it is strict however it is loaded. Strict, `arguments` still costs SpiderMonkey: `deriv` in Firefox
takes 1.15 times as long as with no arity test. A rest parameter in its place gained Firefox
1.12-1.26 but cost Chrome up to 1.04 and left `cpstak` unfinished in Chrome, so it was not taken.

---

**R185. A program compiled in the process took longer than the same program built ahead of time
because the code generated for it differed: false. And a runtime helper every call site shares
costs no more than its test written at each site, V8 inlining it: false.**

Task 160 took the gap, up front over built ahead of time, to be in the code: in the process a
program's globals are read through cells that a definition may change, and its imported
primitives are fixed only where the environment is closed. Profiled, `puzzle`, `nucleic`, `equal`
and `takl` each ran code the same, character for character but for the procedure's fallback entry
and dead code, as the build's. What differed was what that code calls: the runtime's helpers, the
primitives and the library procedures, which in the process the compiler had called first. V8
keeps one record per function of the types and maps it has seen, for every caller in the process,
and inlines a function with it. So `vectorRef`, the helper every `vector-ref` called, came into
`puzzle`'s procedures with the record of the compiler's reads of its own vectors: given a second
copy of the runtime of its own, `puzzle` took 2.49 s for 600 iterations against 2.67, built ahead
of time 2.47. `nucleic`'s sums of three and four products called the variadic `+`, whose function
for each pair V8 inlined there only built ahead of time: 611 ms of its time in `addReals` up front,
3 ms built ahead of time. R180 had found the compiler's sharing of the program's library procedures
not to be what `quicksort` cost under the tier; it is what `equal?` costs `equal`, 1.14 up front
over built ahead of time.

*Consequence:* `vector-ref` is inline, each site with its own record, and sums and products of more
than two operands are folded two at a time (`benchmarks/results/up-front-gap-2026-11-28/`): `puzzle`
up front over built ahead of time 1.06 from 1.13, `earley` 1.01 from 1.10, `array1` 0.99 from
1.06, `nucleic` 1.21-1.28 times faster in every column. Inline, `vector-ref` cost `triangl`
1.06-1.12 times its time, unexplained. `takl`, whose code is the build's, still takes 1.11 times as
long up front, with no shared function found to blame.

---

**R186. JavaScriptCore's shell stands for Safari, a browser's cost apart: false for `maze`. And
truncating a quotient costs V8 no more than computing it with `%`, as the code-generation benchmark
found: false for `bv2string`.**

The browsers' comparison of 2026-11-25 found Safari taking about 1.2 times its engine's shell's
time, the browser's cost rather than the code's, and took the shell to stand for Safari. Built
ahead of time, `maze` took 1.27 times the shell's time in Safari where the other allocating
programs took 1.08-1.12. Sampled with macOS's `sample`, 23% of Safari's main thread was in `fmod`,
the C library's remainder of doubles, against 4% on the shell: `quotient`'s inline form,
`(a - a % b) / b`, whose `%` the JavaScriptCore of Safari 26, older than the shell's WebKit,
computed on doubles, `maze`'s operands having passed through the division. No profile of the shell
could have found it.

Truncated instead, `Math.trunc(a / b)`, a quotient of small integers was 1.19 times faster on V8 in
the code-generation benchmark and 2.01 beyond 2^31, and `maze` 1.10-1.19 times faster in Node; but
`bv2string`, whose random numbers divide by 8 and 16384, took 1.10-1.15 times as long in every
column there (`benchmarks/results/maze-engines-2026-11-29/`), V8 deoptimizing nothing, presumably
dividing doubles where it had divided integers. The benchmark's quotients divide by a parameter.

*Consequence:* a quotient of two 32-bit integers is `(a / b) | 0`, JavaScript's idiom for integer
division, of others `Math.trunc(a / b)`: `maze` 1.8-1.9 times faster in Safari than with `%`, 1.6
on JavaScriptCore's shell, 1.1 on V8 in Node; `bv2string` as fast in Node, 1.2 times faster in
Chrome, 1.04 in Safari. A program slow in one browser alone is profiled in that browser.

---

**R187. What task 163 cost `triangl` was `attempt` writing the unit's variable, in every column:
true built ahead of time, false in the process.**

163 assigned a global through an assigner the assigning procedure made and kept in a variable of
the unit's. `triangl`, whose `attempt` assigns its answer once an iteration, took 1.10-1.12 times
its time under the tier and up front and 1.04 built ahead of time. Built ahead of time, `attempt`'s
code differed from the tree before only there, and edited by hand so that a function of the unit's
made and kept the assigner, as a global's resolver finds its cell, `attempt` ran 88-90 ms an
iteration against 92-99 as built: the procedure writing the unit's variable itself had made the
rest of it slower. That was taken to be the whole loss, and 167 made the change in the emitter.

Timed (`benchmarks/results/followups-2026-11-29/`, its second run), built ahead of time `triangl`
ran 93-95 ms an iteration, as fast as before 163, and its runs as steady. Under the tier and up
front it ran 99-104, 1.00-1.03 faster than without 167 and 1.09-1.10 times its time before 163,
when its runs were within 2% of each other; since 163 they range over 10-15%. The build had stood
for the process, and for this program's loss it did not.

*Consequence:* a change of code generation found by editing a build is timed in the process as
well before it is taken to explain a loss there; what is left in the process is task 168.

**R188. What task 163 cost `triangl` in the process was V8's one record of the assigner, made by one
closure literal for every global the process assigns: false; it was where the unit's cells fall in
its closure context.**

168 set out from that hypothesis, after R185: the compiler's own code and the libraries' assign
globals through `R.globalAssigner` in the same process, and V8 had been found to keep one record of
a function for every caller. Every assigner given a function of its own, by `new Function`, ran as
slowly; so did an assigner that only called `Environment.set`, and `attempt` with its assignment
written back as `Environment.set`, so neither the assigner nor the call at the site. 163's libraries
with the compiler before it were as fast as before. `attempt`'s machine code was the same but for
its unit's context, two slots larger, and nine more loads of a context slot through a register:
an ARM64 load reaches 255 bytes in one instruction, about 29 variables into a context, and the two
variables 163 declares beside `*answer*`'s cell had moved the cells `attempt` reads in its loop
past it. In the process each unit begins with thirteen aliases of the runtime and two cells a build
leaves out, which is why the build had not shown it. The two declarations moved after the cells,
`triangl` ran as before 163, its runs as steady; two unused variables put ahead of the cells in the
tree before 163, as slowly as with it (`benchmarks/results/triangl-context-2026-11-29/`).

*Consequence:* a change that adds variables to a unit changes where every later one falls in its
closure context, and with it the cost of reading them, in code it does not otherwise touch; what a
procedure reads most is declared first (task 169).

*Annotated 2026-11-30:* the cost of reading a later variable is superseded by R189. Read past the
edge, it costs a small procedure nothing measurable, and 169 moved no program of the suite but
`triangl`; what the layout cost `attempt` is not the extra instruction alone.

**R189. A cell past what one ARM64 load reaches costs a procedure each time it is read, so that a
unit's later cells make any procedure reading them slower: false; five such reads a call cost a small
procedure nothing measurable, and of the suite only `triangl` was slower for them.**

R188's consequence held that a change adding variables to a unit changes the cost of reading every
later one. Task 169 declares a unit's cells before its resolvers, and added a group to
`run_codegen.js` that measures that cost alone, 'later cells': `last-eight` names fourteen globals
and reads the last eight on each call. In the tree before 169, its TurboFan code reads five of the
eight from slots 32 to 40 of its unit's context, each a `movz` of the offset and a register-offset
`ldr`, on every call, the timed loop not inlining it; with 169 all eight are slots 18 to 25, an
`ldur` each (`benchmarks/results/cells-first-2026-11-30/later_cells_code.mjs`). 7.0 and 7.1 ns a call
less the baseline's against 7.2 and 6.9, the group's noise. In the suite, A B B A on V8 in the three
compiled columns and on SpiderMonkey and JavaScriptCore in two each, no program but `triangl` moved
more than 3% in both passes: 1.11 times faster under the tier and 1.08 up front, now as fast as
built ahead of time, which 169 does not change. What makes nine such loads cost `attempt`'s loop a
tenth of its time is not known; the instructions they add do not, alone
(`benchmarks/results/cells-first-2026-11-30/`).

*Consequence:* the order 169 gives a unit's declarations is worth keeping, but how many of a
procedure's reads fall past the edge does not say what they cost it: a change to the layout is
judged by timing programs, and a construct-level group shows nothing. Declaring the cells of a
unit's guarded primitives, read only when a primitive has been replaced, after those read on every
use, to bring more within reach, waits for a program that needs it.

---

**R190. The compiled-code stack budget, 65,536 slots of the emitter's estimate, was half of V8's
stack, the estimate overstating frames, and one size held wherever it mattered: false. The estimate
understates frames, and 65,536 slots was three quarters of V8's main thread and more than
SpiderMonkey's shell or a Web Worker's stack in Chrome or Firefox holds.**

R75 set the limit at half the stack, and the budget's comment held that the emitter's estimate of a
frame (`frame-size` in `emit.scm`: its locals and parameters, and 8) overstates it, so that the
frames held less. Task 146 kept one size on every engine, since Firefox ran what SpiderMonkey's shell
could not. Recursions shaped as compiled procedures, run until the engine stops them, say otherwise.
A frame of one parameter and two temporaries, 11 slots by the estimate, takes about 14 words of V8's
stack and 24 of SpiderMonkey's; one of four parameters and six temporaries that passes four
arguments, 18 slots, about 26 and 34. Of the costlier shape, V8's main thread holds 85,914 slots in
Node and 85,608 in Chrome, a Worker's in Chrome 43,758, SpiderMonkey's shell 56,000 and a Worker's in
Firefox 56,177. So `cpstak` built ahead of time ran out of the stack at a budget of 74,719 on V8,
59,674 in SpiderMonkey's shell and between 35,000 and 40,000 in a Chrome Worker. It had run in the
shell only by 2%: its limit there was 67,069 before task 142, 65,029 after, and 59,674 at task 169.
In a Chrome Worker it had failed on 2026-11-24 already, and there any compiled recursion a few
thousand deep fails, `(count-up 100000)` included (`benchmarks/results/stack-measured-2026-11-30/`).

Measuring that is harder than recursing until the engine stops. A function that recurses a few
thousand deep is optimized partway down, after 400 calls in V8 and about 1,500 in SpiderMonkey,
concurrently, and its frames then shrink: one function's measure in a Chrome Worker ranged from
43,700 to 60,600 slots from one Worker to the next, where with optimization turned off it is 43,758,
and a budget made from the larger figure ran `cpstak` out of stack. A ring of 32 functions, none
called more than 261 times, measured 43,758 in every Worker, and 56,177 in every Worker in Firefox.
Each is written out separately, since both engines count a function's calls, and keep its optimized
code, by its place in the source.

*Consequence:* the budget is measured as the runtime loads: three quarters of the lesser depth of two
such rings, one narrow and one wide, and at most 65,536 (task 170).


---

**R191. An inliner of ours could add to V8's only what V8 cannot prove, the stack room and capture
checks, about 2% each: false for the library's higher-order procedures called with a `lambda`
written at the call, whose body placed in the procedure's loop gains up to 1.18x, and which V8 does
not do even where each call site has a loop of its own.**

R154 concluded it from V8 allowed to inline our large procedures, which gained `nboyer` 1.5% and cost
`deriv` 3% and `earley` 12%, and task 121 was demoted on it. Task 172 measured what an inliner of ours
would make of calls of `map`, `for-each`, SRFI 1's higher-order procedures and the list searches,
written as macros over each program's text so that one compiler compiled every variant: each call
the library procedure's loop placed at the call, the library's checks kept, and a `lambda` written at
the call placed in the loop, its body bound to the element, with no closure made and no call. Built
ahead of time and timed at equal counts, it gained `deriv` 1.18x, `sjscompiler` 1.14-1.16x, `peval`
1.08-1.12x and `lattice` 1.04-1.08x, against 1.02-1.05 for `fib`, whose builds were the same. V8
already had what it needed to do part of it itself: with a loop of each call site's own, whose call of
the procedure argument meets only that site's closures, and the `lambda` still made and called,
`deriv` gained 1.03x and `peval` 1.00x (`benchmarks/results/inline-ceiling-2026-11-30/`). What gains
is the closure not made and the call not made, which V8 does not do from a site's records; only
`sjscompiler`, whose library procedures are called from many places, gained half of its 1.14x from the
copies alone, as task 95 found for a program's own copy of its libraries.

What R154 measured still holds: V8 inlining our procedures into each other gains nothing, and over the
suite the library's procedures placed at their calls gain 1.035x, the searches 1.013x of it.

*Consequence:* 121's condition for reopening is met for one kind of procedure, the library's
higher-order procedures at calls with a `lambda`, on programs whose time is in them -- the compiler
itself among them -- and not for inlining in general. Whether to build it is open.


---

**R192. The JavaScriptCore regression on `fft` and `simplex` (0.89–0.91x between 2026-11-24 and
2026-11-29) was not caused by the inline float/vector checks in tasks 160, 162, 164, or 166: it was
caused by task 149 (`3fd39cd`) placing nested value-position loops inline, pushing `four1` past
JavaScriptCore's 10,000-byte `maximumInliningCallerBytecodeCost` and `simplex` past its 60,000-byte
`maximumFTLCandidateBytecodeCost`.**

Git bisection on JavaScriptCore (`~/.jsvu/bin/jsc`, `fft:65536:60`) showed `f0ce252` (just before
task 149) at `20.10 ms/iter` and `3fd39cd` (task 149) at `27.07 ms/iter` (`0.748x`, an immediate
25.7% drop); tasks 160 (`vector-ref` inline, `23.60 ms`) and 162 (`vector-set!` inline, `21.48 ms`)
had actually recovered most of task 149's loss rather than causing it.

`jsc --reportCompileTimes=true` exposed the mechanism: before `3fd39cd`, `loop4`+`loop5` in `fft`
compiled as its own function at 8,889 bytecode bytes (below JSC's 10,000-byte caller inlining limit),
allowing FTL to inline `$mul`/`$sub`/`$add`/`heldDouble`/`inexactReal` over boxed `Flonum(0.0)`
elements; after `3fd39cd`, placing all five loops inline inflated `four1` to 22,437 bytes, disabling
all FTL callee inlining in `four1`. Likewise `simplex` grew to 87,230 bytes, exceeding JSC's
60,000-byte FTL candidate limit and staying trapped in DFG.

Simply leaving nested value-position loops as closures regressed V8 (`0.934x`) due to closure
allocation and closure-context hops, and still left `loop4` at 13,374 bytes in JSC because of
duplicated `typeof` and `Number.isInteger` checks at every inline arithmetic and vector access site.
Lifting nested value-position loops to flat unit-level helpers taking their free variables and
parameters directly (no closure factory, no closure context, and no suspension protocol when pure),
combined with factoring `typeof x === 'number'` out once in `numeric-arithmetic` and using
`typeof i === 'number' && (i >>> 0) === i` in `vector-index-test`, kept `loop4` under 10,000 bytes
and beat both the base and the 2026-11-24 baseline across all three engines (`fft` JSC 1.228x vs
base / 1.084x vs 11-24, V8 1.012x, SM 1.054x; `simplex` JSC 1.538x vs base / 1.487x vs 11-24, V8
1.176x, SM 1.184x).

*Consequence:* inlining nested loops or expanding verbose guards inside hot callers carries a sharp
10,000-byte caller inlining cliff on JavaScriptCore (distinct from V8's callee inlining limit).
Value-position loops containing an inner placed loop are lifted as flat direct-parameter helpers
(`lifted` in `inline-loop?`), and inline guards should stay compact (task 171 / `P1.5`).

**R193. A closure the tier compiled did not run compiled however it was called: called as a method
from Scheme -- `(obj.m ...)` on a `define-class` instance, `js-invoke` of a Scheme procedure, a
`super` call -- it ran through the interpreter every time, and that was 65% of `dom-scene`'s time
once its property reads, writes and JavaScript calls were inline (`P3.1`).**

`runCompiled` (`src/core/interpreter/values.js`) makes a closure answer as its compiled procedure
for every entry but one: it replaces the raw entry (`SCHEME_RAW_CALL`) and the plain call goes to
the compiled procedure, but the method entry (`SCHEME_RAW_METHOD_CALL`), which `callSchemeMethod`
tries first, was left as the closure made it -- a `TailAppNode` of the closure run with
`runWithSentinel`. The interpreter then applied the closure, now compiled, so the answer was right
and the tier's counters showed the methods compiled; only a profile shows the run. A CPU profile of
`dom-scene` under the tier after `P3.1` put 65% of its samples under `runWithSentinel` beneath
`callSchemeMethod`, for `translate` and `step`, which compiled code calls through `R.invoke0` and
`R.invoke2`.

*Consequence:* a compiled closure's method calls are the next thing `dom-scene` measures (`P3.3`):
`callSchemeMethod` has to take a closure run compiled for the compiled procedure it is, as it already
takes one `markProcedure` made.

**R194. `event-loop` was not the measure of JavaScript calling Scheme procedures of 0-3 parameters
that the plan took it for: the two arrays each such call made were a third of what the call cost,
and `event-loop` spends almost none of its time on such calls.**

Taking the arguments as parameters of the wrapper's own (`P3.2`, `createCompiledProcedure` and
`createClosure` in `src/core/interpreter/values.js`) made a compiled procedure called from
JavaScript 1.47-1.84x faster a call (`run_codegen.js --only callbacks`, three arguments 70.7 ->
38.5 ns), and `event-loop` 1.02x. Its handlers are not what the plan's description of it says:
`on-move`, called most, is a `case-lambda` whose second clause has a rest parameter, so it is a
procedure with a rest parameter, which still takes its arguments as an array, and `on-score` spends
its time in `parameterize` and `guard`. What is left of a compiled call from JavaScript is
`Interpreter.callCompiledEntry`'s own bookkeeping (17% of the samples of the `callbacks` group), not
the arguments.

Also: the five wrappers share `callCompiledEntry`, and a procedure with a rest parameter called
after the fixed ones in the same process is 0.90x (`64.9 -> 72.1 ns`), though alone it is
unchanged (`607 -> 605 ns` ten calls). Neither an unfrozen empty array nor a packed array on the rest
path changed it.

*Consequence:* the next cost of a callback is `callCompiledEntry` -- its `try`/`catch`/`finally`,
the receiver, depth and innermost-run saves, `interpreterOf`'s walk to the root and `WeakMap` lookup
-- and a measure of callbacks has to say which kind of procedure it calls.

**R195. R193 put the methods run through the interpreter at 65% of `dom-scene`'s time; they were
91.5% of the benchmark's own run, and running them compiled took `dom-scene` from 67.3 to 11.6 ms
(5.8x) under the tier, not the 2.9x that 65% would allow.**

The 65% was of every sample of the profile, start-up included: loading and compiling the program and
restoring the prebuilt libraries, a third of a profile of a few hundred iterations. Of the samples
beneath `run-host-benchmark` itself, 91.5% were beneath `callSchemeMethod`, in a CPU profile of 400
iterations at `32e68cc` (71.8% of all its samples). `callSchemeMethod` now
takes a compiled procedure -- a closure the tier compiled, or one compiled code made -- to
`Interpreter.callCompiledEntry`, its value left a Scheme value (`P3.3`); `run_codegen.js --only
methods`, compiled: a method reading a field 424.1 -> 35.3 ns, a method calling another on `this`
twice 1,464 -> 115 ns, a `super` call 921 -> 77 ns.

*Consequence:* a share of a profile is a share of the benchmark only when start-up is left out of
it; the profile of a host benchmark is read beneath its entry procedure.

**R196. A recursion through `define-class` methods did not go as deep as memory allows in either
tier: called through JavaScript's property, each call nests on the JavaScript stack, and it filled
below 1,000 levels interpreted and with the tier; running the methods compiled takes it past 1,000,
not past 10,000.**

A recursion inside a method moves its frames to the heap as any compiled recursion does
(`tests/tiers/class_method_tests.scm`, 100,000 deep). One through the methods themselves, `(this.m
...)` calling `m`, does not: each call is `js-invoke`'s, or `R.invoke1`'s in compiled code, and
JavaScript calling Scheme. Interpreted, each is a run of the interpreter nested in the last, which
filled the stack before 1,000 levels. Compiled, each is `callCompiledEntry`, which opens a segment
with the whole room (`openCompiledSegment(false)` sets `room` to `limit`), as if the JavaScript stack
beneath it were empty; so no level ever runs out of room, nothing moves to the heap, and the stack
fills between 1,000 and 10,000 levels. The same holds for any recursion that goes through
JavaScript calling compiled code -- a compiled callback that calls JavaScript that calls it back.

Filling the stack there also found a run of the interpreter that counted itself in progress
(`Interpreter.depth`) before calls that can fill it, outside the `try` whose `finally` counts it
out, and set the count back after calls in that `finally`: a stack filled at one of them left the
run counted forever, and a `guard`'s continuation taken later escaped every run. Both are ordered
now so that the count changes only by assignment next to the `try`.

*Consequence:* the room of a segment opened beneath JavaScript says nothing about the JavaScript
stack. Compiled code calling a compiled method as a Scheme call -- the receiver passed, the call made
by the call protocol, not through JavaScript -- would let a recursion through methods move its frames
as any other does; that is the rest of `P3.3`.

**R197. A driver's jump to one of its continuations was thought never to reach a run of the
interpreter -- it is thrown only where compiled code runs with no run between it and the driver
(`jumpIfDriving`) -- but `Interpreter.callCompiledEntry` handed every exception of the compiled code
it called to a run, the jump included; and an error of JavaScript's thrown on through runs nested in
each other was reported by every one.**

With `define-class` methods running compiled (`P3.3`), a `guard` in compiled code around a compiled
method that raises is caught by a jump: the guard's handler takes its continuation, made by the
driver beneath, while the method runs on `callCompiledEntry`, which opens no run. The jump left the
method as an exception, `callCompiledEntry` gave it to a run to rethrow there, and the run took it
for an error of the code's: it logged it ("Native JavaScript error caught in interpreter: NativeJump"),
once for each of the 50 such calls in `tests/tiers/class_method_tests.scm`, and with a handler of the
run's own in force it would have raised it as an error. `callCompiledEntry` now throws a jump on
past (`isNativeJump`), as JavaScript between the driver and the jump does. And a recursion through
methods that fills JavaScript's stack, interpreted, passes the `RangeError` through as many runs as
it has levels, each of which logged it: 4,373 lines in the same file. A run now reports an error
only if no run nested in it has (`firstReport`); the suite's log went from 4,401 such lines to 32.

*Consequence:* what a boundary between JavaScript and compiled code does with an exception has to
tell the control signals that only pass through it -- a driver's jump -- from errors, as the drivers
themselves do.

**R198. A procedure whose frames move to the heap as it is entered was thought to need only itself
and its arguments to be called again where the move ends (`flush`, `beginFlush`); a compiled method
also needs its receiver, and called again without it read another's.**

Compiled code now calls a compiled `define-class` method directly, the receiver set as dynamic state
around the call (`R.invoke0` and the rest), so that a recursion through methods takes its frames
from the caller's room and moves them to the heap as one through procedures does (`P3.3`, after
R196). A method entered with no room left moves before it has read `this`, and the run or driver
that finishes the move calls it again from an empty stack -- where the receiver was the run's own,
the outermost method's. A recursion through 100,000 linked objects, each `(this.next.total)`, then
called the first object's method at every level after the first move, and recursed until the heap
was spent. `flush` now records a procedure entered with a receiver as one that sets it back as it is
called (`withReceiver` in src/compiler/runtime.js); the recursion answers 5000050000
(`tests/tiers/class_method_tests.scm`).

*Consequence:* what a call made again after a move needs is everything the call was made with that
the callee reads, the dynamic state it is entered with included, not just what is passed.

**R199. A branch a helper's common path never takes was thought to cost that path nothing.**

`R.invoke2` calls a JavaScript method compiled code names, `(o.m a b)`. With compiled methods called
directly (`P3.3`), its test for a method that takes Scheme values gained the dozen lines that call a
compiled one, and the call of a plain JavaScript method of two arguments went from 10.6 to 12.1 ns
(`run_codegen.js`'s `interop` group, two runs each, every run of the change at 12.1), though no
JavaScript method takes that branch. Moved to a function of its own (`schemeInvoke2`), the call took
11.0. The method calls themselves were unchanged by the move (a method reading a field 10.9 ns
either way).

*Consequence:* a helper on a hot path keeps its rare case out of its own body, as a call.

**R200. The plan's §C3.1 took a record type the compiler cannot see as it compiles -- one made
inside a procedure, or any built ahead of time -- for a bottleneck that compiled code making and
reading the records inline would remove, after R158's 60% of `gcbench`. Since R158 made each record
type's procedures from text, calling them is the fastest way to make a record that was measured, and
making them inline is the slowest.**

`gcbench` compiled up front (`run_r7rs.js --profile full`), two runs each of side-by-side copies:
1.21 s as written, its record type made inside the procedure, so that compiled code calls its
procedures; 1.69 s with the record type moved to the top level, where compiled code makes, reads and
writes its records inline ("Records" in emit.scm); 1.32 s at the top level with nothing inline, the
rest the cost of reading globals. With each kind inlined alone, the constructor is the whole of the
difference, 1.32 -> 1.68 s, the accessor and the modifier 1.36 each. Making the record inline by
passing the fields to the record type's class, so that its constructor sets them (1.67 s), or by
calling the constructor directly once its key is checked (1.73 s), is as slow as setting them after
(1.69 s); the call the emitter makes of any procedure is not (1.40 s). Built ahead of time, where R158
had found 60%, `gcbench` takes 1,235 ms against 1,203 ms under the tier. Elsewhere inlining is
neutral: `sjscompiler` 40-41 ms and `modular-adt` 79-81 ms with every kind inlined, none, or all but
the constructor. In `run_codegen.js` the record type's procedures cost 0 to 2.5 ns a call more than
inline code (`records`, `local records`). What makes the inline constructor slow in `gcbench` was not
found; the constructor's properties are fast.

*Consequence:* §C3.1 is not built: a record type made inside a procedure keeps its procedures, called,
and `P3.3` closes without it. Should a program with a record type at the top level allocate as
`gcbench` does, the inline constructor is the first thing to measure.

**R201. The plan's §C5 put SRFI 125's cost in the rest lists of `hash-table-ref/default` and
`hash-table-set!` and in tables with `eq?`, symbol and string keys. Both procedures already had
fixed arities and those tables native stores; the cost was in tables of any other equality, where a
lookup through the default comparator took 629 ns and one through `equal?` 330.**

`run_codegen.js --only "hash tables"`, compiled, at `03e4dd8`: `eq?` 31 ns a lookup, `string=?`
43, against 330 for a three-element list in an `equal?` table, 629 in a default comparator's and 132
for a symbol in an `equal?` table holding only symbols. Profiled, the default comparator's equality
ranked both values (`type-rank`) and then ordered them (`default-compare`), each symbol in a key by
`string<?` and `string=?` on its name; `default-hash` took a rest argument, and its recursion and
`combine` were calls, `combine` alone a fifth of an `equal?` lookup. An `equal?` table of symbols
hashed each one's name, where an `eqv?` table compares it as it is.

*Consequence:* the fast paths are where the time was: an equality that walks values rather than
ordering them, a hash without a rest argument or calls for atoms, and `equal?` tables kept native
until a key with parts arrives (`P3.4`).

**R202. The plan's §C4 took native JavaScript `async` functions, emitted where no continuation
crosses a wait, for the fast path of a general `async-lambda`. Measured once `async-lambda` was
general, the cost of a call was elsewhere: about 700 ns of the 870 a call costs before it waits is
the `guard` that turns a raise into a rejected promise, which an `async` function would need too.
A wait costs 145-215 ns, where an `await` in an `async` function costs 53.**

`run_codegen.js --only async`, compiled, ns a call with its promise waited for, two runs: no wait
868/886, one wait 903/938, two 1,059/1,082 against 270/282 for the same two written with
`js-promise-then`, five 1,761/1,731, ten in a named `let` 2,335/2,342. A `guard` alone, in a
procedure timed the same way, 695 ns; `call/cc` alone 508. In plain JavaScript, an `async` function
awaiting five times took 265 ns and five nested `then` callbacks 425. So emitting `async` could save
at most 100-160 ns a wait, less the entry into compiled code that the code after an `await` would
still make, from a microtask, as a reaction does. And it would leave the `guard`: without one, a
handler that `with-exception-handler` installs around the call would be called for a raise inside
the body, and a raise would leave the caller rather than reject the promise.

*Consequence:* native `async` is not built, and `P3.4` closes on the Scheme transform onto promises.
The lever on `async-lambda` is a cheaper compiled `guard`, which `P6.2` covers.

**R203. `callSchemeProcedure`'s comment said that, values aside, it does what a procedure's plain
call does. For a compiled procedure it did not: it built an expression and started a run of the
interpreter every call, where the plain call enters the compiled code and starts a run only if the
code needs one -- about 400 ns more a call.**

`run_codegen.js --only async`, compiled, where every wait's reaction is called through it: the
baseline, which calls through it a procedure returning 1 and waits for that, 510 -> 98 ns once it entered compiled code
as the plain call does; two waits 1,640 -> 1,059, five 3,424 -> 1,761, ten in a named `let` 6,267 ->
2,335. The evaluator's hooks into the tier, the expander and the library system call Scheme through
it too.

*Consequence:* given a compiled procedure and as many arguments as it has parameters, it now calls
`callCompiledEntry`, as the plain call does.

**R204. The emitter names a JavaScript function's locals by their symbols, which was taken to be
safe because the expander renames every binding apart. It does not rename internal definitions:
two bodies of one procedure that defined the same name, such as the procedure's own and that of a
`(let () ...)` inside it, which is placed in the same JavaScript function, shared one variable, and
the inner definition's value replaced the outer's. The tier gave wrong answers.**

`tests/tiers/internal_definition_tests.scm` against `156c2d3`'s compiler: interpreted, every test
passed. With the tier, "a helper defined again inside" -- `(define (step i) (* i 2))` in a procedure
and `(define (step i) (+ i 100))` in a `(let () ...)` inside it -- gave `(105 105)` for `(105 10)`,
and "a loop defined again inside" 140 for 77. Neither the expander's renaming (`_$` and an id) nor
the emitter's naming checked for it, and no test defined one name in two bodies of one procedure.

*Consequence:* a body that defines a name another body of the procedure defined first renames its
own definition, to the name with `_$0` and a number after it, a shape the expander's renaming never
makes (`definition-renames!` in `src/compiler/ir.scm`, `P4.1`).

**R205. The plan's §D1 named `nboyer`, `sboyer` and `earley` as programs that boxed internal
definitions pay for. Removing those boxes bought `nboyer` and `sboyer` little, and `earley` has none
that P4.1 removes.**

Built ahead of time, `earley`'s code is byte for byte the same with P4.1's compiler and with
`156c2d3`'s. `nboyer`'s reads of a box (`[0]` in its code) fall from 336 to 220 and `sboyer`'s from
342 to 220, a third of them, all in the programs' own procedures; one-element arrays made, 76 to 34
and 78 to 34. Under the tier, paired A-B, `nboyer` gained 1.03x and 1.01x, `sboyer` 1.06x and
1.04x, `earley`, unchanged, 1.05x and 1.04x -- what moved for `earley` is the compiling, which the
tier's time includes, or noise (load 3-6 during those runs). Where P4.1 does pay is where a box
stood in the way of a form the compiler already makes fast: a loop defined inside, now placed
inline as a named `let`'s is, 424 -> 54.5 ns for a loop of 100; a procedure passed on, 23.0 ->
12.4 ns; and in the task preset `lattice` 1.17x, `quicksort` 1.11x, `parsing` and `slatex` 1.10x.
`values-pipeline`, also named, is level in time, 41.9 -> 41.1 ms, its heap 1.7 MB -> 1.0 MB: its
loop's looping call is inside a `let-values` consumer, so the loop is not placed (`P4.2`).

*Consequence:* a box read is cheap in V8; a box costs where it hides a procedure from the
lowering. P4.1's targets were the loops and closures, not the boxes as such.

*Annotation:* the heap figures for `values-pipeline` above are `run_modern.js`'s `heap(tier)`
column, which does not measure allocation (R206).

**R206. `run_modern.js`'s `heap(tier)` column was read as what a program keeps or allocates under the
tier (R205: `values-pipeline`'s "heap 1.7 MB -> 1.0 MB"). It is the growth of the used heap over the
last timed run, measured after a collection before the run and none after, so it counts whatever the
young generation holds when the run ends: it says when the last scavenge happened as much as what was
allocated.**

P4.2 made `values-pipeline` 3.6x faster under the tier by allocating less, and its column went from
1.0 MB to 10.9 MB. Counted with `--trace-gc`, as what the scavenges of a run of 400,000 steps freed less
what a run of none freed, the program allocated 2,382 MB before P4.2 (149 scavenges) and 414 MB after
(26): the faster run had ended before its young generation was next collected, so the column showed
nearly everything it had allocated, where the slower one's showed what came after its last scavenge.

*Consequence:* the column is not evidence of allocation either way; allocation is counted from
`--trace-gc`, at two sizes, so that start-up's share cancels.

**R207. `case-lambda` was taken to be slow because of how it dispatches: its arguments taken as a rest
list and the clauses chosen by testing it, so a form of its own, a `switch` on `arguments.length` with
an entry for each arity, was to skip the parsing (P4.3). The dispatch costs 0.8 ns a call. What a
two-clause `case-lambda` of constants lost against fixed arity, 22.4 ns a pair of calls against 11.4,
was V8's inlining: its function, 1,732 bytes of bytecode, is over the 460 V8 inlines.**

Written by hand as one `switch` on `arguments.length`, the pair took 12.8 ns. With V8's inlining limits
raised (`--max-inlined-bytecode-size=3000 --max-inlined-bytecode-size-cumulative=20000`) the generated
code took 13.0, and with inlining off (`--max-inlined-bytecode-size=0`) the generated code took 22.4 and
the hand-written 20.8, fixed arity 20.2. Replacing the rest parameter with the `arguments` object
changed nothing (22.4). The `case-lambda`s the shipped libraries call often -- SRFI 125's
`hash-table-ref`, `vector_lib`'s unfolds, `string_lib`'s searches -- have clauses that check their
arguments and call on, too large to be inlined whichever way they dispatch. The one small one,
`comparator.scm`'s `default-hash`, written instead as a lambda taking an ignored rest parameter,
took a lookup through the default comparator from 291/299 ns to 289/287 (`run_codegen.js --only "hash
tables"`, B C C B): what it saves is lost in the 290 ns.

*Consequence:* a `case-lambda` form gains only where the whole procedure is small enough for V8 to
inline; elsewhere the dispatch is under a nanosecond, and entries for each arity would save less.

**R208. `symbolic-rewriter`, in `run_modern.js`'s modern-scheme suite, was taken to measure `match`,
`quasiquote`, literal `equal?` and `member`, and `guard` around a rewrite. Every iteration it ran
raised an unbound-variable error, which its `guard` caught: two of `simplify-expr`'s clauses test the
variables a catamorphism binds, `,(a)` and `,(b)`, in the clause's guard, and SRFI 241 binds those
only after the guard has passed, so the guard read a global `a` that does not exist.**

Profiled under the tier, 34% of its time was making the error object and 23% the failed lookup; its
checksum was the number of iterations, each answering the `guard`'s 1. Our `match` binds as SRFI 241
says ("Specification", the semantics of a clause: the guards are evaluated in the environment
extended by the pattern variables, the catamorphisms invoked and their variables bound after), and
the benchmark was written that way from the start. With the tests moved into the clauses' bodies it
rewrites what it builds: checksum 111,175 for 1,200 iterations. At 6,000 iterations, the median of
nine runs, it takes 17.5 ms under the tier and 1,662 ms interpreted (95x), where raising and catching
took 122.7 and 601 (4.9x).

*Consequence:* every figure for `symbolic-rewriter` before this one measured raising and catching an
error: P1.4's 4.03x (133.4 -> 33.1 ms) among them, which measured compiling `guard`, and every
modern-scheme class figure that includes it.

**R209. The plan's §D4 took what `match` cost to be the tests its clauses repeat, and proposed
compiling patterns to decision trees (Maranget 2008), which make each test once. The tests were not
the cost. A clause that failed went on to the next through a thunk of the clauses after it, which
compiled code made as a closure every time the clause was tried and called as a tail call at every
failure: the closures were.**

Measured first on `symbolic-rewriter` (6,000 iterations, the median of nine, under the tier), its two
`match`es written three ways: as SRFI 241 expanded them, 17.5-17.8 ms; by hand as decision trees, each
test of a value made once, 14.2-15.8; by hand as the same clauses tested one after another, in order,
with no closures, 12.9-15.1. The tree was no faster than the chain: what the chain repeats there is a
symbol compared at the head of a short list, a few nanoseconds a clause. Built as the chain -- each
clause a loop entered once, its failures a call of the loop, which the compiler places inside the
procedure as a jump -- with `quasiquote`'s sharing and the literal comparisons beside it,
`symbolic-rewriter` took 10.98-11.15 ms (P4.4), and `run_codegen.js`'s match reaching its third clause
26.2 ns -> 7.1.

*Consequence:* a decision tree waits for a program whose clauses share tests dearer than these; a
`match` compiles to the chain.

**R210. The plan's §D5 took the liveness sets of a procedure with more than 53 locals, which are
`BigInt`s, to be a cost of compiling the large procedures macros generate, and proposed vectors of
30-bit fixnums in their place. They cost nothing worth replacing.**

Compiling the shipped libraries, 409 analyses pass 53 locals, and liveness as a whole is 174 ms of
the 1,197 ms code generation takes. Profiled over a build of 2.7 s, the `BigInt` operations those
sets use -- `%bitwise-ior`, `%arithmetic-shift`, `bitSet2` and `bitIor2` in `bitwise.js` -- take
11 ms of self time between them. The rest of liveness is the analysis's own Scheme, walking
statements and blocks, which vectors would make no cheaper and longer.

*Consequence:* a set stays an integer, a fixnum or a `BigInt` as its size needs.

**R211. The plan's §D5 took what expanding cost at scale to be the expander's environment, a frame
for each local, which made looking a name up linear in the locals around it and expanding a
procedure quadratic, and proposed a frame for each contour, hashed above 12 bindings. The frames
were a constant factor, and most of what expanding cost was `syntax-rules`.**

Expanding the canonical programs' forms took 110.5 ms. A procedure's locals sharing one frame
(`env-extend`) made it 1.10x faster; `syntax-rules` clauses compiled at their first use, where
each use had matched and transcribed the pattern and template as data, made the two together
1.33x (83.2 ms), and macros alone were 43% of the profile before. Growth with the number of locals
is less but not gone: a lambda of 512 parameters 5.5 -> 3.1 us a variable (0.96 at 8), a body of
512 definitions 25 -> 8.0, because a lookup still searches a list, now of the procedure's locals
rather than of frames. A `let*` of 512 bindings is 260 -> 177 us a variable, and what is left there
is `let*` itself, a `syntax-rules` macro that matches and rebuilds the bindings after the first
at every level, and the empty macro table each level's body makes, which a keyword's lookup
passes. Hashing a frame was not built: a frame is copied, never changed, when a binding is added to
it, since whoever holds the frame before must not see the binding, so a hash would have to be
copied with it, or be a persistent map; and below 128 locals the search costs about what it did
at 8.

*Consequence:* the frames and compiled clauses are built (P4.5); a `let*` written as a core form,
and macro tables made only where a body defines a macro, are what a program of very deep `let*`s
would need.

**R212. P1.1 took reading a global as `(C ? C.v : G())`, `C` starting `null`, to cost calls
through globals nothing -- "`later cells` neutral, 24.2 -> 23.9 ns" -- and it made them 1.08-1.42
times slower. The first fix tried, `(C ?? G()).v`, which reads `C` once, was taken to be the read
before P1.1 with its trap closed, and a chain of tail calls ran 1.18 times slower with it.**

The eighth stocktake found ours compiled 0.96-0.98 of its 2026-11-29 time in calls and fixnums,
where every other class was faster. Bisected in copies of the tree at eleven commits, each compiled
up front and timed in turns, it was P1.1 (`09db0ad`) alone: `takl` 0.77 -> 1.10 s for 400
iterations, `puzzle` 1.27x, `fib` 1.14x, `tak` 1.08x, each commit before and after level with its
neighbours. P1.1's record has `later cells` at 24.2 ns before it; at its parent, `6c00dcc`, the
group measures 15.1-15.2, and 23.8 at P1.1, so the figure it was compared with was not its parent's.

`(C ?? G()).v`, `G` answering the cell, brought `later cells` to 14.9 and `fib` and `puzzle` level
with `6c00dcc` up front, but not `takl`, 0.821 s against 0.769, nor `run_codegen.js`'s ten tail
calls, 101.8 ns against 86.9 (121.5 at P1.1). Every commit from P1.1 to P4.5 measures 121-124 there,
so the rest was the read itself. The read before P1.1, `(C.v ?? G())` with `C` starting as the
frozen `R.UNRESOLVED`, with `G` finding the cell only while `C` is still that, measures 86.4 and
`takl` 0.768: level with `6c00dcc` on everything timed, and a global holding `'()` 1.6 ns a read
where P1.1's trap was 12.5. Why V8 compiles the two forms differently was not found.

*Consequence:* a change to how a global is read is timed against its parent commit, in copies side
by side, on `run_codegen.js`'s `tail-calls` and `later cells` and on `takl` up front, and not
against a figure recorded earlier. Reads are `(C.v ?? G())` again (179).

**R213. The compiler's image was taken to hold every procedure the compiler runs: the build leaves
out only what no export reaches, and only the compiler's Scheme tests, which call internal procedures
directly, were thought to run such a one interpreted. A procedure reached only through a table the
library builds as it loads is reached by no export, and the compiler itself ran 42 of them
interpreted.**

P5.1's first timing had the tier 3% slower on the canonical programs, and a profile of its compiling
(`--cpu-prof`) showed compiler procedures running in the interpreter that the image should have held.
The same was true before P5.1: at `fab9853`, 42 procedures of `inline.scm` -- the builders and tests
its expansion tables name, `numeric-arithmetic`, `held-double-test`, `vector-index-test`,
`property-name`, `bitwise-binary` and P4.4's `literal-equal` and `literal-membership` among them --
were not in `compiled_compiler.js`, 487 procedures where 529 are reachable, and every expansion the
compiler made called them interpreted. The build now reaches them from the globals named by the
library's top-level forms other than procedure definitions (`data-references` in
`scripts/generate_compiled_compiler.scm`). With them in, at `fab9853`, in copies side by side:
`run_tier.js --set all` canonical 1.035x, page 1.031x, corpus 1.029x, tests level; the canonical
programs' compiling 1,850 -> 1,747 ms; self-host 68.3-69.8 -> 66.3 ms.

*Consequence:* a procedure a table names is compiled into the image. A lambda written in the table's
own form is not: the image runs that form through the interpreter as it loads, so the closure it makes
is interpreted -- 159 in `inline.scm`'s tables, called at every expansion (180). Nothing tests that the
image holds what the compiler calls; the build's report of what it left out, 3 procedures now, none of
them called by the compiler, is the check.

**R214. P5.2's gate (§E2) took inlining procedures of up to 15 nodes across libraries to be what
`modular-adt` needs, the modern program furthest from the native compilers. Its calls of its small
procedures cost it nothing measurable: with them written in by hand it ran as fast as written.**

Built ahead of time at `b476025`, alternating runs: `modular-adt` as written 0.768-0.772 s, and with
`vec2-sub`, `vec2-norm2` and `vec2-dot` -- the small procedures that `shape-contains?` and
`scene-query-score` call -- written in where they are called, 0.765-0.768 s. The suite's copy of the
program holds its three libraries' definitions in one program, so what crossing a library would
add, it is this. R200 found the same of its records' procedures made inline. The inliner P5.2 built,
within a unit, gains it 1.05x built ahead of time and 1.01x up front; with its budget at twenty
forms rather than eight it ran 0.93 times as fast up front.

*Consequence:* no summaries across libraries and no copying in the prebuilt library tables, where an
exported macro can expand to a `set!` of the library's variable in code the library never sees. What
does gain from copying small procedures is a program's own accessors in its inner loops: `simplex`
1.70x, `compiler` 1.30x, `maze` 1.21x built ahead of time.

**R215. P5.3's design (§E3) held that a call site's tests of what its callee answered with could go
only where an effect analysis proved them needless -- "stack overflow returns `$UNWIND`, not
`TailCall`", so a procedure whose tail paths make no trampolined call could be called without the
`TailCall` loop -- and that what they cost was the call site's size, which an unchecked entry and
fewer statements would shrink. Both were false.**

A tail call to another procedure made when the stack has no room left returns a `TailCall`
(`R.tailCall`), and so does one to a primitive, so the analysis's first bit would have held only of
procedures whose tail calls all loop back to themselves. And the cost was the tests, not the code they
make: removing both from 27 canonical programs built ahead of time at `290a80d`, unsoundly, ran them
1.107x as fast (`list` 1.12x, `fixnum` 1.14x, `call` 1.09x); moving the loop out of line, to a
helper called only when the value is a `TailCall`, 1.004x; that and no unwind test, 1.025x; a
pending call signalled by a sentinel compared with `===` rather than by `instanceof`, 1.03x. A call
site meets values of every type, and V8 keeps the `instanceof` and the `===` in their general form
there.

*Consequence:* what a callee answered with is recorded where it is made, a boolean on the stack's
record that every producer of a pending call or of the unwind sentinel sets, and a call site tests
that once (*What a call answers with* in `compiler_design.md`): 1.092x of the ceiling's 1.107x as a
prototype, 1.074x as built, at every call site whatever the callee. No effect analysis and no
unchecked entry were built.

**R216. The plan's §F1 took `parsing`'s lexer, states written as procedures that call one another in
tail position, to be what contification would gain on, and its gate named `symbolic-rewriter` as the
second program to show the gain. Neither had it to gain.**

Built ahead of time at `86a5785`, the 31 of `parsing.scm`'s 42 states that call one another
(`state0`..`state30`; `state31` is never called, and the other ten only accept a token) were merged by
hand, unsoundly, into one function whose `for (;;) switch (state)` takes each of their 42 tail calls
of one another as a jump, the other states' closures no longer made. It ran level: 0.749 s against
0.750 (`R7RS_COUNT=300`, the median of two rounds of A-B-B-A), and a jump made to throw showed the
merged code was what ran. The states are made once for each string parsed, a whole file, not for each
token, so there was no allocation to remove, and their calls of one another already went through a
call site's direct path. In a profile the states are about 10% of the time; `scanchar` (19%) and
`consumechar` (17%) are most of it, two small procedures that read and write the parser's assigned
variables, each held in a one-element array, and make a character object at every `string-ref`; and
`char-whitespace?`, which the states ask of each character, tested it with a Unicode regular
expression on a string made from it (7%).

`symbolic-rewriter` has no procedures that call one another in tail position. Its `match`es' failures
have been jumps since P4.4 (R209), and the procedure a `match` with catamorphisms makes
(`match_loop_1`, a third of the time) calls itself for each catamorphism, not in tail position, so it
is not one to merge; `simplify-expr`, which makes it and `recur` at each call, is 4% of the time.

*Consequence:* P6.1 is not built: no dominator analysis and no `contify.scm`. `inline-loop?` stays what
makes a `letrec`'s loop a jump. The character predicates answer an ASCII character from its code
(`parsing` 1.075x built ahead). What is left of `parsing`'s distance from plain JavaScript, 4.4x, is in
its small procedures over shared assigned variables and in the safe primitives, not in the calls
between its states.

**R217. The plan's §F2 took an escape-only continuation to cost nothing once `call/cc` was a native
`try`/`catch` and `(k v)` a `throw` of a token, "zero frame reification, zero twin resume". A
`throw` is the cost: V8 charges 170-900 ns for each in plain JavaScript, by its own compilation
state, and about 4.3 µs in compiled Scheme, so the design made the programs it was for slower.**

`fibc` built ahead at `c54ed5f`, each `call/cc` of `fibc`'s direct function made by hand a `try`
around its receiver's body and `k` a function that throws itself, gave the right answer in 3.76 s
against 0.47 at `R7RS_COUNT=50`, 8x slower. Every one of its escapes is taken, 21,890 an iteration, and
a throw caught one frame up cost 840 ns for the first 200,000 and 4,280 ns from then on, whatever V8
tier ran it (`--no-opt` too), with the heap steady and the stack 30 frames deep throughout. The same
`fibc` written in plain JavaScript had the step as well, 325 ns then 790; a throw out of a flat loop,
about 200 ns, did not. Today's capture, a frame saved for each compiled frame and the continuation
taken by a driver's own jump, costs about 460 ns an escape on `fibc`. What a `try` does make cheap is
an escape not taken: 4 ns, where a `guard` whose body returns costs 250 ns entered at a loop and
1,126 ns entered 20 calls deep, against 133 with no guard (`run_codegen.js --only guard`), since a
capture saves every frame beneath it whether or not `k` is called.

An escape need not throw. Returning the unwind sentinel with `k`'s value recorded aside, through the
test of the stack's record every call site already makes (R215), and taking it at the call site in
`k`'s region that made the call, saves no frame and resumes nothing: by hand, `fibc` 0.033 s against
0.474 (14x), and `ctak`, all four of its `call/cc`s so made, 0.059 against 1.045 (18x), both right.

*Consequence:* P6.2 is escape by return, not by `throw` (§F2 rewritten): a region's frame holds its
continuation's token, a call site in the region takes an unwind meant for it, a frame above passes
one on without saving itself, and one saved to the heap by a capture or a move is found from its
token. A `call/cc` in tail position whose receiver's body ends in a call stays a capture, since a
region there would keep a frame that Scheme's tail call releases.

**R218. P6.2's design (§F2, as written at `a4ed34c`) took the interpreter to keep winds and handlers
as frames on its stack, and compiled code's `dynamic-wind` and `with-exception-handler` to be control
primitives it runs in a nested run, so that an escape under the interpreter would leave its extents
by dropping a run's frames, as invoking a continuation does. Since P1.4 (`45835f5`, 2026-12-03) both
are Scheme over the lists the runtime keeps (`windList`, `handlerList` in `unwind.js`) in every
configuration; two comments in `unwind.js` still said otherwise, and the design was read from them.**

An escape therefore goes back to its region's winds and handlers itself, under the interpreter as in
a program built ahead: where extents were entered since the region was, the escape procedure calls
`leave-extents` (`handlers.scm`), which runs their after-thunks and calls the escape again. The
interpreter has no part in leaving extents, and a run an escape passes through has only to find the
region among its frames or pass the escape on.

*Consequence:* one mechanism for every configuration; the two comments are corrected.

**R219. R217's ceiling had `ctak` 18x faster by escape by return, with all four of its `call/cc`s made
regions by hand. Built, `ctak` is 2.44x: P6.2's own rule keeps a site in tail position whose receiver
ends in a call a capture, and each `ctak-aux` that does not return at once has one, as `ctak` itself
does.**

R7RS has `call/cc` call its receiver in tail position, so `(call/cc (lambda (k) (ctak-aux k ...)))`,
in tail position in `ctak-aux`, must release `ctak-aux`'s frame before calling it again; a region
there keeps it, and a loop through such a site would grow without bound. The hand ceiling ignored
that. Built ahead at A-B-B-A, `ctak` 21.15 -> 8.68 ms an iteration, the three sites in argument
position regions and the one in tail position a capture; `fibc`, none of whose sites is in tail
position, 9.29 -> 0.94 (9.84x, against the ceiling's 14x, the difference not measured apart). The same
rule keeps `run_codegen.js`'s `escape-from`, `(call/cc (lambda (k) (dive k n)))`, a capture, 1,036 ns
an escape before and after, though `dive` never calls `escape-from` and the frame kept would be one.

*Consequence:* the rule is right where the receiver's tail call can lead back to the site, as
`ctak-aux`'s does; where it is a call of a procedure of the unit's that cannot, a region keeps a
bounded frame. That refinement is task 184; `ctak` stays where it is.

**R220. The plan's §F3 held that tail-filling list builders (TRMC) could keep every one of task 176's
tests of `map` re-entered "at zero fast-path cost", by copying the list built so far only when a saved
frame resumes; that they would gain on `nboyer`, `compiler` and `map`; and that `cpstak` would gain
from passing a trampolined call's arguments in registers rather than allocating a `TailCall`. The
first two were false, and so was the third's premise.**

A copy made when a saved frame resumes copies the list built so far as it stands then. Task 176's test
"a list returned and then changed is not what a second return builds on" changes the first return's
list with `set-car!` and then re-enters the `map`; the copy carries the change into the second return.
Only a copy made when the frame is saved gives the second return the values computed the first time:
work at every capture or move of the frame, and a saved frame the emitter does not make. The
reversing `map` (tasks 173 and 176) needs none of that, since nothing it holds is ever handed out.

The ceilings, built ahead of time at `0f4ab61`: `nboyer` with `rewrite-args` and `apply-subst-lst`
filling tails by hand, unsoundly, 1.016x (`2.226 -> 2.190 s` at `R7RS_COUNT=20`); `compiler`'s
`merge` and `split` do not appear in its profile, and `map` is 0.6% of its time. `map` itself does
gain: filling tails rather than reversing, 10.0 -> 7.0 ns an element over three elements, 6.1 -> 4.1
over 1,000, 11.4 -> 5.45 over 100,000. A program given its own `map` of one list, filling tails
against reversing: `deriv` 1.17x (`1.844 -> 1.574 s`), `peval` 1.03x, `matrix` 1.01x, `dynamic`
level.

`cpstak` makes 6,600 pending calls in 300 iterations, 22 an iteration, where an iteration makes
63,609 calls of its `tak` alone: a tail call with room on the stack is made directly, and the
trampoline is reached only when the stack is out of room. Registers would save 22 allocations an
iteration.

The closures' marks, the third part of §F3, measured: a nested closure made as a plain function
expression rather than named through an object literal, level (`cpstak` 1.790 -> 1.782 s); and not
storing `$RAW` on nested closures, by hand, `cpstak` 1.091x and `graphs` 1.033x, but `quicksort`
0.923x, `primes` 0.936x, `earley` 0.938x and `nqueens` 0.950x, the geometric mean over 24 programs
0.992x. A call site reads `$RAW` first, and finds none on such a closure at every call of one; that
cost was not measured apart.

*Consequence:* P6.3 is not built: no `trmc.scm`, no trampoline registers, closures marked as before.
Whether `map` may build its list by filling tails under R7RS's own guarantee alone -- that earlier
returns are not changed, which a copy made at resume keeps -- rather than task 176's stronger one is
a question for the project, not the compiler: `deriv`'s 1.17x is what it would buy.

**R221. The plan's §F4 took `ray`'s floats' cost to be their boxes -- its spheres' centres and its eye
are integral inexacts, held as `Flonum`s, on which every inline expansion missed -- so that holding its
values as raw doubles across its helpers would reach the ceiling. Raw doubles alone reached 3.0x of the
ceiling's 4.9x; most of the rest was reading each value once.**

The ceiling, built ahead of time at `958b2be` with `R7RS_COUNT=10`: `sphere-intersect` alone written
by hand on raw doubles, with `minroot` and `make-point` written into it, `ray` `0.885 -> 0.179 s`. P6.4's entries on raw doubles, each value
raw but each read where `cp0`'s copies wrote it, ran it in 0.292 s, 3.0x. `sphere-intersect` writes
`(- (point-x pt) (point-x c))` twice, once in the product with the ray and once squared, and reads
`(point-x pt)` a third time for the point it answers; each copy of `point-x` is a read of a vector,
which in an entry is a test of its shape, the read, and a test of the element's type
(`R.rawDouble`), and V8 did not merge the copies. Reading each once, by hand, 0.203 s; the ceiling's
own body placed in our entry, 0.191 s, the rest the entry's head and its call of `minroot`'s.

*Consequence:* an entry computes an expression once in its scope, since nothing in it has an effect
and no local it binds is assigned (`raw-shared!` in `raw.scm`): `ray` 4.43x built (`0.885 -> 0.200
s`). Only where the entry uses the value twice: a value bound before a call and used after it is held
across the call, which ran `fibfp` 1.6% slower when every value was bound.

**R222. P6.4's design took the global a caller's entry on raw doubles reads its callee's through to
hold the compiled procedure, so that the keyed entry the generated code stores on that procedure would
be found. Under the tier, and in a program a page runs, the global holds the interpreter's closure,
and no call between entries was ever made there.**

The tier compiles a closure in place: the closure stays the object its holders have, and runs as the
compiled procedure from then on (`runCompiled` in `src/core/interpreter/values.js`), which copied the
resumable form onto it but nothing else. The keyed entry, `$raw<n>`, was on the compiled procedure
only, so a caller reading `(global)?.$raw<n>` found nothing and failed the call, a thousand times and
then for good, in every program but one built ahead of time, where the global holds the compiled
procedure itself. The tier's tests passed, since a failure is only slower: the answers were right.
Found by a test counting the callee's entry's calls through a wrapper
(`tests/functional/raw_entry_tests.js`).

*Consequence:* `runCompiled` copies the keyed entry onto the closure, and `runInterpreted` clears it,
so that a closure run interpreted again is not entered on raw doubles through a stale entry.

**R223. R220 measured `map` filling its list's tails at 1.4-2.1x faster an element than reversing,
and `deriv` 1.17x with its own `map` so written, and offered those as what `map` would gain resting
on R7RS's guarantee rather than task 176's (task 185). Built under that guarantee, the library's
`map` gained 1.05-1.15x and `deriv` 1.04x, and with nothing compiled `deriv` ran 1.32x slower.**

R220's `map` added each pair after the last with nothing to check, which is sound only where no
continuation returns to the loop, and it was the program's own. R7RS's guarantee -- a second return
changes no list an earlier one gave -- needs a test at each element that the last pair is still one
only the loop holds, here that its tail is still `map`'s own symbol, and a copy of the list built so
far where it is not. With that test, built ahead of time beside `d03856d`: the library's `map` of a
top-level procedure 6.65 -> 5.75 ns an element over ten elements and 5.4 -> 4.7 over a thousand;
through a variable, in `run_codegen.js`'s `map` group, where calling the closure is most of each
element, 1.08x over ten and 1.05x over a thousand; cp0's rewriting of `map` of a lambda 1.12x and
1.16x. Whole programs, medians of A-B-B-A runs: `deriv` 1.039x (`0.972 -> 0.935 s`), `peval` 1.018x,
`sjscompiler` 1.012x, `matrix` 1.011x, and `compiler`, `conform`, `dynamic`, `earley`, `mazefun` and
`nucleic` within 0.6%. With nothing compiled, `map`'s own loop is interpreted, and its test and the
binding it needs make each element about twice the reversing loop's work: `deriv` `0.0534 -> 0.0703`
ms an iteration, `peval` and `matrix` 3% slower, `dynamic` 1%. A loop with one binding was 10% cheaper
interpreted and slower compiled, 5.25 against 4.8 ns an element.

*Consequence:* `map` keeps building its list reversed, and task 176's guarantee with it. A
projection for a library procedure is measured on the library's procedure, with whatever its
guarantee needs, and with nothing compiled as well as built ahead.
