# Scheme-JS's compiler: the main ideas

Research notes on the Scheme-to-JavaScript compiler of Scheme-JS, as raw material for articles and
papers. Written against branch `compiler-investigation` at commit `4f6d37d` (dated 2026-10-18; read
2026-11-06), **brought to HEAD `224bf8b`, 2026-12-08**. Sections 0–25 keep their numbers, which other
documents cite; each was revised where the code changed, and a passage that was superseded says what
changed and when. Sections 26–36 are new: the designs of tasks 145–185 and of the optimizer plan of
2026-12-03 ([`docs/new_compiler_optimizer_plan.md`](../new_compiler_optimizer_plan.md), milestones
P0.1–P7.2), which closed on 2026-12-07. A milestone's own results are in its row of
[`docs/compiler_plan_completed.md`](../compiler_plan_completed.md) and its `CHANGES.md` entry; the
designs it proposed and did not build are in [considered_and_rejected.md](considered_and_rejected.md)
§11.

**How to read the citations.** A link `[emit.scm:500](../../src/compiler/emit.scm#L500)` points at a
line of code; module headers are the primary source, because the project's rule that comments must
stand alone makes them be edited with the code. `R61` and the like are entries of the append-only
findings log, [`docs/compiler_findings.md`](../compiler_findings.md); "task 43" is a row of
[`docs/compiler_plan.md`](../compiler_plan.md) or
[`docs/compiler_plan_completed.md`](../compiler_plan_completed.md). Where this document and the
project's own design document, [`docs/compiler_design.md`](../compiler_design.md), disagree with the
code, the code is described and the disagreement is listed at the end. Generated-code excerpts were
produced for this document; each gives the command and program that made it.

---

## 0. The shape of the system

Scheme-JS is an R7RS-small Scheme hosted on JavaScript. It has two execution tiers that share one
value representation, one set of primitives and one front end:

- a trampolined interpreter over heap-allocated frames, in JavaScript (`src/core/interpreter/`;
  described in [interpreter_foundations.md](interpreter_foundations.md));
- a compiler from Scheme to JavaScript source, written in Scheme (`src/compiler/`, 20,600 lines at
  HEAD, 16,851 of them Scheme and 3,749 its JavaScript support; 11,462 at `4f6d37d`), which runs as a
  tier attached to the interpreter, up front over
  a whole environment, or ahead of time over a whole program (`node repl.js --build PROGRAM -o
  OUTPUT`).

The pipeline, with the module that owns each step:

| step | input → output | where |
|---|---|---|
| read | text → data, lists carrying their source span | `src/core/scheme/reader.scm` |
| expand | data → *core forms*, tagged lists, every local renamed unique | `src/core/scheme/expander.scm` |
| assemble | core forms → evaluator nodes, each keeping its core form | `src/core/interpreter/assembler.js` |
| simplify | a procedure's core form → the same, with calls of library procedures written as their code and a unit's small procedures copied (§26) | [`cp0.scm`](../../src/compiler/cp0.scm) |
| find escapes | which `call/cc` sites only escape (§31) | [`escape.scm`](../../src/compiler/escape.scm) |
| lower | a `lambda` core form → IR (tail position, local/global, loops, internal definitions as `letrec` groups, values received in place) | [`ir.scm`](../../src/compiler/ir.scm) |
| plan | IR → which locals are boxed, each nested lambda's free variables | [`lift.scm`](../../src/compiler/lift.scm) |
| emit | IR → statements as data, a fast form per procedure and its resumable form | [`emit.scm`](../../src/compiler/emit.scm), [`inline.scm`](../../src/compiler/inline.scm) |
| raw doubles | a procedure's second entry on unboxed doubles; a loop's complex locals as parts; a vector-writing loop's reads hoisted (§32) | [`raw.scm`](../../src/compiler/raw.scm), [`complex.scm`](../../src/compiler/complex.scm), [`writes.scm`](../../src/compiler/writes.scm) |
| liveness | the resumable form's statements → what each saved frame holds | [`liveness.scm`](../../src/compiler/liveness.scm) |
| scopes, maps | IR and rendered lines → source map with scopes | [`scopes.scm`](../../src/compiler/scopes.scm), [`sourcemap.scm`](../../src/compiler/sourcemap.scm) |
| decide | what to compile, what to decline and why | [`driver.scm`](../../src/compiler/driver.scm), [`safety.scm`](../../src/compiler/safety.scm), [`tier.scm`](../../src/compiler/tier.scm) |
| instantiate | text → a function, by `new Function` | [`host.js:125`](../../src/compiler/host.js#L125) |
| run | compiled code's runtime: calls, cells, arithmetic, capture | [`runtime.js`](../../src/compiler/runtime.js), [`unwind.js`](../../src/core/interpreter/unwind.js) |

Module sizes at HEAD (lines, `wc -l`; at `4f6d37d` in brackets): `emit.scm` 5,669 (3,699); `ir.scm`
2,150 (1,467); `runtime.js` 1,924 (775); `raw.scm` 1,377 (new); `inline.scm` 1,364 (439); `driver.scm`
1,354 (970); `cp0.scm` 775 (new); `writes.scm` 623 (new); `sourcemap.scm` 557 (519); `tier.scm` 518
(501); `escape.scm` 485 (new); `liveness.scm` 479 (266); `scopes.scm` 456 (455); `prebuilt.js` 443
(421); `complex.scm` 387 (new); `lift.scm` 364 (349); `host.js` 278 (260); `lowering.js` 274 (248);
`build_host.js` 260; `ahead.js` 241 (231); `index.js` 228; `safety.scm` 217; `tiering.js` 78 (74);
`compiler.sld` 76 (60); `runtime_object.js` 23. The five new Scheme files are all the optimizer plan's
work. The capture protocol, which both tiers use, is in the interpreter's `unwind.js` (1,372 lines;
1,055 at `4f6d37d`), deliberately: "the interpreter must not depend on the compiler"
([compiler_design.md:311](../compiler_design.md#L311)).

---

## 1. Why compile at all

The compiler effort began from a measurement, kept as R0. `fib(30)` took 6,524 ms in the
interpreter against 10 ms in plain JavaScript on V8 (650x), 6.3 ms in Racket CS, and about 240 ms in
Gambit's *interpreter* `gsi` (27x faster than Scheme-JS). JavaScript with every value heap-boxed
took 23 ms and with `BigInt` arithmetic throughout 28 ms, so the numeric tower and boxing accounted
for about 3x. A CPU profile of `fib(25)` put about 95% of the time in interpretive overhead and about
2.3% in the program's arithmetic (R0, the table "Where the time actually goes": `AppFrame.step`
23.2%, megamorphic `Interpreter.step` 12.0%, node steps 11.5%, the trampoline 6.9%, environment
lookup 5.9%). R0's conclusion: "a compiler removes precisely the 95%".

Two later entries shaped what followed. Stage 1 improved the interpreter's representation without a
compiler and gained 2.57x against a 10–30x estimate (R4), closing the gap to `gsi` from about 26x to
about 8x rather than to parity (R7): "an AST-walking interpreter over a reified frame stack has a
floor meaningfully above a bytecode interpreter". And R0's claim that the tower costs only 3x was
revised once bignum programs were measured (R29, annotated into R0).

Where it stands, built ahead of time, per workload class, as the ratio of Scheme-JS's time to the
other system's (above 1, Scheme-JS is slower), at the fourth stocktake (2026-11-07, commit `3470f85`,
[r7rs_benchmark_results.md:1807-1816](../r7rs_benchmark_results.md#L1807)) and the ninth (2026-12-07,
commit `d2f8d86`, [r7rs_benchmark_results.md:157-166](../r7rs_benchmark_results.md#L157), where the 95%
intervals and program counts are; [results.md](results.md) has both):

| class | Chez, 4th → 9th | Racket CS, 4th → 9th | Gambit's C, 4th → 9th |
|---|---|---|---|
| call | 5.26x → 3.59x | 4.25x → 2.91x | 4.37x → 2.96x |
| fixnum | 2.62x → 1.56x | 2.32x → 1.38x | 2.08x → 1.56x |
| bignum | 0.90x → 0.86x | 0.76x → 0.72x | 0.56x → 0.64x |
| flonum | 2.05x → 0.59x | 1.72x → 0.49x | 2.18x → 0.66x |
| list | 6.04x → 3.58x | 3.69x → 2.19x | 4.30x → 2.81x |
| vector | 3.61x → 2.55x | 2.18x → 1.54x | 1.48x → 1.11x |
| string | 3.38x → 1.53x | 1.31x → 0.59x | 3.42x → 1.64x |
| continuation | 31.7x → 7.32x | 7.40x → 1.72x | 8.98x → 2.40x |

Chez and Racket did not move between the two (within 1% per class, same machine and versions);
Gambit's column changed version, 4.9.5 to 4.9.8, and got faster, so its column mixes its change with
ours. Against Gambit's JavaScript backend Scheme-JS built ahead takes 0.014–0.40 of its time by class at
the ninth (0.015–0.78 at the fourth). Against plain JavaScript the two stocktakes are not comparable:
the fourth used seven hand-written kernels (calls 1.15x, fixnums 1.90x, floats 1.62x); the ninth used
faithful translations of 44 of the programs, which run 1.30–1.74x faster than those kernels, and puts
Scheme-JS at 1.43x (bignum) to 2.70x (string) of their time by class
([r7rs_benchmark_results.md:150-153](../r7rs_benchmark_results.md#L150)). The tier is within 1.05 of
compiling up front in every class but calls (0.92, one program in two states, task 182). The table in
[compiler_assessment_2026-10-18.md:13](../compiler_assessment_2026-10-18.md#L13) is the third
stocktake's (continuations 33.8x, lists 6.07x), from before task 135 made saved frames by constructors.

## 2. JavaScript source as the target

[compiler_design.md:43-50](../compiler_design.md#L43) gives two rejections:

- **Not a bytecode VM**: "writing an interpreter loop in JavaScript that V8 cannot optimize, in order
  to avoid emitting JavaScript that V8 *can* optimize, is self-defeating on this platform."
- **Not WebAssembly**: without stack switching, Wasm has no continuation primitive, so the same
  machinery would be needed, "*plus* a boundary crossing on every JavaScript interop call", which
  breaks constraint 1 (interop). "Worth revisiting if stack switching ships." The 2026-10-18
  assessment (§D) updates the facts: Wasm GC and tail calls ship in every major browser, stack
  switching is at phase 3 behind a flag; Guile's Hoot uses an explicit stack and a `tailify` pass
  until it ships. A Wasm backend would also show WebAssembly rather than Scheme in DevTools. Its
  stated condition: "Not before stack switching ships unflagged; then a spike on a few kernels and a
  page's interop."

Generated code is ordinary JavaScript text: a function body of three parameters, the runtime `R`,
the environment `E` and the constant pool `K`
([driver.scm:34-35](../../src/compiler/driver.scm#L34)), made a function with `new Function` in
strict mode in the tier ([host.js:111-131](../../src/compiler/host.js#L111)), or written into ES
module text for prebuilt tables and ahead-of-time builds, which need no `new Function` at all
([prebuilt.js:9-17](../../src/compiler/prebuilt.js#L9)).

## 3. Calling convention B, and the bake-off that chose it

**The decision.** Non-tail calls use the native JavaScript stack; tail calls return a `TailCall` to a
trampoline (or are made directly while there is stack room, §8); continuation capture is a
*cooperative unwind*: each compiled frame, on seeing a distinguished return value, saves itself and
returns the same value ([compiler_design.md:52-63](../compiler_design.md#L52);
[emit.scm:3-32](../../src/compiler/emit.scm#L3)). The emitter's header names the lineage: "The
arrangement is Marshall's, after Pettyjohn et al.: a capture is signalled by *returning* a
distinguished value rather than throwing, which costs orders of magnitude less on a JavaScript
engine" ([emit.scm:29-32](../../src/compiler/emit.scm#L29)). Pettyjohn et al. (ICFP 2005)
captured by throwing an exception that each frame catches, records itself in, and rethrows; Marshall's
"An Unexceptional Implementation of Continuations" replaced the throw with a sentinel return, citing
a ~3,800x cost of a throw against a return on the CLR
([continuation_implementation_techniques.md:49-66](../continuation_implementation_techniques.md#L49)).
In Scheme-JS the unwind through compiled frames is all returns. A throw is used once per capture when
`call/cc` executed in an interpreter run above compiled frames, to abandon that run (`CaptureUnwind`,
[unwind.js:71-82](../../src/core/interpreter/unwind.js#L71); [unwind.js:32-37](../../src/core/interpreter/unwind.js#L32));
a capture made by compiled code itself throws nothing. *Invoking* a continuation does throw where it
must cross JavaScript frames: `ContinuationUnwind` across nested interpreter runs, `NativeJump` to a
driver (§6), both plain objects rather than `Error`s (task 96). Since P6.2 (2026-12-06) a continuation
used only to escape is a returned sentinel too, not a throw, after a gate measured the throw at several
microseconds on V8 (§31, R217).

**The alternative, convention A**, kept every continuation frame in a JavaScript array under one
trampoline, the JavaScript stack one frame deep: "the Gambit-JS model (Thivierge & Feeley, SFP
2012)" ([experiments/stage2a/README.md](../../experiments/stage2a/README.md)).

**The bake-off** (task 1, Stage 2a; `experiments/stage2a/`, `backend_a.js`, `backend_b.js`,
`backend_b_resume.js`) built both conventions from one front end, with no loop conversion, inlining
or unboxing in either, and ran eight benchmarks, two needing multi-shot continuations (R10):

| benchmark | capture | A | B | winner |
|---|---|---|---|---|
| `fib` | no | 16.4 ms | 5.1 ms | B 3.2x |
| `tak` | no | 4.7 ms | 1.4 ms | B 3.3x |
| `oddeven` | no | 2.7 ms | 2.7 ms | B 1.0x |
| `nqueens` | no | 2.3 ms | 1.3 ms | B 1.8x |
| `ctak` | yes | 9.0 ms | 11.0 ms | A 1.2x |
| `contfib` | yes | 2.8 ms | 4.2 ms | A 1.5x |
| `btsearch` | multi-shot | 5.9 ms | 8.8 ms | A 1.5x |
| `threads` | multi-shot | 17.4 ms | 11.4 ms | B 1.5x |

Geometric mean over the then-interpreter: A 13.0x, B 17.5x. (Re-measured on 2026-11-07 at the same
commit in 20 processes: A 13.0x, 12.6-13.2 across them; B 17.7x, 17.3-18.0; [bakeoff-variance-2026-11-07.md](../../benchmarks/results/bakeoff-variance-2026-11-07.md).) The bake-off went in with a deliberately
neutral prior on continuation cost, because Stage 0 had found Scheme-JS's continuation benchmarks
relatively *less* bad than its ordinary evaluation (R1). A stack-shape probe of a 12-deep recursion
found 13 Scheme frames on the JavaScript stack under B and 1 under A (R11): "Under B the Scheme call
stack *is* the JavaScript call stack." R11 also states its caveat: the shape was measured, the
source-map relabelling of those frames was not (it was later, §19). The cost: B's generated code was
4.09x A's, because each procedure needs a second, re-enterable copy (R12) — later measured at 2.21x
in the real compiler (R41). R13 records a point the plan had missed: both conventions need re-entry
machinery; A pays for it at every non-tail call on the normal path, B pays in code size.

[compiler_design.md:68-74](../compiler_design.md#L68) now gives both reasons, slower overall (R10) and a
one-frame JavaScript stack (R11). Until 2026-11-06 it framed the rejection as "not about speed"; see the
discrepancy list.

**Assignment conversion is a requirement of first-class continuations, not of B** (R14): a
re-entered procedure restores its locals into fresh JavaScript bindings, so a closure made before the
capture would see a different binding; `threads` returned 0 instead of 4000 until mutable locals were
boxed. R14 adds "Pettyjohn et al. list this as step 1 of their transformation and Marshall keeps it". In
fact the step is Marshall's; Pettyjohn et al.'s paper never mentions assignment conversion
([bibliography.md](bibliography.md), correction 3). See §12.

## 4. A compiled procedure faces JavaScript; its code faces Scheme

Every Scheme procedure, in either tier, is a callable JavaScript function whose plain call converts
arguments into Scheme and the result out, and runs tail calls, deep recursion and continuations to
completion before returning ([compiler_design.md:193-216](../compiler_design.md#L193)). Compiled code
wants none of that between compiled procedures, so a compiled procedure is two functions (task 72):

- **the procedure** — what Scheme holds, `eq?` compares and JavaScript is given — made by
  `markProcedure` ([runtime.js:1781](../../src/compiler/runtime.js#L1781)) over
  `createCompiledProcedure` ([values.js:470](../../src/core/interpreter/values.js#L470)). Its plain
  call converts, calls the code directly, and only if the code returns something unfinished — a
  pending `TailCall`, the unwind sentinel, or a throw — starts a run of the interpreter whose first
  step takes it up (`Interpreter.callCompiledEntry`,
  [interpreter.js:726](../../src/core/interpreter/interpreter.js#L726); `CompiledEntryRemainder`,
  [frames.js:1081](../../src/core/interpreter/frames.js#L1081)). Task 92 made the run lazy; previously
  every call started one, about half a microsecond a call.
- **its code**, the fast form — the procedure's raw entry, under the symbol `SCHEME_RAW_CALL`
  ([values.js:59](../../src/core/interpreter/values.js#L59)) — which takes and returns Scheme values,
  including a pending `TailCall` and the sentinel. Compiled code, the interpreter and
  `callSchemeProcedure` call this.

Measured cost of the split ([compiler_design.md:223](../compiler_design.md#L223), `run_codegen.js`,
best of five): a direct tail call 1.0 → 2.4 ns; making a closure 13.5 → 14.5–14.9 ns; JavaScript
calling a compiled procedure about 600 ns, as for an interpreted closure, "where calling the code
itself was 30 ns and wrong"; the canonical suite within 1–2% per class except `earley` 7–8% slower.
The alternative of wrapping a compiled procedure only where it leaves Scheme was rejected because
"each exit it missed would be the bug again" ([compiler_plan.md, *Decided*](../compiler_plan.md)).
Task 139 measured the ceiling of making a nested closure one function (its fast form alone): the list
class 1.08x over sixteen programs, `graphs` 1.37x.

**Since task 142 (2026-11-27) a nested closure is one function.** The split above remains for a
unit's top-level procedures. A procedure a lambda makes inside another is now its fast form alone,
its own raw entry, marked as a primitive is marked — under `SCHEME_PRIMITIVE`, by its lambda's
descriptor, a `CompiledLambda` made once per lambda (`R.compiledLambda`,
[runtime.js:1802](../../src/compiler/runtime.js#L1802);
[values.js:533](../../src/core/interpreter/values.js#L533)) — and the function that faces JavaScript is
made only the first time the procedure crosses into JavaScript (`facingFunction`,
[values.js:584](../../src/core/interpreter/values.js#L584)). Its resumable form is made once per lambda,
not per closure. The factory's last lines are now `$fn0[$RAW] = $fn0; $fn0[$PRIM] = $fn0$i;` (§13).
Measured built ahead: list class 1.088x, call 1.097x, continuation 1.123x; `cpstak` 1.74x, `graphs`
1.48x; making a closure 4.0 ns against 18.8, so task 139's ceiling was reached soundly. A first form
with no raw entry was fastest on a microbenchmark and cost `nboyer`, `sboyer` and `gcbench` 7–9%,
because call sites load the raw entry first (R176). The interop contract changed with it: a nested
procedure that reaches JavaScript unconverted is Scheme's own representation (`docs/Interoperability.md`).

**The plain call's arity.** Since P3.2 (2026-12-05) a procedure of up to three parameters and no rest
parameter takes them as its own JavaScript parameters, in both tiers (`createCompiledProcedure` and
`createClosure`, [values.js:455-470](../../src/core/interpreter/values.js#L455),
[values.js:206-218](../../src/core/interpreter/values.js#L206)), so JavaScript calling it makes no array
of its arguments: a call 1.47–1.84x faster (no arguments 47.5 → 31.0 ns, three 70.7 → 38.5 ns). The
target, `event-loop`, moved 1.02x: it barely calls such procedures, and a third of a call's cost had
been the arrays (R194). `callSchemeProcedure` itself had started an interpreter run at every call of a
compiled procedure, about 400 ns; it now calls the raw entry directly (R203, found in P3.4).

## 5. Every procedure is emitted twice

Straight-line JavaScript cannot be resumed in the middle, so each procedure is emitted as

- **the fast form**, ordinary JavaScript, which is what runs; and
- **the resumable form** (the "twin"), a state machine over the procedure's own call sites, entered
  as `($pc, $f, $r)` — the block to resume at, the saved frame, the value the suspended call returned
  ([emit.scm:11-29](../../src/compiler/emit.scm#L11)).

One emitter produces both, with a mode (`form-mode`, [emit.scm:1174](../../src/compiler/emit.scm#L1174)).
Only control flow differs — `if`, calls, captures, loop heads — and every expression (inlining, global
reads, temporaries) is the same code, "so the two forms cannot drift apart in what they mean"
([compiler_design.md:292-294](../compiler_design.md#L292)). The fast form is generated first: it
numbers the points it suspends at and finds what a frame saves at each, and the twin resumes them
(`generate-unit`, [emit.scm:5424-5430](../../src/compiler/emit.scm#L5424)). Until task 143
(2026-11-26) the order was the reverse — the twin first, because it decided where each call site
resumed and what a frame saved there, which the fast form then spilled into; since then the fast
form finds that itself, by a backward liveness over its own structured JavaScript (`if`, labelled
loops, `break` and `continue`; `fast-frames`, [liveness.scm:380](../../src/compiler/liveness.scm#L380)).
The two must still give each value the same temporary name, "and they do because they allocate names
in the same order" ([emit.scm:33-39](../../src/compiler/emit.scm#L33)): each emission counts its
temporaries from zero ([emit.scm:1138-1140](../../src/compiler/emit.scm#L1138)), and
`check-temporaries!` ([emit.scm:4865](../../src/compiler/emit.scm#L4865)) verifies the counts. The
temporaries only the fast form takes, for its copies of a loop on raw doubles or small integers, are
named `$u` and numbered apart (`unshared-temp!`, [emit.scm:1375-1385](../../src/compiler/emit.scm#L1375)):
equal counts had not meant the same order, and a frame saved in the other arm of an `if` around a
raw-double loop restored the wrong temporaries — `+` was given a procedure (R171).

**Statements are data.** The emitter builds each statement as a tagged list — `assign`, `eval`,
`return`, `raw`, `text`, `if`, `goto`, `branch`, `spill`, `guarded`, `suspend`, `tail` — and each
expression as a list of strings (JavaScript text) and symbols (locals a frame can hold), rendered last
([emit.scm:41-69](../../src/compiler/emit.scm#L41); `render-statement`,
[emit.scm:500](../../src/compiler/emit.scm#L500)). So which locals a statement reads is in the data,
which liveness needs (§6). The Scheme emitter replaced a JavaScript one after producing byte-identical
output across the tests, the benchmarks, the standard library and the compiler, except for frames
that save less (task 20; [compiler_design.md:302-307](../compiler_design.md#L302)).

**What the twin costs.** Code size: 2.21x against the fast form alone (R41); by 2026-10-06 the twins
were 47% of the shipped libraries' generated code and 49% of the compiler's, and the twins that can
never run (no `reify` in them) only 1.9% and 1.3% (R132), so dropping provably-unneeded twins (task
120, demoted) buys little. Compile time: under the tier the twin is "half of the compiling, and
compiling is most of a short program's first run" (R167): run once, programs spend 41–64% of their
time in the tier's hooks, 49–57% of that generating twins, against 16–23% for the fast form; with no
twins (unsound) the programs compile 1.6–2.0x faster and run 1.11–1.44x faster. The project's rule
for strict CSP permitted making the twin later: "an option that needs `new Function`, such as
materialising a resumable form on first capture, is allowed as long as the eager form remains the CSP
fallback" (*Decided*, compiler_plan.md).

**Twins made when first needed** (task 143, built 2026-11-26). Under the tier each procedure's twin is
now a stub, which faces the runtime as the twin did — a saved frame names it, the procedure's
`$resume` is it — and which, called the first time one of the procedure's frames is resumed, has the
compiler generate the twin from the IR the unit kept (`R.lateTwin`,
[runtime.js:1227](../../src/compiler/runtime.js#L1227); `make-late-twin`,
[driver.scm:995](../../src/compiler/driver.scm#L995); "Resumable forms made when first needed",
[emit.scm:5528-5557](../../src/compiler/emit.scm#L5528)). The prebuilt tables, programs built ahead of
time and code compiled for DevTools still make every twin with its fast form. Run once as a page runs
it, the `run_tier.js` sets ran 1.06–1.18x faster and compiled 1.30–1.37x faster — the canonical set
1.18x, against R167's unsound ceiling of 1.44x — and compiled code ran level. The first version looked
up each frame's locals in the compiler's weak tables, which are association lists in `sjscompiler`,
the compiler run as a benchmark: builds 2.0% slower but `sjscompiler` 0.72x (tier) and 0.75x (ahead)
of before, so the lookups are made once per procedure (R175, `numbered-locals`).

**Generated code: `fib`, fast form.** Program `fib.scm`:

```scheme
(import (scheme base) (scheme write))
(define (fib n)
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(display (fib 25))
```

Built with `node repl.js --build fib.scm -o fib.mjs` from the repository root at `224bf8b` (the
excerpts of the snapshot were regenerated); the program's own table is near the end of the ~1 MB
module. Elisions marked `/* … */` are this document's:

```javascript
let C2 = R.UNRESOLVED;
const G2 = () => (C2 === R.UNRESOLVED ? (C2 = R.globalCell(E, "fib")) : C2).v;
function $S0(n) { this.n = n; }
function $S1($t5) { this.$t5 = $t5; }
const $proc = { "fib": function (n) {
  let $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7, $t8, $t9, $t10, $t11;
  if (arguments.length !== 1) R.wrongArity("fib", 1, false, arguments.length);
  const $d = $stack.room - 21;
  if ($d < 0 && $stack.flushable && $stack.room < $stack.limit) return $flush($proc$js, [n]);
  $t0 = ((typeof n === 'number' && "number" === 'number') ? n < 2 : $lt(n, 2));
  if ($t0 !== false) {
    return n;
  } else {
    $t1 = (C2.v ?? G2());
    $t2 = ((typeof n === 'number' && (((n | 0) === n) || ((!Number.isInteger((n - 1)) || (Number.isSafeInteger((n - 1)) && Number.isInteger(n)))))) ? (n - 1) : $sub(n, 1));
    $t3 = $t1;
    if (typeof $t3 !== 'function') $notProc($t3);
    $t4 = $t3[$RAW];
    $stack.room = $d;
    $t5 = $t4 === undefined ? ($t3[$PRIM] ? $t3($t2) : $foreign($t3, [$t2])) : $t4($t2);
    if ($stack.unsettled) { $t5 = $settle($t5, $d); if ($t5 === $UNWIND) { R.reify($proc$r, 1, new $S0(n)); return $UNWIND; } }
    /* … (fib (- n 2)): the same shape, saving new $S1($t5) at site 2 … */
    $t11 = /* … inline (+ $t5 $t10), as for (- n 1) above … */;
    return $t11;
  }
} }["fib"];
```

Every element of the protocol is visible: the cell of the global and the function that resolves it on
first read (§16), the arity test, the stack-room take and the move-to-heap test on entry (§7), the
callee tested for being a function, the raw entry read, the stack room stored before the call, and the
one test after it: only if the stack's record says the call answered with something other than a
value — a pending tail call or the unwind sentinel — does `$settle` look at it (P5.3, §33). On the
sentinel the frame saves only `n`, the one local live after site 1 (§6). The self-recursive call goes
through the global's cell like any other; a known callee called directly was measured at 1.00x and not
built (R68, R153). At the snapshot the call was followed by a trampoline loop,
`while ($t5 instanceof $TailCall) { … }`, and a comparison with `$UNWIND`, the sites were numbered 3
and 4 by the twin, a primitive was recognized by `$t3[$PRIM] === true`, and the move test had no
`$stack.limit` (R170, §7).

**The twin of `fib`** (same build, with elisions):

```javascript
const $proc$r = { "fib": function ($pc, $f, $r) {
  let $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7, $t8, $t9, $t10, $t11, n;
  ({ $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7, $t8, $t9, $t10, $t11, n } = $f);
  const $d = $stack.room - 21;
  for (;;) switch ($pc) {
      case 0:
        $t0 = ((typeof n === 'number' && "number" === 'number') ? n < 2 : $lt(n, 2));
        if ($t0 !== false) { $pc = 3; continue; } $pc = 4; continue;
      case 1:
        $t5 = $r;
        /* … the second call, as in the fast form, saving new $S1($t5) at site 2 … */
        $r = $t10;
        $pc = 2; continue;
      case 2:
        $t10 = $r;
        $t11 = /* … inline (+ $t5 $t10) … */;
        return $t11;
      case 3:
        return n;
      case 4:
        /* … the first call, as in the fast form, saving new $S0(n) at site 1 … */
        $r = $t5;
        $pc = 1; continue;
      default: throw new Error('$proc$r: bad resume point ' + $pc);
  }
} }["fib"];
```

The resume points are the fast form's suspension sites, 1 and 2, numbered first; the twin's other
blocks follow. The twin destructures every local from the frame; one the frame did not save becomes
`undefined`, "which is safe precisely because it is dead there"
([compiler_design.md:382-383](../compiler_design.md#L382)). It never moves its own frames to the heap
(no `$flush` test) and always returns a tail call to the trampoline rather than making it directly
([emit.scm:615-616](../../src/compiler/emit.scm#L615), [emit.scm:548-550](../../src/compiler/emit.scm#L548)).

## 6. The capture protocol

Owned by [`unwind.js`](../../src/core/interpreter/unwind.js), on the interpreter's side; its header
([unwind.js:1-56](../../src/core/interpreter/unwind.js#L1)) gives the four steps:

1. `call/cc` (interpreted, `CallCCNode`, [ast_nodes.js:608](../../src/core/interpreter/ast_nodes.js#L608))
   finds that compiled code called the run it is in — the nearest `SentinelFrame` beneath it is marked
   `compiledBoundary` — records what it needs (`beginCapture`), and abandons the run by throwing
   `CaptureUnwind`.
2. The run returns `UNWIND`, a JavaScript `Symbol` "so that no Scheme value can be mistaken for it"
   ([unwind.js:62-67](../../src/core/interpreter/unwind.js#L62)), to its caller — compiled code.
3. Compiled code reads one flag after every non-tail call, `$stack.unsettled`, set by whatever answers
   a call with something other than a value; only when it is set does it look at the value
   (`R.settleAt`, [runtime.js:1487](../../src/compiler/runtime.js#L1487)), and on the sentinel it calls
   `R.reify(twin, pc, frame)` and returns `UNWIND` itself. Until P5.3 (2026-12-06) it compared every
   call's value with the sentinel and looped over returned tail calls (§33). The header's own summary of
   this step still says "checks for UNWIND after every non-tail call"
   ([unwind.js:23](../../src/core/interpreter/unwind.js#L23)), which is stale.
4. The outermost compiled procedure returns `UNWIND` to the interpreter, whose
   `completeCapture` ([unwind.js:540](../../src/core/interpreter/unwind.js#L540)) stacks the saved
   frames, as `CompiledFrame`s, where the boundary sat, makes the continuation from that stack and
   applies the receiver to it.

**A capture made by compiled code.** `(call/cc f)` in a compiled procedure is lowered to a `capture`
IR node, since the primitive cannot be called: "A continuation is the interpreter's frame stack,
which the compiled frames between the call and the interpreter do not appear in"
([ir.scm:1017-1025](../../src/compiler/ir.scm#L1017)). It emits `R.capture(receiver)`
([runtime.js:1249](../../src/compiler/runtime.js#L1249)), which records the receiver and returns
`UNWIND`, and an unconditional suspension; "the captured value arrives at the resume point rather than
from the call" (R49). Since P6.2 (2026-12-06) a `call/cc` whose continuation provably never outlives
its receiver's extent is lowered to an `escape` node instead and costs no unwind at all (§31); the
receiver here stores the continuation in a global, so it is a capture. Program `callcc.scm`:

```scheme
(import (scheme base) (scheme write))
(define k #f)
(define (inner x) (+ x (call/cc (lambda (c) (set! k c) 1))))
(define (middle x) (* 2 (inner x)))
(define (outer x) (+ 100 (middle x)))
(display (outer 5)) (newline)
```

(the file built had a further top-level form re-entering `k`). From `node repl.js --build callcc.scm
-o callcc.mjs` at `224bf8b`:

```javascript
R.UNRESOLVED; let S1 = null;
 const A1 = () => (S1 = R.globalAssigner(E, "k"));
function $S0(x) { this.x = x; }
const $fn0$i = R.compiledLambda("anonymous", E);
function $mk$fn0() {
  const $fn0 = { "anonymous": function (c) {
    if (arguments.length !== 1) R.wrongArity("anonymous", 1, false, arguments.length);
    (S1 ?? A1())(c);
    return 1;
  } }["anonymous"];
  $fn0[$RAW] = $fn0; $fn0[$PRIM] = $fn0$i;
  return $fn0;
}
const $proc = { "inner": function (x) {
  let $t1;
  if (arguments.length !== 1) R.wrongArity("inner", 1, false, arguments.length);
  $t1 = ($mk$fn0.$one ??= $mk$fn0());
  R.capture($t1);
  R.reify($proc$r, 1, new $S0(x)); return $UNWIND;
} }["inner"];
const $proc$r = { "inner": function ($pc, $f, $r) {
  /* … */
      case 1:
        $t2 = $r;
        $t3 = /* … inline (+ x $t2) … */;
        return $t3;
```

Everything after the capture is emitted once, in the twin, and serves every invocation of the
continuation. The receiver has no free variables, so it is made once and kept on its factory
(`$mk$fn0.$one`, P5.1, §26); it is its own raw entry and is marked by its lambda's descriptor
(task 142, §4); and `set!` of the global `k` goes through an assigner made on first assignment
(tasks 163 and 167, §16). The bare `R.UNRESOLVED;` is what is left of a cell no code reads once the
build's bundler has dropped the variable; the tier's output, unbundled, has no such statement. At the snapshot, `middle` and `outer` were separate procedures whose fast
forms each tested `UNWIND` after their call; since P5.2 (2026-12-05) both are small enough to be
copied into the top-level form that calls them (§26), which therefore calls `inner(5)`, multiplies
by 2 and adds 100 inline, and saves itself at its one call site:

```javascript
$t3 = $t2 === undefined ? ($t1[$PRIM] ? $t1(5) : $foreign($t1, [5])) : $t2(5);
if ($stack.unsettled) { $t3 = $settle($t3, $d); if ($t3 === $UNWIND) { R.reify($proc$r, 1, new $S0($t0)); return $UNWIND; } }
$t4 = /* … inline (* 2 $t3) … */;
$t5 = /* … inline (+ 100 $t4) … */;
```

**Multi-shot.** A saved frame is never changed after it is saved. The twin reads the frame into its
own locals and never assigns it, so "a continuation invoked again finds it as it was saved"
([frames.js:1316-1319](../../src/core/interpreter/frames.js#L1316);
[compiler_design.md:400-403](../compiler_design.md#L400)); earlier, each resume copied the frame to
add the returned value, and the value is now the twin's third argument. Assigned variables are shared
through boxes (§12), so their later assignments are seen. A resumed frame pushes the interpreter's
current stack as its JavaScript context, as `continueApplication` does when the interpreter calls
compiled code; "without it, a continuation invoked from a resumed frame started from whatever stack
was recorded last, and rewound into winds it was already in, which the differential fuzzer found"
([compiler_design.md:319-323](../compiler_design.md#L319); [frames.js:1310-1313](../../src/core/interpreter/frames.js#L1310)).

**What a frame saves: liveness.** Saving every local at every suspension point is quadratic — "frame
literals were 57% of all generated code in the benchmark corpus"
([liveness.scm:5-9](../../src/compiler/liveness.scm#L5)); task 14 took the corpus from 12.75 to 5.93 MB
of generated code. The analysis is ordinary backward dataflow, but three properties make it sound and
they live in three modules ([compiler_design.md:345-370](../compiler_design.md#L345)):

- it runs over the *twin's statements*, not the IR, because what must survive includes temporaries
  the IR has no name for — "in `(list (one) (capturer))` the result of `(one)` … is live across"
  the capture ([liveness.scm:11-16](../../src/compiler/liveness.scm#L11));
- a `spill` statement reads what is live at its *resume block*, since "the frame is the only path"
  from a capture to the code after it ([liveness.scm:272-279](../../src/compiler/liveness.scm#L272));
- no nested function closes over a frame's locals by reference, because lambda lifting passes free
  variables to factories, which makes creating a closure a visible read (§13).

Where a write is conditional (a `guarded` statement) it counts as a read, erring towards saving
([liveness.scm:18-20](../../src/compiler/liveness.scm#L18), [216-219](../../src/compiler/liveness.scm#L216)).
Sets of locals are exact integers with a bit per local (SRFI 151): as lists, the unions were "a sixth
of what compiling cost the canonical programs under the tier"
([compiler_design.md:371-375](../compiler_design.md#L371)); importing SRFI 151 costs the compiler's
start 6.5–11 ms and was kept (*Decided*). A temporary written and read inside one expression is text,
not a local (`scratch!`, [emit.scm:1418-1424](../../src/compiler/emit.scm#L1418)), so liveness never
sees it as live at earlier calls (task 111).

**Frames are made by constructors.** Each unit declares one constructor per shape of saved frame —
`function $S0(n) { this.n = n; }` ([emit.scm:681-709](../../src/compiler/emit.scm#L681)) — and the
runtime's records are classes (`SavedFrame`, `FrameLink`,
[unwind.js:96-140](../../src/core/interpreter/unwind.js#L96)). With object literals, V8's
allocation-site pretenuring, once the system had loaded, allocated saved frames in the old generation:
`ctak`, `fibc` and `puzzle` in-process took 1.3–1.5x their built-ahead time (R164, task 135). The
constructors are functions rather than classes because V8 makes a function's prototype lazily: as
classes, the libraries' two thousand added 7 ms to CLI start, as functions 2 ms
([emit.scm:691-698](../../src/compiler/emit.scm#L691)).

**Alternating tiers beneath one capture.** An interpreted procedure called from compiled code runs in
a nested run of the interpreter. Such a run, if its compiled caller could itself pass an unwind on
(`flushable`), "passes an unwind on": it adds its own frames above its sentinel and returns `UNWIND`
(`Interpreter.unwindsOut`, [interpreter.js:283-294](../../src/core/interpreter/interpreter.js#L283);
`completeCapture`, [unwind.js:545-548](../../src/core/interpreter/unwind.js#L545)). The first run that
cannot pass it on stacks everything in order: compiled frames, the frames of the run they called, the
compiled frames that run called, and so on (task 30). This was once refused past one boundary, and
the refusal was reachable with no user code compiled — an interpreted procedure passed to the compiled
`for-each`, calling the compiled `map` with a capturing interpreted procedure
([compiler_design.md:411-416](../compiler_design.md#L411)).

**JavaScript callers that are not compiled code** — a primitive calling a procedure back,
`js-invoke`, a class constructor, a promise executor — cannot save themselves. A run such a caller
started finishes the unwind, and "the continuation leaves out the JavaScript caller and anything
beneath it that the interpreter did not run, exactly as it does with no compiled code anywhere. It
works as an escape" ([compiler_design.md:418-426](../compiler_design.md#L418);
[unwind.js:45-55](../../src/core/interpreter/unwind.js#L45)). Before this, the sentinel reached such
callers as a return value and produced wrong answers (11 for `(+ 1 (+ 100 ...))` beneath
`with-input-from-file`).

**One shape refused**: a capture beneath an inline expansion whose primitive has been redefined to
something that captures, since an expansion is not a call site the twin can resume at.
`R.callBinding` marks the state (`suspendForPrimitive`), and `call/cc` raises
`CAPTURE_UNDER_PRIMITIVE` ([runtime.js:153-189](../../src/compiler/runtime.js#L153);
[unwind.js:357-360](../../src/core/interpreter/unwind.js#L357);
[ast_nodes.js:630-634](../../src/core/interpreter/ast_nodes.js#L630)).

**A driver of the runtime's own** (task 77). When a capture is made by compiled code, with nothing
but compiled frames between it and the outermost run and no debugger on, `finishUnwind` hands it not
to `completeCapture` but to `drive` ([unwind.js:743-864](../../src/core/interpreter/unwind.js#L743)):
the saved frames are kept on a linked list, innermost first, which a continuation *shares* rather than
copies; each frame is resumed by calling its twin; and a continuation of this driver invoked from
compiled code running in it is taken by a jump — a plain object, `NativeJump`, thrown to the driver.
The continuation is also the interpreter's: the run's frame stack beneath the driver, copied once at
the driver's first capture, with the compiled frames on top, is built only if something else invokes
it (`nativeFrameStack`, [unwind.js:1062](../../src/core/interpreter/unwind.js#L1062)), and those take
the interpreter's way, which runs `dynamic-wind` thunks. A run clears the current driver as it starts
(`enterRun`), so no jump crosses a run. Measured: compiled `ctak` 1.65x and `fibc` 2.5x faster;
`puzzle` 7% slower ([compiler_design.md:325-338](../compiler_design.md#L325)). The first prototype
promised more (2.4x on `ctak`) and also finished moves to the heap in the driver; that made `earley`
23% slower, all of it garbage collection, so moves stay with the interpreter (R140).

**Re-entry policy.** A procedure that captures is compiled by default; whether that pays is decided
as the program runs ([driver.scm:121-130](../../src/compiler/driver.scm#L121)). The runtime counts,
per procedure's twin, frames saved and frames resumed (`reify`, `noteResume`,
[unwind.js:149-224](../../src/core/interpreter/unwind.js#L149)), and asks the compiler's Scheme
`note-resume` ([tier.scm:515](../../src/compiler/tier.scm#L515)) only at resumes where the answer
could change: a procedure is switched back to its interpreted closure, for good, once resumes reach
both 1,024 and four times the saves ([tier.scm:469-502](../../src/compiler/tier.scm#L469)). Asked at
every resume instead, `ctak` was 9% slower ([compiler_design.md:1703](../compiler_design.md#L1703)).
The thresholds come from the programs: `btsearch` resumes each saved frame 200 times, while every
program for which compiling captures pays resumes each once ([tier.scm:457-462](../../src/compiler/tier.scm#L457)). The opt-in alternative
— declining every procedure a capture could unwind through, closed over the call graph — is kept as
`safety.scm` because it measures the trade-off: it wins `btsearch` 4.5x, `fibc` 1.8x, `ctak` 1.1–1.2x
and loses `quicksort` 21x, `puzzle` 4x, `maze` 3.8x, `contfib` 2.9x, `threads` 1.35x
([safety.scm:1-12](../../src/compiler/safety.scm#L1); R90). That rule was originally a *correctness*
rule: before frames could save themselves, a capture beneath a compiled frame dropped what it had left
to do and `btsearch` returned a wrong pair rather than an error (R15). Escapes dominate real code:
"98% of the procedures declined for a control form ended at `call/cc`"
([compiler_design.md:1686-1687](../compiler_design.md#L1686)).

## 7. Deep recursion: moving compiled frames to the heap

Convention B's cost, unmeasured when it was chosen: compiled code recursed about 5,900 levels for a
trivial procedure under Node's default stack, against 100,000 for the interpreter, and the standard
library the browser installs is compiled, so `map`, `make-list`, `list-copy` and `equal?` overflowed
on 10,000 elements (R74). The fix reuses the capture protocol
([compiler_design.md:1182-1263](../compiler_design.md#L1182); `depth-entry`,
[emit.scm:585-641](../../src/compiler/emit.scm#L585)):

- Each procedure that calls anything takes its frame's estimated size from `R.stack.room` on entry —
  `const $d = $stack.room - 21;` above — and stores what is left before each call. The size is the
  procedure's locals and parameters plus eight slots for the fixed part of a V8 interpreter frame,
  which overstates an optimized frame, "which errs the safe way"
  ([emit.scm:566-581](../../src/compiler/emit.scm#L566)). A rest parameter's arguments count too.
- A fast form entered with no room does not run: it records itself and its arguments as a pending
  call (`R.flush`, [runtime.js:1422](../../src/compiler/runtime.js#L1422)) and returns `UNWIND`. Every
  compiled frame beneath saves itself as for a capture; the interpreter pushes them onto its heap stack
  as one `MovedFrames` frame and makes the pending call with the JavaScript stack empty. Each moved
  frame later finishes in its twin.
- **Room, not depth.** Adding a frame before each call and removing it after cost 5–12% on call-heavy
  programs; storing the room left and comparing with zero cost 1–4%, and comparing with zero rather
  than a limit in a second field took `tak` from 7% to under 4% (R75). Storing also needs no `finally`.
- **The limit is measured** (task 170, 2026-12-02). At the snapshot it was fixed, "half the stack",
  65,536 eight-byte slots of V8's ~984 KB default; at a quarter, `earley`, which never overflowed,
  moved its outer loop to the heap and ran a fifth slower. Both beliefs behind the fixed figure were
  false (R190): the emitter's estimate *understates* a frame — an 11-slot frame is about 14 words on V8
  and 24 on SpiderMonkey — and stacks differ by engine and thread: 85,914 slots on Node's main thread,
  85,608 on Chrome's, 43,758 in a Chrome Worker, about 56,000 in SpiderMonkey's shell and a Firefox
  Worker. A budget sized on V8's main thread ran `cpstak` out of the stack in three of them. So the
  limit is now three quarters of what the engine's stack holds, measured as the runtime loads, and at
  most 65,536 (`stackBudget`, `STACK_BUDGET`,
  [unwind.js:320-350](../../src/core/interpreter/unwind.js#L320); the doc of `compiledStack`,
  [unwind.js:266-273](../../src/core/interpreter/unwind.js#L266)). The measure is a recursion run until
  the engine stops it, shaped as the emitter writes a procedure that calls, narrow and wide, the lesser
  taken; each is a ring of 32 functions, because a single recursing function is optimized partway down
  (after about 400 calls on V8, 1,500 on SpiderMonkey) and its frames shrink, which made a Worker's
  figure vary from 43,700 to 60,600 ([stack_capacity.js:1-37](../../src/core/interpreter/stack_capacity.js#L1)).
  More than 65,536 has not been shown to help, and a sixteenth of it made the canonical suite 12%
  slower under the tier (`ack` and `divrec` nearly seven times) ([unwind.js:320-333](../../src/core/interpreter/unwind.js#L320)).
- **A procedure entered with the whole room runs** (R170, found by task 146's sweep of smaller limits). One whose frame and
  arguments need more than the whole room — a rest parameter given a long list by `apply`, as in
  `(apply f (make-list 70000 0))` — moved and was called again forever; at a budget of 1,024 slots the
  compiler built ahead took over 180 s instead of 8.4 ms. The move test is therefore
  `$d < 0 && $stack.flushable && $stack.room < $stack.limit` (the `fib` excerpt in §5).
- **Moved frames as one frame.** Pushed one each, the interpreter's frame stack grew as deep as the
  recursion, and every call from compiled code into an interpreted procedure copies that stack into a
  nested run: compiled `map` with an interpreted procedure took 1 s on 20,000 elements and ran out of
  memory on 100,000. As one linked `MovedFrames`
  ([frames.js:1358-1420](../../src/core/interpreter/frames.js#L1358)), 110 ms on 100,000 and 0.8 s on a
  million, where the interpreter takes 4.5 s ([compiler_design.md:1200-1206](../compiler_design.md#L1200)).
- **Segments.** The interpreter resets the room whenever it calls compiled code
  (`openCompiledSegment`, [unwind.js:391](../../src/core/interpreter/unwind.js#L391)); anything else
  that calls Scheme from JavaScript turns moving off (`suspendFlush`), since it would take the sentinel
  for a value. A nested run that passes unwinds on continues its caller's segment less a fixed
  `NESTED_RUN_ROOM` of 256 slots, measured at about 214 slots a level
  ([unwind.js:372-381](../../src/core/interpreter/unwind.js#L372)), so recursion alternating between
  tiers goes as deep as either alone: 100,000 levels in 169 ms against the interpreter's 135 ms, where
  it used to overflow at about 575.

## 8. Tail calls

A compiled tail call returns the interpreter's own `TailCall`
([values.js:780](../../src/core/interpreter/values.js#L780)), "which is why an interpreted procedure
and a compiled one are interchangeable at a call site in either direction"
([runtime.js:1476-1479](../../src/compiler/runtime.js#L1476)); R17 records this as unanticipated:
"Mixed-tier mutual tail recursion therefore works in both directions with no boundary code."

**Direct tail calls while there is room** (task 26). Every tail call made as a plain JavaScript call,
with no bound and unsoundly, was worth 1.2–1.4x on six programs (R73). The unsound version failed
twice: chains that never return (`cpstak`, `fft`) overflowed the stack; and `fibc` ran 2.6x slower,
because a continuation called directly throws where a returned `TailCall` let the interpreter
reinstate it. Also, a bound counted in calls does not bound the stack (a 60-local procedure filled V8's
stack in about 730 calls, a 200-local one in 400), and a count reset at each non-tail call bounds each
chain rather than the total (132 levels of recursion instead of 10,385). So a tail call is made
directly only to a compiled procedure's raw entry or a primitive, and only while `$d > 0`, the same
room the deep-recursion budget uses; otherwise it returns a `TailCall` through the helper `tailCall`,
which also reports a non-procedure ([runtime.js:943](../../src/compiler/runtime.js#L943)). From
`emit-transfer!` ([emit.scm:3086](../../src/compiler/emit.scm#L3086)) and the rendering of a
`tail` statement ([emit.scm:543-563](../../src/compiler/emit.scm#L543)):

```javascript
if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] !== undefined) { $stack.room = $d; return $t3($t1, v); } return $tailCall($t2, [$t1, v]);
```

(from `scale-all` in §13, regenerated at `224bf8b`). The entry's mark is tested against `undefined`
rather than for truth since task 157 (2026-11-28): after task 142 a nested procedure's mark is its
lambda's descriptor, an object, and V8 tests the truth of a value that is sometimes an object more
slowly — a chain of three tail calls took 8.9 ns against 7.9, ten mutual ones 100.7–102.2 ns against
87.2–88.6 ([emit.scm:552-557](../../src/compiler/emit.scm#L552)). The room is tested before the callee is read, because the other order made
`earley` slower than before direct calls existed; the twin always takes the fallback, which "halves
what direct calls add to the generated code" ([emit.scm:548-550](../../src/compiler/emit.scm#L548)):
4.5–6% for about 1,200 tail call sites in the libraries and the compiler
([compiler_design.md:907-909](../compiler_design.md#L907)). A capture beneath a direct
tail call needs nothing from the caller, whose continuation is its callee's
([emit.scm:3077-3079](../../src/compiler/emit.scm#L3077)). Direct tail calls do appear in a JavaScript
stack trace; the room bounds how many.

**`apply` in tail position** (P4.3, 2026-12-05). R7RS makes `apply`'s call of its procedure a tail
call. A call of the primitive `apply` with two to five operands is expanded to the runtime's
`R.applyList` … `R.applyList3`, by the number of separate arguments, which call a compiled raw entry or
a primitive directly with up to four list elements spread (`apply-expansions`, [inline.scm:560](../../src/compiler/inline.scm#L560);
`applyList`, [runtime.js:1090](../../src/compiler/runtime.js#L1090)). In tail position the fast form
returns what the helper returns while `$d > 0` and the helper's frame is counted
(`APPLY_CALL_ROOM` = 16 slots, [runtime.js:1061-1070](../../src/compiler/runtime.js#L1061)), so a chain
of tail calls through `apply` runs out of room and falls back to the trampoline in bounded space
(`emit-tail-apply!`, [emit.scm:3019-3034](../../src/compiler/emit.scm#L3019)). A list of two went from
49.4 to 19.4 ns (a direct call is 7.4), an argument before a list of one from 104.3 to 18.7 ns.
Fixed on the way: `apply` of an improper list passed a `.` symbol, in both tiers, and compiled
recursion through `apply` 30,000 deep overflowed the JavaScript stack. The plan's other half, a
`case-lambda` core form with one entry per arity, was not built: dispatch on `arguments.length`
costs 0.8 ns, and what made a two-clause `case-lambda` 22.4 ns a pair against 11.4 for fixed arity
was V8 declining to inline a 1,732-byte function (R207; considered_and_rejected.md §11.4).

## 9. Operands in the interpreter's order

R7RS leaves operand order unspecified, but the interpreter, which is the reference semantics, evaluates
the operator first and then the operands left to right. Compiled, a global read or a boxed local's
read is an *expression* written into the call and so evaluated after every operand to its right;
`(list g (f))` with `f` assigning `g` gave `(5 10)` compiled and `(0 10)` interpreted. `emit-operands!`
([emit.scm:1602](../../src/compiler/emit.scm#L1602)) moves such an operand into a temporary
whenever a later operand could have an effect — anything but a literal, a variable read or a lambda
(`effectful?`, [emit.scm:1621](../../src/compiler/emit.scm#L1621)). The differential fuzzer found the
bug in its first long run: six programs in 5,000, one cause
([compiler_design.md:463-474](../compiler_design.md#L463)).

## 10. `this` in compiled code

A JavaScript method call's receiver is `this` in Scheme. The interpreter binds it per application in
the `THIS` register; compiled code reads a cell, `methodReceiver`
([values.js:1006](../../src/core/interpreter/values.js#L1006)), which each interpreter run and each
JavaScript entry with a receiver sets and restores (task 103). Lowering gives a lambda that reads
`this` — itself or in a lambda inside it — a local bound on entry to `R.thisAt(outer)`: the running
receiver, or the one the enclosing lambda took ([ir.scm:1297-1358](../../src/compiler/ir.scm#L1297);
`thisAt` and `thisOf`, [runtime.js:1898-1921](../../src/compiler/runtime.js#L1898)). Frames save it and
closures capture it like any local. Procedures that never read `this` pay nothing. Since P3.3
(2026-12-04) the two are called as JavaScript calls a function, never through a call's protocol,
which they had been: a read of `this` was a Scheme call with its stack-room store and settle test.

**Methods compiled** (P3.3). The tier's compiled closures had run through the interpreter whenever
JavaScript called them as methods — the method-call entry, `SCHEME_RAW_METHOD_CALL`
([values.js:75](../../src/core/interpreter/values.js#L75)), was left as the interpreted closure made it,
which was 65% of `dom-scene`'s profile samples (R193). Now a compiled `define-class` method runs
compiled when called as a method; compiled code calls a compiled method through the runtime's
per-count method helpers (`R.invoke0` … `R.invoke5`, [runtime.js:434](../../src/compiler/runtime.js#L434))
by its entry, the method's frame taken from its caller's room, so recursion through methods moves to
the heap like any other (R196: it had overflowed between 1,000 and 10,000 deep); and a moved frame
re-called is given its receiver back (`withReceiver`, [runtime.js:1443](../../src/compiler/runtime.js#L1443);
R198). A method reading a field went from 428.5 to 10.9 ns (39x), a call of another method on `this`
twice from 1,464 to 36.8 ns, `super` from 920.6 to 46.2 ns; `dom-scene` under the tier from 67.3 to
7.15 ms. The plan's other two parts were not built (considered_and_rejected.md §11.1): a `$self`
first parameter, since a field-reading method at 10.9 ns is within 5 ns of the accessor and the
parameter would change the arity JavaScript sees; and records compiled for a closed world, since the
premise — `gcbench` spending 60% in records (R158) — was gone: built ahead it ran in 1,235 ms against
the tier's 1,203, and what an inline constructor costs was the whole difference measured (R200).

## 11. Raising from compiled code

`raise`, `raise-continuable` and `error` *as primitives* do not raise: they return a *pending raise*,
a `TailCall` whose function is a `RaiseNode` and whose arguments carry the exception
(`pendingRaise`, [ast_nodes.js:1056](../../src/core/interpreter/ast_nodes.js#L1056)). The interpreter
performs it by running the node. Compiled code continues any pending call by calling its function's
raw entry, and `RaiseNode`'s raw entry, `raiseFromCompiledCode`
([ast_nodes.js:1088](../../src/core/interpreter/ast_nodes.js#L1088)), *throws* to the nearest run,
which recognizes it (`takeCompiledRaise`) and performs it from where it called compiled code (task 28;
[interpreter.js:587-593](../../src/core/interpreter/interpreter.js#L587)).

**Until P1.4 (2026-12-03)** that was exactly the interpreter's raise because "compiled frames never
hold a handler or a wind": a procedure naming `with-exception-handler`, `guard`, `parameterize` or
`dynamic-wind` was not compiled in the tier, so every handler and wind in force where compiled code
raised was on the frame stack of the run beneath it. A *continuable* raise reaching compiled code was
refused with an explanation, since the handler's value would be delivered to a frame the throw had
left. Ahead of time the handlers were already a runtime list (§21).

**Since P1.4 the winds and the handlers are Scheme lists in both tiers.** `dynamic-wind`,
`with-exception-handler`, `raise` and `raise-continuable` of `(scheme core)` are Scheme procedures over
two lists the runtime holds, `windList` and `handlerList`
([unwind.js:1282](../../src/core/interpreter/unwind.js#L1282),
[unwind.js:1348](../../src/core/interpreter/unwind.js#L1348); `winds.scm`, `handlers.scm`, included at
[core.sld:10-11](../../src/core/scheme/core.sld#L10)). A handler is installed for an extent
`dynamic-wind` makes, as `(handler . winds)`; `raise` leaves the extents between it and its handler
before calling it, and `raise-continuable` calls its handler where it is, with the handlers outside
in force ([handlers.scm:1-23](../../src/core/scheme/handlers.scm#L1)). So the six names left
`control-globals`, which now holds only `call/cc`, `call-with-current-continuation`,
`call-with-values`, `eval`, `call-with-escape-continuation`, `exit` and `emergency-exit`
([ir.scm:96-123](../../src/compiler/ir.scm#L96)), and the compiled `raise-continuable` of `(scheme base)`
works: a handler's value is the raise's, in compiled code, in both tiers. A raise that a primitive
returns, or an error JavaScript throws, while a handler installed above the run's entry is in force is
handed to the Scheme `raise` (`errorRaiser`, `hasHandlerAbove`;
[interpreter.js:595-598](../../src/core/interpreter/interpreter.js#L595)). The interpreter's own frames
for winds and handlers remain for what the interpreter builds itself, and a continuation invoked
across compiled and interpreted frames travels `windList` (`invokeContinuationFrom`,
[frames.js:385](../../src/core/interpreter/frames.js#L385)). Across the system's own Scheme the tier
now declines no procedure for a control form: none of `(scheme core)`'s 137 procedures, the
expander's 122, the reader's 70, the library system's 75 or the compiler's 439. The gains the plan
reported for it were partly a benchmark's error path: `event-loop` 3.17x (81.00 to 25.57 ms) stands,
but `symbolic-rewriter`'s 4.03x measured a raise and catch made every iteration (R208). The refusal of
a continuable raise is still in `raiseFromCompiledCode`, and its comment
([ast_nodes.js:1062-1081](../../src/core/interpreter/ast_nodes.js#L1062)) still says compiled
procedures never establish handlers or winds, which is stale; the escape regions of P6.2 found two
more such comments in `unwind.js` (R218).

**Calling a non-procedure** is reported as the interpreter reports it. Each call whose value is wanted
tests `typeof callee !== 'function'` as a statement of its own: written into the call expression it
cost `divrec` 9%; as a statement 2–4.5%; catching the failure in a `try` cost nothing on compiled
callees but 15% on calls into interpreted procedures, which is how the compiled library calls a page's
callbacks (`emit-call!`, [emit.scm:2655-2687](../../src/compiler/emit.scm#L2655)). Since tasks 177 and
178 (2026-12-05) `apply` of a non-procedure and `call-with-values` given one are also reported as the
interpreter reports them, the latter with both operands checked before either is called
(`procedure-check` in `ir.scm`; `emit-argument-check!`,
[emit.scm:2146](../../src/compiler/emit.scm#L2146); `callWithValuesArgument`,
[runtime.js:976](../../src/compiler/runtime.js#L976)).

## 12. Boxing, and why copying was wrong

A spilled frame copies each local's value, but Scheme shares the *binding*: an assignment after a
capture must be seen when the continuation is invoked again, and by every closure over the variable.
Copying is right for temporaries, which are always written before they are read, and wrong for
anything the program names. So an assigned local is held in a one-element array and the frame copies
the reference ([lift.scm:259-272](../../src/compiler/lift.scm#L259)). This was a soundness bug in the
tier from the time the capture protocol landed until task 8 (R49). Measured cost 2–7%; the alternative,
declining every procedure with an assigned local, cost 16.05x on the declining-cost vector against
4.40x for boxing ([compiler_design.md:528-537](../compiler_design.md#L528)). Every reason a local is
boxed is decided in one place, `plan-lifting` ([lift.scm:250](../../src/compiler/lift.scm#L250)):
assigned locals; `letrec` names a *sibling* refers to (`sibling-references`,
[lift.scm:280](../../src/compiler/lift.scm#L280)); and internal definitions a nested procedure refers
to (`defined-and-captured`, [lift.scm:313](../../src/compiler/lift.scm#L313)). Since task 165
(2026-11-29) a loop placed inside the procedure that enters it (§14) does not count as a nested
procedure there: its parameters are the procedure's locals, so a definition only such a loop refers to
is not boxed. Boxed, the vector `array1`'s `create-x` fills in a `do` loop was read from its box at
every iteration ([lift.scm:300-312](../../src/compiler/lift.scm#L300)); unboxed, `array1` ran 1.10–1.13x
faster under the tier and up front and 1.21–1.23x built ahead. Since P4.1 (§27) most internal
definitions never reach this rule: those whose values are lambdas, never assigned and defined once,
become `letrec` groups, and only a sibling's reference boxes one; a box read was found cheap in V8, and
a box costs where it hides a procedure from the lowering (R205).

## 13. Lambda lifting

Because every procedure is emitted twice, and each form used to contain both forms of every nested
procedure, a lambda at depth *d* appeared about 4^d times — measured at 4.2x per level;
`earley.scm:make-parser` reached 3.6 MB of generated source
([lift.scm:3-10](../../src/compiler/lift.scm#L3)). The first diagnosis, closures, was wrong: most of
the nesting was `let`, which the expander produces as an immediately applied lambda, so `let*` made
one level per clause and the deepest procedure in the corpus had 29 levels (R47). Lowering now reduces
`((lambda (a b) body) x y)` to bindings, the body taking the call's tail position
([ir.scm:1364](../../src/compiler/ir.scm#L1364)), which took that procedure to seven levels
([driver.scm:236-245](../../src/compiler/driver.scm#L236)). Since P7.2 (2026-12-07) the interpreter
does the same with such a `let`: it applies it as itself and makes no closure
([interpreter_foundations.md](interpreter_foundations.md) §2).

The remaining nested procedures are emitted **once, at the top of the unit, as a factory over their
free variables** (task 10), called as `$t1 = $mk$fn0(factor)`; variable references inside do not change,
"which is what makes it cheap: the inner function closes over the factory's parameters, and those have
the names the body already used" ([lift.scm:12-28](../../src/compiler/lift.scm#L12)). Free variables
pass by value because an unassigned one cannot be observed to differ from a copy and an assigned one is
already a box. `letrec` self-reference needs nothing — the factory binds the name before returning —
while mutual reference boxes only the names a sibling mentions: in `map`, `loop` reads `any-null?`,
`all-cars` and `all-cdrs`, so those three are boxed and `loop` is not
([lift.scm:37-50](../../src/compiler/lift.scm#L37); the header's example factory, at
[lift.scm:16-21](../../src/compiler/lift.scm#L16), still shows the two functions and `$resume` of
before task 142). Lifting is what makes liveness sound (§6): a
nested procedure cannot read a frame's locals invisibly.

Program `lift.scm`, `(define (scale-all v factor) (vector-map (lambda (x) (* x factor)) v))`, built
with `node repl.js --build lift.scm -o lift.mjs` at `224bf8b`. (The snapshot's excerpt used `map`,
which cp0 now rewrites as a loop at the call site, §26; `vector-map` is not one it rewrites.)

```javascript
const $fn0$i = R.compiledLambda("anonymous", E);
function $mk$fn0(factor) {
  const $fn0 = { "anonymous": function (x) {
    let $t0;
    if (arguments.length !== 1) R.wrongArity("anonymous", 1, false, arguments.length);
    $t0 = ((typeof x === 'number' && typeof factor === 'number' && (!Number.isInteger((x * factor)) || (Number.isSafeInteger((x * factor)) && (x * factor) !== 0 && Number.isInteger(x) && Number.isInteger(factor)))) ? (x * factor) : $mul(x, factor));
    return $t0;
  } }["anonymous"];
  $fn0[$RAW] = $fn0; $fn0[$PRIM] = $fn0$i;
  return $fn0;
}
const $proc = { "scale-all": function (v, factor) {
  let $t1, $t2, $t3;
  if (arguments.length !== 2) R.wrongArity("scale-all", 2, false, arguments.length);
  const $d = $stack.room - 13;
  $t1 = $mk$fn0(factor);
  $t2 = (C0.v ?? G0());
  if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] !== undefined) { $stack.room = $d; return $t3($t1, v); } return $tailCall($t2, [$t1, v]);
} }["scale-all"];
```

`scale-all` makes only tail calls, so it reserves room (`$d`) but has no move-to-heap test on entry.
At the snapshot a closure was two functions plus its twin, made at every creation (`R.markProcedure`
and `$fn0$js.$resume = $fn0$r` inside the factory), 15 ns a closure where plain JavaScript's costs a
few — assessment item B ([compiler_assessment_2026-10-18.md:70-76](../compiler_assessment_2026-10-18.md#L70)).
Task 142 (2026-11-27) made it one function: its own raw entry, marked by its lambda's descriptor,
`$fn0$i`, made once with the unit; its twin is the unit's, made once rather than with each closure, and finds what the factory gave the fast form in the frames it saves ([emit.scm:5262-5291](../../src/compiler/emit.scm#L5262)); making a closure fell
from 18.8 ns (15.8 after task 143) to 4.0 ns (§4). A lambda with no free variables is made once and
kept on its factory, `($mk$fn0.$one ??= $mk$fn0())` (P5.1; `emit-closure!`,
[emit.scm:1639-1646](../../src/compiler/emit.scm#L1639); the `callcc` excerpt in §6).

## 14. Loops

A trampolined tail call costs an allocation and a return per iteration — about 95 ns an iteration of
an empty compiled loop, and most of a compiled `assq` on a two-entry list
([ir.scm:402-408](../../src/compiler/ir.scm#L402)). Lowering decides the loop shapes and hands them to
the emitter as flags (task 18; [compiler_design.md:624-659](../compiler_design.md#L624)):

- **A self tail call** reassigns the parameters and jumps: `continue` in the fast form, `$pc = 0` in
  the twin. For a `letrec`- or internal-definition-bound procedure this requires the name never be
  assigned and be defined once, which is known only at the end of lowering, so calls are tagged as seen
  and untagged later (`confirm-local-loops!`, [ir.scm:708](../../src/compiler/ir.scm#L708)). For a
  top-level procedure calling its own global the jump is guarded at run time on the binding: the callee
  is the procedure itself (as a build binds it) or a closure whose raw entry is this code (as the tier
  and prebuilt tables bind it) (`self-loop-test`, [emit.scm:3142](../../src/compiler/emit.scm#L3142)).
  Guarded on identity alone, the jump was taken only in builds, and `takl` under the tier took twice
  its built time (R161, task 133).
- **A `letrec` loop entered once in tail position** — a named `let`, a `do`, the loop in `assq` — is
  emitted inside the procedure that enters it when its name is used only by that entry and its own
  looping calls (`inline-loop?`, [ir.scm:568](../../src/compiler/ir.scm#L568)); its parameters
  become the enclosing procedure's locals and entering it allocates nothing. The project's term for
  this in task 18 is contification. The expander produces a named `let` as `((letrec ((loop L)) loop)
  a b)`; lowering rewrites it to `(letrec ((loop L)) (loop a b))` so that the group's body is the
  entering call (`lower-named-let-call`, [ir.scm:1507](../../src/compiler/ir.scm#L1507)).
- **Jumps to enclosing loops** (task 110): a tail call from an inline loop's body to a loop around it
  is a jump to that loop's label, provided every loop between is inline; tagged tentatively and settled
  group by group (`settle-enclosing-jumps!`, [ir.scm:515](../../src/compiler/ir.scm#L515)). Found
  building the evaluator in Scheme, which ran 2.5x slower without it.
- **The same loop where its value is wanted** (task 149, 2026-11-25): `(+ 1 (let loop ...))`, or a
  loop in another's body that the outer loop goes round after. `inline-loop?` marks such a group
  `value`: each way out of its body puts its value in a temporary and leaves, by `break` out of its
  labelled `for` in the fast form and by a jump to a join block in the twin (`emit-return!`,
  [emit.scm:2858](../../src/compiler/emit.scm#L2858)). Before this, `simplex`, whose matrices are 6 by 5,
  made 41 closures for its 20 loops; 141 of the canonical suite's 449 loops, and 159 of the corpus's
  1,011, have the shape. The list class ran 1.04–1.05x faster in both tiers, `triangl` 1.26–1.35x,
  `destruc` 1.21–1.34x, `simplex` 1.16–1.23x, and a loop whose value is wanted 2.3–3.0x in
  `run_codegen.js`. Its first version named the wrong temporaries when a frame was saved in the other
  arm of an `if` around a raw-double loop (R171, §5).
- **Such a loop lifted flat** (P1.5, 2026-12-04). A value-position loop that itself contains a placed
  loop is marked `lifted` ([ir.scm:584](../../src/compiler/ir.scm#L584)) and emitted as a unit-level
  helper taking its free variables and parameters directly, with no factory, no closure and, when the
  helper cannot suspend, none of the call protocol (`emit-lifted-loop!`,
  [emit.scm:1661](../../src/compiler/emit.scm#L1661); `render-lifted-loop`,
  [emit.scm:5233](../../src/compiler/emit.scm#L5233)). Task 149 had made `fft` and `simplex` 0.89–0.91x
  on JavaScriptCore; the plan blamed the inline checks of tasks 160–166, but bisection found task 149:
  placing nested loops inline took `fft`'s `four1` from 8,889 to 22,437 bytes of JavaScriptCore
  bytecode, past its 10,000-byte limit for inlining into a caller, and `simplex` to 87,230 bytes, past
  its 60,000-byte limit for the optimizing tier (R192). Lifted: JavaScriptCore `fft` 1.228x and
  `simplex` 1.538x, V8 1.012x and 1.176x, SpiderMonkey 1.054x and 1.184x; leaving the loops as
  closures instead cost V8 0.934x.

Reassigning parameters in place is sound only because every nested procedure is lifted and receives
its free variables by value or box, so a closure made in one iteration holds that iteration's values;
each iteration re-runs the boxing a fresh call would.

Program `loop.scm`, `(define (count-down n) (let loop ((i n) (acc 0)) (if (= i 0) acc (loop (- i 1)
(+ acc i)))))`, built with `node repl.js --build loop.scm -o loop.mjs` at `224bf8b`:

```javascript
const $proc = { "count-down": function (n) {
  let i, acc, i_small, acc_small, $u0, $u1, $u2, $t0, $t1, $t2;
  if (arguments.length !== 1) R.wrongArity("count-down", 1, false, arguments.length);
  i = n;
  acc = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof acc === 'number' && (acc | 0) === acc) !== false) {
    i_small = i | 0;
    acc_small = acc | 0;
    $leave1: {
    $smalls1: for (;;) {
    if (!((typeof i_small === 'number' && (i_small | 0) === i_small) && (typeof acc_small === 'number' && (acc_small | 0) === acc_small))) { break $leave1; }
    $u0 = (i_small === (0));
    if ($u0) {
      return acc_small;
    } else {
      $u1 = (i_small - (1));
      $u2 = (acc_small + i_small);
      i_small = $u1;
      acc_small = $u2;
      continue $smalls1;
    }
    }
    }
    i = i_small;
    acc = acc_small;
  }
  $loop2: for (;;) {
  $t0 = ((typeof i === 'number' && "number" === 'number') ? i === 0 : $numEq(i, 0));
  if ($t0 !== false) {
    return acc;
  } else {
    $t1 = /* … inline (- i 1), as in fib … */;
    $t2 = /* … inline (+ acc i) … */;
    i = $t1;
    acc = $t2;
    continue $loop2;
  }
  }
} }["count-down"];
```

The procedure calls nothing, so it has no stack-room code. Because this is a program built ahead of
time whose `=`, `-` and `+` are imports of a closed unit, the primitive guards are absent (§17). The
first loop is the **copy on small integers** (task 141, 2026-11-26): a loop that calls only inlined
primitives first runs as a copy holding its integers as 32-bit — `i | 0` on entry, a test at the head
of each iteration, JavaScript's own operators — and leaves for the general loop, with the values it
has, when one stops fitting. Every arithmetic expansion of the general loop tests for small integers
and else for an exact result and calls the general operation if neither holds; with that call in the
loop, V8 kept its integers tagged and rechecked them at every step, though the call was never made
([emit.scm:3410-3420](../../src/compiler/emit.scm#L3410)). `sum` ran 2.29–2.41x faster in both tiers,
`mbrot` 1.63–1.64x, the fixnum class 1.24–1.26x. The first version cost what it was assumed not to:
the head-of-iteration test, unconverted on entry, made a loop alone 10.37 µs against 5.05 when V8 did
not inline it (R173), and a copy that was never entered, or held only a counter, made `mbrotZ` 12%
slower, the doubled body using up V8's inlining budget (R174; `small-operands`,
[emit.scm:3773](../../src/compiler/emit.scm#L3773)). The copy's variables are its own, `i_small` and
`acc_small`, and its temporaries `$u` (§5): sharing variables with the general loop, JavaScriptCore,
which predicts types from all of a variable's uses, ran `sum`'s copy at 2.36 s per 100,000 iterations
against 0.74 s on its shell and 2.31 against 0.67 in Safari (R182; `copy-variable!`,
[emit.scm:1407](../../src/compiler/emit.scm#L1407)).

**Loops on raw doubles.** An inexact real whose value is an integer is a `Flonum` box (§15), so a loop
over inexact reals allocated whenever a variable landed on an integer, and V8, seeing a variable
sometimes a double and sometimes a box, stopped holding it in a register: "a loop over integral doubles
ran ten times slower boxed than raw" ([emit.scm:3394-3408](../../src/compiler/emit.scm#L3394)). So the
fast form runs a second copy of such a loop first, on raw doubles (`emit-loop-copy!`,
[emit.scm:4099](../../src/compiler/emit.scm#L4099), which since task 141 also makes the copy on small
integers), for a loop whose body calls nothing but inlined primitives and itself (so no capture can
occur in it, and no frame can save a raw double), which holds an inexact constant, and whose variables
provably stay inexact (a fixed point over its looping calls). It is entered when its variables arrive
inexact and its operators are intact; it exits by `break`, boxing what it returns after the loop; an
operator rebound mid-loop boxes the variables and continues in the ordinary loop that follows. A box
made in a branch that never ran made `sumfp`'s loop seven times slower, because V8 then stopped holding
the variables raw (R120). Program `flo2.scm`, `(define (fsum n) (let loop ((x 0.) (acc 0.)) (if (>= x
n) acc (loop (+ x 1.) (+ acc (* x 0.5))))))`, built with `node repl.js --build flo2.scm -o flo2.mjs`
at `224bf8b`:

```javascript
x = K[0];
acc = K[1];
if (((typeof x === 'number' && !Number.isInteger(x)) || x instanceof R.Flonum) && ((typeof acc === 'number' && !Number.isInteger(acc)) || acc instanceof R.Flonum) && (typeof n === 'number' || n instanceof R.Flonum) !== false) {
  x_double = +(typeof x === 'number' ? x : x.value);
  acc_double = +(typeof acc === 'number' ? acc : acc.value);
  $u0 = +(typeof n === 'number' ? n : n.value);
  $doubles1: for (;;) {
  $u1 = (x_double >= $u0);
  if ($u1) {
    break $doubles1;
  } else {
    $u2 = (x_double + (1));
    $u3 = (acc_double + (x_double * (0.5)));
    x_double = $u2;
    acc_double = $u3;
    continue $doubles1;
  }
  }
  return R.inexactReal(acc_double);
}
$loop2: for (;;) {
/* … the ordinary loop, on Scheme values … */
```

At the snapshot the comparison with `n`, a parameter not known to be real, was made on the value boxed
again at every iteration, `$t0 = R.inexactReal(x)` (Doc/code discrepancy 10 of the snapshot). Since
task 88 (2026-11-27) the copy holds a double of an outer local it compares with, its *partner*,
tested real on entry and converted once (`$u0`; `double-partners`,
[emit.scm:3969](../../src/compiler/emit.scm#L3969)): a loop with an inexact bound ran 4.0x faster in
`run_codegen.js` (117 ns against 469). The same task gave a procedure whose values are provably inexact
and that calls only itself a raw-double entry of its own: `fibfp` 3.25x under the tier and 3.21x built
ahead. P6.4 generalized that entry to procedures calling one another, and made raw copies of loops over
complex numbers and of loops writing vectors (§32). The inexact constants `1.` and `0.5` are written as
raw doubles. The analysis and emitter for this cost "about 600 KB of [the compiler's] prebuilt image"
([compiler_design.md:694](../compiler_design.md#L694)).

## 15. Inlined primitives that still honour redefinition

**The expansions.** `inline.scm` holds a table, each entry `(name arity test value [applies?])`: `test`
the run-time condition under which the fast path is the primitive's answer, `value` the fast path
([inline.scm:21-36](../../src/compiler/inline.scm#L21); the table, `inline-expansions`,
[inline.scm:1042-1336](../../src/compiler/inline.scm#L1042)). Every other operand shape — a rational, a
`BigInt`, a complex, a wrong type — takes the real primitive, "so the numeric tower's semantics are
preserved rather than approximated" ([inline.scm:9-13](../../src/compiler/inline.scm#L9)). The
motivating profile: 25% of the first tier's time in primitive calls, 17% in its own code (R18).

At the snapshot the entries covered `+ - *` and the five comparisons; `car`, `cdr`, `cons`, `pair?`,
`null?`, `not`, `eq?`; `vector-ref`/`vector-set!` through runtime helpers, since inline checks had
been slower than the primitive (R72, task 25); `vector-length`; `quotient`, `remainder`, `modulo` on
two integer numbers and a nonzero divisor, because V8 in Node inlined the division primitives and V8
in Chrome did not (task 105); `eqv?` only against an operand whose identity is its value — a symbol,
boolean, `'()` or character — decided at compile time by `applies?`
([inline.scm:261-300](../../src/compiler/inline.scm#L261)), which is the shape `case` expands to:
symbol dispatch went from 15–207 ns to 1.3–10 ns a call (task 23); and character comparisons of two
and three operands and the type predicates ([inline.scm:301-370](../../src/compiler/inline.scm#L301)),
which made the compiled reader 0.69 of its time (task 54). Since then, in order:

- **Task 159** (2026-11-28): `eqv?` against an exact integer in the safe range is `===`
  (`eqv-by-identity?`, [inline.scm:280](../../src/compiler/inline.scm#L280)), so `case` on integers is
  too: an eight-clause `case` 1.5–1.9 ns against 46.7–46.8.
- **Task 160**: `vector-ref` inline at each site, and `+ - *` of more than two operands folded pairwise.
  The cause was V8 keeping one type-feedback record per function for every caller: the shared
  `vectorRef` helper carried the compiler's own vector reads into `puzzle`, and `addReals` cost
  `nucleic` 611 ms up front against 3 ms built ahead, though the generated code was identical (R185).
  Up front over built ahead, `cpstak` went from 1.35 to 1.02, `puzzle` 1.13 to 1.06, `earley` 1.10 to
  1.01; `nucleic` ran 1.21–1.28x faster in every column.
- **Task 162**: `vector-set!` inline (`vector-index-test`, [inline.scm:403](../../src/compiler/inline.scm#L403)):
  `triangl` 1.08–1.16x on V8, `array1` 1.38x on SpiderMonkey — but `array1` 1.15–1.20x *slower* on V8,
  its vector read from a box at every turn of a placed loop, which task 165 fixed (§12).
- **Tasks 164 and 166**: `odd?`, `even?`, `zero?`, `positive?`, `negative?` became primitives, no longer
  procedures of `(scheme base)`, and inline, at first only for exact integers (`odd?` of a small
  integer 12.9 → 1.2 ns; `maze` and `destruc` 1.22–1.25x) and then for an inexact integer's box too,
  after `ray` and `simplex` ran 4–5% slower (`positive?` of a boxed inexact integer 24.2 → 2.8 ns).
- **Task 161** (`maze` in Firefox and Safari): `exact-integer?` inline; a quotient is `| 0` of the
  division of two 32-bit integers, and `Math.trunc` otherwise, since Safari's JavaScriptCore computed
  the inline `%` on doubles (`fmod`, 23% of its samples) and `Math.trunc` alone made V8 run `bv2string`
  1.08–1.15x slower (R186). `maze` built ahead ran 1.82x faster in Safari, 1.19x in Firefox.
- **P2.1** (2026-12-04): `/` (inexact, or two exact integers that divide), unary `-`, `min` and `max`
  (now primitives of `math.js`, `extremaPrimitive`, no longer Scheme), `abs`, `sqrt`, `exp`, `log`,
  `sin`, `cos`, `tan`, `atan` on inexact operands, `floor`, `ceiling`, `round` (half to even),
  `truncate`, `exact`, `inexact`, `list` of up to eight operands as nested `Cons`, `set-car!`,
  `set-cdr!`, the bytevector accessors, and `string-append` of up to eight. `min`/`max` 372.1 → 7.6 ns,
  exact `/` 168.0 → 5.4 ns; `destruc` 1.72x, `bv2string` 1.37x, `nboyer` 1.23x; the compiler's
  prebuilt image 240 KB smaller.
- **P2.2**: SRFI 151's `bitwise-and`, `-ior`, `-xor` and `bit-set?` inline (`bitwise-expansions`,
  [inline.scm:990](../../src/compiler/inline.scm#L990)), over task 152's representation (within 32 bits
  by JavaScript's operators, up to 2^53 as two halves, `BigInt` only past that); with it the runtime's
  rationals small enough became two JavaScript numbers (§10 of
  [interpreter_foundations.md](interpreter_foundations.md)).
- **P2.3**: `string-length`, `string-ref` and `string-set!` inline
  ([inline.scm:1299-1324](../../src/compiler/inline.scm#L1299)), a character made by `R.makeChar`, which
  returns a preallocated one for ASCII.
- **P4.2**: `values` inline; **P4.3**: `apply` (§8); **P4.4**: `equal?` against a literal of up to 12
  nodes and `memv`/`member` against a literal list of up to eight, expanded into the comparisons, only
  where the name is fixed — not at the REPL (`literal-comparison-expansions`,
  [inline.scm:586-710](../../src/compiler/inline.scm#L586)): `equal?` against a list of three 44.3 →
  6.0 ns, `memv` 25.7 → 1.35 ns.
- **P3.1**: interop at each site (§34).
- **P2.4**: `case` as a `switch` (§30).

**Arithmetic.** `numeric-arithmetic` ([inline.scm:126](../../src/compiler/inline.scm#L126)) emits the
JavaScript operator when both operands are numbers and the result needs no deciding — non-integral
(inexact), or a safe integer from two integers (exact) — and the runtime's `add`/`sub`/`mul`
([runtime.js:835-873](../../src/compiler/runtime.js#L835)) otherwise, small enough for V8 to inline,
which decides exactness and boxes an integral inexact. A sum or difference first tests two 32-bit
integers, `typeof x === 'number' && (x | 0) === x`, as an alternative inside the same condition: "once
it holds V8 keeps the operands and the result as 32-bit integers, checking only for overflow" — `sum`'s
loop ran at plain JavaScript's speed, from 1.8x (R162, task 124). A separate conditional before the
general one was as fast but lengthened procedures past V8's inlining budget (`triangl` 3–5% slower).
Since P1.5 `typeof x === 'number'` is tested once for both alternatives (compare the `(- n 1)` of
§5's `fib` with the snapshot's). Against an inexact constant the result is inexact whatever the other
operand, so a box is unwrapped inline (`against-inexact-constant`,
[inline.scm:76](../../src/compiler/inline.scm#L76)) — `fibfp`'s `(- n 1.)`; doing that for every
generic operation was tried for `fft` and was slower (R121). Since task 148 (2026-11-25) `+ - *` of
two inexact complex numbers take a path of their own before the tower's (`addComplex`,
[runtime.js:708](../../src/compiler/runtime.js#L708)), and `real-part`/`imag-part` are inline: `mbrotZ`
2.2–2.5x.

**Knowing the name still denotes the primitive.** Scheme allows `car` to be redefined, and the
expansion must be correct every time it runs. Asking the environment at each use was "a hash lookup
per `car`, and it was most of what compiled code did": removing every guard, unsoundly, made `call`
1.96x and `fixnum` 1.93x faster (R61). Caching the answer in a procedure lasts only until its next
call, which in `fib` is the next expression. The question was turned round: **the interpreter notices
rebinding instead of compiled code asking.** Every `define` and `set!` reports to
[`primitive_bindings.js`](../../src/core/interpreter/primitive_bindings.js), which keeps one cell per
primitive's name and marks it not intact the first time the name is bound to anything else, anywhere
([primitive_bindings.js:1-34](../../src/core/interpreter/primitive_bindings.js#L1)). The guard is
`W.intact || (C.v ?? G()) === P`: one property load while nothing has rebound the name
(`primitive-guard`, [emit.scm:2323-2326](../../src/compiler/emit.scm#L2323)). Soundness rests on two properties: every
write is seen (`letrec` frames and installing compiled code use `rebind`, which does not report,
because they bind only renamed locals or replace a closure with its own compiled form); and the flag is
per *name*, not per environment — a library defining its own `car` turns the shortcut off for `car`
everywhere, which "costs speed in an unusual program and is never wrong"
([compiler_design.md:1311-1335](../compiler_design.md#L1311)). An
expansion is emitted only when the name is bound to its primitive at compile time (R62). On the slow
path, `R.callBinding` calls whatever the name holds now, settles its tail calls, and refuses a capture
beneath it (§6). Program text, the tier's output at `224bf8b` for
`(define (first-pos xs) (if (pair? xs) (if (< (car xs) 0) (first-pos (cdr xs)) (car xs)) #f))`
in an open environment:

```javascript
let C0 = R.UNRESOLVED;
const W0 = R.primitiveCell("pair?"), P0 = W0.primitive;
/* … the same for "<" (1), "car" (2), "first-pos" (3, no W: not a primitive), "cdr" (4) … */
const G0 = () => (C0 === R.UNRESOLVED ? (C0 = R.globalCell(E, "pair?")) : C0).v;
/* … G1 to G4 … */
const $L = K[0];
let $T0;
const $F = {  };
const $proc = { "first-pos": function (xs) {
  let $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7;
  if (arguments.length !== 1) R.wrongArity("first-pos", 1, false, arguments.length);
  const $d = $stack.room - 17;
  $loop: for (;;) {
    $t0 = (W0.intact || (C0.v ?? G0()) === P0) ? (xs instanceof R.Cons) : R.callBinding((C0.v ?? G0()), [xs]);
    if ($t0 !== false) {
      $t1 = (W2.intact || (C2.v ?? G2()) === P2) && (xs instanceof R.Cons) ? (xs.car) : R.callBinding((C2.v ?? G2()), [xs]);
      $t2 = (W1.intact || (C1.v ?? G1()) === P1) ? ((typeof $t1 === 'number' && typeof 0 === 'number') ? $t1 < 0 : $lt($t1, 0)) : R.callBinding((C1.v ?? G1()), [$t1, 0]);
      if ($t2 !== false) {
        $t3 = (C3.v ?? G3());
        $t4 = (W4.intact || (C4.v ?? G4()) === P4) && (xs instanceof R.Cons) ? (xs.cdr) : R.callBinding((C4.v ?? G4()), [xs]);
        if (($t3 === $proc$js || $t3?.[$RAW] === $proc)) { xs = $t4; continue $loop; }
        $t5 = $t3;
        if ($d > 0 && ($t6 = $t5?.[$RAW] ?? $t5)?.[$PRIM] !== undefined) { $stack.room = $d; return $t6($t4); } return $tailCall($t5, [$t4]);
      } else { /* … return (car xs), inline … */ }
    } else {
      return false;
    }
  }
} }["first-pos"];
const $proc$r = { "first-pos": function ($pc, $f, $r) { return ($T0 ?? ($T0 = R.lateTwin($L, 0, E, $F)))($pc, $f, $r, $proc$r, $proc$js, $proc); } }["first-pos"];
```

Produced by a Node script calling the public entry point:
`tryCompileDefinition(analyze(parse(src)[0], env), env).source` from `src/compiler/index.js`, with the
environment of `interpretedLibrary()` from `tests/harness/standard_library.js` (the snapshot's script
used `createInterpreter()`). The global self-call is guarded by `self-loop-test` (§14) and falls back
to a tail call when the global has been redefined. The twin is the stub of task 143 (§5): under the
tier it is generated the first time a frame of `first-pos` is resumed. The cells and primitive cells
are declared before any resolver (task 169, §16).

**Records** (tasks 54, 109). Record accessors are one generic function over a field name, so V8 reads a
field by hashing. A call of a global holding a record's constructor, predicate, accessor or modifier at
compile time is emitted as the operation itself, by field name, guarded at run time on the global still
holding an equivalent procedure (`record-globals`, [driver.scm:726](../../src/compiler/driver.scm#L726);
"Records", [emit.scm:2344-2507](../../src/compiler/emit.scm#L2344)): a read 10 → 3.7 ns; making a
two-field record 68 → 28 ns ([compiler_design.md:1281-1298](../compiler_design.md#L1281)).

**Rest parameters** stay JavaScript's argument array in the fast form while used only by `null?`,
`pair?`, `car` and `cdr`-tails; any other use makes the list once
([emit.scm:2511-2526](../../src/compiler/emit.scm#L2511)). `case-lambda` became a fifth of its cost.

## 16. Reading a global

A global cannot be resolved at compile time: a definition may be a forward reference, and any binding
may be redefined later. Rewriting generated code to cache each value after its first read — unsound, a
ceiling — was worth `call` 1.50x (R66). So the question was turned round again: **the frame holding the
name keeps a cell current.** `Environment.cellFor(name)` creates one cell per name on first request and
`define`, `set` and `rebind` update it ([environment.js:246](../../src/core/interpreter/environment.js#L246),
`syncCell` [environment.js:519](../../src/core/interpreter/environment.js#L519)). Generated code declares
`let C0 = R.UNRESOLVED;` and `const G0 = () => (C0 === R.UNRESOLVED ? (C0 = R.globalCell(E, "fib")) : C0).v;`
and reads `(C0.v ?? G0())` (`global-accessors`, [emit.scm:5498](../../src/compiler/emit.scm#L5498);
`globalCell`, [runtime.js:1683](../../src/compiler/runtime.js#L1683)). A name that is only a JavaScript
global has no frame, so its cell is a getter that looks the name up afresh.

**The read's history** (P1.1, task 179). At the snapshot the resolver assigned the cell
unconditionally, so a value that is `null` (the empty list) or `undefined` looked unresolved and took
the resolver — `env.findEnv` — at every read, "which is slower and still right": a global holding `'()`
cost 12.5 ns a read against 1.3 for `#f`. P1.1 (2026-12-03) started each cell at `null` and read
`(C0 ? C0.v : G0())`, which took the `'()` read to 2.5 ns. The eighth stocktake (2026-12-05) then
found calls and fixnums 0.96–0.98 of the week before, bisected over eleven commits to P1.1 alone: its
read made calls through globals 1.08–1.42x slower — `takl` up front from 0.77 to 1.10 s for 400
iterations — and the baseline it had been judged against was not its parent's; the first repair tried,
`(C0 ?? G0()).v`, was slower too, and why V8 compiles the forms differently was not found (R212). Task
179 (2026-12-06) restored `(C0.v ?? G0())`, with the cell starting as the frozen `R.UNRESOLVED` and the
resolver looking the cell up only while it is that, so a `'()` global costs 1.6 ns a read and is
never looked up again: up front the call class 1.109x (`takl` 1.44x), built ahead `takl` 1.31x and
`puzzle` 1.29x. Since then a change to global reads is timed against its parent commit, side by side.

**A global `set!`** (tasks 163, 167). Assigning a global had looked the name up four times; now a unit
declares, for each global it assigns, an assigner variable and a function that makes the assigner on
the first assignment, `let S1 = null; const A1 = () => (S1 = R.globalAssigner(E, "k"));`, and assigns
with `(S1 ?? A1())(value)` (`globalAssigner`, [runtime.js:1719](../../src/compiler/runtime.js#L1719);
the `callcc` excerpt in §6): an assignment 16.3 → 5.0 ns. The assigner is kept by a function of the
unit's, not by the procedure assigning, because a procedure writing the unit's variable on a branch
taken once an iteration made the rest of it slower: `triangl`'s `attempt` 96.5 ms an iteration built
ahead against 88.3 ([emit.scm:5488-5494](../../src/compiler/emit.scm#L5488)).

**The unit's cells first** (tasks 168, 169; R188, R189). Even so `triangl` stayed 1.09–1.12x slower in
the process, though its machine code was the same: on ARM64 a load reaches about 29 of a context's
variables in one instruction, and 163's two new variables, declared beside `*answer*`'s cell, pushed
the cells `attempt` reads past that, adding nine register-offset loads. So `global-accessors` declares
every cell, assigner variable and primitive cell before any resolver or assigner maker
([emit.scm:5475-5486](../../src/compiler/emit.scm#L5475)): `triangl` 1.11x under the tier and 1.08x up
front, nothing else moved on V8, SpiderMonkey or JavaScriptCore, and a `run_codegen.js` group with five
of eight reads past the reach measured level, so what made nine loads cost `attempt` a tenth of its
time is not known (R189). Reading the runtime values every call site uses once
per unit rather than from `R` each time was worth a few percent more
([compiler_design.md:1467-1470](../compiler_design.md#L1467)); hence the prelude `const $TailCall =
R.TailCall, …` in each unit (`runtime-prelude`, [emit.scm:5364](../../src/compiler/emit.scm#L5364)). `R`
is a spread copy of the runtime module, because rollup bundles a namespace as a frozen null-prototype
object, which V8 keeps in dictionary mode: `earley` ran 16% slower bundled
([runtime_object.js:1-14](../../src/compiler/runtime_object.js#L1); task 101, R141).

A library's macro used outside the library refers to the library's own binding (R7RS 4.3); lowered,
such a reference is a global with a key of its own, `eqv?@scheme.control`, read through the library's
environment held in the constant pool (`library-global-key`, [ir.scm:320](../../src/compiler/ir.scm#L320);
[compiler_design.md:1453-1464](../compiler_design.md#L1453)).

## 17. What a unit may assume: closed and open units

Native compilers are told their globals keep their values — Gambit's prelude declares `block` and
`standard-bindings`, Racket compiles modules, Chez top-level programs, and R7RS calls assigning an
imported binding an error ([compiler_design.md:1472-1479](../compiler_design.md#L1472)). Before deciding a
rule, the project measured its ceiling (task 115, R153), emitting each assumption unsoundly in fifteen
programs built ahead of time: a known callee called directly 1.00x (1.03x with its arity test dropped
too); no stack room 1.02x; no suspension check 1.02x; **no primitive guard 1.16x** (1.78x on `array1`);
all five 1.31x, and 1.45x with arithmetic type tests gone as well. Letting V8 inline the procedures it
refuses as over its 460-byte bytecode limit gained `nboyer` 1.5% and cost `earley` 12% (R154). "Chez is
still 2x faster on `fib`, 3.3x on `earley`, 4.2x on `nboyer` and 9x on `deriv`" after every switch.
Conclusion: on V8 only the checks are worth dropping.

**The rule** (task 114; [compiler_design.md:1487-1510](../compiler_design.md#L1487)): a unit is *closed*
if it is a library body, a program beginning with import declarations, an environment made by
`environment`, or a program built ahead of time; a program with no import declarations, a page script
without imports, and the REPL are *open*. In a closed unit, assigning an import is an error when the
assignment is *expanded* (`expand-set` with `closed-unit-importing`,
[expander.scm:1063-1112](../../src/core/scheme/expander.scm#L1063)), so the refusal is at the
definition, as Racket and Chez refuse it; a definition of the unit's own of an imported name makes the
name its own; a name the unit does not define stays dynamic, since it may be a JavaScript global. An
expression typed in a paused frame is treated as open.

**What is compiled for it** (tasks 126, 123). Generating a prebuilt table or an ahead-of-time build
(`generating-ahead?`, [driver.scm:350](../../src/compiler/driver.scm#L350)), the guard is left out
for a guarded global that is an import of a closed unit (`fixed-primitives`,
[driver.scm:376](../../src/compiler/driver.scm#L376)): built ahead of time, the canonical programs
ran 1.21x as fast. In the tier two things can still change such an import — the REPL debugger assigning
it in a paused frame, and the unit defining the name after code using it was compiled — so code
compiled taking an import for its primitive gives every procedure a **way back**: on entry the fast form
reads the interpreter's fallback cell, and once any such import has changed, every such procedure runs
as an interpreted closure from then on and nothing more is compiled that way (`way-back`,
[emit.scm:4910](../../src/compiler/emit.scm#L4910); `Interpreter.fallbackCell`,
[interpreter.js:354](../../src/core/interpreter/interpreter.js#L354)). A procedure with no lambda to
make a closure from cannot fall back, so a unit containing one keeps its guards
([driver.scm:780-782](../../src/compiler/driver.scm#L780)).

**What is assumed of the unit's own procedures** (P5.1, P5.2). Two later changes rest on the same
fallback. cp0 (§26) rewrites a call of a library procedure as the library's own code only when the
global is taken for good (`usable-reference?`, [driver.scm:425](../../src/compiler/driver.scm#L425));
and P5.2 copies the body of a small procedure the caller's own unit defines at its top level into the
call. A copy is good only while the global holds the procedure copied, which a program changes by
defining the name again, by `set!`, or by defining it over an import. Each of these is expanded before
it runs, and the expander now notes it (`%environment-assigned?`,
[library.js:322](../../src/core/primitives/library.js#L322)), so a procedure is copied only from a
variable no code expanded so far assigns; code expanded later that does — a form the tier has not
reached, an `eval`, the debugger — makes what was compiled copying it run as interpreted closures from
each procedure's next entry, as a change to an import does. Built ahead, every form is known, and a
procedure defined once and assigned nowhere is the global's for good (`unit-procedures`,
[driver.scm:478](../../src/compiler/driver.scm#L478); [cp0.scm:333-346](../../src/compiler/cp0.scm#L333)).
Within the libraries' prebuilt tables nothing is copied: an exported macro can expand to a `set!` of
the library's variable in code the library never sees, and a spike copying there gained `earley` 1.04x
and `dynamic` 1.02x, "not worth that risk" (R214; considered_and_rejected.md §11.7).

**Not chosen** ([compiler_design.md:1509-1518](../compiler_design.md#L1509)): recompiling code when a
binding it assumed changes, as V8 does for JavaScript globals — it needs every binding to keep the code
that relied on it, and a running frame would keep the old assumption with no on-stack replacement to
move it; "it waits for a need to patch running programs". Letting compiled code miss the change, as
Guile's declarative modules and Gambit's `block` declaration do, "fails silently". Treating a page's
scripts as one program does not fit how pages load. The project also considered withdrawing the
debugger's exemption, or keeping guards in code compiled while it could be debugged, and chose the
fallback (*Decided*, compiler_plan.md, for task 123).

## 18. The IR and lowering

Lowering consumes the expander's **core forms**, not source, so "macro expansion, hygiene,
alpha-renaming and internal-definition hoisting are already done, and compiled and interpreted code
agree on the meaning of a program by construction rather than by two front ends being kept in step"
([compiler_design.md:1545-1547](../compiler_design.md#L1545); R16). Each evaluator node keeps the core form
it was made from ([assembler.js:1-20](../../src/core/interpreter/assembler.js#L1)), and the host hands
the compiler that. The plan had called for "ANF or CPS over a control-flow graph"; R16 records why
that was deferred: the two facts code generation needs that the core forms lack are **tail position**
(every application is a `TailAppNode` in the evaluator) and **local versus global reference**; "the
CFG/CPS form is deferred until an optimization actually needs it".

**The IR** is tagged lists ([ir.scm:60-80](../../src/compiler/ir.scm#L60)):

```
(const value tail) (local name tail callable) (global name tail callable)
(if test then else tail callable) (seq exprs tail callable)
(lambda params rest name body tail callable)
(let name init body tail callable)
(letrec names inits body tail callable inline)
(set name local value tail) (define name value tail)
(call fn args tail loop span)
```

plus `(capture receiver tail)` for `call/cc` and, since P6.2, `(escape receiver tail)` for a `call/cc`
whose continuation is used only to escape (`lower-call-cc`, [ir.scm:1038-1059](../../src/compiler/ir.scm#L1038); §31).
`callable` records whether a callee is nameable by the pass; `loop` tags self tail calls (`local`,
`global`) and tentative jumps to enclosing loops (`outer`); `inline` marks a `letrec` placed in its
procedure in tail position (`#t`), placed where its value is wanted (`value`, task 149), or lifted to a
helper of the unit's (`lifted`, P1.5) (§14). The header's grammar
([ir.scm:63-71](../../src/compiler/ir.scm#L63)) has neither `escape` nor `lifted`. Source spans of nodes other than calls are kept
beside the nodes in a weak table so no node changes shape (`node-spans`,
[ir.scm:752](../../src/compiler/ir.scm#L752)); likewise the core form of each `lambda` node, for the
way back (`lambda-cores`, [ir.scm:768](../../src/compiler/ir.scm#L768)).

**Lowering** is partial on purpose: anything outside the subset fails with a reason and the procedure
stays interpreted, "because a compiler that must handle everything before it handles anything cannot
be shipped incrementally or trusted early" ([compiler_design.md:1553-1555](../compiler_design.md#L1553)).
A failure *escapes* out of the whole lambda through a continuation captured once per definition
(`fail!`, [ir.scm:395](../../src/compiler/ir.scm#L395); `lower-top-lambda`,
[ir.scm:2128](../../src/compiler/ir.scm#L2128); task 38), "rather than returning a sentinel every caller
checks" — the compiler uses `call/cc` in itself, which the tier compiles. Details worth noting:

- **Control globals** that decline a procedure: at the snapshot `call/cc`,
  `call-with-current-continuation`, `dynamic-wind`, `call-with-values`, `eval`,
  `with-exception-handler`, `raise`, `raise-continuable`, `guard`, `call-with-escape-continuation`,
  `exit`, `emergency-exit`, `parameterize`; since P1.4 only `call/cc`, `call-with-current-continuation`,
  `call-with-values`, `eval`, `call-with-escape-continuation`, `exit` and `emergency-exit`
  ([ir.scm:96-99](../../src/compiler/ir.scm#L96); §11). A direct `(call/cc f)` is lowered to `capture`
  or `escape` and records no name, and so is compiled. `values` and `apply` are not control globals; `apply` was
  until its primitive stopped returning an expression for the interpreter to evaluate
  ([ir.scm:101-123](../../src/compiler/ir.scm#L101); R46).
- **`call-with-values`** with two arguments was rewritten to `(%apply consumer (%values->list
  (producer)))`, whose parts are already compilable and whose producer call is a resumable call site.
  Since P4.2 (2026-12-05) two lambdas written in place, as `let-values` and `receive` write them, run
  where the call is (§28); any other pair still goes by a call of the producer
  ([ir.scm:1063-1094](../../src/compiler/ir.scm#L1063)), and since task 178 each operand that is not
  such a lambda is checked for being a procedure before either is called (`procedure-check`,
  [ir.scm:1283](../../src/compiler/ir.scm#L1283)).
- **A body's definitions** (P4.1, 2026-12-05) are arranged by the lowering into `letrec` groups (§27).
- **Constant bindings**: a local bound to a constant and never assigned is replaced by the constant,
  so an inexact integral constant is a double in arithmetic rather than a box read from a variable
  (`constant-binding`, [ir.scm:237](../../src/compiler/ir.scm#L237)).
- **The lowering state** is one mutable vector threaded through the traversal, of 20 slots since
  P4.1 added the names a body's definitions claim and P3.3 whether the procedure reads `this`
  ([ir.scm:245-286](../../src/compiler/ir.scm#L245)); sets and maps are lists, because measured over
  993 lambdas a scope lookup's `assq` scans 1.85 entries on average and a `memq` 6.8, where a compiled
  hash-table lookup costs about 100 ns (task 17, R59; [ir.scm:25-37](../../src/compiler/ir.scm#L25)).

## 19. Source maps, and compiled frames in DevTools

Convention B was chosen so that one live Scheme frame is one JavaScript frame (§3). Making those frames
read as Scheme took four further pieces (task 39 and successors):

- **Names.** An engine names a frame by its function's `name`, so each form is made as a property
  keyed by the Scheme name, `const $proc = { "count-down": function (n) {...} }["count-down"]`
  (`named-function`, [emit.scm:4577](../../src/compiler/emit.scm#L4577)). Setting `name` afterwards
  reconfigures the function's own property and leaves all its properties slow to read (R110), which
  matters because compiled code reads its callee's properties on every call. Scheme locals keep their
  written names as near as JavaScript allows — `found_p` for `found?`, `x_2` for a second `x` in one
  function — while the emitter's own names begin with `$` or are a capital and digits (`local-name`,
  [emit.scm:139](../../src/compiler/emit.scm#L139)).
- **Script URLs.** Tier-generated code carries `//# sourceURL=scheme:///<file>/<procedure>`
  (`source-url`, [driver.scm:937](../../src/compiler/driver.scm#L937)).
- **Source maps.** Spans ride from the reader through the expander (a macro's expansion is given its
  use's span, `with-use-span`, [expander.scm:487](../../src/core/scheme/expander.scm#L487)), the
  lowering (`node-span`), and the emitter, which notes the span of each statement beside it
  (`statement-spans`, [emit.scm:1234](../../src/compiler/emit.scm#L1234)); a node's span places
  only the first statement of its code, unless an inner node's code comes first, so a debugger does
  not seem to step backwards (`with-node-placed`, [emit.scm:1287](../../src/compiler/emit.scm#L1287)).
  Each rendered line maps from its start to the start of its span ([sourcemap.scm:1-22](../../src/compiler/sourcemap.scm#L1)).
  The tier's map goes into the script as a `data:` URL, JSON not base64. Prebuilt tables and
  ahead-of-time builds get map files, the system's sources ignore-listed so DevTools skips them.
- **Scopes.** While compiling for DevTools, the map also carries ECMA-426's proposed `scopes`: the
  Scheme scopes (a function scope per lambda, a block per `let`/`letrec`, the file's), each variable by
  its written name, and for each generated range the JavaScript that reads it there — the local, its
  box, the factory parameter, the global cell — or nothing ([scopes.scm:1-33](../../src/compiler/scopes.scm#L1)).
  They cost about 30% more to generate and map, so only a debugger gets them. Since task 144 they are
  the current draft's encoding, `scopes` a string per source and `ranges` a field apart
  ([sourcemap.scm](../../src/compiler/sourcemap.scm), `scopes-field`). Chrome 146 read only the earlier
  draft, and its Scope pane never asked for them (R146); Chrome 157's pane shows them with the browser
  feature `DevToolsSourceMapScopesInSourcesPanel` on, off by default, and the tests launch it so; a macro's expansion is not made an inlined-procedure scope because DevTools steps over
  source-mapped code by mappings alone (R147). The tests drive DevTools' own front end headless
  (`tests/devtools/`).

DevTools steps only into compiled code, since the interpreter is ignore-listed system code, so for
DevTools the tier compiles eagerly (§22). For bindings a source map cannot resurrect — lowering
beta-reduces `let`s, lifts, inlines and boxes — the other mechanism is running compiled code as its
interpreted closures where it is debugged, "the equivalent of compiling at `-O0` while debugging"
([compiler_design.md:1991-2023](../compiler_design.md#L1991)); its pausing inside a synchronous nested
run is handled by moving the compiled frames beneath to the heap and taking the step again in the
asynchronous run (`beginStepAgain`, [unwind.js:469](../../src/core/interpreter/unwind.js#L469);
[interpreter.js:815-821](../../src/core/interpreter/interpreter.js#L815)). A program debugged with a
breakpoint in a procedure it does not reach runs in 0.15 s with only that procedure switched, where
switching the whole program took 1.6 s ([compiler_design.md:2035-2042](../compiler_design.md#L2035)).

**Debugging the system's own Scheme** (task 62's first step, 2026-11-27). With `--debug-system` at the
command line or `scheme-debug-system` in a page's URL, the shipped libraries and the compiler load from
source, open to the program's debugger (`open-registry-to-debugger!`): a breakpoint in `list.scm`
fires, a step enters `map`, and a breakpoint in `driver.scm` fires while the tier compiles. A one-line
program starts in 0.50 s in that mode against 0.25. The tier had stopped compiling whenever a debugger
was attached, on the belief that nothing compiled while debugging could stay compiled, which was false
once the debugger chose closures by breakpoint and kept a `driver.scm` breakpoint from ever firing; it
now waits only while every closure runs as itself (`interpreting-everything?`; R181).

## 20. Self-hosting and the bootstrap

The compiler is Scheme because "a Scheme compiler good enough to compile a Scheme compiler is the goal
and it cannot be argued from priors" ([compiler_design.md:1561-1562](../compiler_design.md#L1561)); in
JavaScript "the lowering was fast and told us nothing about the language it compiles"
([lowering.js:16-19](../../src/compiler/lowering.js#L16)). It is the library `(scheme-js compiler)`
([compiler.sld](../../src/compiler/compiler.sld)), which imports `(scheme base)`, a few names of `(scheme primitives)`,
`(scheme char)`, `(scheme cxr)`, SRFI 1, 2, 26, 151 and 152, `vector-fold` of SRFI 133,
`(scheme-js interop)` and the host library ([compiler.sld:34-48](../../src/compiler/compiler.sld#L34)), and
includes fifteen files in dependency order ([compiler.sld:75-76](../../src/compiler/compiler.sld#L75));
at the snapshot it was ten, and `cp0.scm`, `escape.scm`, `complex.scm`, `writes.scm` and `raw.scm` are
the optimizer plan's (§26, §31, §32). What it cannot
do itself — `new Function`, the CSP probe, reading the interpreter's structures, running the program's
code, weak tables — it imports from `(scheme-js compiler host)` ([host.js:1-21](../../src/compiler/host.js#L1)).
`lowering.js` is "the door": it starts the compiler and hands out its exports, which JavaScript calls
through the public interop and nothing else (task 75).

**The bootstrap** starts in the interpreter, which can load the compiler from source with no compiler
([lowering.js:43-65](../../src/compiler/lowering.js#L43)):

1. the interpreter loads the compiler's library: a working, slow compiler;
2. it compiles every shipped library into `src/packaging/compiled_libraries.js`;
3. with those, it compiles the compiler's library into `src/packaging/compiled_compiler.js`.

"Step 2 is not an optimization of step 3": lowering calls `memq` and `assq` on every scope lookup, and
those are Scheme, so compiling the compiler against an interpreted library is worth 1.5x and against a
compiled one 20x (lowering.js:62-65; compiler_design.md gives 1.33x and 25x). `npm run prebuild` runs
the chain in about 1.8 s from a checked-in build and 15 s from nothing, and both tables come out
byte-identical ([compiler_design.md:1623-1625](../compiler_design.md#L1623)). Costs of self-hosting
recorded: lowering about 16x the JavaScript it replaced over 952 lambdas (lowering.js:22; task 11 says
~18x); code generation about 1.2 ms a procedure against 0.16 ms in JavaScript
([compiler_design.md:1625-1627](../compiler_design.md#L1625)); starting the compiler about 130 ms
([lowering.js:29-32](../../src/compiler/lowering.js#L29)).

**A registry of its own, and the process's libraries.** The compiler loads its own library into a
private registry and interpreter (`withPrivateLibraries`,
[library_registry.js:261](../../src/core/interpreter/library_registry.js#L261), called at
[lowering.js:189](../../src/compiler/lowering.js#L189)): a program that redefined a procedure of
`(scheme base)` would otherwise change the compiler, and the build compiling `(scheme base)` would
find it already loaded. At the snapshot it had its own instances of the shipped libraries too; since
task 137 (2026-11-27) the shipped libraries it imports are the process's — one instance of each,
restored from its table once and shared by the program's registry, the compiler's and the library
system's seed, so that each procedure has one closure, which V8 specializes its optimized code to
([lowering.js:67-82](../../src/compiler/lowering.js#L67)). Libraries that choose primitives bound to an
interpreter — `(scheme repl)`, `(scheme eval)`, `(scheme load)`, `(scheme r5rs)` — stay per registry
(R177), and a shared procedure run from another interpreter's run joins the run in progress rather
than taking its continuation for its own (R178; interpreter_foundations.md §12). The list class moved
from 1.10 to 1.04 of built-ahead up front and from 1.17 to 1.11 under the tier; `run_tier.js`'s corpus
ran 1.31x faster, and start-up was level.

**Prebuilt tables.** Every table maps a library name to its procedures' code and is installed into the
library's environment as it loads. Staleness is guarded twice ([prebuilt.js:24-51](../../src/compiler/prebuilt.js#L24)):
a fingerprint (FNV-1a, [prebuilt.js:83-104](../../src/compiler/prebuilt.js#L83)) of the library's `.sld`
and included files and of the runtime interface `R` exposes; and a per-procedure **arity** check rather
than a check of renamed parameter names, which come from a counter and differ between interpreters, so
a name check "would silently lose every prebuilt procedure". A table that matches restores its library
without running its source (`libraryRestorer`); one loaded from source has its table installed over the
closures the source made, each closure "run compiled in place" (§22). Because every shipped library
arrives compiled, a page needs no compiler to get compiled libraries; the compiler is a separate bundle
fetched after start-up ([compiler_design.md:1639-1642](../compiler_design.md#L1639)).

## 21. What is compiled, what is declined, and why

[`driver.scm`](../../src/compiler/driver.scm) keeps two questions apart
([driver.scm:4-10](../../src/compiler/driver.scm#L4); [compiler_design.md:1663-1682](../compiler_design.md#L1663)):

- **Cannot be expressed**: lowering fails with a reason (an unsupported core form; a reference to a
  control global; "made inside a procedure, so it closes over that procedure's locals" when compiling
  an environment's closures, [driver.scm:1195-1196](../../src/compiler/driver.scm#L1195); generated source
  over 4 MB, [driver.scm:234-259](../../src/compiler/driver.scm#L234)).
- **The compiler fails**: an error while lowering, emitting or instantiating is a compiler bug and
  must not change what the program does; the procedure is declined with "the compiler failed", a
  warning goes to the error port, and the failure is kept so test suites fail on it (`unless-failing`,
  `take-compiler-failures!`, [driver.scm:857-866](../../src/compiler/driver.scm#L857); task 93).

A top-level expression, or a definition's non-procedure value, is compiled as a thunk called once from
the interpreter — only if it makes a procedure or loops, since straight-line code runs once
(`compile-expression-form`, [driver.scm:1082-1087](../../src/compiler/driver.scm#L1082)). This matters:
`nboyer` defines stubs and assigns every real procedure from inside one top-level `(let () ...)`, so
with definitions alone compiled "it never ran compiled code at all" (R84). A form that defines at top
level through `begin` stays interpreted.

On the corpus of 2,422 top-level definitions (2026-10-08), 92.4% compile; 9 (0.4%) are declined for a
control form — 3 handing `call/cc` on as a value, 2 `eval`, 2 `dynamic-wind`, 1 `exit`, 1 `raise`
(task 58). Since P1.4 none of the system's own procedures is declined for a control form (§11).

## 22. Tiering

**The interpreter is permanent**: the CSP-safe mode, the reference semantics for differential testing,
the maximum-fidelity debug tier, and the compiler's bootstrap
([compiler_design.md:1846-1852](../compiler_design.md#L1846)). Under a strict Content-Security-Policy
the configuration is prebuilt libraries plus the interpreter, with no `new Function` anywhere; a test
enforces it by making `Function` throw ([compiler_design.md:1854-1863](../compiler_design.md#L1854)).

**How the interpreter talks to the tier.** The interpreter never depends on the compiler, which a page
loads after it starts. It holds the tier's record and calls three Scheme procedures from it, `bound`,
`due` and `form`, through `callSchemeProcedure`, with compiled frames kept from moving
([interpreter.js:312-324](../../src/core/interpreter/interpreter.js#L312); [tier.scm:1-12](../../src/compiler/tier.scm#L1);
[tiering.js](../../src/compiler/tiering.js)). Called that way the tier's Scheme runs compiled, or on
the compiler's own interpreter, never where the program's debugger can pause it; applied through the
program's interpreter, the compiler's own `guard` captured into the program's run (R95).

**Policy** ([tier.scm:14-26](../../src/compiler/tier.scm#L14)). A procedure that runs once costs more to
compile (0.1–0.2 ms) than to interpret, and compiling every definition as made measured 0.5–2.5% slower
on `run_tier.js`'s programs, never faster (R144). So:

- a top-level procedure whose body loops or makes procedures is compiled **when bound** (a `let` counts,
  R145);
- any other on its **second call** (`calls-before-compiling`, [tier.scm:67](../../src/compiler/tier.scm#L67)),
  which itself runs compiled; the count is a field on each closure decremented where the interpreter
  applies closures, costing 1–2% of interpreted call time
  ([frames.js:673-674](../../src/core/interpreter/frames.js#L673); [compiler_design.md:1873-1875](../compiler_design.md#L1873));
- a closure the tier has no name for after **200** calls, at most three closures per lambda
  ([tier.scm:79-106](../../src/compiler/tier.scm#L79); task 130): at ten, the corpus ran 12% slower;
- a library's procedures after **ten** calls once it has loaded ([tier.scm:108-124](../../src/compiler/tier.scm#L108)):
  at the first call, 21 of 22 library test programs ran slower with the tier than without; at ten, 28%
  faster;
- a top-level expression only if it loops; nothing while the program is debugged or a library loads.

**No on-stack replacement.** Both tiers look a top-level name up at every call, so once the compiled
procedure is bound the next call — "a recursive call below frames already made, or the next iteration
of a loop written as a tail call" — runs compiled, and frames already made finish interpreted
([tier.scm:38-42](../../src/compiler/tier.scm#L38)).

**Procedure identity across the tier** (task 83). Compiling a closure makes a new procedure, and every
holder of the closure — a name, a library's exports, a list, another closure's environment — holds the
old one. Rather than search them all, "the closure itself runs compiled": `runCompiled`
([values.js:341](../../src/core/interpreter/values.js#L341)) unmarks it as a closure, gives it the
compiled procedure's raw entry and `$resume`, and makes its JavaScript-facing call delegate to the
compiled procedure; `runInterpreted` reverses it, for the debugger or the re-entry policy. So `(eq? f
(car kept))` holds after `f` is compiled. Found along the way (R110): closures' properties had been in
V8's dictionary mode since creation because `name` was set with `Object.defineProperty`; fixed, the
interpreted `fib(27)` became 12% faster. Since P6.4 `runCompiled` also copies a procedure's keyed raw-double
entry onto the closure: under the tier and in pages the global holds the interpreter's closure, so
until then no call from one raw-double entry to another was ever made there, and the tests passed
because a failure is only slower; a test counting entries found it (R222; §32).

**Process-wide feedback** (tasks 154, 160; R180, R185). Since task 137 the shipped libraries' procedures
are one instance per process (§20), and V8 keeps one record of type feedback per function for every
caller. So the compiler's own use of a library or runtime helper shapes the code a program gets: the
shared `vectorRef` carried the compiler's vector reads into `puzzle`, and `quicksort` under the tier ran
in one of two states by process, 3.0–3.2 or 4.0–4.2 ms an iteration, the slow one having deoptimized
`helper` once for a wrong call target after the tier changed a callee's raw entry. The first led to
inlining at each site (§15); the second was diagnosed and not changed, and such a cell is read by its
samples.

**Compiling for DevTools** (`tier-compile-eagerly!`, [tier.scm:304](../../src/compiler/tier.scm#L304)):
every procedure as bound, every top-level form, a library's procedures at their first call; turned on
by `scheme-devtools` in a page's URL or by Node's inspector in the CLI. Procedures that compiled code
makes, with no interpreted closure behind them, get a way back for the REPL's debugger (§17).

**Cost of the tier itself**: starting the compiler about 130 ms, so the CLI's `(display 1)` takes 0.28 s
against 0.14 s with `--no-compile`; compiling about 3 ms a procedure
([compiler_design.md:1885-1886](../compiler_design.md#L1885), [1965-1968](../compiler_design.md#L1965)).
Profiled over the tier's program sets, the evaluator is 2–16% of a first run and the tier's hooks
41–64%, half of it generating twins (task 140, R167), which task 143 took off a first run (§5). What
copying small procedures (P5.2) costs the tier's compiling is open as task 181: run once, the canonical
programs took 3,220 ms against 3,139, compiling 1,928 against 1,837.

## 23. Programs compiled ahead of time

`node repl.js --build PROGRAM -o OUTPUT` writes one ES module that runs with no interpreter, expander,
reader or library system (tasks 98, 99; [compiler_design.md:1737-1842](../compiler_design.md#L1737);
`(scheme-js ahead)`, [scripts/lib/ahead.scm](../../scripts/lib/ahead.scm)). Three properties make it
possible:

- **Every form that runs is compiled.** The build loads the program's libraries from source in a
  private registry, noting each top-level form's core form, expands the program without running it,
  and compiles each item — a procedure definition, a value, a form run for effect. Macros are not
  carried: an expanded program uses none.
- **Only what is reached is kept**, by following each name to the item that defines it through
  re-exports (`binding-of`, [ahead.scm:345](../../scripts/lib/ahead.scm#L345)): of `(scheme core)`'s
  140-odd procedures, a program that prints keeps about 40.
- **What cannot run is refused by name at build time**: declined code reached from what runs, a
  constant that cannot be written down, a primitive the runtime does not carry (`AHEAD_PRIMITIVES`,
  [ahead.js:68](../../src/compiler/ahead.js#L68)).

With no interpreter, two of its jobs move into the runtime. **Winds** are a list of `(before . after)`
the runtime keeps, `windList`, and `dynamic-wind` is Scheme over it, `(scheme-js winds)`, supplied in
the primitive's place; a continuation records the list at capture and invoking it runs after-thunks of
winds left and before-thunks of winds entered (`travelTo`, [unwind.js:1312](../../src/core/interpreter/unwind.js#L1312)).
**Handlers** are likewise a list, with `with-exception-handler`, `raise` and `raise-continuable`
written in Scheme over it, `(scheme-js handlers)` (`library-primitives`,
[ahead.scm:220-226](../../scripts/lib/ahead.scm#L220); tasks 106, 108). The driver with no interpreter
beneath, `ahead` ([unwind.js:912](../../src/core/interpreter/unwind.js#L912)), finishes captures and
moves itself and hands a JavaScript error to the Scheme `raise` while a handler installed in its own
extent is in force. Since P1.4 the same lists and the same Scheme are what every configuration uses,
since `(scheme core)` includes `winds.scm` and `handlers.scm` (§11); `library-primitives` remains for
code that reaches the primitives themselves, and its comment
([ahead.scm:199-202](../../scripts/lib/ahead.scm#L199)) still describes the interpreter's frames.

Two later changes concern builds only, and a third gives them a reference. **Strict code** (R184, 2026-11-25): the engine and browser
columns had loaded builds as sloppy classic scripts, and 70% of `deriv`'s samples in Firefox were
`ArgumentsObject` creation for the arity test; with a `'use strict';` banner
([ahead_bundle.js:87](../../src/packaging/ahead_bundle.js#L87)) five allocating programs ran 1.01–1.36x
faster in Firefox and 1.03–1.10x in Chrome. Strict `arguments` still costs `deriv` 1.15x in Firefox; a
rest parameter instead was rejected, Chrome up to 1.04x slower, and the calling convention is kept
(*Decided* 2026-11-28). **Long quoted lists** (R172): SpiderMonkey's shell cannot parse an expression
nested 500–1,000 deep, and `maze`'s quoted list was `new Cons(...)` nested 673 deep — V8's bundler
overflowed at 3,000 elements — so a list of more than 16 elements is written as an array and folded
into a list when the constant pool is built (`list-expression`, `table_writer.scm`). **Plain JavaScript
beside them**: since 2026-12-06 (`4326e87`) 44 canonical programs have faithful hand translations into
plain JavaScript — the same algorithm on the same data — a reference column that is no compiler's
output (§1).

Measured at the snapshot: all 45 programs of the canonical suite's default profile run, at 0.52–1.02 of
the tier's time per iteration, median 0.93; `earley` is 1.2x slower than under the tier, the difference garbage
collection, because moves to the heap finish in the driver (R140). A small program is one file of about
1 MB, 160 KB gzipped, against 8.4 MB (920 KB gzipped) a page loads before its Scheme runs; it starts in
about 46 ms under Node against 300 ms for `node repl.js`
([compiler_design.md:1824-1842](../compiler_design.md#L1824)).

## 24. The constraints

From the founding question (R0) and [compiler_design.md:1978-1986](../compiler_design.md#L1978):

| constraint | how it is kept |
|---|---|
| 1. JavaScript interop | Scheme procedures are JavaScript functions in both tiers (§4); one value representation, so no conversion between tiers; compiled code calls JavaScript functions as the interpreter does (`callForeign`, [values.js:970](../../src/core/interpreter/values.js#L970)), and since P3.1 reads properties and calls methods at each site (§34). WebAssembly rejected partly for this. |
| 2. Browser and CLI | generated code is ordinary JavaScript; libraries and the compiler are compiled at build time; a page fetches the compiler after start-up. |
| 3. REPLs in both | compilation is a backend after expansion, so `eval`, `load` and macros keep working; both REPLs compile what is typed by the tier's policy. |
| 4. Debuggers in both | convention B plus source maps for DevTools (§19); per-procedure switching to interpreted closures for the REPL debugger (§19, §22). |
| 5. Multi-shot `call/cc` | across any alternation of tiers; one refused shape (§6). |
| 6. R7RS-small | the compiler adds two refusals: the capture beneath a redefined inlined primitive and a continuable raise reaching compiled code. Since P1.4 the second is narrower: `raise-continuable` of `(scheme base)` is Scheme and works compiled (§11); only the primitive's pending raise is refused. And `map` keeps a guarantee stronger than R7RS's (§36). |

The project also states as decided: strict CSP degrades gracefully but is "not a design constraint"
(*Decided*, 2026-09-26); and "as much of the interpreter and compiler as can be is Scheme" (*Decided*,
2026-09-29), with what may be JavaScript enumerated — the evaluator for now, the value representations
and primitives on them, `runtime.js`, code generation and the save-and-resume protocol, and the cores of
libraries needing JavaScript features.

## 25. How it is verified

From [compiler_design.md:2088-2122](../compiler_design.md#L2088), with the gap stated first: CI runs
only on `main` and never loads the browser tests.

- **Tests** in Node and the browser via `npm test`: 6,124 when `compiler_design.md`'s section was
  written, 10,004 in Node and 9,598 in the browser at this document's snapshot, and at `224bf8b` 12,779
  passing in Node (8 skipped) and 12,126 in the browser, headless (43 skipped).
- **A differential fuzzer** (`tests/fuzz/`): a generator written in Scheme builds programs from a seed —
  loops, closures, assignments, escapes, a continuation captured at a random site and re-entered twice,
  errors raised and caught, `dynamic-wind`, multiple values, higher-order library calls, recursion deep
  enough to move frames, alternation between tiers — runs each interpreted and compiled, and compares.
  120 fixed seeds run in `npm test` ([differential_fuzz_tests.js:27](../../tests/fuzz/differential_fuzz_tests.js#L27)).
  Five bugs reintroduced into capture, moving, boxing and liveness were each found within 27 programs.
- **R7RS conformance in both library configurations**: the chapter tests and Chibi's, run with the
  library interpreted and installed from prebuilt tables, checking the tables actually installed.
- **Whole-program correctness**: 41 canonical programs under both tiers against expected results from
  Gambit; "three compiler defects in one increment were found here and missed by 2,344 unit tests".
- **Cross-tier differential on the compiler's own source**: `npm run benchmark:self-host` lowers 993
  lambdas interpreted, compiled, and compiled with a compiled library, and refuses to report timings
  unless all agree.
- **Workload classes never blended** (call, fixnum, bignum, flonum, list, vector, string,
  continuation); ship rule: improve at least one class, regress none. Each code-generation decision also
  gets a construct-level benchmark in both tiers (`benchmarks/run_codegen.js`), since "`case` dispatch
  got up to 30x faster compiled without moving a class".
- **Ceilings before designs.** The 2026-09-26 assessment calls measuring an unsound upper bound before
  building an optimization "the single best habit in the project"
  ([compiler_assessment_2026-09-26.md:143-147](../compiler_assessment_2026-09-26.md#L143)); R61, R66,
  R68, R72, R73, R75, R153 and tasks 138, 139 are instances, several of which ended an optimization
  before it was built. The optimizer plan of 2026-12-03 made it a gate for every milestone (below).
- **A paired benchmark harness** (P0.1, 2026-12-03): `benchmarks/run_fast.js` hashes the generated
  JavaScript, the library code it reaches and `runtime.js`, and re-times only programs whose code
  changed; counts are calibrated once and cached; candidate and base are timed A-B-B-A on one worker per
  pair of performance cores. A warm quick run takes 4.1 s, a task's sign-off about 12 s. 0 lines under
  `src/`.
- **Two further workload classes** (P0.2): `modern-scheme` — `modular-adt`, `values-pipeline`,
  `lazy-streams`, `hash-text`, `symbolic-rewriter`, written in R7RS's newer idioms — and `host-js` —
  `dom-scene` and `event-loop`, each beside a plain JavaScript version — reported apart, never blended
  with the canonical classes; `run_codegen.js` gained groups for globals, `min`/`max`, `/`, `let-values`,
  `lazy` and `case-lambda`. Two of the class's own figures were later found wrong: its heap column is
  growth after the last scavenge, not allocation (R206), and `symbolic-rewriter` raised and caught an
  unbound-variable error every iteration until `7b21f5a`, so every earlier figure for it timed raise and
  catch (R208).
- **A counting test for what only makes code slower** (R222): the raw-double entries of P6.4 were
  never reached under the tier, and every test passed, because their failure is only slower; a test
  that counts entries made (`tests/functional/raw_entry_tests.js`) found it.

**Designs closed at their gate.** The optimizer plan proposed several designs that a ceiling measured
first, or the built version, showed not worth building; each is recorded in
[considered_and_rejected.md](considered_and_rejected.md) §11, by milestone:

- P6.1, contification of mutually tail-calling procedures by dominators: `parsing`'s 31 state
  procedures merged by hand into one `switch` loop ran 0.749 s against 0.750 (R216; §11.9).
- P6.3, tail-filling list builders cloned lazily at resume, trampoline registers, lighter closures: a
  copy at resume copies the list as it stands then, which breaks task 176's test; the gate's programs
  did not gain (R220; §11.11).
- Task 185, `map` filling tails under R7RS's weaker guarantee: built, `deriv` 1.04x built ahead and 1.32x
  slower with nothing compiled; the user kept the stronger guarantee (R223; §11.11; §36).
- P5.2, whole-unit compilation and summaries across libraries: `modular-adt` with its helpers written
  in by hand ran 1.00x (R214); copying small procedures was built instead (§26; §11.7).
- P4.3, `case-lambda` with an entry per arity: dispatch costs 0.8 ns; the gap was V8 inlining (R207;
  §11.4).
- P4.2, multiple values in registers: two values from a call 12.4 ns against 3.2 for one, and every
  caller that does not destructure would have to make the values (§11.3).
- P3.3, records for a closed world and a `$self` parameter: `gcbench`'s premise was gone (R200), and a
  field-reading method was already within 5 ns of the accessor (§11.1).
- P3.4, native JavaScript `async` for `async-lambda`: about 700 of a call's 870 ns is the `guard` an
  `async` function would need too (R202; §11.2).
- P6.4, vectors of inexact reals as `Float64Array`: the hand copy that set the gate stored boxes, and
  `fft`'s data is a global every reader would see typed (§11.12).
- P7.2, a closure-threaded interpreter: after three steps the profile is the trampoline's own dispatch,
  which closures in place of nodes would keep (§11.14; interpreter_foundations.md §2).
- P6.2 as first designed, an escape as a JavaScript `throw`: `fibc` 8x slower (R217; §11.10); built as a
  returned sentinel instead (§31).
- P4.4's decision trees for `match` (R209; §11.5) and P4.5's hashed expander frames and multi-word
  liveness (R210, R211; §11.6).
- P5.3's effect analysis and unchecked entries (R215; §11.8): built as one flag instead (§33).

## 26. cp0: library procedures written at the call site, and small procedures copied

The optimizer plan's Phase 5 began from a ceiling taken before the plan (task 172, 2026-11-30): with
`map`, `for-each` and SRFI 1's higher-order procedures written out by macros at their call sites,
`deriv` ran 1.18x and `sjscompiler` 1.16x faster built ahead, while a per-site loop that still made and
called the lambda gained 1.014x (R191). The gain was in not making and not calling a procedure per
element. P5.1 (2026-12-05) built it as a pass of the compiler's, `cp0.scm`, which runs on a procedure's
core form before the lowering ([cp0.scm:1-41](../../src/compiler/cp0.scm#L1)).

**Library procedures as their own code.** A call of a library procedure whose global the procedure's
environment binds, for good, to the library's own (`usable-reference?`,
[driver.scm:425](../../src/compiler/driver.scm#L425)) is rewritten as that procedure's code: the 28
compositions of `car` and `cdr`; and `map` and `for-each` of one list, SRFI 1's `filter`,
`filter-map`, `any`, `every` and `fold` of one list, and SRFI 133's `vector-fold` of one vector, when
given a lambda written in place (`fusions`, [cp0.scm:300](../../src/compiler/cp0.scm#L300)). Each
rewrite is the library's loop as a `letrec` of one lambda entered once — the shape the lowering places
inline (§14) — with the lambda applied where the loop calls its procedure, which the lowering makes a
`let`. Three choices make the rewrite indistinguishable from the call:

- it makes the library's tests in the library's order, takes `car` and `cdr` where the library takes
  them, and for an argument the library refuses raises the library's own error, by calling the library
  procedure itself with `car` standing for the lambda;
- `any` and `every`, which call their procedure at two places, bind the lambda once by a `let` rather
  than write its body twice — a `let` and not the loop's `letrec`, because a `letrec` binding is boxed;
- a procedure compiled from a rewritten form that has to become an interpreted closure again, because a
  global the rewrite relied on changed, is made from the form the program wrote (`rewritten-lambdas`,
  [ir.scm:786](../../src/compiler/ir.scm#L786)), and the globals relied on are noted as an import taken
  for its primitive is (`simplified-core`, [driver.scm:631](../../src/compiler/driver.scm#L631)). When the
  tier compiles for DevTools nothing is rewritten, so the frames a debugger shows are the program's.

`map` over one list, with a lambda written in place, from `(define (scale-all xs factor) (map (lambda
(x) (* x factor)) xs))`, built with `node repl.js --build mapl.scm -o mapl.mjs` at `224bf8b` (the fast
form; `C2`, `C3`, `C5` and `C7` are the cells of `reverse`, `cdr`, `car` and `map`, and the inlined
multiplication is cut short):

```javascript
const $d = $stack.room - 25;
lst = xs;
$t0 = (lst instanceof R.Cons);
if ($t0 !== false) {
  l = lst;
  results = null;
  $loop1: for (;;) {
  $t1 = (l === null);
  if ($t1 !== false) {
    $t2 = (C2.v ?? G2());
    if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] !== undefined) { $stack.room = $d; return $t3(results); } return $tailCall($t2, [results]);
  } else {
    $t4 = l instanceof R.Cons ? (l.cdr) : R.callBinding((C3.v ?? G3()), [l]);
    $t5 = l instanceof R.Cons ? (l.car) : R.callBinding((C5.v ?? G5()), [l]);
    x = $t5;
    $t6 = ((typeof x === 'number' && typeof factor === 'number' && /* … */) ? (x * factor) : $mul(x, factor));
    $t7 = (new R.Cons($t6, results));
    l = $t4;
    results = $t7;
    continue $loop1;
  }
  }
} else {
  $t8 = (lst === null);
  if ($t8 !== false) {
    return null;
  } else {
    $t9 = (C7.v ?? G7());
    if ($d > 0 && ($t10 = $t9?.[$RAW] ?? $t9)?.[$PRIM] !== undefined) { $stack.room = $d; return $t10((C5.v ?? G5()), lst); } return $tailCall($t9, [(C5.v ?? G5()), lst]);
  }
}
```

The loop is the library's (`map-loop`, [cp0.scm:127](../../src/compiler/cp0.scm#L127)): gathered
reversed and reversed once at the end, so that a continuation re-entering the lambda leaves an earlier
result untouched (§36). The last branch is the library's refusal of a non-list: `map` itself is called
with `car` standing for the lambda. The same rewrite made **a procedure over no free variables once**:
its factory keeps it, `($mk$fn0.$one ??= $mk$fn0())`, rather than making it at each evaluation
(§4, §13).

**Small procedures copied** (P5.2, 2026-12-06). The plan proposed whole-unit compilation with summaries
of each library's procedures for its importers; a ceiling refused it first — `modular-adt` with its
helpers written in by hand ran 1.00x (R214) — and the record ([considered_and_rejected.md](considered_and_rejected.md)
§11.7) keeps the reasons. What was built is a narrower thing in the same pass: a call of a procedure
that the caller's own unit defines at its top level is written as the procedure's body, its parameters
bound by `let`, when the body is at most `inlining-budget` forms (8) of constants `eq?` cannot tell from
a copy, references, calls, `if` and `seq` — no local but the parameters, no procedure made, no rest
parameter, no `this`, no call of itself — nested to `inlining-depth` (3)
([cp0.scm:318-382](../../src/compiler/cp0.scm#L318)). These are mostly accessors in inner loops:
`simplex`'s `matrix-ref`, `maze`'s `cell:walls`, `dynamic`'s `gen-type`. The budget was set by a
sweep the code records: at six `simplex` ran 0.61x as fast as at eight; at ten nothing ran faster and
the tier's compiling of the larger programs took 50 ms more rather than 31; at twenty `modular-adt`'s
eighteen-form vector difference was copied too, and it ran 0.93x as fast
([cp0.scm:370-378](../../src/compiler/cp0.scm#L370)).

A copy is good only while the global holds the procedure copied. The expander notes every `set!` of a
top-level variable, every second definition and every definition over an import as it expands them
(`%environment-assigned?`, [library.js:322](../../src/core/primitives/library.js#L322)), so a procedure
is copied only from a variable no code expanded so far assigns. Under the tier, code expanded later that
does assign it — a form not yet reached, an `eval`, the debugger — sends whatever copied it back to
interpreted closures from each procedure's next entry, the mechanism of §17. Built ahead every form is
known, and a procedure defined once and assigned nowhere is the global's for good (`unit-procedures`,
[driver.scm:478](../../src/compiler/driver.scm#L478)). Copies are not made inside prebuilt library tables:
an exported macro can expand, in code the library never sees, to a `set!` of the library's variable, and
a spike doing it measured `earley` 1.04x and `dynamic` 1.02x, "not worth that risk" (R214).

**Measured.** P5.1, built ahead, A-B-B-A twice against `fab9853`: `deriv` 1.46x (0.981 → 0.672 s),
`peval` 1.18x, `modular-adt` 1.12x, `sjscompiler` 1.09x; in `run_codegen.js` compiled, `map` of a lambda
over ten elements 162.1 → 52.8 ns and `fold` 95.5 → 19.1 ns; the canonical classes 1.000–1.161x (call
1.161x, fixnum 1.104x). On the way it found that the compiler's own prebuilt image held 487 of its 529
reachable procedures, 42 of `inline.scm`'s running interpreted (R213). P5.2, built ahead: `simplex`
1.70x (1.402 → 0.825 s), `compiler` 1.30x, `maze` 1.21x, `quicksort` 1.12x, `deriv` and `peval` level,
geometric mean over nine programs 1.14x. Under the tier the copies cost compiling time: the canonical
programs run once as a page runs them went 3,139 → 3,220 ms, 0.975x (task 181, open). Neither is the
optimizer cp0 is named after: `cp0.scm` takes only the name from Waddell and Dybvig's pass in Chez
Scheme (`waddell1997fast`; [cp0.scm:37-41](../../src/compiler/cp0.scm#L37)), and has no online scoring,
no effort or size counters and no constant folding — it "copies only bodies small enough to need no
score of what copying them saves".

## 27. A body's definitions as `letrec` groups (P4.1)

R7RS's internal definitions are `letrec*`: each name bound across the body, each value computed and
assigned in turn. Lowered as written, a loop written `(define (loop i) ...)` inside a procedure is a
variable assigned where its definition is, boxed if a nested procedure refers to it, and called through
the box, where the same loop written as a named `let` is placed inline (§14). P4.1 (2026-12-05) rearranges
a body's definitions in the lowering ([ir.scm:1678-1727](../../src/compiler/ir.scm#L1678); `lower-body-in`,
[ir.scm:1631](../../src/compiler/ir.scm#L1631); `arranged-body`,
[ir.scm:1889](../../src/compiler/ir.scm#L1889)):

- a definition whose value is a lambda and whose name is never assigned can be bound before it is
  reached, since making a closure has no effect anything could observe; such definitions are bound as
  `letrec` groups, one per strongly connected component of the graph of which refers to which (Tarjan's
  algorithm, `tarjan1972depth`; `strongly-connected-components`,
  [ir.scm:2032](../../src/compiler/ir.scm#L2032)), each bound no later than the first other form of the
  body that refers to it and after the groups it refers to;
- a definition whose value is a literal, never assigned, is bound by `let` around the rest of the body
  where nothing before it refers to it, so a reference to it is the literal (`constant-binding`) and a
  procedure referring to it captures nothing;
- every other definition stays a definition, in its order, between the groups.

The partition into components is Ghuloum and Dybvig's "Fixing Letrec (reloaded)" (`ghuloum2009fixing`);
binding a `letrec`'s lambdas together is Waddell, Sarkar and Dybvig's "Fixing Letrec"
(`waddell2005fixing`, *Higher-Order and Symbolic Computation* 18(3–4)). It departs from both in two
ways. It is done in the lowering, not as a core form: no `letrec*` form was added to the expander. And
its "simple" bindings are only literals, where Waddell, Sarkar and Dybvig's are any expression that
cannot capture a continuation — "which calls cannot capture a continuation is not known here"
([ir.scm:1712-1714](../../src/compiler/ir.scm#L1712)).

The same `count-evens` with two internal definitions, built with `node repl.js --build defs.scm -o
defs.mjs` at `224bf8b`, from

```scheme
(define (count-evens xs)
  (define (even-int? n) (= 0 (remainder n 2)))
  (define (walk xs acc)
    (cond ((null? xs) acc)
          ((even-int? (car xs)) (walk (cdr xs) (+ acc 1)))
          (else (walk (cdr xs) acc))))
  (walk xs 0))
```

compiles to a procedure in which `even-int?`, over no free variables, is made once per unit, and
`walk` is a loop placed inline (the fast form; the addition is cut short):

```javascript
const $d = $stack.room - 21;
if ($d < 0 && $stack.flushable && $stack.room < $stack.limit) return $flush($proc$js, [xs]);
$t1 = ($mk$fn0.$one ??= $mk$fn0());
even_int_p = $t1;
xs_2 = xs;
acc = 0;
$loop1: for (;;) {
$t2 = (xs_2 === null);
if ($t2 !== false) {
  return acc;
} else {
  $t3 = xs_2 instanceof R.Cons ? (xs_2.car) : R.callBinding((C3.v ?? G3()), [xs_2]);
  $t4 = even_int_p;
  if (typeof $t4 !== 'function') $notProc($t4);
  $t5 = $t4[$RAW];
  $stack.room = $d;
  $t6 = $t5 === undefined ? ($t4[$PRIM] ? $t4($t3) : $foreign($t4, [$t3])) : $t5($t3);
  if ($stack.unsettled) { $t6 = $settle($t6, $d); if ($t6 === $UNWIND) { R.reify($proc$r, 1, new $S0(even_int_p, xs_2, acc)); return $UNWIND; } }
  if ($t6 !== false) {
    $t7 = xs_2 instanceof R.Cons ? (xs_2.cdr) : R.callBinding((C4.v ?? G4()), [xs_2]);
    $t8 = (/* … */) ? (acc + 1) : $add(acc, 1));
    xs_2 = $t7;
    acc = $t8;
    continue $loop1;
  } else {
    $t9 = xs_2 instanceof R.Cons ? (xs_2.cdr) : R.callBinding((C4.v ?? G4()), [xs_2]);
    xs_2 = $t9;
    continue $loop1;
  }
}
}
```

The milestone needed one fix on the way: internal definitions were bound unrenamed by the expander,
so two bodies of one procedure that defined the same name shared a JavaScript variable once both were
bound early, and the tier gave `(105 105)` for `(105 10)` (R204); a body defining a name another has
defined now renames its own (`definition-renames!`, [ir.scm:1773](../../src/compiler/ir.scm#L1773)). `even-int?` is still called through the general call
sequence; P5.2's copying applies to top-level procedures only (§26).

**Measured.** Compiled, a loop of 100 defined inside a procedure 424 → 54.5 ns (a named `let`: 54.6); a
procedure passed on 23.0 → 12.4 ns; the canonical classes 0.991–1.026x, with `lattice` 1.17x, `array1`
1.11x, `quicksort` 1.08x; the lowering itself 1.13x slower. The targets the plan named did not move:
`earley`'s generated code was byte-identical, and `nboyer` and `sboyer` read fewer boxes (336 → 220) for
1.01–1.06x — "a box read is cheap in V8; a box costs where it hides a procedure from the lowering" (R205).

## 28. Multiple values received in place (P4.2)

`(call-with-values producer consumer)` is lowered without the primitive since the snapshot (§18). P4.2
(2026-12-05) added the case `let-values`, `receive` and `define-values` produce: where both operands are
lambdas written in place, the producer takes and defines nothing, and neither reads `this`, the two
bodies run where the call is (`received-in-place?`, [ir.scm:1108](../../src/compiler/ir.scm#L1108);
`lower-values-in-place`, [ir.scm:1150](../../src/compiler/ir.scm#L1150)). A `(values e ...)` in the
producer's tail then binds the consumer's parameters as a `let` would; any other producer is called and
its result spread by the runtime (`R.singleValue`, `R.spreadValues`, `R.valuesFrom`,
[runtime.js:992-1023](../../src/compiler/runtime.js#L992)). The consumer's body is in the call's tail
position, so a loop inside a `let-values` is placed inline. `floor/` and `truncate/` became primitives
on numbers, and `values` is inline.

Built with `node repl.js --build mv3.scm -o mv3.mjs` at `224bf8b`; `(define (swap-diff a b) (let-values
(((x y) (values b a))) (- x y)))` is two assignments and the subtraction (cut short), with nothing
allocated:

```javascript
x = b;
y = a;
$t0 = ((typeof x === 'number' && typeof y === 'number' && /* … */) ? (x - y) : $sub(x, y));
return $t0;
```

and the body of `digits-sum`'s loop, which receives `(floor/ n 10)`, calls the primitive and spreads
its result:

```javascript
$t3 = $t2 === undefined ? ($t1[$PRIM] ? $t1(n_2, 10) : $foreign($t1, [n_2, 10])) : $t2(n_2, 10);
if ($stack.unsettled) { $t3 = $settle($t3, $d); if ($t3 === $UNWIND) { R.reify($proc$r, 1, new $S0(acc)); return $UNWIND; } }
$t4 = R.spreadValues($t3, 2, false);
_cwv0 = $t4;
q = _cwv0[0];
r = _cwv0[1];
```

The plan proposed, after Ashley and Dybvig (`ashley1994efficient`), passing zero or two to eight values
in registers `R.mv0` … `R.mv7` with an `R.MV` marker. The producer/consumer fusion was built; the
registers were not: two values from a call cost 12.4 ns against 3.2 for one, and every caller that does
not destructure — the interpreter, primitives, `dynamic-wind`'s after thunk — would have to make the
values itself (§11.3 of [considered_and_rejected.md](considered_and_rejected.md)). The code does not cite
Ashley and Dybvig. **Measured**, compiled: two values from a call 79.2 → 12.7 ns, one 57.5 → 3.2 ns; a loop
of 100 receiving two 9,867 → 1,018 ns; `define-values` of `floor/` 185 → 16.9 ns; `values-pipeline` under
the tier 41.1 → 3.05 ms (13.5x) and 5.95 → 0.40 KB allocated a step; the canonical classes
0.999–1.041x. Interpreted, a two-clause `let-values` became 13% slower, because `let-values` had nested
its clauses — a later producer saw an earlier clause's bindings, in both tiers — and now binds
temporaries as R7RS 7.3 does.

## 29. `match` clauses as a loop, and constant quasiquote (P4.4)

SRFI 241's `match` expanded each clause's failure into a thunk for the next clause, so trying a clause
made a closure. The plan proposed Maranget's decision trees (`maranget2008compiling`). A ceiling
written by hand on `symbolic-rewriter` (R209) put the cost elsewhere: the SRFI 241 expansion 17.5–17.8
ms, a decision tree 14.2–15.8, the same clauses in order without closures 12.9–15.1. The thunks were the
cost, not the order of tests. P4.4 (2026-12-05) therefore keeps the clauses in order and makes each

```scheme
(let clause ((first #t)) (if first <the clause> <the next clause>))
```

with a failure anywhere in the clause written `(clause #f)` (`prepare-clause`,
[match.scm:411-420](../../src/extras/scheme/match.scm#L411)). That is a loop entered once, which the
compiler places inside its procedure (§14), so a failure is a jump to the next clause and a match makes
no closure. A clause that cannot fail is its code alone. Decision trees are not built, and the code does
not cite Maranget.

The same milestone made two other constant-data changes. **Quasiquote** shares what it need not
rebuild: a part of a template with nothing to evaluate, and a list's tail of such elements, is one
literal, as R7RS 4.2.8 allows, so `` `(tag ,x a b c) `` makes two pairs where it made five
([expander.scm:1144-1159](../../src/core/scheme/expander.scm#L1144); `quasi`,
[expander.scm:1182](../../src/core/scheme/expander.scm#L1182)). **`equal?` against a literal** of up to
twelve pairs and leaves that `===` compares as `eqv?` does, and `member`, `memv` and `memq` of a literal
list of up to eight such items, are written out where the call is — a pair test for each of the
literal's pairs, a `===` for each leaf — but only where the name is `(scheme core)`'s procedure for good,
since all four are Scheme procedures and not primitives
([inline.scm:565-583](../../src/compiler/inline.scm#L565); `literal-comparison-expansions`,
[inline.scm:698](../../src/compiler/inline.scm#L698)). **Measured**, compiled: a match reaching its third
clause 26.2 → 7.1 ns; a quasiquote with a constant tail 16.4 → 3.9 ns (2.4x interpreted); `equal?`
against a list of three 44.3 → 6.0 ns; `memv` 25.7 → 1.35 ns; `symbolic-rewriter` under the tier
17.8 → 11.1 ms, and 3% slower interpreted.

## 30. `case` as a `switch` (P2.4)

R7RS `case` expands in `(scheme control)` into a chain of `if`s testing `(eqv? key 'datum)` on one
local; since task 159 such a test against an exact integer in the safe range is `===`
(`eqv-by-identity?`, §15). P2.4
(2026-12-04) recognizes the whole chain where `eqv?` is the unit's fixed primitive and every datum tests
by identity, and emits one dispatch (the section "Case dispatch",
[emit.scm:1774-1791](../../src/compiler/emit.scm#L1774); `plan-case-dispatch`,
[emit.scm:1901](../../src/compiler/emit.scm#L1901)):

- characters: a range test for a single contiguous clause such as `#\0`…`#\9`, otherwise
  `switch (k instanceof R.Char ? k.codePoint : -1)` with integer labels;
- exact 32-bit integers: `switch (typeof k === 'number' ? k : NaN)`, which a boxed inexact or a
  `BigInt` falls through;
- 24 or more symbols: a unit-level `Map` from symbol to a dense clause index, then an integer `switch`
  in the fast form, and `switch (k)` against the constants in the twin;
- smaller multi-datum tests: one `||` expression.

From `(define (kind c) (case c ((#\a #\e #\i #\o #\u) 'vowel) ((#\0 … #\9) 'digit) ((#\space #\tab
#\newline) 'space) (else 'other)))`, built with `node repl.js --build casesw.scm -o casesw.mjs` at
`224bf8b` (the digit labels between 48 and 57 elided):

```javascript
atom_key = c;
switch ((atom_key instanceof R.Char ? atom_key.codePoint : -1)) {
  case 97:
  case 101:
  case 105:
  case 111:
  case 117:
  {
    return K[0];
  }
  case 48:
  /* … case 49 to case 56 … */
  case 57:
  {
    return K[1];
  }
  case 32:
  case 9:
  case 10:
  {
    return K[2];
  }
  default: {
    return K[3];
  }
}
```

The plan cited Clinger's "Rapid Case Dispatch in Scheme" (`clinger2006rapid`); the code does not, and
what it builds is JavaScript's `switch`, which V8 compiles to a jump table, and range tests, not
Clinger's dispatch structure. **Measured**, compiled: an eight-clause character `case` 3.3 → 2.0 ns,
symbols 1.17–1.23x; `parsing` 1.048x. The plan had diagnosed `case` chains as a main part of
`parsing`'s 22.9x distance from plain JavaScript; 1.048x does not bear that out, and R216's profile found
the time in `scanchar`, `consumechar` and `char-whitespace?` instead.

## 31. Continuations used only to escape, as regions (P6.2)

A `guard` is `call/cc` around `with-exception-handler` (`src/core/scheme/control.scm`), so every `guard`,
raised through or not, captured a continuation: compiled code saved every frame beneath it and resumed
each later (§6). Most such continuations are only ever called, to leave the body early. The plan proposed
the classic answer for JavaScript: find them, and compile `(k v)` as a `throw` caught where the
`call/cc` was. The gate measured that first (R217, built ahead): a throw caught one frame up cost about
840 ns for the first 200,000 throws and then 4,280 ns, at every V8 tier, `--no-opt` included, against
about 460 ns for the existing capture; `fibc` written so ran 3.76 s against 0.47 s, 8x slower. Escape by
*return* written by hand ran `fibc` 14x and `ctak` 18x faster. P6.2 (2026-12-06) built the return.

**Which sites.** `escape.scm`, run after cp0 on the simplified core form
([escape.scm:1-38](../../src/compiler/escape.scm#L1)), makes a site `(call/cc (lambda (k) body))` a
*region* when every use of `k` in the body is a call of it, or an argument for a parameter of one of the
unit's procedures that is itself used only so — a fixpoint over the unit, as `fibc`'s `c` is handed
through `addc` and `fibc` (`escape-only-parameter?`, [escape.scm:318](../../src/compiler/escape.scm#L318))
— and is reached only through lambdas that run within the region's extent: the receiver of a `call/cc`
inside it, the handler and thunk given to the library's `with-exception-handler`, the thunks given to
its `dynamic-wind`, and procedures bound by `let` or `letrec` and only called. A lambda that is a value
anywhere else may outlive the region, and `k` must not be in it. A site in tail position whose
receiver's body ends in a call that could loop back stays a capture, since R7RS calls the receiver in
tail position and a region keeps its own frame (R219; the shape that remains is task 184). The site is
lowered as an `escape` node (`lower-call-cc`, [ir.scm:1038](../../src/compiler/ir.scm#L1038)).

**How it runs.** The region is a frame of the runtime's, `R.callWithEscape`
([runtime.js:1269-1299](../../src/compiler/runtime.js#L1269)): it makes a token of the winds and
handlers in force, calls the receiver with an escape procedure, and gives the receiver's value. The
escape procedure ([runtime.js:1356](../../src/compiler/runtime.js#L1356)) first leaves any extent
entered since — through `leave-extents`, Scheme in `handlers.scm` since P1.4 (§11) — then restores the
region's handlers, records the escape (`escaping`, [unwind.js:1101](../../src/core/interpreter/unwind.js#L1101)),
sets the stack's record `unsettled`, and returns the unwind sentinel. Every compiled frame between
passes the sentinel on as it would for a capture, but saves nothing: `reify` returns at once while an
escape is in flight ([unwind.js:149-153](../../src/core/interpreter/unwind.js#L149)). The region compares
the token and takes the value (`takeEscape`, [unwind.js:1135](../../src/core/interpreter/unwind.js#L1135)).
A capture or a move to the heap begun inside a region saves the region as a frame of its own between its
body's and its caller's (`saveRegion`, `escapeTwin`, [unwind.js:1152-1167](../../src/core/interpreter/unwind.js#L1152)),
where a later escape finds it; JavaScript that is not compiled code between an escape and its region is
passed by a thrown `EscapeJump` ([unwind.js:1177](../../src/core/interpreter/unwind.js#L1177)), a control
signal and not an `Error`. An error JavaScript throws inside a region while a handler installed inside
it is in force is raised from the region's frame (`raisedInRegion`,
[runtime.js:1329](../../src/compiler/runtime.js#L1329)). So the sentinel protocol of Pettyjohn et al.
and Marshall (`pettyjohn2005continuations`, `marshall2009unexceptional`; §3), adopted at the start for
captures, is reused for escapes, for the same reason: on V8 a returned value is cheaper than a throw.

From `(define (first-negative xs) (call/cc (lambda (return) (for-each (lambda (x) (if (< x 0) (return
x))) xs) #f)))`, built with `node repl.js --build esc.scm -o esc.mjs` at `224bf8b`, the procedure's fast
form:

```javascript
const $d = $stack.room - 11;
if ($d < 0 && $stack.flushable && $stack.room < $stack.limit) return $flush($proc$js, [xs]);
$t1 = $mk$fn0(xs);
$stack.room = $d;
$t2 = R.callWithEscape($t1);
if ($stack.unsettled) { $t2 = $settle($t2, $d); if ($t2 === $UNWIND) { R.reify($proc$r, 1, new $S1()); return $UNWIND; } }
return $t2;
```

and, inside the receiver, cp0's `for-each` loop (§26) calling `return_` as any procedure:

```javascript
x = $t4;
$t5 = ((typeof x === 'number' && "number" === 'number') ? x < 0 : $lt(x, 0));
if ($t5 !== false) {
  $t7 = return_;
  if (typeof $t7 !== 'function') $notProc($t7);
  $t8 = $t7[$RAW];
  $stack.room = $d;
  $t9 = $t8 === undefined ? ($t7[$PRIM] ? $t7(x) : $foreign($t7, [x])) : $t8(x);
  if ($stack.unsettled) { $t9 = $settle($t9, $d); if ($t9 === $UNWIND) { R.reify($fn0$r, 1, new $S0(l, return_)); return $UNWIND; } }
}
```

The `R.reify` there is the one every call site has; during an escape it records nothing.

**Measured** (A-B-B-A against the design commit, ms an iteration): built ahead `fibc` 9.29 → 0.94 (9.84x),
`ctak` 21.15 → 8.68 (2.44x), `puzzle` 1.11x, `symbolic-rewriter` 1.05x; under the tier `fibc` 9.47x,
`ctak` 2.19x. Compiled, a `guard` whose body returns 255 → 148 ns, one raising 1,446 → 172 ns, raising
from 20 frames deep 1,090 → 281 ns; an `async-lambda` that waits for nothing 723 → 145 ns. The hand
ceiling's 18x on `ctak` had ignored the tail call of the receiver (R219). Two departures from the design
as written: the escape is taken by the region's frame and not by each call site, which "costs the call
sites no test they did not make already"; and the design had leaned on stale comments in `unwind.js`
about winds and handlers that P1.4 had made Scheme lists (R218). The plan cited Bruggeman, Waddell and
Dybvig's one-shot continuations (`bruggeman1996oneshot`) for this milestone; that paper describes
one-shot continuation segments, not an escape analysis, and the code cites neither it nor any other
escape analysis.

## 32. Raw doubles across procedures, complex loops, vector-writing loops (P6.4)

Integral inexact reals are boxes (`Flonum`, task 43), so a procedure on inexact reals meets boxes wherever
its values are integral, and each operation on a value whose type the fast form cannot see tests for a
box and calls the runtime's generic operation on one. Loops already had a copy on raw doubles (§14),
and task 88 had given a procedure that calls only itself an entry on them. P6.4 (2026-12-06 and 07) generalized both,
in three new files.

**Procedures** ([raw.scm:1-90](../../src/compiler/raw.scm#L1)). A procedure that only computes — reads
locals, globals, vectors and pairs; does arithmetic and comparisons; calls primitives whose expansions
only compute; builds vectors and lists; and calls itself and the unit's other procedures through their
own entries — gets a second entry, `$proc$d`, in which each value is held one of four ways: `d` a raw
double, `q` a raw double or any Scheme value that is no JavaScript number, `s` a Scheme value, `b` a
JavaScript boolean. It may not assign, write a vector, make a closure, run a loop or call anything else,
so nothing it does is seen but what it answers; one that meets a value it does not take — an exact
integer where it took an inexact, a complex number, an index out of range — gives up by throwing
`R.rawFail` (`R.rawMiss`, [runtime.js:1553](../../src/compiler/runtime.js#L1553)), and the fast form that
entered it makes the call the ordinary way from the start. Because nothing in an entry has an effect, an
expression it computes twice in one scope is computed once (`raw-shared!`,
[raw.scm:698](../../src/compiler/raw.scm#L698)). The entry is kept on the procedure under a key naming its
arity, `$raw<n>`, so another procedure's entry can call it through the callee's global at every call,
passing a mask of which arguments it holds raw (`raw-keyed-entry`, [raw.scm:1256](../../src/compiler/raw.scm#L1256)).

The fast form enters the entry through an attempt beside it, `$proc$h` (`raw-head`,
[raw.scm:1292](../../src/compiler/raw.scm#L1292); `raw-attempt`, [raw.scm:1331](../../src/compiler/raw.scm#L1331)).
Since a failure is a throw, about 4.4 µs (R217), the attempt counts failures and, where more than one in
`raw-failure-rate` (256, [raw.scm:119](../../src/compiler/raw.scm#L119)) fail, skips the entry for
`raw-failure-skip` calls (1,048,576); a callee with no entry skips it as long at once, and running out of
stack room skips it in proportion to the room there was. From `(define (sq x) (* x x)) (define (norm x y)
(sqrt (+ (sq x) (sq y))))`, built with `node repl.js --build rawd.scm -o rawd.mjs` at `224bf8b`, `norm` —
with `sq` copied into it twice by P5.2 (§26) — begins

```javascript
{
  if ($proc$s > 0) {
    $proc$s--;
  } else {
    const $v = $proc$h(x, y);
    if ($v !== R.rawNo) return $v;
  }
}
```

before its ordinary body, and the unit adds

```javascript
const $proc$d = function (x, y, $room) {
  if ($room < 21) throw R.rawRoom;
  const $r0 = R.rawDouble(x);
  const $r2 = R.rawDouble(y);
  return R.rawSqrt((($r0 * $r0) + ($r2 * $r2)));
};
const $proc$x = function ($m, x, y, $room) {
  return $proc$d(($m & 1 ? R.fromQ(x) : x), ($m & 2 ? R.fromQ(y) : y), $room);
};
let $proc$n = 0, $proc$a = 0, $proc$s = 0;
const $proc$h = function (x, y) {
  if (++$proc$a === 65536) { $proc$a = 0; $proc$n = 0; }
  try { return R.inexactReal($proc$d(x, y, $stack.room)); }
  catch ($e) {
    if ($e === R.rawFail || $e instanceof R.SchemeError) {
      if (++$proc$n >= 16 && $proc$n * 256 > $proc$a) { $proc$n = 0; $proc$a = 0; $proc$s = 1048576; }
    } else if ($e === R.rawAbsent) {
      $proc$n = 0; $proc$a = 0; $proc$s = 1048576;
    } else if ($e === R.rawRoom) {
      $proc$s = 4 * $stack.room;
    } else {
      throw $e;
    }
  }
  return R.rawNo;
};
```

with `$proc$js.$raw2 = $proc$x;` as the unit returns the procedure. `R.rawDouble`
([runtime.js:1597](../../src/compiler/runtime.js#L1597)) takes a Scheme value for its double only if it
is an inexact real, so `(norm 3 4)` on exact integers fails into the ordinary body, whose answer is
exact. Under the tier the global holds the interpreter's closure, so the keyed entry is copied onto it
when the closure is run compiled (`runCompiled`, [values.js:341](../../src/core/interpreter/values.js#L341));
until that was found, no entry-to-entry call had ever been made under the tier or in a page, and every
test passed, because a missing entry is only slower (R222; the counting test of §25).

**Complex loops** ([complex.scm:1-35](../../src/compiler/complex.scm#L1)). The raw copy of a loop can
hold an inexact complex local as two raw doubles, its parts, where each use of it is a part read or `+`,
`-` or `*` with another such number; the arithmetic is written in the runtime's order for two inexact
complexes (`addComplex` and the rest), so the copy computes the same doubles as the ordinary loop bit
for bit. A real times a complex is not split, since the tower treats signs of zeros and NaNs differently
there. An expression's parts are limited to `complex-parts-limit` (64) nodes, since each product writes
each operand's parts twice.

**Vector-writing loops** ([writes.scm:1-41](../../src/compiler/writes.scm#L1)). A loop's raw copy may
leave for the ordinary loop only before the iteration has done anything that can be seen. So for a loop
that writes vectors, as `fft`'s `four1` does, the copy's body is rewritten so that every element read that
is an operand of `+`, `-` or `*` beside a real comes before the iteration's first write, as a read of a
raw double; a read after a write moves above it only where the indices — sums of locals and constants —
differ by a nonzero constant or by outer locals tested nonzero on entry, or the vectors are tested
distinct. The ordinary loop is as written.

**Measured** (built ahead, A-B-B-A twice): part 1, `ray` 4.43x (0.885 → 0.200 s), geometric mean over 25
programs 1.063x, `array1` 0.981x; part 2, `mbrotZ` 5.72x (0.486 → 0.085 s), the other 24 programs'
code byte-identical; part 3, `fft` 3.45x (0.169 → 0.049 s; a hand copy beside it 0.046 s). An unentered
copy costs the ordinary loop 1–2%, 9% if the copy ran first in the process. The gate had been set by hand
copies (`ray` 4.9x); raw doubles alone reached 3.0x of it, and the rest was reading each value once —
cp0's copies of `point-x` read a vector twice, and V8 did not merge the reads (R221). Built in new files,
not by generalizing task 88's `raw-double-function`, which no longer exists. Not built: vectors of
inexact reals as `Float64Array`s, since the hand copy that set the gate stored boxes as this does, and
`fft`'s data is a global every reader would see typed (§11.12 of
[considered_and_rejected.md](considered_and_rejected.md)). The three files cite no paper.

## 33. One flag for every call's way back (P5.3)

Every compiled call whose value is wanted must notice a callee that answered with something other than a
value: a pending tail call it had no room to make (§8), or the unwind sentinel of a capture, a move to
the heap (§6, §7) or, since P6.2, an escape. Until P5.3 each such site tested the value's class and
compared it with the sentinel. The plan proposed an interprocedural effect analysis to prove sites need
neither test, and entries with no checks. Its premise failed at the first look (R215): a tail call to
another procedure or a primitive made without room returns a pending call, so "can return a tail call"
holds of nearly everything; and the cost was the tests at every site, which meet values of every type
and stay general in V8, not their bytecode. Ceilings, built ahead over 27 programs: both tests removed,
unsoundly, 1.107x; one boolean, prototyped, 1.092x.

P5.3 (2026-12-06) built the boolean. Whatever answers other than a value sets `compiledStack.unsettled`
([unwind.js:304-318](../../src/core/interpreter/unwind.js#L304)): `pendingCall` in `values.js`, through
which `R.tailCall`, `apply`, `call-with-values`, `dynamic-wind`, `call/cc`, `with-exception-handler`,
`eval` and every raise answer; `R.capture`, `R.flush` and `R.reify`; the interpreter abandoning a run
for a capture; since P6.2 an escape procedure. A call site reads the flag and looks at the value only
when it is set (`settle-call!`, [emit.scm:2702-2729](../../src/compiler/emit.scm#L2702)):

```javascript
if ($stack.unsettled) { $t6 = $settle($t6, $d); if ($t6 === $UNWIND) { R.reify($proc$r, 1, new $S0(even_int_p, xs_2, acc)); return $UNWIND; } }
```

(from §27's excerpt). `$settle` is `settleAt` ([runtime.js:1487](../../src/compiler/runtime.js#L1487)),
which makes the pending calls with the room the caller leaves and clears the flag. The invariant the
code states is one-sided: the flag may be set with nothing in flight, which costs one look at the value,
and is never clear while something is. The first build missed `pendingRaise`, a raise reaching a
compiled caller that took it for a value.

**Measured**, built ahead against its parent: 1.074x over the 27 programs (list 1.085x, fixnum 1.124x,
call 1.067x, flonum 1.062x, continuation 1.019x; `earley` 1.16x, `lattice` 1.15x; none below 0.997x);
under the tier the canonical programs 1.058x; generated code 2.7–3.7% smaller. One construct lost:
`call-with-values` of a producer and consumer passed in, 48.7 → 53.7 ns (0.91x). Not built: the effect
analysis, unchecked entries (arity and callee tests had measured 1.00–1.03x, R153), and omitting frame
classes and twins (§11.8 of [considered_and_rejected.md](considered_and_rejected.md)).

## 34. JavaScript interop at each site (P3.1–P3.4)

Interop was a constraint from the start (§4, §24), but no benchmark measured it until P0.2's `host-js`
class (`dom-scene`, `event-loop`, each beside plain JavaScript; §25), and Phase 3 of the optimizer plan
followed from what it showed.

**P3.1, the site's own property access** (2026-12-04). Dot notation reads as primitives: `o.p` as
`(js-ref o "p")`, `(set! o.p v)` as `(js-set! o "p" v)`, `(o.m a)` as `(js-invoke o "m" a)`, and
`#{(k v) ...}` as `(js-obj 'k v ...)`. Each primitive reads `obj[prop]` with a name it is given at run
time, so every property any program read was read at one site, which V8 looks up by hashing once it has
seen more than four shapes. Where the name is a string written in the code, the compiler now writes the
read, the write and the method lookup at a site of its own, an object literal as a JavaScript literal,
and a method call through fixed-arity helpers that pass arguments without an array (`invoke0` …,
[runtime.js:434](../../src/compiler/runtime.js#L434)); the conversions are still the primitives' own
([inline.scm:760-788](../../src/compiler/inline.scm#L760)). From

```scheme
(define (area box) (* box.width box.height))
(define (grow! box k) (set! box.width (* k box.width)))
```

built with `node repl.js --build interop.scm -o interop.mjs` at `224bf8b` (multiplications cut short):

```javascript
$t0 = "width";
$t1 = box != null ? ($stored(box, $t0, box.width)) : R.callBinding((C1.v ?? G1()), [box, $t0]);
$t2 = "height";
$t3 = box != null ? ($stored(box, $t2, box.height)) : R.callBinding((C1.v ?? G1()), [box, $t2]);
```

```javascript
$t4 = box != null ? ((box.width = $storable($t3), (typeof $t3 === 'number' || $t3 instanceof R.Flonum) && R.noteSchemeStore(box, $t0, $t3), undefined)) : R.callBinding((C0.v ?? G0()), [box, $t0, $t3]);
```

and the same program's literal `#{(width 3) (height 4) (describe ...)}` and method call `(box.describe
"px")`, the latter in the top level into which P5.2 copied a one-line `label`:

```javascript
$t2 = ({width: $storable(3), height: $storable(4), describe: $storable($t1)});
```

```javascript
$t6 = box != null ? ($invoke1(box, box.describe, $t5)) : R.callBinding((C4.v ?? G4()), [box, $t4, $t5]);
```

Compiled, a property read went 16.0 → 1.8 ns, a two-argument method call 51.3 → 10.8 ns, `js-new` 8.3x;
`dom-scene` under the tier 1.39x. It found R193: the tier's compiled closures ran through the
interpreter whenever called as methods.

**P3.2, fixed-arity wrappers.** A procedure of up to three parameters and no rest parameter faces
JavaScript as a function of that many parameters, in both tiers (§4;
[values.js:206-250](../../src/core/interpreter/values.js#L206)): a call from JavaScript 1.47–1.84x. Its
target, `event-loop`, gained 1.02x; arrays had been a third of a call's cost (R194).

**P3.3, methods compiled.** Compiled `define-class` methods run compiled when called as methods, `this`
is read through `R.thisAt` and `R.thisOf`, and compiled code calls a compiled method through its entry
with frames counted, so that recursion through methods moves to the heap (§10). A field-reading method
428.5 → 10.9 ns; `dom-scene` under the tier 67.3 → 7.15 ms. Closed-world records and a `$self` parameter
were not built (R200; §11.1 of [considered_and_rejected.md](considered_and_rejected.md)).

**P3.4, `async-lambda` and hash tables.** The plan proposed an ANF normalizer in the compiler and native
JavaScript `async` functions. Built instead: `async-lambda` as a macro of `(scheme-js promise)` that
turns the body into continuation-passing style over promises (`%async-then`), so the interpreter runs
the same expansion and the code between two waits is ordinary code, compiled as any other
([promise.scm:1-60](../../src/extras/scheme/promise.scm#L1)). Native `async` was closed at its gate:
about 700 of a call's 870 ns was the `guard` an `async` function would need too (R202); once P6.2 made
that `guard` a region, an `async-lambda` that waits for nothing went 723 → 145 ns (§31). SRFI 125's tables of `equal?` stay native, in an `eqv`
store, until a key with parts arrives ([hash_table.scm:22-30](../../src/extras/scheme/hash_table.scm#L22));
a symbol lookup there went 132.1 → 40.2 ns. The record of what the plan expected and found is R201.

## 35. The other engines, the browsers, and what they changed (tasks 145–171)

From 2026-11-24 the stocktake also ran on SpiderMonkey and JavaScriptCore shells, in Chrome, Firefox and
Safari, and against Hoot, Spritely's compiler from Guile Scheme to WebAssembly (`hoot`). The numbers are in
[results.md](results.md); what they changed in the design is recorded where it landed:

- **The stack budget** is measured on the engine at load rather than fixed (task 170, R190; §7): the
  fixed 65,536 slots was more than SpiderMonkey's shell, a Firefox Worker or a Chrome Worker holds.
  Smaller fixed budgets, swept in task 146, cost more than they saved on V8.
- **Builds are strict code** (task 150, R184; §23): loaded as sloppy scripts, Firefox spent 70% of
  `deriv`'s samples making `arguments` objects for the arity test. The rest of Firefox's gap needs the
  caller to pass the argument count, which the user left as it is (2026-11-28).
- **A loop's raw copy has variables of its own**, unshared with the general loop, for JavaScriptCore
  (task 150, R182; §14), and **value-position loops containing a placed loop are lifted** to unit-level
  helpers, which took `fft`'s `four1` and `simplex` back under JavaScriptCore's inlining and
  optimizing-tier size limits (task 171 as P1.5, R192; §14).
- **Quotients and `exact-integer?`** (task 161, R186; §15): Safari spent 23% of `maze` in `fmod` from a
  `%` on doubles; a quotient of two 32-bit integers is now `| 0`.
- **The unit's cells first** (tasks 168, 169; R188, R189; §16): on ARM64 two variables declared beside a
  cell moved the cells `triangl` reads past one load instruction's reach.
- **Continuations in Chrome** (task 151): `ctak` built ahead ran 3.3x slower in Chrome only under
  Puppeteer, because the DevTools protocol's `Runtime` domain makes a throw of a non-`Error` dearer, and
  an ahead-of-time continuation's invocation throws a plain object (`NativeJump`). Measured without the
  protocol attached, Chrome was 0.76–0.90 of Node's time; the jump stayed a plain object, since an
  `Error` would pay for a stack trace at every jump.

The decision these runs produced is a rule for later work: **"Chrome and V8 decide; Firefox and Safari
weigh in but cannot overrule"** (2026-11-25). A change slowing V8 beyond noise in any class does not
land; a win elsewhere that is neutral on V8 is taken; code generated per engine is avoided. Hoot, for its
part, showed four places a Scheme on WebAssembly was faster (`cpstak`, `mbrotZ`, `fft`, `simplex`), and
the diagnosis of each became a task: closures as one function (task 142, §4), complex arithmetic before
the tower (task 148), loops placed in their procedures (task 149, §14), integral inexacts (task 88,
§14). At the ninth stocktake Hoot was faster on `cpstak` alone, whose tail calls grow no stack on
WebAssembly. Kawa, which compiles to the JVM, joined by running the compiler itself once `liveness.scm`'s
`transfer` stopped making a closure Kawa compiled into bytecode the JVM rejected (task 158).

## 36. `map`'s re-entry guarantee (tasks 173–176, 185)

R7RS requires that if a continuation captured inside `map`'s procedure is invoked after `map` has
returned, the earlier return's list is not mutated. Scheme-JS holds `map` to a stronger guarantee: a
`map` re-entered builds its second list from the values computed the first time, whatever the program has
since done to the list the first return gave. Gambit, Guile, Chibi, Hoot and Racket's `r7rs` behave the
same way. The tests that fix it came with task 176 (`tests/core/scheme/list_building_tests.scm`): three
lists, three returns, a continuation taken at the first and at the last element, and

```scheme
(let ((k #f) (results '()))
  (let ((result (map (lambda (x)
                       (if (= x 2) (call-with-current-continuation (lambda (c) (set! k c) x)) x))
                     '(1 2 3))))
    (set! results (cons result results))
    (when (= (length results) 1)
      (set-car! result 'changed)
      (k 20))
    (reverse results)))
⇒ ((changed 2 3) (1 20 3))
```

which passes compiled and interpreted, and fails against a `map` that fills each new pair's tail or
reverses in place.

The guarantee shapes how every list is built. Task 173 (2026-12-01, asked for by the user) made every
procedure whose recursion a program's data makes deep — `map`, `for-each`, `list-copy`, `make-list`, the
expander's walks, the lowering's — a loop that gathers results reversed and reverses once
([list.scm:98-125](../../src/core/scheme/list.scm#L98)): a quasiquoted list of about 3,000 elements had
overflowed the stack. The gathered pairs are new and held by no one else, so a second return builds a new
list and leaves the first; `reverse` copies, so a change to the returned list cannot reach the gathered
one. Built ahead, `map` of one list ran 1.6–6x faster and `deriv` 1.23x; with nothing compiled, `deriv`
ran 0.70x, because a reversal written in Scheme was a second interpreted pass as dear as the first.
Task 175 tried five forms of the reversal in Scheme and recovered none of it; task 176 (2026-12-02) made
`reverse` a JavaScript primitive ([list.js:146](../../src/core/primitives/list.js#L146)), after the user
decided that *Scheme first* admits it, and with nothing compiled `deriv` came back to 0.965 of its time
before task 173. cp0's `map` rewrite (§26) is the same loop, so it keeps the guarantee.

Task 185 (2026-12-07) built the alternative the optimizer plan's P6.3 had pointed at: `map` adding each
pair after the last, testing at each element that the last pair's tail is still `map`'s own symbol, and
copying the prefix where a continuation returned — R7RS's guarantee, not the stronger one. Built ahead
`deriv` went 1.039x and `peval` 1.018x; with nothing compiled `deriv` became 1.32x slower (R223). The user
kept the reversing `map` and task 176's guarantee: tail filling is "worth reopening only for a way of
filling tails that costs nothing interpreted" (§11.11 of [considered_and_rejected.md](considered_and_rejected.md)).
P6.3's own design, a copy of the prefix made lazily at resume, had already failed task 176's test: a
copy made at resume copies the list as it stands then, after the program's `set-car!` (R220). Tail
modulo cons (`bour2021tmc`) is therefore not used in this system.

---

## Doc/code discrepancies

Found while writing this document, and rechecked at `224bf8b`; in each case the code was taken as
authoritative above. Items 1–12 are the snapshot's, with their state now; 13–20 are new.

1. **`assigns-an-import?` does not exist** (still). [compiler_design.md:1490](../compiler_design.md#L1490)
   names it in `expander.scm`; the check is `closed-unit-importing` inside `expand-set`
   ([expander.scm:1063-1112](../../src/core/scheme/expander.scm#L1063)).
2. **Frames copied or shared?** (still). [compiler_design.md:316](../compiler_design.md#L316) says
   "Multi-shot works because frames are copied rather than consumed", and the `unwind.js` header says
   "Frames are *copied* on the way in" ([unwind.js:37-41](../../src/core/interpreter/unwind.js#L37)); the
   code shares them — `CompiledFrame.step` and `drive` pass the saved frame to the twin, "Shared, never
   copied" ([frames.js:1316-1319](../../src/core/interpreter/frames.js#L1316),
   [unwind.js:778-780](../../src/core/interpreter/unwind.js#L778)), as
   [compiler_design.md:398-400](../compiler_design.md#L398) itself says.
3. **The constraint table's interop row is stale** (still). [compiler_design.md:1981](../compiler_design.md#L1981)
   says a JavaScript function's integral result "reads as exact through `js-invoke` and inexact through
   a direct call"; [Interoperability.md:30-47](../Interoperability.md#L30) and task 47 say exact both
   ways, and `callForeign` converts with `jsToScheme` always
   ([values.js:970](../../src/core/interpreter/values.js#L970)). The row also says "No benchmark
   measures interop yet", which P0.2's `host-js` class (§25) and P3.1–P3.4 (§34) have overtaken.
4. **The R7RS row lists deviations that no longer hold** (still).
   [compiler_design.md:1986](../compiler_design.md#L1986) lists "`equal?` on circular structure,
   `read-char` returning strings". `equal?` implements Adams and Dybvig's algorithm and terminates on
   circular arguments ([equality.scm:4-17](../../src/core/scheme/equality.scm#L4)); running
   `(equal? a b)` on two distinct circular lists printed `#t`, and `(char? (read-char
   (open-input-string "a")))` printed `#t` (CLI, at the snapshot). The row's third item, file procedures
   returning a procedure's exact integer as inexact, was fixed by task 47. Its refusal of
   "`raise-continuable` handed to a compiled procedure as a value" is narrower since P1.4 (§11).
5. **`runtime.js`'s header** says "an exact integer is a `BigInt`" (still;
   [runtime.js:4-7](../../src/compiler/runtime.js#L4)); since task 43 an exact integer is a JavaScript
   number in the safe range ([number_representation.js:4-16](../../src/core/interpreter/number_representation.js#L4)).
6. **Self-hosting speed-ups disagree** (still): `ir.scm` and `lowering.js` say compiling the library makes
   the tier worth 1.5x → 20x ([ir.scm:13-15](../../src/compiler/ir.scm#L13), [lowering.js:62-65](../../src/compiler/lowering.js#L62));
   [compiler_design.md:1631-1633](../compiler_design.md#L1631) says 1.33x → 25x. `lowering.js:22` says
   lowering is 16x the JavaScript it replaced; task 11 says ~18x. Probably different measurements; none
   is dated in the text.
7. **`ir.scm`'s header** says each step of compiled `assq`/`memq`'s loop "goes through the tier's
   trampoline" (still; [ir.scm:28-37](../../src/compiler/ir.scm#L28)); since task 18 such loops compile
   to JavaScript loops (§14).
8. **`lift.scm`'s example factory** ([lift.scm:16-21](../../src/compiler/lift.scm#L16)) still shows
   two functions and `$fn0.$resume = $fn0$r`; since task 142 a closure is one function, its own raw
   entry, marked by its lambda's descriptor, and its twin is the unit's (§13 excerpt).
9. *(Corrected in `compiler_design.md` on 2026-11-06.)* **Convention A "faster-measured in the published
   literature", rejected "not about speed"**, while the project's own bake-off measured B faster on the
   normal path and overall (R10).
10. *(Resolved by task 88, 2026-11-27.)* **"Nothing inside it boxes"** for loops on raw doubles: at the
    snapshot a comparison of a raw-double variable with an operand not known to be real reboxed the
    variable each iteration (`R.inexactReal(x)`); the loop now holds a double of such an operand (§14).
11. **`ahead.scm`'s header** says code naming `dynamic-wind`, `guard` or `parameterize` refuses a
    program (still; [ahead.scm:22-26](../../scripts/lib/ahead.scm#L22)); since tasks 106 and 108 they are
    supplied in Scheme, and since P1.4 they are `(scheme core)`'s in every configuration (§23).
12. **The AOT excerpts are as the bundler left them** (still). The emitter writes `typeof 2 === 'number'`
    for a constant operand, and the tier's output shows `typeof 0 === 'number'` (§15); the bundled
    ahead-of-time modules show `"number" === 'number'` and stray `R.UNRESOLVED;` statements, so some
    rewriting happens in the rollup step ([ahead_bundle.js](../../src/packaging/ahead_bundle.js)). Not
    traced further.
13. **`unwind.js`'s header, step 3**, says "Generated code checks for `UNWIND` after every non-tail
    call" ([unwind.js:23](../../src/core/interpreter/unwind.js#L23)); since P5.3 it reads
    `compiledStack.unsettled` and looks at the value only when it is set (§6, §33), as the same file's
    doc of `compiledStack` says ([unwind.js:304-316](../../src/core/interpreter/unwind.js#L304)).
14. **Raising from compiled code, described as before P1.4.** `raiseFromCompiledCode`'s comment
    ([ast_nodes.js:1062-1081](../../src/core/interpreter/ast_nodes.js#L1062)) and
    [compiler_design.md:489-512](../compiler_design.md#L489) say a compiled procedure never establishes
    a handler or a wind, since one naming them is not compiled; since P1.4 such procedures are compiled
    and the handlers and winds are Scheme lists (§11). The `ir.scm` header says the same of the
    compiler's own code ([ir.scm:38-40](../../src/compiler/ir.scm#L38)), and `ahead.scm`'s comment on
    `library-primitives` says the primitives keep winds and handlers "as frames of the interpreter's"
    ([ahead.scm:199-202](../../scripts/lib/ahead.scm#L199)).
15. **`control-globals`.** [compiler_design.md:1728-1732](../compiler_design.md#L1728) says "only `eval`
    remains in `control-globals` as a tier decline"; the list holds `call/cc`,
    `call-with-current-continuation`, `call-with-values`, `eval`, `call-with-escape-continuation`,
    `exit` and `emergency-exit` ([ir.scm:96-99](../../src/compiler/ir.scm#L96)). A direct call of
    `call/cc` or `call-with-values` is lowered without recording the name, so in practice they decline
    only when reached another way.
16. **`ir.scm`'s grammar** ([ir.scm:63-80](../../src/compiler/ir.scm#L63)) lists neither the `escape`
    node of P6.2 nor the `lifted` value of a `letrec`'s `inline` of P1.5 (§18).
17. **"Fixing Letrec"'s venue.** At `224bf8b` `ir.scm` cites it as "JFP 15(4), 2005"; it appeared in
    *Higher-Order and Symbolic Computation* 18(3–4), and the SCC partitioning P4.1 does is Ghuloum and
    Dybvig's "Fixing Letrec (reloaded)" (2009). The working tree this document was checked against
    already corrects the comment ([ir.scm:1690-1694](../../src/compiler/ir.scm#L1690)), uncommitted, with
    a matching change to `compiler_design.md`; line numbers past 1690 of `ir.scm` cited here are the
    working tree's, four more than at `224bf8b`.
18. **Prior work the plan cited and the code does not.** P4.2's fusion is described as "after Ashley and
    Dybvig" in the plan and the record, and P2.4 cites Clinger's "Rapid Case Dispatch in Scheme"; neither
    is cited in the code, and P2.4's `switch` is V8's jump table, not Clinger's dispatch (§28, §30).
    `cp0.scm` takes only its name from Waddell and Dybvig 1997 (§26).
19. **`emit.scm`'s `raw-double-function`**, named in the plan and in task 88's record, no longer exists:
    P6.4 replaced it with `raw.scm` (§32).
20. **`lazy-streams` in bounded space** (open, task 183): P1.3 claimed O(1) space for `delay-force`, and
    `lazy-streams` over 50,000 elements does not run in a 64 MB heap; the cause in this system was not
    found (interpreter_foundations.md §10).
