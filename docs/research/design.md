# Scheme-JS's compiler: the main ideas

Research notes on the Scheme-to-JavaScript compiler of Scheme-JS, as raw material for articles and
papers. Written against branch `compiler-investigation` at commit `4f6d37d` (dated 2026-10-18; read 2026-11-06).

**How to read the citations.** A link `[emit.scm:481](../../src/compiler/emit.scm#L481)` points at a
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
- a compiler from Scheme to JavaScript source, written in Scheme (`src/compiler/`, 11,462 lines
  counting its JavaScript support), which runs as a tier attached to the interpreter, up front over
  a whole environment, or ahead of time over a whole program (`node repl.js --build PROGRAM -o
  OUTPUT`).

The pipeline, with the module that owns each step:

| step | input → output | where |
|---|---|---|
| read | text → data, lists carrying their source span | `src/core/scheme/reader.scm` |
| expand | data → *core forms*, tagged lists, every local renamed unique | `src/core/scheme/expander.scm` |
| assemble | core forms → evaluator nodes, each keeping its core form | `src/core/interpreter/assembler.js` |
| lower | a `lambda` core form → IR (tail position, local/global, loops) | [`ir.scm`](../../src/compiler/ir.scm) |
| plan | IR → which locals are boxed, each nested lambda's free variables | [`lift.scm`](../../src/compiler/lift.scm) |
| emit | IR → statements as data, two forms per procedure | [`emit.scm`](../../src/compiler/emit.scm), [`inline.scm`](../../src/compiler/inline.scm) |
| liveness | the resumable form's statements → what each saved frame holds | [`liveness.scm`](../../src/compiler/liveness.scm) |
| scopes, maps | IR and rendered lines → source map with scopes | [`scopes.scm`](../../src/compiler/scopes.scm), [`sourcemap.scm`](../../src/compiler/sourcemap.scm) |
| decide | what to compile, what to decline and why | [`driver.scm`](../../src/compiler/driver.scm), [`safety.scm`](../../src/compiler/safety.scm), [`tier.scm`](../../src/compiler/tier.scm) |
| instantiate | text → a function, by `new Function` | [`host.js:125`](../../src/compiler/host.js#L125) |
| run | compiled code's runtime: calls, cells, arithmetic, capture | [`runtime.js`](../../src/compiler/runtime.js), [`unwind.js`](../../src/core/interpreter/unwind.js) |

Module sizes (lines, `wc -l`): `emit.scm` 3,699; `ir.scm` 1,467; `driver.scm` 970; `runtime.js` 775;
`sourcemap.scm` 519; `tier.scm` 501; `scopes.scm` 455; `inline.scm` 439; `prebuilt.js` 421;
`lift.scm` 349; `liveness.scm` 266; `host.js` 260; `build_host.js` 260; `lowering.js` 248;
`ahead.js` 231; `index.js` 228; `safety.scm` 217; `tiering.js` 74; `compiler.sld` 60;
`runtime_object.js` 23. The capture protocol, which both tiers use, is in the interpreter's
`unwind.js` (1,055 lines), deliberately: "the interpreter must not depend on the compiler"
([compiler_design.md:247](../compiler_design.md#L247)).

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
other system's (above 1, Scheme-JS is slower), from the stocktake of 2026-11-07
([stock-2026-11-07.md:112-123](../../benchmarks/results/stock-2026-11-07.md#L112),
[L142-153](../../benchmarks/results/stock-2026-11-07.md#L142); [results.md](results.md) §4.1, where the 95%
intervals are):

| class | Chez | Racket | Gambit's C | plain JavaScript |
|---|---|---|---|---|
| call | 5.26x | 4.25x | 4.37x | 1.15x |
| fixnum | 2.62x | 2.32x | 2.08x | 1.90x |
| bignum | 0.90x | 0.76x | 0.56x | |
| flonum | 2.05x | 1.72x | 2.18x | 1.62x |
| list | 6.04x | 3.69x | 4.30x | |
| vector | 3.61x | 2.18x | 1.48x | |
| string | 3.38x | 1.31x | 3.42x | |
| continuation | 31.7x | 7.40x | 8.98x | |

The same stocktake has Scheme-JS faster than Gambit's JavaScript backend in every class (0.015-0.78 of
its time), and the tier within 1.08x of compiling up front in every class. The table in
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
[unwind.js:69-80](../../src/core/interpreter/unwind.js#L69); [unwind.js:32-37](../../src/core/interpreter/unwind.js#L32));
a capture made by compiled code itself throws nothing. *Invoking* a continuation does throw where it
must cross JavaScript frames: `ContinuationUnwind` across nested interpreter runs, `NativeJump` to a
driver (§6), both plain objects rather than `Error`s (task 96).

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

[compiler_design.md:65-71](../compiler_design.md#L65) now gives both reasons, slower overall (R10) and a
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
completion before returning ([compiler_design.md:183-204](../compiler_design.md#L183)). Compiled code
wants none of that between compiled procedures, so a compiled procedure is two functions (task 72):

- **the procedure** — what Scheme holds, `eq?` compares and JavaScript is given — made by
  `markProcedure` ([runtime.js:640](../../src/compiler/runtime.js#L640)) over
  `createCompiledProcedure` ([values.js:384](../../src/core/interpreter/values.js#L384)). Its plain
  call converts, calls the code directly, and only if the code returns something unfinished — a
  pending `TailCall`, the unwind sentinel, or a throw — starts a run of the interpreter whose first
  step takes it up (`Interpreter.callCompiledEntry`,
  [interpreter.js:577](../../src/core/interpreter/interpreter.js#L577); `CompiledEntryRemainder`,
  [frames.js:724](../../src/core/interpreter/frames.js#L724)). Task 92 made the run lazy; previously
  every call started one, about half a microsecond a call.
- **its code**, the fast form — the procedure's raw entry, under the symbol `SCHEME_RAW_CALL`
  ([values.js:56](../../src/core/interpreter/values.js#L56)) — which takes and returns Scheme values,
  including a pending `TailCall` and the sentinel. Compiled code, the interpreter and
  `callSchemeProcedure` call this.

Measured cost of the split ([compiler_design.md:214](../compiler_design.md#L214), `run_codegen.js`,
best of five): a direct tail call 1.0 → 2.4 ns; making a closure 13.5 → 14.5–14.9 ns; JavaScript
calling a compiled procedure about 600 ns, as for an interpreted closure, "where calling the code
itself was 30 ns and wrong"; the canonical suite within 1–2% per class except `earley` 7–8% slower.
The alternative of wrapping a compiled procedure only where it leaves Scheme was rejected because
"each exit it missed would be the bug again" ([compiler_plan.md, *Decided*](../compiler_plan.md)).
Task 139 measured the ceiling of making a nested closure one function (its fast form alone): the list
class 1.08x over sixteen programs, `graphs` 1.37x; the sound version is open as task 142.

## 5. Every procedure is emitted twice

Straight-line JavaScript cannot be resumed in the middle, so each procedure is emitted as

- **the fast form**, ordinary JavaScript, which is what runs; and
- **the resumable form** (the "twin"), a state machine over the procedure's own call sites, entered
  as `($pc, $f, $r)` — the block to resume at, the saved frame, the value the suspended call returned
  ([emit.scm:11-29](../../src/compiler/emit.scm#L11)).

One emitter produces both, with a mode (`form-mode`, [emit.scm:1038](../../src/compiler/emit.scm#L1038)).
Only control flow differs — `if`, calls, captures, loop heads — and every expression (inlining, global
reads, temporaries) is the same code, "so the two forms cannot drift apart in what they mean"
([compiler_design.md:231-236](../compiler_design.md#L231)). The twin is generated first, because it
decides where each call site resumes and what a frame saves there, which the fast form must spill into
([emit.scm:3648-3653](../../src/compiler/emit.scm#L3648)). The two must give each value the same
temporary name — "each counts from zero and both walk the same IR in the same order"
([emit.scm:1015-1017](../../src/compiler/emit.scm#L1015)) — and `check-temporaries!`
([emit.scm:3299](../../src/compiler/emit.scm#L3299)) verifies it, excepting a loop on raw doubles that
only the fast form has.

**Statements are data.** The emitter builds each statement as a tagged list — `assign`, `eval`,
`return`, `raw`, `text`, `if`, `goto`, `branch`, `spill`, `guarded`, `suspend`, `tail` — and each
expression as a list of strings (JavaScript text) and symbols (locals a frame can hold), rendered last
([emit.scm:41-66](../../src/compiler/emit.scm#L41); `render-statement`,
[emit.scm:481](../../src/compiler/emit.scm#L481)). So which locals a statement reads is in the data,
which liveness needs (§6). The Scheme emitter replaced a JavaScript one after producing byte-identical
output across the tests, the benchmarks, the standard library and the compiler, except for frames
that save less (task 20; [compiler_design.md:238-243](../compiler_design.md#L238)).

**What the twin costs.** Code size: 2.21x against the fast form alone (R41); by 2026-10-06 the twins
were 47% of the shipped libraries' generated code and 49% of the compiler's, and the twins that can
never run (no `reify` in them) only 1.9% and 1.3% (R132), so dropping provably-unneeded twins (task
120, demoted) buys little. Compile time: under the tier the twin is "half of the compiling, and
compiling is most of a short program's first run" (R167): run once, programs spend 41–64% of their
time in the tier's hooks, 49–57% of that generating twins, against 16–23% for the fast form; with no
twins (unsound) the programs compile 1.6–2.0x faster and run 1.11–1.44x faster. Generating the twin
only when a frame is first saved is task 143 (open). The project's rule for strict CSP permits that:
"an option that needs `new Function`, such as materialising a resumable form on first capture, is
allowed as long as the eager form remains the CSP fallback" (*Decided*, compiler_plan.md).

**Generated code: `fib`, fast form.** Program `fib.scm`:

```scheme
(import (scheme base) (scheme write))
(define (fib n)
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(display (fib 25))
```

Built with `node repl.js --build fib.scm -o fib.mjs` from the repository root; the program's own
table is near the end of the ~1 MB module. Elisions marked `/* … */` are this document's:

```javascript
function $S0(n) { this.n = n; }
function $S1($t5) { this.$t5 = $t5; }
const $proc = { "fib": function (n) {
  let $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7, $t8, $t9, $t10, $t11;
  if (arguments.length !== 1) R.wrongArity("fib", 1, false, arguments.length);
  const $d = $stack.room - 21;
  if ($d < 0 && $stack.flushable) return $flush($proc$js, [n]);
  $t0 = ((typeof n === 'number' && "number" === 'number') ? n < 2 : $lt(n, 2));
  if ($t0 !== false) {
    return n;
  } else {
    $t1 = (C2.v ?? G2());
    $t2 = (((typeof n === 'number' && (n | 0) === n) || (typeof n === 'number' && (!Number.isInteger((n - 1)) || (Number.isSafeInteger((n - 1)) && Number.isInteger(n))))) ? (n - 1) : $sub(n, 1));
    $t3 = $t1;
    if (typeof $t3 !== 'function') $notProc($t3);
    $t4 = $t3[$RAW];
    $stack.room = $d;
    $t5 = $t4 === undefined ? ($t3[$PRIM] === true ? $t3($t2) : $foreign($t3, [$t2])) : $t4($t2);
    while ($t5 instanceof $TailCall) { $stack.room = $d; $t5 = $step($t5); }
    if ($t5 === $UNWIND) { R.reify($proc$r, 3, new $S0(n)); return $UNWIND; }
    /* … (fib (- n 2)): the same shape, saving new $S1($t5) at site 4 … */
    $t11 = /* … inline (+ $t5 $t10), as for (- n 1) above … */;
    return $t11;
  }
} }["fib"];
```

Every element of the protocol is visible: the arity test, the stack-room take and the move-to-heap
test on entry (§7), the global read through a cell (§16), the callee tested for being a function, the
raw entry read, the stack room stored before the call, the trampoline loop for a returned `TailCall`,
and the suspension: on the sentinel the frame saves only `n`, the one local live after site 3 (§6).
The self-recursive call goes through the global's cell like any other; a known callee called directly
was measured at 1.00x and not built (R68, R153).

**The twin of `fib`** (same build, with elisions):

```javascript
const $proc$r = { "fib": function ($pc, $f, $r) {
  let $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7, $t8, $t9, $t10, $t11, n;
  ({ $t0, $t1, $t2, $t3, $t4, $t5, $t6, $t7, $t8, $t9, $t10, $t11, n } = $f);
  const $d = $stack.room - 21;
  for (;;) switch ($pc) {
      /* … case 0: the test (< n 2), going to case 1 (return n) or case 2 … */
      case 2:
        /* … the first call, as in the fast form … */
        if ($t5 === $UNWIND) { R.reify($proc$r, 3, new $S0(n)); return $UNWIND; }
        $r = $t5;
        $pc = 3; continue;
      case 3:
        $t5 = $r;
        /* … the second call … */
        $r = $t10;
        $pc = 4; continue;
      case 4:
        $t10 = $r;
        /* … $t11 = (+ $t5 $t10) … */
        return $t11;
      default: throw new Error('$proc$r: bad resume point ' + $pc);
  }
} }["fib"];
```

The twin destructures every local from the frame; one the frame did not save becomes `undefined`,
"which is safe precisely because it is dead there"
([compiler_design.md:313-314](../compiler_design.md#L313)). It never moves its own frames to the heap
(no `$flush` test) and always returns a tail call to the trampoline rather than making it directly
([emit.scm:569-570](../../src/compiler/emit.scm#L569), [emit.scm:513-516](../../src/compiler/emit.scm#L513)).

## 6. The capture protocol

Owned by [`unwind.js`](../../src/core/interpreter/unwind.js), on the interpreter's side; its header
([unwind.js:1-56](../../src/core/interpreter/unwind.js#L1)) gives the four steps:

1. `call/cc` (interpreted, `CallCCNode`, [ast_nodes.js:516](../../src/core/interpreter/ast_nodes.js#L516))
   finds that compiled code called the run it is in — the nearest `SentinelFrame` beneath it is marked
   `compiledBoundary` — records what it needs (`beginCapture`), and abandons the run by throwing
   `CaptureUnwind`.
2. The run returns `UNWIND`, a JavaScript `Symbol` "so that no Scheme value can be mistaken for it"
   ([unwind.js:62-66](../../src/core/interpreter/unwind.js#L62)), to its caller — compiled code.
3. Compiled code tests for `UNWIND` after every non-tail call; on it, it calls
   `R.reify(twin, pc, frame)` and returns `UNWIND` itself.
4. The outermost compiled procedure returns `UNWIND` to the interpreter, whose
   `completeCapture` ([unwind.js:486](../../src/core/interpreter/unwind.js#L486)) stacks the saved
   frames, as `CompiledFrame`s, where the boundary sat, makes the continuation from that stack and
   applies the receiver to it.

**A capture made by compiled code.** `(call/cc f)` in a compiled procedure is lowered to a `capture`
IR node, since the primitive cannot be called: "A continuation is the interpreter's frame stack,
which the compiled frames between the call and the interpreter do not appear in"
([ir.scm:936-944](../../src/compiler/ir.scm#L936)). It emits `R.capture(receiver)`
([runtime.js:452](../../src/compiler/runtime.js#L452)), which records the receiver and returns
`UNWIND`, and an unconditional suspension; "the captured value arrives at the resume point rather than
from the call" (R49). Program `callcc.scm`:

```scheme
(import (scheme base) (scheme write))
(define k #f)
(define (inner x) (+ x (call/cc (lambda (c) (set! k c) 1))))
(define (middle x) (* 2 (inner x)))
(define (outer x) (+ 100 (middle x)))
(display (outer 5)) (newline)
```

(the file built had a further top-level form re-entering `k`). From `node repl.js --build callcc.scm
-o callcc.mjs`:

```javascript
function $S0(x) { this.x = x; }
function $mk$fn0() {
  const $fn0 = { "anonymous": function (c) {
    if (arguments.length !== 1) R.wrongArity("anonymous", 1, false, arguments.length);
    E.set("k", c);
    return 1;
  } }["anonymous"];
  /* … $fn0$js = R.markProcedure($fn0, …), its twin, $fn0$js.$resume = $fn0$r; return $fn0$js; … */
}
const $proc = { "inner": function (x) {
  let $t1;
  if (arguments.length !== 1) R.wrongArity("inner", 1, false, arguments.length);
  $t1 = $mk$fn0();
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
continuation; `middle` and `outer`'s fast forms each test `UNWIND` after their call and save
themselves.

**Multi-shot.** A saved frame is never changed after it is saved. The twin reads the frame into its
own locals and never assigns it, so "a continuation invoked again finds it as it was saved"
([frames.js:961-964](../../src/core/interpreter/frames.js#L961);
[compiler_design.md:328-331](../compiler_design.md#L328)); earlier, each resume copied the frame to
add the returned value, and the value is now the twin's third argument. Assigned variables are shared
through boxes (§12), so their later assignments are seen. A resumed frame pushes the interpreter's
current stack as its JavaScript context, as `continueApplication` does when the interpreter calls
compiled code; "without it, a continuation invoked from a resumed frame started from whatever stack
was recorded last, and rewound into winds it was already in, which the differential fuzzer found"
([compiler_design.md:255-259](../compiler_design.md#L255); [frames.js:952-956](../../src/core/interpreter/frames.js#L952)).

**What a frame saves: liveness.** Saving every local at every suspension point is quadratic — "frame
literals were 57% of all generated code in the benchmark corpus"
([liveness.scm:5-9](../../src/compiler/liveness.scm#L5)); task 14 took the corpus from 12.75 to 5.93 MB
of generated code. The analysis is ordinary backward dataflow, but three properties make it sound and
they live in three modules ([compiler_design.md:281-298](../compiler_design.md#L281)):

- it runs over the *twin's statements*, not the IR, because what must survive includes temporaries
  the IR has no name for — "in `(list (one) (capturer))` the result of `(one)` … is live across"
  the capture ([liveness.scm:11-16](../../src/compiler/liveness.scm#L11));
- a `spill` statement reads what is live at its *resume block*, since "the frame is the only path"
  from a capture to the code after it ([liveness.scm:233-240](../../src/compiler/liveness.scm#L233));
- no nested function closes over a frame's locals by reference, because lambda lifting passes free
  variables to factories, which makes creating a closure a visible read (§13).

Where a write is conditional (a `guarded` statement) it counts as a read, erring towards saving
([liveness.scm:18-20](../../src/compiler/liveness.scm#L18), [216-219](../../src/compiler/liveness.scm#L216)).
Sets of locals are exact integers with a bit per local (SRFI 151): as lists, the unions were "a sixth
of what compiling cost the canonical programs under the tier"
([compiler_design.md:299-303](../compiler_design.md#L299)); importing SRFI 151 costs the compiler's
start 6.5–11 ms and was kept (*Decided*). A temporary written and read inside one expression is text,
not a local (`scratch!`, [emit.scm:1229-1235](../../src/compiler/emit.scm#L1229)), so liveness never
sees it as live at earlier calls (task 111).

**Frames are made by constructors.** Each unit declares one constructor per shape of saved frame —
`function $S0(n) { this.n = n; }` ([emit.scm:632-660](../../src/compiler/emit.scm#L632)) — and the
runtime's records are classes (`SavedFrame`, `FrameLink`,
[unwind.js:95-133](../../src/core/interpreter/unwind.js#L95)). With object literals, V8's
allocation-site pretenuring, once the system had loaded, allocated saved frames in the old generation:
`ctak`, `fibc` and `puzzle` in-process took 1.3–1.5x their built-ahead time (R164, task 135). The
constructors are functions rather than classes because V8 makes a function's prototype lazily: as
classes, the libraries' two thousand added 7 ms to CLI start, as functions 2 ms
([emit.scm:642-649](../../src/compiler/emit.scm#L642)).

**Alternating tiers beneath one capture.** An interpreted procedure called from compiled code runs in
a nested run of the interpreter. Such a run, if its compiled caller could itself pass an unwind on
(`flushable`), "passes an unwind on": it adds its own frames above its sentinel and returns `UNWIND`
(`Interpreter.unwindsOut`, [interpreter.js:218-227](../../src/core/interpreter/interpreter.js#L218);
`completeCapture`, [unwind.js:490-493](../../src/core/interpreter/unwind.js#L490)). The first run that
cannot pass it on stacks everything in order: compiled frames, the frames of the run they called, the
compiled frames that run called, and so on (task 30). This was once refused past one boundary, and
the refusal was reachable with no user code compiled — an interpreted procedure passed to the compiled
`for-each`, calling the compiled `map` with a capturing interpreted procedure
([compiler_design.md:335-344](../compiler_design.md#L335)).

**JavaScript callers that are not compiled code** — a primitive calling a procedure back,
`js-invoke`, a class constructor, a promise executor — cannot save themselves. A run such a caller
started finishes the unwind, and "the continuation leaves out the JavaScript caller and anything
beneath it that the interpreter did not run, exactly as it does with no compiled code anywhere. It
works as an escape" ([compiler_design.md:346-354](../compiler_design.md#L346);
[unwind.js:45-55](../../src/core/interpreter/unwind.js#L45)). Before this, the sentinel reached such
callers as a return value and produced wrong answers (11 for `(+ 1 (+ 100 ...))` beneath
`with-input-from-file`).

**One shape refused**: a capture beneath an inline expansion whose primitive has been redefined to
something that captures, since an expansion is not a call site the twin can resume at.
`R.callBinding` marks the state (`suspendForPrimitive`), and `call/cc` raises
`CAPTURE_UNDER_PRIMITIVE` ([runtime.js:136-170](../../src/compiler/runtime.js#L136);
[unwind.js:303-306](../../src/core/interpreter/unwind.js#L303);
[ast_nodes.js:538-542](../../src/core/interpreter/ast_nodes.js#L538)).

**A driver of the runtime's own** (task 77). When a capture is made by compiled code, with nothing
but compiled frames between it and the outermost run and no debugger on, `finishUnwind` hands it not
to `completeCapture` but to `drive` ([unwind.js:624-791](../../src/core/interpreter/unwind.js#L624)):
the saved frames are kept on a linked list, innermost first, which a continuation *shares* rather than
copies; each frame is resumed by calling its twin; and a continuation of this driver invoked from
compiled code running in it is taken by a jump — a plain object, `NativeJump`, thrown to the driver.
The continuation is also the interpreter's: the run's frame stack beneath the driver, copied once at
the driver's first capture, with the compiled frames on top, is built only if something else invokes
it (`nativeFrameStack`, [unwind.js:953](../../src/core/interpreter/unwind.js#L953)), and those take
the interpreter's way, which runs `dynamic-wind` thunks. A run clears the current driver as it starts
(`enterRun`), so no jump crosses a run. Measured: compiled `ctak` 1.65x and `fibc` 2.5x faster;
`puzzle` 7% slower ([compiler_design.md:261-274](../compiler_design.md#L261)). The first prototype
promised more (2.4x on `ctak`) and also finished moves to the heap in the driver; that made `earley`
23% slower, all of it garbage collection, so moves stay with the interpreter (R140).

**Re-entry policy.** A procedure that captures is compiled by default; whether that pays is decided
as the program runs ([driver.scm:121-130](../../src/compiler/driver.scm#L121)). The runtime counts,
per procedure's twin, frames saved and frames resumed (`reify`, `noteResume`,
[unwind.js:146-217](../../src/core/interpreter/unwind.js#L146)), and asks the compiler's Scheme
`note-resume` ([tier.scm:498](../../src/compiler/tier.scm#L498)) only at resumes where the answer
could change: a procedure is switched back to its interpreted closure, for good, once resumes reach
both 1,024 and four times the saves ([tier.scm:452-485](../../src/compiler/tier.scm#L452)). Asked at
every resume instead, `ctak` was 9% slower ([compiler_design.md:995-996](../compiler_design.md#L995)).
The thresholds come from the programs: `btsearch` resumes each saved frame 200 times, while every
program for which compiling captures pays resumes each once ([tier.scm:440-445](../../src/compiler/tier.scm#L440)). The opt-in alternative
— declining every procedure a capture could unwind through, closed over the call graph — is kept as
`safety.scm` because it measures the trade-off: it wins `btsearch` 4.5x, `fibc` 1.8x, `ctak` 1.1–1.2x
and loses `quicksort` 21x, `puzzle` 4x, `maze` 3.8x, `contfib` 2.9x, `threads` 1.35x
([safety.scm:1-12](../../src/compiler/safety.scm#L1); R90). That rule was originally a *correctness*
rule: before frames could save themselves, a capture beneath a compiled frame dropped what it had left
to do and `btsearch` returned a wrong pair rather than an error (R15). Escapes dominate real code:
"98% of the procedures declined for a control form ended at `call/cc`"
([compiler_design.md:978-980](../compiler_design.md#L978)).

## 7. Deep recursion: moving compiled frames to the heap

Convention B's cost, unmeasured when it was chosen: compiled code recursed about 5,900 levels for a
trivial procedure under Node's default stack, against 100,000 for the interpreter, and the standard
library the browser installs is compiled, so `map`, `make-list`, `list-copy` and `equal?` overflowed
on 10,000 elements (R74). The fix reuses the capture protocol
([compiler_design.md:554-609](../compiler_design.md#L554); `depth-entry`,
[emit.scm:543-590](../../src/compiler/emit.scm#L543)):

- Each procedure that calls anything takes its frame's estimated size from `R.stack.room` on entry —
  `const $d = $stack.room - 21;` above — and stores what is left before each call. The size is the
  procedure's locals and parameters plus eight slots for the fixed part of a V8 interpreter frame,
  which overstates an optimized frame, "which errs the safe way"
  ([emit.scm:526-539](../../src/compiler/emit.scm#L526)). A rest parameter's arguments count too.
- A fast form entered with no room does not run: it records itself and its arguments as a pending
  call (`R.flush`, [runtime.js:508](../../src/compiler/runtime.js#L508)) and returns `UNWIND`. Every
  compiled frame beneath saves itself as for a capture; the interpreter pushes them onto its heap stack
  as one `MovedFrames` frame and makes the pending call with the JavaScript stack empty. Each moved
  frame later finishes in its twin.
- **Room, not depth.** Adding a frame before each call and removing it after cost 5–12% on call-heavy
  programs; storing the room left and comparing with zero cost 1–4%, and comparing with zero rather
  than a limit in a second field took `tak` from 7% to under 4% (R75). Storing also needs no `finally`.
- **The limit is half the stack**, 65,536 eight-byte slots of V8's ~984 KB default
  ([unwind.js:257-296](../../src/core/interpreter/unwind.js#L257)): at a quarter, `earley`, which
  never overflowed, moved its outer loop to the heap and ran a fifth slower.
- **Moved frames as one frame.** Pushed one each, the interpreter's frame stack grew as deep as the
  recursion, and every call from compiled code into an interpreted procedure copies that stack into a
  nested run: compiled `map` with an interpreted procedure took 1 s on 20,000 elements and ran out of
  memory on 100,000. As one linked `MovedFrames`
  ([frames.js:989-1053](../../src/core/interpreter/frames.js#L989)), 110 ms on 100,000 and 0.8 s on a
  million, where the interpreter takes 4.5 s ([compiler_design.md:570-576](../compiler_design.md#L570)).
- **Segments.** The interpreter resets the room whenever it calls compiled code
  (`openCompiledSegment`, [unwind.js:337](../../src/core/interpreter/unwind.js#L337)); anything else
  that calls Scheme from JavaScript turns moving off (`suspendFlush`), since it would take the sentinel
  for a value. A nested run that passes unwinds on continues its caller's segment less a fixed
  `NESTED_RUN_ROOM` of 256 slots, measured at about 214 slots a level
  ([unwind.js:318-327](../../src/core/interpreter/unwind.js#L318)), so recursion alternating between
  tiers goes as deep as either alone: 100,000 levels in 169 ms against the interpreter's 135 ms, where
  it used to overflow at about 575.

## 8. Tail calls

A compiled tail call returns the interpreter's own `TailCall`
([values.js:565](../../src/core/interpreter/values.js#L565)), "which is why an interpreted procedure
and a compiled one are interchangeable at a call site in either direction"
([runtime.js:515-524](../../src/compiler/runtime.js#L515)); R17 records this as unanticipated:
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
which also reports a non-procedure ([runtime.js:385](../../src/compiler/runtime.js#L385)). From
`emit-transfer!` ([emit.scm:2160-2203](../../src/compiler/emit.scm#L2160)) and the rendering of a
`tail` statement ([emit.scm:509-522](../../src/compiler/emit.scm#L509)):

```javascript
if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] === true) { $stack.room = $d; return $t3($t1, xs); } return $tailCall($t2, [$t1, xs]);
```

(from `scale-all` in §13). The room is tested before the callee is read, because the other order made
`earley` slower than before direct calls existed; the twin always takes the fallback, which "halves
what direct calls add to the generated code" (4.5–6% for about 1,200 tail call sites in the libraries
and the compiler; [compiler_design.md:547-549](../compiler_design.md#L547)). A capture beneath a direct
tail call needs nothing from the caller, whose continuation is its callee's
([emit.scm:2188-2190](../../src/compiler/emit.scm#L2188)). Direct tail calls do appear in a JavaScript
stack trace; the room bounds how many.

## 9. Operands in the interpreter's order

R7RS leaves operand order unspecified, but the interpreter, which is the reference semantics, evaluates
the operator first and then the operands left to right. Compiled, a global read or a boxed local's
read is an *expression* written into the call and so evaluated after every operand to its right;
`(list g (f))` with `f` assigning `g` gave `(5 10)` compiled and `(0 10)` interpreted. `emit-operands!`
([emit.scm:1387-1424](../../src/compiler/emit.scm#L1387)) moves such an operand into a temporary
whenever a later operand could have an effect — anything but a literal, a variable read or a lambda
(`effectful?`, [emit.scm:1426](../../src/compiler/emit.scm#L1426)). The differential fuzzer found the
bug in its first long run: six programs in 5,000, one cause
([compiler_design.md:360-371](../compiler_design.md#L360)).

## 10. `this` in compiled code

A JavaScript method call's receiver is `this` in Scheme. The interpreter binds it per application in
the `THIS` register; compiled code reads a cell, `methodReceiver`
([values.js:723](../../src/core/interpreter/values.js#L723)), which each interpreter run and each
JavaScript entry with a receiver sets and restores (task 103). Lowering gives a lambda that reads
`this` — itself or in a lambda inside it — a local bound on entry to `R.thisAt(outer)`: the running
receiver, or the one the enclosing lambda took ([ir.scm:1039-1103](../../src/compiler/ir.scm#L1039);
[runtime.js:741-771](../../src/compiler/runtime.js#L741)). Frames save it and closures capture it like
any local. Procedures that never read `this` pay nothing.

## 11. Raising from compiled code

`raise`, `raise-continuable` and `error` do not raise: they return a *pending raise*, a `TailCall`
whose function is a `RaiseNode` and whose arguments carry the exception
(`pendingRaise`, [ast_nodes.js:958](../../src/core/interpreter/ast_nodes.js#L958)). The interpreter
performs it by running the node, which finds the handler on its frame stack and runs `dynamic-wind`
after-thunks on the way. Compiled code continues any pending call by calling its function's raw entry,
and `RaiseNode`'s raw entry, `raiseFromCompiledCode`
([ast_nodes.js:990](../../src/core/interpreter/ast_nodes.js#L990)), *throws* to the nearest run, which
recognizes it (`takeCompiledRaise`) and performs it from where it called compiled code (task 28). This
is exactly the interpreter's raise because "**compiled frames never hold a handler or a wind**": a
procedure naming `with-exception-handler`, `guard`, `parameterize` or `dynamic-wind` is not compiled
in the tier ([compiler_design.md:389-413](../compiler_design.md#L389)). A *continuable* raise reaching
compiled code is refused with an explanation, since the handler's value would be delivered to a frame
the throw has left. (Ahead of time the handlers are a runtime list instead; §21.)

**Calling a non-procedure** is reported as the interpreter reports it. Each call whose value is wanted
tests `typeof callee !== 'function'` as a statement of its own: written into the call expression it
cost `divrec` 9%; as a statement 2–4.5%; catching the failure in a `try` cost nothing on compiled
callees but 15% on calls into interpreted procedures, which is how the compiled library calls a page's
callbacks ([emit.scm:1939-1953](../../src/compiler/emit.scm#L1939)).

## 12. Boxing, and why copying was wrong

A spilled frame copies each local's value, but Scheme shares the *binding*: an assignment after a
capture must be seen when the continuation is invoked again, and by every closure over the variable.
Copying is right for temporaries, which are always written before they are read, and wrong for
anything the program names. So an assigned local is held in a one-element array and the frame copies
the reference ([lift.scm:259-272](../../src/compiler/lift.scm#L259)). This was a soundness bug in the
tier from the time the capture protocol landed until task 8 (R49). Measured cost 2–7%; the alternative,
declining every procedure with an assigned local, cost 16.05x on the declining-cost vector against
4.40x for boxing ([compiler_design.md:425-434](../compiler_design.md#L425)). Every reason a local is
boxed is decided in one place, `plan-lifting` ([lift.scm:250](../../src/compiler/lift.scm#L250)):
assigned locals; `letrec` names a *sibling* refers to (`sibling-references`,
[lift.scm:280](../../src/compiler/lift.scm#L280)); and internal definitions a nested procedure refers
to (`defined-and-captured`, [lift.scm:301](../../src/compiler/lift.scm#L301)).

## 13. Lambda lifting

Because every procedure is emitted twice, and each form used to contain both forms of every nested
procedure, a lambda at depth *d* appeared about 4^d times — measured at 4.2x per level;
`earley.scm:make-parser` reached 3.6 MB of generated source
([lift.scm:3-10](../../src/compiler/lift.scm#L3)). The first diagnosis, closures, was wrong: most of
the nesting was `let`, which the expander produces as an immediately applied lambda, so `let*` made
one level per clause and the deepest procedure in the corpus had 29 levels (R47). Lowering now reduces
`((lambda (a b) body) x y)` to bindings, the body taking the call's tail position
([ir.scm:1105-1140](../../src/compiler/ir.scm#L1105)), which took that procedure to seven levels
([driver.scm:236-245](../../src/compiler/driver.scm#L236)).

The remaining nested procedures are emitted **once, at the top of the unit, as a factory over their
free variables** (task 10), called as `$t1 = $mk$fn0(factor)`; variable references inside do not change,
"which is what makes it cheap: the inner function closes over the factory's parameters, and those have
the names the body already used" ([lift.scm:12-28](../../src/compiler/lift.scm#L12)). Free variables
pass by value because an unassigned one cannot be observed to differ from a copy and an assigned one is
already a box. `letrec` self-reference needs nothing — the factory binds the name before returning —
while mutual reference boxes only the names a sibling mentions: in `map`, `loop` reads `any-null?`,
`all-cars` and `all-cdrs`, so those three are boxed and `loop` is not
([lift.scm:37-50](../../src/compiler/lift.scm#L37)). Lifting is what makes liveness sound (§6): a
nested procedure cannot read a frame's locals invisibly.

Program `mapl.scm`, `(define (scale-all xs factor) (map (lambda (x) (* x factor)) xs))`, built with
`node repl.js --build mapl.scm -o mapl.mjs`:

```javascript
function $mk$fn0(factor) {
  const $fn0 = { "anonymous": function (x) {
    let $t0;
    if (arguments.length !== 1) R.wrongArity("anonymous", 1, false, arguments.length);
    $t0 = ((typeof x === 'number' && typeof factor === 'number' && (!Number.isInteger((x * factor)) || (Number.isSafeInteger((x * factor)) && (x * factor) !== 0 && Number.isInteger(x) && Number.isInteger(factor)))) ? (x * factor) : $mul(x, factor));
    return $t0;
  } }["anonymous"];
  const $fn0$js = R.markProcedure($fn0, "anonymous", E);
  const $fn0$r = { "anonymous": function ($pc, $f, $r) { /* … */ } }["anonymous"];
  $fn0$js.$resume = $fn0$r;
  return $fn0$js;
}
const $proc = { "scale-all": function (xs, factor) {
  let $t1, $t2, $t3;
  if (arguments.length !== 2) R.wrongArity("scale-all", 2, false, arguments.length);
  const $d = $stack.room - 13;
  $t1 = $mk$fn0(factor);
  $t2 = (C0.v ?? G0());
  if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] === true) { $stack.room = $d; return $t3($t1, xs); } return $tailCall($t2, [$t1, xs]);
} }["scale-all"];
```

`scale-all` makes only tail calls, so it reserves room (`$d`) but has no move-to-heap test on entry.
Every closure is two functions plus its twin (§4, §5); the cost of this, 15 ns per closure where plain
JavaScript's costs a few, is assessment item B
([compiler_assessment_2026-10-18.md:70-76](../compiler_assessment_2026-10-18.md#L70)) and task 142.

## 14. Loops

A trampolined tail call costs an allocation and a return per iteration — about 95 ns an iteration of
an empty compiled loop, and most of a compiled `assq` on a two-entry list
([ir.scm:392-398](../../src/compiler/ir.scm#L392)). Lowering decides two loop shapes and hands them to
the emitter as flags (task 18; [compiler_design.md:454-490](../compiler_design.md#L454)):

- **A self tail call** reassigns the parameters and jumps: `continue` in the fast form, `$pc = 0` in
  the twin. For a `letrec`- or internal-definition-bound procedure this requires the name never be
  assigned and be defined once, which is known only at the end of lowering, so calls are tagged as seen
  and untagged later (`confirm-local-loops!`, [ir.scm:648](../../src/compiler/ir.scm#L648)). For a
  top-level procedure calling its own global the jump is guarded at run time on the binding: the callee
  is the procedure itself (as a build binds it) or a closure whose raw entry is this code (as the tier
  and prebuilt tables bind it) (`self-loop-test`, [emit.scm:2229-2265](../../src/compiler/emit.scm#L2229)).
  Guarded on identity alone, the jump was taken only in builds, and `takl` under the tier took twice
  its built time (R161, task 133).
- **A `letrec` loop entered once in tail position** — a named `let`, a `do`, the loop in `assq` — is
  emitted inside the procedure that enters it when its name is used only by that entry and its own
  looping calls (`inline-loop?`, [ir.scm:517-553](../../src/compiler/ir.scm#L517)); its parameters
  become the enclosing procedure's locals and entering it allocates nothing. The project's term for
  this in task 18 is contification. The expander produces a named `let` as `((letrec ((loop L)) loop)
  a b)`; lowering rewrites it to `(letrec ((loop L)) (loop a b))` so that the group's body is the
  entering call (`lower-named-let-call`, [ir.scm:1213-1243](../../src/compiler/ir.scm#L1213)).
- **Jumps to enclosing loops** (task 110): a tail call from an inline loop's body to a loop around it
  is a jump to that loop's label, provided every loop between is inline; tagged tentatively and settled
  group by group (`settle-enclosing-jumps!`, [ir.scm:491-515](../../src/compiler/ir.scm#L491)). Found
  building the evaluator in Scheme, which ran 2.5x slower without it.

Reassigning parameters in place is sound only because every nested procedure is lifted and receives
its free variables by value or box, so a closure made in one iteration holds that iteration's values;
each iteration re-runs the boxing a fresh call would.

Program `loop.scm`, `(define (count-down n) (let loop ((i n) (acc 0)) (if (= i 0) acc (loop (- i 1)
(+ acc i)))))`, built with `node repl.js --build loop.scm -o loop.mjs`:

```javascript
const $proc = { "count-down": function (n) {
  let i, acc, $t0, $t1, $t2;
  if (arguments.length !== 1) R.wrongArity("count-down", 1, false, arguments.length);
  i = n;
  acc = 0;
  $loop1: for (;;) {
  $t0 = ((typeof i === 'number' && "number" === 'number') ? i === 0 : $numEq(i, 0));
  if ($t0 !== false) {
    return acc;
  } else {
    $t1 = (((typeof i === 'number' && (i | 0) === i) || (typeof i === 'number' && (!Number.isInteger((i - 1)) || (Number.isSafeInteger((i - 1)) && Number.isInteger(i))))) ? (i - 1) : $sub(i, 1));
    $t2 = (((typeof acc === 'number' && (acc | 0) === acc && typeof i === 'number' && (i | 0) === i) || (typeof acc === 'number' && typeof i === 'number' && (!Number.isInteger((acc + i)) || (Number.isSafeInteger((acc + i)) && Number.isInteger(acc) && Number.isInteger(i))))) ? (acc + i) : $add(acc, i));
    i = $t1;
    acc = $t2;
    continue $loop1;
  }
  }
} }["count-down"];
```

The procedure calls nothing, so it has no stack-room code. Because this is a program built ahead of
time whose `=`, `-` and `+` are imports of a closed unit, the primitive guards are absent (§17).

**Loops on raw doubles.** An inexact real whose value is an integer is a `Flonum` box (§15), so a loop
over inexact reals allocated whenever a variable landed on an integer, and V8, seeing a variable
sometimes a double and sometimes a box, stopped holding it in a register: "a loop over integral doubles
ran ten times slower boxed than raw" ([emit.scm:2446-2462](../../src/compiler/emit.scm#L2446)). So the
fast form runs a second copy of such a loop first, on raw doubles (`emit-double-loop!`,
[emit.scm:2802](../../src/compiler/emit.scm#L2802)), for a loop whose body calls nothing but inlined
primitives and itself (so no capture can occur in it, and no frame can save a raw double), which holds
an inexact constant, and whose variables provably stay inexact (a fixed point over its looping calls).
It is entered when its variables arrive inexact and its operators are intact; it exits by `break`,
boxing what it returns after the loop; an operator rebound mid-loop boxes the variables and continues in
the ordinary loop that follows. A box made in a branch that never ran made `sumfp`'s loop seven times
slower, because V8 then stopped holding the variables raw (R120). Program `flo2.scm`, `(define (fsum
n) (let loop ((x 0.) (acc 0.)) (if (>= x n) acc (loop (+ x 1.) (+ acc (* x 0.5))))))`, built with
`node repl.js --build flo2.scm -o flo2.mjs`:

```javascript
x = K[3];
acc = K[4];
if (((typeof x === 'number' && !Number.isInteger(x)) || x instanceof R.Flonum) && ((typeof acc === 'number' && !Number.isInteger(acc)) || acc instanceof R.Flonum) !== false) {
  x = typeof x === 'number' ? x : x.value;
  acc = typeof acc === 'number' ? acc : acc.value;
  $doubles1: for (;;) {
  $t0 = R.inexactReal(x);
  $t1 = ((typeof $t0 === 'number' && typeof n === 'number') ? $t0 >= n : $ge($t0, n));
  if ($t1 !== false) {
    break $doubles1;
  } else {
    $t2 = (x + (1));
    $t3 = (acc + (x * (0.5)));
    x = $t2;
    acc = $t3;
    continue $doubles1;
  }
  }
  return R.inexactReal(acc);
}
$loop2: for (;;) {
/* … the ordinary loop, on Scheme values … */
```

Note `$t0 = R.inexactReal(x)`: the comparison with `n`, a parameter not known to be real, is made on
the value boxed again (`emit-double-inline`, [emit.scm:2584-2600](../../src/compiler/emit.scm#L2584),
and `emit-value-of!`'s `local` case, [emit.scm:1356-1358](../../src/compiler/emit.scm#L1356)). The
inexact constants `1.` and `0.5` are written as raw doubles. The analysis and emitter for this cost
"about 600 KB of [the compiler's] prebuilt image" ([compiler_design.md:505-506](../compiler_design.md#L505)).

## 15. Inlined primitives that still honour redefinition

**The expansions.** `inline.scm` holds a table, each entry `(name arity test value [applies?])`: `test`
the run-time condition under which the fast path is the primitive's answer, `value` the fast path
([inline.scm:22-36](../../src/compiler/inline.scm#L22), [363-419](../../src/compiler/inline.scm#L363)).
Every other operand shape — a rational, a `BigInt`, a complex, a wrong type — takes the real primitive,
"so the numeric tower's semantics are preserved rather than approximated"
([inline.scm:9-13](../../src/compiler/inline.scm#L9)). The motivating profile: 25% of the first tier's
time in primitive calls, 17% in its own code (R18). Entries cover `+ - *` and the five comparisons;
`car`, `cdr`, `cons`, `pair?`, `null?`, `not`, `eq?`; `vector-ref`/`vector-set!` through runtime
helpers ([runtime.js:189-210](../../src/compiler/runtime.js#L189)), since inline checks were slower than
the primitive (R72, task 25); `vector-length`; `quotient`, `remainder`, `modulo` on two integer numbers
and a nonzero divisor, because V8 in Node inlined the division primitives and V8 in Chrome did not
(task 105; [inline.scm:397-411](../../src/compiler/inline.scm#L397)); `eqv?` only against an operand
whose identity is its value — a symbol, boolean, `'()` or character — decided at compile time by
`applies?` ([inline.scm:250-262](../../src/compiler/inline.scm#L250), [412-417](../../src/compiler/inline.scm#L412)),
which is the shape `case` expands to: symbol dispatch went from 15–207 ns to 1.3–10 ns a call (task 23);
character comparisons of two and three operands and the type predicates
([inline.scm:264-342](../../src/compiler/inline.scm#L264)), which made the compiled reader 0.69 of its
time (task 54).

**Arithmetic.** `numeric-arithmetic` ([inline.scm:95-139](../../src/compiler/inline.scm#L95)) emits the
JavaScript operator when both operands are numbers and the result needs no deciding — non-integral
(inexact), or a safe integer from two integers (exact) — and the runtime's `add`/`sub`/`mul`
([runtime.js:277-314](../../src/compiler/runtime.js#L277)) otherwise, small enough for V8 to inline,
which decides exactness and boxes an integral inexact. A sum or difference first tests two 32-bit
integers, `typeof x === 'number' && (x | 0) === x`, as an alternative inside the same condition: "once
it holds V8 keeps the operands and the result as 32-bit integers, checking only for overflow" — `sum`'s
loop ran at plain JavaScript's speed, from 1.8x (R162, task 124). A separate conditional before the
general one was as fast but lengthened procedures past V8's inlining budget (`triangl` 3–5% slower).
Against an inexact constant the result is inexact whatever the other operand, so a box is unwrapped
inline (`against-inexact-constant`, [inline.scm:60-85](../../src/compiler/inline.scm#L60)) — `fibfp`'s
`(- n 1.)`; doing that for every generic operation was tried for `fft` and was slower (R121).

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
([emit.scm:1601-1612](../../src/compiler/emit.scm#L1601)). Soundness rests on two properties: every
write is seen (`letrec` frames and installing compiled code use `rebind`, which does not report,
because they bind only renamed locals or replace a closure with its own compiled form); and the flag is
per *name*, not per environment — a library defining its own `car` turns the shortcut off for `car`
everywhere, "slower there, never wrong" ([compiler_design.md:657-680](../compiler_design.md#L657)). An
expansion is emitted only when the name is bound to its primitive at compile time (R62). On the slow
path, `R.callBinding` calls whatever the name holds now, settles its tail calls, and refuses a capture
beneath it (§6). Program text, the tier's output for
`(define (first-pos xs) (if (pair? xs) (if (< (car xs) 0) (first-pos (cdr xs)) (car xs)) #f))`
in an open environment:

```javascript
let C0 = R.UNRESOLVED; const G0 = () => (C0 = R.globalCell(E, "pair?")).v;
const W0 = R.primitiveCell("pair?"), P0 = W0.primitive;
/* … the same for "<" (1), "car" (2), "first-pos" (3, no W: not a primitive), "cdr" (4) … */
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
        if ($d > 0 && ($t6 = $t5?.[$RAW] ?? $t5)?.[$PRIM] === true) { $stack.room = $d; return $t6($t4); } return $tailCall($t5, [$t4]);
      } else { /* … return (car xs), inline … */ }
    } else {
      return false;
    }
  }
} }["first-pos"];
```

Produced by a five-line Node script calling the public entry point: `createInterpreter()` from
`src/core/interpreter/index.js`, then `tryCompileDefinition(analyze(parse(src)[0], env), env).source`
from `src/compiler/index.js`. The global self-call is guarded by `self-loop-test` (§14) and falls back
to a tail call when the global has been redefined.

**Records** (tasks 54, 109). Record accessors are one generic function over a field name, so V8 reads a
field by hashing. A call of a global holding a record's constructor, predicate, accessor or modifier at
compile time is emitted as the operation itself, by field name, guarded at run time on the global still
holding an equivalent procedure (`record-globals`, [driver.scm:398-416](../../src/compiler/driver.scm#L398);
"Records", [emit.scm:1629-1700](../../src/compiler/emit.scm#L1629)): a read 10 → 3.7 ns; making a
two-field record 68 → 28 ns ([compiler_design.md:630-644](../compiler_design.md#L630)).

**Rest parameters** stay JavaScript's argument array in the fast form while used only by `null?`,
`pair?`, `car` and `cdr`-tails; any other use makes the list once
([emit.scm:1794-1812](../../src/compiler/emit.scm#L1794)). `case-lambda` became a fifth of its cost.

## 16. Reading a global

A global cannot be resolved at compile time: a definition may be a forward reference, and any binding
may be redefined later. Rewriting generated code to cache each value after its first read — unsound, a
ceiling — was worth `call` 1.50x (R66). So the question was turned round again: **the frame holding the
name keeps a cell current.** `Environment.cellFor(name)` creates one cell per name on first request and
`define`, `set` and `rebind` update it ([environment.js:171-213](../../src/core/interpreter/environment.js#L171),
`syncCell` [environment.js:298](../../src/core/interpreter/environment.js#L298)). Generated code declares
`let C0 = R.UNRESOLVED; const G0 = () => (C0 = R.globalCell(E, "fib")).v;` and reads `(C0.v ?? G0())`
([emit.scm:941-955](../../src/compiler/emit.scm#L941); [runtime.js:542-597](../../src/compiler/runtime.js#L542)).
A value that is `null` (the empty list) or `undefined` looks unresolved and takes the resolver every
time, "which is slower and still right". A name that is only a JavaScript global has no frame, so its
cell is a getter that looks the name up afresh. Reading the runtime values every call site uses once
per unit rather than from `R` each time was worth a few percent more
([compiler_design.md:775-778](../compiler_design.md#L775)); hence the prelude `const $TailCall =
R.TailCall, …` in each unit (`runtime-prelude`, [emit.scm:3591](../../src/compiler/emit.scm#L3591)). `R`
is a spread copy of the runtime module, because rollup bundles a namespace as a frozen null-prototype
object, which V8 keeps in dictionary mode: `earley` ran 16% slower bundled
([runtime_object.js:1-14](../../src/compiler/runtime_object.js#L1); task 101, R141).

A library's macro used outside the library refers to the library's own binding (R7RS 4.3); lowered,
such a reference is a global with a key of its own, `eqv?@scheme.control`, read through the library's
environment held in the constant pool (`library-global-key`, [ir.scm:297-318](../../src/compiler/ir.scm#L297);
[compiler_design.md:765-773](../compiler_design.md#L765)).

## 17. What a unit may assume: closed and open units

Native compilers are told their globals keep their values — Gambit's prelude declares `block` and
`standard-bindings`, Racket compiles modules, Chez top-level programs, and R7RS calls assigning an
imported binding an error ([compiler_design.md:780-787](../compiler_design.md#L780)). Before deciding a
rule, the project measured its ceiling (task 115, R153), emitting each assumption unsoundly in fifteen
programs built ahead of time: a known callee called directly 1.00x (1.03x with its arity test dropped
too); no stack room 1.02x; no suspension check 1.02x; **no primitive guard 1.16x** (1.78x on `array1`);
all five 1.31x, and 1.45x with arithmetic type tests gone as well. Letting V8 inline the procedures it
refuses as over its 460-byte bytecode limit gained `nboyer` 1.5% and cost `earley` 12% (R154). "Chez is
still 2x faster on `fib`, 3.3x on `earley`, 4.2x on `nboyer` and 9x on `deriv`" after every switch.
Conclusion: on V8 only the checks are worth dropping.

**The rule** (task 114; [compiler_design.md:795-818](../compiler_design.md#L795)): a unit is *closed*
if it is a library body, a program beginning with import declarations, an environment made by
`environment`, or a program built ahead of time; a program with no import declarations, a page script
without imports, and the REPL are *open*. In a closed unit, assigning an import is an error when the
assignment is *expanded* (`expand-set` with `closed-unit-importing`,
[expander.scm:1000-1056](../../src/core/scheme/expander.scm#L1000)), so the refusal is at the
definition, as Racket and Chez refuse it; a definition of the unit's own of an imported name makes the
name its own; a name the unit does not define stays dynamic, since it may be a JavaScript global. An
expression typed in a paused frame is treated as open.

**What is compiled for it** (tasks 126, 123). Generating a prebuilt table or an ahead-of-time build
(`generating-ahead?`, [driver.scm:287-297](../../src/compiler/driver.scm#L287)), the guard is left out
for a guarded global that is an import of a closed unit (`fixed-primitives`,
[driver.scm:299-332](../../src/compiler/driver.scm#L299)): built ahead of time, the canonical programs
ran 1.21x as fast. In the tier two things can still change such an import — the REPL debugger assigning
it in a paused frame, and the unit defining the name after code using it was compiled — so code
compiled taking an import for its primitive gives every procedure a **way back**: on entry the fast form
reads the interpreter's fallback cell, and once any such import has changed, every such procedure runs
as an interpreted closure from then on and nothing more is compiled that way (`way-back`,
[emit.scm:3307-3365](../../src/compiler/emit.scm#L3307); `Interpreter.fallbackCell`,
[interpreter.js:280-288](../../src/core/interpreter/interpreter.js#L280)). A procedure with no lambda to
make a closure from cannot fall back, so a unit containing one keeps its guards
([driver.scm:450-457](../../src/compiler/driver.scm#L450)).

**Not chosen** ([compiler_design.md:820-826](../compiler_design.md#L820)): recompiling code when a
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
([compiler_design.md:851-854](../compiler_design.md#L851); R16). Each evaluator node keeps the core form
it was made from ([assembler.js:1-20](../../src/core/interpreter/assembler.js#L1)), and the host hands
the compiler that. The plan had called for "ANF or CPS over a control-flow graph"; R16 records why
that was deferred: the two facts code generation needs that the core forms lack are **tail position**
(every application is a `TailAppNode` in the evaluator) and **local versus global reference**; "the
CFG/CPS form is deferred until an optimization actually needs it".

**The IR** is tagged lists ([ir.scm:60-81](../../src/compiler/ir.scm#L60)):

```
(const value tail) (local name tail callable) (global name tail callable)
(if test then else tail callable) (seq exprs tail callable)
(lambda params rest name body tail callable)
(let name init body tail callable)
(letrec names inits body tail callable inline)
(set name local value tail) (define name value tail)
(call fn args tail loop span)
```

plus `(capture receiver tail)` for `call/cc`. `callable` records whether a callee is nameable by the
pass; `loop` tags self tail calls (`local`, `global`) and tentative jumps to enclosing loops (`outer`);
`inline` marks a `letrec` placed in its procedure. Source spans of nodes other than calls are kept
beside the nodes in a weak table so no node changes shape (`node-spans`,
[ir.scm:685-698](../../src/compiler/ir.scm#L685)); likewise the core form of each `lambda` node, for the
way back (`lambda-cores`, [ir.scm:700-715](../../src/compiler/ir.scm#L700)).

**Lowering** is partial on purpose: anything outside the subset fails with a reason and the procedure
stays interpreted, "because a compiler that must handle everything before it handles anything cannot
be shipped incrementally or trusted early" ([compiler_design.md:859-861](../compiler_design.md#L859)).
A failure *escapes* out of the whole lambda through a continuation captured once per definition
(`fail!`, [ir.scm:377-386](../../src/compiler/ir.scm#L377); `lower-top-lambda`,
[ir.scm:1441](../../src/compiler/ir.scm#L1441); task 38), "rather than returning a sentinel every caller
checks" — the compiler uses `call/cc` in itself, which the tier compiles. Details worth noting:

- **Control globals** that decline a procedure: `call/cc`, `call-with-current-continuation`,
  `dynamic-wind`, `call-with-values`, `eval`, `with-exception-handler`, `raise`, `raise-continuable`,
  `guard`, `call-with-escape-continuation`, `exit`, `emergency-exit`, `parameterize`
  ([ir.scm:91-100](../../src/compiler/ir.scm#L91)); but a direct `(call/cc f)` is lowered to `capture`
  and records no name, and so is compiled. `values` and `apply` are not control globals; `apply` was
  until its primitive stopped returning an expression for the interpreter to evaluate
  ([ir.scm:102-119](../../src/compiler/ir.scm#L102); R46).
- **`call-with-values`** with two arguments is rewritten to `(%apply consumer (%values->list
  (producer)))`, whose parts are already compilable and whose producer call is a resumable call site;
  `%apply` and `%values->list` are read from the runtime, not the environment
  ([ir.scm:975-1027](../../src/compiler/ir.scm#L975)).
- **Constant bindings**: a local bound to a constant and never assigned is replaced by the constant,
  so an inexact integral constant is a double in arithmetic rather than a box read from a variable
  (`constant-binding`, [ir.scm:221-237](../../src/compiler/ir.scm#L221)).
- **The lowering state** is one mutable 18-slot vector threaded through the traversal
  ([ir.scm:239-280](../../src/compiler/ir.scm#L239)); sets and maps are lists, because measured over
  993 lambdas a scope lookup's `assq` scans 1.85 entries on average and a `memq` 6.8, where a compiled
  hash-table lookup costs about 100 ns (task 17, R59; [ir.scm:25-37](../../src/compiler/ir.scm#L25)).

## 19. Source maps, and compiled frames in DevTools

Convention B was chosen so that one live Scheme frame is one JavaScript frame (§3). Making those frames
read as Scheme took four further pieces (task 39 and successors):

- **Names.** An engine names a frame by its function's `name`, so each form is made as a property
  keyed by the Scheme name, `const $proc = { "count-down": function (n) {...} }["count-down"]`
  (`named-function`, [emit.scm:3076-3108](../../src/compiler/emit.scm#L3076)). Setting `name` afterwards
  reconfigures the function's own property and leaves all its properties slow to read (R110), which
  matters because compiled code reads its callee's properties on every call. Scheme locals keep their
  written names as near as JavaScript allows — `found_p` for `found?`, `x_2` for a second `x` in one
  function — while the emitter's own names begin with `$` or are a capital and digits (`local-name`,
  [emit.scm:74-133](../../src/compiler/emit.scm#L74)).
- **Script URLs.** Tier-generated code carries `//# sourceURL=scheme:///<file>/<procedure>`
  (`source-url`, [driver.scm:572-589](../../src/compiler/driver.scm#L572)).
- **Source maps.** Spans ride from the reader through the expander (a macro's expansion is given its
  use's span, `with-use-span`, [expander.scm:439](../../src/core/scheme/expander.scm#L439)), the
  lowering (`node-span`), and the emitter, which notes the span of each statement beside it
  (`statement-spans`, [emit.scm:1083-1090](../../src/compiler/emit.scm#L1083)); a node's span places
  only the first statement of its code, unless an inner node's code comes first, so a debugger does
  not seem to step backwards (`with-node-placed`, [emit.scm:1131-1152](../../src/compiler/emit.scm#L1131)).
  Each rendered line maps from its start to the start of its span ([sourcemap.scm:1-22](../../src/compiler/sourcemap.scm#L1)).
  The tier's map goes into the script as a `data:` URL, JSON not base64. Prebuilt tables and
  ahead-of-time builds get map files, the system's sources ignore-listed so DevTools skips them.
- **Scopes.** While compiling for DevTools, the map also carries ECMA-426's proposed `scopes`: the
  Scheme scopes (a function scope per lambda, a block per `let`/`letrec`, the file's), each variable by
  its written name, and for each generated range the JavaScript that reads it there — the local, its
  box, the factory parameter, the global cell — or nothing ([scopes.scm:1-32](../../src/compiler/scopes.scm#L1)).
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
([compiler_design.md:1276-1308](../compiler_design.md#L1276)); its pausing inside a synchronous nested
run is handled by moving the compiled frames beneath to the heap and taking the step again in the
asynchronous run (`beginStepAgain`, [unwind.js:415](../../src/core/interpreter/unwind.js#L415);
[interpreter.js:635-651](../../src/core/interpreter/interpreter.js#L635)). A program debugged with a
breakpoint in a procedure it does not reach runs in 0.15 s with only that procedure switched, where
switching the whole program took 1.6 s ([compiler_design.md:1320-1327](../compiler_design.md#L1320)).

## 20. Self-hosting and the bootstrap

The compiler is Scheme because "a Scheme compiler good enough to compile a Scheme compiler is the goal
and it cannot be argued from priors" ([compiler_design.md:867-869](../compiler_design.md#L867)); in
JavaScript "the lowering was fast and told us nothing about the language it compiles"
([lowering.js:14-20](../../src/compiler/lowering.js#L14)). It is the library `(scheme-js compiler)`
([compiler.sld](../../src/compiler/compiler.sld)), which imports `(scheme base)`, `(scheme char)`,
`(scheme cxr)`, SRFI 1, 151 and 152, `(scheme-js interop)` and the host library, and includes ten
files in dependency order ([compiler.sld:59-60](../../src/compiler/compiler.sld#L59)). What it cannot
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
byte-identical ([compiler_design.md:916-919](../compiler_design.md#L916)). Costs of self-hosting
recorded: lowering about 16x the JavaScript it replaced over 952 lambdas (lowering.js:22; task 11 says
~18x); code generation about 1.2 ms a procedure against 0.16 ms in JavaScript
([compiler_design.md:919-921](../compiler_design.md#L919)); starting the compiler about 130 ms
([lowering.js:29-32](../../src/compiler/lowering.js#L29)).

**A registry of its own.** The compiler loads its libraries into a private registry and interpreter
(`withPrivateLibraries`, [lowering.js:167-179](../../src/compiler/lowering.js#L167)): a program that
redefined a procedure of `(scheme base)` would otherwise change the compiler, and the build compiling
`(scheme base)` would find it already loaded. The library system's own seed (reader, expander, library
system) is likewise loaded on an interpreter of its own (interpreter_foundations.md §11).

**Prebuilt tables.** Every table maps a library name to its procedures' code and is installed into the
library's environment as it loads. Staleness is guarded twice ([prebuilt.js:24-51](../../src/compiler/prebuilt.js#L24)):
a fingerprint (FNV-1a, [prebuilt.js:83-104](../../src/compiler/prebuilt.js#L83)) of the library's `.sld`
and included files and of the runtime interface `R` exposes; and a per-procedure **arity** check rather
than a check of renamed parameter names, which come from a counter and differ between interpreters, so
a name check "would silently lose every prebuilt procedure". A table that matches restores its library
without running its source (`libraryRestorer`); one loaded from source has its table installed over the
closures the source made, each closure "run compiled in place" (§22). Because every shipped library
arrives compiled, a page needs no compiler to get compiled libraries; the compiler is a separate bundle
fetched after start-up ([compiler_design.md:932-935](../compiler_design.md#L932)).

## 21. What is compiled, what is declined, and why

[`driver.scm`](../../src/compiler/driver.scm) keeps two questions apart
([driver.scm:4-10](../../src/compiler/driver.scm#L4); [compiler_design.md:953-972](../compiler_design.md#L953)):

- **Cannot be expressed**: lowering fails with a reason (an unsupported core form; a reference to a
  control global; "made inside a procedure, so it closes over that procedure's locals" when compiling
  an environment's closures, [driver.scm:809-814](../../src/compiler/driver.scm#L809); generated source
  over 4 MB, [driver.scm:233-259](../../src/compiler/driver.scm#L233)).
- **The compiler fails**: an error while lowering, emitting or instantiating is a compiler bug and
  must not change what the program does; the procedure is declined with "the compiler failed", a
  warning goes to the error port, and the failure is kept so test suites fail on it (`unless-failing`,
  `take-compiler-failures!`, [driver.scm:463-525](../../src/compiler/driver.scm#L463); task 93).

A top-level expression, or a definition's non-procedure value, is compiled as a thunk called once from
the interpreter — only if it makes a procedure or loops, since straight-line code runs once
(`compile-expression-form`, [driver.scm:698-703](../../src/compiler/driver.scm#L698)). This matters:
`nboyer` defines stubs and assigns every real procedure from inside one top-level `(let () ...)`, so
with definitions alone compiled "it never ran compiled code at all" (R84). A form that defines at top
level through `begin` stays interpreted.

On the corpus of 2,422 top-level definitions (2026-10-08), 92.4% compile; 9 (0.4%) are declined for a
control form — 3 handing `call/cc` on as a value, 2 `eval`, 2 `dynamic-wind`, 1 `exit`, 1 `raise`
(task 58).

## 22. Tiering

**The interpreter is permanent**: the CSP-safe mode, the reference semantics for differential testing,
the maximum-fidelity debug tier, and the compiler's bootstrap
([compiler_design.md:1135-1141](../compiler_design.md#L1135)). Under a strict Content-Security-Policy
the configuration is prebuilt libraries plus the interpreter, with no `new Function` anywhere; a test
enforces it by making `Function` throw ([compiler_design.md:1143-1152](../compiler_design.md#L1143)).

**How the interpreter talks to the tier.** The interpreter never depends on the compiler, which a page
loads after it starts. It holds the tier's record and calls three Scheme procedures from it, `bound`,
`due` and `form`, through `callSchemeProcedure`, with compiled frames kept from moving
([interpreter.js:247-259](../../src/core/interpreter/interpreter.js#L247); [tier.scm:1-12](../../src/compiler/tier.scm#L1);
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
  ([frames.js:533-541](../../src/core/interpreter/frames.js#L533); [compiler_design.md:1165-1166](../compiler_design.md#L1165));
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
([values.js:260-290](../../src/core/interpreter/values.js#L260)) unmarks it as a closure, gives it the
compiled procedure's raw entry and `$resume`, and makes its JavaScript-facing call delegate to the
compiled procedure; `runInterpreted` reverses it, for the debugger or the re-entry policy. So `(eq? f
(car kept))` holds after `f` is compiled. Found along the way (R110): closures' properties had been in
V8's dictionary mode since creation because `name` was set with `Object.defineProperty`; fixed, the
interpreted `fib(27)` became 12% faster.

**Compiling for DevTools** (`tier-compile-eagerly!`, [tier.scm:292](../../src/compiler/tier.scm#L292)):
every procedure as bound, every top-level form, a library's procedures at their first call; turned on
by `scheme-devtools` in a page's URL or by Node's inspector in the CLI. Procedures that compiled code
makes, with no interpreted closure behind them, get a way back for the REPL's debugger (§17).

**Cost of the tier itself**: starting the compiler about 130 ms, so the CLI's `(display 1)` takes 0.28 s
against 0.14 s with `--no-compile`; compiling about 3 ms a procedure
([compiler_design.md:1175-1178](../compiler_design.md#L1175), [1251-1256](../compiler_design.md#L1254)).
Profiled over the tier's program sets, the evaluator is 2–16% of a first run and the tier's hooks
41–64%, half of it generating twins (task 140, R167).

## 23. Programs compiled ahead of time

`node repl.js --build PROGRAM -o OUTPUT` writes one ES module that runs with no interpreter, expander,
reader or library system (tasks 98, 99; [compiler_design.md:1030-1131](../compiler_design.md#L1030);
`(scheme-js ahead)`, [scripts/lib/ahead.scm](../../scripts/lib/ahead.scm)). Three properties make it
possible:

- **Every form that runs is compiled.** The build loads the program's libraries from source in a
  private registry, noting each top-level form's core form, expands the program without running it,
  and compiles each item — a procedure definition, a value, a form run for effect. Macros are not
  carried: an expanded program uses none.
- **Only what is reached is kept**, by following each name to the item that defines it through
  re-exports (`binding-of`, [ahead.scm:343](../../scripts/lib/ahead.scm#L343)): of `(scheme core)`'s
  140-odd procedures, a program that prints keeps about 40.
- **What cannot run is refused by name at build time**: declined code reached from what runs, a
  constant that cannot be written down, a primitive the runtime does not carry (`AHEAD_PRIMITIVES`,
  [ahead.js:68](../../src/compiler/ahead.js#L68)).

With no interpreter, two of its jobs move into the runtime. **Winds** are a list of `(before . after)`
the runtime keeps, `windList`, and `dynamic-wind` is Scheme over it, `(scheme-js winds)`, supplied in
the primitive's place; a continuation records the list at capture and invoking it runs after-thunks of
winds left and before-thunks of winds entered (`travelTo`, [unwind.js:965-1037](../../src/core/interpreter/unwind.js#L965)).
**Handlers** are likewise a list, with `with-exception-handler`, `raise` and `raise-continuable`
written in Scheme over it, `(scheme-js handlers)` (`library-primitives`,
[ahead.scm:208-223](../../scripts/lib/ahead.scm#L208); tasks 106, 108). The driver with no interpreter
beneath, `ahead` ([unwind.js:816](../../src/core/interpreter/unwind.js#L816)), finishes captures and
moves itself and hands a JavaScript error to the Scheme `raise` while a handler installed in its own
extent is in force.

Measured: all 45 programs of the canonical suite's default profile run, at 0.52–1.02 of the tier's time
per iteration, median 0.93; `earley` is 1.2x slower than under the tier, the difference garbage
collection, because moves to the heap finish in the driver (R140). A small program is one file of about
1 MB, 160 KB gzipped, against 8.4 MB (920 KB gzipped) a page loads before its Scheme runs; it starts in
about 46 ms under Node against 300 ms for `node repl.js`
([compiler_design.md:1113-1131](../compiler_design.md#L1113)).

## 24. The constraints

From the founding question (R0) and [compiler_design.md:1265-1274](../compiler_design.md#L1265):

| constraint | how it is kept |
|---|---|
| 1. JavaScript interop | Scheme procedures are JavaScript functions in both tiers (§4); one value representation, so no conversion between tiers; compiled code calls JavaScript functions as the interpreter does (`callForeign`, [values.js:689](../../src/core/interpreter/values.js#L689)). WebAssembly rejected partly for this. |
| 2. Browser and CLI | generated code is ordinary JavaScript; libraries and the compiler are compiled at build time; a page fetches the compiler after start-up. |
| 3. REPLs in both | compilation is a backend after expansion, so `eval`, `load` and macros keep working; both REPLs compile what is typed by the tier's policy. |
| 4. Debuggers in both | convention B plus source maps for DevTools (§19); per-procedure switching to interpreted closures for the REPL debugger (§19, §22). |
| 5. Multi-shot `call/cc` | across any alternation of tiers; one refused shape (§6). |
| 6. R7RS-small | the compiler adds two refusals: the capture beneath a redefined inlined primitive and a continuable raise reaching compiled code. |

The project also states as decided: strict CSP degrades gracefully but is "not a design constraint"
(*Decided*, 2026-09-26); and "as much of the interpreter and compiler as can be is Scheme" (*Decided*,
2026-09-29), with what may be JavaScript enumerated — the evaluator for now, the value representations
and primitives on them, `runtime.js`, code generation and the save-and-resume protocol, and the cores of
libraries needing JavaScript features.

## 25. How it is verified

From [compiler_design.md:1354-1388](../compiler_design.md#L1354), with the gap stated first: CI runs
only on `main` and never loads the browser tests.

- **6,124 tests** in Node and the browser via `npm test`.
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
  before it was built.

---

## Doc/code discrepancies

Found while writing this document; in each case the code was taken as authoritative above.

1. **`assigns-an-import?` does not exist.** [compiler_design.md:800-801](../compiler_design.md#L800)
   names it in `expander.scm`; the check is `closed-unit-importing` inside `expand-set`
   ([expander.scm:1000-1056](../../src/core/scheme/expander.scm#L1000)).
2. **Frames copied or shared?** [compiler_design.md:255](../compiler_design.md#L255) says "Multi-shot
   works because frames are copied rather than consumed", and the `unwind.js` header says "Frames are
   *copied* on the way in" ([unwind.js:37-41](../../src/core/interpreter/unwind.js#L37)); the code shares
   them — `CompiledFrame.step` and `drive` pass the saved frame to the twin, "Shared, never copied"
   ([frames.js:961-964](../../src/core/interpreter/frames.js#L961), [unwind.js:708-710](../../src/core/interpreter/unwind.js#L708)),
   as [compiler_design.md:328-331](../compiler_design.md#L328) itself says.
3. **The constraint table's interop row is stale.** [compiler_design.md:1269](../compiler_design.md#L1269)
   says a JavaScript function's integral result "reads as exact through `js-invoke` and inexact through
   a direct call"; [Interoperability.md:30-47](../Interoperability.md#L30) and task 47 say exact both
   ways, and `callForeign` converts with `jsToScheme` always
   ([values.js:673-698](../../src/core/interpreter/values.js#L673)).
4. **The R7RS row lists two deviations that no longer hold.**
   [compiler_design.md:1274](../compiler_design.md#L1274) lists "`equal?` on circular structure,
   `read-char` returning strings". `equal?` implements Adams and Dybvig's algorithm and terminates on
   circular arguments ([equality.scm:4-17](../../src/core/scheme/equality.scm#L4)); running
   `(equal? a b)` on two distinct circular lists printed `#t`, and `(char? (read-char
   (open-input-string "a")))` printed `#t` (CLI, this checkout). The row's third item, file procedures
   returning a procedure's exact integer as inexact, was fixed by task 47, whose row says
   `call-with-input-file` and `call-with-output-file` moved to Scheme and "return what their procedure
   returns, exact" where "the JavaScript versions gave `10.0` for `10`".
5. **`runtime.js`'s header** says "an exact integer is a `BigInt`"
   ([runtime.js:4-6](../../src/compiler/runtime.js#L4)); since task 43 an exact integer is a JavaScript
   number in the safe range ([number_representation.js:4-16](../../src/core/interpreter/number_representation.js#L4)).
6. **Self-hosting speed-ups disagree**: `ir.scm` and `lowering.js` say compiling the library makes the
   tier worth 1.5x → 20x ([ir.scm:13-15](../../src/compiler/ir.scm#L13), [lowering.js:62-65](../../src/compiler/lowering.js#L62));
   [compiler_design.md:924-926](../compiler_design.md#L924) says 1.33x → 25x. `lowering.js:22` says
   lowering is 16x the JavaScript it replaced; task 11 says ~18x. Probably different measurements; none
   is dated in the text.
7. **`ir.scm`'s header** says each step of compiled `assq`/`memq`'s loop "goes through the tier's
   trampoline", "a matter for the code the tier generates for loops"
   ([ir.scm:32-37](../../src/compiler/ir.scm#L32)); since task 18 such loops compile to JavaScript loops
   (§14), so that sentence describes the state before task 18.
8. **`lift.scm`'s example factory** ([lift.scm:17-23](../../src/compiler/lift.scm#L17)) shows
   `function $fn0(x)` declarations returning `$fn0`; the emitter now makes each form a keyed property
   and returns the `markProcedure`d `$fn0$js` (§13 excerpt).
9. *(Corrected in `compiler_design.md` on 2026-11-06.)* **Convention A "faster-measured in the published literature", rejected "not about speed"**
   ([compiler_design.md:65-65](../compiler_design.md#L65)), while the project's own bake-off measured B
   faster on the normal path and overall (R10), and the Stage 2a decision lists speed first among its
   reasons ([compiler_findings.md, *Stage 2a*](../compiler_findings.md)). Both statements are in the
   repository; the design doc's version omits R10's result.
10. **"Nothing inside it boxes"** for loops on raw doubles ([compiler_design.md:500](../compiler_design.md#L500)):
    a comparison of a raw-double variable with an operand not known to be real reboxes the variable each
    iteration (`R.inexactReal(x)` in the §14 excerpt), which allocates for integral values outside
    ±1024.
11. **`ahead.scm`'s header** says code naming `dynamic-wind`, `guard` or `parameterize` refuses a
    program ([ahead.scm:22-26](../../scripts/lib/ahead.scm#L22)); since tasks 106 and 108,
    `dynamic-wind` and the handler procedures are supplied in Scheme (`library-primitives`,
    [ahead.scm:208-223](../../scripts/lib/ahead.scm#L208)) and code naming them compiles, as
    [compiler_design.md:1081-1102](../compiler_design.md#L1081) says.
12. **The AOT excerpts are as the bundler left them.** The emitter writes `typeof 2 === 'number'` for a
    constant operand ([inline.scm:211-213](../../src/compiler/inline.scm#L211)), and the tier's output
    shows `typeof 0 === 'number'` (§15); the bundled ahead-of-time modules show `"number" === 'number'`
    and stray `R.UNRESOLVED;` statements, so some rewriting happens after code generation in the
    rollup step ([ahead_bundle.js:50-90](../../src/packaging/ahead_bundle.js#L50)). Not traced further.
