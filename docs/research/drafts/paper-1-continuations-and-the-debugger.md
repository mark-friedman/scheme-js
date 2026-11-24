---
title: "One Frame per Frame: Compiling Scheme's First-Class Continuations to JavaScript Without Hiding the Stack"
author: Mark Friedman
affiliation: "[TODO]"
abstract: |
  A Scheme compiler that targets JavaScript can make each live Scheme frame one JavaScript frame, so
  that the browser's own debugger shows and steps the Scheme stack, and still support full multi-shot
  `call/cc` and proper tail calls. We describe such a compiler, part of Scheme-JS, an R7RS-small
  implementation hosted on JavaScript. Non-tail calls are native JavaScript calls. A capture unwinds
  the native stack by returning a sentinel value through every compiled frame, as in Marshall's
  interpreter, after Pettyjohn et al.; each frame saves its live variables as it returns, and later
  resumes in a separate state-machine form of its procedure, a design Loitsch proposed in 2007 but did
  not build. Deep recursion uses the same protocol to move compiled frames into the frame stack of an
  interpreter that runs beneath the compiler as a permanent tier, so one continuation can hold
  interpreted and compiled frames in any alternation. Built from one front end, this design ran faster
  overall on V8 than the explicit frame stack of Gambit's JavaScript backend (17.7 against 13.0 times
  an interpreter, geometric mean over eight programs, medians of 20 processes), and showed 13 Scheme frames on the JavaScript
  stack where the other showed 1. The full system, built ahead of time, runs the R7RS benchmark suite
  at 2.05 to 6.04 times Chez Scheme's time on six of eight workload classes and faster than Gambit's
  JavaScript backend on all eight. Continuations are the price: 31.7 times Chez's time, though still
  0.78 of the time of Gambit's JavaScript backend. To our knowledge no earlier system combines these elements.
bibliography: ../references.bib
---

<!-- Abstract numbers: bakeoff-variance-2026-11-07.md (17.7, 13.0; R10's single run gave 17.5, 13.0); R11 (13 against 1); results.md §4.1, the stocktake of 2026-11-07 (2.05 to 6.04 is the
range of call 5.26, fixnum 2.62, flonum 2.05, list 6.04, vector 3.61, string 3.38; continuation 31.7;
Gambit to JavaScript 0.015 to 0.78, continuation 0.78; stock-2026-11-07.md:112-123, 142-153). -->

# Introduction

Scheme-JS is an implementation of R7RS-small [@r7rs] hosted on JavaScript. Its users write Scheme in
web pages and at a command line, call JavaScript from Scheme and Scheme from JavaScript, and expect
the language's control features to work: proper tail calls, `dynamic-wind`, and first-class
continuations that can be invoked more than once. They also expect to debug their programs with the
tools a web developer already has, which in practice means the browser's DevTools. The project's
founding constraints named JavaScript interoperation, a browser and a command line, a REPL in each,
and a full debugger in each. <!-- transcript_harvest.md, The founding prompt -->

These requirements conflict on JavaScript. A JavaScript program cannot read its own stack, and cannot
reinstate one it saved. A Scheme implementation that needs `call/cc` must therefore represent the
Scheme stack somewhere the program can reach. The usual choices put Scheme's frames in a JavaScript
array, as Gambit's JavaScript backend does [@thivierge2012efficient], or in continuation closures, as
CPS conversion does in Spock [@winkelmann_spock]. Other systems keep native frames but instrument every
function so it can save and restore itself on demand, as Scheme2Js [@loitsch2007exceptional] and
Stopify [@baxter2018stopify] do. The first two hide the Scheme stack from the debugger: DevTools draws its call
stack from the JavaScript stack, and a source map can rename the frames it finds there but cannot add
frames that are not there. The third keeps the frames but adds work to every call.

This paper asks whether a compiler can keep one JavaScript frame per live Scheme frame, support full
multi-shot continuations, and still be fast. Our answer is a design we call calling convention B.
Non-tail calls are JavaScript calls. A capture is signalled by an ordinary return value, so a frame
that is never captured runs straight-line JavaScript with one comparison after each non-tail call.
Each procedure is compiled twice, once as that fast form and once as a resumable state machine used
only when a saved frame is re-entered. The idea of capturing lazily on the native stack, so that
debuggers can see it, is Pettyjohn et al.'s [@pettyjohn2005continuations]. Replacing their exception
with a returned sentinel is Marshall's [@marshall2009unexceptional]. Loitsch proposed both the sentinel
and the separate resumable form before either was built [@loitsch2007exceptional]. What we add is the
combination in one Scheme compiler, an interpreter beneath it that shares its continuations, and
measurements.

Before writing the compiler we built two prototypes from one front end, one for each design, and ran
them on the same eight programs. The native-stack prototype was 17.7 times as fast as the interpreter
of the day in geometric mean, the explicit-stack prototype 13.0 times, medians over 20 processes, and for a recursion 12 deep the
JavaScript stack held 13 Scheme frames under the first and 1 under the second.
<!-- bakeoff-variance-2026-11-07.md, R10, R11 --> We had expected to trade speed for visibility, and did not have to. The finished
compiler, built ahead of time, runs the R7RS benchmark suite at 2.05 to 6.04 times Chez Scheme's time
on six of its eight workload classes, below Chez's time on bignums, and faster than Gambit's
JavaScript backend in every class. <!-- results.md §4.1 --> On continuations it takes 31.7 times
Chez's time, which is the cost the design accepts. <!-- results.md §4.1, §4.6 -->

To our knowledge, the contributions are these:

1. The design as a whole (§3 to §5): native-stack calls that keep the Scheme stack visible to
   the browser's own debugger, together with full multi-shot continuations captured lazily by a
   returned sentinel and re-entered through a separate resumable form of each procedure.
2. A head-to-head comparison of native-stack and explicit-stack designs for full continuations on
   a modern JIT, built from one front end (§6.1).
3. Compiled frames moved into an interpreter's own frame stack, so that one mechanism serves
   capture and deep recursion, and interpreted and compiled code alternate within one continuation
   (§4.2, §4.3).
4. An evaluation against nine other implementations, with the design's costs measured in code
   size, compile time and capture time (§6.2 to §6.4).

Section 2 sets out what `call/cc` asks of a representation and what JavaScript offers. Sections 3 to 5
describe the design, §6 evaluates it, §7 compares it with prior work mechanism by mechanism, and §8
lists what remains.

[TODO: Figure 1. A DevTools screenshot of a paused compiled Scheme program, the call stack showing
Scheme procedure names and the source pane on the `.scm` file. Use the `inner`/`middle`/`outer`
program of §3.2. Record the Chrome version.]

# Background

## What `call/cc` asks of a representation

R7RS's `call-with-current-continuation` reifies the rest of the computation as a procedure
[@r7rs]. Three properties of the language constrain how the stack may be represented.

First, a continuation may be invoked any number of times, including after the procedure that captured
it has returned, and a capture may happen in the middle of evaluating a call's arguments. Every value
that the rest of the computation needs, including half-evaluated argument lists, must be kept.

Second, `dynamic-wind` decides which before- and after-thunks to run when control moves from one
continuation to another by finding their common ancestor, and Scheme-JS's interpreter finds it by
frame identity. A frame therefore cannot be cloned at capture, or the two copies would not be
recognized as the same frame. It cannot be changed after capture either, or a continuation invoked a
second time would see arguments evaluated after it was taken. <!-- considered_and_rejected.md §1.6, R6 -->

Third, R7RS requires proper tail calls.

## What JavaScript offers

A JavaScript program has a native stack it cannot inspect or reinstate. Exceptions can unwind that
stack, and a handler around each call can record something as they pass, but a throw costs far more
than a return: Marshall measured a throw on the CLR 2.0 at 3,837 times a return
[@marshall2009unexceptional]. <!-- marshall2009 preprint, Appendix B; related_work.md §2 --> ES2015's
proper tail calls are implemented only in Safari. <!-- outline §2 only --> [TODO: a citation for
Safari being the only engine with ES2015 proper tail calls.] Stack switching exists only as a WebAssembly
proposal, at phase 3 and behind a flag [@wasm_stackswitching]. <!-- design.md §2; bibliography.md
correction 14 -->

## The design space

Table 1 sets out the approaches taken by earlier systems. Every row either hides the Scheme stack from
the debugger or adds work to every call.

| approach | ordinary call | capture | Scheme frames on the JS stack | examples |
|---|---|---|---|---|
| CPS everywhere | allocates a continuation closure | free | no | Spock [@winkelmann_spock; @baker1995cheney] |
| explicit frame stack | array traffic on every call and variable | copy frames not yet captured | no (one frame) | Gambit-JS [@thivierge2012efficient], Whalesong [@yoo2013whalesong] |
| exception-based lazy capture | a handler around each call | throw, catch and rethrow per frame | yes | Scheme2Js [@loitsch2007exceptional]; Pettyjohn et al. on the CLR [@pettyjohn2005continuations] |
| flag-checked lazy capture, restore in the one body | a global flag tested after each call | a return per frame | yes | Stopify [@baxter2018stopify] |
| WebAssembly with an explicit stack | Wasm calls | slice the stack | no (Wasm frames) | Guile Hoot [@hoot; @wingo2021tailify] |

: Approaches to continuations on JavaScript. <!-- related_work.md §1, §2; verification_continuations_and_js.md Part 2 -->

Thivierge and Feeley compared three of these rows on V8 and found Gambit-JS 1.1 to 95.9 times faster
than Scheme2Js and 2.9 to 6.8 times faster than Spock [@thivierge2012efficient, §5.4].
<!-- related_work.md §1; bibliography.md correction 9 --> Their comparison did not include a native-stack
design that unwinds by returning.

## Lazy capture on the native stack

Pettyjohn et al. showed how to implement continuations on a host that hides its stack
[@pettyjohn2005continuations]. In their CLR prototype each non-tail call sits inside a handler. To
capture, `call/cc` throws; each handler, as the exception passes, records its frame's variables in an
object and rethrows, and a handler at the base assembles the continuation from these objects
(§4.2, Figs. 13 and 14). Frames are saved only when a capture happens. Re-entry runs per-call-site
fragments separate from the procedure's normal body. Their motivation is the one this paper acts on:
their §1 and §6 argue that a control stack kept on the heap is hidden from steppers, debuggers,
profilers and security managers. They report no measurements.
<!-- related_work.md §2; verification Part 2, Pettyjohn -->

Marshall replaced the exception with a distinguished return value [@marshall2009unexceptional]. A
callee that is unwinding returns a singleton, and each call site tests for it after its call. His
preprint calls the change "not novel (and rather obvious)" (§2); it was built in a C# reimplementation
of MIT Scheme's interpreter, so the frames reified are interpreter frames. Loitsch had already
suggested the same change in a footnote, two years earlier [@loitsch2007exceptional, footnote 3].
<!-- related_work.md §2 -->

# The design: calling convention B

## Two forms of every procedure

Straight-line JavaScript cannot be resumed in the middle, so every procedure is emitted twice. The
*fast form* is ordinary JavaScript and is what runs. A non-tail call is a JavaScript call, followed by
a test of what it returned. A tail call is made directly while there is stack room, and otherwise
returned to a trampoline as a `TailCall` object (§3.5). The *resumable form*, or twin, is the same
body as a state machine over the procedure's own call sites. It is entered as `($pc, $f, $r)`: the
block to resume at, the saved frame, and the value the suspended call returned. <!-- design.md §5 -->

One emitter produces both forms, with a mode. Only control flow differs between them (`if`, calls,
captures and loop heads), and every expression, including inlined primitives, global reads and
temporaries, is generated by the same code. The twin is generated first, because it decides where each
call site resumes and what a frame saves there, which the fast form must then save. The two forms must
give each value the same temporary name; each counts from zero and both walk the same IR in the same
order, and a check after emission verifies that they agree. <!-- design.md §5 -->

Figure 2 shows the fast form of `fib`, from this program:

```scheme
(import (scheme base) (scheme write))
(define (fib n)
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(display (fib 25))
```

The excerpt is from a program built ahead of time; elisions are marked `/* … */`.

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

<!-- design.md §5, generated by node repl.js --build fib.scm -o fib.mjs -->

Each part of the protocol is visible. On entry the procedure tests its arity, takes its frame's size
from the stack room, and moves the stack to the heap if there is none (§4.3). The global `fib` is read
through a cell. The callee is tested for being a function and its raw entry is read. The room left is
stored before the call, and a returned `TailCall` is run by a loop. If the call returned the sentinel
`$UNWIND`, the frame saves `n`, the one local live after this call site, and returns the sentinel
itself. <!-- design.md §5 --> The function is created as a property keyed by the Scheme name, so that
the engine names its frame `fib` (§5).

The twin of the same procedure, with elisions:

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

<!-- design.md §5 -->

The twin reads every local from the saved frame. A local the frame did not save becomes `undefined`,
which is safe because it is dead at that point. The twin never moves its own frames to the heap and
always returns its tail calls to the trampoline. <!-- design.md §5 -->

## The capture protocol

The protocol has four steps. <!-- design.md §6; unwind.js header -->

1. `call/cc`, running in the interpreter above compiled frames, records its receiver and abandons its
   interpreter run.
2. The run returns `UNWIND`, a JavaScript `Symbol` that no Scheme value can be mistaken for, to its
   caller, which is compiled code.
3. Each compiled caller tests for `UNWIND` after its non-tail call. On seeing it, the caller saves its
   live locals together with its twin and resume point, and returns `UNWIND` itself, so each compiled
   frame beneath does the same.
4. The outermost compiled frame returns `UNWIND` to the interpreter, which stacks the saved frames
   where the compiled code was called, makes the continuation from that stack, and applies the
   receiver to it.

Abandoning the interpreter run in step 1 is the one throw in a capture, and only when `call/cc` itself
ran interpreted. A capture made by compiled code throws nothing: `(call/cc f)` in a compiled procedure
is lowered to a `capture` node that emits `R.capture(receiver)`, which records the receiver and returns
`UNWIND`, followed by an unconditional suspension. The captured value arrives at the resume point.
<!-- design.md §3, §6 -->

Figure 3 shows this for a program of three procedures:

```scheme
(import (scheme base) (scheme write))
(define k #f)
(define (inner x) (+ x (call/cc (lambda (c) (set! k c) 1))))
(define (middle x) (* 2 (inner x)))
(define (outer x) (+ 100 (middle x)))
(display (outer 5)) (newline)
```

<!-- design.md §6: the file built had a further top-level form re-entering k -->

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

<!-- design.md §6, node repl.js --build callcc.scm -o callcc.mjs -->

The fast form of `inner` records the receiver, saves `x` and resume point 1, and returns the sentinel.
`middle` and `outer` each test for `UNWIND` after their call and save themselves. Everything after the
capture is emitted once, in `inner`'s twin, and serves every invocation of the continuation.
<!-- design.md §6 -->

When a capture is made by compiled code with only compiled frames between it and the outermost
interpreter run, and no debugger is attached, the runtime finishes it in a driver of its own. The saved
frames are kept on a linked list, innermost first, which a continuation shares rather than copies.
Each frame is resumed by calling its twin, and a continuation invoked from compiled code running in
that driver is taken by a jump. The interpreter's form of the continuation is built only if something else
invokes it. This driver made compiled `ctak` 1.65 times and `fibc` 2.5 times faster, and `puzzle` 7%
slower. <!-- design.md §6, task 77 -->

## What a frame saves

Saving every local at every suspension point is quadratic in a procedure's size. Before liveness
analysis, frame literals were 57% of all generated code for the project's corpus of other people's
R7RS programs; liveness took the corpus's generated code from 12.75 to 5.93 MB.
<!-- design.md §6; results.md §5.3, task 14 --> The analysis is ordinary backward dataflow, with three
properties that make it sound.

It runs over the twin's statements, which the emitter builds as data, and not over the IR, because
what must survive a capture includes temporaries the IR has no name for. In `(list (one) (capturer))`
the result of `(one)` is live across the capture. A suspension's saved state reads what is live at its
resume block, since the frame is the only path from a capture to the code after it. And no nested
function closes over a frame's locals by reference, because nested procedures are lifted into
factories that receive their free variables as arguments, which makes creating a closure a visible
read. <!-- design.md §6, §13 -->

Sets of locals are exact integers with one bit per local, using SRFI 151's bitwise operations
[@srfi151]. As lists, the set unions had been a sixth of what compiling cost the canonical programs
under the tier. <!-- design.md §6 -->

Saved frames are made by one constructor per frame shape (`$S0` and `$S1` in Figure 2), not by object
literals. With literals, V8's allocation-site pretenuring, once the system had loaded, allocated saved
frames in the old generation, and `ctak`, `fibc` and `puzzle` run in-process took 1.3 to 1.5 times
their time when built ahead of time. The constructors are functions rather than classes because V8
makes a function's prototype lazily; as classes, the libraries' two thousand constructors added 7 ms
to the command line's start, as functions 2 ms. <!-- design.md §6; R164, task 135 -->

## Multi-shot correctness

Two rules make a continuation re-enterable any number of times.

A saved frame is never changed after it is saved. The twin reads the frame into its own locals and
never writes it, and the value the suspended call returned arrives as the twin's third argument, so a
continuation invoked again finds its frames as they were saved. <!-- design.md §6 -->

Assigned variables are boxed. A re-entered procedure restores its locals into fresh JavaScript
bindings, so if an assigned local were copied into the frame, a closure made before the capture would
go on seeing the old binding, and an assignment made after the capture would be lost on re-entry.
Copying is right for temporaries, which are always written before they are read, and wrong for any
variable the program names and assigns. Such a variable is held in a one-element array, and the frame
copies the reference. <!-- design.md §12 --> This is assignment conversion, the first of Marshall's
steps [@marshall2009unexceptional] and older than continuations on managed hosts
[@kranz1986orbit; @dybvig1987three]. Pettyjohn et al.'s pipeline does not include it.
<!-- bibliography.md correction 3 --> We learned the rule from a bug: until mutable locals were
boxed, the `threads` benchmark returned 0 instead of 4000. <!-- R14 --> Boxing costs 2 to 7%.
<!-- design.md §12 -->

## Tail calls

A compiled tail call returns the interpreter's own `TailCall` object, so an interpreted procedure and
a compiled one are interchangeable at a call site in either direction, and tail recursion between the
tiers needs no boundary code. <!-- design.md §8, R17 -->

Returning every tail call to a trampoline costs an allocation and a return per call. Making every tail
call a plain JavaScript call, with no bound and therefore unsoundly, was worth 1.2 to 1.4 times on six
programs, but chains that never return (`cpstak`, `fft`) overflowed the stack, and `fibc` ran 2.6
times slower because a continuation called directly must throw where a returned `TailCall` lets the
interpreter reinstate it. A bound counted in calls does not bound the stack either: a procedure with
60 locals filled V8's stack in about 730 calls, one with 200 locals in 400. <!-- R73; design.md §8 -->

A tail call is therefore made directly only to a compiled procedure's raw entry or a primitive, and only
while the stack has room. Otherwise it is returned as a `TailCall`. Room is a budget of estimated
slots, the same one the deep-recursion mechanism of §4.3 uses. Each procedure that calls anything
subtracts its frame's estimated size on entry and stores what is left before each call. Counting
depth up before each call and down after it cost 5 to 12% on call-heavy programs. Storing the room left
and comparing it with zero costs 1 to 4%. <!-- R75 --> From a procedure that makes only a tail call:

```javascript
if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] === true) { $stack.room = $d; return $t3($t1, xs); } return $tailCall($t2, [$t1, xs]);
```

<!-- design.md §8, from scale-all in §13 -->

The twin always takes the fallback, which halves what direct tail calls add to the generated code.
<!-- design.md §8 --> Bounded direct tail calls are not new: Schinz and Odersky bounded tail calls on the
JVM by a depth counter [@schinz2001tail], Gambit-JS bounds its branch-destination calls by polling
[@thivierge2012efficient, §3.4], and js_of_ocaml makes mutual tail calls directly to a depth of 50
[@jsoo_tailcall].

# Integrating with an interpreter tier

## Why an interpreter beneath

The compiler runs as a tier over an interpreter that Scheme-JS keeps permanently. It has four jobs. It
is the mode that works under a strict Content-Security-Policy, where `new Function` is forbidden. It is
the reference semantics against which compiled code is tested differentially, and the debugger's
full-fidelity tier. And it is the compiler's own bootstrap, since the compiler is written in Scheme and
is first run interpreted. <!-- design.md §20, §22 --> The two tiers share one value representation and
one front end: the compiler lowers the expander's core forms, so both tiers agree on what a program
means by construction. <!-- design.md §18 --> A procedure is compiled when bound if its body loops or
makes procedures, and otherwise on its second call. <!-- design.md §22 -->

## Alternating tiers inside one continuation

An interpreted procedure called from compiled code runs in a nested run of the interpreter, which sits
on the JavaScript stack above the compiled caller. If a capture happens inside that run and the
compiled caller can itself pass an unwind on, the run adds its own frames above its boundary and
returns `UNWIND` to the compiled code, which saves itself as usual. The first run that cannot pass
the unwind on stacks everything in order: compiled frames, the frames of the run they called, the
compiled frames that run called, and so on. Invoking the continuation then runs interpreter frames and
compiled frames, as calls to their twins, from one stack. <!-- design.md §6; interpreter_foundations.md §7 -->

This used to be refused past one boundary, and the refusal could be reached with no user code compiled
at all: an interpreted procedure passed to the compiled library's `for-each`, calling the compiled
`map` with a capturing interpreted procedure. <!-- design.md §6, task 30 -->

A JavaScript caller that is not compiled code (a primitive calling a procedure back, a class
constructor, a promise executor) cannot save itself. A run started by such a caller finishes the
unwind, and the continuation leaves out the JavaScript caller and everything beneath it that the
interpreter did not run, exactly as it does with no compiled code anywhere. Such a continuation works
as an escape. Before this rule the sentinel reached such callers as a return value and produced wrong
answers. <!-- design.md §6 -->

## Deep recursion by the same protocol

Convention B has a cost that was not measured when it was chosen. On Node's default stack, compiled
code recursed about 5,900 levels deep for a trivial procedure, against 100,000 for the interpreter, and
because the standard library is shipped compiled, `map`, `make-list`, `list-copy` and `equal?`
overflowed on lists of 10,000 elements. <!-- R74; design.md §7 -->

The fix reuses the capture protocol. A fast form entered with no stack room does not run. It records
itself and its arguments as a pending call and returns `UNWIND` (the `$flush` test in Figure 2). Every
compiled frame beneath saves itself as for a capture, and the interpreter pushes the saved frames onto
its heap stack and makes the pending call with the JavaScript stack empty. Each moved frame later
finishes in its twin. The limit is half the stack, 65,536 eight-byte slots of V8's default of about
984 KB; at a quarter, `earley`, which never overflowed, moved its outer loop to the heap and ran a
fifth slower. <!-- design.md §7 -->

The moved frames are pushed as one linked frame. Pushed one each, the interpreter's frame stack grew
as deep as the recursion, and since every call from compiled code into an interpreted procedure copies
that stack into a nested run, compiled `map` with an interpreted procedure took 1 s on 20,000 elements
and ran out of memory on 100,000. As one linked frame it takes 110 ms on 100,000 elements and 0.8 s on
a million, where the interpreter takes 4.5 s. <!-- design.md §7 --> A nested run that can pass unwinds
on continues its caller's budget less a fixed 256 slots, measured at about 214 slots a level, so
recursion that alternates between the tiers reaches 100,000 levels in 169 ms, against the
interpreter's 135 ms, where it used to overflow at about 575. <!-- design.md §7 -->

Pyret and Stopify also move frames off the JavaScript stack when it gets deep
[@pyret_running; @baxter2018stopify, §5.2], and Clinger, Hartheimer and Ost describe stack overflow
into the heap for native code [@clinger1999strategies]. Pyret and Stopify resume the frames as
compiled code. Here they join the interpreter's own frame stack, which is what lets one mechanism
serve both deep recursion and capture.

## When compiling a capturing procedure does not pay

A procedure that captures is compiled by default, and whether that pays is decided while the program
runs. The runtime counts, for each procedure's twin, the frames saved and the frames resumed. Once
resumes reach both 1,024 and four times the saves, the procedure is switched back to its interpreted
closure for good. The compiler's Scheme is consulted only at the resumes where the answer could
change; consulted at every resume, `ctak` ran 9% slower. The thresholds come from the programs:
`btsearch` resumes each saved frame 200 times, while every program for which compiling captures pays
resumes each once. <!-- design.md §6 -->

A static rule was measured first. Declining every procedure through which a capture could unwind,
closed over the call graph, won on three programs (`btsearch` 4.5 times, `fibc` 1.8, `ctak` 1.1 to
1.2) and lost on five, by more (`quicksort` 21 times, `puzzle` 4, `maze` 3.8, `contfib` 2.9, `threads`
1.35). <!-- R90 --> In other people's code, captures are nearly all escapes: 98% of the procedures
declined for a control form ended at `call/cc`. <!-- design.md §6 -->

# Debugging compiled code

Convention B was chosen so that one live Scheme frame is one JavaScript frame. Making those frames read
as Scheme in DevTools took four more pieces. <!-- design.md §19 -->

*Names.* An engine names a frame after its function's `name` property, so each form is created as a
property keyed by the Scheme name, as in Figures 2 and 3. Setting `name` afterwards reconfigures the
function's own property and leaves all its properties slow to read, which matters because compiled
code reads its callee's properties on every call. <!-- R110; design.md §19 --> Scheme locals keep
their written names as far as JavaScript allows.

*Script URLs.* Code generated by the tier carries a `sourceURL` naming the file and the procedure.

*Source maps.* Source spans ride from the reader through macro expansion (a macro's expansion is given
its use's span), lowering, and emission; each statement's span is noted beside it, and a node's span is
placed so that a debugger does not seem to step backwards [@ecma426]. Prebuilt libraries and
ahead-of-time builds get map files, and the system's own sources are ignore-listed, so a step in
DevTools goes from Scheme to the page's JavaScript and back without entering the runtime.
<!-- design.md §19; related_work.md §4, task 84 -->

*Scopes.* While compiling for DevTools, the map also carries the scopes of ECMA-426's scopes proposal
[@tc39-scopes-proposal]: a function scope per lambda, a block per `let` and `letrec`, each variable by
its written name, and for each generated range the JavaScript expression that reads it (the local, its
box, a factory parameter, or a global's cell). Scopes cost about 30% more to generate and map, so only
a debugging session gets them. <!-- design.md §19 -->

Frames, procedure names, source positions and stepping are verified by tests that drive DevTools' own
front end headless, in Chrome for Testing 157. <!-- design.md §19, tests/devtools/, .puppeteerrc.cjs -->
The scopes follow the current draft of the proposal, which keeps a list of scopes for each source
and puts the generated ranges in a field of their own; DevTools decodes them with its own codec, and
the test strings decode under it, strictly, to the scopes intended. <!-- task 144;
tests/compiler/sourcemap_tests.scm --> In Chrome 157, the Scope pane shows a paused frame's variables
by their Scheme names, in Scheme's nested scopes, with values reached through boxes and the variables
a closure did not capture shown as unavailable, when the browser runs with DevTools' feature
`DevToolsSourceMapScopesInSourcesPanel`; the feature is off by default, and without it the pane shows
the generated JavaScript's names. <!-- task 144; tests/devtools/stepping_tests.js `scopesTests` -->
Chrome 146's pane did not ask for scopes at all. <!-- R146 --> [TODO: the DevTools screenshot, with
the feature on.] A macro's expansion is not
described as an inlined-procedure scope, because DevTools steps over source-mapped code by mappings
alone. <!-- R147 -->

A source map cannot resurrect a binding that the compiler removed. Lowering reduces `let`s to
bindings, lifts nested procedures, inlines primitives and boxes assigned variables. For a full view the
system runs debugged code as its interpreted closures: while a program is debugged, each procedure
holding a breakpoint runs as its closure, and every procedure does while a step is in progress or the
program is paused. The closure object is switched in place, so every holder of it sees the change.
<!-- design.md §19, §22; novelty.md §7 --> The idea is Hölzle, Chambers and Ungar's dynamic
deoptimization for debugging [@holzle1992debugging]; here the switch is per procedure, at its next
call, with no on-stack replacement. A breakpoint inside a synchronous nested run beneath compiled code
cannot pause there, so the run moves the compiled frames beneath it to the heap by the protocol of
§4.3 and the step is taken again by the run that finishes the move. A program with a breakpoint in a
procedure it never reaches runs in 0.15 s with only that procedure switched, where switching the whole
program took 1.6 s. <!-- design.md §19 -->

# Evaluation

## Method

- Machine and runtime. One Apple M1 Pro (10 cores, 16 GB), macOS, Node v24.11.1 for every
  JavaScript-hosted column. <!-- results.md §1.1 -->
- Programs. The 51 programs of the `ecraven/r7rs-benchmarks` suite at upstream commit `85f6acdc`
  [@ecraven-r7rs-benchmarks], which descend from the Gabriel and Gambit benchmarks by way of Larceny
  [@gabriel1985performance; @larceny], plus Scheme-JS's own compiler as a 52nd program, `sjscompiler`.
  Programs out of reach at upstream's sizes take smaller parameters, each with its expected result
  taken from Gambit. <!-- results.md §1.2 -->
- Workload classes. Each program belongs to one of eight classes (call, fixnum, bignum, flonum,
  list, vector, string, continuation), and every figure is a geometric mean over the programs both
  columns ran, reported per class. No figure blends classes. <!-- results.md §1.2, intro -->
- Protocol. Each run is a fresh process timed inside the program by the suite's own
  `run-r7rs-benchmark` with `current-jiffy`, so start-up and loading are outside the clock. The
  iteration count is calibrated to a run of about one second. Five samples are taken when a run is
  under 10 s, three under 60 s and one beyond, the columns taking turns round by round. The cell is the
  median, flagged when the largest sample exceeds the smallest by 1.15. Each program checks its own
  answer before its time is kept. The load average is recorded with every run.
  <!-- results.md §1.5 -->
- Implementations. Gambit 4.9.5 (its interpreter, its C backend, and its JavaScript backend
  [@gambit; @feeley2015multilanguage]), Racket CS 8.6 in three modes [@racket; @flatt2019rebuilding],
  Chez Scheme 10.4.1 and Petite Chez [@chezscheme; @dybvig2006development], Chibi 0.12.0 [@chibi],
  Guile 3.0.11 [@guile], Kawa 3.1.1 with `--full-tailcalls` [@bothner1998kawa], BiwaScheme 0.7.5
  [@biwascheme], LIPS 1.0.0-beta.23.1 [@lips], and hand-written JavaScript for seven programs.
  <!-- results.md §1.1, §1.4 -->
- Comparability. Every implementation runs the same sources with upstream's preludes; the native
  compilers get the declarations upstream gives them (Gambit's `block` and `standard-bindings`, Chez
  at optimize level 2 on upstream's Petite wrapper). <!-- results.md §1.4 -->
- Scheme-JS's configurations. Interpreted; under the tier, with compiling inside the timed region;
  compiled up front; and built ahead of time into one module run with no interpreter.
  <!-- results.md §1.3 -->
- Statistics. Each cell is the median of up to five runs, and each per-class geometric mean carries a
  95% interval from resampling each cell's own runs (a percentile bootstrap, 1,000 replicates), which
  measures the noise between runs, not how a ratio would change over other programs. Most intervals are
  within 1 to 2% of their figure: against Chez, 5.26 [5.25-5.28] on calls and 31.7 [31.4-32.1] on
  continuations. The widest of Scheme-JS's, 0.015 [0.012-0.017] against Gambit's JavaScript backend on
  bignums, comes from Gambit's unsteady runs. The intervals do not capture V8's variance from one process
  to the next, which no single process can show; for the comparison of RQ1 that variance was measured
  directly, over 20 processes. <!-- benchmarks/lib/r7rs_compare.js `intervalsByClass`; results.md §4;
  r7rs_benchmark_results.md, Taking stock 2026-11-07, "New in this report: intervals" -->

## RQ1: native stack against explicit stack

The comparison is of two approaches, in the manner of Thivierge and Feeley. Both prototypes were built from one front end, with no loop
conversion, inlining or unboxing in either, and both were checked for correct answers on all eight
programs, two of which re-enter continuations, before they were timed. Convention A keeps every
continuation frame in a JavaScript array under one trampoline, the model of Gambit-JS
[@thivierge2012efficient]; convention B is the design above. Times are the median of seven runs at
`quick` sizes, measured in 20 separate processes; the table gives the median of the 20 medians,
and in parentheses the smallest and largest. <!-- benchmarks/results/bakeoff-variance-2026-11-07.md,
run at the bake-off's commit e62530a; R10 for the original single run -->

| program | captures | A | B | faster |
|---|---|---|---|---|
| `fib` | no | 16.2 ms (16.1-17.4) | 5.1 ms (5.1-5.2) | B 3.2x |
| `tak` | no | 4.7 ms (4.7-4.9) | 1.5 ms (1.4-1.5) | B 3.2x |
| `oddeven` | no | 2.7 ms (2.7-2.8) | 2.7 ms (2.7-2.8) | level |
| `nqueens` | no | 2.3 ms (2.2-2.6) | 1.2 ms (1.2-1.3) | B 1.9x |
| `ctak` | yes | 9.1 ms (9.0-9.5) | 11.0 ms (10.9-11.7) | A 1.2x |
| `contfib` | yes | 2.8 ms (2.8-2.9) | 4.1 ms (4.1-4.3) | A 1.5x |
| `btsearch` | multi-shot | 6.0 ms (5.9-6.2) | 8.8 ms (8.7-8.9) | A 1.5x |
| `threads` | multi-shot | 17.5 ms (16.2-19.8) | 11.1 ms (10.9-13.7) | B 1.6x |

: Table 2. The two prototypes, 20 processes. Geometric mean over the interpreter of the day: A 13.0x
(12.6-13.2 across processes; 95% interval of the median 12.9-13.0), B 17.7x (17.3-18.0; 17.6-17.7).
B over A, process by process, 1.33 to 1.40 times. <!-- bakeoff-variance-2026-11-07.md -->

B was faster on three of the four programs that do not capture, by up to 3.2 times, level on the
fourth, and faster on `threads`. A was 1.2
to 1.5 times faster on three of the four capture-heavy programs. A stack-shape probe of a Scheme
recursion 12 deep found 13 Scheme frames on the JavaScript stack under B and 1 under A.
<!-- R11 --> B's generated code was 4.09 times A's (95,008 against 23,244 bytes), because each
procedure needs its twin <!-- R12 -->; in the real compiler the twin later measured 2.21 times the
fast form alone. <!-- R41 -->

The costs fall where the designs put them. Both designs need re-entry machinery. A needs every
procedure to be resumable at every non-tail call, so it pays on the normal path, in array traffic for
every variable and call. B pays only when something captures, and in code size. <!-- R13 --> The
bake-off went in with a neutral prior on continuation cost, and the plan had expected B to win only "if
its overhead is under ~2x". <!-- design.md §3; considered_and_rejected.md §1.5 -->

The comparison has limits. These are prototypes without the optimizations of either real compiler.
The programs are eight small ones at small sizes, written for this project from the descriptions in
Thivierge and Feeley's paper, and there was one engine and one machine. <!-- novelty.md §2;
results.md §1.2 --> Measured again in 20 processes two months later, at the same commit on a newer
Node, the original single run's figures, 13.0 and 17.5 times, fell within the processes' range, and
no program changed sides. <!-- bakeoff-variance-2026-11-07.md; R10 --> [TODO: run at the
benchmarks' full sizes.] A third prototype that restores inside one instrumented
body, as Loitsch and Stopify do, would separate the twin's effect on the normal path from the
sentinel's. Loitsch measured about 2 times on `tak` for a version without restore code
[@loitsch2007exceptional, §4.3]. [TODO: build and measure the single-body prototype.]

## RQ2: the full system against other implementations

Table 3 gives Scheme-JS built ahead of time against the native compilers, Gambit's JavaScript backend
and hand-written JavaScript, from the stocktake of 7 November 2026 (Scheme-JS at commit `3470f85`, load
1.6 at the median run). Each figure is Scheme-JS's time over the other's; above 1, Scheme-JS is slower.
The number of programs is in parentheses, and the 95% interval for the Chez column in brackets.
<!-- results.md §4, §4.1 -->

| class | Chez | Racket CS | Gambit → C | Gambit → JS | plain JS |
|---|---|---|---|---|---|
| call | 5.26 [5.25-5.28] (8) | 4.25 (8) | 4.37 (8) | 0.61 (8) | 1.15 (3) |
| fixnum | 2.62 [2.60-2.63] (4) | 2.32 (4) | 2.08 (4) | 0.26 (4) | 1.90 (2) |
| bignum | 0.90 [0.90-0.93] (2) | 0.76 (2) | 0.56 (2) | 0.015 (2) | |
| flonum | 2.05 [2.04-2.05] (9) | 1.72 (9) | 2.18 (9) | 0.21 (9) | 1.62 (2) |
| list | 6.04 [6.01-6.05] (18) | 3.69 (18) | 4.30 (18) | 0.30 (15) | |
| vector | 3.61 [3.60-3.64] (4) | 2.18 (4) | 1.48 (4) | 0.25 (3) | |
| string | 3.38 [3.22-3.41] (4) | 1.31 (4) | 3.42 (4) | 0.15 (4) | |
| continuation | 31.7 [31.4-32.1] (3) | 7.40 (3) | 8.98 (3) | 0.78 (3) | |

: Table 3. Built ahead of time, Scheme-JS's time over each implementation's, by class.
<!-- results.md §4.1; stock-2026-11-07.md:112-123, 142-153 (every column's intervals are there) -->

[TODO: Figure 4. Log-scale ratio to Chez per class, one bar per implementation, with the intervals as
error bars, from `stock-2026-11-07.jsonl`.]

On the same engine, Scheme-JS takes 0.015 to 0.78 of the time of Gambit's JavaScript backend in every
class. The two designs are closest on continuations, at 0.78. Compiled up front rather than ahead of
time, Scheme-JS is also faster than Gambit-JS in every class, 0.83 on continuations.
<!-- results.md §4.1 --> Against hand-written JavaScript, on the
seven programs it exists for, Scheme-JS takes 1.15 times its time on calls, 1.90 on small integers and
1.62 on floats. <!-- results.md §4.6 --> The small-integer figure rests on two programs, and one of
them, `sum`, is slower than it was because its timed loop now just exceeds V8's size limit for
inlining. <!-- results.md §4.4; R165 --> The first measurement of the project found the interpreter
650 times slower than plain JavaScript on `fib(30)`. <!-- results.md §2, R0 -->

Against the native compilers, the remaining distance on calls and lists is spread across the protocol
of every call: the callee read from a cell, tested to be a procedure, its raw entry read, the stack's
room stored, and after the call the tests for a pending tail call and for a capture, plus every
allocation. Profiled built ahead of time, `deriv`, `nboyer`, `earley` and `fib` spend 60 to 80% of
their time in their own compiled code and 4 to 11% collecting garbage, and no one construct accounts
for the gap. <!-- results.md §4.6 --> An unsound ceiling that removed, together, the direct call of a
known callee, its arity test, the stack-room test, the suspension test and the primitive guards gained
1.31 times over fifteen programs, and the suspension test alone was worth 1.02 times.
<!-- results.md §6, R153 -->

Under the tier, with compiling inside the timed region, Scheme-JS takes 4.05 times the time of Racket's
JIT mode on calls and 6.72 on continuations, 1.80 and 0.81 times Guile's, and 0.63 and 0.47 times
Kawa's. Under the tier it is within 1.08 times of compiling up front in every class. <!-- results.md §4.2, §4.4 -->

## RQ3: what the design costs

*Code size.* The resumable forms were 47% of the generated code of the shipped libraries (3,206 of
6,782 KB) and 49% of the compiler's. Twins that can never run, because nothing in them can save a
frame, were only 1.9% and 1.3%, so dropping provably unneeded twins buys little.
<!-- R132; results.md §5.3 -->

*Compile time.* Under the tier, compiling is run time. Profiled over four sets of programs each run
once, the tier's deciding and compiling took 41.3 to 63.6% of a first run, and generating resumable
forms took 48.5 to 56.7% of the tier's time, against 16.1 to 22.6% for the code that runs. With no
twins at all, which is unsound, the programs compiled 1.6 to 2.0 times faster and ran 1.11 to 1.44
times faster. <!-- results.md §5.4, §6; R167, task 140 -->

*Captures.* Every capture has each compiled frame beneath it save itself as an object, which a native
stack would keep in place, and that is the 31.7 times Chez's time on continuations. Racket CS is at
7.40 and Gambit's C backend at 8.98. Part of the cost had been V8 pretenuring the saved frames into its
old generation. Making frames by constructors (§3.3), the only change to generated code between the
stocktakes of 17 October and 7 November, removed it: continuations became 1.31 times faster under the
tier, 1.27 times compiled up front and 1.07 times built ahead of time, and the ratio to Chez went from
33.8 to 31.7. Compiled in the running process, `ctak` and `fibc` now take 1.07 to 1.13 times their
built-ahead time, against 1.48 to 1.50 before. <!-- results.md §4.4, §4.6; R164, task 135 -->

*The re-entry policy.* The static rule of §4.4 would have won `btsearch` 4.5 times and lost
`quicksort` 21 times; the run-time rule keeps compiled what pays and switches back what is re-entered.
<!-- R90 --> [TODO: a table of the nine capturing programs under the run-time rule against both static
alternatives, if the records give it.]

## RQ4: what debugging costs

Source-map scopes cost about 30% more to generate and map, and are written only while compiling for
DevTools. <!-- design.md §19 --> Running only the procedures that hold breakpoints as interpreted
closures took 0.15 s on a program where switching the whole program took 1.6 s. <!-- design.md §19 -->

## Generalizability

The bake-off and the stocktake ran on V8 only. Several findings depend on V8: the pretenuring of
object-literal frames, the cost of a property reconfigured by setting `name`, and the low cost of the
tests after each call. The design's shape, the sentinel and the twin, needs only a language with
functions, a `switch`, and returns, and the semantics argument of §3.4 does not depend on the engine.
[TODO: run the canonical suite, or at least the bake-off's kernels, on SpiderMonkey and
JavaScriptCore, and report which results hold.]

## Threats to validity

The suite's programs are kernels, a few procedures and one hot loop each; the project's first,
self-written suite had been fitted to its optimizations, with a speed-up of about 12 times on it
measuring 1.39 times on the project's own Scheme. Three classes rest on two to four programs, and
continuation on three. Calibrating each column to a one-second run divides any fixed per-run cost,
such as the tier's compiling, by different counts, so `compiler` and `sjscompiler` must be compared at
equal counts. Two copies of the repository ran identical code differently, `fibc` about a fifth slower,
so before-and-after comparisons use two copies of equal standing. A process's history changes V8's
decisions: a never-taken call in a hot loop cost 7 times, and pretenuring depended on what the process
had loaded. The machine was in use, with a one-minute load of 1.7 at the median run of the latest
stocktake. Chez ran on upstream's R6RS wrapper because Chez 10 has no R7RS libraries, and Racket
compiled on load. <!-- results.md §7 -->

# Related work

Every element of convention B has prior art. Table 4 lists it by mechanism; the paragraphs below take
the mechanisms in turn, and then Stopify, the closest system.

| element | prior art |
|---|---|
| native host stack, frames reified lazily, for debuggers | Sekiguchi et al. 2001; Tao 2001; Pettyjohn et al. 2005; Loitsch 2007; Kilim 2008; Skulpt; Pyret; Stopify 2018 |
| unwinding by a returned value or a tested flag | Loitsch 2007 (proposed); Marshall 2009; Skulpt; Kotlin coroutines; Stopify; Asyncify; Xie and Leijen 2021 |
| separate re-entry code | Pettyjohn et al. (per call site); Loitsch 2007 §4.3 (proposed); js_of_ocaml's double translation |
| direct tail calls while there is room | Schinz and Odersky 2001; Gambit-JS; js_of_ocaml |
| frames moved off the stack when deep | Clinger, Hartheimer and Ost 1999; Pyret; Stopify |
| debugging optimized code | Hölzle, Chambers and Ungar 1992; js_of_ocaml and Stopify source maps |

: Table 4. Convention B's elements and their prior art. <!-- related_work.md §3 -->

*Lazy capture on the native stack.* Sekiguchi et al. and Tao reified native frames lazily for
migration in Java and C++ [@sekiguchi2001portable; @tao2001portable]. Pettyjohn et al. brought the
technique to continuations and made the argument this paper rests on, that a heap-allocated control
stack hides the program from its tools [@pettyjohn2005continuations, §1, §6]. Loitsch's Scheme2Js
captures lazily by exceptions in JavaScript [@loitsch2007exceptional]; Kilim does so on the JVM
[@srinivasan2008kilim]. js_of_ocaml keeps OCaml frames on the JavaScript stack, with source maps for
DevTools, but has no first-class continuations in direct-style code [@vouillon2014jsoo].

*The signal.* Pettyjohn et al. and Loitsch throw. Loitsch noted that a special return value could
trigger the saving instead and might be faster [@loitsch2007exceptional, footnote 3]; Marshall built
it, in an interpreter [@marshall2009unexceptional]. Returned values and tested flags have since been
used by Skulpt [@luff2014suspensions], Kotlin's coroutines
[@elizarov2021kotlin; @kotlin_keep_coroutines], Asyncify [@zakai2019asyncify] and Stopify, and Xie and
Leijen bubble a yielding flag up through returns for multi-shot effect handlers [@xie2021evidence].
Most of this family is one-shot.

*Re-entry code.* Pettyjohn et al. re-enter through per-call-site fragments. Loitsch's §4.3 proposes
a version of each function without restoration code for normal running, with the full version used
only to restore; initial tests on `tak` ran about twice as fast, and it was not built because of code
growth [@loitsch2007exceptional]. Convention B builds that proposal as a whole-procedure state machine
and pays the growth Loitsch expected: 4.09 times in the bake-off, about half the generated code in the
full system. <!-- R12, R132 --> js_of_ocaml's double translation keeps a direct-style and a CPS version
of each transformed function for OCaml 5's effects [@jsoo_effects], a twin whose resumable form is CPS.
Loitsch as built, Stopify, Skulpt, Kotlin and Asyncify restore inside the one body.

*Bounded direct tail calls* are Schinz and Odersky's [@schinz2001tail], Gambit-JS's
[@thivierge2012efficient] and js_of_ocaml's [@jsoo_tailcall], as §3.5 says.

*Deep stacks.* Pyret counts depth and, at a limit, reifies its frames by an exception and restarts
the bottommost [@pyret_running]; Stopify captures at a depth limit and resumes on an empty stack
[@baxter2018stopify, §5.2]. Both resume compiled code. Scheme-JS moves the frames into an interpreter's
stack. Gambit's interpreter and compiled code share one continuation representation, but there the
frames are explicit in both.

*Explicit stacks.* Thivierge and Feeley's Gambit-JS keeps Scheme frames in a JavaScript array and
heapifies those not yet captured, after Clinger, Hartheimer and Ost
[@thivierge2012efficient; @clinger1999strategies]. It is convention A. Whalesong keeps an explicit
control stack for Racket and names, as future work, direct JavaScript calls for functions that
provably avoid capture [@yoo2013whalesong, §6.4]. Convention B takes that direction for every call,
with capture made lazy instead of excluded. Spock compiles by CPS to Cheney on the M.T.A.
[@winkelmann_spock; @baker1995cheney], and Guile Hoot compiles to WebAssembly with an explicit stack
until stack switching ships [@hoot; @wingo2021tailify].

*Stopify* [@baxter2018stopify] is the closest published system. It instruments the JavaScript output
of other compilers to add continuations, deep stacks, breakpoints and stepping. Its default
checked-return strategy tests a global mode flag after every non-tail call and, when capturing, pushes
a frame record and returns (§3.1); it captures lazily on the native stack, as convention B does.
Point by point:

- Signal. Stopify tests a global flag; B tests the returned value. Stopify cites Pettyjohn et al.
  but not Marshall.
- Re-entry code. Stopify restores through branches inside the function's one body; B keeps a
  separate resumable form, so the fast form has no restore code.
- Deep stacks. Stopify re-enters its own captured continuation on a fresh stack; B moves compiled
  frames into the interpreter's frame stack, where they finish in their twins.
- Debugging. Both keep source frames on the JavaScript stack with source maps. Stopify inserts a
  `maySuspend` call before each statement for stepping; B steps compiled code with DevTools itself,
  and runs a debugged procedure as its interpreted closure.
- Scope. Stopify is a general pass over other compilers' output; B is one Scheme compiler with an
  interpreter tier and a full numeric tower.

Stopify measured CPS and generators at about 3 and 2 times slower than checked-return (§3).
<!-- related_work.md §2 -->

*Debugging optimized code.* Hölzle, Chambers and Ungar deoptimized Self code for the debugger
[@holzle1992debugging]. Scheme-JS applies the idea per procedure and per closure, without on-stack
replacement, and writes the ECMA-426 scopes proposal so that DevTools can show Scheme's variables
[@ecma426; @tc39-scopes-proposal].

# Limitations and future work

*Continuations.* At 31.7 times Chez's time, continuations are the class furthest behind. Native-speed
continuations on JavaScript need heap frames, which this design gives up so that DevTools can show
the Scheme stack. WebAssembly stack switching, if it ships unflagged, could give native continuations,
at the price of a boundary on every JavaScript call and DevTools showing WebAssembly frames
[@wasm_stackswitching]. <!-- considered_and_rejected.md §1.2 -->

*Code size and compile time.* Twins are about half the generated code and half the tier's compiling.
Generating a twin only when one of its frames is first saved would remove most of both; under a strict
Content-Security-Policy the eagerly generated form would remain the fallback.
<!-- design.md §5; task 143 -->

*Closures.* Every compiled closure is two functions plus its twin. An unsound ceiling that made a
nested closure one function was worth 1.08 times on the list class over sixteen programs (`graphs`
1.37 times). <!-- results.md §6, task 139 -->

*Other engines* and *DevTools' scopes support* are open, as §5 and §6.5 say.

# Conclusion

A Scheme compiler for JavaScript can keep one JavaScript frame per live Scheme frame and still support
multi-shot `call/cc` and proper tail calls, by unwinding with a returned sentinel and re-entering
through a separate resumable form of each procedure. Moving deep compiled frames into an interpreter's
stack by the same protocol lets one continuation span both tiers. On V8 this was not slower than the
explicit stack that hides the frames: built from one front end, it was 17.7 times an interpreter where
the explicit stack was 13.0, medians of 20 processes, and it showed 13 frames where the explicit stack
showed 1. <!-- bakeoff-variance-2026-11-07.md, R11 -->
