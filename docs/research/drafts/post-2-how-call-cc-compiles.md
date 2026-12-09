# How Scheme-JS compiles `call/cc` to JavaScript, and keeps your debugger

Scheme-JS is an R7RS Scheme that runs in the browser and from the command line, and since this autumn
it has a compiler that turns Scheme into JavaScript. This post is about the hardest part of that
compiler: first-class continuations. I want to show how they work, where the ideas came from, and why
the design I ended up with keeps the browser's debugger useful.

The short version: each Scheme procedure becomes an ordinary JavaScript function, with ordinary
JavaScript calls, so the JavaScript stack *is* the Scheme stack. When a program captures a
continuation, each frame on the stack saves itself as it returns, signalled by a special return
value, and later resumes in a second, state-machine copy of its procedure. I built this design and
the obvious alternative side by side, and the one that keeps the stack visible was also the faster one.
And when a continuation is only used to jump out of something, which is most of the time, the
compiler notices and no frame saves anything at all.

## What `call/cc` asks for

`call/cc` hands your program "the rest of the computation" as a procedure you can call later. You can
call it after the procedure that captured it has returned, and you can call it more than once. Here is
a small example that re-enters the same continuation twice:

```scheme
(define (count-to-three)
  (let ((k #f) (n 0))
    (let ((v (call/cc (lambda (c) (set! k c) 0))))
      (set! n (+ n 1))
      (display v) (newline)
      (if (< n 3) (k n) 'done))))
```

Calling `(count-to-three)` prints 0, 1 and 2 and returns `done`. Each time `(k n)` runs, control goes
back into the middle of the `let`, binds `v` to `n`, and carries on from there. The procedure is
running again from a point in its middle, with its earlier state partly kept (`n` keeps counting) and
partly fresh (`v` is rebound).

JavaScript has nothing like this. A JavaScript program can't read its own stack, and it can't
reinstate one it saved. Bob Nystrom's ["What Color is Your Function?"](https://journal.stuffwithstuff.com/2015/02/01/what-color-is-your-function/)
explains the consequence most JavaScript programmers have met: `async` and `await` exist because the
language can't suspend a stack, so every function that might wait has to be written differently.
Languages that can reify the stack don't need the distinction.

So any Scheme on JavaScript has to keep the Scheme stack somewhere it can reach. That would be easy if
I didn't care where. But one of the constraints I set at the start was to keep full-featured debuggers
in both the browser and the command line. <!-- transcript_harvest.md, The founding prompt --> In the
browser, the debugger people already have is DevTools, and DevTools draws its call stack from the
JavaScript stack. A source map can relabel the frames it finds there, giving them Scheme names and
Scheme source positions. It can't invent frames that aren't there.

## The design space

People have been putting Scheme on JavaScript for a long time, and each system made a choice about
where the stack lives. Here are the main ones:

| approach | ordinary call | capture | stack in the debugger | examples |
|---|---|---|---|---|
| CPS everywhere | allocates a continuation | free | no | Spock (Cheney on the M.T.A.) |
| explicit frame stack in an array | array traffic on every call and variable | copy frames not yet captured | no, 1 frame | Gambit-JS (Thivierge and Feeley 2012), Whalesong |
| exceptions to unwind lazily | a try/catch per call | throw, catch, rethrow per frame | yes | Scheme2Js (Loitsch 2007); Pettyjohn et al. on the CLR |
| a flag tested after each call, restore inside each function | a test per call | a return per frame | yes | Stopify (2018) |
| WebAssembly with an explicit stack | Wasm calls | slice the stack | no | Guile Hoot (tailify) |

<!-- related_work.md §1, §2; verification_continuations_and_js.md Part 2 -->

CHICKEN's Spock converts the whole program to continuation-passing style, so every
call is a tail call and a continuation is just the closure you already have. Capture is free. Every
call allocates, and Scheme procedures take a continuation argument first, so they aren't plain
JavaScript functions.

Gambit's JavaScript backend, described by Eric Thivierge and Marc Feeley in
2012, keeps Scheme's frames in a JavaScript array and runs everything under a trampoline. A capture
copies only the frames not yet captured, so it doesn't get slower as the stack gets deeper. It is a
careful, fast design, and on V8 it measured 1.1 to 95.9 times faster than Scheme2Js and 2.9 to 6.8
times faster than Spock. <!-- related_work.md §1; Thivierge and Feeley §5.4 --> It was my first
recommendation for Scheme-JS. <!-- considered_and_rejected.md §1.5 --> But the JavaScript stack under
it is a trampoline a few frames deep, and DevTools sees that. Whalesong, which runs Racket in the
browser, made the same choice.

In 2005 Greg Pettyjohn, John Clements, Joe Marshall, Shriram
Krishnamurthi and Matthias Felleisen showed how to implement continuations on a host that hides its
stack. Their CLR prototype wraps each non-tail call in a handler. To capture, `call/cc` throws, and
each handler records its frame's variables as the exception passes and rethrows. Nothing is saved
unless something captures. They also made the argument this whole post rests on: keeping the control
stack on the heap hides it from steppers, debuggers, profilers and security managers (their §1 and
§6). <!-- related_work.md §2 --> Florian Loitsch's Scheme2Js captured continuations in JavaScript the
same lazy way.

The weakness is the throw. In 2009 Joe Marshall replaced it with a returned value: a callee that is
unwinding returns a distinguished object, and every call site tests for it. A throw on the CLR had
measured 3,837 times the cost of a return. <!-- Marshall 2009 preprint, Appendix B --> Marshall's own
paper calls the change "not novel (and rather obvious)", and he built it in an interpreter.

Loitsch anticipated both of the ideas that follow. His 2007 paper has a footnote saying that the
exception isn't essential and a special return value might be faster, two years before Marshall's
paper. Its §4.3 proposes keeping two versions of each function, one without any restore code for
normal running and a full one used only when restoring; he measured about twice as fast on `tak` and
didn't build it, because of the code growth. <!-- related_work.md §2, Loitsch 2007 fn. 3 and §4.3 -->

Stopify (Baxter, Nigam, Politz, Krishnamurthi and Guha, 2018) instruments
the JavaScript output of other compilers to add continuations, breakpoints and deep stacks. Its
default strategy tests a global flag after every non-tail call and, when capturing, saves a frame
record and returns. Restoring runs the function's own body, which jumps back to the right place. It
is the closest published system to Scheme-JS, and it measured CPS and generators at about 3 and 2
times slower than its own approach. <!-- related_work.md §2, Stopify §3 -->

Finally, Guile Hoot compiles Scheme to WebAssembly. WebAssembly can't capture its frames
either, so Hoot's `tailify` pass keeps an explicit stack until stack switching ships.

## Two bets, built side by side

That left two serious candidates. Call them A and B.

- **A** is Gambit-JS's model: every continuation frame in a JavaScript array, one trampoline, the
  JavaScript stack one frame deep.
- **B** is the Pettyjohn and Marshall model: non-tail calls are JavaScript calls, tail calls go
  through a trampoline, and a capture is a cooperative unwind signalled by a returned value.

The published comparison favoured A, and I expected B to cost speed in exchange for the debugger. The
plan said B would win "if its overhead is under ~2x". <!-- considered_and_rejected.md §1.5 --> Rather
than argue it, I built both as throwaway compilers from one front end, with no inlining, loop
conversion or unboxing in either, and ran them on the same eight small programs, two of which
re-enter continuations. Both had to produce correct answers before any timing counted.
<!-- design.md §3; R10 -->

[TODO: diagram. The same recursion three deep under A and under B, side by side. Under A: one
JavaScript frame, the trampoline, beside an array holding three Scheme frames. Under B: three
JavaScript frames, each a Scheme procedure.]

Here is what came back, median of seven runs at `quick` sizes:

| program | captures | A | B | faster |
|---|---|---|---|---|
| `fib` | no | 16.4 ms | 5.1 ms | B 3.2x |
| `tak` | no | 4.7 ms | 1.4 ms | B 3.3x |
| `oddeven` | no | 2.7 ms | 2.7 ms | B 1.0x |
| `nqueens` | no | 2.3 ms | 1.3 ms | B 1.8x |
| `ctak` | yes | 9.0 ms | 11.0 ms | A 1.2x |
| `contfib` | yes | 2.8 ms | 4.2 ms | A 1.5x |
| `btsearch` | multi-shot | 5.9 ms | 8.8 ms | A 1.5x |
| `threads` | multi-shot | 17.4 ms | 11.4 ms | B 1.5x |

<!-- R10; design.md §3 -->

Over the interpreter of the day, B was 17.7 times faster in geometric mean and A 13.0 times. B was up
to 3.2 times faster on ordinary calls; A was 1.2 to 1.5 times faster on three of the four
capture-heavy programs. A probe of a Scheme recursion 12 deep found 13 Scheme frames on the JavaScript
stack under B and 1 under A. <!-- bakeoff-variance-2026-11-07.md (medians of 20 processes); R10, R11 -->

I had expected a trade, and there wasn't one. The reason became clear once I looked at where each
design pays. Both need machinery for re-entering a frame. A needs every procedure to be resumable at
every non-tail call, so it pays on every call, in array reads and writes. B pays only when something
actually captures, and in code size: B's output was 4.09 times A's, because every procedure needs a
second copy. <!-- R12, R13 -->

These were prototypes, eight small programs, one engine. When I ran them again two months later, in
20 fresh processes each, the numbers barely moved: B between 17.3 and 18.0 times the interpreter, A
between 12.6 and 13.2, and no program changed sides. <!-- bakeoff-variance-2026-11-07.md --> They
were enough to choose B, and the real compiler has held to the choice.

## One function, carried through

Here's what B looks like in the compiler today, using `fib`:

```scheme
(import (scheme base) (scheme write))
(define (fib n)
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(display (fib 25))
```

### The fast form

Every procedure is compiled twice. The first copy, the fast form, is what normally runs. This is the
compiler's output for `fib`, built ahead of time, with some repetition cut out where it says `/* … */`:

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

<!-- design.md §5, node repl.js --build fib.scm -o fib.mjs at 224bf8b -->

There's a lot here, because Scheme is doing things JavaScript isn't: checking arity, keeping exact and
inexact numbers apart, letting you redefine `fib`. That last one is the `C2` and `G2` at the top: the
global `fib` lives in a cell that the environment keeps current, looked up the first time it's read.
<!-- design.md §16 --> But look at the shape. `(fib (- n 1))` is a JavaScript call, `$t4($t2)`. The
function is named `fib`, because it's created as a property keyed by the Scheme name, which is how the
engine knows what to call the frame.

### The line after every call

The line that matters for continuations comes right after the call:

```javascript
if ($stack.unsettled) { $t5 = $settle($t5, $d); if ($t5 === $UNWIND) { R.reify($proc$r, 1, new $S0(n)); return $UNWIND; } }
```

A call can come back with something other than a value. It can be a tail call the callee didn't have
room to make (more on that below), or it can be `$UNWIND`, a JavaScript `Symbol` that no Scheme value
can be mistaken for, which means a capture is under way. <!-- design.md §6 --> Whatever produces one
of those also sets a single boolean, `$stack.unsettled`. So a call site normally reads one boolean and
moves on. Only when it's set does `$settle` look at the value, finishing any pending tail call. If
what's left is `$UNWIND`, `fib` saves what it will need later (only `n`, the one local still live
after this call), names the place to resume (site 1) and the code to resume in (`$proc$r`), and
returns `$UNWIND` to its own caller.

This line used to look different. Until December, every call site checked the value itself, twice: a
loop while it was an `instanceof` the tail-call class, then a comparison with `$UNWIND`. Those tests
meet values of every type, and V8 keeps them in their general, slower form. Taking both out, which
breaks programs, made 27 benchmark programs 1.107 times faster, which was the most the change could
give. The boolean got 1.074 of it, and made the generated code 2.7 to 3.7% smaller.
<!-- design.md §33; R215 --> If that sounds like Stopify's flag, it is close to it. The difference is
that here the flag sits beside the returned sentinel rather than replacing it, and it also stands for
pending tail calls.

### The resumable form

`$proc$r` is the second copy, the twin. It's the same procedure as a state machine over its own call
sites:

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

<!-- design.md §5 -->

It takes three arguments: `$pc` is the block to resume at, `$f` the saved frame, and `$r` the value
the suspended call finally returned. It unpacks the frame into its locals and jumps into the `switch`.
The resume points come first, numbered as the fast form numbered its call sites. Resuming at 1 means
"the first recursive call just returned `$r`", so case 1 stores that in `$t5` and carries on to the
second call. A local the frame didn't save comes out `undefined`, which is safe because it's dead at
that point. <!-- design.md §5 -->

This is the two-version scheme Loitsch proposed in 2007. Keeping the restore logic out of the fast form
means the code that runs almost all the time is plain JavaScript, with nothing in it about resuming.

### A capture, step by step

`fib` never captures, so here's a program that does:

```scheme
(import (scheme base) (scheme write))
(define k #f)
(define (inner x) (+ x (call/cc (lambda (c) (set! k c) 1))))
(define (middle x) (* 2 (inner x)))
(define (outer x) (+ 100 (middle x)))
(display (outer 5)) (newline)
```

The compiler's output for `inner`:

```javascript
/* … the cell and assigner of the global k … */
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

<!-- design.md §6, node repl.js --build callcc.scm -o callcc.mjs at 224bf8b -->

The receiver has no free variables, so it's made once and kept (`$mk$fn0.$one`). `middle` and `outer`
don't appear: they're small enough that the compiler copied them into the top-level form that calls
them, which calls `inner(5)` itself and does the doubling and the adding inline:

```javascript
$t3 = $t2 === undefined ? ($t1[$PRIM] ? $t1(5) : $foreign($t1, [5])) : $t2(5);
if ($stack.unsettled) { $t3 = $settle($t3, $d); if ($t3 === $UNWIND) { R.reify($proc$r, 1, new $S0($t0)); return $UNWIND; } }
$t4 = /* … inline (* 2 $t3) … */;
$t5 = /* … inline (+ 100 $t4) … */;
```

<!-- design.md §6, the same build -->

When the top-level form runs, the JavaScript stack holds it and `inner`, two real frames. Then:

1. `R.capture` records the receiver, the `lambda` that will be handed the continuation.
2. `inner` saves `{x}` and its resume point, 1, and returns `$UNWIND`, setting the boolean as it goes.
3. The top-level form sees the boolean after its call to `inner`, finds `$UNWIND`, saves itself, and
   returns `$UNWIND`. Had `middle` and `outer` stayed procedures, each would have done the same in
   turn.
4. The runtime now holds the saved frames, innermost first. They are the continuation. It calls the
   receiver with it, which stores it in `k` and returns 1.
5. To deliver that 1, or any later value passed to `k`, the runtime calls each saved frame's twin at
   its resume point, innermost first. `inner`'s twin adds `x`, and the top-level form's twin doubles
   the result and adds 100.

<!-- design.md §6 -->

[TODO: diagram. The frames saving themselves as `$UNWIND` passes up the stack, then being re-entered
through their twins from the saved list.]

A capture made by compiled code throws nothing. The unwind is all returns. Everything after the
capture in `inner` is emitted once, in the twin, and serves every invocation of `k`.
<!-- design.md §3, §6 -->

### Why the two forms can't drift apart

Two copies of every procedure sounds like a maintenance problem. If the fast form saved a value as
`$t5` and the twin expected it as `$t6`, re-entry would silently compute the wrong thing. So both
forms come from one emitter with a mode, and only control flow differs between them: `if`, calls,
captures and loop heads. Every expression goes through the same code. Each form counts its temporaries
from zero and both walk the same IR in the same order, and after emitting, a check
(`check-temporaries!`) confirms they agree. The fast form is generated first: it numbers its call
sites and works out what a frame has to save at each, and the twin resumes at exactly those points.
<!-- design.md §5 -->

## Getting multi-shot right

Multi-shot continuations put extra requirements on all this.

**Saved frames are never changed.** The twin reads a saved frame into its own locals and never writes
it back. The value that arrives at the resume point comes in as the twin's third argument rather than
being stored in the frame. So a continuation invoked a second time finds its frames exactly as they
were saved. <!-- design.md §6 -->

**Assigned variables are boxed.** This one I learned from a bug. When a procedure is re-entered, its
locals are restored into fresh JavaScript variables. That's right for temporaries, which are always
written before they're read. It's wrong for a variable the program assigns, because Scheme shares the
*binding*: an assignment made after the capture has to be visible when the continuation runs again,
and to every closure over that variable. In the bake-off, the `threads` benchmark returned 0 instead of
4000 until mutable locals were boxed. <!-- R14 --> Now an assigned local lives in a one-element array
and the frame copies the reference. That's why `n` in `count-to-three` keeps counting across
re-entries while `v` is rebound each time. This is assignment conversion. In this setting it's the
first step of Marshall's 2009 transformation; Pettyjohn et al.'s paper doesn't include it.
<!-- bibliography.md correction 3 --> It costs 2 to 7%. <!-- design.md §12 -->

**Liveness decides what a frame saves.** Saving every local at every call site is quadratic in the size
of a procedure: before liveness analysis, frame literals were 57% of all the generated code for the
corpus of other people's Scheme I test against. <!-- design.md §6 --> The analysis is ordinary backward
dataflow, with one twist. It runs over the statements the emitter produces, not the compiler's IR,
because what must survive a capture includes temporaries the IR never names. In
`(list (one) (capturer))`, the result of `(one)` has to be saved when `(capturer)` captures, and the IR
has no variable for it. <!-- design.md §5, §6 -->

## Most continuations only escape

Everything so far is the general case: a continuation that might be called after its `call/cc` has
returned, possibly many times. Most real continuations aren't like that. They're called once, if at
all, to jump out of something. In the corpus of other people's code, 98% of the procedures the
compiler once declined for a control form were declined at `call/cc`, and nearly all of those were
escapes. <!-- design.md §6 --> And every R7RS `guard` is one, because `guard` is `call/cc` wrapped
around `with-exception-handler`. So every `guard` in compiled code, whether anything was raised or
not, saved every frame beneath it and resumed each one afterwards. <!-- design.md §31 -->

The textbook fix on JavaScript is to compile such a `call/cc` as a `try` and the escape `(k v)` as a
`throw`. The plan I was following proposed exactly that, so before building it I measured it, by
editing the generated JavaScript for `fibc` by hand. It was 8 times *slower*: 3.76 s against 0.47 s.
On V8 a throw caught one frame up, in compiled Scheme, cost 840 ns for the first 200,000 throws and
4,280 ns from then on, at every tier of the engine, where the full capture it replaced cost about
460 ns. The same program written in plain JavaScript showed the same step, from 325 ns to 790. I never
found out why. <!-- R217 --> Doing the escape by *return* instead, also by hand, made `fibc` 14 times
faster and `ctak` 18 times.

So that's what got built. The compiler finds a `(call/cc (lambda (k) body))` where `k` is only ever
called, or passed to the program's own procedures that only call it, and where every lambda that can
see `k` runs before the `call/cc` returns: a nested `call/cc`'s receiver, a handler or thunk given to
`with-exception-handler`, a thunk given to `dynamic-wind`, a local procedure that's only called. Such
a site becomes a *region*. <!-- design.md §31 --> Here's one:

```scheme
(define (first-negative xs)
  (call/cc (lambda (return)
             (for-each (lambda (x) (if (< x 0) (return x))) xs)
             #f)))
```

`first-negative`'s fast form calls the runtime's `callWithEscape` instead of capturing:

```javascript
const $d = $stack.room - 11;
if ($d < 0 && $stack.flushable && $stack.room < $stack.limit) return $flush($proc$js, [xs]);
$t1 = $mk$fn0(xs);
$stack.room = $d;
$t2 = R.callWithEscape($t1);
if ($stack.unsettled) { $t2 = $settle($t2, $d); if ($t2 === $UNWIND) { R.reify($proc$r, 1, new $S1()); return $UNWIND; } }
return $t2;
```

and inside the receiver, in the loop the compiler wrote for `for-each`, `return` (spelled `return_`,
since `return` is taken in JavaScript) is called like any other procedure:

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

<!-- design.md §31, node repl.js --build esc.scm -o esc.mjs at 224bf8b -->

`callWithEscape` makes a token for the region, recording which `dynamic-wind`s and handlers are in
force, and calls the receiver with an escape procedure. Calling `return_` leaves any `dynamic-wind`
entered since, puts the region's handlers back, records the token and the value, sets the boolean and
returns `$UNWIND`. From there it's the ordinary line after every call. Each compiled frame in between
sees `$UNWIND` and returns it, and its `R.reify` does nothing, because the runtime knows an escape is
in flight. When it reaches `callWithEscape`, the token matches and the value is the region's answer.
No frame was saved and none is resumed, and the call sites paid for no test they weren't already
making. <!-- design.md §31 -->

Two awkward cases. A region may not be on the stack any more when its escape is called, because
something inside it captured a full continuation or the stack got deep enough to move to the heap.
Then the region is saved as a frame of its own, between its body's frames and its caller's, and the
escape finds it there by its token. And if ordinary JavaScript, which can't pass `$UNWIND` on, sits
between the escape and the region (say, a callback from a JavaScript library), the escape is thrown
past it. <!-- design.md §31 -->

Built ahead of time, `fibc` ran 9.84 times faster and `ctak` 2.44 times. A `guard` whose body returns
normally got 1.72 times faster, one that raises 8.41 times, and an `async-lambda` call that doesn't
wait 4.99 times, since it uses a `guard` inside. <!-- results.md §3.3, P6.2; novelty.md §11 -->
`ctak` didn't get the 18 times of my hand-built version, and the reason was the hand-built version's
fault. R7RS says `call/cc` calls its receiver in tail position. One of `ctak`'s four `call/cc`s is
itself in tail position, and its receiver ends by calling back round to it. A region keeps a frame of
its own, so a loop through that site would grow the stack without limit. The hand version ignored
that. The compiler keeps that one site a capture, and the other three are regions.
<!-- R219 -->

The idea isn't new. Dimitrios Vardoulakis and Olin Shivers list it in 2011, among the uses of their
analysis of first-class control: a continuation that doesn't escape upward needn't have its stack
copied. Racket and Guile have `call/ec`, which lets the programmer ask for an escape-only continuation
directly. Chez Scheme's optimizer drops a `call/cc` whose receiver never uses its continuation, and in
Chez a capture is cheap anyway, because its stack is segmented. <!-- novelty.md §11;
related_work.md §4 --> What's particular here is doing it on JavaScript by reusing the return-based
unwind the compiler already had, after measuring that the throw everyone reaches for first is the
slow part.

## Tail calls and deep stacks

Scheme requires proper tail calls, and JavaScript engines, except Safari's, don't provide them,
though ES2015 requires them ([the compatibility table](https://compat-table.github.io/compat-table/es6/),
[WebKit's account](https://webkit.org/blog/6240/ecmascript-6-proper-tail-calls-in-webkit/)). V8
built them and held them back because the frames they remove are ones a debugger wants to show
([the V8 team, 2016](https://v8.dev/blog/modern-javascript)). <!-- bibliography.md: saboff2016ptc,
compattable_es6, v8team2016modern; table read 2026-12-08 --> A
compiled tail call can always be returned to a trampoline as a `TailCall` object, but that costs an
allocation and a return every time. Making every tail call a plain JavaScript call, without any limit,
was worth 1.2 to 1.4 times on six programs, and it overflowed the stack on programs whose tail calls
never return. <!-- R73 -->

A tail call is made directly while there's room on the stack, and returned to the trampoline
otherwise. "Room" is a budget of estimated stack slots. Each procedure that calls anything subtracts
its frame's size on entry (that's the `const $d = $stack.room - 21;` in `fib`) and stores what's left
before each call. A tail call then looks like this:

```javascript
if ($d > 0 && ($t3 = $t2?.[$RAW] ?? $t2)?.[$PRIM] !== undefined) { $stack.room = $d; return $t3($t1, v); } return $tailCall($t2, [$t1, v]);
```

<!-- design.md §8, regenerated at 224bf8b -->

My first version counted depth instead, adding one before each call and subtracting one after. That
cost 5 to 12% on call-heavy programs. Storing the room left and comparing with zero costs 1 to 4%.
<!-- R75 --> This idea has a history too: Schinz and Odersky bounded tail calls on the JVM with a depth
counter in 2001, Gambit-JS bounds its direct calls by polling, and js_of_ocaml makes mutual tail calls
directly up to a depth of 50. <!-- related_work.md §3 -->

The same budget solves a problem I didn't see coming. Native calls use the native stack, and V8's
default stack is not large. Early on, compiled code overflowed at about 5,900 levels of recursion for
a trivial procedure, where the interpreter managed 100,000, and since the standard library ships
compiled, `map` overflowed on a 10,000-element list. <!-- R74; design.md §7 -->

The fix reuses the capture protocol. A procedure entered with no room left doesn't run. It records
itself and its arguments as a pending call and returns `$UNWIND` (the `$flush` line near the top of
`fib`). Every compiled frame beneath it saves itself, exactly as for a capture, and the frames move
onto the interpreter's heap-allocated frame stack. The pending call then runs on an empty JavaScript
stack, and each moved frame finishes later in its twin. Now compiled `map` handles a million elements
in 0.8 s. <!-- design.md §7 -->

How big the budget should be turned out to be another wrong guess. I'd fixed it at half of V8's
default stack. Then the benchmarks ran in Firefox's engine and in a Chrome Worker, whose stacks are
much smaller, and `cpstak` ran out. Now the runtime measures the stack as it loads, which takes about
a millisecond, and gives compiled code three quarters of it. <!-- design.md §7; R190; task 170 -->

Pyret and Stopify move frames off the JavaScript stack in a similar way. The difference here is where
they go: into the frame stack of the interpreter that Scheme-JS keeps beneath its compiler. That's what
lets one continuation hold interpreted and compiled frames in any mixture, and it's why deep recursion
and `call/cc` share a single mechanism.

## The payoff: DevTools

[TODO: screenshot of DevTools paused in a compiled Scheme program, with Scheme procedure names in the
call stack and the `.scm` source in the source pane.]

With one JavaScript frame per Scheme frame, a few more pieces make those frames read as Scheme:
<!-- design.md §19 -->

- functions named for Scheme procedures, through those keyed property literals (setting `name` on a
  function afterwards makes all its properties slow to read in V8 <!-- R110 -->);
- a `sourceURL` on generated code;
- source maps carried from the reader through macro expansion and the compiler;
- the runtime ignore-listed, so stepping goes from Scheme to your page's JavaScript and back without
  wandering into the system's internals.

Frames, procedure names, source positions and stepping work, and tests drive DevTools' own front end
headless to check them. Scheme *variables* are less settled. The compiler writes the scopes part of the
source-map proposal ECMA-426 is adopting, so DevTools can show Scheme's variables by their Scheme
names. The format changed in late 2026, and the compiler follows the current draft. <!-- task 144 -->
In Chrome 157, the Scope pane shows a paused procedure's variables under their Scheme names, in the
scopes the source nests them in, but only if Chrome was started with
`--enable-features=DevToolsSourceMapScopesInSourcesPanel`. Without that, you see the generated
JavaScript's names, which the compiler keeps close to the Scheme ones. <!-- tests/devtools/stepping_tests.js -->

Some things a source map can't do at all. The compiler removes bindings, inlines primitives and boxes
variables, and no map can show a variable the optimizer took away. So while you debug, a procedure
with a breakpoint runs as its interpreted closure, with full fidelity, and the rest of the program
stays compiled. That's the idea of Hölzle, Chambers and Ungar's work on Self in 1992, applied here one
procedure at a time. A program with a breakpoint in one procedure ran in 0.15 s that way, where
switching the whole program took 1.6 s. <!-- design.md §19 -->

## The bill

**Code size.** Twins are about half the generated code: 47% of the shipped libraries' and 49% of the
compiler's, when I last measured it in October. <!-- R132 -->

**Compile time.** When the compiler runs as a tier while the program runs, generating twins was about
half of compiling, and compiling is most of a short program's first run. <!-- R167 --> So under the
tier a twin is now made only when one of its frames is first resumed, which for most procedures is
never. Programs run once, as a page runs them, got 1.06 to 1.18 times faster. Libraries shipped
precompiled and programs built ahead of time still carry every twin. <!-- design.md §5; task 143 -->

**Continuations.** A capture still makes every compiled frame beneath it save itself as an object,
where a native Scheme keeps its frames in place. On the R7RS benchmark suite's continuation programs,
Scheme-JS built ahead of time takes 7.32 times Chez Scheme's time, down from 31.7 a month earlier, most
of the latest drop from the regions above. Gambit's JavaScript backend, which is convention A on the
same engine, is slower: Scheme-JS takes 0.18 of its time, and 0.044 of Hoot's.
<!-- results.md §4.1, §4.4, §4.7; stocktake of 2026-12-07; the fourth stocktake's 31.7 is results.md §3.4.1 -->
What's left is mostly `ctak`, at 14.3 times Chez's time, for the reason above. <!-- results.md §4.7 -->

**Everything else.** On five of the other classes the same build takes 1.53 to 3.59 times Chez's
time. It takes less than Chez on floating point (0.59) and bignums (0.86), and less than Gambit's
JavaScript backend in every class. <!-- results.md §4.1 -->
The full report is [stock-2026-12-07.md](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.md), with charts in
[stock-2026-12-07.html](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.html).

## Was it worth it?

For this project, yes. I wanted Scheme that interoperates with JavaScript, runs in the browser, and can
be debugged with the tools web developers already use. Convention B gives all of that, and on V8 it
turned out faster overall than the design that gives up the debugger. The cost is concentrated in programs
that capture a lot, and in code size.

What would change my mind is WebAssembly stack switching shipping without a flag. That would give
native continuations, at the price of a boundary on every call into JavaScript and DevTools showing
WebAssembly frames instead of Scheme. <!-- considered_and_rejected.md §1.2 --> If it ships, I'll try
a few kernels and a page's interop before deciding anything.

Some problems are open. A `call/cc` in tail position whose receiver ends in a call that can't lead
back to it could be a region too, and isn't yet; I don't know how often that shape turns up outside
benchmarks, and it wouldn't help `ctak`. <!-- compiler_plan.md, task 184 --> The libraries' twins
could stay out of a page's bundle until needed, which would take it from 7,854 KB to 5,117.
<!-- results.md §5.3 --> And everything since November has been measured on V8 only: I ran the
benchmarks on SpiderMonkey and JavaScriptCore and in Firefox and Safari in late November, before
regions existed, and need to again. <!-- results.md §5.5 -->

If you want to read the code, the emitter is `src/compiler/emit.scm`, the escape analysis is
`src/compiler/escape.scm`, and the capture protocol is `src/core/interpreter/unwind.js`.
[TODO: repository URL.] [TODO: link to the announcement post.] [TODO: link to the paper, when it
exists.]
