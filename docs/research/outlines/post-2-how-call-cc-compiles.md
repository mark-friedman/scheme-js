# Post 2: How Scheme-JS compiles `call/cc` to JavaScript, and keeps your debugger

**Type.** A long technical post, for language implementers and curious programmers.

**Length.** 4,000 to 5,500 words, 8 to 14 code blocks (Scheme and the JavaScript it compiles to), 2
to 4 diagrams, two tables.

**Working titles.**
- *How Scheme-JS compiles `call/cc` to JavaScript*
- *Continuations without hiding the stack*
- *Returning instead of throwing: first-class continuations on the native JavaScript stack*

**The one thing a reader should leave with.** You can have first-class, multi-shot continuations in
JavaScript without moving the stack into an array. Each frame saves itself only when a capture unwinds
it, signalled by an ordinary return value, and resumes in a separate state-machine copy of its
procedure. Measured, that was faster than the explicit stack, not slower. And a continuation used only
to escape needn't save anything: the same return carries the jump.

**Modelled on:**
- **Andy Wingo's "cps in hoot" (2024)** for the arc: the problem, then a tour of the design space with
  named prior art, then one small function carried through, then costs, open problems, and a "was it
  worth it?" verdict.
- **Wingo's "a world to win" (2023)** for walking a mechanism in numbered steps.
- **V8's "Land ahoy: leaving the Sea of Nodes" (2025)** for side-by-side diagrams of the same program
  under both designs, and for respect toward the design not chosen.
- **Bob Nystrom's "What Color is Your Function?" (2015)** as the bridge for readers who are not
  Schemers: JavaScript cannot capture its stack, which is why async "colours" functions.

Wingo had no numbers for his choice. This post has a bake-off, so use it.

---

## Beats

### 1. The problem, in one paragraph and one example

**Points to make:**
- **What `call/cc` asks for.** "The rest of the computation" as a value you can call later, more than
  once. Show a ten-line Scheme example that re-enters a continuation (a generator or a backtracking
  search).
- **What JavaScript lacks.** No way for a program to read or reinstate its own stack.
  - Nystrom's framing: async/await exists because JavaScript can't suspend a stack. Languages that can
    reify the stack don't need it.
- **The constraint that makes it hard:** I wanted to keep the browser's debugger. A source map can
  relabel frames, but cannot invent ones that are not on the JavaScript stack.

**Evidence:** [../sources/transcript_harvest.md](../sources/transcript_harvest.md), *The founding prompt*,
for the four constraints; R11.

### 2. The design space (a table, then a paragraph each)

| approach | ordinary call | capture | stack in the debugger | examples |
|---|---|---|---|---|
| CPS everywhere | allocates a continuation | free | no | Spock (Cheney on the M.T.A.) |
| Explicit frame stack in an array | array traffic on every call and variable | copy frames not yet captured | no, 1 frame | Gambit-JS (Thivierge and Feeley 2012), Whalesong |
| Exceptions to unwind lazily | try/catch per call | throw, catch, rethrow per frame | yes | Scheme2Js (Loitsch 2007); Pettyjohn et al. on the CLR |
| A flag tested after each call, restore inside each function | a test per call | return per frame | yes | Stopify (2018) |
| WebAssembly with an explicit stack | Wasm calls | slice the stack | no | Guile Hoot (tailify) |

**Points to make:**
- **Name the prior art,** and what each was right about.
- **Pettyjohn et al. (2005) made the debugger argument first:** keep the native stack so tools can see
  it.
- **Marshall (2009) removed its weakness:** don't throw, return a sentinel. A throw cost about 3,800
  times a return on the CLR.
- **Loitsch (2007) had proposed both the sentinel (in a footnote) and separate restore code** before
  either was built. Saying so up front is both honest and good for credibility.

**Evidence:** [../related_work.md](../related_work.md) §1 to §3;
[../sources/verification_continuations_and_js.md](../sources/verification_continuations_and_js.md).

### 3. Two bets, built side by side: the bake-off

**Points to make:**
- **The setup.** Before writing the real compiler, two throwaway compilers were built from one front
  end: A, the explicit stack (Gambit-JS's model); B, the native stack with sentinel unwinding. Both
  ran the same eight programs, two of them multi-shot.
- **Diagram (Sea of Nodes style):** the same 3-deep recursion under A and under B. A shows one
  JavaScript frame and an array; B shows three JavaScript frames.
- **The results.** Table: R10's eight rows. B was 17.7 times the interpreter in geometric mean, A 13.0
  (medians of 20 processes, 2026-11-07). B was up to 3.2 times faster on calls; A was 1.2 to 1.5 times faster on capture-heavy programs. The
  stack probe showed 13 frames against 1.
- **The surprise:** I expected to trade speed for debuggability. There was no trade.
- **Why** (R13): both need re-entry machinery. A pays at every call; B pays only when something
  captures, and pays in code size (4.09 times).

**Evidence:** R10 to R13; [../results.md](../results.md) §3.1; [../considered_and_rejected.md](../considered_and_rejected.md) §1.5.

### 4. One function, carried through (the heart of the post)

**Points to make:**
1. **`fib` as the fast form.** It is ordinary JavaScript, with the global read through its cell
   (`(C2.v ?? G2())`) and one line after each non-tail call. Show the excerpt of
   [../design.md](../design.md) §5, with `/* … */` cuts.
2. **The line after every call.** `if ($stack.unsettled) { $t5 = $settle($t5, $d); if ($t5 === $UNWIND)
   { R.reify(...); return $UNWIND; } }`: one boolean read, standing for both a pending tail call and an
   unwind. Before P5.3 each site tested the value twice; the unsound ceiling of removing both was
   1.107x over 27 programs, the boolean got 1.074x and code 2.7 to 3.7% smaller (R215). Close to
   Stopify's flag; here it sits beside the sentinel.
3. **`fib` as the resumable form.** The same body as `switch ($pc)`, its resume points first, numbered
   as the fast form numbered its call sites. Show the §5 excerpt.
4. **A capture, step by step.** Use the `inner`/`middle`/`outer` example of
   [../design.md](../design.md) §6. `middle` and `outer` are copied into the top-level form (P5.2),
   so show `inner` and the top-level form's call to it, then numbered steps:
   1. `R.capture` records the receiver.
   2. `inner` saves `{x}` and its resume point, and returns `$UNWIND`, setting the boolean.
   3. The top-level form sees the boolean, saves itself, and returns `$UNWIND`.
   4. The runtime holds the saved frames as the continuation, and calls the receiver with it.
   5. Delivering a value calls each twin at its saved point, innermost first.
5. **Why the two forms can't drift apart.** One emitter, with a mode; names allocated in the same
   order; checked by `check-temporaries!`. The fast form is generated first and the twin resumes at
   its sites (task 143).

**Diagram:** the frames saving themselves as the unwind passes up the stack, then being re-entered
through their twins.

**Reasoning.** Wingo's best posts carry one small function through the whole mechanism. Readers learn
the protocol from the generated code.

### 5. Getting multi-shot right

**Points to make:**
- **Saved frames are never changed,** so a continuation invoked twice finds them as they were saved.
- **Assigned variables are boxed.** The story: the `threads` benchmark returned 0 instead of 4,000 until
  they were, because a re-entered procedure restores its locals into fresh bindings (R14). Credit
  Marshall's step 1, not Pettyjohn ([../bibliography.md](../bibliography.md), correction 3).
- **Liveness decides what a frame saves.** It runs over the emitted statements, because temporaries
  the IR never names can be live across a call. Saving everything was once 57% of the generated code.

### 6. Most continuations only escape (new since the first draft)

**Points to make:**
- **How common.** 98% of the procedures once declined for a control form were declined at `call/cc`;
  every `guard` is `call/cc` around `with-exception-handler` (design §6, §31).
- **Why not `throw`.** Measured by hand on `fibc` first: 8x slower (3.76 s against 0.47 s). A throw
  caught one frame up cost 840 ns, then 4,280 ns after 200,000 throws; plain JavaScript showed the
  same step. Escaping by return instead: 14x on `fibc`, 18x on `ctak` by hand (R217).
- **What becomes a region.** `k` only called or passed to the program's own procedures that only call
  it, every lambda that sees it running before the `call/cc` returns. Show `first-negative` and the
  two excerpts of [../design.md](../design.md) §31 (`R.callWithEscape`, and `return_` called like any
  procedure).
- **The mechanism.** A token; the escape leaves `dynamic-wind`s, restores handlers, sets the boolean
  and returns `$UNWIND`; frames in between return it and save nothing; `callWithEscape` matches the
  token. A region off the stack (after a capture or a move to the heap) is saved as a frame of its
  own; plain JavaScript in between is thrown past.
- **Results.** Built ahead, `fibc` 9.84x, `ctak` 2.44x; `guard` returning 1.72x, raising 8.41x;
  `async-lambda` 4.99x.
- **`ctak`'s fourth site.** A `call/cc` in tail position whose receiver ends in a call stays a
  capture, because a region keeps a frame and R7RS needs the stack not to grow (R219).
- **Credit.** Vardoulakis and Shivers (2011) list it; Racket and Guile's `call/ec`; Chez's optimizer
  and its segmented stack. What's particular here is reusing the return-based unwind on JavaScript.

**Evidence:** [../design.md](../design.md) §31; R217, R219; [../results.md](../results.md) §3.3 (P6.2);
[../novelty.md](../novelty.md) §11; [../related_work.md](../related_work.md) §4.

### 7. Tail calls and deep stacks

**Points to make:**
- **Tail calls.** Made directly while there is stack room, otherwise returned to a trampoline. The room
  is a budget of estimated slots, set before each call. Counting depth up and down cost 5 to 12%;
  storing the room costs 1 to 4% (R75). Show the tail-call line of design §8.
- **Deep recursion reuses the capture protocol.** A procedure entered with no room records a pending
  call and returns `UNWIND`. The frames beneath move onto the interpreter's heap stack and finish there
  later.
  - Before this, compiled code overflowed at about 5,900 levels (R74).
  - Now compiled `map` handles a million elements in 0.8 s.
- **The budget is measured.** Fixed at half of V8's default stack, it ran out on SpiderMonkey and in a
  Chrome Worker (`cpstak`); now three quarters of what the stack holds, measured at load in about a
  millisecond (task 170, R190).
- **Credit.** Pyret and Stopify move frames off the stack too. The difference here: they go into the
  interpreter's own stack.

**Evidence:** [../design.md](../design.md) §7, §8.

### 8. The payoff: DevTools

**Points to make:**
- **The screenshot.**
- **What it took:** functions named for Scheme procedures; `sourceURL`; source maps from the reader
  through the expander; ignore-listing the runtime.
- **Variables:** ECMA-426's scopes proposal, behind a flag in Chrome, and the format is moving.
- **What a source map can't do.** It can't show a variable the optimizer removed, so a procedure being
  debugged runs as its interpreted closure. That is Self's idea from 1992, done here per procedure.

### 9. The bill

**Points to make:**
- **Code size.** Resumable forms are about half of the generated code (R132, October).
- **Compile time.** Under the tier, generating them was half of compiling (R167). Since task 143 the
  tier makes a twin only when a frame is first resumed: programs run once 1.06 to 1.18x faster.
  Shipped libraries and builds ahead of time still carry every twin.
- **Continuations.** 7.32 times Chez's time built ahead, down from 31.7 at the fourth stocktake;
  Scheme-JS takes 0.18 of Gambit's JavaScript backend's time and 0.044 of Hoot's. What's left is
  mostly `ctak`, 14.3.
- **Everything else.** 1.53 to 3.59 times Chez on five classes, less than Chez on floats (0.59) and
  bignums (0.86), and faster than Gambit-JS on every class. Link `stock-2026-12-07`.

**Evidence:** [../results.md](../results.md) §3.4.1, §4.1, §4.7, §5; [../design.md](../design.md) §5.

### 10. Was it worth it? (Wingo's ending)

**Points to make:**
- **The verdict.** Yes, for this project's constraints: debuggability, interop, and a JavaScript target.
- **What would change it:** WebAssembly stack switching shipping unflagged would give native
  continuations, at the price of the JavaScript boundary and DevTools showing Wasm.
- **Open problems:** a `call/cc` in tail position whose tail callee can't lead back (task 184; not
  `ctak`); the libraries' twins out of a page's bundle (7,854 KB to 5,117, results §5.3); other
  engines, last measured in late November, before regions.
- **Links:** the paper (when it exists), the source (`src/compiler/emit.scm`,
  `src/compiler/escape.scm`, `src/core/interpreter/unwind.js`), the announcement.

---

## Before publishing

- The code excerpts are design §5, §6, §8 and §31's, generated at `224bf8b`; regenerate if the
  compiler moves before publishing.
- The bake-off's variance is measured (20 processes, 2026-11-07); the draft quotes it.
- Draw the two diagrams.

## Claims to avoid

- "Novel" or "first". This post credits prior art generously; the paper hedges novelty.
- Comparing with Thivierge and Feeley's 2012 numbers. Use the stocktake's own Gambit→JS column.
