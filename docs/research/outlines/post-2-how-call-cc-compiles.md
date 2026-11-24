# Post 2 — How Scheme-JS compiles `call/cc` to JavaScript, and keeps your debugger

**Type.** A technical deep dive, for language implementers and curious programmers.

**Length.** 3,000–4,500 words, 6–12 code blocks (Scheme and the JavaScript it compiles to), 2–4
diagrams, one table of results.

**Working titles.**
- *How Scheme-JS compiles `call/cc` to JavaScript*
- *Continuations without hiding the stack*
- *Returning instead of throwing: first-class continuations on the native JavaScript stack*

**The one thing a reader should leave with.** You can have first-class, multi-shot continuations in
JavaScript without moving the stack into an array. Each frame saves itself only when a capture unwinds
it, signalled by an ordinary return value, and resumes in a separate state-machine copy of its
procedure. Measured, that was faster than the explicit stack, not slower.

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

**Evidence:** [../related_work.md](../related_work.md) §1–§3;
[../sources/verification_continuations_and_js.md](../sources/verification_continuations_and_js.md).

### 3. Two bets, built side by side: the bake-off

**Points to make:**
- **The setup.** Before writing the real compiler, two throwaway compilers were built from one front
  end: A, the explicit stack (Gambit-JS's model); B, the native stack with sentinel unwinding. Both
  ran the same eight programs, two of them multi-shot.
- **Diagram (Sea of Nodes style):** the same 3-deep recursion under A and under B. A shows one
  JavaScript frame and an array; B shows three JavaScript frames.
- **The results.** Table: R10's eight rows. B was 17.5 times the interpreter in geometric mean, A 13.0.
  B was up to 3.3 times faster on calls; A was 1.2–1.5 times faster on capture-heavy programs. The
  stack probe showed 13 frames against 1.
- **The surprise:** I expected to trade speed for debuggability. There was no trade.
- **Why** (R13): both need re-entry machinery. A pays at every call; B pays only when something
  captures, and pays in code size (4.09 times).

**Evidence:** R10–R13; [../results.md](../results.md) §3.1; [../considered_and_rejected.md](../considered_and_rejected.md) §1.5.

### 4. One function, carried through (the heart of the post)

**Points to make:**
1. **`fib` as the fast form.** It is ordinary JavaScript, with a check after each non-tail call:
   `if ($t === $UNWIND) { R.reify(...); return $UNWIND; }`. Show 10–15 lines from
   [../design.md](../design.md) §5.
2. **`fib` as the resumable form.** The same body as `switch ($pc)`, with every call site a case. Show
   10–15 lines.
3. **A capture, step by step.** Use the `inner`/`middle`/`outer` example of
   [../design.md](../design.md) §6, as numbered steps:
   1. `call/cc` records the receiver and returns `UNWIND`.
   2. `inner` saves `{x}` and its resume point, and returns `UNWIND`.
   3. `middle` and `outer` do the same.
   4. The runtime holds the saved frames as the continuation.
   5. Invoking it calls each twin at its saved point.
4. **Why the two forms can't drift apart.** One emitter, with a mode; names allocated in the same
   order; checked by `check-temporaries!`.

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
- **Liveness decides what a frame saves.** It runs over the twin's own statements, because temporaries
  can be live across a call. Saving everything was once 57% of the generated code.

### 6. Tail calls and deep stacks

**Points to make:**
- **Tail calls.** Made directly while there is stack room, otherwise returned to a trampoline. The room
  is a budget of estimated slots, set before each call. Counting depth up and down cost 5–12%; storing
  the room costs 1–4% (R75).
- **Deep recursion reuses the capture protocol.** A procedure entered with no room records a pending
  call and returns `UNWIND`. The frames beneath move onto the interpreter's heap stack and finish there
  later.
  - Before this, compiled code overflowed at about 5,900 levels (R74).
  - Now compiled `map` handles a million elements in 0.8 s.
- **Credit.** Pyret and Stopify move frames off the stack too. The difference here: they go into the
  interpreter's own stack.

**Evidence:** [../design.md](../design.md) §7–§8.

### 7. The payoff: DevTools

**Points to make:**
- **The screenshot.**
- **What it took:** functions named for Scheme procedures; `sourceURL`; source maps from the reader
  through the expander; ignore-listing the runtime.
- **Variables:** ECMA-426's scopes proposal, behind a flag in Chrome, and the format is moving.
- **What a source map can't do.** It can't show a variable the optimizer removed, so a procedure being
  debugged runs as its interpreted closure. That is Self's idea from 1992, done here per procedure.

### 8. The bill

**Points to make:**
- **Code size.** Resumable forms are about half of the generated code (R132).
- **Compile time.** Under the tier, generating them is half of compiling (R167). The fix is to make
  them only when first needed.
- **Continuations.** 31.7 times Chez's time, because each frame saves itself. Scheme-JS takes 0.78 of
  Gambit's JavaScript backend's time.
- **Everything else.** 2.05–6.04 times Chez, and faster than Gambit-JS on every class.

**Evidence:** [../results.md](../results.md) §4, §5.

### 9. Was it worth it? (Wingo's ending)

**Points to make:**
- **The verdict.** Yes, for this project's constraints: debuggability, interop, and a JavaScript target.
- **What would change it:** WebAssembly stack switching shipping unflagged would give native
  continuations, at the price of the JavaScript boundary and DevTools showing Wasm.
- **Open problems:** twins made lazily; a closure as one function; other engines.
- **Links:** the paper (when it exists), the source (`src/compiler/emit.scm`,
  `src/core/interpreter/unwind.js`), the announcement.

---

## Before publishing

- Regenerate the code excerpts from the current compiler; they come from
  [../design.md](../design.md) §5–§6.
- The bake-off's variance is measured (20 processes, 2026-11-07); the draft quotes it.
- Draw the two diagrams.

## Claims to avoid

- "Novel" or "first". This post credits prior art generously; the paper hedges novelty.
- Comparing with Thivierge and Feeley's 2012 numbers. Use the stocktake's own Gambit→JS column.
