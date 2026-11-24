# Where the compiler stands, 2026-10-18

Asked by the user after the third stocktake: whether the compiler, the evaluator and the interpreter are
at or near a new local maximum, and whether approaches not yet considered could move them. The figures
are the third stocktake's (`r7rs_benchmark_results.md`, *Taking stock, 2026-10-17*) unless named
otherwise; the research is cited at the end.

## Where it stands

Built ahead of time, against the native compilers, by class (ours over theirs; above 1, ours is
slower):

| class | Chez | Racket | Gambit's C | plain JavaScript |
|---|---|---|---|---|
| call | 5.26x | 4.20x | 4.39x | 1.15x |
| fixnum | 2.54x | 2.25x | 2.02x | 1.77x |
| bignum | 0.90x | 0.76x | 0.56x | |
| flonum | 2.05x | 1.72x | 2.18x | 1.62x |
| list | 6.07x | 3.71x | 4.05x | |
| vector | 3.45x | 2.08x | 1.42x | |
| string | 3.48x | 1.37x | 3.51x | |
| continuation | 33.8x | 7.93x | 9.62x | |

Faster than Gambit's JavaScript in every class. The tier, what a program gets by default, is within 10%
of compiling up front but on lists and continuations, and up front within 10% of built ahead of time but
on continuations (1.25x). Interpreted, a program takes 0.4-0.7 times BiwaScheme's time, 2.3-12 times
Gambit's interpreter's and 4.5-60 times Petite Chez's.

## Is it a local maximum?

For the code generator, within its design -- each procedure a JavaScript function on the native stack
with a raw entry beside it, captures by cooperative unwinding, globals read through cells, every test a
safe program needs kept -- yes, nearly.

- **The closed world's ceiling is mostly taken.** Task 115 measured what a closed world could give at
  most, switch by switch, unsound switches included: 1.31x over fifteen programs, 1.45x with the
  arithmetic's tests gone too (R153). Since then the primitive guards went (126, 123), self tail calls
  loop in-process (133) and small-integer sums are typed by V8 (124). On the ceiling's programs, what is
  left of it is 1.1-1.4x: `fib` has gained 1.20x of 1.73, `tak` 1.28x of 1.76, `earley` 1.14x of 1.56,
  `nboyer` 1.16x of 1.28, `deriv` 1.08x of 1.25. And that remainder includes switches that are unsound:
  no stack room, no check for a capture.
- **Every other lever measured is small.** A known global callee called directly 1.00-1.03x (R153);
  V8 allowed to inline our procedures +1.5% to -12% (R154); a pair of two fields rather than three,
  measured today, 1-3% on `nboyer` and level elsewhere; the libraries' feedback cleared 1% (R163).
- **Chez is still 3-11x faster where the ceiling is spent.** `deriv` 10.7x, `nboyer` 4.9x, `earley` 4.6x,
  `fib` 3.0x. Profiled built ahead of time, those programs spend 60-80% of their time in their own
  compiled code and 4-11% collecting garbage: the distance is spread over every call's protocol -- the
  callee read from a cell or a box, tested to be a procedure, its raw entry looked up, the stack's room
  set, and after the call the checks for a pending tail call and a capture -- and every allocation, none
  of it alone worth much, which is what a local maximum looks like.

What is known and not yet done is the distance between code the compiler already makes and the
configurations a user gets: 137, the libraries' procedures made three times in-process (the corpus 20%
faster, the list class 1.05x under the tier, with one per program); 135, `fibc`, `ctak` and `puzzle`
1.27-1.50 times their built time under the tier; 134, `compiler` 2.55 times up front's under the tier;
136, `sum`'s loop 1.8 times slower in the runtime than alone.

The interpreter is a different case: nothing has been spent on it since the compiler started, and task
125, a faster evaluator, waits on evidence that interpreted time matters.

## Approaches not considered before

**A. Calls to known local procedures.** `earley` spends 62% of its time in `deriv-trees`, whose calls are
to procedures defined inside the same procedure and never assigned after: each call reads the callee
from a box (`conf_set_get[0]`), tests it is a procedure, looks up its raw entry, and checks after for a
tail call and a capture, as for a callee that could be anything. R153's `known` switch measured globals
alone. A ceiling for local known calls -- the callee's raw function called directly, unboxed where it is
never assigned -- is a day's measurement, and `earley`, `peval`, `nboyer` and the compiler are shaped so.

**B. A closure as one function.** Making a closure costs 15 ns compiled (`run_codegen.js`, `closures`)
where plain JavaScript's costs a few: every compiled procedure is two functions, the one Scheme holds,
which faces JavaScript, and its raw entry. Functional code pays it at every `lambda` it makes -- `deriv`,
10.7 times Chez's time, makes one for each `map` it calls. The split was made for interop's correctness:
JavaScript calling the raw entry got Scheme's representation and was wrong. The JavaScript-facing
function could be made only when a procedure crosses into JavaScript, and kept on the raw one so its
identity holds, leaving a closure that stays in Scheme one function. It is a change to the value
representation, which may be JavaScript; an unsound prototype on `deriv` and `peval` would bound it first.

**C. Lazy basic block versioning** (Chevalier-Boisvert and Feeley, ECOOP 2015 and 2016; Saleil and Feeley
for Scheme, 2014-2015; Melançon, Feeley and Serrano's static form, ECOOP 2024): code specialized, block by
block, to the types it meets, which removes most type tests -- 94% of them in their JavaScript work.
V8 already does this for us once our tests are of a form it can type: 124 found the arithmetic's tests
cost little then, and `sum` with no test at all gained 1.09x where the 32-bit test gained 1.28x. Not
worth its machinery on V8; noted because it is the standard answer to type tests.

**D. A WebAssembly backend.** WebAssembly now has a garbage collector and tail calls in every major
browser; stack switching, which would make continuations native, is at phase 3, behind a flag in Chrome
148 and in Node's canaries; JavaScript Promise Integration shipped in Chrome 137 and Node 25.
Guile's Hoot compiles Scheme so, with an explicit stack and a `tailify` pass for continuations until
stack switching ships, at a cost in time and space. It would reach the continuation class, 34 times
Chez's time here, where nothing on JavaScript can; and it would cost a second backend, a boundary
crossed at every call into JavaScript, which is this project's first constraint, and DevTools showing
WebAssembly where it now shows Scheme. Not before stack switching ships unflagged; then a spike on a
few kernels and a page's interop.

**E. Continuations by generators or instrumentation** (Stopify, PLDI 2018; Loitsch's exceptional
continuations, 2007; Thivierge and Feeley, 2012): every procedure made resumable on every call, where
ours pays only at a capture. Slower on the calls that matter; not an improvement.

*Annotated 2026-11-06:* the description fits generators and CPS, which Stopify itself measured slower
than its default, but not Stopify's default or Loitsch's.
- Both capture lazily on the native stack, as convention B does, with restore code inside each
  function's one body.
- Loitsch proposed B's returned sentinel and its separate resumable form in 2007.
- Thivierge and Feeley is convention A.

The recommendation stands; the grouping does not (findings R168).

**F. The evaluator compiled to closures, or self-specializing** (Feeley and Lapalme, *Using closures for
code generation*, 1987; Würthinger et al.'s self-optimizing AST interpreters, 2012): the interpreter turned
into JavaScript closures once, or its nodes rewriting themselves to the types they meet. This is task 125,
waiting on evidence; the evidence is how much time real programs spend interpreted -- cold code before
the tier compiles, the REPL, and the REPL's debugger, which pauses only in interpreted code. Measuring
that share on `run_tier.js`'s corpus and page sets is the step before.

**G. Start-up from a snapshot.** Node can start from a heap snapshot (`--build-snapshot`,
`--snapshot-blob`), the system's libraries already restored; for a single bundled script, not yet ES
modules. With the compile cache now on, a one-line program starts in 0.255 s; a snapshot might take it
below 0.1. Only if the CLI's start-up comes to matter; a page's repeat visits get V8's code cache anyway.

## What to do next, in order

1. **The distance between what we generate and what users get**: decide 137's remedy, then 135, 136, 134.
   Each is measured, and together they are worth up to 1.5x on programs a user runs by default.
2. **A's ceiling, then B's**: each a day's unsound prototype on the programs farthest from Chez, so that
   the next hill is chosen by measurement, as the closed world was.
3. **F's evidence**: the share of time spent interpreted, before deciding 125.
4. **D**: watch stack switching; a spike when it ships unflagged.

C, E and G are not recommended now.

## Sources

- Chevalier-Boisvert and Feeley, *Interprocedural Type Specialization of JavaScript Programs Without Type
  Analysis* (ECOOP 2016): https://arxiv.org/pdf/1511.02956
  *Annotated 2026-11-06:* that link is a 10-page preprint submitted to CGO 2016. The ECOOP 2016 paper
  is LIPIcs 56, 7:1-7:24, doi:10.4230/LIPIcs.ECOOP.2016.7. Both report 94.3%.
- Saleil and Feeley, basic block versioning for Scheme (Scheme Workshop 2015):
  https://www.schemeworkshop.org/2015/sfpw4-2015-saleil-feeley.pdf
- Melançon, Feeley and Serrano, *Static Basic Block Versioning* (ECOOP 2024):
  https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.ECOOP.2024.28
- Baxter et al., *Putting in All the Stops: Execution Control for JavaScript* (PLDI 2018):
  https://people.cs.umass.edu/~arjun/main/papers/2018-baxter-stopify.html
- Loitsch, *Exceptional Continuations in JavaScript* (Scheme Workshop 2007):
  https://www.schemeworkshop.org/2007/procPaper4.pdf
- Thivierge and Feeley, on compiling tail calls and continuations to JavaScript (Scheme Workshop 2012):
  https://www.schemeworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf
  *Annotated 2026-11-06:* the title is *Efficient Compilation of Tail Calls and Continuations to
  JavaScript*, pp. 47-57, doi:10.1145/2661103.2661108.
- Würthinger et al., *Self-optimizing AST interpreters* (SPLASH 2012), via the Truffle DSL paper:
  https://lafo.ssw.uni-linz.ac.at/pub/papers/2014_GPCE_TruffleDSL.pdf
  *Annotated 2026-11-06:* published at DLS 2012 (the 8th Symposium on Dynamic Languages, co-located
  with SPLASH), pp. 73-82, doi:10.1145/2384577.2384587.
- Feeley and Lapalme, *Using closures for code generation* (Computer Languages 12(1), 1987):
  https://ftp.math.utah.edu/pub/tex/bib/idx/complngs/12/1/47_66.html
- Guile Hoot's status, on continuations and stack switching:
  https://files.spritely.institute/docs/guile-hoot/0.8.0/Status.html
- js_of_ocaml and wasm_of_ocaml on effect handlers, JSPI and stack switching:
  https://ocaml.org/p/js_of_ocaml/6.4.1/doc/effects.html
- V8's closure counting for function context specialization:
  https://codereview.chromium.org/2680313002
- Node.js startup snapshots: https://nodejs.org/en/blog/release/v18.8.0
