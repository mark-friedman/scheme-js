# Related work, and where Scheme-JS differs

How Scheme-JS's compiler compares with the prior systems nearest to it, element by element. This
is the evidence behind any claim in [novelty.md](novelty.md).

**How it was gathered.** The descriptions of other systems come from reading their papers and
documentation on 2026-11-06. Six papers were read in full: Pettyjohn et al., Marshall's preprint,
Loitsch 2007, Thivierge and Feeley, Stopify, and Whalesong. Section and page pointers are given so
each can be checked. Citation keys are those of [references.bib](references.bib). The descriptions of
Scheme-JS are from its code ([design.md](design.md)) and its measurements ([results.md](results.md)).

Where a system's behaviour could not be confirmed from its sources, this file says "unconfirmed".

**Snapshot.** Brought to HEAD `224bf8b`, 2026-12-08. §1–§5 were written from the reading of
2026-11-06, and the measurements in them are from the fourth stocktake (2026-11-07). The updates of
2026-12-08, each marked where it is made, bring in:

- the fifth to ninth stocktakes (2026-11-24 to 2026-12-07; the ninth at `d2f8d86`), which added Hoot,
  the faithful plain-JavaScript translations, and the SpiderMonkey and JavaScriptCore engines;
- the prior work for the techniques of the optimizer arc of 2026-12-03 to 2026-12-07 (§4, *The
  optimizer arc's techniques*).

Figures from different stocktakes are not comparable unless the text says so.

---

## 1. The comparison at a glance

| system | continuations | multi-shot | tail calls | JS stack shows the source's frames | a source procedure is a plain JS function | compiler self-hosted | interpreter beneath | numeric tower |
|---|---|---|---|---|---|---|---|---|
| **Scheme-JS** (2026) | native stack; lazy capture by a **returned sentinel** through every compiled frame, which a call site detects by testing **one boolean** (since 2026-12-06); re-entry through a **separate resumable state machine** per procedure; continuation shared with the interpreter's frames; a `call/cc` used only to escape is compiled as a **region**, with no capture (since 2026-12-06) | yes | trampoline, made **directly while there is stack room** | **yes**, one live Scheme frame per JS frame; source maps with scopes | yes | yes (Scheme, compiled by itself) | **yes, permanent**; the compiler is a tier; deep frames **move to the interpreter's heap stack** | full R7RS |
| Gambit-JS (Thivierge and Feeley 2012) `thivierge2012efficient` | explicit stack in a JS array; heapify on capture, underflow on return | yes | trampoline over one function per basic block; branch-destination calls bounded by polling | no | no (parameterless, through GVM registers) | yes | Gambit's interpreter shares the GVM representation (for JS, unconfirmed) | full |
| Scheme2Js (Loitsch 2007) `loitsch2007exceptional` | native stack; lazy capture by **exceptions**; restore by a global flag and switch-based jumps inside **one instrumented body** | yes (`call/cc`) | trampolines (proper tail calls per Loitsch and Serrano) | yes | yes (no arity checks) | yes (in Bigloo, on the server) | no | JS numbers only |
| Spock (Winkelmann) `winkelmann_spock` | CPS + Cheney on the M.T.A. | yes, except captures over the top level | all calls are tail calls after CPS | no | no (a continuation argument first) | runs inside CHICKEN | no | JS floats |
| Whalesong (Yoo and Krishnamurthi 2013) `yoo2013whalesong` | explicit VM control stack; delimited continuations by slicing it | yes | trampoline; a counter throws back to it | no (Racket-level traces from continuation marks) | no (explicit coercion) | no (Racket's compiler on a server) | no | full |
| Stopify (Baxter et al. 2018) `baxter2018stopify` | native stack; lazy **checked-return** capture (a global mode flag tested after each call), or exceptions, or an eager shadow stack; restore branches inside **one body** | unstated | preserved (not instrumented); trampolines where needed | yes, with source maps; breakpoints and stepping | yes (signatures unchanged) | n/a (instruments other compilers' JS) | no | n/a |
| Guile Hoot (Spritely) `hoot` | WebAssembly; the **tailify** pass and an explicit stack until stack switching ships | Guile's delimited continuations (Hoot's: unconfirmed) | Wasm `return_call` | no (Wasm frames) | no (`procedure->external` wraps) | yes (Guile) | an interpreter in the runtime | runs all 52 canonical programs; bignums are JavaScript `BigInt`s, reached by a call out of WebAssembly for each operation ([../r7rs_benchmark_results.md](../r7rs_benchmark_results.md), 2026-11-25) |
| BiwaScheme `biwascheme` | VM after Dybvig's stack-based model; `call/cc` copies the stack | yes | VM stack shifting | no | no | no (written in JS) | it is an interpreter | no bignums; partial rationals |
| LIPS `lips` | an interpreter; re-entrant `call/cc` since 1.0.0-beta.22 | yes, per its docs | TCO since 1.0.0-beta.22 | no | interop-first | no | it is an interpreter | unconfirmed |
| js_of_ocaml `vouillon2014jsoo` | direct style; OCaml 5 effects by selective CPS, or by **double translation** (a direct and a CPS version of each function) | one-shot (effects) | self tail calls as loops; direct mutual tail calls up to a depth of 50, then a trampoline | **yes**, with source maps | yes | yes (OCaml) | no | OCaml's |

**Performance as published.**

- **Thivierge and Feeley.** On V8, Gambit-JS ran 1.1–95.9 times faster than Scheme2Js and 2.9–6.8
  times faster than Spock (§5.4, Table 1).
- **Whalesong.** Within 50–100 times Racket (§6.4).
- **Stopify.** Its checked-return strategy measured CPS about 3 times and generators about 2 times
  slower than itself (§3). Median slowdowns on instrumented compilers' output ranged from 1.3 times
  (Octane) to 41 times (Kraken) (§6).
- **Hoot.** No published benchmarks found. It has been a column of the stocktake since 2026-11-24.
- **Scheme-JS** (stocktake of 2026-11-07, built ahead of time; [results.md](results.md) §3.4):
  - against Gambit's own JavaScript backend, 0.015–0.78 of its time in every class;
  - against Chez, 2.05–6.04 times its time on calls, small integers, floats, lists, vectors and strings;
  - 31.7 times Chez on continuations.

  These are different suites on different machines and years, so set them beside the published
  figures only with that caveat.
- **Scheme-JS at the ninth stocktake** (2026-12-07, `d2f8d86`, built ahead, canonical programs, ours
  over theirs by class; [../r7rs_benchmark_results.md](../r7rs_benchmark_results.md)). *Added
  2026-12-08.*

  | class | Gambit-JS | Hoot | plain JS | Chez | Racket CS | Gambit-C |
  |---|---|---|---|---|---|---|
  | call | 0.40 | 0.28 | 1.57 | 3.59 | 2.91 | 2.96 |
  | fixnum | 0.14 | 0.23 | 1.63 | 1.56 | 1.38 | 1.56 |
  | bignum | 0.014 | 0.0084 | 1.43 | 0.86 | 0.72 | 0.64 |
  | flonum | 0.048 | 0.17 | 2.63 | 0.59 | 0.49 | 0.66 |
  | list | 0.17 | 0.15 | 2.54 | 3.58 | 2.19 | 2.81 |
  | vector | 0.12 | 0.17 | 1.88 | 2.55 | 1.54 | 1.11 |
  | string | 0.066 | 0.013 | 2.70 | 1.53 | 0.59 | 1.64 |
  | continuation | 0.18 | 0.044 | — | 7.32 | 1.72 | 2.40 |

  - **Gambit-JS.** Between the fourth and fifth stocktakes it moved from 4.9.5 to 4.9.8, with its
    SRFIs linked as Gambit builds them, so the ratios against it do not compare across that change.
  - **Hoot.** It is faster on one program only, `cpstak`: 0.39 ms against our 1.24.
  - **Plain JS.** This column is the faithful plain-JavaScript translations of 44 programs
    (`benchmarks/r7rs/plain_js/README.md`), measured within the stocktake for the first time. It does
    not compare with the fourth stocktake's seven hand-written kernels, which the translations
    outrun by 1.30–1.74 times on the programs they share.
- **Other engines** (2026-11-24 and 2026-11-29; [../r7rs_benchmark_results.md](../r7rs_benchmark_results.md),
  *On three engines, 2026-11-24* and *2026-11-29*). *Added 2026-12-08.*
  - **Gambit-JS.** Ours built ahead was faster than Gambit-JS in every class on V8, and in every class
    but continuations on SpiderMonkey and JavaScriptCore.
  - **Hoot.** Ours was faster in every class on all three engines.
  - **Off V8.** Ours compiled loses more on SpiderMonkey than Gambit-JS does, so part of our speed
    on V8 is V8's. Our interpreter runs about twice as fast on JavaScriptCore as on V8.

---

## 2. The systems one by one

### Pettyjohn, Clements, Marshall, Krishnamurthi and Felleisen 2005 — `pettyjohn2005continuations`

- **What it is.** A source translation into a language with continuation marks: A-normal form,
  fragmentation, defunctionalization (§3). Assignment conversion, which the project's R14 attributes to
  this paper, is not in it; it is the first of Marshall's steps. It has two realizations: PLT's
  web server, and a CLR prototype in which a try/catch around each non-tail call stands in for marks
  and a thrown exception reifies the stack as it unwinds (§4.2, Figs. 13–14).
  - Capture is lazy.
  - Re-entry runs per-call-site fragment objects, separate from the normal body.
  - It reports no performance measurements.
- **Its motivation is the one Scheme-JS later acted on.** Sections 1 and 6 argue that keeping the
  control stack on the heap hides it from steppers, debuggers, profilers and security managers. That
  is the argument convention B's bake-off measured against convention A (R11), 21 years later.
- **Where Scheme-JS differs:**
  - a returned sentinel instead of an exception (from Marshall);
  - one state-machine resumable copy per procedure instead of per-call-site fragments;
  - no A-normal form or continuation marks; the compiler lowers a normalized tree (R16);
  - deep frames move to an interpreter's heap stack;
  - the compiler runs as a tier over that interpreter.

### Marshall 2009 — `marshall2009unexceptional`

Published as "An Unexceptional Implementation of *First-Class* Continuations", ILC 2009, pp. 36–40.
The project's PDF is a February 2009 preprint with the shorter title.

- **What it is.** Pettyjohn et al.'s lazy unwinding with the exception replaced by a distinguished
  return value (`UnwindStack`), tested by every call site after its per-call-site trampoline loop. It
  is built in a C# reimplementation of MIT Scheme's interpreter, so the frames reified are the
  interpreter's (§4).
  - The preprint calls the change "not novel (and rather obvious)" (§2).
  - A throw on CLR 2.0 measured 3,837 times a return (preprint, Appendix B).
  - The C# interpreter matched or beat MIT Scheme's C interpreter: `nboyer` 3.928 s against 5.100;
    `earley` 0.414 against 0.391. Common Larceny, with heap continuations, was 4.7 and 5.7 times
    slower than the C# interpreter (Tables 1–2).
- **Where Scheme-JS differs:**
  - the sentinel protocol is applied to **compiled** JavaScript procedures, not interpreter nodes;
  - re-entry is through generated resumable code, not interpreter frame objects;
  - deep frames migrate, which Marshall's design does not do.
- **The rewind protocol** (re-entering a captured continuation) is not in the 2009 paper. It is
  described in Marshall's 2025 blog post (`marshall2025method`), which the post itself says was written
  with an AI's help. See [bibliography.md](bibliography.md).

### Loitsch 2007 (Scheme2Js) — `loitsch2007exceptional`

- **What it is.** Exception-based, lazy capture on the native stack (§2.2, Fig. 4): a try/catch
  around each unsafe call, an index variable recording the position, frames pushed onto the exception
  as it propagates.
  - **Restore** (§2.3, Fig. 5): a global flag makes each function, on entry, restore its locals and
    jump through a switch to the saved call. The same instrumented body serves normal running and
    restoring.
  - **Escaping mutable variables** are boxed for `call/cc` (§3).
  - **DOM callbacks** work by installing the handler on demand (§5).
  - **Cost:** instrumentation with no capture costs up to 4.1 times (§6, Fig. 15). Thivierge and
    Feeley measured Scheme2Js 18.5–95.9 times slower than Gambit-JS with `call/cc` on, because each
    capture and each invocation copies and restores the whole stack.
- **Two anticipations of convention B in this paper:**
  1. **The returned sentinel.** Footnote 3 (p. 38) says the exception is not essential: a special
     return value could trigger the saving instead, and might be faster. That is two years before
     Marshall's paper.
  2. **The resumable twin.** Section 4.3 proposes a version of each function without restoration
     code for normal running, keeping the full version for restoring. Initial tests on `tak` ran
     about twice as fast, but it was not implemented because of code growth.
- **Where Scheme-JS differs:**
  - it uses the sentinel Loitsch suggested;
  - it builds the twin Loitsch proposed, as a whole-procedure state machine, and pays the code growth
    he feared: 4.09 times in the bake-off (R12), about half the generated code now (R132);
  - it adds deep-stack migration and tiering;
  - its numbers are a full tower where Scheme2Js's are JavaScript's.

### Thivierge and Feeley 2012 (Gambit-JS) — `thivierge2012efficient`

- **What it is.** Gambit's virtual machine code translated to parameterless JavaScript functions, one
  per basic block, under a trampoline.
  - **Variables** live in an explicit stack in a JavaScript array.
  - **Capture** heapifies the frames not yet captured, so its cost doesn't grow with depth. An
    `underflow` return address copies one heap frame back at a time (§3–4; the incremental
    stack/heap strategy of Clinger, Hartheimer and Ost, `clinger1999strategies`).
  - **Optimizations** (§3.4): branch-destination calls, with stack growth bounded by periodic polls,
    and intermittent polling.
- **Its role in Scheme-JS.** It is convention A, my first recommendation on 2026-09-18, built as a
  prototype and beaten in the bake-off. Convention B was 17.5 times the interpreter in geometric mean,
  against A's 13.0 (R10). The JavaScript stack showed 13 Scheme frames under B and 1 under A (R11). A
  won on three of four capture-heavy programs by 1.2–1.5 times.
- **Prior art for a convention-B element.** Its branch-destination call bounded by polling is prior
  art for B's tail call made directly while there is stack room.
- **Where Scheme-JS differs:**
  - B pays at capture (an unwind, then re-entry through resumable forms) and when deep (migration),
    not on every variable access and call;
  - its JavaScript stack shows Scheme frames;
  - its procedures are plain JavaScript functions.
- **Gambit-JS today.** It is a column of the stocktake: Gambit's `gsc -target js`, 4.9.5 to the
  fourth stocktake and 4.9.8 from the fifth (2026-11-24), with its SRFIs linked as Gambit builds them.
  At the ninth stocktake, ours built ahead takes 0.014–0.40 of its time by class (§1).

### Stopify (Baxter, Nigam, Politz, Krishnamurthi and Guha 2018) — `baxter2018stopify`

**The closest published system.**

- **What it is.** A JavaScript-to-JavaScript compiler that adds continuations, pausing, breakpoints,
  stepping, deep stacks and tail calls to the output of other compilers (PyJS, ScalaJS, Pyret and
  others).
- **Its default capture, *checked-return*** (§3.1, Figs. 3–4). After every non-tail call it tests a
  global `mode`. When capturing, it pushes a frame record (a label, a thunk of the locals, a re-entry
  thunk) and returns at once. Restoring runs the function's own body, which restores its locals and
  jumps to the label: one instrumented body per function. The paper presents checked-return as new.
- **Deep stacks** (`stacks: 'deep'`, §5.2). A depth counter, at its limit, captures the stack and
  resumes it on an empty JavaScript stack.
- **Point by point against convention B:**
  - **Capture signal.** A global flag tested after each call, where B tests a returned value
    (`UNWIND`). Stopify cites Pettyjohn et al. but not Marshall.
  - **Re-entry code.** Restore branches inside the one body, where B has a separate resumable form,
    keeping the fast form free of restore code.
  - **Deep stacks.** Stopify re-enters its own captured continuation on a fresh stack; B moves the
    compiled frames into the **interpreter's** frame stack, where they finish in their resumable forms.
  - **Debugging.** Both keep source frames on the JavaScript stack and use source maps. Stopify adds
    a `maySuspend` before each statement for stepping. B steps compiled code with DevTools itself, and
    runs a debugged procedure as its interpreted closure ([design.md](design.md) §19, §22).
  - **Scope.** Stopify is a general pass over other compilers' output; B is one Scheme compiler with
    an interpreter tier and a full numeric tower.
- **A correction to the project's record.** The second assessment
  ([../compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md) §E) grouped Stopify
  and Loitsch with "every procedure made resumable on every call". That is wrong for both: their
  default schemes capture lazily on the native stack, as B does. What the assessment rejected, and
  Stopify itself measured as slower, are the generator and CPS strategies. See
  [considered_and_rejected.md](considered_and_rejected.md) §2.5.

### Whalesong (Yoo and Krishnamurthi 2013) — `yoo2013whalesong`

- **What it is.** Racket bytecode compiled to register-machine-style JavaScript with an explicit
  control stack (§3.4). Delimited continuations work by cloning slices of that stack.
  - **Discarding JS frames.** A counter makes a function throw itself back to the trampoline (§6).
  - **Errors** carry Racket-level traces from continuation marks (§6.4).
  - **Performance** is within 50–100 times Racket (§6.4).
- **Its future work is B's design.** The authors name direct JavaScript calls for functions that
  provably avoid capture as future work (§6.4). Convention B takes that direction generally: native
  calls everywhere, with capture made lazy instead of excluded.
- **A secondary-source error.** Thivierge and Feeley group Whalesong with Cheney on the M.T.A.;
  Whalesong's own paper doesn't support that. Only its throw that discards JavaScript frames
  resembles it.

### Spock — `winkelmann_spock`, `baker1995cheney`

CPS conversion and Cheney on the M.T.A. (Baker 1995). Every call becomes a tail call, and the
JavaScript stack is reset periodically. Scheme procedures take a continuation first, so they are not
plain JavaScript functions; a `callback` form wraps one. This is the CPS route
[considered_and_rejected.md](considered_and_rejected.md) §1.3 records as not taken. Thivierge and
Feeley measured Spock 2.9–6.8 times slower than Gambit-JS on V8.

### Guile Hoot — `hoot`, `wingo2021tailify`

Scheme compiled to WebAssembly 3.0 (GC, `return_call`). Because WebAssembly cannot capture frames, the
**tailify** pass makes every call a tail call and saves each non-tail call's live state on an explicit
stack. Hoot's manual says this costs significant run time and space, and plans stack switching once
it ships everywhere. This is the WebAssembly route [considered_and_rejected.md](considered_and_rejected.md)
§1.2 records, with the condition for revisiting it.

*Added 2026-12-08.* Hoot 0.10.0 has been a stocktake column since 2026-11-24, and it runs all 52
canonical programs on V8, SpiderMonkey and JavaScriptCore.

- **The fifth stocktake.** Ours built ahead was faster in every class, but Hoot was faster on four
  programs: `cpstak`, `mbrotZ`, `fft` and `simplex`. The diagnosis of those four
  (`benchmarks/results/hoot-wins-2026-11-25/`) led to tasks 142, 148, 149 and 88:
  - WebAssembly's tail calls grow no stack;
  - our closures were costly to make;
  - complex arithmetic went through the tower's generic path;
  - nested loops were made as closures on each outer turn;
  - integral inexacts were boxed.
- **The ninth stocktake.** Hoot is faster only on `cpstak`.
- **On SpiderMonkey,** Hoot's continuations take 5.4 times their V8 time.

Its bignums call out of WebAssembly to JavaScript's `BigInt` for each operation. On bignums, ours
take 0.0084 of its time.

### BiwaScheme and LIPS — `biwascheme`, `lips`

Interpreters written in JavaScript, and the stocktake's JavaScript-hosted columns.

- **BiwaScheme** follows Dybvig's stack-based model and copies the stack for `call/cc`. The stocktake
  ran 0.7.5; 0.8.3 is current.
- **LIPS** gained continuations and tail calls with a new interpreter in 1.0.0-beta.22.
- **Against Scheme-JS:** its interpreter alone takes 0.41–0.74 of BiwaScheme's time and 0.0013–0.098
  of LIPS's (stocktake of 2026-11-07; [results.md](results.md) §3.4.3).
  - *Updated 2026-12-08.* At the ninth stocktake, after P7.2's faster interpreter, the program
    interpreted (`sjs-interp`) takes 0.15–0.48 of BiwaScheme's time by class, and with nothing
    compiled (`sjs-pure`) 0.17–0.60 ([../r7rs_benchmark_results.md](../r7rs_benchmark_results.md)).

### js_of_ocaml and wasm_of_ocaml — `vouillon2014jsoo`, `jsoo_effects`, `jsoo_tailcall`

**The closest system on the "native stack, source maps, DevTools" axis**, though without first-class
continuations in direct-style code.

- **Direct style.** OCaml functions become JavaScript functions, and source maps let DevTools set
  breakpoints in OCaml sources.
- **Tail calls.** Mutual tail calls are direct until a depth of 50 (`tc_depth`), then trampolined:
  prior art for B's bounded direct tail calls.
- **OCaml 5's one-shot effects.** Compiled by selective CPS, or by **double translation**: a
  direct-style and a CPS version of each transformed function, chosen at run time. That is prior art
  for a twin per procedure, with CPS as the resumable form instead of a state machine re-entered from
  saved frames.
- **wasm_of_ocaml** uses JSPI, CPS, or native stack switching behind a flag.

### RacketScript — `racketscript`

An interop-first Racket-to-ES6 compiler that implements neither proper tail calls nor continuations
(self tail calls become loops with a flag). It shows the other end of the trade-off: plain JavaScript
and full interop, with Racket's control semantics given up.

---

## 3. Convention B's elements and their prior art

Every element of convention B has prior art. What the search did not find is one system that
combines them. The table is from the verification report; `related-new` entries in
[bibliography.md](bibliography.md) are the ones not drawn on during the work.

| element of convention B | prior art |
|---|---|
| **Native host stack, frames reified lazily, motivated by debuggers and profilers** | Sekiguchi et al. 2001, Tao 2001 (Java and C++ migration); **Pettyjohn et al. 2005 §1, §6** (the debugger argument); Loitsch 2007; Kilim 2008 (JVM); Skulpt 2014 (Python→JS); Pyret; Stopify 2018; js_of_ocaml (direct style and source maps, without `call/cc`) |
| **Unwinding by a returned value or tested flag, not an exception** | **Loitsch 2007, footnote 3** (proposed); **Marshall 2009** (built, in an interpreter); Kilim 2008 (a flag; secondary sources); Skulpt 2014 (a `Suspension` returned through every frame; one-shot); Kotlin coroutines, including Kotlin/JS (`COROUTINE_SUSPENDED`; one-shot); Stopify 2018 (a global flag); Asyncify 2019 (Wasm); Xie and Leijen 2021 (a yielding flag; multi-shot handlers) |
| **Separate re-entry code: a twin of each procedure** | Tao 2001 ("shutdown" and "restart" versions; via Pettyjohn §5, not read); **Pettyjohn et al. 2005** (per-call-site fragments); **Loitsch 2007 §4.3** (a whole-function twin, proposed, about 2 times on `tak`, not built); **js_of_ocaml double translation** (a direct and a CPS version). Single-body designs: Loitsch 2007 as built, Stopify, Skulpt, Kotlin, Asyncify, Pyret |
| **Direct tail calls while there is room, then a trampoline** | Baker 1995; **Schinz and Odersky 2001** (JVM, a tail-call depth counter); **Gambit-JS 2012** (branch-destination calls bounded by polling); Whalesong; **js_of_ocaml** (`tc_depth`) |
| **Frames moved off the native stack when it gets deep** | Clinger, Hartheimer and Ost 1999 (stack overflow into the heap, natively); on JavaScript, **Pyret** (a depth counter, an exception reifying frames, restart of the bottommost) and **Stopify's deep stacks**. Both resume compiled code; neither moves frames into an interpreter's stack |
| **Multi-shot `call/cc` on JavaScript** | Loitsch's `call/cc`, Gambit-JS, Whalesong, BiwaScheme, Spock (except top-level captures). The sentinel family is mostly one-shot: Skulpt, Kotlin, Kilim, Asyncify, JSPI, OCaml 5 effects |

**What this means for claims** ([novelty.md](novelty.md) works through each):

- **No single element is new.**
  - Pettyjohn et al. made the native-stack-for-debuggers argument in 2005.
  - The returned sentinel is Marshall's, proposed by Loitsch before him, and common since.
  - The resumable twin was proposed by Loitsch and exists in CPS form in js_of_ocaml.
  - Bounded direct tail calls are Schinz and Odersky's, Gambit-JS's and js_of_ocaml's.
  - Deep-stack migration on JavaScript is Pyret's and Stopify's.
- **What can be defended, "to our knowledge":**
  - the combination, in one Scheme→JavaScript compiler with multi-shot `call/cc` and a full numeric
    tower;
  - Loitsch's proposed whole-procedure twin, built and measured;
  - compiled frames migrated into the **interpreter's** frame stack, so interpreted and compiled code
    alternate inside one multi-shot continuation;
  - the measurements of these choices, the bake-off above all, which no paper reports for this pair
    of designs on a modern JIT.

---

## 4. Beyond continuations

The other parts of the design also have neighbours, which a paper's related work should name:

- **Tiering under a permanent interpreter, with a switch back.**
  - JIT compilers deoptimize optimized code back to an interpreter or baseline tier. Hölzle, Chambers
    and Ungar's dynamic deoptimization (PLDI 1992, `holzle1992debugging`, `related-new`) did it for
    the debugger, as Scheme-JS runs a debugged procedure as its interpreted closure.
  - Scheme-JS switches **per procedure, at its next call**, with no on-stack replacement. Frames
    already running finish as they began ([design.md](design.md) §22).
  - Its switch back by the ratio of resumes to saves has no counterpart found in the literature read.
    Novelty is not claimed beyond "to our knowledge".
- **Closed and open units.** Gambit's `block` and `standard-bindings` declarations, Racket's modules,
  Chez's top-level programs, and R7RS's ban on assigning an import are the precedents the design cites
  ([design.md](design.md) §17).
  - Scheme-JS decides closedness by whether a program begins with import declarations.
  - It guards the closed world's one profitable assumption, the primitive's identity, with a cell the
    interpreter keeps intact, so a guard is one load.
  - It falls back to interpreted closures when the debugger breaks an assumption.
- **Self-hosting.** The field's compilers are mostly written in Scheme: Gambit, CHICKEN, Chez, Guile,
  Racket, Scheme2Js, Spock. Scheme-JS's is too, and it runs on its own interpreter at first and is
  then compiled by itself. Unusual on the JavaScript side: its tier policies are Scheme, called by the
  JavaScript evaluator through public interop ([design.md](design.md) §20).
- **Debugging compiled code in the browser.** js_of_ocaml (source maps) and Stopify (source maps and
  stepping) are the neighbours. Scheme-JS writes the ECMA-426 scopes proposal so DevTools shows the
  Scheme's variables, and ignore-lists the runtime so a step goes from Scheme to the page's JavaScript
  and back ([design.md](design.md) §19).
- **Value representation.** Gambit-JS also keeps fixnums as JavaScript numbers with bignums and
  flonums as objects (§3.2). Scheme-JS boxes only *integral* inexact reals, so most floats stay plain
  JavaScript numbers. That was measured against boxing every inexact and against keeping `BigInt`
  (task 43).

### The optimizer arc's techniques

*Added 2026-12-08.* The optimizer plan of 2026-12-03
([../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md)) named most of these sources.
Its milestones built some of the techniques and rejected others. "Cited in code" means a comment in
`src/` names the source; the rest were found by this dossier
([influences.md](influences.md) §3, §9).

- **Library procedures written at the call site (P5.1, P5.2).**
  - *Prior work.* Waddell and Dybvig 1997 (`waddell1997fast`), Chez Scheme's `cp0`, and the Chez
    manual's account of it (`chez-csug-cp0`). At optimize level 3, `cp0.ss` rewrites `for-each`,
    `fold-left`, `fold-right` and the vector and string iterators as loops.
  - *Where Scheme-JS differs.* Its cp0.scm is named after Chez's pass (cited in code, for the name
    only). It has no online scoring, no effort counters and no constant folding. It rewrites in safe
    code, keeping the library's tests, order and errors, and it gives `map` a loop. It copies only
    small bodies (8 forms, 3 deep), and falls back to interpreted closures when a later expansion
    assigns the name ([novelty.md](novelty.md) §13).
- **`letrec` (P4.1).**
  - *Prior work.* Waddell, Sarkar and Dybvig 2005 (`waddell2005fixing`) classify bindings as simple,
    lambda or complex. Ghuloum and Dybvig 2009 (`ghuloum2009fixing`) partition them into strongly
    connected components with Tarjan's algorithm (`tarjan1972depth`).
  - *Where Scheme-JS differs.* It binds a body's lambda definitions as one `letrec` group per strongly
    connected component, which is the 2009 paper's partition. P4.1 arrived at it without having read
    that paper. Until 2026-12-08 the comment in ir.scm cited only the 2005 paper, giving its venue wrongly
    as JFP 15(4), and Tarjan for the components; on 2026-12-08 it was corrected to give the venue
    and the 2009 paper (`src/compiler/ir.scm`, around line 1690).
- **`call-with-values` without allocation (P4.2).**
  - *Prior work.* Ashley and Dybvig 1994 (`ashley1994efficient`), §3.1, where a `call-with-values`
    of two known lambdas is compiled in place.
  - *Where Scheme-JS differs.* `lower-values-in-place` in ir.scm does the same; it does not cite
    them. The plan's other half, registers for multiple values (`R.MV`), was not built
    ([considered_and_rejected.md](considered_and_rejected.md) §11.3).
- **`case` as a jump table (P2.4).**
  - *Prior work.* Clinger 2006 (`clinger2006rapid`), a three-level dispatch: on the key's type, then
    through a map for that type to a clause index, then on the index.
  - *Where Scheme-JS differs.* It follows the same plan in JavaScript: a `switch` on a code point or
    small integer, and, for 24 symbols or more, a `Map` from symbol to clause index followed by a
    `switch` (`plan-case-dispatch`, `src/compiler/emit.scm`). Not cited in code.
- **Pattern matching (P4.4).**
  - *Prior work.* Maranget 2008 (`maranget2008compiling`), decision trees for matching.
  - *Where Scheme-JS differs.* Proposed and not built. The cost was a closure made for each clause
    tried, not tests repeated across clauses. The clauses are now a chain in which a failure is a jump
    (R209; [considered_and_rejected.md](considered_and_rejected.md) §11.5).
- **Tail modulo cons (P6.3, task 185).**
  - *Prior work.* Bour, Clément and Scherer 2021 (`bour2021tmc`), its successor by Allain et al. 2025
    (`allain2025tmc`), and Leijen and Lorenzen 2023 (`leijen2023trmc`): a call in tail position under
    a constructor compiled as a loop that fills a hole.
  - *Where Scheme-JS differs.* Not kept, for two reasons.
    - A list filled in place and copied only at resume fails task 176's multi-shot test (R220).
    - Built under R7RS's weaker guarantee, with a test at each element, the library's `map` gained
      1.05–1.15x and `deriv` 1.04x, while `deriv` with nothing compiled ran 1.32x slower (R223).

    See [considered_and_rejected.md](considered_and_rejected.md) §11.11.
- **Contification (P6.1).**
  - *Prior work.* Fluet and Weeks 2001 (`fluet2001contification`).
  - *Where Scheme-JS differs.* Not built. Merging `parsing`'s 31 mutually tail-calling states into
    one `switch` by hand ran level (R216; [considered_and_rejected.md](considered_and_rejected.md)
    §11.9).
- **Escape-only continuations (P6.2).**
  - *Prior work.*
    - Bruggeman, Waddell and Dybvig 1996 (`bruggeman1996oneshot`): one-shot continuations, which the
      plan cited.
    - Vardoulakis and Shivers 2011 (ICFP, doi:10.1145/2034773.2034785; not yet in
      [references.bib](references.bib)). Among the applications of their analysis, they name that a
      continuation which does not escape upward need not be copied to the heap.
    - The escape forms a programmer chooses: `call/ec`, `bind-exit`, and `block` with `return-from`.
  - *Where Scheme-JS differs.* The compiler finds the escape-only sites itself and compiles each as a
    region. Its escape returns the sentinel rather than throwing ([novelty.md](novelty.md) §11).
- **Promises (P1.3).**
  - *Prior work.* SRFI 45 (`srfi45`).
  - *Where Scheme-JS differs.* Its iterative `force` is SRFI 45's, and is cited in code
    (`src/core/scheme/lazy.scm`).
- **The interpreter (P7.2).**
  - *Prior work.* Dybvig 1987 (`dybvig1987three`) §3.5 addresses variables by depth and slot. Feeley
    and Lapalme 1987 (`feeley1987closures`) generate closures for an evaluator.
  - *Where Scheme-JS differs.* P7.2 built variables in slots, primitives applied in place, and a `let`
    that makes no procedure, and its code cites neither paper. The closure generation was proposed and
    not built, because a profile of each step pointed elsewhere
    ([considered_and_rejected.md](considered_and_rejected.md) §8.1).
- **Unboxed floats (P6.4).**
  - *Prior work.* Chez Scheme's local unboxing of floating-point operations (release notes 9.9.9,
    §2.3; 10.0, §2.4, `chez-release-notes-v10`), and speculative number types in JIT compilers.
  - *Where Scheme-JS differs.* Its entries on raw doubles are reached across procedures, its loop
    copies hold complex numbers as their parts, and it moves vector reads above writes
    ([novelty.md](novelty.md) §14).
- **Whole-program flow analysis (rejected).**
  - *Prior work.* Shivers 1991 (`shivers1991cfa`), Wright and Jagannathan 1998
    (`wright1998polymorphic`), and Stalin (`siskind1999flow`).
  - *Where Scheme-JS differs.* Argued against rather than measured: it would close separately loaded
    libraries and the live tier ([considered_and_rejected.md](considered_and_rejected.md) §11.15).

---

## 5. Citation priority

The order in which a paper about the compiler should cite its sources, which is **not** the order of
influence ([influences.md](influences.md), *Ranked by importance*). A reader judges novelty against
the closest prior art, so systems that had no influence at all, Stopify and Loitsch 2007, come first.
Keys are those of [references.bib](references.bib).

The priorities assume a paper on the compiler's design: piece 1 in
[notes_for_writing.md](notes_for_writing.md). A process paper or a measurement paper would weigh the
lists differently, as noted at the end.

### Must cite

Leaving any of these out would misstate what is new.

| # | reference | key | why it must be cited |
|---|---|---|---|
| 1 | Pettyjohn et al. 2005 | `pettyjohn2005continuations` | The technique the design adapts, and the argument, 21 years earlier, that a debugger needs the native stack |
| 2 | Marshall 2009 | `marshall2009unexceptional` | The returned sentinel and the separate re-entry code, which the design adopts |
| 3 | Loitsch 2007 | `loitsch2007exceptional` | Proposed both the sentinel (footnote 3) and the whole-procedure twin (§4.3) before Marshall. Any claim about the twin must say so |
| 4 | Baxter et al. 2018 (Stopify) | `baxter2018stopify` | The closest published system: lazy native-stack capture, deep stacks, source maps. Compare point by point (§2 above) |
| 5 | Thivierge and Feeley 2012 | `thivierge2012efficient` | Convention A, the design measured against; the published comparison of Scheme→JavaScript strategies |
| 6 | R7RS-small | `r7rs` | The semantics implemented: multi-shot `call/cc` and the numeric tower |
| 7 | ECMA-426 and its scopes proposal | `ecma426`, `tc39-scopes-proposal` | How the Scheme stack and variables reach DevTools. Re-check the format first ([bibliography.md](bibliography.md), correction 12) |

### Should cite

Prior art for particular elements, and the systems compared against.

| # | reference | key | why |
|---|---|---|---|
| 8 | Vouillon and Balat 2014 (js_of_ocaml), with its effects and tail-call documentation | `vouillon2014jsoo`, `jsoo_effects`, `jsoo_tailcall` | The nearest system on native stack with source maps; double translation as a twin; bounded direct tail calls |
| 9 | Schinz and Odersky 2001 | `schinz2001tail` | Bounded direct tail calls, before Gambit-JS and js_of_ocaml |
| 10 | Clinger, Hartheimer and Ost 1999 | `clinger1999strategies` | Continuation implementation strategies, including stack overflow into the heap; behind Gambit-JS's capture |
| 11 | Pyret's documentation on deep stacks | `pyret_running` | Moving frames off the JavaScript stack, before Scheme-JS moved them into an interpreter's stack |
| 12 | Hölzle, Chambers and Ungar 1992 | `holzle1992debugging` | Deoptimizing for the debugger, beside running debugged code as its closures |
| 13 | Yoo and Krishnamurthi 2013 (Whalesong) | `yoo2013whalesong` | Racket in the browser, with an explicit stack. Its stated future work is B's direction |
| 14 | Spock, with Baker 1995 | `winkelmann_spock`, `baker1995cheney` | The CPS route on JavaScript, measured by Thivierge and Feeley |
| 15 | Guile Hoot, and the WebAssembly proposals | `hoot`, `wingo2021tailify`, `wasm_stackswitching`, `wasm_jspi`, `rossberg2025wasm3` | The WebAssembly route, and why it was not taken |
| 16 | The implementations measured: Gambit, Chez, Racket CS, plus Chibi, Guile, Kawa, BiwaScheme, LIPS as software | `feeley2015multilanguage`, `gambit`, `dybvig2006development`, `flatt2019rebuilding`, `chibi`, `guile`, `bothner1998kawa`, `biwascheme`, `lips` | The evaluation's columns; Gambit, Racket and Chez also as the closed-unit precedent |
| 17 | The benchmark suite and its lineage | `ecraven-r7rs-benchmarks`, `gabriel1985performance`, `larceny` | The evaluation's programs |
| 18 | The techniques the system uses | `waddell2005fixing`, `adams2008efficient`, `flatt2016binding`, `dybvig1993syntactic`, `clinger1991hygienic`; *added 2026-12-08, from the optimizer arc:* `ghuloum2009fixing`, `tarjan1972depth`, `ashley1994efficient`, `clinger2006rapid`, `srfi45`, `waddell1997fast`, `chez-csug-cp0` | Credit for what is implemented, with no claim (§4, *The optimizer arc's techniques*) |

### Could cite

Broader context, for a longer paper or a related-work section with room.

| # | reference | key | for |
|---|---|---|---|
| 19 | Kotlin coroutines; Skulpt's suspensions; Asyncify; Kilim | `elizarov2021kotlin`, `kotlin_keep_coroutines`, `luff2014suspensions`, `zakai2019asyncify`, `srinivasan2008kilim` | The returned-sentinel family in other languages, mostly one-shot |
| 20 | Sekiguchi et al. 2001; Tao 2001 | `sekiguchi2001portable`, `tao2001portable` | The earliest lazy native-stack capture |
| 21 | Xie and Leijen 2021 | `xie2021evidence` | A yielding flag with multi-shot handlers |
| 22 | Hieb, Dybvig and Bruggeman 1990; Bruggeman et al. 1996; Flatt and Dybvig 2020 | `hieb1990representing`, `bruggeman1996oneshot`, `flatt2020marks` | How native Schemes represent control |
| 23 | Orbit; Dybvig 1987; Cardelli 1984; Johnsson 1985 | `kranz1986orbit`, `dybvig1987three`, `cardelli1984compiling`, `johnsson1985lambda` | Assignment conversion and closure representation |
| 24 | Lazy basic block versioning; Feeley and Lapalme; Würthinger et al. | `chevalierboisvert2015simple`, `chevalierboisvert2016interprocedural`, `saleil2015type`, `melancon2024static`, `feeley1987closures`, `wurthinger2012self` | Only if the paper discusses the alternatives for type tests or for the evaluator |
| 25 | Loitsch and Serrano 2007 (Hop); Feeley's universal backend; Bélanger and Feeley 2021 | `loitsch2007hop`, `feeley2015multilanguage`, `belanger2021ffi` | More on the Scheme→JavaScript systems compared |
| 26 | *Added 2026-12-08.* The optimizer plan's techniques that were measured and not built: contification, decision trees, tail modulo cons, whole-program flow analysis | `fluet2001contification`, `maranget2008compiling`, `bour2021tmc`, `allain2025tmc`, `leijen2023trmc`, `shivers1991cfa`, `wright1998polymorphic`, `siskind1999flow` | A section on what was rejected and why ([considered_and_rejected.md](considered_and_rejected.md) §11) |
| 27 | *Added 2026-12-08.* Vardoulakis and Shivers 2011, with Bruggeman et al. 1996 | no key yet (doi:10.1145/2034773.2034785); `bruggeman1996oneshot` | The nearest prior work for escape regions ([novelty.md](novelty.md) §11) |

**Leave out of a design paper:**
- V8's blog posts, Node's release notes, and the code review on closure counting. Cite them in a
  measurement paper ([novelty.md](novelty.md) §8, §15).
- RacketScript, as software, only if the paper contrasts interop-first designs.
- The SRFIs not implemented.
- The size yardsticks: Pyodide, Brython, try.scheme.org.

**For the other pieces:**
- **A process paper** (piece 2) cites few of these. It cites the project's own records instead (see
  [ai_assisted_process.md](ai_assisted_process.md)).
- **A measurement paper** (piece 3) moves V8's documentation, the benchmark lineage and the compared
  implementations to the top.
