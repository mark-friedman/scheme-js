# Web lookups made during the compiler work

Every web search and page fetch made in a Claude Code session on this repository between
2026-09-18 (the compiler's first day) and 2026-10-19 (the last compiler session), recovered from the
session transcripts and deduplicated. Each one is a query or URL that was actually sent; what came
back is in the transcripts, not here. A reference that appears only in these lookups was **read** at
the time, at least as a search result or a fetched page. That is the difference between the
`consulted` and `recalled` tags in [../bibliography.md](../bibliography.md).

**How it was recovered.** The transcripts are JSONL files under
`~/.claude/projects/-Users-mark-code-scheme-js-4*/` (the main checkout and its worktrees, with their
subagents' transcripts). A script read every `WebSearch` and `WebFetch` tool call and every call to a
web-fetching subagent, and kept the first occurrence of each distinct query. Session ids are the first
eight characters of the transcript's file name; the session list is in
[transcript_harvest.md](transcript_harvest.md#sessions). In all, 36 distinct lookups in 7 batches.

## 1. The founding question — 2026-09-18, session `fde7a519`

Mark's opening prompt asked whether a compiler could make Scheme-JS substantially faster, and named a
bytecode VM (perhaps with a JIT), WebAssembly and transpiling to JavaScript as the options he had
considered. It set four constraints: JavaScript interop, browser and CLI, REPLs, full debuggers.
These eleven lookups were made within two minutes of each other, to answer it.

| query or URL | what it was for |
|---|---|
| `https://www.call-with.cc/post/state-of-scheme-to-javascript` | survey of existing Scheme→JS compilers, their `call/cc` and tail-call strategies and performance |
| `https://www.schemeworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf` | Thivierge & Feeley's strategies for tail calls and continuations in JavaScript, and their measurements |
| search: Scheme to JavaScript compiler call/cc performance Gambit Ribbit Hoot benchmark | the landscape and any published numbers |
| search: "generalized stack inspection" OR "exception-based continuation capture" JavaScript call/cc compiler implementation | whether the technique in Mark's attached papers had been used to compile to JavaScript |
| search: compiling Scheme to JavaScript closure conversion "native JavaScript functions" performance vs interpreter speedup | expected speedups of compiling to native JS functions |
| search: Guile Hoot WebAssembly WasmGC call/cc stack switching performance Andy Wingo | the WebAssembly option, through the most developed Scheme→Wasm system |
| search: Guile Hoot performance benchmark slower than native Guile call/cc CPS WasmGC 2025 | the same |
| `https://webassembly.org/features/` | shipping status of WasmGC, tail calls, exception handling, stack switching, by browser and Node |
| `https://github.com/WebAssembly/proposals` | phase of each proposal, especially stack switching and JS Promise Integration |
| search: WebAssembly stack switching proposal shipped 2026 core stack switching call/cc browser support | whether Wasm offers a continuation primitive yet |
| search: WebAssembly JavaScript interop overhead calling JS functions from wasm boxing strings DOM performance penalty | the cost of the Wasm↔JS boundary, against constraint 1 (interop) |

**What it informed.** The first answer recommended transpiling to JavaScript and ruled out a bytecode
VM and WebAssembly ([../../compiler_design.md](../../compiler_design.md), *Target: JavaScript source*).
It first proposed the Gambit-JS model, and the calling-convention bake-off then decided against it
(see [../considered_and_rejected.md](../considered_and_rejected.md)).

## 2. The first step-back assessment — 2026-09-26, session `f72bbe47`

The code-size comparison in §E of
[../../compiler_assessment_2026-09-26.md](../../compiler_assessment_2026-09-26.md).

| query or URL | what it was for |
|---|---|
| `https://github.com/schemeorg-community/try.scheme.org/issues/3` | in-browser sizes of Scheme implementations |
| search: Gambit Scheme JavaScript backend browser REPL bundle size MB gambit.js | Gambit-JS's size |
| search: BiwaScheme biwascheme-min.js file size KB | BiwaScheme's size |
| search: Guile Hoot Scheme WebAssembly binary size reflect.js hello world KB | Hoot's size |
| search: Pyodide download size MB pyodide.asm.wasm python stdlib initial load | a non-Scheme yardstick |
| search: Brython brython.js brython_stdlib.js size MB vs Skulpt size | the same |

## 3. SRFI 151 for the compiler's liveness analysis — 2026-10-02, session `89713c94`

| query or URL | what it was for |
|---|---|
| `https://srfi.schemers.org/srfi-151/srfi-151.html` | exact signatures, so that SRFI 151 could be implemented in full as a library; the compiler's liveness analysis uses its bit sets (a decision with Mark, recorded in [../../compiler_plan.md](../../compiler_plan.md), *Decided, so not open*) |

## 4. Finishing the benchmark suite — 2026-10-07, session `89713c94`

| query or URL | what it was for |
|---|---|
| search: Thivierge Feeley "Efficient Compilation of Tail Calls and Continuations to JavaScript" threads benchmark source | a real source for the paper's `threads10` benchmark. The project's own `threads` had been written from the paper's description and was not theirs (finding R22). |

## 5. Debugging macros and compiled code — 2026-10-08, session `89713c94`

| query or URL | what it was for |
|---|---|
| search: DrRacket debugger stepping through macro expansion source locations syntax objects | how other systems debug through macro expansion |
| search: Gambit Scheme stepper macros debugging; Guile debugger source properties macro expansion stepping | the same, for Gambit and Guile |
| search: Chrome DevTools source map scopes proposal original variable names support 2025 | whether DevTools could show Scheme's variables in compiled code. This led to the source-map scopes in `src/compiler/scopes.scm` (task 84). |

Pages cited from these results in the session's answer: `https://docs.racket-lang.org/macro-debugger/`,
`https://www.ccs.neu.edu/home/ryanc/macro-stepper/macro-stepper.html`,
`https://systemreboot.net/post/expanding-guile-macros-one-step-at-a-time`, `https://manpages.org/gsi`,
`https://github.com/tc39/source-map`, `https://jsr.io/@chrome-devtools/source-map-scopes-codec@0.9.0`,
`https://goo.gle/consistent-source-map-var-rfc`.

## 6. Explaining `call/cc` compilation — 2026-10-09, session `9c671d3a`

| query or URL | what it was for |
|---|---|
| `https://www.schemeworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf` | re-read, to explain how Gambit-JS's `heapify` and `underflow` differ from convention B's cooperative unwind |

## 7. The second step-back assessment — 2026-10-18, session `89713c94`

*Approaches not considered before* in
[../../compiler_assessment_2026-10-18.md](../../compiler_assessment_2026-10-18.md), whose *Sources*
list the pages these searches found.

| query | what it was for |
|---|---|
| basic block versioning Scheme Gambit type checks elimination Feeley Saleil | §C, lazy basic block versioning |
| Feeley Lapalme "Using closures for code generation" closure compilation interpreter speedup | §F, a closure-compiling evaluator |
| self-optimizing AST interpreter JavaScript node rewriting type specialization Truffle-style performance dynamic language | §F, a self-specializing evaluator |
| WebAssembly stack switching proposal status 2026 Chrome shipped | §D, a WebAssembly backend |
| Scheme compiler WebAssembly GC tail calls continuations JavaScript interop cost 2025 Schism Hoot Racket | §D |
| Guile Hoot WebAssembly performance benchmarks 2025 | §D |
| wasm_of_ocaml performance compared to js_of_ocaml effect handlers JSPI CPS 2025 | §D, another language's route to continuations in Wasm |
| js_of_ocaml generated JavaScript performance relative to native OCaml benchmarks tail calls trampolines | a JS-hosted compiler's distance from its native compiler, for scale |
| Stopify continuations JavaScript performance overhead first-class continuations compiler | §E, continuations by instrumentation |
| Loitsch "Exceptional continuations in JavaScript" performance capture cost | §E |
| Gambit Scheme JavaScript backend universal backend performance 2024 2025 Feeley | the nearest comparable system's current standing |
| V8 TurboFan function context specialization only one closure FeedbackCell "many closures" | why a library procedure made three times ran slower in-process (task 137, finding R163) |
| Node.js user-land startup snapshot --build-snapshot --snapshot-blob ESM support 2025 2026 | §G, start-up from a heap snapshot |

## URLs cited in prose but not fetched

These links appear in an answer without a lookup in the same session. They came from earlier reading
or from Mark's attached files, so they are not evidence that the page was read then.

| first cited | URL | context |
|---|---|---|
| 2026-09-18 | `https://github.com/ecraven/r7rs-benchmarks` | the canonical suite, vendored on 2026-09-19 once the first suite was found overfitted (findings R20, R22; its first run is R25) |
| 2026-09-18 | `https://www2.ccs.neu.edu/racket/pubs/icfp05-pcmkf.pdf` | Pettyjohn et al. 2005; Mark attached the paper itself |
| 2026-09-26 | `https://github.com/ultraschemer/gambscript/blob/master/README.md`, `https://github.com/biwascheme/biwascheme`, `https://spritely.institute/news/scheme-wireworld-in-browser.html` and Pyodide/Brython pages | sources of the code-size table, from batch 2's results |
