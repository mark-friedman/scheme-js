# References recovered from the Claude Code sessions

Every mention of a paper, author, technique or implementation found in the compiler work's session
transcripts, with counts, dates and a few excerpts each. This is raw evidence: it shows **when and how**
a name came up. Whether it was an influence is decided in [../influences.md](../influences.md), and the
verified bibliography is [../bibliography.md](../bibliography.md). The web lookups are listed separately in
[web_lookups.md](web_lookups.md).

## How it was recovered

- **Source.** The JSONL transcripts under `~/.claude/projects/-Users-mark-code-scheme-js-4*/`: the main
  checkout and 20 worktrees, 31 sessions and their subagents' transcripts, 65 files in all. The
  transcript of the session that wrote this dossier was left out.
- **What was kept.** My prose, my reasoning where it was stored, every user-role message, and every
  web lookup with its result.
- **What was dropped.** Other tool results, which are mostly files read from this repository. The
  repository was searched directly instead: see *Mentions in the repository*, below.
- **Matching.** A list of 93 patterns (authors, titles, systems, techniques) was matched against the
  kept text. Each match kept 170 characters on either side.
- **Excerpts.** The excerpts below are up to three per reference, preferring Mark's own messages, then
  my prose, then my reasoning. Web results are counted but not quoted, since they are other people's
  text.
- **Who wrote a user-role record.** The script told Mark's messages apart from the summaries and briefs
  I wrote that arrive as user-role records:
  - *session summary (mine)*: the summary that carries a session across a context compaction;
  - *session brief (mine)*: the opening prompt of a worktree session I started;
  - *subagent's report*: a result handed back by a subagent or another session.

  Only *Mark's message* is Mark's own words. A few harness notices may be counted with his messages;
  none is quoted below.

## Limits

- **Reasoning is only partly stored.** Of 29,154 reasoning blocks in these transcripts, 7,659 (26%)
  were stored with their text; the rest are empty. So a reference made only while reasoning may be
  missing.
- **Counts are matches, not distinct references.** A long-running session repeats itself across
  compaction summaries. Sessions `89713c94` and `b7ef4476` share their opening records: the second
  continues the first, so a match there can be counted twice.
- **Patterns miss what they don't name.** A reference made without any of the matched names isn't
  here. A list of names that matched nothing is at the end.
- **The interpreter era (2025-11-21 to 2026-03) has no Claude Code transcripts on this machine.** Its
  references are in the repository: `docs/core-interpreter-implementation-citations.md`,
  `docs/continuation_implementation_techniques.md`, `docs/hygiene.md`.

## Sessions

| session | dates | where | title |
|---|---|---|---|
| `fde7a519` | 2026-09-18 – 09-29 | main | Scheme compiler performance optimization: the founding session, Stages 0–2 |
| `49321270` | 2026-09-21 | main | Fix the broken browser smoke-test page |
| `0660b6c2` | 2026-09-23 | main | Fix two define-record-type R7RS bugs |
| `dd2be211` | 2026-09-23 | wt:vigilant-hawking | Give define-macro shorthand transformers a source span |
| `f72bbe47` | 2026-09-26 | main | Scheme-JS compiler design review: the first assessment |
| `b9bcacfe` | 2026-09-26 – 09-30 | wt:compiler-benchmark-comparisons | Compiler benchmark comparisons |
| `33a3919e` | 2026-09-30 | wt:intelligent-kapitsa | Connect the CLI's standard input to current-input-port |
| `33ea4d58` | 2026-09-30 | wt:wonderful-pare | Run the two interop test suites nothing runs |
| `f710fb1d` | 2026-09-30 | main | Unnecessary call/toArray wrappers in lowering.js |
| `89713c94` | 2026-09-30 – 10-19 | main | Continue compiler work: tasks ~28–140, the stocktakes, the second assessment |
| `b7ef4476` | 2026-09-30 – 10-19 | main | Continue compiler work (continues `89713c94`) |
| `7f5a9eca` | 2026-10-01 | wt:quizzical-bartik | Connect or remove the js-auto-convert parameter |
| `bb926820` | 2026-10-01 | wt:vigorous-lehmann | Restore rows lost from compiler_plan_completed.md |
| `559b8ade` | 2026-10-02 | wt:brave-mcnulty | Fix REPL completeness check for chars |
| `6912fffd` | 2026-10-02 | wt:modest-hertz | Get the corpus libraries' own test suites running |
| `6cf82416` | 2026-10-02 | wt:infallible-hopper | Fix eq? of library procedures stored at load time |
| `f7a30065` | 2026-10-02 | wt:quirky-shaw | Fix `#\|` inside string literals in the reader |
| `72283206` | 2026-10-02 – 10-03 | wt:gallant-hamilton | Stop library scope tables keeping every run alive |
| `dd00a2c4` | 2026-10-03 – 10-04 | wt:xenodochial-lichterman | Make (features) report cond-expand's features |
| `e1e14ffb` | 2026-10-03 – 10-04 | wt:festive-rubin | Remove InterpreterContext's unused library registry |
| `04b738d5` | 2026-10-05 | wt:infallible-feistel | Stop run_tier flagging tco_tests as WRONG |
| `27fcb97e` | 2026-10-05 – 10-06 | wt:nifty-nobel | Fix exp and exact arguments to transcendentals |
| `ca8c98a0` | 2026-10-05 – 10-06 | wt:xenodochial-saha | Keep exact complex arithmetic exact |
| `ae2fabea` | 2026-10-06 | wt:unruffled-jang | Check arity in the one-argument math primitives |
| `53db30e5` | 2026-10-08 | wt:affectionate-goodall | Resolve library includes beside their .sld in AOT build |
| `9c671d3a` | 2026-10-09 | main | call/cc compilation in Scheme-JS: a question-and-answer session |
| `f8fff6e3` | 2026-10-10 | main | Scheme compliance test consolidation |
| `d5c6247e` | 2026-10-10 – 10-12 | wt:great-galileo | Fix the browser REPL's eval while paused |

## The founding prompt

The compiler work began with Mark's message of 2026-09-18 in session `fde7a519`. It attached the
three continuation papers kept in `docs/`: Pettyjohn et al. 2005, Marshall's *An Unexceptional
Implementation of Continuations* (the 2009 preprint), and a document titled *A Method for
Implementing First-Class Continuations on the JVM and CLR (AI assisted)*. The last is Marshall's
2025 blog post, written with an AI's help ([../bibliography.md](../bibliography.md), correction 1). The message:

- asked whether a compiler, replacing or augmenting the interpreter, could improve run-time
  performance substantially;
- named the options Mark had thought about: a bytecode VM perhaps with a JIT, WebAssembly, and
  transpiling to JavaScript;
- set four constraints:
  1. keep today's JavaScript interoperability;
  2. work in browsers and from the CLI;
  3. keep REPLs in both;
  4. keep full-featured debuggers in both;
- pointed at the long history of Scheme, Lisp and dynamic-language compiler research, and suggested
  targeted benchmarks, instrumentation, and comparison with other major Schemes.

Every reference below came up in work that answered that prompt.

## Continuations, tail calls and Scheme→JavaScript

### Pettyjohn et al. 2005 (generalized stack inspection)

72 matches in 2 session(s), 2026-09-18 to 2026-10-09: web result 33, my prose 22, session summary (mine) 11, Mark's message 3, web lookup 3.

- 2026-09-18 · `fde7a519` (main) · Mark's message: …rk/code/scheme-js-4/docs/A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted).pdf" @"/Users/mark/code/scheme-js-4/docs/Continuations from Generalized Stack Inspection.pdf" @"/Users/mark/code/scheme-js-4/docs/An Unexceptional Implementation of Continuations.pdf" ``` ### The initial prompt: The implementation of Scheme in this director…
- 2026-09-18 · `fde7a519` (main) · my prose: …osals), so Wasm gives you no continuation primitive, and you'd pay a boundary crossing on every interop call; **native-JS-stack + exception capture** (Scheme2JS, and the Pettyjohn/Marshall technique in your PDFs) — fastest when nothing captures, but multi-shot capture is expensive and full-fidelity debugging gets much harder. Marshall's real lesso…
- 2026-09-18 · `fde7a519` (main) · my prose: …ame, tail calls correctly don't add frames, and **the DevTools call stack *is* the Scheme call stack**. The second is precisely the design in your two attached papers — Pettyjohn's generalized stack inspection with Marshall's fix of replacing the exception with a distinguished return value. Marshall's own numbers support it: stack beats heap by u…

### Marshall (unexceptional continuations / JVM-CLR)

28 matches in 2 session(s), 2026-09-18 to 2026-10-09: my prose 18, session summary (mine) 7, Mark's message 3.

- 2026-09-18 · `fde7a519` (main) · Mark's message: …ons on the JVM and CLR (AI assisted).pdf" @"/Users/mark/code/scheme-js-4/docs/Continuations from Generalized Stack Inspection.pdf" @"/Users/mark/code/scheme-js-4/docs/An Unexceptional Implementation of Continuations.pdf" ``` ### The initial prompt: The implementation of Scheme in this directory/project uses an interpreter. Generally interpreters don'…
- 2026-09-18 · `fde7a519` (main) · my prose: … Wasm gives you no continuation primitive, and you'd pay a boundary crossing on every interop call; **native-JS-stack + exception capture** (Scheme2JS, and the Pettyjohn/Marshall technique in your PDFs) — fastest when nothing captures, but multi-shot capture is expensive and full-fidelity debugging gets much harder. Marshall's real lesson still a…
- 2026-09-18 · `fde7a519` (main) · my prose: …d **the DevTools call stack *is* the Scheme call stack**. The second is precisely the design in your two attached papers — Pettyjohn's generalized stack inspection with Marshall's fix of replacing the exception with a distinguished return value. Marshall's own numbers support it: stack beats heap by up to 3x, and returning a sentinel beats throw…

### Thivierge & Feeley 2012

68 matches in 4 session(s), 2026-09-18 to 2026-10-18: my prose 39, session summary (mine) 16, web result 6, Mark's message 3, web lookup 2, my reasoning 2.

- 2026-09-18 · `fde7a519` (main) · my prose: …ndation: transpile to JavaScript, keep continuations reified Your requirement of full multi-shot `call/cc` narrows this sharply. The target is the Gambit-JS model from [Thivierge & Feeley (2012)](https://www.schemeworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf) — one JS function per lambda, explicit frame stack in a JS array, heapifica…
- 2026-09-18 · `fde7a519` (main) · my prose: … a source map, look at what DevTools actually shows. ## Two things I'd flag as genuinely unresolved **The native-stack design's normal-path cost on V8 is unmeasured.** Thivierge & Feeley measured the *exception-based* version at 18.5–96x slower on capture-heavy code, and Marshall's change targets exactly that weakness — but inferring that it the…
- 2026-09-18 · `fde7a519` (main) · Mark's message: …That all sounds good. Will that also include all eight tests from Thivierge & Feeley? If not, is there a reason not to include all eight?…

### Loitsch (exceptional continuations, Scheme2Js)

14 matches in 2 session(s), 2026-10-18 to 2026-10-18: web result 6, web lookup 4, my prose 4.

- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: Loitsch "Exceptional continuations in JavaScript" performance capture cost …
- 2026-10-18 · `89713c94` (main) · my prose: …s://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.ECOOP.2024.28) - [Stopify (PLDI 2018)](https://people.cs.umass.edu/~arjun/main/papers/2018-baxter-stopify.html) - [Loitsch, Exceptional Continuations in JavaScript](https://www.schemeworkshop.org/2007/procPaper4.pdf) - [Thivierge & Feeley, Scheme Workshop 2012](https://www.schemeworkshop.org…

### Stopify (Baxter et al. 2018)

20 matches in 2 session(s), 2026-10-18 to 2026-10-18: web result 14, my reasoning 2, web lookup 2, my prose 2.

- 2026-10-18 · `89713c94` (main) · my reasoning: …I still need to cover basic block versioning, generator/instrumentation-based continuations like Stopify, newer WebAssembly features (JSPI, stack switching, GC, tail calls), and self-specializing interpreters (Truffle-style, superinstructions). I'll research the current 202…
- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: Stopify continuations JavaScript performance overhead first-class continuations compiler …
- 2026-10-18 · `89713c94` (main) · my prose: …rkshop.org/2015/sfpw4-2015-saleil-feeley.pdf) - [Static Basic Block Versioning (ECOOP 2024)](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.ECOOP.2024.28) - [Stopify (PLDI 2018)](https://people.cs.umass.edu/~arjun/main/papers/2018-baxter-stopify.html) - [Loitsch, Exceptional Continuations in JavaScript](https://www.schemeworkshop.org…

### Hop / Scheme2Js

3 matches in 1 session(s), 2026-09-18 to 2026-09-18: web result 3.

- Only in web results, which are not quoted here.

### Whalesong

2 matches in 1 session(s), 2026-09-19 to 2026-09-19: my prose 2.

- 2026-09-19 · `fde7a519` (main) · my prose: …attern matching. Codegen is tree→string, which is what S-expressions are for. **The field is nearly unanimous.** Gambit, Chicken, Chez, Guile, Racket, Scheme2JS, Spock, Whalesong — all self-hosted. The Thivierge & Feeley backend this design is based on is written in Scheme. **It's the cheapest it will ever be.** 1,260 lines now, and the biggest …

### RacketScript

6 matches in 1 session(s), 2026-09-18 to 2026-09-18: web result 6.

- Only in web results, which are not quoted here.

### Chicken / Spock

39 matches in 5 session(s), 2026-09-18 to 2026-10-12: my prose 16, web result 14, my reasoning 5, subagent's report 4.

- 2026-09-18 · `fde7a519` (main) · my prose: …e stack in a JS array, heapification on capture. Their measured result: `fib35` in 0.80s on 2012 V8, 1.1–96x faster than Scheme2JS and 2.9–6.8x faster than the CPS-based Spock, with **zero overhead on code that never captures a continuation**. Ruled out: **bytecode VM** (you'd write an interpreter V8 can't optimize to avoid emitting JS it can…
- 2026-09-18 · `fde7a519` (main) · my prose: …surface, I'd suggest **explicit renaming** (`er-macro-transformer`, taking `(expr rename compare)`): fully hygienic, procedural, much smaller than `syntax-case`, and the Chicken/Chibi lineage — which fits, given `src/core/scheme/chibi/` is already in your tree. Keep `define-macro` as a clearly-marked non-hygienic legacy extension implemented on …
- 2026-09-19 · `fde7a519` (main) · my prose: …g is currently an `instanceof` chain; it wants pattern matching. Codegen is tree→string, which is what S-expressions are for. **The field is nearly unanimous.** Gambit, Chicken, Chez, Guile, Racket, Scheme2JS, Spock, Whalesong — all self-hosted. The Thivierge & Feeley backend this design is based on is written in Scheme. **It's the cheapest it…

### Clements / continuation marks

6 matches in 1 session(s), 2026-09-18 to 2026-09-18: web result 6.

- Only in web results, which are not quoted here.

### Hieb, Dybvig, Bruggeman (representing control / one-shot)

6 matches in 1 session(s), 2026-09-19 to 2026-09-19: my prose 4, session summary (mine) 2.

- 2026-09-19 · `fde7a519` (main) · session summary (mine): …ine for tail calls + cooperative unwind for capture (Pettyjohn et al. generalized stack inspection with Marshall's distinguished-return-value variant) - Multi-shot vs one-shot continuations; `dynamic-wind` common-ancestor discovery by **frame identity** - Assignment conversion (boxing mutable locals captured by closures) - ANF/CPS/CFG IR vs normalize…
- 2026-09-19 · `fde7a519` (main) · my prose: …actic environments resolve identifiers *during* expansion; explicit renaming hands the transformer a `rename` procedure precisely so resolution happens then. - **Dybvig, Hieb & Bruggeman (1992)** — marks and substitutions are expander bookkeeping. `id-binding` resolves at expansion time and the expander emits core-language forms. This is what…

### call-with.cc survey

14 matches in 2 session(s), 2026-09-18 to 2026-09-26: web result 8, web lookup 3, my prose 3.

- 2026-09-18 · `fde7a519` (main) · web lookup: …WebFetch: https://www.call-with.cc/post/state-of-scheme-to-javascript Summarize in detail: which Scheme-to-JavaScript compilers exist, how each handles call/cc and tail calls, and any performance measurem…
- 2026-09-18 · `fde7a519` (main) · my prose: …kshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf) · [WebAssembly proposals](https://github.com/WebAssembly/proposals) · [State of Scheme to JavaScript](https://www.call-with.cc/post/state-of-scheme-to-javascript) · [r7rs-benchmarks](https://github.com/ecraven/r7rs-benchmarks) · [Pettyjohn et al., *Continuations from Generalized Stack Inspection…

### gambscript / try.scheme.org

22 matches in 3 session(s), 2026-09-26 to 2026-10-07: my prose 13, web result 6, my reasoning 2, web lookup 1.

- 2026-09-26 · `f72bbe47` (main) · my prose: …One more source is exactly on point: the try.scheme.org issue comparing in-browser Scheme file sizes. Fetching it.…
- 2026-09-26 · `f72bbe47` (main) · my prose: …tables on import (task 38) is the lever if you ever want to be under 1 MB raw. Given your first users, I would not spend on size before the tier reaches them. Sources: [try.scheme.org file sizes issue](https://github.com/schemeorg-community/try.scheme.org/issues/3), [gambscript README](https://github.com/ultraschemer/gambscript/blob/master/README.md),…
- 2026-10-07 · `89713c94` (main) · my prose: …lus the reader, expander, library system, debugger and every standard library compiled, and fetches the compiler afterwards. - **The 11–22 MB in our assessment** is the [try.scheme.org](https://github.com/schemeorg-community/try.scheme.org/issues/3) browser REPL, which carries much more than a single program. - **The page times exclude the network,** s…


## Compiler techniques

### Waddell, Sarkar, Dybvig: Fixing Letrec

13 matches in 1 session(s), 2026-09-19 to 2026-09-20: my prose 10, session summary (mine) 3.

- 2026-09-19 · `fde7a519` (main) · my prose: …portability workaround into a position where it became an implementation constraint. **And going further: compilers deliberately recover exactly the property we lost.** Waddell, Sarkar & Dybvig, *"Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct"* (2005) is about analyzing `letrec` to classify bindi…
- 2026-09-19 · `fde7a519` (main) · my prose: …n-tail call is an ordinary JavaScript call."* **`macros.scm`** — the `letrec` note kept its full explanation (Petrofsky, the portability-vs-implementation argument, the Waddell/Sarkar/Dybvig citation) and lost only the trailing `(R38, R39)`. ## The line I drew I kept references to things a reader can actually go look at: benchmark names like …
- 2026-09-20 · `fde7a519` (main) · session summary (mine): …t 2016); resolution is an *expansion-time* operation in Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016) - `letrec` as a core form; Waddell/Sarkar/Dybvig "Fixing Letrec" (2005); Guile's `<fix>` node; Petrofsky's list-based `letrec` as a *portability* technique - Call-graph reachability safety analysis wit…

### Johnsson (lambda lifting)

28 matches in 3 session(s), 2026-09-20 to 2026-10-15: session summary (mine) 12, my prose 11, Mark's message 3, my reasoning 2.

- 2026-09-20 · `fde7a519` (main) · my prose: …pilation*, aborting the whole program instead of declining one definition. I capped and caught it (567 → 818 definitions compiled across the corpus), but the real fix is lambda lifting — now roadmap 2nd. **`read1` fails under the tier** (`read: port is closed`, 1/4 compiled). I verified it's identical with `strict` restored, so it predates this work —…
- 2026-09-21 · `fde7a519` (main) · Mark's message: …Go ahead with lambda lifting to raise coverage…
- 2026-09-21 · `fde7a519` (main) · Mark's message: …Hey, I only asked for the lambda lifting because you had suggested it as the next step 😉. I'm glad you did the measurements that you did and changed course! Go ahead with values and call-with-values, as you'…

### Assignment conversion / boxing

19 matches in 1 session(s), 2026-09-18 to 2026-09-22: my prose 12, session summary (mine) 7.

- 2026-09-18 · `fde7a519` (main) · my prose: …`threads` returns 0 — mutation through closures is broken under A, because re-entry restores locals into a *fresh* binding. This is exactly the assignment conversion the papers list as step 1. Let me implement it:…
- 2026-09-18 · `fde7a519` (main) · my prose: …ure is possible. A pays on the normal path, B pays in code size — that's the entire trade, and it's why A is slower despite emitting a quarter as much code. **Both need assignment conversion.** A re-entered procedure restores locals into a *fresh* binding, so a closure made earlier doesn't share it. `threads` silently returned 0 instead of 4000 until I boxed…
- 2026-09-22 · `fde7a519` (main) · my prose: …/` \| \| The two forms: fast form and resumable twin `($pc, $f)` \| R-log only \| \| The capture protocol: `UNWIND`, cooperative unwind, reification \| R-log only \| \| Boxing / assignment conversion \| R49 \| \| Lambda lifting via top-level factories \| R51 \| \| What lowering computes, and why it's partial on purpose \| `ir.scm` header \| \| The safety analysis: what's decl…

### Closure conversion

21 matches in 2 session(s), 2026-09-18 to 2026-10-05: web result 15, web lookup 3, my reasoning 1, Mark's message 1, my prose 1.

- 2026-09-18 · `fde7a519` (main) · Mark's message: …hey're registered, calling convention (do they take an args array? a continuation?). 4. Any existing compilation/analysis/caching, e.g. inline caches, constant folding, closure conversion, or precompiled library loading. Quote the key hot-path code verbatim (the eval loop, apply, variable lookup, arithmetic) — I need to see it exactly. Include file:line …
- 2026-09-18 · `fde7a519` (main) · my prose: …tic rewrite of `(obj.method args)` to `js-invoke`, not an optimization in the perf sense. There are **no** inline caches, no global-value cells, no constant folding, no closure conversion, no free-variable analysis, no arity specialization, no direct-call detection, no primitive inlining. `ROADMAP.md:400-417` lists only numeric-boundary tweaks; `ROADMAP.m…
- 2026-10-05 · `27fcb97e` (wt:nifty-nobel-34168a) · my reasoning: …he global. This could be happening in dynamic_wind_interop_tests, where thunks get invoked from JavaScript callbacks, which might explain the scoping going wrong. Maybe closure-conversion is mistakenly writing to the global `log` — that worktree named "registry-scope-leak" seems relevant. I want to test this by running dynamic_wind_interop_tests.scm along…

### Contification

11 matches in 3 session(s), 2026-09-23 to 2026-10-10: my reasoning 6, my prose 3, subagent's report 1, session summary (mine) 1.

- 2026-09-23 · `fde7a519` (main) · my reasoning: …o real speedup showed up (99–104 ms vs 103–114 ms) since `assq`'s loop closure/factory overhead dominates on short lists, matching the second planned optimization shape: contifying tail-called letrec lambdas into inline JS loops without closures. Before building that, I'll A/B the first part against the canonical benchmarks where long loops shou…
- 2026-09-23 · `fde7a519` (main) · my prose: …Adding the contification tests first: what the lowering marks for inlining, the resulting code shape (no factory, no `TailCall` at all), and differential cases for nested loops.…
- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · my prose: …9-21, in docs/r7rs_benchmark_results.md (docs/r7rs_benchmark_results.md)), six more compiler tasks landed (18–27 in docs/compiler_plan.md (docs/compiler_plan.md): loop contification, primitive guards, the Scheme emitter rewrite, cell-based globals, `case`/flonum/vector codegen, direct tail calls, deep recursion), and every class moved substantially:…

### Flanagan et al. (ANF)

6 matches in 1 session(s), 2026-09-18 to 2026-09-19: my prose 4, session summary (mine) 2.

- 2026-09-18 · `fde7a519` (main) · my prose: …aptured as a reified frame array means you cannot naively compile to JS closures that use the JS call stack — any compiler must either keep the explicit stack, use a CPS/A-normal-form target with heap continuations, or accept a downgrade (escape-only continuations). Note `RaiseNode` (`ast_nodes.js:609-683`) does a **linear scan of the whole fsta…
- 2026-09-18 · `fde7a519` (main) · my prose: …lCall`, so mixed-tier mutual tail recursion works in both directions with no boundary code. That second choice also means I departed from the plan: Stage 2b called for "ANF or CPS over a control-flow graph". Increment 1 lowers to a normalized tree recording only tail position and local-vs-global. I've logged that as **R16** with the CFG def…
- 2026-09-19 · `fde7a519` (main) · session summary (mine): …ot vs one-shot continuations; `dynamic-wind` common-ancestor discovery by **frame identity** - Assignment conversion (boxing mutable locals captured by closures) - ANF/CPS/CFG IR vs normalized-tree IR with tail-position + local/global classification - Source maps, `x_google_ignoreList`, Chrome custom object formatters (`window.devto…

### Adams & Dybvig (equality on trees and graphs; the pattern also catches "type recovery")

15 matches in 3 session(s), 2026-10-02 to 2026-10-16: my reasoning 7, session summary (mine) 6, my prose 2.

- 2026-10-02 · `6912fffd` (wt:modest-hertz-f88b92) · my reasoning: …I need a cycle-safe equal? implementation. The Adams & Dybvig approach is the standard: do a fast bounded tree comparison first, and only fall back to a union-find-based comparison if the bound is exhausted, keeping common…
- 2026-10-02 · `6912fffd` (wt:modest-hertz-f88b92) · my reasoning: …I'll implement the Adams/Dybvig cycle-safe `equal?` approach, which compares as a tree until a node budget runs out, then falls back to union-find using an `eq?`-keyed table. First I'll check wh…
- 2026-10-15 · `89713c94` (main) · my prose: … `new Function` is allowed, with the generic ones kept for strict CSP. It went from 6.5 s to 1.33 s. - **117, `equal?`.** It now interleaves tree and graph comparison as Adams and Dybvig do, and walks pairs in a loop so deep car chains use no stack. The `equal` benchmark went from 10.4 s to 1.9 s built ahead of time, now faster than Racket. - …

### Futamura / partial evaluation

3 matches in 1 session(s), 2026-09-19 to 2026-09-20: my prose 3.

- 2026-09-19 · `fde7a519` (main) · my prose: …day's run: \| program \| what it is \| tier speedup \| compiled \| \|---\|---\|---\|---\| \| `scheme` \| **a Scheme interpreter written in Scheme** \| 1.04x \| 27/112 \| \| `peval` \| a partial evaluator \| 1.35x \| 21/43 \| \| `earley` \| a parser \| 0.99x \| 0/8 \| \| `browse` \| symbolic pattern matching \| 0.99x \| 6/19 \| \| — \| **`list` class overall** \| **1.13x** \| — \| So bo…
- 2026-09-20 · `fde7a519` (main) · my prose: …ore 2b \| now \| \|---\|---\|---\| \| `list` class \| 1.60x \| **1.92x** \| \| `scheme` (a Scheme interpreter in Scheme) \| 1.09x, 32/112 compiled \| **1.30x, 74/112** \| \| `peval` (a partial evaluator) \| 1.17x, 14/43 \| **1.21x, 19/43** \| **That falsifies the hypothesis the deferral rested on.** On `scheme`, coverage went 32 → 74 definitions — 2.3x more compiled — a…

### Reynolds / defunctionalization

4 matches in 2 session(s), 2026-10-07 to 2026-10-07: web result 4.



## Macros and hygiene

### Kohlbecker et al. 1986 (hygiene)

5 matches in 1 session(s), 2026-09-19 to 2026-09-20: my prose 4, session summary (mine) 1.

- 2026-09-19 · `fde7a519` (main) · my prose: …hat the research says **Resolution is an expansion-time operation in every system in that reference list.** None of them carries hygiene information into run time. - **Kohlbecker, Friedman, Felleisen & Duba (1986)** — expansion *is* renaming. The output is an ordinary alpha-renamed program; nothing hygiene-related survives. - **Clinger & Rees, "M…
- 2026-09-19 · `fde7a519` (main) · my prose: … On the research question Unambiguous, and your own `docs/hygiene.md` already said it: **resolution completes during expansion in every system in its reference list** — Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016). The pipeline is always `expander → fully-expanded core → compiler`, and the compiler never rece…
- 2026-09-20 · `fde7a519` (main) · session summary (mine): …on stdin; self-timing with `current-jiffy`; per-implementation count calibration - Sets-of-scopes hygiene (Flatt 2016); resolution is an *expansion-time* operation in Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016) - `letrec` as a core form; Waddell/Sarkar/Dybvig "Fixing Letrec" (2005); Guile's `<fix>` node…

### Clinger & Rees 1991 (macros that work)

7 matches in 1 session(s), 2026-09-19 to 2026-09-20: my prose 6, session summary (mine) 1.

- 2026-09-19 · `fde7a519` (main) · my prose: …e. - **Kohlbecker, Friedman, Felleisen & Duba (1986)** — expansion *is* renaming. The output is an ordinary alpha-renamed program; nothing hygiene-related survives. - **Clinger & Rees, "Macros That Work" (1991)** — syntactic environments resolve identifiers *during* expansion; explicit renaming hands the transformer a `rename` procedure precisely so r…
- 2026-09-19 · `fde7a519` (main) · my prose: … Unambiguous, and your own `docs/hygiene.md` already said it: **resolution completes during expansion in every system in its reference list** — Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016). The pipeline is always `expander → fully-expanded core → compiler`, and the compiler never receives a syntax object. So the q…
- 2026-09-20 · `fde7a519` (main) · session summary (mine): … `current-jiffy`; per-implementation count calibration - Sets-of-scopes hygiene (Flatt 2016); resolution is an *expansion-time* operation in Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016) - `letrec` as a core form; Waddell/Sarkar/Dybvig "Fixing Letrec" (2005); Guile's `<fix>` node; Petrofsky's list-based `letr…

### Flatt 2016 (sets of scopes)

16 matches in 3 session(s), 2026-09-18 to 2026-10-05: my prose 10, session summary (mine) 6.

- 2026-09-18 · `fde7a519` (main) · my prose: … nothing else depends on it. ## Hygienic macros — the problem isn't hygiene Your `syntax-rules` is *already* fully hygienic, via `SyntaxObject` and scope sets — that's Flatt's *Binding as Sets of Scopes*, the modern correct answer and the hardest part. It's done. The actual defect is **conflating compile time with run time**. The fix is pha…
- 2026-09-19 · `fde7a519` (main) · my prose: …ons are expander bookkeeping. `id-binding` resolves at expansion time and the expander emits core-language forms. This is what Chez, Guile (psyntax) and Vicare ship. - **Flatt (2016)**, the model this project uses — scope sets are *expander state*. Maximal-subset matching is performed by the expander. Racket's `expand` produces fully-expanded …
- 2026-09-19 · `fde7a519` (main) · my prose: …already said it: **resolution completes during expansion in every system in its reference list** — Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016). The pipeline is always `expander → fully-expanded core → compiler`, and the compiler never receives a syntax object. So the question doesn't really arise in the …

### Culpepper (macro stepper)

118 matches in 2 session(s), 2026-10-08 to 2026-10-08: web result 106, my prose 12.

- 2026-10-08 · `89713c94` (main) · my prose: …cond call. On its first call it runs in the interpreter, which DevTools would skip. **Macros**, and how others handle them: - **Racket** keeps two separate tools. Its [macro stepper](https://docs.racket-lang.org/macro-debugger/) is an expansion-time tool: it shows expansion as a sequence of rewriting steps you move through forwards and backwards. It…

### Felleisen

2 matches in 1 session(s), 2026-09-19 to 2026-09-19: my prose 2.

- 2026-09-19 · `fde7a519` (main) · my prose: … **Resolution is an expansion-time operation in every system in that reference list.** None of them carries hygiene information into run time. - **Kohlbecker, Friedman, Felleisen & Duba (1986)** — expansion *is* renaming. The output is an ordinary alpha-renamed program; nothing hygiene-related survives. - **Clinger & Rees, "Macros That Work" (199…

### Ikarus / Vicare

2 matches in 1 session(s), 2026-09-19 to 2026-09-19: my prose 2.

- 2026-09-19 · `fde7a519` (main) · my prose: …ks and substitutions are expander bookkeeping. `id-binding` resolves at expansion time and the expander emits core-language forms. This is what Chez, Guile (psyntax) and Vicare ship. - **Flatt (2016)**, the model this project uses — scope sets are *expander state*. Maximal-subset matching is performed by the expander. Racket's `expand` produces…

### Clinger (other work)

5 matches in 1 session(s), 2026-09-19 to 2026-09-20: my prose 4, session summary (mine) 1.

- 2026-09-19 · `fde7a519` (main) · my prose: …e. - **Kohlbecker, Friedman, Felleisen & Duba (1986)** — expansion *is* renaming. The output is an ordinary alpha-renamed program; nothing hygiene-related survives. - **Clinger & Rees, "Macros That Work" (1991)** — syntactic environments resolve identifiers *during* expansion; explicit renaming hands the transformer a `rename` procedure precise…
- 2026-09-19 · `fde7a519` (main) · my prose: … Unambiguous, and your own `docs/hygiene.md` already said it: **resolution completes during expansion in every system in its reference list** — Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016). The pipeline is always `expander → fully-expanded core → compiler`, and the compiler never receives a syntax object. S…
- 2026-09-20 · `fde7a519` (main) · session summary (mine): … `current-jiffy`; per-implementation count calibration - Sets-of-scopes hygiene (Flatt 2016); resolution is an *expansion-time* operation in Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016) - `letrec` as a core form; Waddell/Sarkar/Dybvig "Fixing Letrec" (2005); Guile's `<fix>` node; Petrofsky's list-base…

### Dybvig (other work)

25 matches in 4 session(s), 2026-09-19 to 2026-10-16: my prose 10, session summary (mine) 8, my reasoning 7.

- 2026-09-19 · `fde7a519` (main) · my prose: …* — syntactic environments resolve identifiers *during* expansion; explicit renaming hands the transformer a `rename` procedure precisely so resolution happens then. - **Dybvig, Hieb & Bruggeman (1992)** — marks and substitutions are expander bookkeeping. `id-binding` resolves at expansion time and the expander emits core-language forms. This i…
- 2026-09-19 · `fde7a519` (main) · my prose: …own `docs/hygiene.md` already said it: **resolution completes during expansion in every system in its reference list** — Kohlbecker et al. (1986), Clinger & Rees (1991), Dybvig et al. (1992), Flatt (2016). The pipeline is always `expander → fully-expanded core → compiler`, and the compiler never receives a syntax object. So the question doesn't…
- 2026-09-19 · `fde7a519` (main) · my prose: …ound into a position where it became an implementation constraint. **And going further: compilers deliberately recover exactly the property we lost.** Waddell, Sarkar & Dybvig, *"Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct"* (2005) is about analyzing `letrec` to classify bindings — unassigned-…


## Dynamic-language VMs and JIT

### BBV (Chevalier-Boisvert, Saleil, Melançon)

44 matches in 2 session(s), 2026-10-18 to 2026-10-18: web result 30, my prose 6, my reasoning 4, web lookup 4.

- 2026-10-18 · `89713c94` (main) · my reasoning: …I still need to cover basic block versioning, generator/instrumentation-based continuations like Stopify, newer WebAssembly features (JSPI, stack switching, GC, tail calls), and self-specializing interpreters (Truf…
- 2026-10-18 · `89713c94` (main) · my reasoning: …Found that WebAssembly's native stack switching is now flag-gated in Chrome 148 and Node canaries, and that basic block versioning's type-test removal is largely redundant on V8 given its own speculation plus task 124's cheap tests. I'll continue researching start-up snapshots and how other JS-compi…
- 2026-10-18 · `89713c94` (main) · my prose: …ts stack switching ships without a flag. It's behind one in Chrome 148 now. That's the only route to fast continuations, which are 34× behind Chez. Not recommended now: basic block versioning (V8 already does that work), continuations built on generators (slower on every call), and Node start-up snapshots. Decisions for you: - **137's fix.** Share whole lib…

### Feeley & Lapalme 1987 (closures for code generation)

15 matches in 2 session(s), 2026-10-18 to 2026-10-19: web result 8, web lookup 4, my prose 3.

- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: Feeley Lapalme "Using closures for code generation" closure compilation interpreter speedup …
- 2026-10-18 · `89713c94` (main) · my prose: …meworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf) - [Truffle DSL (GPCE 2014)](https://lafo.ssw.uni-linz.ac.at/pub/papers/2014_GPCE_TruffleDSL.pdf) - [Feeley & Lapalme 1987](https://ftp.math.utah.edu/pub/tex/bib/idx/complngs/12/1/47_66.html) - [Guile Hoot status](https://files.spritely.institute/docs/guile-hoot/0.8.0/Status.html) - [js…
- 2026-10-19 · `b7ef4476` (main) · my prose: …e step only while stepping. - Estimate: 1.1–1.2x for ordinary runs, and much more under the debugger with breakpoints set. 4. **Full closure compilation** (Feeley and Lapalme's design, as Gambit's interpreter and Petite Chez use): turn the AST into JavaScript closures once and run them on the native stack. - Continuations and deep recursio…

### Würthinger / self-optimizing AST

8 matches in 2 session(s), 2026-10-18 to 2026-10-18: web result 6, web lookup 2.

- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: self-optimizing AST interpreter JavaScript node rewriting type specialization Truffle-style performance dynamic language …

### Truffle / Graal

26 matches in 2 session(s), 2026-10-18 to 2026-10-18: web result 18, my reasoning 4, web lookup 2, my prose 2.

- 2026-10-18 · `89713c94` (main) · my reasoning: …ning, generator/instrumentation-based continuations like Stopify, newer WebAssembly features (JSPI, stack switching, GC, tail calls), and self-specializing interpreters (Truffle-style, superinstructions). I'll research the current 2026 status of each. …
- 2026-10-18 · `89713c94` (main) · my reasoning: …I'll fix the two citation issues — the uncertain title for the Thivierge and Feeley 2012 paper and the venue mismatch (Truffle source lists SPLASH 2012, not DLS) — then add the plan's rows and note. …
- 2026-10-18 · `89713c94` (main) · my prose: …/www.schemeworkshop.org/2007/procPaper4.pdf) - [Thivierge & Feeley, Scheme Workshop 2012](https://www.schemeworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf) - [Truffle DSL (GPCE 2014)](https://lafo.ssw.uni-linz.ac.at/pub/papers/2014_GPCE_TruffleDSL.pdf) - [Feeley & Lapalme 1987](https://ftp.math.utah.edu/pub/tex/bib/idx/complngs/12/1/4…

### Self / Hölzle / Ungar / Chambers (inline caches, maps)

15 matches in 5 session(s), 2026-09-18 to 2026-10-17: my reasoning 9, my prose 5, Mark's message 1.

- 2026-09-18 · `fde7a519` (main) · Mark's message: …es/` — how many primitives, how they're registered, calling convention (do they take an args array? a continuation?). 4. Any existing compilation/analysis/caching, e.g. inline caches, constant folding, closure conversion, or precompiled library loading. Quote the key hot-path code verbatim (the eval loop, apply, variable lookup, arithmetic) — I ne…
- 2026-09-18 · `fde7a519` (main) · my prose: …)` trampoline. Every AST node and every continuation frame is a JS object with a `step(registers, interpreter)` method. There is **no compiler, no lexical addressing, no inline caching, and no constant folding anywhere in the codebase.** Current benchmark numbers I just measured on this machine (`node benchmarks/run_benchmarks.js`): ``` sum-to-1M:…
- 2026-10-17 · `89713c94` (main) · my prose: …med run changed an iteration from 33.2 ms to only 32.9, against 27.9 built ahead of time. - The procedures' code is the same in the prebuilt table and the build. - Their inline caches are monomorphic in both. - Each hot procedure deoptimizes only one to three times. **The cause.** In-process, each library procedure is made three times from one tabl…

### Deoptimization / OSR

37 matches in 5 session(s), 2026-09-18 to 2026-10-17: my prose 24, my reasoning 11, session summary (mine) 2.

- 2026-09-18 · `fde7a519` (main) · my prose: …istic targets are (a) compile to JS with a CPS/heap-continuation calling convention (correct, ~5–20× faster, big rewrite), or (b) compile hot procedures to direct JS and deoptimize/bail to the interpreter when a continuation is captured within them (the `dynamic-wind`/`call/cc` machinery already has the notion of unwinding via thrown `Continuation…
- 2026-09-26 · `f72bbe47` (main) · my prose: …wser REPL. I established it by reading `interpreter.js`, not by running a session. **3. The tier has reached no user after 27 tasks.** Task 30 is gated on per-procedure deoptimization, which is itself undesigned. A v1 policy of "debugger enabled, so user code runs interpreted" satisfies full fidelity by default with almost no code and unblocks 30…
- 2026-09-27 · `fde7a519` (main) · my prose: … local closure, made fresh each time `main` is called, so the counter on `main` never gets past 1. - Switching the loop that's already running is what JIT compilers call on-stack replacement. The tier only compiles top-level procedures today, so that would be new work. - A loop written at the top level is already covered: task 35 compiles top-level expressio…

### V8 tiers (Ignition/Sparkplug/Maglev/TurboFan)

33 matches in 4 session(s), 2026-09-18 to 2026-10-18: my reasoning 18, web result 8, my prose 5, web lookup 2.

- 2026-09-18 · `fde7a519` (main) · my prose: …ames.js`), so it is an IC-miss / dictionary lookup on essentially every step. The `try`/`catch` *inside* the loop body also inhibits some V8 optimizations (though modern TurboFan handles this better than it used to). `runAsync` (`interpreter.js:440-534`) is a near-duplicate of the same loop with a step counter and `await` yield — two copies of t…
- 2026-10-10 · `89713c94` (main) · my prose: …Still too big for TurboFan. Measuring how big `execute`'s generated function actually is.…
- 2026-10-10 · `89713c94` (main) · my prose: …`execute`'s optimized form is about 112 KB of source, above what TurboFan will take. Before shrinking it, a quick experiment: raise V8's size limit, to see how fast this design runs once optimized.…

### PyPy

1 matches in 1 session(s), 2026-09-26 to 2026-09-26: web result 1.



## WebAssembly, source maps and other compile-to-the-web systems

### WebAssembly stack switching / JSPI / WasmGC

170 matches in 3 session(s), 2026-09-18 to 2026-10-18: web result 119, web lookup 30, my prose 13, my reasoning 6, session summary (mine) 2.

- 2026-09-18 · `fde7a519` (main) · my prose: … on code that never captures a continuation**. Ruled out: **bytecode VM** (you'd write an interpreter V8 can't optimize to avoid emitting JS it can); **WebAssembly** — [stack switching is still Phase 3](https://github.com/WebAssembly/proposals), so Wasm gives you no continuation primitive, and you'd pay a boundary crossing on every interop call; **nati…
- 2026-10-16 · `89713c94` (main) · my prose: … Among Schemes on V8 we're still ahead: built ahead of time, ours takes 0.86× the time of Gambit's JavaScript on continuations. One thing could change this: WebAssembly stack switching. It isn't available yet, and the design notes say to revisit when it is. Back to task 133: the procedures print as `#<procedure …>`, so I'll ask for the JavaScript func…
- 2026-10-18 · `89713c94` (main) · my prose: …JavaScript. 3. **Measure how much time programs actually spend interpreted (task 140)** before deciding on a faster evaluator. 4. **A WebAssembly backend** only once its stack switching ships without a flag. It's behind one in Chrome 148 now. That's the only route to fast continuations, which are 34× behind Chez. Not recommended now: basic block versio…

### Hoot

140 matches in 4 session(s), 2026-09-18 to 2026-10-18: web result 118, web lookup 14, my prose 6, subagent's report 2.

- 2026-09-26 · `f72bbe47` (main) · my prose: …ig file", slow load; no figure given \| \| Brython \| 869 KB minified plus 4.55 MB stdlib \| \| Pyodide \| about 6.4 MB for a minimal REPL (2021); 24.6 MB full build \| \| Guile Hoot \| designed to avoid multi-megabyte hello world; no figure found \| Scheme-JS sits between the small interpreters and the heavyweight runtimes. That is fine for embedding…
- 2026-10-12 · `89713c94` (main) · my prose: … Not supported by any script. \| \| Scheme48 \| 1.9.2 is in the Cellar but **not linked onto PATH**: `/opt/homebrew/Cellar/scheme48/1.9.2/bin/scheme48`. R5RS-era. \| \| Guile Hoot \| 0.4.1 is in the Cellar, but its `guile` 3.0.10 dependency is **missing**, so it is unusable. \| \| Chez (standalone), Chibi, Guile, Chicken (`csi`/`csc`), Gauche, MIT, L…
- 2026-10-18 · `89713c94` (main) · my prose: …tps://lafo.ssw.uni-linz.ac.at/pub/papers/2014_GPCE_TruffleDSL.pdf) - [Feeley & Lapalme 1987](https://ftp.math.utah.edu/pub/tex/bib/idx/complngs/12/1/47_66.html) - [Guile Hoot status](https://files.spritely.institute/docs/guile-hoot/0.8.0/Status.html) - [js_of_ocaml effects, JSPI and stack switching](https://ocaml.org/p/js_of_ocaml/6.4.1/doc/e…

### js_of_ocaml / wasm_of_ocaml

114 matches in 2 session(s), 2026-10-07 to 2026-10-18: web result 104, web lookup 6, my prose 4.

- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: wasm_of_ocaml performance compared to js_of_ocaml effect handlers JSPI CPS 2025 …
- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: js_of_ocaml generated JavaScript performance relative to native OCaml benchmarks tail calls trampolines …
- 2026-10-18 · `89713c94` (main) · my prose: …me 1987](https://ftp.math.utah.edu/pub/tex/bib/idx/complngs/12/1/47_66.html) - [Guile Hoot status](https://files.spritely.institute/docs/guile-hoot/0.8.0/Status.html) - [js_of_ocaml effects, JSPI and stack switching](https://ocaml.org/p/js_of_ocaml/6.4.1/doc/effects.html) - [V8 closure counting for context specialization](https://codereview.chromium…

### Schism

6 matches in 2 session(s), 2026-10-18 to 2026-10-18: web result 4, web lookup 2.

- 2026-10-18 · `89713c94` (main) · web lookup: …WebSearch: Scheme compiler WebAssembly GC tail calls continuations JavaScript interop cost 2025 Schism Hoot Racket …

### Ribbit

30 matches in 1 session(s), 2026-09-18 to 2026-09-18: web result 27, web lookup 3.

- 2026-09-18 · `fde7a519` (main) · web lookup: …WebSearch: Scheme to JavaScript compiler call/cc performance Gambit Ribbit Hoot benchmark …

### Pyodide / Brython / Skulpt

43 matches in 1 session(s), 2026-09-26 to 2026-09-26: web result 34, my prose 5, web lookup 3, Mark's message 1.

- 2026-09-26 · `f72bbe47` (main) · Mark's message: …are about it? 6. I'm honestly not sure how much the bundle size matters. Do we know what the bundle size is for other Scheme's, or perhaps other dynamic languages (e.g. Pyodide/PyScript) that can be used in browsers?…
- 2026-09-26 · `f72bbe47` (main) · web lookup: …WebSearch: Pyodide download size MB pyodide.asm.wasm python stdlib initial load …
- 2026-09-26 · `f72bbe47` (main) · my prose: … \| LIPS \| about 150 KB JS plus 100 KB Scheme \| \| Gambit JS backend, browser REPL \| 11 MB to 22 MB \| \| Chibi via Emscripten \| "a big file", slow load; no figure given \| \| Brython \| 869 KB minified plus 4.55 MB stdlib \| \| Pyodide \| about 6.4 MB for a minimal REPL (2021); 24.6 MB full build \| \| Guile Hoot \| designed to avoid multi-megabyte hello wo…

### Scala.js / Emscripten

6 matches in 3 session(s), 2026-09-18 to 2026-09-26: web result 4, my reasoning 1, my prose 1.

- 2026-09-26 · `f72bbe47` (main) · my prose: …B compiler on demand \| \| BiwaScheme 0.7.1 \| about 250 KB \| \| LIPS \| about 150 KB JS plus 100 KB Scheme \| \| Gambit JS backend, browser REPL \| 11 MB to 22 MB \| \| Chibi via Emscripten \| "a big file", slow load; no figure given \| \| Brython \| 869 KB minified plus 4.55 MB stdlib \| \| Pyodide \| about 6.4 MB for a minimal REPL (2021); 24.6 MB full build \| \|…
- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · my reasoning: …No Emscripten or WASM found in the Gambit install, but `_gambit.js` shows the JS backend is usable. I'll test `gsc -target js` on `fib`, a quick job that won't interfere with the back…

### ClojureScript

3 matches in 1 session(s), 2026-09-18 to 2026-09-18: my prose 3.

- 2026-09-18 · `fde7a519` (main) · my prose: …rical weakness. Three smaller gaps close cheaply: Scheme values rendering as `{car, cdr}` → Chrome **custom object formatters** (`window.devtoolsFormatters`, same trick ClojureScript and Dart use); scope panel showing compiled names → source-map `names` plus your compile-time rib tables; DevTools console evaluating JS not Scheme → expose a `$scm("(+ …

### Source maps (TC39 / scopes proposal)

52 matches in 2 session(s), 2026-10-08 to 2026-10-15: my prose 24, session summary (mine) 14, web result 8, my reasoning 4, web lookup 2.

- 2026-10-08 · `89713c94` (main) · my prose: …anpages.org/gsi) - [Expanding Guile macros one step at a time](https://systemreboot.net/post/expanding-guile-macros-one-step-at-a-time) - [ECMA-426 source map proposals (tc39/source-map)](https://github.com/tc39/source-map) - [@chrome-devtools/source-map-scopes-codec](https://jsr.io/@chrome-devtools/source-map-scopes-codec@0.9.0) - [devtools-frontend: r…
- 2026-10-09 · `89713c94` (main) · my prose: …in one function share a name. Names JavaScript can't hold get a close spelling (`found?` → `found_p`, say). These work in every DevTools and in Node stack traces. - **Source-map scopes as well**, for exact names and hidden temporaries once the experiment is on, or once Chrome enables it by default. - The renaming touches the emitter widely, since na…
- 2026-10-09 · `89713c94` (main) · my prose: …ted code is a little smaller (the compiler's own drops from 3480 KB to 3293 KB). No JavaScript under `src/` was added. **Still to do in 84:** - the other half of names: source-map scopes, for exact names and hidden temporaries. Chrome 146 reads them only with its experiment turned on. - (c) the macro policy - (d) compiling the user's code before its firs…


## Benchmarks

### ecraven r7rs-benchmarks

124 matches in 4 session(s), 2026-09-18 to 2026-10-14: my prose 80, subagent's report 14, web result 12, session summary (mine) 10, my reasoning 4, session brief (mine) 4.

- 2026-09-18 · `fde7a519` (main) · my prose: …df) · [WebAssembly proposals](https://github.com/WebAssembly/proposals) · [State of Scheme to JavaScript](https://www.call-with.cc/post/state-of-scheme-to-javascript) · [r7rs-benchmarks](https://github.com/ecraven/r7rs-benchmarks) · [Pettyjohn et al., *Continuations from Generalized Stack Inspection*](https://www2.ccs.neu.edu/racket/pubs/icfp05-pcmkf.pd…
- 2026-09-18 · `fde7a519` (main) · my prose: …slower* at larger sizes. Same code, opposite conclusion. 7. **V8 only, one machine** — despite browsers being a constraint. ## What would actually settle it - **Pull [`ecraven/r7rs-benchmarks`](https://github.com/ecraven/r7rs-benchmarks)** (Larceny/Gabriel lineage, community-validated). My own Stage 0 plan said "consider pulling a subset" and …
- 2026-09-18 · `fde7a519` (main) · my prose: …oduce a benchmark that runs and gives plausible timings while measuring something else. The better route is the one already in the plan: pull canonical sources from **[`ecraven/r7rs-benchmarks`](https://github.com/ecraven/r7rs-benchmarks)**, which is the Larceny/Gabriel lineage the paper itself drew from. That removes both my OCR and my judgeme…

### Gabriel benchmarks

29 matches in 3 session(s), 2026-09-18 to 2026-10-14: my prose 20, web result 9.

- 2026-09-18 · `fde7a519` (main) · my prose: …er. It's the primitive-level inlining that's suspect. ## What the suite does get right Not everything is wrong with it. Four of the eight come from Thivierge & Feeley (Gabriel/Gambit lineage), so they were chosen by someone else and are comparable to published numbers. All eight are verified by three-way agreement with Gambit and Racket. And t…
- 2026-09-18 · `fde7a519` (main) · my prose: …35`, `nqueens12`, `oddeven`, `ctak`, `contfib30`, `btsearch2000`, `threads10`. Seven. Our suite has all seven by name, plus `tak`, which I added myself — it's a classic Gabriel benchmark, not from their paper. So my docs saying "four drawn from Thivierge & Feeley" was simply wrong, and stated inconsistently (one place in `CHANGES.md` says "fou…
- 2026-09-19 · `fde7a519` (main) · my prose: …Step 2 is done. Here's what it produced. ## The suite `benchmarks/r7rs/` — 51 programs from the Gabriel/Gambit lineage via Larceny and `ecraven/r7rs-benchmarks`, pinned to an upstream commit. Two entry points: ```bash npm run benchmark:r7rs ``` ```bash npm run benchmark:r…

### Larceny

35 matches in 4 session(s), 2026-09-18 to 2026-10-14: my prose 21, web result 6, my reasoning 4, subagent's report 4.

- 2026-09-18 · `fde7a519` (main) · my prose: …e machine** — despite browsers being a constraint. ## What would actually settle it - **Pull [`ecraven/r7rs-benchmarks`](https://github.com/ecraven/r7rs-benchmarks)** (Larceny/Gabriel lineage, community-validated). My own Stage 0 plan said "consider pulling a subset" and I didn't — that was a mistake, because it replaces *my* judgement with th…
- 2026-09-18 · `fde7a519` (main) · my prose: …. The better route is the one already in the plan: pull canonical sources from **[`ecraven/r7rs-benchmarks`](https://github.com/ecraven/r7rs-benchmarks)**, which is the Larceny/Gabriel lineage the paper itself drew from. That removes both my OCR and my judgement from the loop, and it's where the missing string/vector/record/flonum workloads liv…
- 2026-09-19 · `fde7a519` (main) · my prose: …Step 2 is done. Here's what it produced. ## The suite `benchmarks/r7rs/` — 51 programs from the Gabriel/Gambit lineage via Larceny and `ecraven/r7rs-benchmarks`, pinned to an upstream commit. Two entry points: ```bash npm run benchmark:r7rs ``` ```bash npm run benchmark:r7rs-implementations ``` Th…


## Implementations measured or compared against

### Gambit

1117 matches in 7 session(s), 2026-09-18 to 2026-10-19: my prose 535, subagent's report 139, my reasoning 136, web result 115, session summary (mine) 101, session brief (mine) 60, Mark's message 18, web lookup 13.

- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · my prose: …/r7rs_benchmark_results.md] (docs/r7rs_benchmark_results.md) — nothing is committed yet, it's just an edit in this worktree for you to review. I did **not** re-run the vs-Gambit/Racket comparison (`compare_r7rs.js`, needs those installed and takes longer) — that's still the 2026-09-18/21 numbers and is plan task 36 ("The compiled tier against Ga…
- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · Mark's message: …Since the benchmark code hasn't changed, you shouldn't need to rerun the Gambit/Racket numbers in order to revise the table comparing the current compiler performance vs Gambit/Racket. You just need to use the latest Scheme-JS numbers that you just…
- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · Mark's message: …Sure, rerun gsi and racket. Also, it's not clear in the `r7rs_benchmark_results.md` doc what exactly we're running and comparing? Is it running our compiled interpreter on compiled be…

### Chez Scheme

285 matches in 7 session(s), 2026-09-19 to 2026-10-19: my prose 159, my reasoning 94, session summary (mine) 18, subagent's report 8, session brief (mine) 6.

- 2026-10-12 · `89713c94` (main) · my prose: …The README doesn't record how upstream runs Chez, Chibi or Guile. Before installing, checking whether Guile's install would upgrade any library you already have.…
- 2026-10-12 · `89713c94` (main) · my prose: …Every column is available, with its clock. I'll note Chez's real resolution in that listing, then do the dry run (S9): four programs at a short target, interrupted partway, then resumed.…
- 2026-10-12 · `89713c94` (main) · my prose: …sjs-ahead`: built with `repl.js --build`. - **The other columns:** - Gambit (interpreter, C, JavaScript). - Racket CS in machine-code, JIT and interpreter modes. - Chez and Petite Chez, both on upstream's Petite wrapper, because Chez 10 has no R7RS libraries. - Chibi. - Guile, compiled with `-O3` and interpreting. - BiwaScheme, an…

### Racket (CS/BC)

461 matches in 8 session(s), 2026-09-18 to 2026-10-18: my prose 243, my reasoning 68, session summary (mine) 59, subagent's report 50, session brief (mine) 16, web result 15, Mark's message 8, web lookup 2.

- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · my prose: …enchmark_results.md] (docs/r7rs_benchmark_results.md) — nothing is committed yet, it's just an edit in this worktree for you to review. I did **not** re-run the vs-Gambit/Racket comparison (`compare_r7rs.js`, needs those installed and takes longer) — that's still the 2026-09-18/21 numbers and is plan task 36 ("The compiled tier against Gambit, R…
- 2026-09-26 · `b9bcacfe` (wt:compiler-benchmark-comparisons-e8c71f) · Mark's message: …Since the benchmark code hasn't changed, you shouldn't need to rerun the Gambit/Racket numbers in order to revise the table comparing the current compiler performance vs Gambit/Racket. You just need to use the latest Scheme-JS numbers that you just ran.…
- 2026-10-12 · `89713c94` (main) · Mark's message: …marks should be against the other versions of Scheme that we have access to: * Gambit-C interpreter * Gambit-C compiler * Gambit-JS interpreter * Gambit-JS compiler * Racket-CS interpreter * Racket-CS compiler All of the above should be compared with the corresponding versions/configurations of Scheme-JS. I realize that we may not have al…

### Chibi

291 matches in 11 session(s), 2026-09-18 to 2026-10-15: my prose 136, my reasoning 121, session summary (mine) 16, subagent's report 12, web result 4, session brief (mine) 2.

- 2026-09-30 · `33a3919e` (wt:intelligent-kapitsa-2c22a8) · my prose: …the same kind of loss as a number's exactness, and `docs/Interoperability.md` doesn't mention it for characters. This conversion is also why the bug went unnoticed: the Chibi runner's rescue converts both sides to JavaScript, where `#\a` and `"a"` are both `"a"`. Continuing the task: `parsing` now passes in both tiers; `read0` still doesn't …
- 2026-09-30 · `33a3919e` (wt:intelligent-kapitsa-2c22a8) · my prose: … a value. **Fixes this needed.** `read-char` and `peek-char` returned one-character strings, not characters, on every port. That was already listed in `ROADMAP.md`, and Chibi's test of it passed only because its runner compares values after converting them to JavaScript. They now return characters, and a character outside the BMP (like 😀) com…
- 2026-10-05 · `89713c94` (main) · my prose: …To find which tests are rescued, a temporary log in the runner (removed afterwards), running just the Chibi suite:…

### Guile

192 matches in 6 session(s), 2026-09-18 to 2026-10-18: web result 83, my prose 56, my reasoning 25, session summary (mine) 11, subagent's report 10, web lookup 5, session brief (mine) 2.

- 2026-10-08 · `89713c94` (main) · my prose: …r: `,s` steps, `,l` treats a call as one step, and stops are reported as file@line.column ([gsi man page](https://manpages.org/gsi)). I found nothing macro-specific. - **Guile:** I found no debugger documentation on this. Inspecting an expansion is done by expanding to Tree-IL and turning that back into Scheme ([Expanding Guile macros one step…
- 2026-10-12 · `89713c94` (main) · my prose: …omparison, and three other Schemes ready to use today: Gambit 4.9.5 (`gsi`, `gsc`, JS backend), Racket 8.6 CS with the `r7rs` package, and BiwaScheme 0.7.5. Chez, Chibi, Guile, Chicken, Gauche, MIT, Larceny and LIPS are not installed. Nothing was modified. ## 1. Existing benchmark tooling ### `benchmarks/compare_r7rs.js` (main tool, `npm run…
- 2026-10-12 · `89713c94` (main) · my prose: …The README doesn't record how upstream runs Chez, Chibi or Guile. Before installing, checking whether Guile's install would upgrade any library you already have.…

### Kawa

214 matches in 2 session(s), 2026-10-12 to 2026-10-16: subagent's report 74, my prose 74, session summary (mine) 32, my reasoning 24, session brief (mine) 6, Mark's message 4.

- 2026-10-12 · `89713c94` (main) · my prose: …n interpreter mode is available through env vars `PLT_CS_INTERP` or `PLT_CS_JIT` (documented in the local `doc/reference/compiler.html`); no harness supports it yet. \| \| Kawa \| **Installed**, 3.1.1 (JVM; OpenJDK 26.0.1 present). Not supported by any script. \| \| Scheme48 \| 1.9.2 is in the Cellar but **not linked onto PATH**: `/opt/homebrew/Cel…
- 2026-10-14 · `89713c94` (main) · Mark's message: …make the revisions you listed (i.e. make those fixes, add the Kawa column, and remove the worktrees) and skip the viewer…
- 2026-10-16 · `89713c94` (main) · Mark's message: …n its input as data names it as `prelude`, as BiwaScheme's and LIPS's do. One otherwise run as upstream assembles a program names it as `wrapper: { ownPrelude }`, as Kawa's does. Then: - add it to the `stock` set in `compare_r7rs.js`; - add it to `COLUMN_META` in `scripts/export_datasets.mjs`; - add it to `sxShort` in `assets/page.h…

### BiwaScheme

136 matches in 4 session(s), 2026-09-18 to 2026-10-16: my prose 60, subagent's report 30, my reasoning 18, session brief (mine) 10, session summary (mine) 8, web result 7, Mark's message 2, web lookup 1.

- 2026-09-26 · `f72bbe47` (main) · my prose: …ndle sizes of comparable runtimes \| Runtime \| Size \| \|---\|---\| \| **Scheme-JS today** \| 3.04 MB always loaded (about 340 KB gzipped), plus 2.03 MB compiler on demand \| \| BiwaScheme 0.7.1 \| about 250 KB \| \| LIPS \| about 150 KB JS plus 100 KB Scheme \| \| Gambit JS backend, browser REPL \| 11 MB to 22 MB \| \| Chibi via Emscripten \| "a big file", slow loa…
- 2026-09-26 · `f72bbe47` (main) · my prose: …g it stay a degrades-gracefully guarantee rather than a design constraint. - **Bundle size** now has the comparison table with sources. Scheme-JS at 3.04 MB sits between BiwaScheme's 250 KB and Gambit's 11 to 22 MB. - **Proposed order** is regrouped: seven items to reach the first user, three to be ready to announce, then the rest. The compiled-tie…
- 2026-10-16 · `89713c94` (main) · Mark's message: …rc/`. A prelude of ours, for a Scheme without one of upstream's here, goes in `benchmarks/r7rs/preludes/`. A column given its input as data names it as `prelude`, as BiwaScheme's and LIPS's do. One otherwise run as upstream assembles a program names it as `wrapper: { ownPrelude }`, as Kawa's does. Then: - add it to the `stock` set in `compa…

### LIPS

181 matches in 4 session(s), 2026-09-18 to 2026-10-18: my prose 76, my reasoning 44, session summary (mine) 26, subagent's report 14, Mark's message 12, web result 5, session brief (mine) 4.

- 2026-10-14 · `89713c94` (main) · Mark's message: …rget, under all the usual stocktake columns, and produce the records, the report and the chart page. Put everything in OUTPUTS, not benchmarks/results, and don't commit. LIPS is at /private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad/bench-ext/lips-beta/node_modules/lips/bin/lips.js. Another ses…
- 2026-10-16 · `89713c94` (main) · Mark's message: …iler`, or every Scheme runs the old compiler and Scheme-JS's answer differs from the one it checks against. `node benchmarks/r7rs/fetch_references.js` first, once: LIPS's and `main`'s glue for it copy SRFI 151's reference implementation, which is fetched, not kept. 3. **Commit first.** Each session record names `git rev-parse HEAD`, …
- 2026-10-18 · `89713c94` (main) · Mark's message: …Ok, then publish the stockade as a new entry on the dashboard, then follow your suggested order (without the Web Assembly backend), and reinstall LIPS.…

### Feeley (other work)

116 matches in 4 session(s), 2026-09-18 to 2026-10-19: my prose 46, web result 41, session summary (mine) 16, web lookup 8, Mark's message 3, my reasoning 2.

- 2026-09-18 · `fde7a519` (main) · my prose: …nspile to JavaScript, keep continuations reified Your requirement of full multi-shot `call/cc` narrows this sharply. The target is the Gambit-JS model from [Thivierge & Feeley (2012)](https://www.schemeworkshop.org/2012/papers/thivierge-feeley-paper-sfp12.pdf) — one JS function per lambda, explicit frame stack in a JS array, heapification on c…
- 2026-09-18 · `fde7a519` (main) · my prose: …p, look at what DevTools actually shows. ## Two things I'd flag as genuinely unresolved **The native-stack design's normal-path cost on V8 is unmeasured.** Thivierge & Feeley measured the *exception-based* version at 18.5–96x slower on capture-heavy code, and Marshall's change targets exactly that weakness — but inferring that it therefore pe…
- 2026-09-18 · `fde7a519` (main) · Mark's message: …That all sounds good. Will that also include all eight tests from Thivierge & Feeley? If not, is there a reason not to include all eight?…

### Cyclone

4 matches in 2 session(s), 2026-10-12 to 2026-10-12: subagent's report 2, my prose 2.

- 2026-10-12 · `89713c94` (main) · my prose: …he Cellar, but its `guile` 3.0.10 dependency is **missing**, so it is unusable. \| \| Chez (standalone), Chibi, Guile, Chicken (`csi`/`csc`), Gauche, MIT, Larceny, Gerbil, Cyclone, Sagittarius, STklos \| **Missing.** Racket ships Chez internally, but only `include/chezscheme.h`, no `scheme` binary. \| ## 4. JavaScript-hosted Schemes - **Project `no…

### Gerbil

6 matches in 2 session(s), 2026-10-08 to 2026-10-12: web result 2, subagent's report 2, my prose 2.

- 2026-10-12 · `89713c94` (main) · my prose: … is in the Cellar, but its `guile` 3.0.10 dependency is **missing**, so it is unusable. \| \| Chez (standalone), Chibi, Guile, Chicken (`csi`/`csc`), Gauche, MIT, Larceny, Gerbil, Cyclone, Sagittarius, STklos \| **Missing.** Racket ships Chez internally, but only `include/chezscheme.h`, no `scheme` binary. \| ## 4. JavaScript-hosted Schemes - **Pr…

### Common Lisp / SBCL

1 matches in 1 session(s), 2026-10-05 to 2026-10-05: my reasoning 1.

- 2026-10-05 · `27fcb97e` (wt:nifty-nobel-34168a) · my reasoning: …the sign conventions match. Now I'm working through the branch cut conventions for real arguments exactly on the cut (\|x\|>1, imaginary part exactly zero), checking what Common Lisp specifies: asin/acos should be continuous with quadrant II from above the cut (−∞,−1) and quadrant IV from below the cut (1,∞), so the sign of the imaginary part at the …


## Textbooks

### SICP / EOPL

3 matches in 1 session(s), 2026-09-18 to 2026-09-18: my prose 2, Mark's message 1.

- 2026-09-18 · `fde7a519` (main) · Mark's message: …The reader/parser (what datum representation: JS objects? classes? tagged arrays?) - The "analyzer" — does it do a syntax-analysis pass producing closures/nodes (à la SICP "analyze"), or does it walk raw s-expressions at runtime? Show the main dispatch code. - The trampoline: what is bounced? Thunks? Continuation objects? Show the main …
- 2026-09-18 · `fde7a519` (main) · my prose: …/src/core/interpreter/analyzer.js:111` runs once per top-level form and returns a tree of `Executable` node objects that is then reused across evaluations. It is **not** SICP-style `analyze` (which returns `(env) => value` JS closures); each node retains a `step` method invoked by the machine. The main dispatch (`analyzer.js:159-211`), verba…

## Names that matched nothing

These patterns found **no** mention in the compiler sessions. If an article attributes one of them as
an influence, it is a new attribution, not something the work drew on. Several are natural
related-work citations, tagged `related-new` in the bibliography if used.

Steele's Rabbit and the Lambda papers · Kranz et al.'s Orbit · Kelsey · Appel's *Compiling with
Continuations* · Shivers's control-flow analysis · Danvy · Baker's Cheney on the M.T.A. · Ghuloum's
incremental approach · Keep, Hearn and Dybvig on optimizing closures · the nanopass framework ·
Queinnec's *Lisp in Small Pieces* · MIT Scheme · Stalin · Loko · Skint · SISC and JScheme ·
NaN-boxing and pointer tagging · ES2015 proper tail calls in JavaScript · tracing JITs.

## Mentions in the repository

The same patterns were matched over the repository: `docs/`, `CHANGES.md`, `ROADMAP.md`,
`src/**/*.{scm,sld,js}` comments, `experiments/`, `benchmarks/`, `scripts/`, and the memory files.
The places where a paper is cited as a reason in code or in a design document are:

| reference | where |
|---|---|
| Pettyjohn et al. 2005; Marshall | `src/compiler/emit.scm:30`; `experiments/stage2a/README.md:15`, `experiments/stage2a/frontend.js:411`; `docs/compiler_design.md:61`; `docs/compiler_findings.md:377,396`; `docs/continuation_implementation_techniques.md`; `docs/core-interpreter-implementation-citations.md` |
| Thivierge & Feeley 2012 | `experiments/stage2a/backend_a.js:7`, `experiments/stage2a/README.md:12`; `docs/performance_baseline.md:26`; `docs/compiler_findings.md:236,532,3011,3181,3640`; `docs/compiler_assessment_2026-10-18.md:97,135` |
| Waddell, Sarkar and Dybvig, "Fixing Letrec" | `src/core/scheme/macros.scm:78`, `src/core/scheme/expander.scm:936`, `docs/compiler_findings.md:1179` |
| Petrofsky (pitfall 8.1, his; the list-based `letrec` credited to him is Kiselyov's, see [../bibliography.md](../bibliography.md) correction 4) | `src/core/scheme/macros.scm:62`, `src/core/scheme/expander.scm:915`, `docs/compiler_findings.md:1112,1173,1197` |
| Adams and Dybvig, equality on trees and graphs | `src/core/scheme/equality.scm:6`, `src/core/scheme/printer.scm:54`, `docs/r7rs_benchmark_results.md:408` |
| Flatt 2016; Dybvig, Hieb and Bruggeman; Kohlbecker et al.; Clinger | `docs/hygiene.md:268-277`; `src/core/interpreter/syntax_object.js:4`; `src/core/scheme/syntax_rules.scm:7`; `src/core/scheme/explicit_renaming.scm:3`; `src/extras/scheme/procedural-macros.sld:4`; `docs/compiler_findings.md:1077` |
| ECMA-426 and its scopes proposal | `src/compiler/sourcemap.scm:237`, `src/compiler/scopes.scm:4`, `docs/compiler_design.md:105` |
| Chibi, Gauche and Guile (macro procedures with no phase of their own) | `src/core/scheme/expander.scm:259`, `docs/hygiene.md:223`, `docs/compiler_plan.md:370` |
| BBV, Feeley and Lapalme, Würthinger et al., Stopify, Loitsch, Hoot, js_of_ocaml | `docs/compiler_assessment_2026-10-18.md` §C–§G and *Sources* |
| Gabriel, Larceny, `ecraven/r7rs-benchmarks` | `benchmarks/r7rs/README.md:3-5`, `benchmarks/run_r7rs.js:11,181`, `benchmarks/r7rs/manifest.js:21`, `docs/compiler_findings.md:543,593` |
