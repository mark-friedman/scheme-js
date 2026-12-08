# Post 1: The announcement

**Type.** An announcement for the Scheme and Lisp community. Aimed at the Scheme mailing lists,
Lobsters, Hacker News and r/scheme.

**Length.** 1,400 to 2,000 words: one chart, one table, two or three short code or terminal blocks,
and one screenshot.

**Working titles.**
- *Scheme-JS now compiles: full `call/cc`, and your browser's debugger shows the Scheme stack*
- *A Scheme compiler for the browser that keeps DevTools*
- *Scheme-JS 1.0: R7RS in the browser, compiled, with continuations and a real debugger*: if it coincides
  with a release.

**The one thing a reader should leave with.** You can run R7RS Scheme in the browser, compiled to fast
JavaScript, with full multi-shot `call/cc` and tail calls, and debug it in the browser's own DevTools,
where the call stack shows your Scheme procedures.

**Modelled on:**
- **Matthew Flatt's "Racket-on-Chez status" posts (2018 to 2020)** for the verdict-then-caveat opening,
  the ratio chart against Chez, and the note on how each figure was measured.
- **Spritely's Hoot release announcements** for the scannable feature and limitation lists, and the
  separate calls to action.
- **Andy Wingo's "wastrel milestone" (2026)** for putting "try it" near the top and stating the
  representation caveats.

Details are in [README.md](README.md), *Model papers and posts*.

---

## Beats

### 1. The verdict, its evidence and its caveat (first paragraph)

**Points to make:**
- What shipped, in one sentence.
- One number: built ahead of time, 1.53 to 3.59 times Chez's time on five classes, less than Chez's
  time on floats (0.59) and bignums (0.86), and less than Gambit's JavaScript backend's on every
  class.
- The caveat, at once: continuations take 7.32 times Chez's time, and here is why (beat 5).

**Reasoning.** Flatt's posts earn trust by putting the caveat next to the claim. HN readers look for
the catch, so give it to them.

**Evidence:** [../results.md](../results.md) §4.1 (the ninth stocktake, 2026-12-07).

### 2. Try it (a terminal block and a link)

**Points to make:**
- The browser REPL URL.
- The CLI: `node repl.js FILE`.
- Building a standalone program: `node repl.js --build PROGRAM -o OUTPUT`, then `node OUTPUT`.
- DevTools: open the page, set a breakpoint in the `.scm` source, step.

**Reasoning.** Wingo's pattern. The reader can test the claim within a minute.

**Prerequisite:** the compiler is on `compiler-investigation`; `main` and the live REPL predate it. Merge
and deploy first (*Before publishing*).

### 3. What's new, as a short list

**Points to make:**
- **A compiler written in Scheme**, about 20,600 lines (16,851 of them Scheme), which compiles itself.
  It runs three ways:
  - as a tier that compiles hot code while your program runs;
  - up front, over a whole environment;
  - ahead of time, into one ES module with no interpreter.
- **Full multi-shot `call/cc`, `dynamic-wind`, proper tail calls**, in compiled code, mixing freely with
  interpreted code.
- **Escape-only continuations compiled as regions.** Every `guard` is one. Built ahead, `fibc` 9.84x
  faster, a raising `guard` 8.41x, a returning one 1.72x.
- **Your Scheme stack in DevTools.** One Scheme frame is one JavaScript frame, each named for its
  procedure and mapped to its line in your source. The system's own code is ignore-listed, so a step
  goes from your Scheme to your JavaScript and back.
- **Interop compiled at its call sites.** A Scheme procedure is a plain JavaScript function either
  way; a property read 8.9x faster; a JavaScript class's methods written in Scheme run compiled.
- **`async-lambda`**, a transformation written in Scheme; a call that doesn't wait 4.99x faster.
- **A faster interpreter**: interpreted programs 1.4 to 2.8x faster in every class.
- **Scheme variables in DevTools' scope pane.** This is behind a Chrome flag in current versions;
  check before writing ([../bibliography.md](../bibliography.md), correction 12).

**Screenshot:** DevTools paused in compiled Scheme. The Scheme call stack, the `.scm` source, and a
breakpoint.

**Evidence:** [../design.md](../design.md) §0, §19 to §23, §31; [../results.md](../results.md) §3.3
(P3.1, P3.3, P3.4, P6.2), §4.4 (P7.2).

### 4. How fast (one chart, one note)

**The chart.** Built-ahead-of-time Scheme-JS against Chez, Racket CS, Gambit to C, Gambit to JS, Hoot
and plain JavaScript. Ratio to Chez, log scale, sorted by class, one group per workload class
([../results.md](../results.md) §4.1).

**The table under it:** the eight classes against Chez, Gambit to JS and Hoot:

| class | against Chez | against Gambit→JS | against Hoot |
|---|---|---|---|
| call | 3.59x | 0.40x | 0.28x |
| fixnum | 1.56x | 0.14x | 0.23x |
| bignum | 0.86x | 0.014x | 0.0084x |
| flonum | 0.59x | 0.048x | 0.17x |
| list | 3.58x | 0.17x | 0.15x |
| vector | 2.55x | 0.12x | 0.17x |
| string | 1.53x | 0.066x | 0.013x |
| continuation | 7.32x | 0.18x | 0.044x |

(Stocktake of 2026-12-07, [../results.md](../results.md) §4.1. The fourth stocktake's 2.05 to 6.04 and
31.7 are history, §3.4.1.)

**One sentence each:**
- **Floats.** Faster than all three native compilers, 0.49 to 0.66 of their time.
- **The interpreter.** 0.15 to 0.48 of BiwaScheme's time, far faster than LIPS, 1.3 to 7.5 times
  Gambit's interpreter's (§4.3).
- **Against plain JavaScript,** now faithful translations of 44 programs: 1.43 to 2.70 times by class
  (calls 1.57, small integers 1.63, floats 2.63). Not comparable with the old kernels' figures. It was
  650 times on `fib(30)` before the compiler.
- **The compiler as a benchmark.** A 52nd program; its October figures (3.1 times Chez up front, 2.7
  built ahead, R155) are marked as October until it is measured again at equal counts.
- **The modern programs.** Five, reported apart: 0.92 to 9.4 times Chez's time built ahead (§4.5).

**The measurement note** (Flatt's habit):
- Apple M1 Pro, Node v24.11.1.
- `ecraven/r7rs-benchmarks`, 52 programs, and the five modern ones reported apart.
- Each cell is a median, with its answer checked before the time is kept.
- Classes are reported separately, never blended.
- What "built ahead of time" and "the tier" mean.
- Link the full report and charts (`benchmarks/results/stock-2026-12-07.html`).

**Reasoning.** One chart, not twenty. The reference implementation appears as a bar; Gambit to JS and
Hoot are the fair comparisons for a JavaScript or WebAssembly target, and readers will look for them.

### 5. Why continuations cost what they cost (two paragraphs)

**Points to make:**
- **The trade.** Keeping Scheme frames on the JavaScript stack, which is what gives you DevTools,
  means each compiled frame must save itself when a continuation is captured.
- **What was measured.** A bake-off measured exactly this trade. The design chosen was faster on
  everything else and 1.2 to 1.5 times slower on capture-heavy code.
- **Against the alternatives.** Gambit's JavaScript backend takes more than five times as long on
  continuations (Scheme-JS 0.18 of its time); Racket CS 1.72 and Gambit to C 2.40 are closer to Chez.
- **Escapes.** Regions took the class from 23.2 times Chez's time to 7.32. What's left is mostly
  `ctak` (14.3), whose `call/cc` in tail position stays a capture (R219).
- **Link** to the `call/cc` post (post 2).

**Reasoning.** Flatt was open about the old VM's continuation weakness. Owning the number turns it from
a gotcha into a design statement.

**Evidence:** R10, R219; [../results.md](../results.md) §3.4.6, §4.1, §4.4, §4.7.

### 6. What's not done (a list)

- Continuations really captured: still the frame-by-frame save.
- Code size: a page's bundle about 7.9 MB (890 KB gzipped); resumable forms 47% of the libraries'
  generated code. Lazy under the tier since task 143, eager in shipped libraries and builds.
- Compile time under the tier: the corpus figure (20 or 21 of 23 slower, R167) predates task 143 and
  needs re-measuring.
- Other engines: measured in late November (SpiderMonkey, JavaScriptCore, Firefox, Safari), before
  this month's work; needs re-running.
- DevTools' scope pane needs a flag.
- R7RS gaps: a capture beneath a redefined inlined primitive is refused, as is one beneath such a
  primitive's own pending raise; `raise-continuable` of `(scheme base)` works compiled since P1.4.
- No outside users yet: "you could be the first".

**Evidence:** [../notes_for_writing.md](../notes_for_writing.md), *Open problems*;
[../design.md](../design.md) §5, §24; [../results.md](../results.md) §5.3 to §5.5.

### 7. How it was built (two or three sentences)

- Eleven weeks (2026-09-18 to 2026-12-08), with an AI coding assistant.
- A log of 223 beliefs that turned out false (R1 to R223), and a plan ranked by evidence.
- Link to post 3.

**Reasoning.** It will be asked about; answer it briefly and point elsewhere.

**Evidence:** [../novelty.md](../novelty.md) §10.

### 8. Credits and links

- **Credits.** Pettyjohn et al. and Joe Marshall for the continuation technique; Loitsch for the
  separate re-entry version; Thivierge and Feeley, whose Gambit-JS design it was measured against;
  Vardoulakis and Shivers for escape-only continuations; the `ecraven/r7rs-benchmarks` maintainers;
  the implementations compared.
- **Links:** repository, docs, the `call/cc` post, the process post, the benchmark report.
- **Calls to action:**
  - **for users:** try it, file issues;
  - **for implementers:** the `call/cc` post and the paper.

---

## Before publishing

1. **Merge** `compiler-investigation` into `main`, cut a release, and update the live REPL so "try it"
   works.
2. **Re-run the stocktake on a quiet machine** if the compiler has moved since 2026-12-07, so the chart
   and table are current. Use the `r7rs-stocktake` skill.
3. **Take the DevTools screenshot.** Check scopes on current Chrome.
4. **Decide what to call the release** and which minimum browser and Node versions to state, as Hoot's
   posts do.

## Claims to avoid

- One overall speedup number.
- "As fast as JavaScript". It is 1.43 to 2.70 times plain JavaScript's translations.
- "First" anything. Leave novelty to post 2 and the paper, where it can be hedged.
