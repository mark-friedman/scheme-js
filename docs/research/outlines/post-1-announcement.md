# Post 1 — The announcement

**Type.** An announcement for the Scheme and Lisp community. Aimed at the Scheme mailing lists,
Lobsters, Hacker News and r/scheme.

**Length.** 1,200–1,800 words: one chart, one table, two or three short code or terminal blocks, and
one screenshot.

**Working titles.**
- *Scheme-JS now compiles: full `call/cc`, and your browser's debugger shows the Scheme stack*
- *A Scheme compiler for the browser that keeps DevTools*
- *Scheme-JS 1.0: R7RS in the browser, compiled, with continuations and a real debugger*: if it coincides
  with a release.

**The one thing a reader should leave with.** You can run R7RS Scheme in the browser, compiled to fast
JavaScript, with full multi-shot `call/cc` and tail calls, and debug it in the browser's own DevTools,
where the call stack shows your Scheme procedures.

**Modelled on:**
- **Matthew Flatt's "Racket-on-Chez status" posts (2018–2020)** for the verdict-then-caveat opening, the
  ratio chart against Chez, and the note on how each figure was measured.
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
- One number: built ahead of time, within 2.05–6.04 times Chez's time on most workload classes, and
  faster than Gambit's JavaScript backend on every class.
- The caveat, at once: continuations cost 31.7 times Chez's time, and here is why (beat 5).

**Reasoning.** Flatt's posts earn trust by putting the caveat next to the claim. HN readers look for
the catch, so give it to them.

**Evidence:** [../results.md](../results.md) §4.1.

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
- **A compiler written in Scheme**, about 11.5k lines, which compiles itself. It runs three ways:
  - as a tier that compiles hot code while your program runs;
  - up front, over a whole environment;
  - ahead of time, into one ES module with no interpreter.
- **Full multi-shot `call/cc`, `dynamic-wind`, proper tail calls**, in compiled code, mixing freely with
  interpreted code.
- **Your Scheme stack in DevTools.** One Scheme frame is one JavaScript frame, each named for its
  procedure and mapped to its line in your source. The system's own code is ignore-listed, so a step
  goes from your Scheme to your JavaScript and back.
- **Interop unchanged.** A Scheme procedure is a plain JavaScript function either way.
- **Scheme variables in DevTools' scope pane.** This is behind a Chrome flag in current versions;
  check before writing ([../bibliography.md](../bibliography.md), correction 12).

**Screenshot:** DevTools paused in compiled Scheme. The Scheme call stack, the `.scm` source, and a
breakpoint.

**Evidence:** [../design.md](../design.md) §19–§23.

### 4. How fast (one chart, one note)

**The chart.** Built-ahead-of-time Scheme-JS against Chez, Racket CS, Gambit→C, Gambit→JS and plain
JavaScript. Ratio to Chez, log scale, sorted by class, one group per workload class
([../results.md](../results.md) §4.1).

**The table under it:** the eight classes against Chez and Gambit→JS:

| class | against Chez | against Gambit→JS |
|---|---|---|
| call | 5.26x | 0.61x |
| fixnum | 2.62x | 0.26x |
| bignum | 0.90x | 0.015x |
| flonum | 2.05x | 0.21x |
| list | 6.04x | 0.30x |
| vector | 3.61x | 0.25x |
| string | 3.38x | 0.15x |
| continuation | 31.7x | 0.78x |

(Stocktake of 2026-11-07, [../results.md](../results.md) §4.1.)

**One sentence each:**
- **The interpreter alone.** It is faster than BiwaScheme and far faster than LIPS, but well behind
  native interpreters.
- **Against plain JavaScript,** on kernels: 1.15 times on calls, 1.90 on small integers, 1.62 on floats.
  It was 650 times on `fib(30)` before the compiler.
- **The compiler as a benchmark.** It is a 52nd program in the suite, at 3.1 times Chez's time per
  iteration compiled up front, and 2.7 times built ahead of time.

**The measurement note** (Flatt's habit):
- Apple M1 Pro, Node v24.11.1.
- `ecraven/r7rs-benchmarks`, 52 programs.
- Each cell is a median, with its answer checked before the time is kept.
- Classes are reported separately, never blended.
- What "built ahead of time" and "the tier" mean.
- Link the full report and charts (`benchmarks/results/stock-*.html`).

**Reasoning.** One chart, not twenty. The reference implementation appears as a bar; Gambit→JS is the
fair comparison for a JavaScript target, and readers will look for it.

### 5. Why continuations cost what they cost (one paragraph)

**Points to make:**
- **The trade.** Keeping Scheme frames on the JavaScript stack, which is what gives you DevTools,
  means each compiled frame must save itself when a continuation is captured.
- **What was measured.** A bake-off measured exactly this trade. The design chosen was faster on
  everything else and 1.2–1.5 times slower on capture-heavy code.
- **Against the alternative.** On the same engine, Gambit's JavaScript backend, which keeps frames in
  an array, takes a little longer on continuations (Scheme-JS 0.78 of its time).
- **Link** to the deep dive (post 2).

**Reasoning.** Flatt was open about the old VM's continuation weakness. Owning the number turns it from
a gotcha into a design statement.

**Evidence:** R10; [../results.md](../results.md) §4.6.

### 6. What's not done (a list)

- Continuations, 31.7 times Chez's time.
- Code size: the bundle and the generated code. Resumable forms are half of it.
- V8 only measured; Firefox and Safari untested for speed.
- DevTools' scope pane needs a flag.
- R7RS gaps: a capture beneath a redefined inlined primitive is refused, as is `raise-continuable`
  passed as a value.
- No outside users yet: "you could be the first".

**Evidence:** [../notes_for_writing.md](../notes_for_writing.md), *Open problems*;
[../design.md](../design.md) §24.

### 7. How it was built (two or three sentences)

- One month, with an AI coding assistant.
- A log of 168 beliefs that turned out false, and a plan ranked by evidence.
- Link to post 3.

**Reasoning.** It will be asked about; answer it briefly and point elsewhere.

### 8. Credits and links

- **Credits.** Pettyjohn et al. and Joe Marshall for the continuation technique; Thivierge and Feeley,
  whose Gambit-JS design it was measured against; the `ecraven/r7rs-benchmarks` maintainers; the
  implementations compared.
- **Links:** repository, docs, the deep dive, the process post, the benchmark report.
- **Calls to action:**
  - **for users:** try it, file issues;
  - **for implementers:** the deep dive and the paper.

---

## Before publishing

1. **Merge** `compiler-investigation` into `main`, cut a release, and update the live REPL so "try it"
   works.
2. **Re-run the stocktake on a quiet machine,** so the chart and table are current. Use the
   `r7rs-stocktake` skill.
3. **Take the DevTools screenshot.** Check scopes on current Chrome.
4. **Decide what to call the release** and which minimum browser and Node versions to state, as Hoot's
   posts do.

## Claims to avoid

- One overall speedup number.
- "As fast as JavaScript". It is 1.15–1.90 times plain JavaScript on kernels.
- "First" anything. Leave novelty to post 2 and the paper, where it can be hedged.
