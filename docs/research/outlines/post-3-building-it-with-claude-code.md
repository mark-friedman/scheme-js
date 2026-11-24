# Post 3 — Building a compiler with Claude Code

**Type.** A first-person account of building hard software with an AI coding assistant. Written by
Mark, in his own voice.

**Length.** 2,000–3,500 words. One table of numbers, three to five short excerpts from the project's
records (findings entries, a plan row), links to the logs, perhaps one chart of activity by week.

**Working titles.**
- *31 days, 271 commits, 168 things we got wrong: building a Scheme compiler with Claude Code*
- *The most useful document was the list of what turned out false*
- *What it took to trust a compiler an AI helped me write*

**The one thing a reader should leave with.** The assistant did most of the typing and most of the
measuring. What made the result trustworthy was a set of written disciplines and the human's short
questions, especially a log in which every wrong belief was written down with the measurement that
disproved it.

**Modelled on:**
- **Nicholas Carlini, "Building a C compiler with a team of parallel Claudes" (Anthropic, 2026)** for
  the hook (scale and result at once), lessons framed as what verification required, and an explicit
  list of limitations.
- **Mitchell Hashimoto, "Vibing a Non-Trivial Ghostty Feature" (2025)** for the chronology of turning
  points, publishing the artifacts, and stating exactly what the human did and what the agent did.
- **Emil Stenström, "How I wrote JustHTML using coding agents" (2025)** for the near-failure turn, and
  the lesson that the problem needs an oracle. Here the oracles are R7RS's tests, Chez and Gambit.

None of these had a falsified-beliefs log, an evidence-ranked plan, or measured ceilings. They are this
post's distinctive material.

---

## Beats

### 1. The hook: scale, result, and the surprising lesson (first two paragraphs)

**Points to make:**
- **The scale:**
  - 31 days (2026-09-18 to 10-18);
  - 271 commits;
  - a self-hosted compiler of about 11.5k lines, in Scheme;
  - tests from 2,021 to about 10,000;
  - within 2.05–6.04 times Chez's time on most classes.
- **The lesson, stated at once:** the most valuable file was an append-only list of 168 things we
  believed that turned out to be false.

**Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §1; [../results.md](../results.md) §4.1.

**State numbers exactly and consistently** (Hashimoto's count mismatch is the cautionary tale): sessions,
tool calls, compactions, commits.

### 2. The question I asked (a short quote and a paraphrase)

**Points to make:**
- **The starting point.** Scheme-JS was a slow interpreter: `fib(30)` took 6.5 s against 10 ms in
  plain JavaScript.
- **My first prompt:**
  - three options: a bytecode VM, WebAssembly, or transpiling to JavaScript;
  - four constraints: interop, browser and CLI, REPLs, real debuggers;
  - and "research the literature, benchmark, ask me questions".
- **I attached three papers on continuations.** One later turned out to be an AI-assisted blog post,
  a small irony worth a sentence.

**Evidence:** [../sources/transcript_harvest.md](../sources/transcript_harvest.md), *The founding prompt*;
[../bibliography.md](../bibliography.md), correction 1.

### 3. Who did what

**Points to make, as two lists:**

- **What I did:**
  - set the constraints;
  - asked "how do we know these are the right benchmarks?", which led to R20;
  - asked why the compiler was in JavaScript, which led to the move to Scheme;
  - chose among options: 64 structured questions;
  - stopped the evaluator port;
  - asked for the log, the plan and its bounded "completed" list;
  - read commits;
  - approved downloads.
- **What the assistant did:**
  - the literature search, every measurement and harness;
  - the implementation and its tests;
  - the documents;
  - proposals with a recommended option;
  - from 2026-09-27 (day 10), the commits.

**One example of each kind of contribution,** with its date: a question that reordered the plan, a
choice that went against the recommendation, a stop.

**Reasoning.** Readers want to know whether it was "really" the AI. The precise split is more
interesting than either answer.

**Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §2.

### 4. Five practices that made it work (the core: one story each)

1. **The log of wrong beliefs.**
   - I asked for it on day 1.
   - Show three entries, each with the belief, the measurement, and the change:
     - R20: microbenchmarks overfitted, 12x became 1.39x;
     - R28: every early speedup was measured unsoundly;
     - R56: "write it in JavaScript now, port later" never ported anything.
   - Link the log.
2. **One plan, ranked only by evidence.**
   - **Why it exists.** It was born after a context compaction made the assistant change course.
   - **How it works.** Every row cites the finding that puts it there, and it is read at every task.
   - **What it cost.** It grew sixfold.
   - **Evidence:** [../method.md](../method.md) §7.
3. **Measure the ceiling before building.**
   - **How.** Emit the code without the thing you want to remove, unsoundly, and see what it would buy.
   - **What it showed.** Most ideas measured 1.0–1.1 times and were not built. Example: direct calls to
     known procedures, 1.03 times.
   - **Evidence:** [../results.md](../results.md) §6.
4. **Documents with lifetimes,** so context survives compaction: living, append-only, rewritable;
   one-way links; comments that stand alone.
   - Each rule came from a loss: a lost course, lost questions, lost provenance.
   - **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §3.
5. **Enforce rules at the moment of the edit.**
   - "Write new code in Scheme" was broken while written down.
   - A hook that shows the rule as the edit happens, plus an audit that counts each language's lines,
     fixed it.
   - The hook fired 42 times.
   - **Evidence:** [../method.md](../method.md) §11.

### 5. What went wrong (a table, then two stories)

**The table:** [../ai_assisted_process.md](../ai_assisted_process.md) §6, cut to six rows.

**Story 1, measurement:**
- every early speedup was measured in an unsound configuration (R28);
- a copy of the repository ran code a fifth faster than the repository itself (R142).

**Story 2, process:**
- a stale report about "the main checkout" led me to switch branches, which removed the downloaded
  corpus from disk ("Aargh!");
- or the drift back to JavaScript, found by reading commits.

**The pattern to state:**
- Whole-program checks found the serious bugs, not unit tests.
- Several of the assistant's confident "N of N passed" claims were the false beliefs.

### 6. A second model as reviewer

**Points to make:**
- **The setup.** On day 9 I had a different model write a step-back assessment.
- **What each caught.** The reviewer found that 27 tasks had reached no user. The main session then
  found a design error in the review.
- **The lesson.** Reviews are useful, and must be verified.

**Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §2; [../method.md](../method.md) §8.

### 7. The near-failure (Stenström's turn), if there is a good one

**Candidates:**
- **The evaluator port** (task 68), built and stopped: 1.23 times slower, 0.7 MB more, "not a big gain".
- **The first benchmarks** being the wrong ones.

**Which to use:** whichever Mark remembers as the moment he doubted the approach.

### 8. What I'd tell someone starting

The eight lessons of [../ai_assisted_process.md](../ai_assisted_process.md) §7, cut to five, each in
one sentence.

### 9. Limits, and some unease (Carlini's ending)

**Limits:**
- one project, one person;
- no baseline for "how long without the assistant";
- the models change monthly;
- no outside users yet.

**The unease.** I read much of the code but not all of it. What I trust is the record of
measurements, not the code itself. Say this honestly if it is true.

**Links:**
- the findings log;
- the plan;
- the dossier;
- the transcripts, or excerpts of them, if you decide to publish them.

---

## Before publishing

- Decide whether to publish transcript excerpts ([../notes_for_writing.md](../notes_for_writing.md),
  question 5). Hashimoto's post gained a great deal by linking every session.
- Give the cost, if known. Carlini gave dollars, and readers will ask.
- Check every count against [../ai_assisted_process.md](../ai_assisted_process.md) §1 so the post is
  internally consistent.

## Claims to avoid

- A productivity multiplier. There is no baseline.
- General claims about AI coding. Keep it to what this record shows.
