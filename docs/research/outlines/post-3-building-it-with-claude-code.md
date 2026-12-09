# Post 3: building a compiler with Claude Code

**Type.** A first-person account of building hard software with an AI coding assistant. Written by
Mark, in his own voice.

**Length.** 2,000 to 3,500 words. One table of numbers, three to five short excerpts from the project's
records (findings entries, a plan row), links to the logs, perhaps one chart of activity by week.

**Working titles.**
- *433 commits and 223 things we got wrong: building a Scheme compiler with Claude Code*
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
  - 31 days (2026-09-18 to 10-18), 271 commits, tests from 2,021 to about 10,000;
  - then two more weeks (2026-11-24 to 12-08): 433 commits and 12,779 tests by the end;
  - a self-hosted compiler of 16,851 lines of Scheme and 3,749 of JavaScript;
  - built ahead of time, 1.53 to 3.59 times Chez's time on five classes, faster than Chez on floats
    and bignums, 7.32 times on continuations (ninth stocktake, 2026-12-07).
- **The lesson, stated at once:** the most valuable file was an append-only list of things we
  believed that turned out to be false: 167 after the first month, 223 now.

**Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §1; [../method.md](../method.md) §6,
§11; [../results.md](../results.md) §4.1.

**State numbers exactly and consistently** (Hashimoto's count mismatch is the cautionary tale): sessions,
tool calls, compactions, commits. The transcript counts are the first month's only; say so.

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
  - chose among options: 64 structured questions in the first month;
  - stopped the evaluator port;
  - in December, kept the old `map` (185) and asked for a faster interpreter (P7.2);
  - asked for the log, the plan and its bounded "completed" list;
  - read commits;
  - approved downloads.
- **What the assistant did:**
  - the literature search, every measurement and benchmark runner;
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
   - **What it cost.** It grew sixfold in the first month, to 1,130 lines by December, and since
     2026-12-03 it has not been the only ranking.
   - **Evidence:** [../method.md](../method.md) §7.
3. **Measure the ceiling before building.**
   - **How.** Emit the code without the thing you want to remove, unsoundly, and see what it would buy.
   - **What it showed.** Most ideas measured 1.0 to 1.1 times and were not built. Example: direct calls to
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
   - The hook fired 42 times in the first month's transcripts.
   - **Evidence:** [../method.md](../method.md) §11.

### 5. What went wrong (a table, then two stories)

**The table:** [../ai_assisted_process.md](../ai_assisted_process.md) §6, cut to seven rows, the
seventh a benchmark of the optimizer arc's own that measured its error path (R208).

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
- **Again in December:** Claude Fable 5.2 reviewed the optimizer plan's draft (beat 7b); useful again.

**Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §2; [../method.md](../method.md) §8.

### 7. The near-failure (Stenström's turn), if there is a good one

**Candidates:**
- **The evaluator port** (task 68), built and stopped: 1.23 times slower, 0.7 MB more, "not a big gain".
- **The first benchmarks** being the wrong ones.

**Which to use:** whichever Mark remembers as the moment he doubted the approach. If it is the
evaluator port, end it with P7.2: in December the JavaScript evaluator was made faster instead, ten
programs interpreted 1.41 to 3.08 times faster.

### 7b. Taking a plan from another AI

**Points to make, in Mark's voice:**
- **Where it came from, and why:** Gemini Carbon wrote the optimizer plan in Google's Antigravity,
  because Mark suspected Claude Code might be too conservative or limited in the optimizations it
  tried, and wanted to try Gemini Carbon, Google's new model. Antigravity made the first fifteen commits (the
  plan through P2.4, with the modern-Scheme rules and SRFIs 2, 26, 133 and 241); when its quota ran
  out, Claude Code made the 42 from P3.1 on ([../notes_for_writing.md](../notes_for_writing.md), questions 10 to 12, answered and corrected 2026-12-08; session `d1fc3204`). Mark tells it because judging how
  AI-generated plans and designs hold up is useful. On first reading he was excited
  that there still appeared to be opportunities for significant optimizations Claude Opus hadn't
  discovered or considered (Mark, 2026-12-08). The draft is kept in
  [../sources/optimizer_plan_draft_2026-12-02.md](../sources/optimizer_plan_draft_2026-12-02.md).
- **The review:** before the commit, Claude Fable 5.2, in a Claude Code session, called Gemini's
  517-line draft "a good inventory and a poor plan": gains with no experiment behind them, an unsound
  `call/cc` escape design, an argument our own findings had answered. Its one rule (an unsound ceiling
  and a cancelling figure before any big task) is in the committed plan, and it expected "a good
  share of Phases 5 and 6" cancelled, which happened. Its tail-filling idea, Gemini's too, failed.
- **What arrived** on 2026-12-03 in one commit: 431 lines, eight phases of milestones with estimated
  gains and gates, a thesis about whole-unit simplification; nothing measured.
- **The rules it gained from the review mattered most:** "Estimated speedups are hypotheses, not pre-measured ceilings",
  with a ceiling or prototype before each big step and a keep bar. The project's method, restated.
- **What happened:** 28 beliefs contradicted, 15 held, 6 partly or untested; two milestones closed at
  their gates; the `call/cc` escape by `throw` 8x slower, the one built 9.84x faster on `fibc`; the
  thesis measured as not the lever; floats faster than Chez anyway.
- **Its own mistakes:** six; tell two (R208's benchmark measuring its error path, R212's baseline).
- **Decisions that stayed mine:** the old `map` kept; P7.1 set aside, P7.2 asked for. `[TODO: Mark:
  why.]`
- **The commit record:** the first fifteen commits of the run, Antigravity's, carry no
  `Co-Authored-By` line, and Claude Code's 42 do; most of the fifteen's change-log entries were
  backfilled in one commit, and they recorded one finding against the 42's 31. Both mistakes told
  above were made in the fifteen. Don't read much into it: tool, model and phase all differ.

**Evidence:** [../method.md](../method.md) §14; [../ai_assisted_process.md](../ai_assisted_process.md)
§9; [../results.md](../results.md) §3.3.

### 8. What I'd tell someone starting

The nine lessons of [../ai_assisted_process.md](../ai_assisted_process.md) §7, cut to six, each in
one sentence; the sixth is lesson 8, a plan from outside (another AI's included) as hypotheses.

### 9. Limits, and some unease (Carlini's ending)

**Limits:**
- one project, one person;
- no baseline for "how long without the assistant";
- the models change monthly (Claude Opus 5 and 5.5, September to December 2026; Claude Fable 5.1
  and 5.2 for the two reviews; Gemini Carbon in Google's Antigravity for the optimizer plan, and
  Antigravity for its first fifteen commits);
- no outside users yet.

**The unease.** I read much of the code but not all of it. What I trust is the record of
measurements, not the code itself. Say this honestly if it is true.

**Links:**
- the findings log;
- the plan;
- the dossier;
- the optimizer plan, as first committed and as it stands;
- the transcripts, or excerpts of them, if you decide to publish them.

---

## Before publishing

- Decide whether to publish transcript excerpts ([../notes_for_writing.md](../notes_for_writing.md),
  question 5). Hashimoto's post gained a great deal by linking every session.
- Give the cost, if known. Carlini gave dollars, and readers will ask.
- Check every count against [../ai_assisted_process.md](../ai_assisted_process.md) §1 so the post is
  internally consistent.
- Questions 10 to 12 of [../notes_for_writing.md](../notes_for_writing.md) are answered and
  corrected (2026-12-08), reasons included; the optimizer plan is in the repository and is published
  with it.

## Claims to avoid

- A productivity multiplier. There is no baseline.
- General claims about AI coding. Keep it to what this record shows.
- Anything about the optimizer plan's origin beyond what Mark said and session `d1fc3204` shows: no
  model for Antigravity's fifteen commits, and no claim about who made the edits between the
  reviewed draft and the committed plan.
