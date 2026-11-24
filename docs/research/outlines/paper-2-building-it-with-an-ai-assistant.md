# Paper 2 — A self-hosted compiler in a month with an AI assistant: an experience report

**Type.** Experience report.

**Working titles.**
- *A Month, a Compiler, and 168 Wrong Beliefs: Building a Self-Hosted Scheme Compiler with an AI
  Coding Assistant*
- *Writing Down What Turned Out False: An Experience Report on AI-Assisted Compiler Construction*
- *Experience Report: A Scheme-to-JavaScript Compiler Built with Claude Code*

**Thesis, in one sentence.** One developer and an AI coding assistant built a self-hosted Scheme
compiler in 31 days. What made the work dependable was not the model's competence but a set of
written disciplines:

- an append-only log of falsified beliefs;
- a plan ranked only by cited evidence;
- ceilings measured before designs;
- documents with declared lifetimes, which carried context across 30 compactions;
- rules enforced at the moment of the edit.

The developer's short questions caught much of what those disciplines did not.

**Audience.** Programming-languages and software-engineering readers who want evidence, not
anecdote, about AI-assisted work on hard software.

**Venue and format.** Details are in [README.md](README.md), *Venues*. The report's shape depends on the
venue:

- **ICFP experience reports:** 12 pages, acmsmall; the title must end "(Experience Report)"; deadline
  25 Feb 2027.
  - The call judges whether the paper "illuminates some aspect of the use of functional programming".
    So frame it around a compiler written in Scheme, for Scheme, with an AI assistant, and add §6b,
    *What it says about Scheme*.
  - The call also says evidence from groups weighs more than one person's, so §7 must face that
    directly.
  - Paraskevopoulou's 2026 report on Claude Code writing CertiCoq proofs is a precedent at the same
    venue.
- **FSE 2027 Industry, short:** 5+1 pages; deadline 23 Jan 2027. The process first, the compiler
  second; lessons and generality weighed.
- **Onward! Essays:** 14 pages. The essay version: *writing down what turned out false*, with the story
  of the project as its vehicle.

**What makes it credible.** The record:

- 28 sessions and 18,482 tool calls in the transcripts;
- 271 commits, 244 with co-author attribution;
- a findings log of 168 entries;
- 124 completed plan tasks;
- 64 structured questions to the developer.

Every claim can point at it. Few experience reports have this.

---

## The argument in five points

1. **What was built, and how fast.** A compiler of about 11.5k lines, in Scheme and compiled by
   itself, with an interpreter tier, ahead-of-time builds and DevTools support. It runs within 2.05–6.04
   times Chez's time on most workload classes. It took 31 days, 271 commits, 124 tasks, and test growth
   from 2,021 to about 10,000.
2. **The assistant was wrong often, and the record caught it.** 168 entries record beliefs that
   measurement falsified. Most were the assistant's own: estimates from appearances, instruments that
   claimed more than they checked, a document drifting after compaction.
3. **The developer's role was questions, choices and stops,** not code.
   - "How do we know the benchmarks are the right ones?" produced R20.
   - A question about `call` in `lowering.js` reordered the plan.
   - He stopped the evaluator port.
   - He chose among options in 64 structured questions.
4. **Documents with lifetimes are the memory that survives compaction:**
   - a living plan, read at every task;
   - an append-only findings log;
   - a rewritable design document;
   - comments that stand alone.

   Each was a response to a recorded loss.
5. **Rules held only when enforced at the moment of the decision:**
   - the Scheme-first rule was broken while written down, until a hook and an audit;
   - an outside review by a second model caught an ordering error, and the main line caught a design
     error in the review.

---

## Section by section

### 1. Introduction (about 1 page)

**Points to make:**
- **The question.** Can one person with an AI coding assistant build a serious compiler: self-hosted,
  standards-conforming, competitive with native Schemes on some classes? And what does it take to
  trust the result?
- **What the reader gets:**
  - the numbers of the build;
  - the division of labour;
  - the disciplines and why each exists;
  - the failure modes, with how each was caught;
  - eight lessons, stated as what this record supports rather than as general findings.
- **The honesty clause.** One project, one developer, one assistant family, one month.

**Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §1, §7; the
[../timeline.md](../timeline.md).

### 2. The system and the starting point (about 1 page)

**Points to make:**
- **The interpreter.** Scheme-JS was an R7RS interpreter in JavaScript, built from 2025-11 with other
  agentic tools (Gemini, Antigravity, Jules), at 650 times plain JavaScript on `fib(30)` (R0).
- **The founding prompt** (2026-09-18):
  - three options: a bytecode VM, WebAssembly, or transpiling to JavaScript;
  - four constraints: interop, browser and CLI, REPLs, debuggers;
  - and a request to research the literature, benchmark, and ask questions.
- **What exists now,** in one paragraph and one table: the compiler, its tiers, the stocktake summary.
  Point to paper 1 for the design.

**Evidence:** [../sources/transcript_harvest.md](../sources/transcript_harvest.md), *The founding
prompt*; [../results.md](../results.md) §2 and §4.1; [../ai_assisted_process.md](../ai_assisted_process.md) §8.

### 3. How the work was done (about 2 pages)

**3.1 Scale and rhythm.**
- **Table 1:** sessions; tool calls (87.5% `Bash`); compactions; commits; tests; findings; tasks.
- **Weekly activity:** W38–W42 tool calls, typed messages and commits.
- **Models.** Claude Opus 5 → 5.5; Fable 5.1 for the first assessment; Sonnet 5 in one side session.
- **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §1.

**3.2 Division of labour.**
- **What the developer did:**
  - set the question and the constraints;
  - asked questions that changed the work, with examples and timestamps;
  - chose among options: 64 structured-question calls, 25 answered with the recommended option, 26
    with another or with free text, 9 dismissed;
  - stopped work: task 68, and "Stop here for now";
  - designed the documents' shape;
  - commissioned reviews, the stocktakes and the stocktake skill;
  - read commits;
  - approved downloads and installs.
- **What the assistant did:** literature search; every measurement and harness; the implementation and
  tests; the documents; proposals of order with a recommended option; from 2026-09-27, the commits.
- **Reasoning.** Readers assume either "the AI did it" or "the human did it". The records show a
  specific split worth stating precisely.
- **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §2; [../method.md](../method.md) §9.

**3.3 Parallel work.**
- 19 worktree sessions for defects found in passing; 35 side-task proposals; 19 subagents.
- **The costs:** wrong-base worktrees; concurrent benchmarks disturbing each other; a stale report that
  led to lost files.
- **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §4.

### 4. The 168 falsified beliefs, classified (about 2 pages; the paper's spine)

**Model.** Racket on Chez's Figure 3 classifies every language mismatch by how it was resolved, and
the paper is built around it. Do the same with the findings log.

**Table 2 (the spine).** Rows are the 168 entries, grouped by kind of belief:
- an estimate from appearances;
- an instrument or harness claiming more than it checked;
- the environment (machine, copy, load);
- a design assumption;
- engine behaviour;
- semantics or correctness;
- a document or process.

Columns give how each was found: a measurement, Mark's question, a benchmark correctness check, a unit
test, the review, reading code. A third column says whether the assistant or Mark held the belief.

**Points to make:**
- **The distribution** answers what readers want to know: what kind of wrong is an AI-assisted
  project, and what catches it?
- **The two patterns:**
  1. most serious bugs were found by whole-program checks;
  2. many false beliefs were the assistant's statements about its own instruments.

  They become counts instead of examples.

**Before writing:** tag the entries. This is a day's work, listed under *Data and artifacts to
prepare*. A few entries from each kind, quoted with their measurements, make the section concrete.

**Evidence:** [../method.md](../method.md) §6 (the representative entries);
[../ai_assisted_process.md](../ai_assisted_process.md) §6.

### 4b. The disciplines, each with the failure that motivated it (about 2.5 pages)

**Structure:** one subsection per discipline, each giving the failure that motivated it, the rule,
the evidence it worked, and its cost. This mirrors how the project adopted them, and it is the
strongest part of the report.

| discipline | failure that prompted it | evidence it worked | cost |
|---|---|---|---|
| **The findings log**: append-only, only falsified beliefs | the developer asked for a record of where measurements changed the plan (2026-09-18) | 168 entries; the first assessment singled it out; "Sixteen of the last sixteen entries record a belief that was wrong" | about 4,300 lines; line citations that can't stay true |
| **The plan, the only ranking, evidence-cited** | course lost after a compaction (2026-09-21) | updated in 207 of 271 commits; answered "why is debugging first now?" after a later compaction | grew from 82 to 504 lines, with 77 dated notes |
| **Ceilings before designs; profiles find, A/B decides** | estimates from appearances (R4 10-30x became 2.57x; R8; R19) | about 30 ceilings, most saying "don't build it" (paper 3) | a ceiling is not a forecast (R148) |
| **Documents with lifetimes; one-way links; comments that stand alone** | a design living in an append-only log; comments citing plan items | three stale claims found in two days (R0a) led to the split | the completed file was overwritten ten times anyway |
| **Scheme first, with a hook and an audit** | the rule was broken while written down; a third of a branch's JavaScript belonged in Scheme | the hook fired 42 times on 31 paths; every task lists the JavaScript it added | the hook sees only `Edit` and `Write`; it reminds, never blocks |
| **Bake-offs and prototypes, kept or reverted** | the plan's prior about the calling convention | R10 reversed the prior; task 43 kept; task 68 closed | effort spent on paths not taken |
| **Measuring on more than kernels** | microbenchmarks overfitted (R20); kernels pointed the tier's policy the wrong way (task 80) | corpus and page sets in every policy decision | the sets are small: 23 corpus programs, 3 synthetic |
| **A second model as reviewer** | 27 tasks in, the tier had reached no user | the reviewer caught the ordering; the main line caught the reviewer's exception-handling design | one session |
| **Memory files** | lost provenance ("what is the running log?"); facts specific to the machine | 15 files; standing decisions not re-asked | memory goes stale too |

**Evidence:** [../method.md](../method.md) §3–§11; [../ai_assisted_process.md](../ai_assisted_process.md) §3, §5.

### 5. What went wrong (about 1.5 pages)

**Table 3:** the failure modes of [../ai_assisted_process.md](../ai_assisted_process.md) §6 —
instance, how caught, remedy. Pick the six most instructive:

- **Implemented but not working:** debugger features; a soundness guard on no path the benchmarks
  used (R28).
- **Instruments claiming more than they checked:** "982 of 982".
- **Stale browser results.**
- **Measurement spoiled by the environment** (R142).
- **Drift after compaction.**
- **Drift back to JavaScript.**

**Two patterns to state:**
1. Whole-program correctness checks found more serious bugs than unit tests.
2. Several of the assistant's confident statements about its own instruments were the false beliefs.

**Also report:** [../bibliography.md](../bibliography.md)'s corrections. The citation errors this
dossier found, an AI-assisted blog post cited as a paper and attributions recalled wrongly, are the
same failure in the literature.

**Reasoning.** An experience report that only lists successes is not credible. This section is the
evidence for §4's disciplines.

### 6. Lessons (about 1 page)

The eight lessons of [../ai_assisted_process.md](../ai_assisted_process.md) §7, each with its
evidence. Say for each whether it is specific to AI assistants or true of any long project.

1. **Write beliefs down so they can be falsified.**
2. **Keep the ranking in one short file read at every task, and expect it to grow.**
3. **Enforce a rule at the moment of decision.**
4. **Ask the instrument what it checked.**
5. **Use a second model as reviewer, and verify the review.**
6. **Short human questions were among the most productive inputs.**
7. **Parallel sessions need conventions.**
8. **Keep raw data from the start.**

### 6b. What it says about Scheme (ICFP version only, about 1 page)

**Points to make:**
- **A self-hosted compiler** as its own benchmark, and as a test of whether Scheme compiles itself
  well.
  - The compiler is a 52nd program in the suite, at 2.7–3.1 times Chez's time.
- **The move from JavaScript to Scheme mid-project.** "Write it in JavaScript now, port later" never
  ported (R56). The Scheme-first rule followed.
- **Where Scheme lost.** Primitives ported to Scheme were 22–66 times slower (R113). The evaluator in
  Scheme was 1.23 times slower and stopped (task 68).
- **Tree manipulation as Scheme's home ground.** The emitter builds statements as data, which liveness
  reads off directly.

**Evidence:** [../method.md](../method.md) §11; [../considered_and_rejected.md](../considered_and_rejected.md)
§5; [../design.md](../design.md) §20.

### 7. Threats and limits (about 0.5 page)

**One developer.** ICFP's call says evidence from groups weighs more, so face it:
- this is one developer;
- he is an author;
- the counts come from records, not recollection, and the transcripts are kept;
- the claims are scoped to what one disciplined pair produced, not to AI-assisted development in
  general.

**A baseline,** as Paraskevopoulou compared the LLM's proof with a human-written one. None exists for
"the same compiler without the assistant". The nearest are:
- published accounts of comparable systems' construction (Gambit-JS, Racket on Chez), which differ in
  scope and era;
- the interpreter era of this project, built with other agentic tools, which differs in task.

Say this rather than imply a multiplier.

- **One project, one developer,** who is also an author.
- **Models and tools change fast;** name the versions.
- **The transcripts' limits:** only 26% of reasoning was stored, and message classification is
  approximate.
- **No control condition.** The report can't say how long it would have taken without the assistant.
- **What "built" means.** Not production with outside users.

### 8. Related work (about 0.5 page)

- Other experience reports of AI-assisted construction of large software. See the model papers in
  [README.md](README.md).
- Compiler construction experience reports, such as Racket on Chez.
- The literature on engineering logs and decision records, if the venue is SE.

### 9. Conclusion

---

## Data and artifacts to prepare

- **A transcript statistics script and its output.** The numbers in §3 came from one; it is in the
  scratchpad of the session that made [../ai_assisted_process.md](../ai_assisted_process.md). Move it
  into the repository if the paper relies on it.
- **A decision on publishing excerpts from transcripts.** They hold Mark's messages
  ([../notes_for_writing.md](../notes_for_writing.md), question 5).
- **The findings log as an artifact,** possibly with a short taxonomy of its 168 entries: estimate,
  instrument, environment, design, and so on. Tagging them is a day's work, and it would give §5 a
  real distribution instead of examples.

## Claims to avoid

- Don't claim productivity multipliers. There is no baseline.
- Don't generalize from one model family.
- Don't attribute to the assistant what the developer's question caused, or the reverse. Cite the
  timestamped message.

## Model papers and borrowed structure

- **Flatt et al., Rebuilding Racket on Chez Scheme (Experience Report, ICFP 2019):** one classifying table
  as the spine; the thesis in the abstract's first sentence; "our evidence ... is anecdotal", backed by
  hard counts; lessons woven into each section rather than listed at the end.
- **Paraskevopoulou, Machine-Generated, Machine-Checked Proofs for a Verified Compiler (Experience
  Report, 2026):** the experience section in phases; what the model did well; its limitations; a
  comparison with human work; transcripts kept as the artifact.
- **Nikolov et al., ICSE SEIP 2025:** a "not a research study" disclaimer, and lettered takeaways, if the
  report goes to an SE venue.

Details: [README.md](README.md), *Model papers and posts*.
