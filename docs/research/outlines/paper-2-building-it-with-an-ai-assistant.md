# Paper 2: a self-hosted compiler built with an AI assistant, an experience report

**Type.** Experience report.

**Working titles.**
- *A Compiler and 223 Wrong Beliefs: Building a Self-Hosted Scheme Compiler with an AI Coding
  Assistant*
- *Writing Down What Turned Out False: An Experience Report on AI-Assisted Compiler Construction*
- *Experience Report: A Scheme-to-JavaScript Compiler Built with Claude Code*

**Thesis, in one sentence.** One developer and an AI coding assistant built a self-hosted Scheme
compiler in 31 days, and extended it in two later weeks (2026-11-24 to 12-08). What made the work
dependable was not the model's competence but a set of written disciplines:

- an append-only log of falsified beliefs;
- a plan ranked only by cited evidence;
- ceilings measured before designs;
- documents with declared lifetimes, which carried context across the first month's 30 compactions;
- rules enforced at the moment of the edit.

The developer's short questions caught much of what those disciplines did not. The same disciplines
held when a design plan written by another AI model (Google's Gemini Carbon, in Google's
Antigravity) and reviewed by a third (Claude Fable 5.2) arrived from outside the project's process
(2026-12-03): run as hypotheses, 28 of its beliefs were contradicted, and they ended as findings and closed gates, not as
code.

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

- for the first month, 28 sessions and 18,482 tool calls in the transcripts, and 64 structured
  questions to the developer (the transcripts were not counted after 2026-10-19);
- 433 commits by 2026-12-08 (271 in the first month, 244 of them with co-author attribution);
- a findings log of 223 entries (167 at the end of the first month);
- 166 completed plan tasks and 27 milestones of the optimizer plan (124 tasks in the first month).

Every claim can point at it. Few experience reports have this.

**Length.** The section on the AI-written optimizer plan (§4c) adds about a page. For ICFP's 12
pages, cut elsewhere, most easily in §4b's subsections.

---

## The argument in six points

1. **What was built, and how fast.** A compiler of about 20.6k lines (16,851 of Scheme, 3,749 of
   JavaScript at 2026-12-08), in Scheme and compiled by itself, with an interpreter tier,
   ahead-of-time builds and DevTools support. Built ahead of time it runs 1.53 to 3.59 times Chez's
   time on calls, fixnums, lists, vectors and strings, faster than Chez on floats (0.59) and bignums
   (0.86), and 7.32 times on continuations (ninth stocktake, 2026-12-07). The first month took 31
   days, 271 commits and 124 tasks, tests growing from 2,021 to about 10,000; by 2026-12-08, 433
   commits, 166 tasks and 27 milestones, 12,779 tests in Node.
2. **The assistant was wrong often, and the record caught it.** 223 entries record beliefs that
   turned out false. Most were the assistant's own: estimates from appearances, instruments that
   claimed more than they checked, a document drifting after compaction. Eighteen of the last 32 were
   beliefs written in the optimizer plan, which another AI model wrote.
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
6. **An AI-written plan, reviewed by another AI, run as hypotheses.** The optimizer plan, written
   by Gemini Carbon, reviewed by Claude Fable 5.2 before its commit, and carried out by Antigravity
   to P2.4 and by Claude Code from P3.1, said its own estimates were hypotheses and asked for a
   ceiling before each large milestone, the rule the review proposed. Run that way, 28 of its beliefs
   were contradicted, 15 held and 6 were partly held or untested; two milestones closed at their
   gates and one design was replaced at its gate. Its own instruments were wrong six times. The
   decisions that mattered stayed with the developer.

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
  - how a plan written by another AI model, and reviewed by a third, fared when its estimates were
    run as hypotheses;
  - nine lessons, stated as what this record supports rather than as general findings.
- **The honesty clause.** One project, one developer, one assistant family (apart from the optimizer
  plan and its first fifteen commits, Antigravity's), one month and two later weeks.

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
  Take the table from the ninth stocktake (2026-12-07): built ahead of time against Chez, Racket CS,
  Gambit to C, Gambit to JS, Hoot and plain JavaScript's faithful translations, which do not share an
  axis with the old hand kernels. Give the fourth stocktake's 2.05 to 6.04 times Chez as history.
  Point to paper 1 for the design.

**Evidence:** [../sources/transcript_harvest.md](../sources/transcript_harvest.md), *The founding
prompt*; [../results.md](../results.md) §2, §3.4.1 and §4.1; [../ai_assisted_process.md](../ai_assisted_process.md) §8.

### 3. How the work was done (about 2 pages)

**3.1 Scale and rhythm.**
- **Table 1,** in two columns, the first month and 2026-12-08: sessions, tool calls (87.5% `Bash`) and
  compactions for the first month only, since the transcripts were not counted later; commits, tests,
  findings, tasks and the compiler's lines in both.
- **Weekly activity:** W38 to W42 tool calls, typed messages and commits.
- **Models.** Claude Opus 5 → 5.5; Fable 5.1 for the first assessment; Sonnet 5 in one side session;
  Claude Opus 5.5 in every attributed commit after the first month; Fable 5.2 for the review of the
  optimizer plan's draft (session `d1fc3204`); Gemini Carbon in Google's Antigravity for the plan;
  Antigravity for the first fifteen commits of its run (Mark did not name their model).
- **Who committed.** After the first month every commit carries the assistant's attribution but the
  fifteen that open the optimizer plan's run, which Antigravity made (§4c).
- **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §1.

**3.2 Division of labour.**
- **What the developer did:**
  - set the question and the constraints;
  - asked questions that changed the work, with examples and timestamps;
  - chose among options: 64 structured-question calls, 25 answered with the recommended option, 26
    with another or with free text, 9 dismissed;
  - stopped work: task 68, and "Stop here for now";
  - in the later weeks: the rule for engines ("Chrome and V8 decide"), and the optimizer arc's
    decisions (178's error, 185's `map` kept, P7.1 set aside and P7.2 asked for);
  - designed the documents' shape;
  - commissioned reviews, the stocktakes and the stocktake skill;
  - read commits;
  - approved downloads and installs.
- **What the assistant did:** literature search; every measurement and benchmark runner; the implementation and
  tests; the documents; proposals of order with a recommended option; from 2026-09-27, the commits.
- **Reasoning.** Readers assume either "the AI did it" or "the human did it". The records show a
  specific split worth stating precisely.
- **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §2; [../method.md](../method.md) §9,
  §13 and §14.6.

**3.3 Parallel work.**
- 19 worktree sessions for defects found in passing; 35 side-task proposals; 19 subagents.
- **The costs:** wrong-base worktrees; concurrent benchmarks disturbing each other; a stale report that
  led to lost files.
- **Evidence:** [../ai_assisted_process.md](../ai_assisted_process.md) §4.

### 4. The 223 falsified beliefs, classified (about 2 pages; the paper's spine)

**Model.** Racket on Chez's Figure 3 classifies every language mismatch by how it was resolved, and
the paper is built around it. Do the same with the findings log.

**Table 2 (the spine).** Rows are the 223 entries, grouped by kind of belief:
- an estimate from appearances;
- an instrument or benchmark runner claiming more than it checked;
- the environment (machine, copy, load);
- a design assumption;
- engine behaviour;
- semantics or correctness;
- a document or process.

Columns give how each was found: a measurement, Mark's question, a benchmark correctness check, a unit
test, the review, reading code. Further columns say who held the belief: the assistant, Mark, or,
since 2026-12-03, the text of the optimizer plan, which Gemini Carbon wrote.

R192-R223 are already sorted by what they contradict ([../method.md](../method.md) §14.5): 18 a belief
in the plan's text, 6 an artifact the arc made itself, 8 a belief met while building. R169-R191 are
untagged.

**Points to make:**
- **The distribution** answers what readers want to know: what kind of wrong is an AI-assisted
  project, and what catches it?
- **The two patterns:**
  1. most serious bugs were found by whole-program checks;
  2. many false beliefs were the assistant's statements about its own instruments.

  They become counts instead of examples.

**Before writing:** tag the entries. This is a day's work, listed under *Data and artifacts to
prepare*. A few entries from each kind, quoted with their measurements, make the section concrete.

**Evidence:** [../method.md](../method.md) §6 (the representative entries) and §14.5;
[../ai_assisted_process.md](../ai_assisted_process.md) §6.

### 4b. The disciplines, each with the failure that motivated it (about 2.5 pages)

**Structure:** one subsection per discipline, each giving the failure that motivated it, the rule,
the evidence it worked, and its cost. This mirrors how the project adopted them, and it is the
strongest part of the report.

| discipline | failure that prompted it | evidence it worked | cost |
|---|---|---|---|
| **The findings log**: append-only, only falsified beliefs | the developer asked for a record of where measurements changed the plan (2026-09-18) | 167 entries in the first month, 223 by 2026-12-08; the first assessment singled it out; "Sixteen of the last sixteen entries record a belief that was wrong" | 4,288 lines in the first month, 5,538 by 2026-12-08; line citations that can't stay true |
| **The plan, the only ranking, evidence-cited** | course lost after a compaction (2026-09-21) | updated in 207 of 271 commits in the first month, 298 of 433 by 2026-12-08; answered "why is debugging first now?" after a later compaction | grew from 82 to 504 lines with 77 dated notes in the first month, 1,130 lines and 123 notes by 2026-12-08; not the only ranking since the optimizer plan |
| **Ceilings before designs; profiles find, A/B decides** | estimates from appearances (R4 10-30x became 2.57x; R8; R19) | about 30 ceilings, most saying "don't build it" (paper 3); in the optimizer arc the ceilings decided more milestones than the estimates (§4c) | a ceiling is not a forecast (R148; R219, R223 in the arc) |
| **Documents with lifetimes; one-way links; comments that stand alone** | a design living in an append-only log; comments citing plan items | three stale claims found in two days (R0a) led to the split | the completed file was overwritten ten times anyway |
| **Scheme first, with a hook and an audit** | the rule was broken while written down; a third of a branch's JavaScript belonged in Scheme | the hook fired 42 times on 31 paths in the first month's transcripts; every task and milestone lists the JavaScript it added; compiler Scheme 8,942 then 16,851 lines, JavaScript 2,520 then 3,749 | the hook sees only `Edit` and `Write`; it reminds, never blocks |
| **Bake-offs and prototypes, kept or reverted** | the plan's prior about the calling convention | R10 reversed the prior; task 43 kept; task 68 closed | effort spent on paths not taken |
| **Measuring on more than kernels** | microbenchmarks overfitted (R20); kernels pointed the tier's policy the wrong way (task 80) | corpus and page sets in every policy decision; five modern and two host-interop programs from P0.2 | the sets are small: 23 corpus programs, 3 synthetic, and the seven new programs written for the purpose |
| **A second model as reviewer** | 27 tasks in, the tier had reached no user | the reviewer caught the ordering; the main line caught the reviewer's exception-handling design; in December Fable 5.2's review of the optimizer plan's draft gave it the ceiling rule that cancelled most of its work, and one of its own ideas (tail-filling lists) failed; a second agent read each plain-JavaScript translation against its Scheme | one session |
| **Memory files** | lost provenance ("what is the running log?"); facts specific to the machine | 15 files in the first month, 20 by 2026-12-08; standing decisions not re-asked; during the arc, lessons went into the repository instead | memory goes stale too |

**Evidence:** [../method.md](../method.md) §3 to §11 and §13; [../ai_assisted_process.md](../ai_assisted_process.md) §3, §5.

### 4c. An AI-written plan, reviewed by another AI, run as hypotheses (about 1 page)

**The case.** On 2026-12-03 `19cae2e` added [../../new_compiler_optimizer_plan.md](../../new_compiler_optimizer_plan.md)
whole: 431 lines, a diagnosis, phases P0 to P7 with estimated gains, effort sizes and gates, designs,
an anti-patterns table, a playbook, eleven references. Unlike every earlier ranking, it did not grow
out of a finding, a ceiling or an assessment asked for in a session.

**Points to make:**
- **Where it came from:** Google's Gemini Carbon wrote it, in Google's Antigravity. Mark chose
  Antigravity because he suspected Claude Code "might be being too conservative or limited in trying
  potential optimizations", and to try Gemini Carbon, then new. On first reading he was excited that
  there still appeared to be opportunities for significant optimizations Claude Opus hadn't discovered
  or considered. The draft the review read is
  [../sources/optimizer_plan_draft_2026-12-02.md](../sources/optimizer_plan_draft_2026-12-02.md). Antigravity made the first fifteen
  commits of the run (the plan, `6c00dcc`'s modern-Scheme rules and SRFIs 2, 26, 133 and 241, P0.1
  to P2.4, `203f84d`'s docs catch-up and the Phase 2 checkpoint; Mark did not name their model).
  Claude Code made the 42 from P3.1 on, after Antigravity's quota ran out ([../notes_for_writing.md](../notes_for_writing.md), questions 10 to 12, answered and corrected 2026-12-08; session `d1fc3204`).
- **Its review, before the commit:** Claude Code session `d1fc3204` (a worktree, 2026-12-02T21:50Z to
  2026-12-03T00:53Z). Mark asked Claude Fable 5.2 the same big-picture question, got its own review,
  then gave it Gemini's 517-line draft. "A good inventory and a poor plan": about a dozen code claims
  checked, all but one held (a million-long `delay-force` chain forced fine); the "coupled-ceiling
  trap" contradicted by R153's 1.31x; gains ("8-12x", "5-20x") with no experiment; F2 unsound if the
  stack is flushed inside the `try`; the protocol measured only after building. One rule proposed:
  before any M or L task, an unsound ceiling and the figure that would cancel it; "a good share of
  Phases 5 and 6" expected cancelled. The committed plan (431 lines) adopts it: "engineering
  hypotheses", the spike/ceiling rule and keep bar, §2.2 conceding 1.31x, F2 "Stack-Flush Safe". Don't
  say who made the edits.
- **The framing:** a design by one AI, reviewed by a second, built first in the first one's tool and
  then by Claude Code (Opus 5.5), and measured. Mark allows it to be described because judging how
  AI-generated plans and designs succeed is useful. The review's ceiling rule cancelled the most work.
- **Its rules** (PLAN:31-45): estimates are hypotheses; a ceiling or a Scheme prototype before every
  M or L milestone; a keep bar (a targeted class 5% or targeted benchmarks 15%, or smaller bundles or
  compile latency, or an R7RS or tier gap closed, nothing on V8 slower; otherwise revert and record);
  five gates in A-B-B-A copies. These restate the project's method, with two additions.
- **How measurement treated it:** 28 beliefs contradicted, 15 held, 6 partly held or untested (24 of
  the 28 answered by findings). P6.1 and P6.3 closed at their gates; P6.2's design replaced (the
  planned `throw` 8x slower; built, `fibc` 9.84x); P5.3 built as one boolean (ceiling 1.107x, built
  1.074x, against the plan's 1.4-2.5x and Fable's prediction of under 1.31x); cross-library
  summaries and effect bits closed (R214, R215); parts of seven milestones not built on a
  measurement; the idea both models proposed, tail-filling lists (F3, the review's item 3), failed
  twice (R220, R223). The thesis's three levers were each measured as not the lever; floats closed by other means (0.49 to 0.66 of the native compilers' time
  at the ninth stocktake, from 1.10 to 1.49). Where built, gains came in below the estimates, and
  JavaScript above them.
- **A table of six instructive beliefs,** with what caught each: R212 (the next stocktake and a
  bisection), R217 (a gate's ceiling), R216, R214, R215, R209.
- **The arc's own errors:** six (R206, R208, R212 made on its first day; R219, R222, R223 in its last
  two, each found by the next step within about a day), and the rule of measurement each left.
- **What the assistant did, in the attributed commits (P3.1 on):** ran the ceilings and let them decide; named
  the plan's section in each finding (18 of R192-R223); rewrote the plan's rows into outcomes;
  corrected a reference; found the faults made in Antigravity's span (R206, R208, R212) and task
  177's wrong error.
- **What stayed with Mark:** 178's error, 185's `map` kept, P7.1 set aside and P7.2 asked for, and
  what comes after the plan. `[TODO: Mark: why.]`
- **The commit record, two agents:** 57 commits authored by Mark; 15 (`19cae2e`..`576f5f8`),
  Antigravity's, with no `Co-Authored-By`, 42 (`a44cba9`..`224bf8b`), Claude Code's, with it; the
  first span's `CHANGES.md` entries mostly backfilled in `203f84d`, one finding against 31. Git shows
  only the missing trailer; who made the fifteen is Mark's account. The spans differ in agent, model
  and phase, so don't put the differences down to any one of them.

**Before writing:** put the belief-by-belief list behind the 28/15/6 counts
([../sources/plan_beliefs.md](../sources/plan_beliefs.md)) where a reader can check it. Question 12
is settled: the plan and its outcomes may be described.

**Evidence:** [../method.md](../method.md) §14; [../ai_assisted_process.md](../ai_assisted_process.md)
§9; [../results.md](../results.md) §3.3, §4.1; [../bibliography.md](../bibliography.md), items 14 to 21.

### 5. What went wrong (about 1.5 pages)

**Table 3:** the failure modes of [../ai_assisted_process.md](../ai_assisted_process.md) §6:
instance, how caught, remedy. Pick the seven most instructive:

- **Implemented but not working:** debugger features; a soundness guard on no path the benchmarks
  used (R28).
- **Instruments claiming more than they checked:** "982 of 982".
- **Stale browser results.**
- **Measurement spoiled by the environment** (R142).
- **Drift after compaction.**
- **Drift back to JavaScript.**
- **An instrument, baseline or projection of the arc's own making** (R206, R208, R212, R222).

**Two patterns to state:**
1. Whole-program correctness checks found more serious bugs than unit tests.
2. Several of the assistant's confident statements about its own instruments were the false beliefs.

And one exception to the first: R222's raw entries were never reached under the tier, which no
answer could show, and only a counting test did.

**Also report:** [../bibliography.md](../bibliography.md)'s corrections. The citation errors this
dossier found, an AI-assisted blog post cited as a paper and attributions recalled wrongly, are the
same failure in the literature. So are the optimizer plan's references: wrong venues or authors for
three papers, three cited for what they do not describe, one technique given to the wrong author
(items 14 to 21).

**Reasoning.** An experience report that only lists successes is not credible. This section is the
evidence for §4's disciplines.

### 6. Lessons (about 1 page)

The nine lessons of [../ai_assisted_process.md](../ai_assisted_process.md) §7, each with its
evidence. Say for each whether it is specific to AI assistants or true of any long project.

1. **Write beliefs down so they can be falsified.**
2. **Keep the ranking in one short file read at every task, and expect it to grow.**
3. **Enforce a rule at the moment of decision.**
4. **Ask the instrument what it checked.**
5. **Use a second model as reviewer, and verify the review.**
6. **Short human questions were among the most productive inputs.**
7. **Parallel sessions need conventions.**
8. **Treat a plan from outside as hypotheses, and say so in the plan.**
9. **Keep raw data from the start.**

### 6b. What it says about Scheme (ICFP version only, about 1 page)

**Points to make:**
- **A self-hosted compiler** as its own benchmark, and as a test of whether Scheme compiles itself
  well.
  - The compiler is a 52nd program in the suite, at 2.7 to 3.1 times Chez's time per iteration past
    the first (R155, 2026-10-14). The ninth stocktake's 40.12 ms up front and 48.82 built ahead
    against Chez's 20.39 are at unequal calibrated counts, not per iteration; date whichever is
    quoted.
- **The move from JavaScript to Scheme mid-project.** "Write it in JavaScript now, port later" never
  ported (R56). The Scheme-first rule followed.
- **Where Scheme lost.** Primitives ported to Scheme were 22 to 66 times slower (R113). The evaluator
  in Scheme was 1.23 times slower and stopped (task 68); in December the JavaScript evaluator was
  made faster instead (P7.2, 1.41 to 3.08 times on ten programs).
- **The language counts at 2026-12-08:** compiler Scheme 16,851 and JavaScript 3,749 lines; the arc
  added Scheme +9,839/-1,347 and JavaScript +3,857/-419, each milestone naming its JavaScript's
  reason; the modern-Scheme rules and SRFIs 2, 26, 133 and 241 (`6c00dcc`).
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
- **The transcripts' limits:** only 26% of reasoning was stored, message classification is
  approximate, and the statistics stop at 2026-10-19; the later weeks rest on git and the documents.
- **Two agents, and an origin partly stated rather than recorded:** the review is in the record
  (session `d1fc3204`); that Gemini Carbon wrote the plan and Antigravity made the first fifteen
  commits is Mark's account; the counts judge a plan written by one model and changed where another's
  review pointed; comparisons between the two spans confound agent, model and phase.
- **No control condition.** The report can't say how long it would have taken without the assistant.
- **What "built" means.** Not production with outside users.

### 8. Related work (about 0.5 page)

- Other experience reports of AI-assisted construction of large software, cited by key:
  `carlini2026ccompiler`, `paraskevopoulou2026proofs`, `nikolov2025migrations`. See the model papers
  in [README.md](README.md).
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
- **The findings log as an artifact,** possibly with a short taxonomy of its 223 entries: estimate,
  instrument, environment, design, and so on. Tagging them is a day's work, and it would give §5 a
  real distribution instead of examples. R192-R223 are already sorted by what they contradict
  ([../method.md](../method.md) §14.5).
- **The belief-by-belief list behind §4c's counts** (28 contradicted, 15 held, 6 partly or untested),
  [../sources/plan_beliefs.md](../sources/plan_beliefs.md).
- **Answers to [../notes_for_writing.md](../notes_for_writing.md) questions 10 to 12,** given and
  corrected on 2026-12-08: Gemini Carbon wrote the plan in Antigravity, Claude Fable 5.2 reviewed it
  before the commit, Antigravity made the fifteen commits without a trailer, and the plan and its
  outcomes may be described. The plan is in the repository, so it is released with it.

## Claims to avoid

- Don't claim productivity multipliers. There is no baseline.
- Don't generalize from one model family.
- Don't attribute to the assistant what the developer's question caused, or the reverse. Cite the
  timestamped message.
- Say who wrote, reviewed and began the optimizer plan as Mark stated it and session `d1fc3204`
  shows (Gemini Carbon in Antigravity; Claude Fable 5.2; Antigravity's fifteen commits), and nothing
  more: no model for the fifteen commits, and no claim about who made the edits between the reviewed
  draft and the committed plan.
- Don't blend the first month's transcript counts with the later weeks' git counts in one figure.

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
