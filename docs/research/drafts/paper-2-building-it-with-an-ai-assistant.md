---
title: "Writing Down What Turned Out False: A Self-Hosted Scheme Compiler Built with an AI Coding Assistant (Experience Report)"
author: Mark Friedman
affiliation: "[TODO]"
abstract: |
  One developer and an AI coding assistant built a self-hosted compiler from R7RS Scheme to
  JavaScript in 31 days and worked on it again for two weeks from late November, and what made the result
  dependable was a set of written disciplines more than the model's competence. The compiler is
  written in Scheme and compiles itself. It has an interpreter tier, ahead-of-time builds and support
  for the browser's debugger. Built ahead of time it runs between 1.53 and 3.59 times Chez Scheme's
  time on five of eight workload classes, faster than Chez on floating point and bignums, and 7.32
  times Chez's time on continuations. The record of the work is complete enough to count from: in
  the first month, 28 sessions with 18,482 tool calls and 30 context compactions; by the end, 433
  commits, 166 completed planned tasks and 27 milestones of an optimizer plan, and an append-only log
  of 223 beliefs that turned out to be false. I report how the work was divided between me and the
  assistant, the disciplines that carried context across compactions and kept the measurements
  honest, how an optimizer plan written by another AI model and reviewed by a third fared when its
  estimates were run as hypotheses, the failure modes and how each was caught, and what the project says about
  Scheme as a language for writing its own compiler. The evidence is one developer's, and the claims
  are scoped to it.
bibliography: ../references.bib
---

<!-- Numbers in the abstract. The first month (2026-09-18 to 2026-10-18): 31 days, 28 sessions,
18,482 tool calls, 30 compactions: ai_assisted_process.md §1; the transcript statistics were not taken
for later sessions. The later work: 2026-11-24 to 2026-12-08 (README.md, "Nothing was committed between
2026-10-19 and 2026-11-06, nor between 2026-11-08 and 2026-11-23"). By the end, at 224bf8b: 433
commits; 193 rows of compiler_plan_completed.md, 166 numbered tasks and 27 milestones P0.1-P7.2:
ai_assisted_process.md §1, "At 224bf8b". 1.53-3.59x Chez on call, fixnum, list, vector, string; 0.59 on
flonum, 0.86 on bignum, 7.32 on continuation, built ahead of time: results.md §4.1, the ninth stocktake
of 2026-12-07 at d2f8d86. 223 entries: R1-R223 (method.md §6), R168 written 2026-11-06 for the dossier
(bibliography.md, "Corrections"). -->

# Introduction

This report asks whether one person with an AI coding assistant can build a serious compiler, one
that compiles itself, conforms to a language standard and runs within a small factor of native Scheme
compilers on some workloads, and what it takes to trust the result.

It describes one attempt. Between 18 September and 18 October 2026 I worked with Claude
Code to add a compiler to Scheme-JS, an R7RS-small interpreter written in JavaScript.
<!-- ai_assisted_process.md §1: 2026-09-18T18:02Z to 2026-10-19T04:09Z UTC, 31 days -->
The compiler that came out of that month is written in Scheme, compiles itself, and is the default
execution path in the command line, the browser and both REPLs. The assistant wrote nearly all of
the code and ran every measurement. I set the question and the constraints, asked questions, chose
among options and stopped work that was not paying.

From 24 November to 8 December I worked on it again: first measuring it on other JavaScript engines
and in the browsers, then, for five days, running an optimizer plan that arrived in one commit. That
plan was written by Google's Gemini Carbon model in Google's Antigravity, and reviewed before it was
committed by another Claude model, Claude Fable 5.2. Antigravity also made the first fifteen commits
of its run, and the assistant made the rest (Section 6).
<!-- README.md: no commits 2026-11-08 to 2026-11-23; method.md §13 (2026-11-24 to 2026-12-02) and §14 (2026-12-03 to 2026-12-08);
the plan's authorship, its review and the fifteen commits: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

The assistant was wrong often. Most of what follows is about how that was caught. Early in the
first day I asked for a document that would record where measurements changed the plan, and it
became an append-only log of beliefs that turned out to be false, each with the measurement that
showed it. By the end of the first month it held 167 entries. A 168th was added while I prepared
these papers, and by 8 December there were 223.
<!-- method.md §6: R1-R167 at 4f6d37d, R1-R223 at 224bf8b; bibliography.md, Corrections: "The findings log gained R168" -->
That log, a ranked plan read at the start of every task, a habit of measuring the best case before
designing anything, and a few rules enforced at the moment of the edit carried the work across the
first month's 30 context compactions and caught most of the errors that mattered. The rest were
caught by short questions of mine.

The report offers:

- the scale of the build, counted from session transcripts and the repository;
- the division of labour, as the records show it;
- the falsified beliefs, classified by kind and by how each was found;
- the disciplines, each with the failure that prompted it, the evidence it worked, and its cost;
- an optimizer plan written by another AI model, reviewed by a third and run as a set of
  hypotheses: its rules, what measurement made of its estimates, the errors of its own instruments, and the decisions that
  stayed with me;
- the failure modes, and how each was caught;
- nine lessons, stated as what this record supports rather than as general findings;
- what the project says about Scheme as the language of its own compiler.

The evidence is one project and one developer, with one family of models apart from the optimizer
plan and its first fifteen commits, over one month and two later weeks, and I am both the developer
and the author. Section 10 takes up what that means for the claims.

# The system and the starting point

**The interpreter.** Scheme-JS was built from November 2025 to September 2026 as a tree-walking
interpreter in JavaScript, with a trampoline for tail calls and first-class continuations. It
had JavaScript interoperability from its first day, hygienic macros, `define-library`, the full
numeric tower and a debugger with REPL front ends in Node and the browser.
<!-- timeline.md, "Before the compiler" -->
It was built with other AI tools: the first commit says the code was created by me and Google
Gemini 2.5, the rules file sits where Antigravity expects it, and 16 commits are by Google's Jules
agent. <!-- ai_assisted_process.md §8: 04a069d, 01b5dcb, 16 commits by google-labs-jules[bot] -->
How the interpreter's work was divided among those tools is not established by the records, and this
report does not use that period as evidence.

It was slow. Naive `fib(30)` took 6,524 ms against 10 ms in plain JavaScript on V8, a factor of 650.
Gambit's interpreter took about 240 ms and Racket CS 6.3 ms. A CPU profile put about 95% of the run
in interpretive overhead and about 2.3% in arithmetic. <!-- results.md §2; R0 -->

**The founding prompt.** My first message of the compiler effort, on 18 September 2026, attached
three documents on implementing continuations on a native stack [@pettyjohn2005continuations;
@marshall2009unexceptional; @marshall2025method] and asked whether a compiler, replacing or
augmenting the interpreter, could improve run-time performance substantially. It named the options
I had thought of (a bytecode VM perhaps with a JIT, WebAssembly, and transpiling to JavaScript) and
set four constraints: keep today's JavaScript interoperability, work in browsers and from the
command line, keep REPLs in both, and keep full-featured debuggers in both. It asked the assistant
to research the Scheme, Lisp and dynamic-language compiler literature, to build targeted benchmarks
and instrumentation, to compare against other major Schemes, and to ask me clarifying questions.
<!-- sources/transcript_harvest.md, "The founding prompt"; method.md §1 -->
Six minutes later it asked four structured questions. My answers fixed the frame: full multi-shot
`call/cc`, full debugging fidelity on compiled code by default, "No specific workload yet", and for
now only the analysis and a plan. <!-- method.md §1: fde7a519, 18:08Z, answered 18:20Z -->

One of the three attached documents later turned out to be a blog post written with an AI's help,
which the project's own documents had cited as a paper. Section 7 returns to it.
<!-- bibliography.md, correction 1 -->

**What exists now.** The compiler is a Scheme library of 16,851 lines of Scheme and 3,749 of
JavaScript on 8 December, from 8,942 and 2,520 at the end of the first month. The project's rules
allow JavaScript there only for the runtime, code generation through `new Function`, and the
protocol that saves and resumes compiled frames.
<!-- method.md §11, the table: src/compiler at 4f6d37d (2026-10-18) and 224bf8b (2026-12-08). The JavaScript items are the carve-outs listed in method.md §11, "The rule". -->
It compiles each procedure to a JavaScript function on the native stack, with a resumable twin used
when a continuation is captured, so the browser's debugger shows Scheme frames. A tier compiles
procedures as a program runs; whole programs can also be built ahead of time into a single ES module
that runs with no interpreter. The design is the subject of a companion paper.
[TODO: cite paper 1 once it has a title.] Table 1 places the ahead-of-time build against native
compilers, two other Schemes compiled for V8, and plain JavaScript.

| class | Chez | Racket CS | Gambit to C | Gambit to JS | Hoot | plain JS |
|---|---|---|---|---|---|---|
| call | 3.59x (8) | 2.91x (8) | 2.96x (8) | 0.40x (8) | 0.28x (8) | 1.57x (7) |
| fixnum | 1.56x (4) | 1.38x (4) | 1.56x (4) | 0.14x (4) | 0.23x (4) | 1.63x (4) |
| bignum | 0.86x (2) | 0.72x (2) | 0.64x (2) | 0.014x (2) | 0.0084x (2) | 1.43x (2) |
| flonum | 0.59x (9) | 0.49x (9) | 0.66x (9) | 0.048x (9) | 0.17x (9) | 2.63x (8) |
| list | 3.58x (18) | 2.19x (18) | 2.81x (18) | 0.17x (15) | 0.15x (18) | 2.54x (12) |
| vector | 2.55x (4) | 1.54x (4) | 1.11x (4) | 0.12x (3) | 0.17x (4) | 1.88x (3) |
| string | 1.53x (4) | 0.59x (4) | 1.64x (4) | 0.066x (4) | 0.013x (4) | 2.70x (3) |
| continuation | 7.32x (3) | 1.72x (3) | 2.40x (3) | 0.18x (3) | 0.044x (3) | |

: Table 1. The compiler's output built ahead of time, by workload class of the R7RS benchmark suite
[@ecraven-r7rs-benchmarks]: its time over each other system's, with the number of programs in
parentheses. Below 1 is faster than the other system. Hoot [@hoot] compiles Scheme to WebAssembly,
run here by the same Node. Plain JavaScript is a faithful translation of each program, not the
hand-written kernels of earlier comparisons, so its column does not share an axis with theirs. Apple
M1 Pro, Node v24.11.1, 7 December 2026. Each figure's 95% interval, from the noise between runs, lies
within 5% of it against the native compilers and plain JavaScript. Against Gambit's JavaScript and
Hoot the figures have two significant digits, and the widest interval there is on vectors against
Gambit's, 0.12 to 0.13.
<!-- results.md §4, §4.1: the ninth stocktake, 2026-12-07, at d2f8d86; intervals in results.md §4.1's
table (r7rs_benchmark_results.md:139-172). Plain JavaScript as translations: results.md §4.1, third bullet,
and method.md §13, "Plain JavaScript as a yardstick". Hoot runs on "the same Node as ours": results.md §1.4. -->

Continuations are still the class farthest from Chez, as the calling-convention bake-off predicted
(Section 5.6): capture on a native stack is paid for by unwinding and rebuilding frames. Compiling a
`call/cc` whose continuation only escapes as a region the escape returns to, built in December, took
the class from 23.2 to 7.32 times Chez's time between the eighth and ninth stocktakes. Against
Gambit's JavaScript back end, which keeps its own frame stack, and against Hoot, the build is faster
in every class. The stocktake of 7 November, before the later work, had the build at 2.05 to 6.04
times Chez's time outside bignums and continuations, and 31.7 on continuations.
<!-- results.md §4.1, first and second bullets ("continuations 1.72-7.32 from 5.43-23.2"; "The fourth
stocktake had Chez at 2.05-6.04 outside bignums and continuations, and 31.7 on continuations"); results.md
§4.4, "Continuations, 2.7-3.2x compiled: P6.2"; method.md §14.3, P6.2 -->


# How the work was done

## Scale and rhythm

Table 2 gives the scale. The figures for the first month come from streaming every session
transcript under the project's Claude Code directories, de-duplicated by record identifier, and from
`git`. The later weeks' transcripts were not counted, so their column holds only what `git` and the
documents show.
<!-- ai_assisted_process.md, "Sources and conventions" and §1, "At 224bf8b": "Counted from git and the documents, not from transcripts" -->

| measure | first month, to 18 October | to 8 December |
|---|---|---|
| span | 31 days, from 18 September 2026 | from 18 September to 8 December, with nothing committed between 19 October and 6 November or between 8 and 23 November |
| top-level sessions | 28 (9 in the repository root, 19 in worktrees) | not counted |
| subagent runs | 19 | not counted |
| tool calls | 18,482 in top-level sessions (87.5% shell commands), 1,289 in subagents | not counted |
| my messages at a turn boundary | 321, plus 9 interruptions and about 40 sent while the assistant worked | not counted |
| structured questions to me | 87, in 64 calls | not counted |
| context compactions | 30 (14 requested, 16 automatic) | not counted |
| commits | 271 (244 with Claude Opus 5.5 as co-author, 1 with Claude Opus 5) | 433 (391 and 1; 41 with no attribution) |
| tests | 2,021 at the start; 10,004 in Node and 9,598 in the browser | 12,779 in Node, 12,126 in headless Chrome |
| change log | 4,069 lines before, 16,598 after | 21,213 lines |
| findings log entries | 167 | 223 (one written while preparing these papers) |
| planned tasks completed | 124 | 166, and 27 milestones of the optimizer plan |
| compiler source, Scheme and JavaScript | 8,942 and 2,520 lines | 16,851 and 3,749 lines |

: Table 2. The record of the build. <!-- ai_assisted_process.md §1, both tables; R168 from bibliography.md;
method.md §11 for the compiler's lines. The gaps as README.md states them. -->

Of the first month's 18,482 top-level tool calls, 16,173 were shell commands: tests, benchmarks, `git`, and much
file reading. Only 519 were edits, 410 whole-file writes and 216 file reads through the dedicated
tools. 674 drove the built-in browser pane, for browser tests and debugger work.
<!-- ai_assisted_process.md §1, "What the tools were" -->

The work was not evenly spread (Table 3). The first day alone produced the measurement baseline, a
rework of the interpreter's representation, the calling-convention bake-off and the first increments
of the compiler tier. The busiest single day by tool calls was 5 October, with 2,061.
<!-- ai_assisted_process.md §1 -->

| ISO week | dates | tool calls | my typed messages | commits |
|---|---|---|---|---|
| W38 | 09-18 to 09-20 | 1,023 | 31 | 3 |
| W39 | 09-21 to 09-27 | 3,345 | 87 | 35 |
| W40 | 09-28 to 10-04 | 4,731 | 83 | 89 |
| W41 | 10-05 to 10-11 | 7,704 | 82 | 104 |
| W42 | 10-12 to 10-18 | 2,945 | 37 | 40 |

: Table 3. Activity by week. <!-- ai_assisted_process.md §1, "Activity by ISO week" -->

Commits were few and large in the first week, and carry no attribution to the assistant. On 27
September I asked the assistant to "commit and push" after each task and to continue "with as many tasks as
possible until you need my input". From then on most commits are the assistant's, with attribution.
After the first month every commit carries it except fifteen, the first fifteen of the optimizer
plan's run, which were made by another agent (Section 6).
<!-- ai_assisted_process.md §1, "Who committed": fde7a519, 2026-09-27T04:53Z; "After it, every commit to 224bf8b carries the attribution but the 15 that open the optimizer arc";
who made the fifteen: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

Three long sessions carried the plan in the first month: one of 12 active days from the founding
question, a one-day session that reordered the plan, and one of 20 active days that ran to its end,
with 10,411 tool calls and 20 compactions. The model was Claude Opus 5 until 23 September and Claude
Opus 5.5 from then on, and every attributed commit after the first month names Claude Opus 5.5. A
different model, Claude Fable 5.1, wrote the first outside assessment (Section 5.8), Claude Fable
5.2 reviewed a draft of the optimizer plan in December (Section 6), and Claude Sonnet 5 answered part
of one side session. One other tool took part. In Google's Antigravity, Google's Gemini Carbon model
wrote the optimizer plan, and Antigravity made the fifteen commits after the first month that carry
no attribution.
<!-- ai_assisted_process.md §1, "Three long sessions" and "Models"; "At 224bf8b": of the 162 commits since 4f6d37d, 147 carry Claude Opus 5.5 and 15 none;
Gemini Carbon, Fable 5.2 and Antigravity: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 (Fable 5.2 ran in a worktree, 2026-12-02T21:50Z to 2026-12-03T00:53Z).
Mark did not name the model behind the fifteen commits. -->

## Division of labour

Readers tend to assume either that the AI did the work or that the human did. The records show a
more specific split.

**What I did.** I set the question and the constraints, and answered the first structured questions
that fixed the scope. I asked questions that changed the work. On the first evening I asked "How do
we know that the benchmarks that we've created are the right ones", and the answer was a measurement
showing the benchmarks were fitted to the optimizations (Section 4).
<!-- ai_assisted_process.md §2: fde7a519, 2026-09-18T23:37Z; R20 -->
On the second day I asked why the compiler was being written in JavaScript, which began its move to
Scheme. <!-- 2026-09-19T21:36Z -->
Reading the door between the interpreter and the compiler, I asked why it called the compiler
through JavaScript's `call`, which found a user-visible interop defect and reordered the plan.
<!-- fde7a519, 2026-09-29T23:20Z; f710fb1d, 2026-09-30T17:33Z; compiler_plan.md:91-101 -->
Before the evaluator was ported to Scheme I asked "Do we know whether or not compiled Scheme is fast
enough", which put a ceiling measurement first. <!-- method.md §9: b7ef4476, 2026-10-10T19:39Z; task 68 -->
One entry of the findings log records two documentation errors "both found by being asked a direct
question". <!-- R22, compiler_findings.md:535 -->

I chose among the options the assistant set out. In the first month it asked 87 structured questions in 64 calls; 60 of
the calls marked one option as recommended. I answered 25 calls with the recommended option and 26
with another option or my own text. I dismissed 9, usually to ask a question first, refused 3 and
answered 1 by a message. <!-- method.md §9 -->
Sometimes the right answer was to widen the question. Asked to choose a policy for when the tier
compiles, I asked which benchmarks the options had been assessed on, then said the decision
deserved "a more realistic set of benchmarks". Asked to accept or revert a prototype that changed
how numbers are represented, I asked for more work on floating-point performance first, and it was
then kept. <!-- ai_assisted_process.md §2: b7ef4476, 2026-10-02T19:08Z, 19:22Z; 2026-10-05T23:10Z; task 80, task 43 -->

I stopped work. The port of the evaluator to Scheme was built on a branch, ran every suite, and was
closed on my judgement that it gave "not a big gain" for its complexity and cost, after the
assistant had proposed continuing with its bootstrap. On the last night I answered the question of
what to take next with "Stop here for now". <!-- method.md §10: b7ef4476, 2026-10-11T18:46Z; ai_assisted_process.md §2: 2026-10-19T00:14Z -->

The later weeks show the same kinds of decision. When the compiler was measured on three engines
and in three browsers, I set the rule for weighing them: "Chrome and V8 decide", and Firefox and
Safari "weigh in but cannot overrule". During the optimizer plan's run I chose between two tiers'
error messages, kept a version of `map` that a built and measured change would have replaced, and
set one of the plan's last two milestones aside while asking for the other (Section 6).
<!-- method.md §13, "A rule for engines, the user's" (2026-11-25, compiler_plan.md:963); method.md §14.6 -->


I designed the documents' shape (Section 5), commissioned the reviews and the cross-implementation
stocktakes, read commits, and approved everything that crossed the machine's boundary: downloads of
other people's code, installs of other Schemes, system tools.
<!-- ai_assisted_process.md §2 -->

**What the assistant did.** It did the literature search and the founding analysis, with its first
web search within two minutes of the question. It built every benchmark runner and profile and ran
every measurement. It wrote the implementation and its tests, the findings log, the plan, the design
document and the change log. It proposed the order of work with a recommended option, suggested side
tasks for defects found in passing, and from 27 September made the commits.
<!-- ai_assisted_process.md §2, "What the assistant did" -->
The findings log is written in its voice. The entry on the benchmarks reads "eight microbenchmarks
that *I* wrote", and its running notes list "THREE OF MY OWN BUGS, all found by benchmark
correctness checks, NOT the test suite". <!-- R20, compiler_findings.md:509-510; memory compiler-investigation.md line 789 -->

The split matters for Section 4. When I say below that a belief was "the assistant's", I mean it was
written by the assistant in a plan, a log entry or a report, and was not something I had asserted.

## Parallel work

Defects found in passing were not fixed on the main line. The assistant proposed them as side tasks
(35 proposals), and I started most as separate sessions in fresh git worktrees: 19 sessions, with a
median length of 2.7 hours, which together took 55 of my messages and 3,274 tool calls. Their titles
show the kind of work: "Fix reader hang on square brackets", "Keep exact complex arithmetic exact".
Of 23 such branches, 17 were merged directly and most of the rest under other names. The deliberate
exception is the evaluator port's branch, kept unmerged for reference. Nineteen subagent runs mapped
code before large steps or evaluated a skill. <!-- ai_assisted_process.md §4 -->

Parallelism had costs, all recorded. Worktrees made by the desktop application started from `main`,
which lacked the rules, the compiler and the downloaded test corpus. Concurrent sessions on one
laptop disturbed each other's benchmarks, and once I paused a session so that another could measure
on a quiet machine. Most expensively, a session reported uncommitted changes in "the main checkout"
from a status taken seven minutes earlier. I read that as the `main` branch, switched branches, and
the downloaded corpus was stashed and removed from disk.
<!-- ai_assisted_process.md §4, "Costs of parallelism": 33ea4d58, 2026-09-30T23:10Z -->

# The falsified beliefs, classified

The findings log is "an append-only record of what we believed that turned out to be false, and the
measurement that proved it". It is not the history, which is the change log, and not the design,
which has its own rewritable document. An entry is added when a measurement contradicts something
written down, a gate in the plan is missed, or a technique the plan did not anticipate is used.
Entries are never edited away; a superseded passage gets a callout to the entry that superseded it.
<!-- method.md §6, "What it is" -->
At the end of the first month it was 4,288 lines long, and on 8 December 5,538 lines with 223
entries. Every entry from the 109th on states the belief first ("Believed since ...") and then what
showed it false.
<!-- method.md §6, "Size and shape": 4,288 lines at 4f6d37d; 5,538 lines and R1-R223 at 224bf8b; "Every entry since R109 states the belief first" -->

I asked for it on the first day, as a document that would "record the places where you've adjusted
the plan based on measurements", "a living doc that records new data and new decisions", keeping the
old data beside the new. <!-- method.md §6: fde7a519, 2026-09-18T20:57Z -->

Following the experience report on rebuilding Racket on Chez Scheme [@flatt2019rebuilding], which
is organized around one table classifying every mismatch it met, this section is meant to be built
around one classification of the log. Table 4 is that classification's skeleton. Its rows are kinds
of belief. Its columns are how each was found, and who held it. Since December a belief can also be
written in the optimizer plan of Section 6, which another model wrote, so the table has a column for
that.

[TODO: tag the 223 findings. Fill Table 4 with counts; then rewrite this section's prose around the
distribution. Until then the table shows only its intended rows and columns.]

| kind of belief | measurement | my question | whole-program correctness check | unit test | outside review | reading code | held by the assistant | held by me | written in the optimizer plan | total |
|---|---|---|---|---|---|---|---|---|---|---|
| an estimate from appearances | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| an instrument claiming more than it checked | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| the environment (machine, copy, load) | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| a design assumption | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| engine behaviour | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| semantics or correctness | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| a document or process | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| total | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | 223 |

: Table 4. The 223 entries of the findings log, by kind of belief, by how each was found, and by who
held it. [TODO: counts.]

One slice is already sorted. Of the 32 entries written during the optimizer plan's five days, 18
contradict a belief in the plan's own text, 6 an instrument, baseline, ceiling or projection the
work had made itself, and 8 a belief met while building.
<!-- method.md §14.5: R192-R223; 18 (R192-R194, R200-R202, R205, R207, R209-R211, R214-R218, R220, R221), 6 (R206, R208, R212, R219, R222, R223), 8 (R195-R199, R203, R204, R213). Entries R169-R191, from 2026-11-24 to 2026-12-02, are untagged. -->

Table 5 gives one or two entries for each row, chosen from the representative entries the project's
own notes pick out. They are examples, not counts, and the assignment of each to a row is
provisional until the tagging is done.

| kind (provisional) | example belief | what the measurement showed | how it was found |
|---|---|---|---|
| estimate from appearances | reworking the interpreter's representation would gain 10 to 30 times; lexical addressing would be the biggest single win | 2.57 times on the suite; lexical addressing worth about 1.17 times at most | measurement against the plan's gate |
| estimate from appearances | a ceiling measured for an evaluator in Scheme (1.27 to 1.31 times) forecast the real one | the first real version took 2.0 to 2.5 times, then 7 to 8 times | building it |
| instrument | the eight microbenchmarks measured which optimizations help | 98.0% of their primitive calls hit an inlined primitive, against 34.2% in real code; the tier's 12 times became 1.39 times | my question |
| instrument | every published speedup of the early tier | taken in an unsound configuration; the sound one compiled 0 of 41 programs | running the canonical programs |
| instrument | a test run reported "982 of 982" | it counted three failures as passes | writing a test that needed the feature |
| environment | the code alone decides a timing | a copy of the repository ran a program a fifth faster than the repository itself | an implausible number |
| design assumption | the first code-generation target is an analysis over the IR | it was a runtime representation: one cell per primitive recording whether it was rebound | a ceiling measurement |
| design assumption | the tier was weak on symbolic code | the standard library had been interpreted | porting a pass to Scheme |
| design assumption | an escape fast path for `call/cc` was worth ranking first | captures are rare in real programs; 9 of 77 uses fell in its scope | counting uses in a corpus |
| engine behaviour | small-integer kernels needed type and range inference | they needed a cheaper test, `(x \| 0) === x` | measurement |
| semantics or correctness | six thousand unit tests covered operand order | a differential fuzzer's first 5,000 programs found an operand-order bug | a whole-program check |
| document or process | writing code in JavaScript now and porting it later is free | nothing written in JavaScript to be ported was ever ported | [TODO: check when tagging] |
| document or process | the project's documents cited their sources correctly | five attributions were wrong | verification while preparing this report |
: Table 5. Example entries for each row of Table 4. Examples only. Examples of beliefs written in
the optimizer plan are in Table 6.
<!-- method.md §6, "Representative entries": R4, R148, R20, R28, R85, R142, R61, R45, R111, R162, R81
(method.md §5), R56, R168 (bibliography.md). "How it was found" for R4, R20, R28, R85, R142, R61, R45,
R111, R81: method.md §4, §5, §6 and ai_assisted_process.md §6. R162's, R148's and R56's columns
need checking against the log when tagging. -->

Two patterns are visible in the examples and in the project's notes, and the tagging should turn them
into counts. First, the most serious bugs were found by checks over whole programs (the benchmark
programs' own answers, a differential fuzzer) and not by unit tests. Second, many of the false
beliefs were the assistant's statements about its own instruments. The method notes already list at
least two dozen of the first 167 entries in which a benchmark runner, audit or test said more than it
checked. The optimizer plan's run added six entries in which something the work had made itself was
wrong: two instruments, a baseline, a ceiling, a design and a projection (Section 6).
<!-- method.md §5, last paragraph: "At least two dozen of the 167 findings"; method.md §14.5: R206, R208, R212, R219, R222, R223 -->
One entry gives the shortest statement of the problem: "A benchmark that produces a number is not a
benchmark that produced the right number". <!-- R24, compiler_findings.md:590-591 -->

# The disciplines, each with the failure that prompted it

None of the disciplines below was designed up front. Each was a response to a recorded failure, and
each has a cost. I give them in roughly the order they were adopted.

## The findings log

**The failure.** None at first: I asked for the log on the first day, before anything had gone wrong,
as a record of where measurements changed the plan. It began as a revision log inside the strategy
document and became its own append-only file when that document was split by lifetime on 22
September (Section 5.4).
<!-- method.md §6, "Why it exists" -->

**Evidence it worked.** The log made the assistant's errors visible to me and to later sessions,
including sessions after compaction that had no memory of making them. It also made patterns visible
that a corrected document would have hidden. Its preamble notes that two early entries "both ...
failed the same way, by reasoning about which structures *looked* expensive instead of measuring",
and a third entry calls itself "the third time in this log". <!-- method.md §4: R4, R8, R19 -->
The outside assessment of 26 September singled the log out: "Sixteen of the last sixteen entries
record a belief that was wrong and how it was found". <!-- method.md §6 -->

**Cost.** 4,288 lines by the end of the first month, and 5,538 by 8 December. Line-number citations
inside an append-only file cannot be kept true, and one early entry's citation already no longer
resolves. <!-- method.md §6; method.md §1: compiler_findings.md:89-92 -->

## One plan, the only ranking, every row citing its evidence

**The failure.** After a context compaction on 21 September, asked "what's next", the assistant
improvised from the project roadmap instead of continuing the plan, then improvised differently a
turn later. Recovering the plan from the transcript showed it had been intact all along. I noticed
the change of course and said "we have gotten off the rails a bit since the compaction".
<!-- method.md §7, "Why it exists": CHANGES.md:5915-5922; fde7a519, 2026-09-21T23:46Z, 2026-09-22T22:10Z -->
At the time the old strategy document was 2,388 lines with its plan at line 2057, and the roadmap
had two items both labelled first, nine lines apart in one table.
<!-- method.md §7: CHANGES.md:5939-5949 -->

**The rule.** I asked for "an explicit, living document that records the plan's tasks, their order,
and their dependencies", and named it. Its rules:

- it is the only place that ranks compiler work;
- it is read before starting a task and updated when finishing one;
- a task's number never changes once cited;
- each row cites the finding that puts it where it is;
- links run from the plan to the findings, never back;
- the completed list keeps only the fifteen most recent, with every completion in a separate
  append-only file.

<!-- method.md §7, the rules table -->
That last rule was mine: I wanted the list kept small "to help ensure adherence to the plan between
session compactions". <!-- method.md §7: fde7a519, 2026-09-23T22:53Z -->

**Evidence it worked.** It changed in 207 of the first month's 271 commits, and in 298 of the 433
by 8 December. After a later compaction I asked why debugging had become the top priority, since "It
didn't seem to be before the compaction", and the answer was in the plan: a finding the day before
had put it first.
<!-- ai_assisted_process.md §3: fde7a519, 2026-09-23T17:32Z; R54; method.md §7, "At 224bf8b" -->
At the end of the first month it had 77 dated notes saying what moved and why, and 23 decisions
listed so that they are not reopened, 17 of which mention me. On 8 December it had 123 notes and 29
decisions, 23 of which mention me. <!-- method.md §7, §9, both at 4f6d37d and at 224bf8b -->

**Cost.** It grew from 82 lines to 504 in the first month, and to 1,130 by 8 December. Asked in
October whether its size had become a problem, the assistant answered that it read the file in full
without difficulty, but that the dated notes "grow without limit" and are "the pattern that once
buried the plan's next step".
<!-- method.md §7, "What the rules cost": b7ef4476, 2026-10-14T23:50Z; "At 224bf8b the plan is 1,130 lines" -->
Other losses continued: twice I had to tell a session that it had been in the middle of asking me
questions when a compaction happened. And the rule that it is the only ranking has not held since 3
December, when the optimizer plan began ranking its own milestones beside it (Section 6).
<!-- ai_assisted_process.md §3; method.md §7, last paragraph, and "Where a document and the code disagree" -->

## Ceilings before designs; profiles find, comparisons decide

**The failure.** Estimates from appearances. The founding plan's first stage was gated at 10 to 30
times, and it delivered 2.57 times. The item the plan called "probably the biggest single win" was worth
at most about 1.17 times. Later, a profile taken at 9 ms of wall time, where the profiler's own
overhead was 66% of the samples, suggested a direct self-call; built and measured, it was 7% slower.
<!-- method.md §2, §4: R4, R5, R19 -->

**The rule.** Before designing an optimization, measure its ceiling: emit the code as if the
optimization were perfect, unsoundly if need be, and see what it would buy. Use profiles to find
candidates and A/B comparisons to decide. Record benchmark sizes with every result and refuse
comparisons across sizes. <!-- method.md §4 -->
The model entry is the guard that every inlined primitive runs. Emitting the fast path with no guard
at all showed the guard cost the call class 1.96 times and the fixnum class 1.93 times. An analysis
over the IR could not have recovered that, since a binding can change at any call, so the remedy was a
runtime representation instead. <!-- R61, method.md §4 -->

**Evidence it worked.** Several ceilings said not to build the thing. On the last day of the build, two
ideas proposed by the second written assessment were measured within hours: direct calls to known
local procedures had a ceiling of 1.03 times and were not built; compiling a closure as one function,
1.08 times. <!-- method.md §8: tasks 138, 139 -->
A ceiling for a closed-world rule, measured before building it, demoted four planned tasks to "worth
their smaller code only". <!-- method.md §4: R153, tasks 119-122 -->
In December the optimizer plan's own version of the rule decided more of its milestones than its
estimates did (Section 6). <!-- method.md §14.3 -->

**Cost.** A ceiling bounds the gain, and it is not a forecast. The ceiling for an evaluator in Scheme
was 1.27 to 1.31 times the JavaScript evaluator's time. The first real version took 2.0 to 2.5 times,
then 7 to 8, for reasons the ceiling's smaller loop never met. <!-- R148, method.md §4 -->

## Documents with declared lifetimes

**The failure.** Three kinds of loss across compactions, all recorded: lost course (above), lost
questions, and lost provenance. When the assistant cited a "running log", I asked what and where it
was. It was a memory file outside the repository. <!-- ai_assisted_process.md §3: fde7a519, 2026-09-21T23:58Z -->
Separately, the current design lived inside what was meant to be an append-only log. And reading
the documents for another purpose found three stale claims in two days.
<!-- ai_assisted_process.md §6: R0a, CHANGES.md:6030-6035; CHANGES.md:5939-5958 -->

**The rule.** The project's rules file now holds a table saying which document takes which change,
by lifetime: rewritable (the roadmap, the architecture, the design), living (the plan), append-only
(the change log, the findings, the completed tasks) and frozen (the archive). Links run one way, from
living documents to append-only ones. Comments in source must stand alone, because I found comments
citing plan items: "We can't assume that readers of the code have read the plan".
<!-- ai_assisted_process.md §3; CLAUDE.md:56, 62-77; fde7a519, 2026-09-19T23:43Z -->

**Evidence it worked.** Each rule answers a recorded loss, and the plan's handoff after compaction is
shown working above. The records show the documents in use; they do not measure the effect.

**Cost.** The rules did not stop rot. The append-only completed file was overwritten whole, with a
single row, by ten commits in a row; when this was noticed it held ten rows where 41 belonged, and it
was rebuilt from git history. <!-- method.md §7: CHANGES.md:9034-9063 -->

## Scheme first, with a hook and an audit

**The failure.** On 23 September I asked to "prioritize writing as much of the compiler code in
Scheme initially", and the plan recorded that new compiler code starts in Scheme. Six days later,
reading "the last few commits", I found mostly new JavaScript. An audit that day found about a third
of the JavaScript added belonged in Scheme. The assistant's own memory file gives the cause:
"extending the open JavaScript file was easiest". <!-- method.md §11: fde7a519, 2026-09-23T18:20Z, 2026-09-29T20:55Z; memory scheme-first-for-new-code.md -->

**The rule.** I asked whether something needed to change, then "Do we need a hook, perhaps?" The
answer, in the memory file's words, was "enforcement at the moment of decision, not more text". The
rule went into one place in the rules file, with a list of what may be JavaScript. A shell hook runs
before every edit or write: if the edit adds a function to a JavaScript file under `src/`, it reads
that list from the rules file and returns it to the assistant, asking it to name the item that
requires JavaScript or to write Scheme. It never blocks, since "a block would only make the edit be
retried". A Scheme program counts the lines of each language added and removed since a given commit,
and every completed task lists the JavaScript it added and why.
<!-- method.md §11, "The hook, read from its code" and "The count"; f710fb1d, 2026-09-30T19:30Z, 19:32Z -->

**Evidence it worked.** Weaker than for the other disciplines. In the first month's transcripts the
hook fired 42 times on 31 distinct paths, but they do not show, in a countable form, what the
assistant did after each reminder. Most of the compiler's move to Scheme came before the hook: its
JavaScript fell from 3,055 lines to 1,643 between 22 and 29 September (Table 8). After the hook, the
compiler's JavaScript grew again, to 2,520 lines by 18 October and 3,749 by 8 December, while its
Scheme grew from 4,499 to 8,942 and then 16,851. Each completed task and milestone names the
JavaScript it added and the item of the rule that required it, but nobody has checked those
justifications as a set. <!-- ai_assisted_process.md §5; method.md §11 table; ai_assisted_process.md §5, "The audit", and §9, "Guardrails in the arc" -->

**Cost.** The hook sees only the editing tools, so a file written by a shell command passes unseen. It
misses a definition whose parameters span lines and an edit that replaces one function with another,
and it fired once on a scratch file outside the repository. <!-- method.md §11 -->

## Bake-offs and prototypes, kept or reverted

**The failure.** The founding plan's prior. Its first recommendation was Gambit-JS's model, an
explicit frame stack in a JavaScript array [@thivierge2012efficient]. When I raised debugging in the
page through source maps, the calling convention became the decision on which everything turned, and
a bake-off was added. <!-- method.md §1 -->

**The rule.** Decide between designs by building both and measuring. Two throwaway compilers shared
one front end, deliberately unoptimized, and the comparison checked each program's answer before
timing it: "a fast wrong compiler is not a data point". <!-- method.md §3 -->

**Evidence it worked.** The native-stack convention was faster on calls by up to 3.3 times and
faster overall, 17.5 times over the interpreter against 13.0 times (17.7 and 13.0 as medians of 20
processes, re-measured 2026-11-07), while the debugger would see 13
frames for a 12-deep recursion against 1. Its code was 4.09 times larger. The plan's prior had been
that it would win only if its overhead were under about 2 times, and the finding records that "the
measurement reversed it". <!-- method.md §3: R10-R14 -->
Later prototypes were kept (small exact integers as JavaScript numbers) or closed (the evaluator in
Scheme). <!-- method.md §3 -->

**Cost.** Effort spent on paths not taken, including a whole evaluator.

## Measuring on more than kernels

**The failure.** The first eight microbenchmarks were the assistant's own and were fitted to the
optimizations (Table 5). Later, the canonical benchmark programs, which are kernels, pointed the
tier's policy the wrong way: compiling was most of a short program's run, a cost the canonical runner
could not see because it compiles before starting the clock. One program spent 355 of 380 ms in the
tier's hooks. <!-- method.md §5: R20, R94, task 80 -->

**The rule.** The canonical suite decides whether a code-generation change ships; a second set of
targeted benchmarks times each construct, because one change made `case` dispatch 20 to 30 times
faster compiled and slower interpreted without moving a workload class. Anything about what
compiling costs, or when the tier compiles, is measured also on the repository's own test files,
other people's libraries' test programs and synthetic page programs. Before-and-after comparisons
run from two copies of the repository, never a copy against the repository itself.
<!-- method.md §5 -->

**Evidence it worked.** The policy chosen on the broader sets, under which a library's procedures
wait ten calls before compiling, cut the time spent compiling the canonical programs from 3,859 ms to
about 1,280. Since then the plan requires these sets for every decision about compiling.
<!-- timeline.md, 2026-10-02 -->

**Cost.** The sets are small: 23 corpus programs and three synthetic pages. The optimizer plan's
first phase added five programs in R7RS's newer idioms and two that work mostly through JavaScript
interop, all written for the purpose and reported apart from the canonical classes. The kernels are
still most of the evidence. <!-- method.md §12, item 11; method.md §14.2, P0.2 -->

## A second model as reviewer

**The failure.** Twenty-seven tasks in, I asked for a step back in a separate session, which ran on a
different model. Its verdict was that the design was right and the approach "unusually well run", but
that "Twenty-seven tasks in, every speedup is a benchmark number": the tier had reached no user.
<!-- method.md §8: f72bbe47, 2026-09-26T18:56Z -->

**The rule.** Take a review, then have the main line check it before acting on it. Asked what it
thought, the main session agreed with the three main points, ran probes, and found that the
assessment had understated one problem (a capture it called unreachable failed in the browser's
shipped configuration) and was wrong about another: its design for exception handling would not have
worked for `with-exception-handler`, `raise-continuable`, `guard`'s re-raise and `dynamic-wind`.
<!-- method.md §8: fde7a519, 2026-09-26T21:50Z, 21:52Z -->

**Evidence it worked.** Each reviewer corrected the other. The plan records what was taken and what
was not, and the review's proposed differential fuzzer was built; its first 5,000 programs found the
operand-order bug in Table 5. <!-- method.md §5, §8 -->
The same check was used in December on a different kind of work: when plain JavaScript became
faithful translations of 44 benchmark programs, a second agent read each translation against its
Scheme, and the rules for translating were tightened wherever a translation was cheaper than the
algorithm the Scheme states. <!-- method.md §13, "Plain JavaScript as a yardstick"; CHANGES.md:20400-20450 -->

The pattern came back in December. Before the optimizer plan was committed I gave a draft of it to
Claude Fable 5.2, and the committed plan took from that review the rule that cancelled more of its
work than anything else (Section 6). Both reviews were by
a second Claude model, and both were useful. Neither was right throughout: in December one idea the
review proposed, the same one the plan proposed independently, failed when it was measured.
<!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204; method.md §14.3; R220, R223 -->

**Cost.** One session each time, and the discipline of checking the review rather than adopting it.

## Memory files

**The failure.** Lost provenance, and facts specific to one machine that no repository document
should hold. <!-- ai_assisted_process.md §3 -->

**The rule.** Claude Code's memory directory for the project held 15 files, 1,334 lines at the end
of the first month, and 20 files, 1,443 lines, on 8 December: an index loaded into every session, and
topic files. They hold the assistant's own failures stated plainly ("I broke the rule while it was
already written down"), procedures for this machine (give each browser test run a fresh origin; keep
the laptop awake during long runs), and decisions that stop a question being asked again. The files
added later are procedures of the same kind, such as checking that no other session is benchmarking
before a timing. During the optimizer plan's five days one memory file changed, and what that work
learned went into the repository instead. <!-- ai_assisted_process.md §3, "Memory", and "At 224bf8b the directory holds 20 files, 1,443 lines" -->

**Evidence it worked.** Not measured. The decisions recorded there exist so that a question is not
asked again, and the records do not count how often that worked.

**Cost.** Memory goes stale as documents do. The index's long section on the debugger describes a
branch absent from this one, and the running log's pointer to the founding plan names a file that no
longer exists. <!-- ai_assisted_process.md §3 -->

# An AI-written plan, run as hypotheses

Every ranking of the work until December grew inside the project: from the founding analysis, from
findings, from ceilings, and from assessments I asked for in a session. On 3 December one commit
added a design plan for the optimizer whole, a single file of 431 lines. Its milestones came in
eight phases, each milestone with an estimated gain, an effort size and a gate. It also had a
diagnosis, designs for the larger milestones, a table of classic optimizations to avoid on
JavaScript engines, a playbook of engine quirks drawn from the project's own findings, and eleven
references. Its thesis was that the gaps to Chez on ten named programs, 4 to 37.5 times, "are
structural artifacts of compiling one procedure at a time directly from core AST to JavaScript
without whole-unit simplification, contification, or effect analysis". No finding had measured any
of its estimates.
<!-- method.md §14.1: 19cae2e, 2026-12-03 10:49; 431 lines as first committed (PLAN0); the thesis at PLAN:13;
ai_assisted_process.md §9, "A plan written outside the project's own process". -->

The plan came from outside the project's sessions with the assistant. I had it written in Google's
Antigravity, by Google's Gemini Carbon model, for two reasons: I suspected that Claude Code might be
too conservative, or too limited, in the optimizations it was willing to try, and I wanted to try
Gemini Carbon, which was new. Reading the plan, I was excited: it appeared to find opportunities
for significant optimizations that Claude Opus had not discovered or considered.
<!-- Mark, 2026-12-08 --> Antigravity then made the first fifteen commits of the plan's run: the
plan itself, a commit that added rules for modern, idiomatic Scheme and four SRFIs for them, the
eleven milestones of phases 0 to 2, a commit that wrote up the change log and the other documents
for the commits before it, and a checkpoint that closed phase 2. When my quota on Antigravity ran
out I went back to Claude Code, and the assistant made every commit from phase 3 on.
<!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204. git log 19cae2e^..576f5f8: 19cae2e (the plan), 6c00dcc (rules and SRFIs 2, 26, 133, 241),
230fe51..5313774 (P0.1, P0.2, P1.1-P1.5, P2.1-P2.4), 203f84d (docs catch-up), 576f5f8 (Phase 2
checkpoint); a44cba9 (P3.1) is the first with Co-Authored-By: Claude Opus 5.5. Mark did not name the
model behind the fifteen commits. -->

Before it was committed, the plan was reviewed. In a Claude Code session the evening before, I asked
Claude Fable 5.2 the question I had put to Gemini, whether the full range of Scheme optimization
techniques had been considered, and it gave its own answer. I then gave it Gemini's draft, 517 lines,
and asked what it thought of the reasoning. It called the draft "a good inventory and a poor plan".
It checked about a dozen of the draft's claims about the code, and all but one held: the draft said
that long chains of `delay-force` overflow the stack, and a chain a million long was forced without
trouble. The draft argued that the closed-world optimizations had only been tried one at a time,
and a finding had already measured them together, at 1.31 times. Its gains, such as "8-12x" and
"5-20x", had no experiment behind them. Its design for escaping from `call/cc` broke if the stack
was flushed inside the `try`, and its protocol for checking a milestone measured only after building
it. The review proposed one rule: before any medium or large task, measure an unsound ceiling and
write down the figure that would cancel the task. It expected the rule to cancel "a good share of
Phases 5 and 6".
<!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204: 2026-12-02T21:50Z to 2026-12-03T00:53Z, eighteen hours before 19cae2e; the draft, dated
2026-12-02, is not in the repository; ai_assisted_process.md §9, "The review before the commit"; R153
for the 1.31x -->

The committed plan, 431 lines, differs from the draft where the review pointed. It calls its gains
"engineering hypotheses prior to implementation", has the ceiling rule and a bar for keeping a
change, concedes the combined 1.31 times in its diagnosis, and makes the escape design safe when the
stack is flushed. What follows is therefore a design by one AI, reviewed by a second, built first in
the first one's tool and then by the assistant, and measured. I describe it, and count the beliefs
in it that measurement contradicted, because it is useful to be able to judge how well AI-generated
plans and designs succeed, and this plan, once reviewed, stated its estimates in a form a
measurement could judge.
<!-- PLAN0:33 ("engineering hypotheses prior to implementation"), PLAN0:64 (R153's 1.31x), PLAN0:284 (F2
"Stack-Flush Safe"); notes_for_writing.md, question 12 (answered 2026-12-08): the plan and its outcomes
may be described in a paper, because judging AI-generated plans and designs is useful -->

## Its rules

The plan's first section made its estimates provisional: "Estimated speedups are hypotheses, not
pre-measured ceilings." Before a medium or large milestone was polished it asked for a spike, an
unsound ceiling edited by hand into the generated JavaScript or, for a structural change, a minimal
prototype in Scheme. A milestone was kept only if it was correct everywhere and made a targeted class
5% faster or targeted benchmarks 15% faster, made bundles materially smaller or compiling materially
quicker, or closed a gap in R7RS or the tier, without slowing any class on V8. Otherwise the change
was to be reverted and the negative result recorded. Five gates were run in side-by-side copies of
the tree, A-B-B-A. <!-- method.md §14.1, "Its rules": PLAN:31-45, the quote PLAN:33, the keep bar PLAN:37 -->

These restate the project's own method, ceilings first (Section 5.3) and comparisons between two
copies (Section 5.7), with two additions: the keep bar's numbers, and a prototype as the ceiling for
a structural change. The plan was adopted as a living checklist beside the project's plan, and the
rules file listed it as a living document the same day. Its first phase built measurement before any
optimization: a differential runner over three tiers that hashes each program's generated code and
times only the programs whose code changed, and the seven new programs of Section 5.7. Antigravity
built both.
<!-- method.md §14.1, "How it was adopted" (rules.md:89, added in 6c00dcc, 2026-12-03 11:44); §14.2, P0.1 and P0.2 -->

## How measurement treated it

Read belief by belief, the plan's text holds 28 beliefs that a measurement contradicted, 15 that
held in direction, and 6 that held in part or were not tested. Of the 28, 24 are answered by entries
in the findings log and four by figures recorded only in the plan's checklist.
<!-- method.md §14.4; the list: sources/plan_beliefs.md -->
[TODO: include the belief-by-belief list (../sources/plan_beliefs.md) in the artifact, so that a reader can check the counts.]

The rule of measuring first, the review's rule, decided more milestones than the estimates did and
cancelled more work than anything else. Two milestones, one for contification and one for
tail-filling list builders, registers for the trampoline and lighter closures, were closed at their gates without being built. One design was replaced at its gate: the
planned escape from `call/cc` by a native `throw` ran `fibc` 8 times slower, and the design built
instead, a region the escape returns to, ran it 9.84 times faster built ahead of time. The effect
analysis planned to remove the tests at every call site became one boolean, once a ceiling over 27
programs showed that the cost was the tests themselves: 1.107 times for the unsound ceiling, 1.092
for a prototype, 1.074 as built. The plan had claimed 1.4 to 2.5 times for it, and the review had
said that a sound version would do worse than the 1.31 times measured for all the closed-world
levers together. Summaries of procedures across libraries and the effect bits were closed as well.
Parts of seven other milestones were not built because a measurement said not to. The review's
expectation for phases 5 and 6 was borne out. One idea that both models proposed independently,
building lists by filling their tails, failed twice: its milestone closed at the gate, and a later
version for `map` was measured and not kept. <!-- method.md §14.3, table: P6.1 (R216), P6.3 (R220), P6.2 (R217; fibc 9.84x,
ctak 2.44x), P5.3 (R215). The seven: P3.3, P3.4, P4.2, P4.3, P4.4, P4.5 and P7.2, as listed in
ai_assisted_process.md §9, "What the assistant did with the plan's estimates". The review's predictions,
R214 and R215 for the summaries and effect bits, and the tail-filling idea (the plan's F3, the review's
third item; R220, R223, task 185): notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

The thesis fared as the beliefs did. Whole-unit simplification, contification and effect analysis
were each measured as not the lever, and the gaps that closed were closed by other means: escape
regions, floating-point numbers kept as raw doubles across procedures and loops, library procedures
and a unit's own small procedures written at the call site, and one boolean in place of two tests at
every call. By the ninth stocktake, code built ahead of time took 0.49 to 0.66 of Chez's, Racket's
and Gambit's C time on floats, from 1.10 to 1.49 at the eighth.
<!-- method.md §14.4, the paragraph after the table; results.md §4.1, first bullet -->

Where the plan named a gain and the thing was built, the built gain was smaller. A construct the plan
expected to run about 3 times faster ran 1.29, 1.02 and 0.97 times as fast in three of its targeted
benchmarks. A compounding gain of about 1.75 to 2.0 times on `deriv` was 1.46 times from the milestone
it was estimated for. The float milestone's own hand ceilings of 4.9, 8.7 and 4.3 times were built as
4.43, 5.7 and 3.45. The plan's estimates of the JavaScript each milestone would need were low in
every case but one: a faster interpreter estimated at about 150 lines took 752 added and 52 removed,
and four milestones estimated at none added between 14 and 138 lines.
<!-- method.md §14.4, "The estimates against the measurements": P1.3's "~3x" (PLAN0:367); §2.2's
"~1.75x-2.0x" on deriv, 1.46x from P5.1; P6.4's 4.9x, 8.7x, 4.3x built as 4.43x, 5.7x, 3.45x; P7.2 "~150
lines" +752/-52; P3.4, P5.3, P6.1, P6.4 "0 lines": +92/-6, +74/-27, +14, +138/-4. results.md §3.3 gives
mbrotZ as 5.72x. -->

Table 6 gives six of the contradicted beliefs, with what caught each.

| the plan's belief | what was measured | what caught it |
|---|---|---|
| reading a global that may hold the empty list through a check of its cell costs calls nothing | calls through globals 1.08 to 1.42 times slower, hidden by a recorded baseline that was not the parent commit's | the next stocktake, then a bisection over eleven commits |
| an escape from `call/cc` by `try` and `catch` is "zero frame reification" | a throw cost 840 ns, and 4,280 ns after about 200,000; `fibc` 8 times slower | a ceiling at the gate |
| contifying `parsing`'s 42 state procedures would pay | its 31 lexer states merged by hand into one `switch`: 0.749 s against 0.750 | a hand ceiling at the gate |
| inlining small procedures across libraries is what `modular-adt` needs | its helpers inlined by hand: 1.00 times | a hand ceiling |
| an effect analysis can strip the tests at call sites, shrinking bytecode about 80% | the analysis holds only for procedures that loop to themselves, and the cost was the tests, not their bytecode | a ceiling over 27 programs |
| `match` wants decision trees | the cost was a closure per clause, and a chain of tests without closures was faster | one program's patterns written by hand both ways |

: Table 6. Six of the optimizer plan's beliefs, what was measured, and what caught each.
<!-- method.md §14.4, table: R212, R217, R216, R214, R215, R209; method.md §14.3 and §14.5 for how each
was measured (R212 "bisected over eleven commits"; R209 trees 14.2-15.8 ms, a chain 12.9-15.1) -->

## Errors of its own making

Six things the work made for itself were wrong as well. Three were made on the plan's first day, in
Antigravity's commits, and found later by the assistant:

- a column of heap use, read as allocation, which rose from 1.0 to 10.9 MB while a milestone cut a
  program's allocation, counted from the garbage collector's trace, from 2,382 to 414 MB, and the
  implausible pair was counted another way;
- a new benchmark that raised and caught an unbound-variable error on every iteration, so that its
  checksum was its iteration count and a 4.03 times speedup recorded on it measured error handling,
  until a profile under the tier showed 34% of its time making the error object;
- the baseline in the first row of Table 6.

Three were made in the last two days, and each was found by the next step of the same work within
about a day:

- a hand ceiling of 18 times for `ctak`, which missed that R7RS calls the receiver in tail position,
  so that a site in tail position stays a capture: built, 2.44 times;
- a design in which a caller found its callee's raw-double entry through the global, so that under
  the tier no such call was ever made, invisible in every answer because the failure was only
  slower, and found by a test that counts the calls;
- a projection for `map` that assumed a way of filling a list's tails that no guarantee allowed:
  1.17 times on `deriv` projected, 1.04 built.

Each left a rule of measurement behind: allocation counted from the collector's trace at two sizes,
a change to how globals are read timed against its parent commit, and a projection for a library
procedure measured on that procedure in every configuration.
<!-- method.md §14.5, table: R206, R208, R212 (made on 2026-12-03 in P0.2 and P1.1); R219, R222, R223
(2026-12-06 and 12-07); §14.2, "New rules from the arc's findings"; ai_assisted_process.md §9, "Failure
modes seen in the arc"; results.md §3.3, P1.4 (4.03x voided by R208) -->

## What the assistant did, and what stayed with me

From phase 3 on, in the commits that carry its attribution, the assistant ran the ceilings before
the designs and let them decide, recorded each contradiction as a finding that names the section of
the plan it contradicts, and rewrote the plan as it went. Each checklist row grew into a record of
the outcome, superseded figures were annotated where they stood, a design section was rewritten after
its gate, and a wrong venue in the plan's references was corrected. It also found the three faults
made in Antigravity's commits on the plan's first day, listed above, and a wrong error message
already present at the end of the first fifteen commits (below).
<!-- ai_assisted_process.md §9, "What the assistant did with the plan's estimates": PLAN:372-414; §F2
rewritten after R217; Waddell and Dybvig ICFP corrected to SAS in b476025; task 177, control_tests wrong
at both 576f5f8 and a44cba9 (compiler_plan_completed.md:190) -->

Decisions stayed with me at four points. Given the two tiers' different errors for
`call-with-values` applied to something that is not a procedure, I chose the interpreter's. The note
that closed the tail-filling milestone handed me whether `map` could rest on the weaker guarantee
R7RS gives when `map` is returned to through a continuation, "a decision for the user". It was built
and measured, 1.04 times faster on `deriv` built ahead of time and 1.32 times slower with nothing
compiled, and I kept the existing `map` and its stronger guarantee, so the source is as it was.
After the float milestone the project's plan noted that both steps of the last phase "wait on the
user": I set aside a production bundle without resumable forms and asked for a faster interpreter,
which ran ten programs interpreted 1.41 to 3.08 times faster. After the ninth stocktake no phase of
the plan was open, and what came next was mine to choose.
<!-- method.md §14.6: compiler_plan_completed.md:191 (178), :205 (185), compiler_plan.md:807-808,
:843-844, :858-860, :885-887; results.md §3.3, 185 and P7.2 -->
[TODO: Mark: say why you kept `map` and why you chose the faster interpreter over the production
bundle. The record has the decisions, not the reasons.]

## The commit record

The git record of the plan's run has two parts, one for each agent. All 57 commits from the plan's
own to the last one these notes count, on 8 December, carry me as author. The first fifteen, from
the plan through the checkpoint that closed phase 2 on 4 December, are Antigravity's and carry no
co-author line. The other 42 are the assistant's and carry its. That the fifteen are Antigravity's
is my statement, since `git` shows only that the line is missing. The record also shows that the
change-log entries for the eight commits after the plan's were written later, in one commit of
Antigravity's own, that the project's plan has a dated note for only one of their milestones, and
that the fifteen recorded one finding where the 42 after them recorded 31. Three of the six wrong
instruments and figures above were made in the first fifteen and found in the 42. The two parts
differ in agent, in model and in the phases of the plan they ran, so these differences cannot be put
down to any one of the three.
<!-- method.md §14.7; ai_assisted_process.md §9, "Two kinds of commits": 19cae2e..576f5f8, 15 commits,
2026-12-03 10:49 to 2026-12-04 12:52, no Co-Authored-By trailer; a44cba9..224bf8b, 42, Co-Authored-By:
Claude Opus 5.5. 203f84d backfilled CHANGES.md for 6c00dcc and P0.1-P1.5; compiler_plan.md:704, 171's
note; R192 against R193-R223. Re-checked with git log 19cae2e^..224bf8b on 2026-12-08. Who made the
fifteen: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204. -->

# What went wrong

Table 7 picks seven failure modes from the project's record. Each was caught; the question is by what.

| failure mode | instance | how it was caught | remedy |
|---|---|---|---|
| implemented but not working | four debugger features that looked done; a soundness guard documented and tested but on no path the benchmarks used; breakpoints in compiled code that never fired | reading the code; benchmark answers; a user-level test | tests that pause through the runtime; constraints stated at the top of the roadmap |
| an instrument claiming more than it checked | "982 of 982" counted three failures as passes; "994 of 994" was a rewritten subset; tests "as a page does" that did not load as a page does | writing a test that needed the missing thing | probes in isolated environments; one helper for page-style loading |
| stale browser results | a browser run reported 6,536 passed while running another checkout's cached files | checking that a changed test's new name appeared | a fresh origin for each run; headless browser runs |
| measurement spoiled by the environment | sources edited while a benchmark read them; a run under lid-closed sleep; a copy of the repository running a program a fifth faster | implausible numbers; the power log | two copies side by side; rules in memory and the plan |
| drift after compaction | a change of course on 21 September; questions lost mid-asking | me | the plan, read at every task |
| drift back to JavaScript | about a third of a branch's added JavaScript belonged in Scheme | me, reading commits | the rule in one place, the hook, the count |
| an instrument, baseline or projection of the work's own making | a heap column read as allocation; a benchmark that measured its own error path; a baseline that was not the parent commit's; fast entries that callers never reached under the tier | a figure counted another way; a profile; the next stocktake and a bisection; a test that counts calls | allocation from the collector's trace; comparisons with the parent commit; a counting test |

: Table 7. Seven failure modes. <!-- ai_assisted_process.md §6; R2, R28, R54, R85, R122, R124, R126, R142;
method.md §12; the last row, ai_assisted_process.md §6 ("An instrument of the optimizer arc's own making")
and method.md §14.5: R206, R208, R212, R222 -->

The record supports two statements.

First, whole-program correctness checks found more serious bugs than unit tests. Every canonical
benchmark program checks its own answer, but those 41 checks had been outside the test suite while
three compiler bugs escaped 2,344 unit tests through the gap. The outside assessment put it as "Bugs
are found by benchmark correctness checks, not by tests", and the fuzzer's operand-order bug is the
same pattern again. <!-- method.md §5: R53, R81; ai_assisted_process.md §6 -->
One failure in December was invisible to every answer, because it made programs only slower: the
raw-double entries of the float milestone were never reached under the tier, and only a test that
counts the calls showed it. <!-- method.md §14.5, R222; tests/functional/raw_entry_tests.js -->

Second, several of the assistant's confident statements about its own instruments were the false
beliefs. Each "N of N" count in Table 7 was reported as a pass before it was found to overstate. The
debugging constraint is a related case: for fourteen increments every ranked list measured speed,
and the constraint "moved further from satisfied at each one" until a breakpoint in compiled code
was found to never fire. <!-- method.md §12, item 1: CHANGES.md:5990-6003 -->

The same failure appeared in the literature the project cited. Verifying the bibliography for these
papers found that the attached "(AI assisted)" document was a blog post written with an AI's help
[@marshall2025method], which the project's own notes had called a paper and placed in a sequence of
publications, and that phrases attributed to its author came from the AI-written half. Other entries
had attributions recalled wrongly: a `letrec` macro credited to the person who started the thread
rather than the person who posted it, and a 1993 journal article given as 1992.
<!-- bibliography.md, corrections 1, 4, 5 -->
These were caught by checking each source against the original. The log's 168th entry records five
wrong attributions found this way. <!-- bibliography.md, Corrections -->
The optimizer plan's references had the same kinds of error. Checking them against the papers found
three given a wrong venue or wrong authors, three cited for techniques they do not describe, one
technique credited to the wrong author, and one table row whose origins were loose. One of the wrong
venues had already been corrected while the plan ran, and two of the errors were also in a comment
in the compiler's source.
<!-- bibliography.md, items 14 (first bullet: Waddell and Dybvig 1997 is SAS, corrected 2026-12-06), 15
(Fixing Letrec in HOSC, not JFP), 17 (Tail Modulo Cons: authors and venue), 16, 18, 19 (cited for what
they do not describe), 20 (Cheney on the M.T.A. given to Appel), 21 (0CFA/kCFA origins loose); items 15
and 16 were also at src/compiler/ir.scm:1690, corrected 2026-12-08 -->

# Lessons

These are stated as what this record supports, not as general findings. For each I say whether it
seems specific to working with an AI assistant or true of any long project.

1. **Write beliefs down so that they can be falsified.** The log, kept by the assistant, made its
   errors visible to me and to sessions that did not remember making them. Any long project gains
   from this; with an assistant whose context is compacted, the gain is larger, because otherwise
   the same wrong belief can come back after each compaction.
2. **Keep the ranking in one short file read at every task, and expect it to grow.** It was the
   handoff across sessions and compactions. It grew sixfold in the first month, to 1,130 lines by
   December, and needed a separate file for completed work. Specific in degree: a human team also
   needs one ranked list, but a human does not lose the course at a compaction.
3. **Enforce a rule at the moment of decision.** The Scheme-first rule was broken while written down;
   a reminder at the edit and a count at the end followed. A hook sees only what its matcher sees.
   Specific to assistants in its mechanism, general in its point.
4. **Ask the instrument what it checked.** Many of the assistant's errors were in benchmark runners,
   audits and counts, and were found when a number was checked for plausibility or a test needed
   something an audit said was present. General, but an assistant reports a passing count with the
   same confidence whatever the count covered.
5. **Use a second model as reviewer, and verify the review.** The review caught an ordering problem
   the main line had missed, and the main line caught a design error in the review. Specific to
   assistants as practised here.
6. **Short human questions were among the most productive inputs.** Several reorders and findings
   began with me asking why, or how we knew. General.
7. **Parallel sessions need conventions.** Worktrees started from the wrong base, concurrent
   benchmarks disturbed each other, and a stale report about another checkout led to lost files.
   Specific to running several assistant sessions on one machine.
8. **Treat a plan from outside as hypotheses, and say so in the plan.** The optimizer plan was
   written by another AI model and took this rule from a review by a third. Its rule that its
   estimates were hypotheses, with a ceiling or prototype before each large milestone, is what let its contradicted beliefs end as findings, and
   two of its milestones end closed at their gates, rather than as code. Eighteen of the 32 entries written while it ran name a belief of the plan's text.
   General: it holds for any plan handed to a team. With an assistant it matters more, because the
   assistant will otherwise carry out a confident estimate as readily as a measured one.
   <!-- ai_assisted_process.md §7, item 8; method.md §14.5 --> [TODO: Mark: the last sentence is a
   judgement the record does not test; keep it only if it matches your experience.]
9. **Keep raw data from the start, and keep keeping it.** The append-only history of results set up
   on the first day stopped after two snapshots; run records were kept again only from the first
   stocktake, three and a half weeks in, after I asked for them. General.
   <!-- method.md §5, §12 item 10 -->

<!-- Lessons 1-9: ai_assisted_process.md §7, in its order. The specific-or-general judgements are drafted and need Mark's view. -->

# What it says about Scheme

**A self-hosted compiler as its own benchmark.** I wanted the compiler in Scheme for dogfooding: so
that the compiler would be its own benchmark, and so that the slow parts of its Scheme would say what
to optimize next. <!-- CLAUDE.md, Scheme first; method.md §11 -->
The compiler joined the benchmark suite as a 52nd program on 14 October. Compiled up front it took
4.94 times Chez's time an iteration, 3.1 times past the first iteration, and compiling was worth 35
times on the compiler itself. <!-- timeline.md, 2026-10-14; R155 -->
<!-- The outline's 2.7 to 3.1 times Chez is R155's: up front 3.1 and built ahead of time 2.7, per
iteration past the first (notes_for_writing.md, "The ten numbers", item 7). The stocktake of 2026-11-07
times sjscompiler at 54.38 ms up front and 58.56 built ahead of time against Chez's 13.82
(stock-2026-11-07.md:214), 3.9 and 4.2 times, the first iteration included at each column's calibrated
count; quote R155's figures for the per-iteration claim, not these. The ninth stocktake (2026-12-07)
times it at 40.12 ms up front and 48.82 built ahead against Chez's 20.39 (results.md §4.6), its compiler
being the compiler of that date, and up front and ahead still at unequal calibrated counts (R166,
results.md §4.6). These are not per-iteration figures either. -->
[TODO: Mark: decide whether to quote only R155's figures of 14 October, dated, or to add the ninth
stocktake's milliseconds with their conditions.]

**The move from JavaScript to Scheme mid-project.** On the second day I raised whether the compiler
should be written in Scheme and said I was "willing to pay the cost" of a rewrite; two days later I
favoured doing it "sooner rather than later". The assistant recommended keeping code generation in
JavaScript for fast iteration and porting later. Over the next three increments about 900 lines of
JavaScript went into the compiler, each justified as not porting a moving target. The finding that
closed this records that "The argument was sound every time it was made and the port receded every
time". <!-- method.md §11; considered_and_rejected.md §5.1; R56 -->
The rule that followed was widened to the whole system on 29 September. The counts over the month,
and on 8 December, were these:

| date | compiler JS | compiler Scheme | all of `src/` JS | all of `src/` Scheme |
|---|---|---|---|---|
| 2026-09-18 | | | 19,434 | 2,384 |
| 2026-09-22 | 3,055 | 753 | 23,050 | 3,127 |
| 2026-09-29 | 1,643 | 4,499 | 24,340 | 10,133 |
| 2026-10-05 | 1,789 | 6,045 | 22,580 | 18,236 |
| 2026-10-18 | 2,520 | 8,942 | 25,052 | 22,386 |
| 2026-12-08 | 3,749 | 16,851 | 29,796 | 33,138 |

: Table 8. Lines of each language under `src/`, generated files excluded. <!-- method.md §11, the table; the last row at 224bf8b -->

The optimizer plan's five days added 9,839 lines of Scheme and 3,857 of JavaScript under `src/`, with
1,347 and 419 removed. Each milestone's outcome names the JavaScript it added and the item of the rule
that required it. The largest additions were to the compiled code's runtime, its saved frames,
rational arithmetic and unwinding.
<!-- method.md §11: 19cae2e..224bf8b, Scheme +9,839/-1,347, JavaScript +3,857/-419 (npm run audit:languages
-- 19cae2e); largest JavaScript additions runtime.js +1,083/-38, frames.js +358/-18, rational.js +347/-53,
unwind.js +309/-29; ai_assisted_process.md §9, "Guardrails in the arc" -->
On the plan's first day Antigravity added a section to the rules file requiring modern, idiomatic
R7RS for new code (libraries, records, pattern matching with `match`, `case-lambda`, multiple values
and the shipped SRFIs), and shipped four SRFIs in the same commit so that the code could use them.
<!-- ai_assisted_process.md §5, "Changes after 4f6d37d": 6c00dcc, SRFIs 2, 26, 133 and 241; 6c00dcc is one of
Antigravity's fifteen commits: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

The lowering pass, the emitter and the passes beside it, the compiler's driver and the tier's
policies, the macro expander, the reader, the library system and the debugger's logic are now Scheme. <!-- timeline.md, 2026-09-21 to 2026-10-05 -->
The emitter rewritten in Scheme was checked byte for byte against the JavaScript it replaced on more
than 10,000 procedures, and the expander in Scheme against the deleted JavaScript analyzer on
2,021,312 forms. <!-- timeline.md, 2026-09-24 and 2026-10-05 -->

**Where Scheme lost.** Porting further was decided on measurement, and twice the answer was no.
String procedures written in compiled Scheme over four primitive operations made `string-append` 66
times slower and `substring` 22 times. A string keeps its JavaScript text until it is changed, and a
character loop gives that up. The rule became "the primitives stay JavaScript; what is above them is
Scheme". <!-- considered_and_rejected.md §5.2: R113 -->
The evaluator in Scheme ran every suite as the default interpreter but took 1.23 times the
JavaScript evaluator's time on the canonical suite interpreted, cost about 860 KB of generated code
against 130 KB of JavaScript source, and needed a bootstrap of its own. I stopped it. In December I
asked instead for the JavaScript evaluator to be made faster, and it now runs ten programs
interpreted 1.41 to 3.08 times faster than before.
<!-- method.md §10; considered_and_rejected.md §5.3; task 68; results.md §3.3, P7.2 (d2f8d86) -->

Self-hosting had a direct cost as well: the emitter in Scheme generated code 7.5 times more slowly
than the JavaScript version, about 1.2 ms a procedure, and the browser bundle grew from 1.81 to 2.97
MB. <!-- method.md §11, "What the rule cost": task 20 -->

**Tree manipulation is Scheme's home ground.** Once the emitter was Scheme it built its output as
data rather than strings, and a capability the plan had listed, regular expressions for scanning the
compiler's own output, was no longer needed. <!-- considered_and_rejected.md §5.6 -->
[TODO: add the liveness example from design.md §20 (liveness reads the emitted statements off
directly), which was not among the files this draft was written from.]

Self-hosting also exposed a measurement error that had steered the design. Arguments against
self-hosting had cited the tier's weakness on symbolic code. When the lowering pass was ported to
Scheme as an experiment, compiling the standard library under it gave 10.8 times, and the weakness
turned out to be an interpreted standard library. Every figure argued against self-hosting had been
measuring that. <!-- timeline.md, 2026-09-20: R45 -->

# Threats and limits

**One developer.** The ICFP call says evidence from groups weighs more than one person's. This is one
developer, and he is the author. Two things limit the damage. The counts here come from records
(transcripts, commits, the logs), not from recollection, and the transcripts are kept. And the claims
are scoped to what one disciplined pair produced. I do not claim that AI-assisted development in
general works this way, or that another developer with the same tools would get the same result.
[TODO: decide whether to publish transcripts or excerpts as an artifact; they contain my messages.
The decision changes how far a reader can check the counts.]

**No baseline.** Paraskevopoulou's report on proofs for a verified compiler could compare the model's
proofs with human-written ones [@paraskevopoulou2026proofs]. There is no "same compiler without the
assistant". The nearest comparisons are
published accounts of comparable systems' construction, such as Gambit's JavaScript back end
[@thivierge2012efficient] and Racket on Chez [@flatt2019rebuilding], which differ in scope and era,
and this project's own interpreter period, which used other tools on a different task. So this report
gives no productivity multiplier and makes no claim about how long the work would have taken without
the assistant.

**The tools change.** The models were Claude Opus 5 and 5.5, with Fable 5.1 for one assessment, in
Claude Code in September and October 2026, and Claude Opus 5.5 by the commits' attribution in
November and December. The optimizer plan was written by Google's Gemini Carbon model in Google's
Antigravity and reviewed by Claude Fable 5.2 in Claude Code, and Antigravity made the first fifteen
commits of its run. Models and tools change monthly. [TODO: Claude Code version numbers for the period.]

**The transcripts' limits.** Only 26% of reasoning blocks were stored with their text (7,659 of
29,154), and the classification of my messages is approximate. The transcript statistics stop at 19
October. The later weeks are counted from `git` and the documents, so what this report says of them
rests on the commits, the logs and the plans, not on what was said in the sessions.
<!-- sources/transcript_harvest.md, "Limits"; ai_assisted_process.md, "Sources and conventions" and §1 -->

**Two agents, and an origin partly stated rather than recorded.** The review of the optimizer plan
is in the record: a Claude Code session holds the draft it was given and Claude Fable 5.2's answer.
The plan's writing and the first fifteen commits of its run are not. No Claude Code session on my
machine has a record from the hours in which those commits were made, and that Gemini Carbon wrote
the plan and Antigravity made the commits is my account. This changes the claims in two ways. The
counts of the plan's beliefs judge a plan written by one model and changed where another's review
pointed, not either model alone. And Section 6's comparisons between the first fifteen commits and
the 42 after them compare two agents, two models and different phases of the plan at once, so they
say nothing about which of these mattered.
<!-- notes_for_writing.md, question 10 ("no session file on this machine has a record from 2026-12-03T00:53Z
to 2026-12-05T00:22Z"); notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

**What "built" means.** The compiler passes its suites and runs the canonical benchmarks, but it has
no outside users. The broader benchmark sets are small, the seven programs added in December were
written for the purpose, and all figures come from one laptop.
<!-- method.md §12, items 9 and 11 -->

**The findings are not yet classified.** Section 4's patterns are illustrated, not counted, except
for the 32 entries of Section 6's five days.

# Related work

Experience reports of building large software with AI assistants are recent. Carlini describes a C
compiler built by parallel Claude instances, with verification as the organizing lesson
[@carlini2026ccompiler]. Paraskevopoulou reports Claude Code writing machine-checked proofs for a
verified compiler, with its transcripts kept [@paraskevopoulou2026proofs]. Nikolov and colleagues
report AI-assisted code migrations at Google as case studies [@nikolov2025migrations]. None of the
accounts I read keeps an append-only record of falsified beliefs or a plan ranked by cited evidence,
or runs a plan's estimates as hypotheses with a ceiling before each large step.
<!-- outlines/README.md, Model papers and posts; drafts/README.md, "Citations": the keys are in references.bib -->

Among compiler experience reports, Flatt and colleagues' account of rebuilding Racket on Chez Scheme
[@flatt2019rebuilding] is the model for this report's shape: one classifying table as the spine, and
candour backed by counts. Thivierge and Feeley's comparison of approaches to compiling Scheme to
JavaScript [@thivierge2012efficient] is the closest prior work on the system itself.

[TODO: if the report goes to an SE venue, add the literature on engineering logs and architecture
decision records.]

# Conclusion

One developer and an AI assistant built a self-hosted Scheme compiler in a month and extended it in
two later weeks, and the record of how is complete enough to count. The assistant wrote the code and
ran the measurements, and it was wrong often, and often about its own instruments. What made the
result trustworthy was writing each wrong belief down with the measurement that disproved it,
keeping one ranked plan that every task read, measuring the best case before building, and enforcing
rules at the moment of the edit. My short questions caught much of the rest. The same disciplines
held when a plan written by another AI model, and reviewed by a third, arrived from outside them: run as hypotheses, 28 of its
beliefs were contradicted at a gate or by a finding, and they ended as findings and closed gates
rather than as code. This report cannot say how much of that depends on the developer. A second
project with the same disciplines, run by someone else, is the evidence that would answer it.

# Artifact and data availability

[TODO: list what is released: the repository at a tagged commit, the findings log, the plan and its
completed file, the benchmark records, and the transcript statistics script (now in a scratch
directory; move it into the repository if the paper relies on it).]

The optimizer plan is part of the repository, as first committed and as it stands, and may be
described and judged (Section 6). [TODO: release the belief-by-belief list behind Section 6's counts
with it (../sources/plan_beliefs.md).]
<!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

[TODO: the decision on publishing transcripts or excerpts.]

# Cost

[TODO: the cost of the build in dollars (subscription or API charges for the month), if known.
Readers will ask.]

# Disclosure of AI use

[TODO: an AI-disclosure statement as the venue requires. It should cover the use of Claude Code to
build the system, of Google's Gemini Carbon model in Antigravity to write the optimizer plan and of
Antigravity to make the first fifteen commits of its run, and of Claude Fable 5.2 to review the plan,
and also that this report's first draft, and the research notes it was written
from, were prepared with an AI assistant (Claude) and then rewritten by me. Decide how to word that.]
