---
title: "Writing Down What Turned Out False: A Self-Hosted Scheme Compiler Built with an AI Coding Assistant (Experience Report)"
author: Mark Friedman
affiliation: "[TODO]"
abstract: |
  One developer and an AI coding assistant built a self-hosted compiler from R7RS Scheme to
  JavaScript in 31 days, and what made the result dependable was a set of written disciplines more
  than the model's competence. The compiler is written in Scheme and compiles itself. It has an
  interpreter tier, ahead-of-time builds and support for the browser's debugger, and built ahead of
  time it runs between 2.05 and 6.04 times Chez Scheme's time on six of eight workload classes. The
  record of the work is complete enough to count from: 28 sessions with 18,482 tool calls, 271
  commits, 124 completed planned tasks, and an append-only log of 168 beliefs that measurement
  showed to be false. I report how the work was divided between me and the assistant, the
  disciplines that carried context across 30 context compactions and kept the measurements honest,
  the failure modes and how each was caught, and what the project says about Scheme as a language for
  writing its own compiler. The evidence is one developer's, and the claims are scoped to it.
bibliography: ../references.bib
---

<!-- Numbers in the abstract: 31 days, 28 sessions, 18,482 tool calls, 271 commits, 30 compactions,
124 tasks: ai_assisted_process.md §1. 2.05-6.04x Chez on call, fixnum, flonum, list, vector, string,
built ahead of time: results.md §4.1, the stocktake of 2026-11-07. 168 entries: R1-R167 at commit 4f6d37d (method.md §6) plus
R168, added 2026-11-06 (bibliography.md, "Corrections"). -->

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

The assistant was wrong often. Most of what follows is about how that was caught. Early in the
first day I asked for a document that would record where measurements changed the plan, and it
became an append-only log of beliefs that turned out to be false, each with the measurement that
showed it. By the end it held 167 entries, and a 168th was added while this report was being
prepared. <!-- method.md §6; bibliography.md, Corrections: "The findings log gained R168" -->
That log, a ranked plan read at the start of every task, a habit of measuring the best case before
designing anything, and a few rules enforced at the moment of the edit carried the work across 30
context compactions and caught most of the errors that mattered. The rest were caught by short
questions of mine.

The report offers:

- the scale of the build, counted from session transcripts and the repository;
- the division of labour, as the records show it;
- the falsified beliefs, classified by kind and by how each was found;
- the disciplines, each with the failure that prompted it, the evidence it worked, and its cost;
- the failure modes, and how each was caught;
- eight lessons, stated as what this record supports rather than as general findings;
- what the project says about Scheme as the language of its own compiler.

The evidence is one project, one developer and one family of models over one month, and I am both
the developer and the author. Section 9 takes up what that means for the claims.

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
which the project's own documents had cited as a paper. Section 6 returns to it.
<!-- bibliography.md, correction 1 -->

**What exists now.** The compiler is a Scheme library of 8,942 lines of Scheme and 2,520 of
JavaScript at the last commit. The project's rules allow JavaScript there only for the runtime, code
generation through `new Function`, and the protocol that saves and resumes compiled frames.
<!-- method.md §11, the table: src/compiler at 4f6d37d. The JavaScript items are the carve-outs listed in method.md §11, "The rule". -->
It compiles each procedure to a JavaScript function on the native stack, with a resumable twin used
when a continuation is captured, so the browser's debugger shows Scheme frames. A tier compiles
procedures as a program runs; whole programs can also be built ahead of time into a single ES module
that runs with no interpreter. The design is the subject of a companion paper.
[TODO: cite paper 1 once it has a title.] Table 1 places the ahead-of-time build against native
compilers and Gambit's JavaScript back end.

| class | Chez | Racket CS | Gambit to C | Gambit to JS | plain JS |
|---|---|---|---|---|---|
| call | 5.26x (8) | 4.25x (8) | 4.37x (8) | 0.61x (8) | 1.15x (3) |
| fixnum | 2.62x (4) | 2.32x (4) | 2.08x (4) | 0.26x (4) | 1.90x (2) |
| bignum | 0.90x (2) | 0.76x (2) | 0.56x (2) | 0.015x (2) | |
| flonum | 2.05x (9) | 1.72x (9) | 2.18x (9) | 0.21x (9) | 1.62x (2) |
| list | 6.04x (18) | 3.69x (18) | 4.30x (18) | 0.30x (15) | |
| vector | 3.61x (4) | 2.18x (4) | 1.48x (4) | 0.25x (3) | |
| string | 3.38x (4) | 1.31x (4) | 3.42x (4) | 0.15x (4) | |
| continuation | 31.7x (3) | 7.40x (3) | 8.98x (3) | 0.78x (3) | |

: Table 1. The compiler's output built ahead of time, by workload class of the R7RS benchmark suite
[@ecraven-r7rs-benchmarks]: its time over each other system's, with the number of programs in
parentheses. Below 1 is faster than the other system. Apple M1 Pro, Node v24.11.1, 7 November 2026.
Each figure's 95% interval, from the noise between runs, lies within 5% of it in the native columns
and plain JavaScript's, and within 8% against Gambit's JavaScript but for bignums (0.012 to 0.017).
<!-- results.md §4.1; stock-2026-11-07.md:112-123, 142-153 (intervals there) -->

Continuations are the outlier, as the calling-convention bake-off predicted (Section 5.6): capture on
a native stack is paid for by unwinding and rebuilding frames. Against Gambit's JavaScript back end, which keeps its own frame
stack, the build is faster in every class.

# How the work was done

## Scale and rhythm

Table 2 gives the scale. The figures come from streaming every session transcript under the
project's Claude Code directories, de-duplicated by record identifier, and from `git`.
<!-- ai_assisted_process.md, "Sources and conventions" -->

| measure | count |
|---|---|
| span | 31 days, 18 September to 18 October 2026 |
| top-level sessions | 28 (9 in the repository root, 19 in worktrees) |
| subagent runs | 19 |
| tool calls | 18,482 in top-level sessions (87.5% shell commands), 1,289 in subagents |
| my messages at a turn boundary | 321, plus 9 interruptions and about 40 sent while the assistant worked |
| structured questions to me | 87, in 64 calls |
| context compactions | 30 (14 requested, 16 automatic) |
| commits | 271 (244 attributed as co-authored by the assistant) |
| tests | 2,021 at the start; 10,004 in Node and 9,598 in the browser at the end |
| change log | 4,069 lines before, 16,598 after |
| findings log entries | 167 at the end of the build, 168 now |
| planned tasks completed | 124 |

: Table 2. The record of the build. <!-- ai_assisted_process.md §1; R168 from bibliography.md -->

Of the 18,482 top-level tool calls, 16,173 were shell commands: tests, benchmarks, `git`, and much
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
<!-- ai_assisted_process.md §1, "Who committed": fde7a519, 2026-09-27T04:53Z -->

Three long sessions carried the plan: one of 12 active days from the founding question, a one-day
session that reordered the plan, and one of 20 active days that ran to the end, with 10,411 tool
calls and 20 compactions. The model was Claude Opus 5 until 23 September and Claude Opus 5.5 from
then on. A different model, Claude Fable 5.1, wrote the first outside assessment (Section 5.8), and
Claude Sonnet 5 answered part of one side session. <!-- ai_assisted_process.md §1, "Three long sessions" and "Models" -->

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

I chose among the options the assistant set out. It asked 87 structured questions in 64 calls; 60 of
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
At the last commit of the build it was 4,288 lines long. Every entry from about the two-thirds point
on states the belief first ("Believed since ...") and then what showed it false.
<!-- method.md §6, "Size and shape at HEAD": since R109 -->

I asked for it on the first day, as a document that would "record the places where you've adjusted
the plan based on measurements", "a living doc that records new data and new decisions", keeping the
old data beside the new. <!-- method.md §6: fde7a519, 2026-09-18T20:57Z -->

Following the experience report on rebuilding Racket on Chez Scheme [@flatt2019rebuilding], which
is organized around one table classifying every mismatch it met, this section is meant to be built
around one classification of the log. Table 4 is that classification's skeleton. Its rows are kinds
of belief. Its columns are how each was found, and who held it.

[TODO: tag the 168 findings. Fill Table 4 with counts; then rewrite this section's prose around the
distribution. Until then the table shows only its intended rows and columns.]

| kind of belief | measurement | my question | whole-program correctness check | unit test | outside review | reading code | held by the assistant | held by me | total |
|---|---|---|---|---|---|---|---|---|---|
| an estimate from appearances | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| an instrument claiming more than it checked | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| the environment (machine, copy, load) | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| a design assumption | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| engine behaviour | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| semantics or correctness | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| a document or process | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] |
| total | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | [TODO] | 168 |

: Table 4. The 168 entries of the findings log, by kind of belief and by how each was found.
[TODO: counts.]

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

: Table 5. Example entries for each row of Table 4. Examples only.
<!-- method.md §6, "Representative entries": R4, R148, R20, R28, R85, R142, R61, R45, R111, R162, R81
(method.md §5), R56, R168 (bibliography.md). "How it was found" for R4, R20, R28, R85, R142, R61, R45,
R111, R81: method.md §4, §5, §6 and ai_assisted_process.md §6. R162's, R148's and R56's columns
need checking against the log when tagging. -->

Two patterns are visible in the examples and in the project's notes, and the tagging should turn them
into counts. First, the most serious bugs were found by checks over whole programs (the benchmark
programs' own answers, a differential fuzzer) and not by unit tests. Second, many of the false
beliefs were the assistant's statements about its own instruments. The method notes already list at
least two dozen entries in which a benchmark runner, audit or test said more than it checked.
<!-- method.md §5, last paragraph: "At least two dozen of the 167 findings" -->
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

**Cost.** 4,288 lines by the end. Line-number citations inside an append-only file cannot be kept
true, and one early entry's citation already no longer resolves. <!-- method.md §6; method.md §1: compiler_findings.md:89-92 -->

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

**Evidence it worked.** It changed in 207 of the 271 commits. After a later compaction I asked why
debugging had become the top priority, since "It didn't seem to be before the compaction", and the
answer was in the plan: a finding the day before had put it first.
<!-- ai_assisted_process.md §3: fde7a519, 2026-09-23T17:32Z; R54 -->
It has 77 dated notes saying what moved and why, and 23 decisions listed so that they are not
reopened, 17 of which mention me. <!-- method.md §7, §9 -->

**Cost.** It grew from 82 lines to 504. Asked whether its size had become a problem, the assistant
answered that it read the file in full without difficulty, but that the dated notes "grow without
limit" and are "the pattern that once buried the plan's next step".
<!-- method.md §7, "What the rules cost": b7ef4476, 2026-10-14T23:50Z -->
Other losses continued: twice I had to tell a session that it had been in the middle of asking me
questions when a compaction happened. <!-- ai_assisted_process.md §3 -->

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

**Evidence it worked.** Weaker than for the other disciplines. The hook fired 42 times on 31 distinct
paths, but the transcripts do not show, in a countable form, what the assistant did after each
reminder. Most of the compiler's move to Scheme came before the hook: its JavaScript fell from 3,055
lines to 1,643 between 22 and 29 September (Table 7). After the hook, the compiler's JavaScript grew
again, to 2,520 lines, while its Scheme grew from 4,499 to 8,942. Each completed task names the
JavaScript it added and the item of the rule that required it, but nobody has checked those
justifications as a set. <!-- ai_assisted_process.md §5; method.md §11 table; ai_assisted_process.md §5, "The audit" -->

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

**Cost.** The sets are small: 23 corpus programs and three synthetic pages. The kernels are still
most of the evidence. <!-- method.md §12, item 11 -->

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

**Cost.** One session, and the discipline of checking the review rather than adopting it.

## Memory files

**The failure.** Lost provenance, and facts specific to one machine that no repository document
should hold. <!-- ai_assisted_process.md §3 -->

**The rule.** Claude Code's memory directory for the project holds 15 files, 1,334 lines: an index
loaded into every session, and topic files. They hold the assistant's own failures stated plainly
("I broke the rule while it was already written down"), procedures for this machine (give each
browser test run a fresh origin; keep the laptop awake during long runs), and decisions that stop a
question being asked again. <!-- ai_assisted_process.md §3, "Memory" -->

**Evidence it worked.** Not measured. The decisions recorded there exist so that a question is not
asked again, and the records do not count how often that worked.

**Cost.** Memory goes stale as documents do. The index's long section on the debugger describes a
branch absent from this one, and the running log's pointer to the founding plan names a file that no
longer exists. <!-- ai_assisted_process.md §3 -->

# What went wrong

Table 6 picks six failure modes from the project's record. Each was caught; the question is by what.

| failure mode | instance | how it was caught | remedy |
|---|---|---|---|
| implemented but not working | four debugger features that looked done; a soundness guard documented and tested but on no path the benchmarks used; breakpoints in compiled code that never fired | reading the code; benchmark answers; a user-level test | tests that pause through the runtime; constraints stated at the top of the roadmap |
| an instrument claiming more than it checked | "982 of 982" counted three failures as passes; "994 of 994" was a rewritten subset; tests "as a page does" that did not load as a page does | writing a test that needed the missing thing | probes in isolated environments; one helper for page-style loading |
| stale browser results | a browser run reported 6,536 passed while running another checkout's cached files | checking that a changed test's new name appeared | a fresh origin for each run; headless browser runs |
| measurement spoiled by the environment | sources edited while a benchmark read them; a run under lid-closed sleep; a copy of the repository running a program a fifth faster | implausible numbers; the power log | two copies side by side; rules in memory and the plan |
| drift after compaction | a change of course on 21 September; questions lost mid-asking | me | the plan, read at every task |
| drift back to JavaScript | about a third of a branch's added JavaScript belonged in Scheme | me, reading commits | the rule in one place, the hook, the count |

: Table 6. Six failure modes. <!-- ai_assisted_process.md §6; R2, R28, R54, R85, R122, R124, R126, R142; method.md §12 -->

The record supports two statements.

First, whole-program correctness checks found more serious bugs than unit tests. Every canonical
benchmark program checks its own answer, but those 41 checks had been outside the test suite while
three compiler bugs escaped 2,344 unit tests through the gap. The outside assessment put it as "Bugs
are found by benchmark correctness checks, not by tests", and the fuzzer's operand-order bug is the
same pattern again. <!-- method.md §5: R53, R81; ai_assisted_process.md §6 -->

Second, several of the assistant's confident statements about its own instruments were the false
beliefs. Each "N of N" count in Table 6 was reported as a pass before it was found to overstate. The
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

# Lessons

These are stated as what this record supports, not as general findings. For each I say whether it
seems specific to working with an AI assistant or true of any long project.

1. **Write beliefs down so that they can be falsified.** The log, kept by the assistant, made its
   errors visible to me and to sessions that did not remember making them. Any long project gains
   from this; with an assistant whose context is compacted, the gain is larger, because otherwise
   the same wrong belief can come back after each compaction.
2. **Keep the ranking in one short file read at every task, and expect it to grow.** It was the
   handoff across sessions and compactions. It grew sixfold and needed a separate file for completed
   work. Specific in degree: a human team also needs one ranked list, but a human does not lose the
   course at a compaction.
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
8. **Keep raw data from the start, and keep keeping it.** The append-only history of results set up
   on the first day stopped after two snapshots; run records were kept again only from the first
   stocktake, three and a half weeks in, after I asked for them. General.
   <!-- method.md §5, §12 item 10 -->

<!-- Lessons 1-8: ai_assisted_process.md §7. The specific-or-general judgements are drafted and need Mark's view. -->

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
count; quote R155's figures for the per-iteration claim, not these. -->

**The move from JavaScript to Scheme mid-project.** On the second day I raised whether the compiler
should be written in Scheme and said I was "willing to pay the cost" of a rewrite; two days later I
favoured doing it "sooner rather than later". The assistant recommended keeping code generation in
JavaScript for fast iteration and porting later. Over the next three increments about 900 lines of
JavaScript went into the compiler, each justified as not porting a moving target. The finding that
closed this records that "The argument was sound every time it was made and the port receded every
time". <!-- method.md §11; considered_and_rejected.md §5.1; R56 -->
The rule that followed was widened to the whole system on 29 September. The counts over the month
were these:

| date | compiler JS | compiler Scheme | all of `src/` JS | all of `src/` Scheme |
|---|---|---|---|---|
| 2026-09-18 | | | 19,434 | 2,384 |
| 2026-09-22 | 3,055 | 753 | 23,050 | 3,127 |
| 2026-09-29 | 1,643 | 4,499 | 24,340 | 10,133 |
| 2026-10-05 | 1,789 | 6,045 | 22,580 | 18,236 |
| 2026-10-18 | 2,520 | 8,942 | 25,052 | 22,386 |

: Table 7. Lines of each language under `src/`, generated files excluded. <!-- method.md §11 -->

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
against 130 KB of JavaScript source, and needed a bootstrap of its own. I stopped it.
<!-- method.md §10; considered_and_rejected.md §5.3; task 68 -->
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
proofs with human-written ones. [TODO: add Paraskevopoulou 2026 to bibliography.md and
references.bib.] There is no "same compiler without the assistant". The nearest comparisons are
published accounts of comparable systems' construction, such as Gambit's JavaScript back end
[@thivierge2012efficient] and Racket on Chez [@flatt2019rebuilding], which differ in scope and era,
and this project's own interpreter period, which used other tools on a different task. So this report
gives no productivity multiplier and makes no claim about how long the work would have taken without
the assistant.

**The tools change.** The models were Claude Opus 5 and 5.5, with Fable 5.1 for one assessment, in
Claude Code in September and October 2026. Models and tools change monthly. [TODO: Claude Code
version numbers for the period.]

**The transcripts' limits.** Only 26% of reasoning blocks were stored with their text (7,659 of
29,154), and the classification of my messages is approximate.
<!-- sources/transcript_harvest.md, "Limits"; ai_assisted_process.md, "Sources and conventions" -->

**What "built" means.** The compiler passes its suites and runs the canonical benchmarks, but it has
no outside users. The broader benchmark sets are small, and all figures come from one laptop.
<!-- method.md §12, items 9 and 11 -->

**The findings are not yet classified.** Section 4's patterns are illustrated, not counted.

# Related work

Experience reports of building large software with AI assistants are recent. Carlini describes a C
compiler built by parallel Claude instances, with verification as the organizing lesson [TODO: add
to bibliography.md]. Paraskevopoulou reports Claude Code writing machine-checked proofs for a verified
compiler, with its transcripts kept. Nikolov and colleagues report AI-assisted code migrations at
Google as case studies [TODO: add to bibliography.md]. None of the accounts I read keeps an
append-only record of falsified beliefs or a plan ranked by cited evidence.
<!-- outlines/README.md, Model papers and posts -->

Among compiler experience reports, Flatt and colleagues' account of rebuilding Racket on Chez Scheme
[@flatt2019rebuilding] is the model for this report's shape: one classifying table as the spine, and
candour backed by counts. Thivierge and Feeley's comparison of approaches to compiling Scheme to
JavaScript [@thivierge2012efficient] is the closest prior work on the system itself.

[TODO: if the report goes to an SE venue, add the literature on engineering logs and architecture
decision records.]

# Conclusion

One developer and an AI assistant built a self-hosted Scheme compiler in a month, and the record of
how is complete enough to count. The assistant wrote the code and ran the measurements, and it was
wrong often, and often about its own instruments. What made the result trustworthy was writing each
wrong belief down with the measurement that disproved it, keeping one ranked plan that every task
read, measuring the best case before building, and enforcing rules at the moment of the edit. My
short questions caught much of the rest. This report cannot say how much of that depends on the
developer. A second project with the same disciplines, run by someone else, is the evidence that
would answer it.

# Artifact and data availability

[TODO: list what is released: the repository at a tagged commit, the findings log, the plan and its
completed file, the benchmark records, and the transcript statistics script (now in a scratch
directory; move it into the repository if the paper relies on it).]

[TODO: the decision on publishing transcripts or excerpts.]

# Cost

[TODO: the cost of the build in dollars (subscription or API charges for the month), if known.
Readers will ask.]

# Disclosure of AI use

[TODO: an AI-disclosure statement as the venue requires. It should cover the use of Claude Code to
build the system, and also that this report's first draft, and the research notes it was written
from, were prepared with an AI assistant (Claude) and then rewritten by me. Decide how to word that.]
