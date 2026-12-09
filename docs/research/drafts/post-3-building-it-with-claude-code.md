# The most useful document was the list of what turned out false

*Building a self-hosted Scheme compiler with Claude Code*

Between 18 September and 18 October 2026 I added a compiler to Scheme-JS, my Scheme interpreter in
JavaScript, working with Claude Code. In those 31 days the project took 271 commits, and the test
count went from 2,021 to 10,004. I came back to it from 24 November to 8 December, to measure it on
other engines and in the browsers and then to run an optimizer plan, and by the end there were 433
commits and 12,779 tests. The compiler is written in Scheme (16,851 lines of it, and 3,749 lines of
JavaScript) and compiles itself. Built ahead of time, the compiled programs run between 1.53 and 3.59
times Chez Scheme's time on five of the eight workload classes of the standard R7RS benchmarks,
faster than Chez on floating point and bignums, and 7.32 times its time on continuations. They are
faster than Gambit's JavaScript back end on all eight.
<!-- ai_assisted_process.md §1 (31 days, 271 commits, tests 2,021 to 10,004 in Node; at 224bf8b, 433
commits and 12,779 tests in Node); README.md (no commits 2026-11-08 to 2026-11-23); method.md §11
(src/compiler lines at 224bf8b); results.md §4.1 (the ninth stocktake, 2026-12-07, built ahead of time:
call 3.59, fixnum 1.56, list 3.58, vector 2.55, string 1.53, flonum 0.59, bignum 0.86, continuation 7.32
against Chez; every class below 1 against Gambit to JS). -->

The assistant did most of the typing and nearly all of the measuring. What I want to write about is
what made me trust the result, and the short answer is a file. Early on the first day I asked for a
document recording every place where a measurement changed the plan. It became an append-only list of
things we believed that turned out to be false, each with the measurement that showed it. It had 167
entries at the end of that first month and has 223 now. It was the most useful thing in the
repository.
<!-- method.md §6: R1-R167 at 4f6d37d, R1-R223 at 224bf8b; R168 added 2026-11-06 per bibliography.md -->

[TODO: link to the findings log.]

## Where it started

Scheme-JS was slow. Naive `fib(30)` took 6,524 ms; the same function in plain JavaScript took 10 ms.
<!-- results.md §2 -->
I had built the interpreter over the previous year with other AI tools, and it did what I wanted
except run fast.

My first message to Claude Code asked whether a compiler, replacing or augmenting the interpreter,
could fix that. I listed the options I had thought of: a bytecode VM (perhaps with a JIT),
WebAssembly, or transpiling to JavaScript. I set four constraints. Keep the JavaScript
interoperability I already had. Work in the browser and from the command line. Keep REPLs in both.
Keep real debuggers in both. And I asked it to research the literature, to benchmark, to compare
against other Schemes, and to ask me questions.
<!-- sources/transcript_harvest.md, "The founding prompt" -->

I attached three documents on implementing continuations on a native stack. One of them, it turned out
much later, was a blog post its author had written with an AI's help, not a paper, and my own project
notes had been citing it as one. That is a small irony for a post like this one, and it is the log's
168th entry.
<!-- bibliography.md, correction 1 and "Corrections" -->

Six minutes after that first message the assistant asked me four multiple-choice questions. My answers
were: full multi-shot `call/cc`, full debugging fidelity on compiled code by default, no particular
slow workload, and for now just the analysis and a plan. <!-- method.md §1 -->
Within the hour it had a plan. By the end of the first day it had a measurement baseline, a reworked
interpreter, two throwaway compilers built to settle the main design question, and the first
increments of a real one. <!-- ai_assisted_process.md §1; timeline.md, 2026-09-18 -->

## Who did what

People ask whether it was "really" the AI. The records answer more precisely than either yes or no,
because I have the session transcripts. For the first month they hold 28 sessions, 18,482 tool calls
and 30 context compactions. I haven't counted the later weeks the same way.
<!-- ai_assisted_process.md §1: the transcript statistics were not taken after 2026-10-19 -->

What I did:

- set the question and the constraints;
- asked questions that changed the work;
- chose among options (in the first month the assistant asked me 87 structured questions, in 64
  calls);
- stopped work that wasn't paying;
- asked for the documents and decided their shape;
- read commits;
- approved anything that crossed the machine's boundary, such as downloading other people's code or
  installing other Schemes.

What the assistant did:

- the literature search, and every measurement and benchmark runner;
- the implementation and its tests;
- the documents, including the log of wrong beliefs, which is written in its voice;
- proposals for what to do next, with a recommended option;
- from day 10, the commits.

<!-- ai_assisted_process.md §2; method.md §9 -->

Three examples give the flavour. On the first evening I asked: "How do we know that the benchmarks
that we've created are the right ones". The answer was a measurement showing they weren't (more on
that below). <!-- fde7a519, 2026-09-18T23:37Z; R20 -->
In the second week I was reading the code at the door between the interpreter and the compiler and
asked why it called the compiler through JavaScript's `call`. That found an interop defect a user
would have hit, and the plan was reordered around it. <!-- fde7a519, 2026-09-29T23:20Z; f710fb1d, 2026-09-30T17:33Z -->
And on 11 October I stopped the port of the evaluator to Scheme, which the assistant had proposed
carrying on with (more below).

On the structured questions, I took the recommended option 25 times and something else, or my own
answer, 26 times. I dismissed 9, usually because I wanted to ask a question about the options first.
<!-- method.md §9 -->
Sometimes the most useful answer was to change the question. Asked to choose a policy for when the
compiler kicks in, I asked which benchmarks the options had been judged on, and then said the decision
deserved "a more realistic set of benchmarks". That set exists now and every decision about compiling
uses it. <!-- method.md §5: b7ef4476, 2026-10-02T19:08Z, 19:22Z -->

## Five practices that made it work

I asked for the first on day one, before anything had gone wrong. Each of the others came from a
failure.

### 1. A log of wrong beliefs

The rule is that an entry goes in only when a measurement contradicts something we had written down.
It is append-only. Old entries are never edited away; if a later entry supersedes one, the old one gets
a note pointing forward. <!-- method.md §6 -->

Three entries show what it caught.

**Entry 20, the benchmarks.** The assistant's first eight benchmarks were its own. When I asked how we
knew they were the right ones, it measured: they used 16 distinct procedures, against 136 in the
repository's own Scheme test files, and 98.0% of their primitive calls hit a primitive the compiler
inlined, against 34.2% in real code. The speedup we had been quoting, about 12 times, was 1.39 times on
real code. The entry says, in the assistant's voice, that every optimization had been chosen against
"eight microbenchmarks that *I* wrote", so the suite and the optimizations were fitted to each other.
After that we used the standard R7RS benchmark programs, which nobody on the project chose.
<!-- method.md §5: R20, compiler_findings.md:498-519 -->

**Entry 28, every early speedup.** The compiler had a soundness guard, documented at length and
tested. Then the benchmarks were pointed at a different entry point that skipped it. Every speedup
published up to that point had been measured in an unsound configuration. With the guard on, it
compiled 0 of the 41 programs. <!-- method.md §6, §12 item 3: R28 -->

**Entry 56, "port it later".** I had asked on day two whether the compiler should be in Scheme rather
than JavaScript. The assistant recommended JavaScript for now, for fast iteration, and porting later.
Over the next three increments about 900 lines of JavaScript went into the compiler, each time on the
grounds that porting a moving target was wasteful. The entry: "The argument was sound every time it
was made and the port receded every time." Nothing written in JavaScript to be ported later was ever
ported. <!-- method.md §11; considered_and_rejected.md §5.1: R56 -->

What surprised me was how often the false belief was about an instrument rather than about the
compiler. At least two dozen entries record a benchmark runner, an audit or a test that said more than
it checked. One entry put it in a sentence I now repeat to myself: "A benchmark that produces a number
is not a benchmark that produced the right number." <!-- method.md §5: R24 -->

### 2. One plan, ranked only by evidence

On day four the session's context was compacted (summarized and restarted). Afterwards I
asked "what's next", and the assistant improvised from the project roadmap instead of continuing the
plan, then improvised something different a turn later. The plan had been intact the whole time; it
just wasn't anywhere the assistant would look. I told it we had "gotten off the rails a bit since the
compaction". <!-- method.md §7: CHANGES.md:5915-5922; fde7a519, 2026-09-21T23:46Z -->

The fix was one file, `compiler_plan.md`, which is the only place that ranks work. The assistant reads
it before every task and updates it after. Every row cites the finding that puts it where it is, so
that a reorder can be argued with a measurement. Task numbers never change. The completed list keeps
only the fifteen most recent, because I wanted it small "to help ensure adherence to the plan between
session compactions", and everything else goes in a separate append-only file.
<!-- method.md §7 -->

It worked as a handoff. After a later compaction I asked why debugging had suddenly become the top
priority, since "It didn't seem to be before the compaction". The plan answered it: a finding the day
before had moved it there. <!-- ai_assisted_process.md §3 -->
The cost is that it grew sixfold in that month, from 82 lines to 504, and changed in 207 of the 271
commits. By December it was 1,130 lines. And since the optimizer plan below arrived it hasn't been
the only ranking, whatever its first line says.
<!-- method.md §7, including "At 224bf8b the plan is 1,130 lines"; method.md, "Where a document and the code disagree" -->

[TODO: link to the plan.]

### 3. Measure the ceiling before building

To decide whether an optimization is worth building, first emit the code as if the optimization were
perfect, unsoundly if necessary, and time that. If the best case is small, stop.
<!-- method.md §4 -->

Several ideas measured so small that they were never built. On the last day of the work, direct calls
to known local procedures had a ceiling of 1.03 times and were dropped; compiling a closure as one
function measured 1.08 times. <!-- method.md §8, §10: tasks 138, 139 -->
The rule came from estimates that went wrong. The plan's first stage had predicted 10 to 30 times and
delivered 2.57. A profile suggested a direct self-call. Built, it was 7% slower, because the profile
had been taken over a 9 ms run in which the profiler's own overhead was 66% of the samples.
<!-- method.md §2, §4: R4, R19 -->
The other half of the rule: profiles find candidates, and an A/B comparison decides.

### 4. Documents with lifetimes

Compactions lose things, and the records show three kinds of loss: the course (above), questions the
assistant was in the middle of asking me, and provenance. Once it cited a "running log" and I had to
ask what and where that was. It was a memory file outside the repository.
<!-- ai_assisted_process.md §3 -->

So each document now has a declared lifetime. The roadmap and the design are rewritable. The plan is
living. The change log and the findings are append-only. Links run one way, from living documents to
append-only ones, so nothing append-only ever has to be edited when priorities move. And comments in
the code must stand alone. I found the assistant writing comments that cited plan items, and as I put
it then, "We can't assume that readers of the code have read the plan".
<!-- ai_assisted_process.md §3; CLAUDE.md lifetimes table; fde7a519, 2026-09-19T23:43Z -->

These rules didn't stop rot. The append-only completed file was overwritten, whole, ten times before
anyone noticed; it was rebuilt from git history. <!-- method.md §7 -->

### 5. Enforce rules at the moment of the edit

On 23 September I asked for new compiler code to be written in Scheme, and the plan said so. Six days
later I read the last few commits and found mostly new JavaScript. An audit found about a third of it
belonged in Scheme. The assistant's own memory note gives the reason: "extending the open JavaScript
file was easiest". <!-- method.md §11 -->

Writing the rule down more firmly was not going to help; it was already written down. I asked "Do we
need a hook, perhaps?" Now a small shell script runs before every edit. If the edit adds a function to
a JavaScript file in the source tree, it shows the assistant the list of things allowed to be
JavaScript and asks it to name one or write Scheme. It reminds and never blocks. A Scheme program
counts the lines of each language every task adds, and every finished task lists its JavaScript and
why. In the first month's transcripts the hook fired 42 times. <!-- method.md §11; ai_assisted_process.md §5 -->
It has blind spots: it only sees the editing tools, so a file written by a shell command goes past it.

## What went wrong

| what | an instance | caught by |
|---|---|---|
| implemented but not working | breakpoints in compiled code that never fired | a user-level test |
| a test claiming more than it checked | "982 of 982", which counted three failures as passes | writing a test that needed the missing feature |
| stale browser results | 6,536 passes reported while running another checkout's cached files | checking that a renamed test appeared |
| measurement spoiled by the environment | a copy of the repository running a program a fifth faster than the repository | an implausible number |
| drift after compaction | the change of course on day four | me |
| drift back to JavaScript | a third of a branch's new JavaScript belonged in Scheme | me, reading commits |
| a benchmark of our own measuring the wrong thing | a new program that raised and caught an error on every iteration | a profile |

<!-- ai_assisted_process.md §6; R54, R85, R142; the last row R208 (method.md §14.5) -->

Two stories from that table.

**Measurement.** The unsound speedups of entry 28 were bad enough. The one that still bothers me is
entry 142. A benchmark program that no changed code even reached ran a fifth slower from the
repository than from an identical copy in a scratch directory. We never found out why. Since then,
every before-and-after comparison runs from two copies of the repository that differ only in the
change. <!-- method.md §5: R142 -->

**Process.** I sometimes ran side sessions in separate git worktrees. One of them reported uncommitted
changes in "the main checkout", from a status it had taken seven minutes earlier. I read that as the
`main` branch, switched branches in GitHub Desktop, and the corpus of other people's Scheme code I had
downloaded was stashed and deleted from disk. My message to the session at the time was "Aargh!". The
assistant's memory now has a rule never to say "main checkout" for the repository root.
<!-- ai_assisted_process.md §4; memory other-checkouts-reporting.md -->

The pattern across the whole list is uncomfortable. The serious bugs were found by checks over whole
programs, such as the benchmark programs checking their own answers or a differential fuzzer, and not
by the unit tests. Three compiler bugs once escaped 2,344 unit tests because the benchmark answers
weren't in the test suite, and the fuzzer's first 5,000 programs found an operand-order bug that "six
thousand tests did not notice". <!-- method.md §5: R53, R81 -->
And several of the assistant's most confident statements, the "N of N passed" kind, were themselves
the false beliefs.

## A second model as reviewer

Twenty-seven tasks in, on day nine, I asked for a step back in a separate session, which ran on a
different model (Claude Fable 5.1). Its verdict was that the design was right but that "Twenty-seven
tasks in, every speedup is a benchmark number". The compiler had not yet reached a single user, not
even Scheme-JS itself. <!-- method.md §8 -->

Then I asked the main session what it thought. It agreed with the main points, ran some probes, and
found the review had understated one problem and got another wrong: its design for exception handling
would not have worked for `guard`, `dynamic-wind` and their relatives.
<!-- method.md §8 -->
Each caught something the other missed. The review's proposal of a differential fuzzer was built, and
that fuzzer found the operand-order bug. I did the same thing again in December, with Claude Fable
5.2 and a plan from another AI, and it was useful again (below).

## The one I stopped

[TODO: choose the near-failure Mark remembers as the moment he doubted the approach. The draft uses
the evaluator port; the alternative is the first benchmarks turning out to be the wrong ones.]

By October the rule was that as much of the system as possible should be Scheme, and the plan had
put the evaluator last, gated on speed. Before porting it, I asked "Do we know whether or not compiled
Scheme is fast enough", so the assistant measured a
ceiling first. It came out at 1.8 times, then 1.3 times after records were made inline. I suggested
building it in a separate worktree "in case it goes bad". <!-- method.md §9, §10 -->

It didn't go badly, exactly. The Scheme evaluator ran every test suite as the default interpreter. But
it took 1.23 times the JavaScript evaluator's time on the standard benchmarks interpreted, produced
about 860 KB of generated code against 130 KB of JavaScript source, sat near V8's optimization limits,
and needed a bootstrap of its own. The assistant proposed going on to the bootstrap. I said there was
"not a big gain" for the complexity and cost, and we stopped. <!-- method.md §10 -->
What it had found went into the main branch; the branch itself is kept, unmerged.

This was the point where I saw the limit of my own rule. Two other ports had already been measured and
refused: string procedures written in Scheme made `string-append` 66 times slower and `substring` 22
times. <!-- considered_and_rejected.md §5.2: R113 -->
Scheme first is still the rule. The primitives and the evaluator are its measured exceptions. In
December I asked for the JavaScript evaluator to be made faster instead, and it now runs ten
programs interpreted 1.41 to 3.08 times faster. <!-- results.md §3.3, P7.2; method.md §14.6 -->

## Taking a plan from another AI

On 3 December a plan for the optimizer landed in the repository in one commit: 431 lines, eight
phases of milestones, each with an estimated gain and a gate, and a thesis that the remaining gaps to
Chez came from compiling one procedure at a time, with no simplification across a whole unit. Every
plan before it had grown out of our own findings. This one hadn't, and none of its estimates had
been measured. <!-- method.md §14.1 -->

It came from a different AI, on purpose. I suspected that Claude Code might be too conservative, or
too limited, in the optimizations it was willing to try, and I wanted to try Google's new model,
Gemini Carbon. So I had it write the plan, in Google's Antigravity. When I first read the plan, I was
excited: there still seemed to be opportunities for significant optimizations that Claude Opus
hadn't found or considered. <!-- Mark, 2026-12-08 -->

Before committing it, I put the same big question to Claude Fable 5.2 in a Claude Code session:
had we considered the full range of Scheme optimization techniques? Then I showed it Gemini's draft,
517 lines. It called the draft "a good inventory and a poor plan". Most of the draft's claims about
the code checked out. But its gains, like "8-12x" and "5-20x", had no experiment behind them, its
design for escaping from `call/cc` broke if the stack was flushed inside the `try`, and one of its
arguments had already been answered by one of our own findings. Fable's fix was a single rule:
before any big task, measure an unsound ceiling and write down the number that would cancel the
task. The plan that was committed has that rule.
<!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 (2026-12-02T21:50Z to 2026-12-03T00:53Z, the evening before 19cae2e); the argument was the
"coupled-ceiling trap", answered by R153's 1.31x; ai_assisted_process.md §9, "The review before the
commit" -->

Antigravity then made the first fifteen commits of the run, through the plan's first three phases
(they're numbered 0 to 2), including the rules for modern Scheme the code now follows. When I ran
out of quota on Antigravity, Claude Code took over at phase 3 and made the other 42. So this part of
the story is about a plan one AI wrote, a second reviewed and two carried out, and that's why I'm
telling it: I think it's useful to be able to judge how well AI-generated plans and designs hold up,
and this one, after its review, wrote its guesses down where a measurement could check them.
<!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204; git log 19cae2e^..224bf8b: 19cae2e to 576f5f8 (the plan, 6c00dcc's modern-Scheme rules
and SRFIs, P0.1-P2.4, 203f84d, the Phase 2 checkpoint) with no Co-Authored-By line, a44cba9 (P3.1) on
with Claude Opus 5.5 -->

The rules it gained from the review turned out to matter most: "Estimated speedups are hypotheses,
not pre-measured ceilings." Before a big milestone, build an unsound ceiling or a small prototype and time it. Keep a
change only if it clears a bar, 5% on a class or 15% on targeted benchmarks with nothing slower on V8,
and otherwise revert it and write down why. That is our own method, restated with numbers.
<!-- method.md §14.1, "Its rules" -->

Counted afterwards, belief by belief, the plan held 28 beliefs that a measurement contradicted, 15
that held, and 6 that held in part or were never tested. Two milestones were closed at their gates
without being built. One design was thrown out at its gate: escaping from `call/cc` with a JavaScript
`throw` made `fibc` 8 times slower, and the version built instead, an escape that simply returns,
made it 9.84 times faster. The thesis didn't survive either. Whole-unit simplification, contification
and effect analysis were each measured as not where the time went. Some gaps closed anyway, by other
means: by the ninth stocktake, compiled code was faster than Chez, Racket and Gambit's C on floating
point. <!-- method.md §14.3, §14.4; results.md §3.3 (P6.2), §4.1 -->
Fable 5.2 had expected its rule to cancel "a good share of Phases 5 and 6", and it did. It was wrong
once too: building lists by filling in their tails, an idea it and Gemini had each come up with on
their own, failed twice. <!-- notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204; R214, R215, R216, R220, R223 -->
[TODO: link the belief-by-belief list behind the 28, 15 and 6 (../sources/plan_beliefs.md) once it
is published.]

The work made its own mistakes too, six of them. One was a new benchmark, written for the plan, that
raised and caught an unbound-variable error on every iteration for two days, so a 4.03 times speedup
recorded on it was a speedup of error handling. A profile found it. Another was a baseline that
wasn't the parent commit's figure. It hid calls getting up to 1.42 times slower, until the next
stocktake showed the slowdown and a bisection over eleven commits found where it came from.
<!-- method.md §14.5: R208, R212; results.md §3.3, P1.4 (4.03x voided by R208) -->

Some decisions stayed mine. The assistant built a `map` that fills its list's tails, under a weaker
guarantee that R7RS allows, and measured it: 1.04 times faster on `deriv` built ahead of time, 1.32
times slower with nothing compiled. I kept the old one. When the plan's last phase came up I set its
production bundle aside and asked for the faster interpreter above, the one I had decided in October
to keep in JavaScript. <!-- method.md §14.6; results.md §3.3: 185, P7.1, P7.2 -->
[TODO: Mark: why you made these two choices. The record has the decisions, not the reasons.]

The handover shows in the commit record. All 57 commits of the plan's run are under my name. The
first fifteen, Antigravity's, carry no `Co-Authored-By` line, and every one of Claude Code's after
them does. The bookkeeping differs too: the change-log entries for eight of Antigravity's commits
were written afterwards in a single catch-up commit, and its fifteen commits recorded one finding where
Claude Code's 42 recorded 31. Both mistakes I described above, and a third, were made in those
fifteen and found in the 42. I wouldn't read much into the comparison, though. The two stretches
differ in tool, in model and in which phases of the plan they ran, and I can't separate those.
<!-- method.md §14.7; ai_assisted_process.md §9; git log 19cae2e^..224bf8b; 203f84d backfilled CHANGES.md
for 6c00dcc and P0.1-P1.5; R192 against R193-R223; R206, R208, R212 made on 2026-12-03 (method.md §14.5);
who made the fifteen: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

## What I'd tell someone starting

1. Keep an append-only list of what turned out false, with the measurement that showed it.
2. Put the ranking in one short file that is read at the start of every task.
3. If a rule matters, enforce it at the moment of the edit, because written rules get broken.
4. When a tool reports "all passed", ask what it actually checked.
5. Ask short questions, especially "how do we know?"
6. If a plan comes from outside, another AI's included, write into it that its estimates are
   hypotheses, and measure a ceiling before each big step.

<!-- ai_assisted_process.md §7, cut to six (items 1, 2, 3, 4, 6 and 8) -->

## Limits, and some unease

This is one project and one person. I have no baseline for how long it would have taken without the
assistant, so I won't offer a multiplier. The models change monthly. These were Claude Opus 5 and
5.5 in Claude Code from September to December 2026, Claude Fable 5.1 and 5.2 for the two reviews,
and Gemini Carbon in Google's Antigravity for the optimizer plan, with Antigravity making the run's
first fifteen commits. And the compiler has no outside users yet.
<!-- ai_assisted_process.md §1, "Models" and "At 224bf8b": the attributed commits after 4f6d37d name Claude Opus 5.5;
Gemini Carbon, Fable 5.2 and Antigravity: notes_for_writing.md, questions 10-12 (answered and corrected 2026-12-08); session d1fc3204 -->

The unease is this. I read a lot of the code, but not all of it. What I trust is the record of
measurements: the benchmark programs that check their own answers, the comparisons against Chez and
Gambit and Racket, the fuzzer, and the log of everything we got wrong. That is a different kind of
trust from having written every line myself, and I'm still deciding how I feel about it.
[TODO: Mark to confirm or rewrite this paragraph; the outline says to say it only if it is true.]

[TODO: the cost in dollars, if known. Readers will ask.]

[TODO: decide whether to publish transcripts or excerpts, and link them here if so.]

[TODO: an AI-disclosure note. This post's first draft, and the research notes it draws on, were
written with Claude's help; decide whether and how to say so.]

Links:

- [TODO: the findings log]
- [TODO: the plan and its completed file]
- [TODO: the optimizer plan, as first committed and as it stands]
- [TODO: the research dossier]
- [TODO: the experience report, once it has a home]
