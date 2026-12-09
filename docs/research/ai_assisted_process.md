# Building the compiler with Claude Code

Raw material for articles and papers. A factual account of how Scheme-JS's compiler was built in
Claude Code sessions between Mark and the assistant, from 2026-09-18 to commit `4f6d37d` on branch
`compiler-investigation` (committed 2026-10-18; written 2026-11-06), **brought to HEAD `224bf8b`,
2026-12-08**: the scale figures are given at both commits, and section 9 is new, on the optimizer arc
of 2026-12-03 to 2026-12-08 as a case. The transcript statistics of sections 1-6 were not taken
again; for the sessions after 2026-10-19 only files and their date ranges were counted. The companion
[method.md](method.md) covers how work was planned, measured and ranked; this file covers who did
what, how context was carried across sessions, what guarded the work, and what went wrong.

**Sources and conventions.** As in [method.md](method.md): `file:line` links into the repository,
`R<n>` for [compiler_findings.md](../compiler_findings.md), task numbers for
[compiler_plan.md](../compiler_plan.md) and [compiler_plan_completed.md](../compiler_plan_completed.md),
transcripts as *session-id prefix, UTC timestamp*. Memory files are Claude Code's persistent notes in
`~/.claude/projects/-Users-mark-code-scheme-js-4/memory/`. Transcript statistics were computed by
streaming every JSONL file under `~/.claude/projects/-Users-mark-code-scheme-js-4*/` (the repository
root and 19 worktree directories), excluding the session that wrote this file. One session file,
`89713c94`, is a fork of `b7ef4476` made on 2026-10-18 that repeats its parent's records and subagent
files; records were therefore de-duplicated by their `uuid`, attributed to the `sessionId` they carry,
and subagent files counted once by agent id. Message classification is approximate: "typed" means a
user record whose content is text, excluding tool results, slash-command echoes, compaction summaries
and system notices.

---

## 1. Scale and timeline

| measure | count |
|---|---|
| Span of compiler sessions | 2026-09-18T18:02Z to 2026-10-19T04:09Z (31 days) |
| Top-level sessions | 28: 9 in the repository root (one the fork above), 19 in worktrees |
| Subagent runs | 19 (12 `Explore`, 6 `general-purpose`, 1 `Plan`) |
| Tool calls | 18,482 in top-level sessions, 1,289 in subagents |
| Mark's messages at a turn boundary | 321, plus 9 interruptions |
| Mark's messages sent while the assistant was working (queued) | about 40 more, not counted above |
| Structured questions to Mark (`AskUserQuestion`) | 64 calls, 87 questions |
| Context compactions | 30 (14 by `/compact`, 16 automatic) |
| Commits on the branch since 2026-09-18 | 271 (244 carry `Co-Authored-By: Claude Opus 5.5`, 1 `Claude Opus 5`) |
| Tests | 2,021 at the start (R0's plan, *fde7a519, 2026-09-18T19:06Z*) to 10,004 in Node and 9,598 in the browser ([CHANGES.md:16406](../../CHANGES.md#L16406)) |
| `CHANGES.md` | 4,069 lines before the effort, 16,598 at HEAD; 242 new top-level headings |
| Findings | R1-R167 (method.md, section 6) |
| Plan tasks completed | 124 rows in `compiler_plan_completed.md` |

**At `224bf8b` (2026-12-08).** Counted from git and the documents, not from transcripts:

| measure | at `4f6d37d` | at `224bf8b` |
|---|---|---|
| Commits on the branch since 2026-09-18 | 271 | 433 (162 since `4f6d37d`) |
| ... carrying `Co-Authored-By: Claude Opus 5.5` | 244 (and 1 `Claude Opus 5`) | 391 (and 1 `Claude Opus 5`); of the 162 since `4f6d37d`, 147 |
| ... carrying no attribution | 26 | 41; of the 162 since `4f6d37d`, 15, all the optimizer arc's first (section 9) |
| Tasks numbered | up to 143 | up to 185 |
| Rows in `compiler_plan_completed.md` | 124 | 193: 166 numbered tasks and 27 optimizer-plan milestones (P0.1-P7.2, P1.5 being task 171) |
| Findings | R1-R167 | R1-R223 (R168 written for this dossier; R192-R223 the optimizer arc's) |
| Tests | 10,004 in Node, 9,598 in the browser | 12,779 in Node (8 skipped), 12,126 in headless Chrome (43 skipped) ([CHANGES.md:21167](../../CHANGES.md#L21167)) |
| `CHANGES.md` | 16,598 lines | 21,213 lines |
| `src/compiler` Scheme / JavaScript lines | 8,942 / 2,520 | 16,851 / 3,749 ([method.md](method.md), section 11) |

**Sessions after 2026-10-19,** from the session files' first and last record timestamps only (UTC).
Eleven top-level session files have records after 2026-10-19T04:09Z, the end of the period above:
`b7ef4476`, resumed, with records on 2026-11-09 and from 2026-11-25 to 2026-12-02; and ten new files,
from 2026-11-06 to 2026-12-08 -- seven in the repository root and three in worktrees
(`d1fc3204`, 2026-12-02 to 12-03; `5a695b82` and `d961d8d7`, 2026-12-05). Among the root files, three
(`ac8e750b`, `7d23c5cf`, `4b17aea7`, from 2026-11-30) share a first record, and so do two
(`009d87ea`, 2026-11-06 to 11-07, and `b5eec011`, the session updating this file, with records to
2026-12-08), which marks one session and its forks, as `89713c94` was of `b7ef4476`. `10b0bd03` runs
from 2026-12-05T00:22Z to 2026-12-08T21:00Z. Subagent files with records after 2026-10-19: 12 begun
on 2026-11-06 and 11-07 (under `009d87ea`, repeated under its fork), one on 2026-11-08, 26 on
2026-12-06 and 12-07 under `10b0bd03`, and this update's own on 2026-12-08.

**Three long sessions carried the plan.** `fde7a519` ran from the founding question on 2026-09-18 to
2026-09-29 (12 active days, 113 typed messages, 4,126 tool calls, 10 manual compactions);
`f710fb1d` was a one-day session on 2026-09-30 that began with Mark's question about `call` in
`lowering.js`, reordered the plan and added the Scheme-first hook (18 typed messages); `b7ef4476`
ran from 2026-09-30 to 2026-10-19 (20 active days, 116 typed messages, 10,411 tool calls, 20
compactions of which 16 automatic). A fourth short session, `f72bbe47` (2026-09-26), wrote the first
assessment on a different model (section 2). The remaining root sessions were single tasks: bug fixes on 2026-09-23
begun with two `define-record-type` R7RS bugs (`0660b6c2`), a browser smoke test (`49321270`), a question about
continuations in Thivierge and Feeley's paper (`9c671d3a`), and planning the consolidation of
compliance tests (`f8fff6e3`).

**Models.** From the transcripts' `model` fields: `claude-opus-5` from 2026-09-18 until
2026-09-23T17:44Z, `claude-opus-5-5` from then on (Mark used `/model` twice); `claude-fable-5-1` for
the 2026-09-26 assessment; `claude-sonnet-5` for 35 of 163 assistant messages in the benchmark-comparison
worktree session `b9bcacfe`.

**Activity by ISO week** (UTC; tool calls in all sessions, typed messages in top-level sessions,
commits by local date):

| week | dates | tool calls | Mark's typed messages | commits |
|---|---|---|---|---|
| W38 | 09-18 to 09-20 | 1,023 | 31 | 3 |
| W39 | 09-21 to 09-27 | 3,345 | 87 | 35 |
| W40 | 09-28 to 10-04 | 4,731 | 83 | 89 |
| W41 | 10-05 to 10-11 | 7,704 | 82 | 104 |
| W42 | 10-12 to 10-18 | 2,945 | 37 | 40 |

The last hours, 2026-10-19 UTC (still 2026-10-18 locally), add 23 tool calls and one message.

The busiest single days were 2026-10-05 (2,061 tool calls) and 2026-10-03 (31 commits). The first
day alone produced Stages 0, 1, 2a and the first increments of 2b (method.md, section 2).

**Who committed.** Of the six commits before 2026-09-23, five carry no attribution (e.g. `e62530a`,
"Start of compiler work"; `c68680f`, "Reorganize planning and status related docs") and one, a
browser smoke-test fix from a side session, carries `Claude Opus 5`. On 2026-09-27 Mark asked the
assistant to "commit and push" after its post-task activities and to continue "with as many tasks as possible until you need my input" (*fde7a519,
2026-09-27T04:53Z*); from then on commits are mostly the assistant's, with attribution. Twenty-one
commits after 2026-09-23 carry none, to `4f6d37d`. After it, every commit to `224bf8b` carries the
attribution but the 15 that open the optimizer arc on 2026-12-03 and 12-04 (section 9).

**What the tools were.** Of the 18,482 top-level tool calls, 16,173 (87.5%) were `Bash` -- tests,
benchmarks, `git`, and, in auto mode, much file reading -- with 519 `Edit`, 410 `Write` and 216
`Read`. 674 drove the built-in browser pane (browser tests, DevTools work, the stocktake page); 74
were `Monitor` and 47 `TaskStop`, for long background runs; 61 marked chapters; 42 were `Artifact`
calls (the stocktake's charts and dashboard); 29 were `WebSearch` and 7 `WebFetch`; 35 suggested a side
session (`spawn_task`, section 4); 19 started subagents.

## 2. Division of labour

**What Mark did, as the records show it.**

- *Set the question and the constraints* (method.md, section 1), and answered the first structured
  questions that fixed scope: full multi-shot `call/cc`, full-fidelity debugging by default, no
  driving workload, analysis first (*fde7a519, 2026-09-18T18:20Z*).
- *Asked questions that changed the work.* "How do we know that the benchmarks that we've created
  are the right ones" (*fde7a519, 2026-09-18T23:37Z*) produced R20; asking why the compiler was
  written in JavaScript (*2026-09-19T21:36Z*) began the move to Scheme; asking why `lowering.js`
  calls the compiler through `call` (*fde7a519, 2026-09-29T23:20Z*; *f710fb1d, 2026-09-30T17:33Z*)
  found an interop defect and reordered the plan ([compiler_plan.md:91-101](../compiler_plan.md#L91));
  asking whether compiled Scheme was fast enough for task 68 (*b7ef4476, 2026-10-10T19:39Z*) put a
  ceiling measurement first. R22 records two errors "both found by being asked a direct question"
  ([compiler_findings.md:535](../compiler_findings.md#L535)).
- *Chose between options* the assistant set out (64 structured-question calls; method.md, section
  9), and widened or reframed them: asked to pick a tier policy, he asked for a broader benchmark
  set first (*b7ef4476, 2026-10-02T19:22Z*); asked to accept or revert the number-representation
  prototype, he asked for more work on floats (*b7ef4476, 2026-10-05T23:10Z*).
- *Stopped work.* The evaluator port (task 68) was stopped on his observation that it gave "not a
  big gain" for its complexity (*b7ef4476, 2026-10-11T18:46Z*); on 2026-10-19T00:14Z he answered the
  question of what to take next with "Stop here for now" (AskUserQuestion answer).
- *Designed the documents' shape.* He asked for a living record of falsified assumptions
  (*fde7a519, 2026-09-18T20:57Z*), for a benchmark progress document (*2026-09-18T20:10Z*), for an
  explicit plan after the post-compaction drift and named it (*2026-09-22T22:10Z*, *23:00Z*), for
  the bounded completed list and its separate file (*2026-09-23T22:53Z*), and for source comments
  that do not cite the plan (*2026-09-19T23:43Z*).
- *Commissioned reviews and repeatable procedures*: the 2026-09-26 assessment in another model
  (*f72bbe47, 2026-09-26T18:56Z*), the stocktakes (*b7ef4476, 2026-10-12T19:11Z*), the stocktake
  skill (*2026-10-14T17:58Z*), the 2026-10-18 local-maximum review (*2026-10-18T05:35Z*), and a hook
  for the Scheme-first rule (*f710fb1d, 2026-09-30T19:32Z*).
- *Reviewed code by reading commits.* He found the drift back to JavaScript by looking at "the last
  few commits" (*fde7a519, 2026-09-29T20:55Z*) and the `call` wrappers by reading `lowering.js`.
- *Approved what crosses the machine's boundary*: downloads of other people's code
  (memory `external-corpora-recorded.md`; AskUserQuestion answers *b7ef4476, 2026-10-02T19:38Z*,
  *2026-10-12T19:54Z*), installing Schemes (Guile with Homebrew upgrades, *2026-10-12T19:55Z*), the
  Xcode command-line tools and a git credential helper (*fde7a519, 2026-09-27T20:01Z*).
- *Managed sessions*: 14 manual compactions, some suggested by him when the context was nearly full
  (*b7ef4476, 2026-10-03T17:22Z*, at 77%); merges of side branches, asked for by him; pacing, with
  "continue ... until you need my input" or similar in 10 messages and "go ahead with", "continue
  with" or "start task" opening about 35.

**What the assistant did.** Literature search and the founding analysis (29 web searches, 7 fetches,
the first on 2026-09-18 within two minutes of the question); every measurement, benchmark harness and
profile; the implementation and its tests; the findings log, plan, design document and `CHANGES.md`
entries; proposals of order with a recommended option; suggesting side tasks for defects found in
passing (section 4); and, from 2026-09-27, the commits. The findings log is written in its voice:
"eight microbenchmarks that *I* wrote in Stage 0" (R20,
[compiler_findings.md:509-510](../compiler_findings.md#L509)); the memory file lists "THREE OF MY OWN
BUGS, all found by benchmark correctness checks, NOT the test suite" (`compiler-investigation.md`
line 789).

**A second model as reviewer.** The 2026-09-26 assessment was written by `claude-fable-5-1` in
session `f72bbe47`, with Mark's answers to its questions folded into a rewrite at his request
(*f72bbe47, 2026-09-26T21:15Z*). Mark then asked the main session whether it agreed (*fde7a519,
2026-09-26T21:50Z*). It agreed with the main points after probes, found one problem understated -- a
capture refused in the browser's shipped configuration with no user code compiled -- and one design
wrong for most of the forms it covered (*fde7a519, 2026-09-26T21:52Z*); the plan records both
([compiler_plan.md:68-75](../compiler_plan.md#L68)). Each reviewer corrected the other: the
assessment found that twenty-seven tasks had reached no user, the main session that its
exception-handling design would not have worked.

## 3. Documents and memory as context across sessions and compactions

**The problem.** A long session is compacted -- summarized and restarted -- when its context fills;
in these sessions that happened 30 times. Three kinds of loss are recorded:

- *Lost course.* After the compaction of 2026-09-21, asked "what's next", the assistant improvised
  from `ROADMAP.md` and then improvised differently ([CHANGES.md:5915-5922](../../CHANGES.md#L5915));
  Mark noticed it (*fde7a519, 2026-09-21T23:46Z*).
- *Lost questions.* "You were in the middle of asking one or more questions when I did a compaction"
  (*fde7a519, 2026-09-27T19:37Z*); again on 2026-10-09T00:26Z (*b7ef4476*).
- *Lost provenance.* Mark asked what the "running log" the assistant cited was and where it lived
  (*fde7a519, 2026-09-21T23:58Z*): it was the memory file `compiler-investigation.md`, outside the
  repository.

**The response was documents with declared lifetimes.** The rules file holds a table of which
document takes which change, by lifetime -- rewritable, living, append-only, frozen
([CLAUDE.md:62-76](../../CLAUDE.md#L62)) -- with one-way links
([CLAUDE.md:77](../../CLAUDE.md#L77)) and the instruction to read `compiler_plan.md` before starting
a task and update it when finishing one ([CLAUDE.md:60](../../CLAUDE.md#L60)). Each choice answers a
recorded loss: the plan exists because the course was lost
([CHANGES.md:5915-5922](../../CHANGES.md#L5915)); its *Completed* list is bounded because Mark
wanted it kept small "to help ensure adherence to the plan between session compactions" (*fde7a519,
2026-09-23T22:53Z*); the design document was split from the findings log because a current design
cannot live in an append-only file ([CHANGES.md:5939-5958](../../CHANGES.md#L5939)); and comments must
"stand alone" ([CLAUDE.md:56](../../CLAUDE.md#L56)) because Mark found source comments citing plan
items: "We can't assume that readers of the code have read the plan" (*fde7a519,
2026-09-19T23:43Z*). `CLAUDE.md` is a symbolic link to `.agent/rules/rules.md`, as is `AGENTS.md`,
so every tool that reads either file reads the same rules.

**Did the plan work as a handoff?** The records show it in use and show its limits; they do not
measure its effect. When Mark asked, after a later compaction, why debugging had become the top
priority when "It didn't seem to be before the compaction" (*fde7a519, 2026-09-23T17:32Z*), the
answer was in the plan: R54 had put it first the day before ([CHANGES.md:6001-6004](../../CHANGES.md#L6001)).
Other losses continued (the lost questions above, on 2026-09-27 and 2026-10-09). The plan was
updated in 207 of the 271 commits. Its task-state markers had drifted by 2026-09-30, when Mark noted
that the legend's "in progress" and "blocked" markers were not being kept (queued message,
*b7ef4476, 2026-09-30T23:47Z*); and the assistant reported on 2026-10-01 that task 69 needed
JavaScript changes "contradicting the plan's claim" (quoted back by Mark, *b7ef4476,
2026-10-01T23:30Z*). The completed file was overwritten instead of appended to ten times before
anyone noticed ([CHANGES.md:9034-9048](../../CHANGES.md#L9034)).

**Memory.** Claude Code's memory directory for the project holds 15 files, 1,334 lines: an index,
`MEMORY.md` (141 lines), loaded into every session, and topic files it links. Five are typed
`feedback` -- standing instructions from Mark or lessons about the assistant's own behaviour -- and
ten `project`. They hold what the repository's documents cannot:

- *The assistant's own failure, stated plainly.* `scheme-first-for-new-code.md`: "I broke the rule
  while it was already written down", with the cause and the instruction to act on the hook's
  reminder and to apply the same check to files written by shell commands, which the hook misses.
- *Procedures specific to this machine.* `browser-tests-stale-cache.md` (a list of ports already used,
  to give each browser run a fresh origin), `long-runs-lid-sleep.md` (`caffeinate -dis`, check `pmset`
  after), `devtools-suite-flakes-under-load.md`, `npm-test-rebuilds-tables.md`.
- *Decisions that stop a question being asked again.* `ignore-debugger-take-3.md` ("don't stop to ask
  about debugger-take-3 again"), `task-68-worktree.md` ("Never merge").
- *A running log.* `compiler-investigation.md`, 898 lines, from the founding measurements onward,
  with in-place warnings as it aged: "READ THIS BEFORE QUOTING SPEEDUPS" (line 140), "FILE PATHS ABOVE
  ARE STALE" (line 804); the index tells a reader to "Read the last section first".

At `224bf8b` the directory holds 20 files, 1,443 lines. Those added or extended after `4f6d37d`
are procedures learned from the new columns and from sharing the machine:
`puppeteer-runtime-slows-throws.md` (task 151), `safari-runs-need-unlocked-screen.md`,
`other-sessions-share-the-machine.md` (another session's benchmark ran beside an A B B A; check `ps`
and the run's loads), `research-dossier.md`, and additions to `long-runs-lid-sleep.md` and
`targeted-benchmarks.md` (a null result needs the machine code checked). During the optimizer arc,
2026-12-03 to 12-07, one memory file changed (`browser-tests-stale-cache.md`, 2026-12-07); what the
arc learned went into the repository instead -- its findings, the plan's rows and the plan's own
playbook of engine quirks drawn from earlier findings
([new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md), section 7).

Memory went stale as documents did. The index's long debugger section describes a branch,
`debugger-take-3`, that is absent from `compiler-investigation`, and carries a dated note saying so
(`MEMORY.md` lines 18-23); the running log's pointer to the approved founding plan
(`compiler-investigation.md` lines 12-14) names a file that no longer exists.

## 4. Parallel work: worktrees, side sessions and subagents

**Side sessions in worktrees.** The 19 worktree sessions were mostly defects found in passing,
handed off rather than fixed on the main line. The main sessions proposed them with `spawn_task` (35
proposals); Mark started a proposal as its own session, usually in a fresh worktree, often with the
prompt "Do this task here: ..." Their titles show the kind: "Fix reader hang on square brackets",
"Fix write and quoted literals on cycles", "Stop library scope tables keeping every run alive",
"Keep exact complex arithmetic exact", "Restore rows lost from compiler_plan_completed.md". The
median worktree session lasted 2.7 hours; together they took 55 of Mark's messages and 3,274 tool calls,
many of the messages "commit it" or "merge it into compiler-investigation". At HEAD, 17 of 23
`claude/*` branches are ancestors of `compiler-investigation`; most of the rest were merged under
other branch names (`claude/corpus-conformance`, `claude/registry-scope-leak`,
`claude/prebuilt-identity`, `claude/js-auto-convert-parameter`). The one deliberate exception is
`evaluator-in-scheme-investigation`, task 68's branch, kept unmerged nine commits ahead.

**Costs of parallelism, as recorded.**

- *Wrong base.* Worktrees the desktop app made started at `main`, which lacked the rules, the corpus
  and the compiler (memory `worktrees-start-at-main.md`, seen 2026-10-02); Mark reported it as a
  possible bug on 2026-09-23 (*dd2be211, 2026-09-23T18:00Z*). Two days earlier a session he had
  started for a worktree ran on `compiler-investigation` itself (*49321270, 2026-09-21T23:18Z*).
- *Concurrent sessions on one machine.* Mark asked a session to pause so that another could
  benchmark on a quiet machine (queued, *72283206, 2026-10-02T23:44Z*); the DevTools suite flaked
  "while another session's benchmark ran at ~230% CPU" (memory `devtools-suite-flakes-under-load.md`).
- *Reports about other checkouts.* On 2026-09-30 a session reported uncommitted changes in the
  repository root from a status taken seven minutes earlier; Mark, reading "main checkout" as the
  `main` branch, switched branches in GitHub Desktop, which stashed the downloaded corpus and removed
  it from disk (memory `other-checkouts-reporting.md`; *33ea4d58, 2026-09-30T23:10Z*: "Aargh!").
- *Confusion over where work stood*: "I'm now confused as to where we are" (*7f5a9eca,
  2026-10-01T23:35Z*); questions about whether a branch was merged (*ae2fabea, 2026-10-06T16:03Z*;
  *ca8c98a0, 2026-10-06T00:05Z*).

**Subagents.** The 19 subagent runs were used for two things. Twelve `Explore` runs and one `Plan`
mapped code before a large step: the interpreter and debugger on the first day (*fde7a519,
2026-09-18T18:02Z*), user-code entry points before compiling user code (2026-09-27), the evaluator's
users before task 68 (*b7ef4476, 2026-10-10T22:44Z*), benchmark tooling and configurations before
the first stocktake (2026-10-12), and scattered semantic tests before consolidating them (*f8fff6e3,
2026-10-10T00:25Z*). Six `general-purpose` runs evaluated the stocktake skill, three trials with the
skill and three without (*b7ef4476, 2026-10-14T18:16Z*).

## 5. Guardrails: rules, a hook, an audit, skills and tests

**The rules file.** [CLAUDE.md](../../CLAUDE.md) (via `.agent/rules/rules.md`) opens with an agent
rule older than the compiler -- "DO NOT make any changes ... if the user just asks a question"
([CLAUDE.md:8](../../CLAUDE.md#L8), added in `4a45c70`, 2025-12-19) -- and holds the Scheme-first
section, testing rules, documentation rules and the lifetimes table. The sections that govern the
compiler were added during it: comments that stand alone (`01ef22e`, 2026-09-21), the plan and the
lifetimes table (`c68680f`, 2026-09-22), and Scheme first in its present form (`55a4e7d`,
2026-09-30), by `git log -S`.

**The hook.** `.claude/hooks/scheme_first.sh`, a `PreToolUse` hook on `Edit|Write|MultiEdit`, was
created with the `update-config` skill (*f710fb1d, 2026-09-30T19:37Z*) after Mark asked "Do we need
a hook, perhaps?" (19:32Z). It reminds and never blocks; its mechanics and blind spots are in
method.md, section 11. In the transcripts it fired 42 times on 31 distinct paths, from
2026-09-30T19:41Z to 2026-10-18T20:29Z. The first firing was on a file in a session's scratch
directory (`.../scratchpad/src/probe.js`), four minutes after the hook was made, which its
`*/src/*.js` pattern matches though it is outside the repository; the others were the repository's
`src/` or worktree copies of it, the first in the main line `src/core/interpreter/values.js`
(*b7ef4476, 2026-10-01T19:39Z*). The transcripts do not show, in a form that can be counted, what the assistant did after each
reminder.

**The audit.** `npm run audit:languages -- <base>` ([scripts/language_balance.scm](../../scripts/language_balance.scm))
counts Scheme and JavaScript lines added and removed under `src/`; the rules require a task's
outcome to list the JavaScript it added, with the reason ([CLAUDE.md:19](../../CLAUDE.md#L19)).
Completed rows carry such lists, e.g. task 80's "JavaScript: SRFI 151's `BigInt` core; the strict
prefix in `host.js`; the records in `library_registry.js`" ([compiler_plan_completed.md:61](../compiler_plan_completed.md#L61))
and task 95's "JavaScript under `src/`: none kept" ([compiler_plan_completed.md:90](../compiler_plan_completed.md#L90)).

**Skills.** `.claude/skills/r7rs-stocktake/` (a 164-line `SKILL.md` with references, a page template
and three scripts) was made with the `skill-creator` skill at Mark's request, "so that we can create
new versions of the benchmark measurements" later (*b7ef4476, 2026-10-14T17:58Z*), evaluated by the six trials above, and used for the second stocktake
(*b7ef4476, 2026-10-16T16:40Z*). It encodes the lessons of the first: refuse stale tables, commit
before running so records name the right code, ask before every download, warn that a run takes about
five hours on a quiet machine, and check load per program afterwards
([SKILL.md:27-86](../../.claude/skills/r7rs-stocktake/SKILL.md#L27)). The "three rounds of
re-measuring" the first stocktake needed are listed at [SKILL.md:69-73](../../.claude/skills/r7rs-stocktake/SKILL.md#L69). The older `.agent/skills/` (4
skills) and `.agent/workflows/` (5 workflows) date from before the compiler (the first workflow from
`cd2e8be`, 2025-11-21; the skills from `b98ab0d`, 2026-01-21) and were edited during it (`26c4385`,
`99024c5`).

**Changes after `4f6d37d`.** The rules file gained, in `6c00dcc` (2026-12-03, one of the optimizer
arc's commits made by Google Antigravity, which carry no trailer), a rule to commit "after completing a verified milestone or significant
task", a section on "Modern, Idiomatic Scheme" (libraries, records, SRFI 241 `match`, SRFI 2, SRFI 26,
`case-lambda`, multiple values, the shipped SRFIs; boot files exempt), with SRFIs 2, 26, 133 and 241
shipped in the same commit, and the optimizer plan as a *living* document in the lifetimes
table; `d9001a7` (2026-11-24) added `docs/research/` to that table
([CLAUDE.md:9](../../CLAUDE.md#L9), [:48](../../CLAUDE.md#L48), [:89](../../CLAUDE.md#L89),
[:93](../../CLAUDE.md#L93)). The hook is unchanged since `55a4e7d`. No skill was added; the stocktake
skill was extended to the engines, Hoot, the modern programs and plain JavaScript (`d9001a7`,
`246c912`, `fd748ce`). New checks were written where a failure had been invisible: a test that counts
calls between raw-double entries, since a failed one only runs slower (R222,
`tests/functional/raw_entry_tests.js`); tests of `map` returned to twice through a continuation
(176), which decided 185; and the plain-JavaScript translations each read against their Scheme by a
second agent ([CHANGES.md:20400-20450](../../CHANGES.md#L20400)).

**Tests as guardrails.** What the test suite checks grew with each failure it missed: the canonical
programs' answers in both tiers (R53), the conformance suites in both library configurations (task
29), 120 fixed fuzzer seeds (task 31), libraries loaded as a page loads them (R126), a harness that
imports libraries as a program does (R136). Browser runs were by hand throughout; this branch has no
CI by decision ([compiler_plan.md:313](../compiler_plan.md#L313)).

## 6. Failure modes observed, and how each was caught

| failure mode | instances | caught by | remedy recorded |
|---|---|---|---|
| A belief that measurement contradicted | 167 findings | measurement, often after a question from Mark | the findings log; the plan's *Evidence* column |
| Implemented but not working | four debugger features (file breakpoints, tail-call tracking, `pauseOnException`, `:eval` while paused), memory `scheme-js-debugger-known-bugs.md`; enabling the debugger broke tail calls (R2); a soundness guard documented and tested but on no path the benchmarks used (R28); breakpoints in compiled code a no-op (R54); `js-auto-convert` controlling nothing (R96); task 33's debugger working in the CLI but not the browser (R88) | reading the code; benchmark correctness checks; a user-level test | "a debugger test that sets a flag instead of really pausing proves little" (memory); tests that pause through the runtime |
| A test or audit claiming more than it checked | "982 of 982" (R85); "40/40 complete" (R102); the R7RS audit (R116); "994 of 994" (R122); "as a page does" (R124, R126); the harness (R136) | writing a test that needed the thing; changing what a program sees (task 85) | probes in isolated environments; one helper for page-style loading |
| Stale browser results | a browser run reported 6,536 passed while running another checkout's cached files (2026-10-01); a hidden browser pane stalled the suite for an hour or more (2026-10-03) | checking that a changed test's new name appears | fresh origins, headless Puppeteer (memory `browser-tests-stale-cache.md`) |
| Flaky suites under load | DevTools stepping tests "did not become ready" while another session benchmarked (2026-10-10) | rerunning the module alone | memory `devtools-suite-flakes-under-load.md` |
| Measurements spoiled by the environment | sources edited while a benchmark's child processes read them (memory `compiler-investigation.md` line 796); a run under clamshell sleep (2026-10-16); a copy of the repository running code a fifth faster (R142) | implausible numbers; `pmset` logs | rules in memory and in the plan |
| Drifting documents | three stale claims in two days (R0a, [CHANGES.md:6030-6035](../../CHANGES.md#L6030)); the completed file overwritten ten times; plan status markers not kept; a line citation that no longer resolves ([compiler_findings.md:89-92](../compiler_findings.md#L89)) | reading for another purpose; Mark | lifetimes, one-way links, append-only rule; rebuilding from git history |
| Drift after compaction | 2026-09-21 change of course; lost questions | Mark | the plan, read at each task |
| Drift back to JavaScript | about a third of a branch's added JavaScript belonged in Scheme ([compiler_plan.md:440-443](../compiler_plan.md#L440)) | Mark reading commits | rule in one place, hook, audit |
| An instrument of the optimizer arc's own making, wrong (2026-12-03 to 12-07) | a heap column read as allocation (R206); a benchmark measuring its error path (R208); a baseline not the parent's (R212); a hand ceiling ignoring R7RS's tail call (R219); a design whose raw entries were never reached under the tier (R222); a projection with an unchecked fill (R223) | an implausible figure counted another way; a profile; the next stocktake and a bisection; building the real thing; a counting test | `--trace-gc` for allocation; parent-commit comparisons for global reads; projections measured on the library's procedure in every configuration ([method.md](method.md), section 14.5) |
| A design read from stale comments | P6.2's design took the interpreter to keep winds and handlers as frames, as two `unwind.js` comments still said, though P1.4 had made them Scheme lists (R218) | recorded with P6.2's build (`0f4ab61`); the entry does not say how | the comments corrected |
| Measured under an attached debugger protocol | continuations built ahead 3.3x slower in Chrome under Puppeteer (task 151) | comparing with Node, then with each protocol domain on and off | `benchmarks/lib/r7rs_chrome.js`; memory `puppeteer-runtime-slows-throws.md` |
| Tooling surprises | shell `grep` was `ugrep` and silently skipped files (memory `compiler-investigation.md` line 891); `npm test` regenerates committed tables (memory `npm-test-rebuilds-tables.md`) | missing results; unexpected diffs | memory notes |

Two patterns run through the table. First, most serious bugs were found by whole-program checks rather
than unit tests: the 2026-09-26 assessment found that "Bugs are found by benchmark correctness checks,
not by tests" ([compiler_assessment_2026-09-26.md:399-407](../compiler_assessment_2026-09-26.md#L399)),
and the fuzzer's first 5,000 programs found an operand-order bug that "six thousand tests did not
notice" (R81). Second, several of the assistant's confident statements about its own instruments
were the false beliefs: each "N of N" count above was reported as a pass before it was found to
overstate.

**Where Mark intervened against the assistant's course.** Besides the drift back to JavaScript and
the post-compaction change of course: the evaluator port (task 68), stopped on his judgement after
the assistant had proposed continuing with its bootstrap; dismissed questions (9 of 64 calls), most
often followed by a question of his own about the options; three refused tool uses; and nine interruptions.
The rules file's first rule, that a question is not a request for changes, predates the compiler.

## 7. What this suggests for others

Stated as what these records support, not as general findings.

1. **Write beliefs down so that they can be falsified.** An append-only log of what turned out to be
   false, kept by the assistant, made its errors visible to Mark and to later sessions; the
   2026-09-26 reviewer singled it out ([compiler_assessment_2026-09-26.md:392-394](../compiler_assessment_2026-09-26.md#L392)).
2. **Keep the ranking in one short file read at every task, and expect it to grow.** It served as
   the handoff across sessions and compactions, but grew sixfold and needed a separate append-only
   file for completed work.
3. **Enforce a rule at the moment of decision.** The Scheme-first rule was broken while it was
   written down; a hook that shows the rule as the edit happens, and a count at the end, were what
   followed. A hook sees only what its matcher sees.
4. **Ask the instrument what it checked.** Many of the assistant's errors were in harnesses,
   audits and counts, and were found when a number was checked for plausibility or a test needed
   something the audit claimed was present.
5. **Use a second model as a reviewer, and verify the review.** The outside assessment caught an
   ordering problem the main line had missed; the main line caught a design error in the assessment.
6. **Short human questions were among the most productive inputs.** Several reorders and findings
   began with Mark asking why, or how we knew (section 2).
7. **Parallel sessions need conventions.** Fresh worktrees started on the wrong base, concurrent
   benchmarks disturbed each other, and a stale report about another checkout led to lost files.
8. **Treat a plan from outside as hypotheses, and say so in the plan.** The optimizer plan's own
   rule that its estimates were hypotheses, with a ceiling or prototype before each large milestone,
   is what let its contradicted beliefs end as findings -- 18 of R192-R223 name a belief of the plan's
   text -- and as two milestones closed at their gates, rather than as code (section 9; [method.md](method.md), section 14).
9. **Keep raw data from the start, and keep keeping it.** Stage 0's append-only history of results
   stopped after two snapshots on the first day; run records were kept again only from the first
   stocktake, three and a half weeks in, after Mark asked for them (method.md, section 5).

## 8. Before the compiler

The interpreter was built from 2025-11-21 to 2026-09-17 (244 commits) with no Claude Code
transcripts in these directories. The repository shows other tools: the first commit's message says
the code "was originally created by me and Google Gemini 2.5" and that the plan documents were
generated by Gemini 3.0 (`04a069d`, 2025-11-21); `rules.md` moved to `.agent/rules/` because "This is
where the latest version of Antigravity puts rules files" (`01b5dcb`, 2025-12-05), and it still
carries a `trigger: always_on` header ([CLAUDE.md:1-3](../../CLAUDE.md#L1)); `CHANGES.md` embeds an
image from a `~/.gemini/antigravity/brain/` path ([CHANGES.md:4026](../../CHANGES.md#L4026)); 16 commits are by `google-labs-jules[bot]`. The `walkthrough.md` convention in the rules
([CLAUDE.md:59](../../CLAUDE.md#L59)) is consistent with this. `CLAUDE.md` was created as a link to
`AGENTS.md` on the compiler's first day (`cfa2d17`, 2026-09-18). How the interpreter's work was divided
among these tools is not established by these sources.

## 9. The optimizer arc as a case, 2026-12-03 to 2026-12-08

How the arc was planned and measured is in [method.md](method.md), section 14. This section records
what the repository shows about who did what in it. Line numbers here are at `224bf8b`.

**A plan written outside the project's own process.** Every earlier ranking grew inside the project:
from R0, from findings, from ceilings, from assessments Mark asked for in a session. The optimizer
plan did not. Commit `19cae2e` (2026-12-03 10:49) added
[new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md) whole, 431 lines and one file,
with estimates no finding had measured, phases P0-P7, gates, an anti-patterns table and a reference
list. The repository does not record who wrote it or with what tool. Mark's answer, given and
corrected on 2026-12-08 ([notes_for_writing.md](notes_for_writing.md), question 10): "The plan was
written by Gemini Carbon and then provided with comments by Claude Fable 5.2." He used Google
Antigravity because he "suspected that Claude Code might be being too conservative or limited in
trying potential optimizations", and to try Gemini Carbon, then new. Reading the plan, he "was
excited that there still appeared to be more opportunities for significant optimizations that Claude
Opus hadn't discovered or considered". The work came back to Claude
Code at P3.1 when Antigravity's quota ran out.

**The review before the commit.** The comments are in the record, in Claude Code session `d1fc3204`,
run in a worktree on `claude-fable-5-2` from 2026-12-02T21:50Z to 2026-12-03T00:53Z, eighteen hours
before `19cae2e` (18:49Z). Mark first asked Fable 5.2 the big-picture question he had put to Gemini,
whether the full range of Scheme optimization techniques had been considered, and it made its own
recommendations. He then gave it Gemini's document, a draft of 517 lines dated 2026-12-02, kept
verbatim since 2026-12-08 in [sources/optimizer_plan_draft_2026-12-02.md](sources/optimizer_plan_draft_2026-12-02.md), and asked what it thought of the reasoning. Fable 5.2 called it "a good
inventory and a poor plan":
- about a dozen of its claims about the code checked, all but one held; the one that failed said
  long `delay-force` chains overflow the stack, and a chain of a million forced;
- its "coupled-ceiling trap", that the closed-world levers had been tried only one at a time, was
  contradicted by R153, which had measured them together at 1.31x;
- its gains ("8-12x", "5-20x", P5.3's "1.4-2.5x") had no experiment behind them;
- its escape-only `call/cc` design (F2) broke if the stack was flushed inside the `try`;
- its verification protocol measured only after building. Asked whether that protocol was enough,
  Fable 5.2 proposed one rule: before any task marked M or L, measure an unsound ceiling and write
  down the figure that would cancel the task, expecting "a good share of Phases 5 and 6" to be
  cancelled by it.

The committed plan, 431 lines, differs from the draft where the review pointed: its gains are
"engineering hypotheses prior to implementation"; it has a spike/ceiling rule and a keep bar; its
§2.2 concedes R153's combined 1.31x; F2 became "Stack-Flush Safe". The record does not say who made
the edits. What followed bore the review out: P5.3 measured 1.074x built ahead, against the plan's
1.4-2.5x; P6.1 and P6.3 closed at the ceiling rule, and the cross-library summaries and effect bits
with them (R214, R215). Both models had proposed one idea independently, building lists by filling
their tails (the plan's F3, the review's third item), and it failed twice (R220, R223).

The plan is therefore a design by one AI, reviewed by a second, built for eleven milestones by the
first one's tool and from P3.1 by Claude Code, and run by the project as a list of hypotheses; [method.md](method.md) §14.4 and [sources/plan_beliefs.md](sources/plan_beliefs.md)
count how its beliefs fared, and Mark wants that judgement made, since "it's useful to be able to
judge the success of AI generated plans and designs" (question 12).

**Two kinds of commits.** All 57 commits from `19cae2e` to `224bf8b` are authored by Mark Friedman.

| span | commits | dates (local) | attribution | what |
|---|---|---|---|---|
| `19cae2e`..`576f5f8` | 15 | 2026-12-03 10:49 to 2026-12-04 12:52 | no `Co-Authored-By` trailer; Google Antigravity, by Mark's account (model not stated) | the plan; the modern-Scheme rules and SRFIs 2, 26, 133, 241 (`6c00dcc`); P0.1-P1.5; a docs catch-up (`203f84d`); P2.1-P2.4; the Phase 2 checkpoint |
| `a44cba9`..`224bf8b` | 42 | 2026-12-04 17:17 to 2026-12-08 12:28 | `Co-Authored-By: Claude Opus 5.5`; Claude Code | P3.1-P7.2, tasks 177-179 and 185, merges, the eighth and ninth stocktakes, the plain-JavaScript translations, this dossier's bibliography additions |

What differs between the spans in the record, beyond the trailer: in the first, the `CHANGES.md`
entries for the SRFIs and P0.1-P1.5 were backfilled in one commit (`203f84d`, "Docs catch-up:
backfill CHANGES.md, compiler_plan, ..."), the rest written with their milestones
([CHANGES.md:18332-18697](../../CHANGES.md#L18332)); `compiler_plan.md` has no dated note for the first span but 171's
([compiler_plan.md:704](../compiler_plan.md#L704)); from the eighth stocktake on it has one per
milestone. The first span recorded one finding (R192, with P1.5); the second, R193-R223. The record
does not say how the first span's commits were made; Mark's answer is that Google Antigravity made
them ([notes_for_writing.md](notes_for_writing.md), question 11, 2026-12-08). The differences above
are then differences between two agents' habits under the same rules: Antigravity backfilled most
of its `CHANGES.md` entries in one commit and recorded one finding in its eleven milestones (P0.1,
P0.2, P1.1-P1.5, P2.1-P2.4); Claude Code wrote each entry with its milestone and recorded R193-R223.

**What the assistant did with the plan's estimates,** in the attributed span:

- *Ran the ceilings the plan's own rule asked for,* before the planned design, and let them decide:
  P6.1 and P6.3 closed at their gates, P6.2 redesigned after its gate showed the planned `throw` 8x
  slower, P5.2 and P5.3 "done, as other than planned" ([compiler_plan.md:734](../compiler_plan.md#L734),
  [:745](../compiler_plan.md#L745)), and parts of P3.3, P3.4, P4.2-P4.5 and P7.2 not built on a
  measurement ([method.md](method.md), section 14.3).
- *Recorded each contradiction against the plan's own text* as a finding that names the section:
  "The plan's §C3.1 took ..." (R200), "The plan's §F2 took ..." (R217), "P5.2's gate (§E2) took ..."
  (R214) -- 18 of R192-R223 by the count in method.md, section 14.5.
- *Rewrote the plan as it went:* each checklist row became an outcome record (PLAN:372-414),
  superseded figures were annotated in place (P1.1's row "Superseded in part by task 179", PLAN:376;
  P1.4's `symbolic-rewriter` figure marked invalid after R208), §F2 rewritten after R217, and its
  reference to Waddell and Dybvig corrected from ICFP to SAS in P5.1's commit (`b476025`;
  [bibliography.md](bibliography.md), corrections).
- *Found faults in the arc's first span:* the 1.08-1.42x regression of P1.1's global read, by the
  eighth stocktake and a bisection over eleven commits (R212, task 179); `symbolic-rewriter`
  measuring its error path since P0.2 (R208); P0.2's heap column (R206); two `unwind.js` comments
  left stale by P1.4 (R218); and task 177's wrong error, found checking P3.1 with `run_tier.js`, which
  reported `control_tests` wrong at both `576f5f8` and `a44cba9`
  ([compiler_plan_completed.md:190](../compiler_plan_completed.md#L190)).
- *Handed decisions to Mark* rather than take them: whether `map` may rest on R7RS's weaker
  guarantee ("a decision for the user", [compiler_plan.md:807-808](../compiler_plan.md#L807); he kept
  task 176's), and Phase 7, "both of its steps wait on the user"
  ([compiler_plan.md:843-844](../compiler_plan.md#L843); he set P7.1 aside and asked for P7.2).

**Failure modes seen in the arc,** beyond the plan's own beliefs: six artifacts of the arc's making
were wrong -- R206, R208 and R212 made in the first span, R219, R222 and R223 in the second -- each
caught as section 6's table and [method.md](method.md), section 14.5, record: an implausible figure
counted another way (R206), a profile (R208), the next stocktake (R212), building what a ceiling or
projection had stood for (R219, R223), and a test counting calls the answers could not show (R222).
The three made in the second span are a ceiling (R217's, for `ctak`), a design (P6.4's raw entries
reached through the global) and a projection (R220's, for `map`), each found by the same span's
next step, within about a day. Implementation beliefs
met while building were eight more (R195-R199, R203, R204, R213), one of them a wrong answer under
the tier, `(105 105)` for `(105 10)`, from two bodies' definitions sharing a JavaScript variable
(R204).

**Guardrails in the arc.** Added in the first span: the rules' commit rule and "Modern, Idiomatic
Scheme" section, and the optimizer plan entered as a living document (`6c00dcc`; section 5). Kept from
before: the Scheme-first hook and audit, under which every milestone's outcome lists its JavaScript
against an item of the rule (e.g. P5.2's `library.js` +78/-5, "the expander's notes of what it
assigns", [compiler_plan_completed.md:199](../compiler_plan_completed.md#L199)). Added in the
second: rules of measurement written as findings' consequences (R206, R212, R223), a counting test
(R222), and the plain-JavaScript translations reviewed by a second agent. No hook, skill or memory
file was added during the arc.
