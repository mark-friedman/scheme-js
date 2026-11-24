# Method: how the compiler work was planned, assessed and prioritized

Raw material for articles and papers about Scheme-JS's compiler. This file describes the *method*
of the compiler effort -- how work was chosen, measured, ranked, re-ranked and stopped -- from
2026-09-18, when the effort began, to commit `4f6d37d` on branch `compiler-investigation`
(committed 2026-10-18; this file was written 2026-11-06). Its companion,
[ai_assisted_process.md](ai_assisted_process.md), describes how the work was carried out with
Claude Code.

**How sources are cited.** A link `file:line` points into the repository at that commit. `R61` is
entry 61 of [compiler_findings.md](../compiler_findings.md) (append-only, numbers stable); "task
80" is a row of [compiler_plan.md](../compiler_plan.md) or
[compiler_plan_completed.md](../compiler_plan_completed.md) (numbers stable since 2026-09-27,
[compiler_plan.md:11-17](../compiler_plan.md#L11)). A transcript is cited as a session id prefix
and a UTC timestamp, e.g. *fde7a519, 2026-09-18T18:02Z*; the session files are under
`~/.claude/projects/-Users-mark-code-scheme-js-4*/`. Memory files are Claude Code's persistent
notes under `~/.claude/projects/-Users-mark-code-scheme-js-4/memory/`. Git dates are local time
(UTC-7); transcript times are UTC.

---

## 1. The question, and the founding analysis (R0)

**The question.** Mark's first message of the effort (*fde7a519, 2026-09-18T18:02Z*) attached
three papers from `docs/` -- Pettyjohn et al. on generalized stack inspection and Marshall's two
papers on continuations on the JVM/CLR -- and asked whether reimplementing or augmenting the
interpreter with a compiler would substantially improve runtime performance. He listed the options
he had thought of (a bytecode VM perhaps with a JIT, WebAssembly, transpiling to JavaScript), said
he was open to others, and set four constraints: keep today's JavaScript interoperability; work in
the browser and a standalone CLI; keep REPLs in both; support full-featured debuggers in both. For
method he asked for research into the Scheme, Lisp and dynamic-language compiler literature,
targeted benchmarks and instrumentation to find the bottlenecks, benchmarks of other major Schemes
"to compare our performance and our progress", and clarifying questions.

**Clarifying questions came first.** Six minutes later the assistant asked four structured
questions (*fde7a519, 2026-09-18T18:08Z*, answered 18:20Z). Mark's answers fixed the frame:
full multi-shot R7RS `call/cc`; full debugging fidelity on compiled code by default, with options
to drop to statement level or off; no specific slow workload ("No specific workload yet"); and, for
now, "just ... the analysis and a plan of attack". Two relaxations followed as queued messages
(18:21Z, 18:23Z): debugger hook points may change, and any part of the implementation may change if
the high-level constraints hold and the result is fully compliant R7RS-small. Both are recorded in
R0 ([compiler_findings.md:61-65](../compiler_findings.md#L61)) and in the memory file
`compiler-investigation.md` (lines 30-40).

**The founding measurements.** R0 answered "very likely -- the measured headroom is roughly
100-600x" ([compiler_findings.md:56-59](../compiler_findings.md#L56)), on measurements rather than
estimates:

- `fib(30)` took 6,524 ms in Scheme-JS against 10 ms in plain JavaScript (650x), ~240 ms in Gambit's
  interpreter `gsi` (27x) and 6.3 ms in Racket CS; JavaScript with every value heap-boxed took 23 ms
  and with BigInt arithmetic 28 ms ([compiler_findings.md:72-81](../compiler_findings.md#L72)). The
  boxing rows were the argument that the numeric tower was "a ~3x problem while a ~200x problem sits
  next to them" ([compiler_findings.md:83-87](../compiler_findings.md#L83)).
- A CPU profile of `fib(25)` put ~95% of time in interpretive overhead and ~2.3% in arithmetic
  ([compiler_findings.md:96-111](../compiler_findings.md#L96)).
- One operator swap, `(< n 2)` to the binary `%num<`, was worth 1.93x on its own: "This is why the
  plan starts before the compiler" ([compiler_findings.md:137-145](../compiler_findings.md#L137)).

**The first recommendation was revised within the hour.** The assistant's first written answer
(*fde7a519, 2026-09-18T18:24Z*) recommended the Gambit-JS model of Thivierge and Feeley (explicit
frame stack in a JavaScript array), and ruled out a bytecode VM (an interpreter V8 cannot optimize)
and WebAssembly (stack switching then at phase 3; a boundary crossing on every interop call). It
also ruled out the native-stack technique of the attached papers. Mark reviewed the plan in plan
mode with comments on selected passages (*fde7a519, 2026-09-18T19:06Z*) and raised in-page
debugging through source maps. The revised answer (19:10Z) turned on that: under an explicit frame
stack DevTools sees one JavaScript frame, under the native stack it sees the Scheme stack, so the
calling convention became "the pivotal decision" and a bake-off was added to settle it by
measurement. The plan was approved at 19:35Z. Mark then asked for it to be copied into `docs/`
(19:39Z), where it became `docs/compiler_strategy.md` in commit `e62530a` ("Start of compiler
work", 2026-09-18, 781 lines added to that file), and later the findings log's R0
([compiler_findings.md:42-47](../compiler_findings.md#L42)).

**R0 is kept verbatim, as beliefs.** The findings log calls it "the first set of beliefs, not a
description of what exists" ([compiler_findings.md:44-47](../compiler_findings.md#L44)); later
entries correct it in place with callouts rather than edits, for example the note that R0's own
line-number citation into `ROADMAP.md` no longer resolves
([compiler_findings.md:89-92](../compiler_findings.md#L89)) and the note that the "~3x" tower cost
did not generalize to bignums ([compiler_findings.md:153-158](../compiler_findings.md#L153)).

## 2. The staged plan and its gates

The original plan is kept as an appendix of the findings log, "because it is the plan the entries
above were measured against, not because it is the plan"
([compiler_findings.md:3007-3011](../compiler_findings.md#L3007)). It had four stages, "each
independently valuable, each gated on measurement"
([compiler_findings.md:3015-3017](../compiler_findings.md#L3015)):

| stage | content | gate |
|---|---|---|
| 0 | benchmarks beyond the numeric tower, a cross-implementation harness (Gambit, Racket), a profiling script and step counter, an R7RS conformance audit | "a reproducible table covering compute, allocation, `call/cc`, and interop, plus a written list of compliance deviations" ([:3024](../compiler_findings.md#L3037)) |
| 1 | fix the interpreter's representation, no compiler | 10-30x; "If it lands far below that, re-profile before committing to Stage 2" ([:3083-3085](../compiler_findings.md#L3096)) |
| 2a | a throwaway compiler for a subset under both calling conventions | "a written convention decision with numbers and DevTools screenshots behind it" ([:3128](../compiler_findings.md#L3141)) |
| 2b | the compiler tier | "whole test suite green under both tiers, plus a differential harness" ([:3216-3217](../compiler_findings.md#L3229)) |
| 3 | optimization: direct calls, inlining, arity specialization, unboxed fixnums, escape analysis | "Only once Stage 2 is correct and measured" ([:3221](../compiler_findings.md#L3234)) |

**What the gates did.** Stage 1 missed its gate on both measures -- 2.57x on the suite against
10-30x, and `fib(30)` at 1,650 ms against a 250-650 ms band -- and "the gate's own instruction was
followed": re-profiling found that the remaining ~55% of runtime was frame machinery an AST-walking
interpreter cannot shed ([compiler_findings.md:3100-3115](../compiler_findings.md#L3100), R4, R7,
R8). The plan's item list had been wrong about what mattered: lexical addressing, named "probably
the biggest single win", was worth at most ~1.17x, and most of the gain came from a technique not
in the plan, evaluating subexpressions that cannot capture a continuation in place (R4, R5).
Stage 3 was never run as a stage; it was "folded into 'code generation, for the first time'"
([compiler_findings.md:3010-3011](../compiler_findings.md#L3010)). Of the code-generation list that
descended from it -- `case` dispatch, direct calls, arity specialization, unboxed fixnum paths,
escape analysis -- a profile later found none of the last four among compiled code's costs (R71).

Stages 0 through 2b's first increments were all done on the first day: the memory file's section
headers date Stage 1, Stage 2a and Stage 2b increments 1 and 1b to 2026-09-18
(`compiler-investigation.md` lines 55, 81, 113), and the prototypes are in commit `e62530a`.

## 3. Deciding by bake-off

**Stage 2a** built both calling conventions from one front end
([experiments/stage2a/README.md](../../experiments/stage2a/README.md)): (A) an explicit frame stack
under a trampoline, the Gambit-JS model; (B) the native JavaScript stack, a trampoline only for
tail calls, and capture by cooperative unwinding (Pettyjohn et al., with Marshall's
distinguished-return-value variant). Both were "Deliberately *not* optimized ... so the comparison
isolates the convention". Reading the code:

- `run.js` checks each program's answer before timing it, and "a wrong answer suppresses the
  timing, because a fast wrong compiler is not a data point"
  ([experiments/stage2a/run.js:4-7](../../experiments/stage2a/run.js#L4)).
- `stack_shape.js` reduces the DevTools question to an observable one: whether the JavaScript
  stack holds one frame per live Scheme frame, since a source map "cannot invent frames that are
  not there" ([experiments/stage2a/stack_shape.js:1-12](../../experiments/stage2a/stack_shape.js#L1)).
- `summary.js` reports both conventions beside the interpreter and the reference implementations,
  median of 7 runs ([experiments/stage2a/summary.js:1-15](../../experiments/stage2a/summary.js#L1)).

The prior going in was set to neutral by R1 (continuations were relatively *less* bad than ordinary
evaluation against Racket). The outcome (R10-R14): B was faster on calls by up to 3.3x and faster
overall, 17.5x over the interpreter against A's 13.0x, giving up 1.2-1.5x on three of four
capture-heavy programs; DevTools would see 13 frames under B against 1 under A for a 12-deep
recursion; B's generated code was 4.09x larger, because every procedure needs a resumable twin
([compiler_findings.md:333-397](../compiler_findings.md#L333)). The plan's stated prior was that B
would win "if its overhead is under ~2x"; R10 records that "the measurement reversed it". The
decision is recorded as settled in the plan's *Decided* list
([compiler_plan.md:397-399](../compiler_plan.md#L397)).

**The decision was re-tested, not re-argued.** Against Gambit compiled to JavaScript, R83 found the
bake-off's prediction held: our calls 0.89x Gambit's time, continuations 2.59x. On 2026-10-14,
asked whether the design had reached a local maximum, the plan again cited R10's 3.2-3.3x for the
native stack on ordinary calls, and decided that "Continuations at native speed are not pursued"
([compiler_plan.md:246](../compiler_plan.md#L246)).

**The bake-off became a habit.** Later choices between designs were made by building the
alternative and measuring it, sometimes as an unsound prototype that bounds the gain:

- *Prototype, then keep or revert:* task 43, small exact integers as JavaScript numbers, was
  "built, then measured ... and kept or reverted", and kept once the flonum class came out faster
  overall ([compiler_plan.md:355-365](../compiler_plan.md#L355)).
- *Built on a branch, then closed:* task 68, the evaluator in Scheme (section 10).
- *Measured and not shipped:* task 95, a program's library code apart from the compiler's: 2% on
  the list class for 23 ms on every page's start (R138; [compiler_plan.md:189-191](../compiler_plan.md#L189)).
- *Ceilings by unsound switches:* task 115 (the closed world, R153), 138 and 139 (known local calls
  1.03x; a closure as one function 1.08x), 140 (resumable forms half of the tier's compiling, R167).

## 4. Measure before designing: ceilings and profiles

The plan's preamble states the order: "Before designing, a ceiling (R61) and a profile (R71)"
([compiler_plan.md:32-39](../compiler_plan.md#L32)).

**Ceilings.** R61 is the model. The plan framed the next stage as analyses over the IR, the first
target being the guard every inlined primitive runs. Measured first by emitting the fast path with
no guard (unsound, a ceiling only), the guard cost the `call` class 1.96x and `fixnum` 1.93x; an
analysis could not recover that, because a binding can change at any call. The remedy was a
runtime representation instead -- one cell per primitive name recording whether it was ever
rebound -- and the entry's consequence is the rule: the remaining costs "should be
ceiling-measured the same way before anything is designed for them"
([compiler_findings.md:2189-2210](../compiler_findings.md#L2189)). Later ceilings re-ranked whole
blocks of the plan: task 115's closed-world ceiling (R153) demoted four planned tasks, 119-122, to
"worth their smaller code only" ([compiler_plan.md:250](../compiler_plan.md#L250);
[compiler_plan.md:307-310](../compiler_plan.md#L307)).

**A ceiling is not a forecast.** R148 records that the ceiling measured for an evaluator in Scheme
(1.27-1.31x the JavaScript evaluator's time) did not predict the real evaluator's first version,
2.0-2.5x and then 7-8x, for reasons the ceiling's smaller loop never met
([compiler_findings.md:3952-3969](../compiler_findings.md#L3952)).

**Profiles find candidates; A/B measurements decide.** R19 is where the rule was written. A profile
taken at 9 ms of wall time, where the sampling profiler's own overhead was 66% of samples,
suggested a direct self-call for `fib`; built and measured, it was 7% slower and was removed "with
the reason recorded at the site so it is not tried again". The rule: "profile to find candidates,
A/B to decide", and distrust a profile whose own overhead is a large fraction of the run
([compiler_findings.md:480-494](../compiler_findings.md#L480)). R71 is the rule applied: a profile
of fourteen canonical programs found none of the plan's last four code-generation items among the
costs, and the list was re-ranked from the profile, "the three items with no evidence ... moved to
the bottom until a profile shows them" ([compiler_findings.md:2322-2338](../compiler_findings.md#L2322)).

**The failure the rule was written against.** The findings log names it in its own preamble: R4
and R8 "both ... failed the same way, by reasoning about which structures *looked* expensive
instead of measuring, and by comparing numbers taken at one benchmark size against a target set at
another" ([compiler_findings.md:32-35](../compiler_findings.md#L32)). R19 calls itself "the third
time in this log" ([compiler_findings.md:491-493](../compiler_findings.md#L491)). R8's consequence
is mechanical: sizes are recorded with every result and comparisons across sizes are refused
([compiler_findings.md:316-321](../compiler_findings.md#L316)).

**Counting before ranking.** Some rankings were tested by counting occurrences in real code rather
than by timing. Task 37(b), an escape fast path, had been ranked first on a microbenchmark where an
escape costs several times a jump. Counted, 56 of the corpus's 77 `call/cc` uses escape from a
callback the proposed scope did not cover, and captures in 129 programs were rare; 37 and 38 moved
down "without the evidence to rank it higher" (R111; [compiler_plan.md:118-120](../compiler_plan.md#L118)).
Task 88 was "Measured before building" by counting the boxes programs make outside the kernels, and
moved down ([compiler_plan.md:173-175](../compiler_plan.md#L173); its row,
[compiler_plan.md:304](../compiler_plan.md#L304); commit `1deb622`).

## 5. What was measured: from eight microbenchmarks to four program sets

**The first suite was overfitted, and a question from Mark exposed it.** On the first evening Mark
asked how we knew the benchmarks were the right ones (*fde7a519, 2026-09-18T23:37Z*). R20 answered
with a measurement: the eight microbenchmarks exercised 16 distinct callables against 136 in the
repository's own Scheme test files; 98.0% of their primitive calls hit a primitive the compiler
inlined, against 34.2%; the tier's ~12x fell to 1.39x per file. "Every optimization since Stage 0
was chosen by measuring against eight microbenchmarks that *I* wrote in Stage 0, so the suite and
the optimizations were fitted to each other" ([compiler_findings.md:498-519](../compiler_findings.md#L498)).
Mark cautioned in return against over-weighting the test files, "code for a particular purpose
which might not generalize", and asked that new benchmarks also be run against the other Schemes
(*fde7a519, 2026-09-19T00:02Z*).

**Cross-implementation runs as a validity check.** R23 states the distinction that came out of
this: the microbenchmarks were accurate about *where we stand* against Gambit (7-14x against 13.8x
on real code) and unrepresentative of *which optimizations help*. "If a program is relatively
expensive for us *and* for Gambit and Racket, the benchmark is measuring something intrinsic to the
program" ([compiler_findings.md:553-574](../compiler_findings.md#L553)). The canonical programs were
then vendored from `ecraven/r7rs-benchmarks` rather than transcribed from a paper's tables, after
the count of Thivierge and Feeley's programs had been misread once (R22), and their first run found
four R7RS conformance gaps (R25).

**Two gates for code generation.** Mark proposed the second as a queued message during task 23:
some code-generation decisions might help "relatively small use cases that don't show up on larger
scale benchmarks" (*fde7a519, 2026-09-24T23:10Z*; memory
`targeted-benchmarks.md`). The plan's rule: the canonical suite "decides whether a change ships --
it must improve a workload class and regress none", while `benchmarks/run_codegen.js` times the
construct "in the shapes that decide its cost, in both tiers", because `case` dispatch got 20-30x
faster compiled and worse interpreted "without moving a class"
([compiler_plan.md:32-37](../compiler_plan.md#L32)). Reading
[benchmarks/run_codegen.js](../../benchmarks/run_codegen.js): 17 groups at HEAD (`case`,
`arithmetic`, `division`, `characters`, `records`, `nested loops`, `optional`, `vectors`,
`tail-calls`, `calls`, `closures`, `javascript-calls`, `output`, `recursion`, `self-loops`,
`deep-recursion`, `captures`); each workload is a loop around one call with its argument read from
a global so nothing folds; the baseline loop around a procedure returning 1 is subtracted; each
figure is the best of `--runs` (default 5) after a warm-up of a tenth of the count; the interpreter
runs a twentieth of the calls; a procedure the compiled tier declines aborts the run rather than
timing the interpreter under the compiled tier's name
([run_codegen.js:495-504](../../benchmarks/run_codegen.js#L495)); the header's instruction is to
"Add a group when a code-generation decision is made, beside its entry in
`docs/compiler_plan.md`" ([run_codegen.js:27-29](../../benchmarks/run_codegen.js#L27)).

**More than kernels, for decisions about compiling.** The canonical programs are kernels, and on
the tier's policy "they pointed the wrong way" (task 80). R94 found that compiling was most of a
short program's run -- `scheme` spent 355 of 380 ms in the tier's hooks
([compiler_findings.md:2755-2763](../compiler_findings.md#L2755)) -- a cost the canonical harness,
which compiles before the clock, cannot see. Mark, asked to choose a policy, first asked which
benchmarks the variants were assessed on (AskUserQuestion answer, *b7ef4476, 2026-10-02T19:08Z*),
then said the decision deserved "a more realistic set of benchmarks" and asked whether other tasks
should use one too (*b7ef4476, 2026-10-02T19:22Z*). The result is
[benchmarks/run_tier.js](../../benchmarks/run_tier.js) and the plan's rule that `--set all` "decides
anything about what compiling costs or when the tier compiles", and that a port of JavaScript to
Scheme is measured on the test-file and corpus sets as well
([compiler_plan.md:41-53](../compiler_plan.md#L41); decided by the user,
[compiler_plan.md:491-492](../compiler_plan.md#L491)). Reading the code: four sets -- `canonical`,
`tests` (the repository's Scheme test files run as scripts), `corpus` (other people's libraries'
test programs, fetched from a pinned manifest) and `page` (three synthetic programs in a page's
shapes, `benchmarks/tier_programs/`) ([run_tier.js:15-31](../../benchmarks/run_tier.js#L15)); each
program runs once from start to end in a fresh interpreter set up as a page sets one up; the time
in the tier's three hooks is reported as compiling; policies are interleaved, "each round starting
at the next", so that machine noise falls on them alike, and naming one policy twice measures the
noise ([run_tier.js:69-73](../../benchmarks/run_tier.js#L69); the rotation at
[run_tier.js:455-461](../../benchmarks/run_tier.js#L455)); a run that reads a shipped library from
source because its table is stale, or in which the compiler fails, stops the measurement
([run_tier.js:408-415](../../benchmarks/run_tier.js#L408)); a run is wrong where its output with
the tier differs from its output without ([run_tier.js:468-473](../../benchmarks/run_tier.js#L468)).

**Two copies side by side.** Before-and-after comparisons are made from two copies of the
repository alike but for the change, "never a copy against the repository itself"
([compiler_plan.md:37-39](../compiler_plan.md#L37)). R142 is why: `fibc`, which no changed procedure
reached, ran a fifth slower from the repository than from an identical copy in a scratch directory,
and the cause was not found ([compiler_findings.md:3841-3856](../compiler_findings.md#L3841)).
A related rule, from R120: a code-generation comparison must run in a process that has run other
code first (memory `compiler-investigation.md` line 898).

**Programs as correctness tests.** Every canonical program checks its answer, and R53 found those
41 checks had been outside `npm test` while three compiler bugs escaped 2,344 unit tests through
the gap; they were moved in, 82 assertions in 8.2 s
([compiler_findings.md:1975-1995](../compiler_findings.md#L1975)). The first assessment generalized
this into a differential fuzzer across the tiers (section 8), task 31: 120 fixed seeds in
`npm test`, and its first 5,000 programs found an operand-order bug which, as R81's title puts it, "six
thousand tests did not notice" ([compiler_plan_completed.md:44](../compiler_plan_completed.md#L44);
[compiler_findings.md:2517](../compiler_findings.md#L2517)).

**Stocktakes.** Three full cross-implementation runs -- 2026-10-12, 10-16 and 10-17 -- measured the
canonical suite (and, from 10-14, the compiler itself as a program, `sjscompiler`, task 113) under
every Scheme-JS configuration and every other installed Scheme
([compiler_plan.md:242](../compiler_plan.md#L242), [:272](../compiler_plan.md#L272),
[:284](../compiler_plan.md#L284)). Mark asked for the first as "a good time to take stock"
(*b7ef4476, 2026-10-12T19:11Z*), asked that "all the raw measurements are captured and stored"
(queued, 2026-10-12T20:12Z), and asked for a skill so that later stocktakes could be repeated
(2026-10-14T17:58Z), which is `.claude/skills/r7rs-stocktake/` (section 5 of
[ai_assisted_process.md](ai_assisted_process.md)). Every run's records are under
`benchmarks/results/` from 2026-10-12 on (22 entries at HEAD). Before that, the append-only history
Stage 0 set up, `benchmarks/history.json`, holds two snapshots, both of 2026-09-18, and was last
changed on 2026-09-19; the figures of the weeks between survive as numbers quoted in documents.
The stocktakes changed the harness as well as the plan: 132 found that the harness had run every canonical program *open*, so "every figure of ours ... before
2026-10-15 is of open programs" ([compiler_plan_completed.md:127](../compiler_plan_completed.md#L127);
[compiler_plan.md:325](../compiler_plan.md#L325)), and R166 found a 2.6x "tier penalty" on
`compiler` to be a comparison of different iteration counts.

**The instruments were themselves a main source of falsified beliefs.** At least two dozen of the
167 findings record a measurement or test instrument that said more than it checked, among them:
R8 (sizes compared across benchmarks), R19 (profiler overhead), R20-R21 (overfitted suite; a
"macro-benchmark" that reported one file), R24 (three harness bugs "each of which would have
produced a confidently wrong number"), R27, R28 (benchmarks pointed at an entry point without the
soundness guard), R53, R70, R79 and R85 ("982 of 982" counted three failures as passes), R102 and
R116 (audits that assumed rather than probed), R122 ("994 of 994" was a rewritten subset), R124 and
R126 (tests "as a page does" that did not), R125, R127, R130, R133, R135, R136 (the harness did not
run a program as a user's runs), R142, R157 and R166. R24's consequence is the method's shortest
statement: "A benchmark that produces a number is not a benchmark that produced the right number"
([compiler_findings.md:590-591](../compiler_findings.md#L590)).

## 6. The findings log: only what turned out to be false

**What it is.** "An append-only record of **what we believed that turned out to be false**, and
the measurement that proved it" -- not a history (that is `CHANGES.md`) and not the design
([compiler_findings.md:9-18](../compiler_findings.md#L9)). An entry is added "whenever a
measurement contradicts something written in the design doc, a gate is missed, or a technique is
used that the plan did not anticipate"; otherwise it belongs in `CHANGES.md`
([compiler_findings.md:20-26](../compiler_findings.md#L20)). Entries are never edited away; a
superseded passage gets a callout pointing at the entry that superseded it
([compiler_findings.md:28-30](../compiler_findings.md#L28)), as R29 does for R39
([compiler_findings.md:724-730](../compiler_findings.md#L724)).

**Why it exists.** Mark asked for it on the first day: a plan document that would "record the
places where you've adjusted the plan based on measurements" or where initial assumptions proved
wrong, "a living doc that records new data and new decisions", keeping the old data and plans
beside them (*fde7a519, 2026-09-18T20:57Z*). It began as the "revision log" inside
`compiler_strategy.md`; on 2026-09-22 that file was split by lifetime (section 7) and the log kept
its R-numbers ([CHANGES.md:5967-5972](../../CHANGES.md#L5967)). The log's own justification: the
corrected document alone would not have shown that R4 and R8 failed the same way
([compiler_findings.md:32-35](../compiler_findings.md#L32)).

**Size and shape at HEAD.** 4,288 lines; R0, R0a and 167 numbered entries, R1-R167. Because entries
are appended at the end of the file and the staged plan was made an appendix when the log was split,
R1-R108 precede the appendix and R109-R167 follow it
([compiler_findings.md:3007](../compiler_findings.md#L3007), [:3227](../compiler_findings.md#L3240)).
Every entry since R109 states the belief first ("Believed since ...", e.g. R148, R152, R157). The
2026-09-26 assessment counted "Sixteen of the last sixteen entries record a belief that was wrong
and how it was found" ([compiler_assessment_2026-09-26.md:392-394](../compiler_assessment_2026-09-26.md#L392)).

**Representative entries.**

| entry | belief | what the measurement showed |
|---|---|---|
| R4 | Stage 1 would gain 10-30x; lexical addressing the biggest win | 2.57x; lexical addressing worth ~1.17x at most |
| R10 | B wins only if its overhead is under ~2x | B faster on calls and overall |
| R20 | the microbenchmarks measure what optimizations help | 98% of their primitive calls inlined, 34% in real code; 12x became 1.39x |
| R28 | every published tier speedup | taken in an unsound configuration; the sound one compiled 0 of 41 programs |
| R29 → R39 | the tier is a control-flow optimizer | it looked like one because no hot loop could compile; `letrec` as a core form took fixnum from 1.01x to 11.95x |
| R45 | the tier is weak on symbolic code | the standard library was interpreted |
| R56 | writing it in JavaScript now and porting later is free | nothing written in JavaScript was ever ported |
| R61 | the first code-generation target is an IR analysis | it was a runtime representation |
| R111 | an escape fast path is worth ranking first | captures are rare; 9 of 77 in its scope |
| R142 | the code alone decides a figure | a copy of the repository ran `fibc` a fifth faster |
| R153 | a closed world's gain is on the call path | it is the primitive guards (1.16x); calls 1.00-1.03x |
| R162 | small-integer kernels need type and range inference | they needed a cheaper test, `(x \| 0) === x` |
| R167 | resumable forms cost only code size | under the tier, generating them is half of compiling |

## 7. The plan document and its rules

**Why it exists.** After a context compaction on 2026-09-21, asked "what's next", the assistant
improvised from `ROADMAP.md` instead of continuing the plan, then improvised differently a turn
later; recovering the plan from the transcript showed it had been intact
([CHANGES.md:5915-5922](../../CHANGES.md#L5915)). Mark noticed the change of course (*fde7a519,
2026-09-21T23:46Z*), said "we have gotten off the rails a bit since the compaction", and proposed
"an explicit, living document that records the plan's tasks, their order, and their dependencies"
(*fde7a519, 2026-09-22T22:10Z*). He named it `compiler_plan.md` and asked for an ordered list with
check marks rather than "Now / Later / Done" (*fde7a519, 2026-09-22T23:00Z*). The walkthrough
measured why the old documents had failed at ranking: `compiler_strategy.md` was 2,388 lines with
its plan at line 2057; `ROADMAP.md` had "two items both labelled '1st,' nine lines apart in one
table" ([CHANGES.md:5939-5949](../../CHANGES.md#L5939)) -- at commit `01ef22e` those rows are
`ROADMAP.md` lines 883 and 892 of 1,008. The new plan was "90 lines, deliberately"
([CHANGES.md:5963](../../CHANGES.md#L5963)); its first committed version, in `c68680f`, has 82.

**The rules, each with the reason the plan gives.**

| rule | reason given |
|---|---|
| The plan is the only place that ranks compiler work ([compiler_plan.md:3-6](../compiler_plan.md#L3)) | not stated there; the 2026-09-22 walkthrough found rankings buried in `compiler_strategy.md` and doubled in `ROADMAP.md` ([CHANGES.md:5939-5949](../../CHANGES.md#L5939)) |
| Read it before starting a task, update it when finishing one ([:8-9](../compiler_plan.md#L8)) | "A plan nobody reads is how the last one rotted." |
| A task's number never changes once cited; row order is the suggested order; `Depends on` is binding and names a task ([:11-17](../compiler_plan.md#L11)) | `CHANGES.md` and the findings are append-only and cite tasks by number |
| Each row cites the finding that puts it where it is: the *Evidence* column ([:19-21](../compiler_plan.md#L19)) | "a rank you cannot argue with is a rank nobody checks"; a reorder can be "answered with a measurement instead of an opinion" |
| Links run one way: the plan points at the findings, never the reverse ([:21-23](../compiler_plan.md#L21)) | a back-link from an append-only log "would have to be edited every time priorities move" |
| *Completed* keeps the fifteen most recent; `compiler_plan_completed.md` keeps all ([:25-30](../compiler_plan.md#L25)) | the file is read in full at every task, and "an unbounded list of ✅ is exactly how the last plan buried its own next step at line 883 of 1,003" |
| Code-generation decisions are measured twice ([:32-39](../compiler_plan.md#L32)) | the canonical suite is blind to a construct its programs do not run hot |
| Decisions about compiling, and ports, are measured on more than kernels ([:41-53](../compiler_plan.md#L41)) | on the tier's policy the kernels "pointed the wrong way" (80) |
| New code is Scheme; a task's outcome names the JavaScript it could not avoid ([:55-62](../compiler_plan.md#L55)) | "that ordering never produced a port (R56)" |

The bounded *Completed* section and its separate file came from Mark: he recalled that the section
was kept small "to help ensure adherence to the plan between session compactions", said it was
mostly for human readers, and proposed a second file holding every completion with the plan keeping
the fifteen most recent (*fde7a519, 2026-09-23T22:53Z*). The same rules are in the project's
instruction file ([CLAUDE.md:60](../../CLAUDE.md#L60), [:76](../../CLAUDE.md#L77)) with a table of
document lifetimes ([CLAUDE.md:62-76](../../CLAUDE.md#L62)).

**Re-ranking is recorded where it happens.** The *Live* section opens with dated notes, 77 at
HEAD, each saying what moved and why ([compiler_plan.md:66-296](../compiler_plan.md#L66)). The
reorder of 2026-09-29 wrote down ranking criteria, heaviest first: never extend JavaScript that is
to become Scheme; correctness and user-visible gaps keep their places; "Evidence before guesses";
small ports first; the reader and expander after; the evaluator last, gated on speed
([compiler_plan.md:81-89](../compiler_plan.md#L81)). Reorders cite the finding that caused them --
R93 for 71 ahead of 74 ([:110-112](../compiler_plan.md#L110)), R111 for 37 and 38 moving down
([:118-120](../compiler_plan.md#L118)), R153 for 119-124 ([:250](../compiler_plan.md#L250)).

**Decided, so not open.** 23 decisions are listed so they are not reopened, most with the
alternatives they rejected ([compiler_plan.md:337-504](../compiler_plan.md#L337)): for example the
closed-world rule, chosen after a stocktake ([:339-346](../compiler_plan.md#L339)); small exact
integers as JavaScript numbers, chosen over boxing every inexact and over keeping `BigInt`
([:355-365](../compiler_plan.md#L355)); a procedural macro's procedure running where the macro is
defined, chosen over a fixed fresh `(scheme base)` and over R6RS phases
([:367-374](../compiler_plan.md#L367)); the library system's bootstrap, chosen among three
([:467-475](../compiler_plan.md#L467)).

**What the rules cost.** The plan grew from 82 lines (commit `c68680f`) to 504 lines and 79,600
bytes at HEAD; its longest table row is 3,965 characters ([compiler_plan.md:306](../compiler_plan.md#L306)),
and one row had grown to 9,700 characters before its stages were moved out
([compiler_plan.md:226](../compiler_plan.md#L226)). It changed in 207 of the 271 commits since
2026-09-18. Asked whether its size had become a problem (*b7ef4476, 2026-10-14T23:48Z*), the
assistant answered that it read the 428-line file in full without difficulty, but that the dated
notes "grow without limit" and are "the pattern that once buried the plan's next step"
(*b7ef4476, 2026-10-14T23:50Z*). The append-only completed file was itself overwritten: ten commits
between 2026-09-24 and 2026-09-27 each rewrote it whole with a single row; when the loss was noticed
it held ten rows where 41 belonged, and it was rebuilt from git history on 2026-10-01 ([CHANGES.md:9034-9063](../../CHANGES.md#L9034)).

## 8. Assessments as step-backs

**2026-09-26: an outside assessment.** Twenty-seven tasks in, Mark asked for a step back -- "Is the
design the right overall design? ... Is the implementation plan the right plan?" -- in a separate
session (*f72bbe47, 2026-09-26T18:56Z*), which ran on a different model (`claude-fable-5-1`, per
the session's records; Mark called it "another AI mode (Fable)", *fde7a519, 2026-09-26T21:50Z*).
The document, [compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md), declares
itself "A point-in-time review, not a plan: it ranks nothing on its own authority"
([:4-5](../compiler_assessment_2026-09-26.md#L4)). Mark's answers to its questions became "Six facts
the user supplied" ([:15-28](../compiler_assessment_2026-09-26.md#L15)): the tier's first user is
Scheme-JS itself, then public benchmark numbers for an announcement; there are no outside users;
the Chrome extension is not a goal and source maps are meant to obviate it (*f72bbe47,
2026-09-26T20:17Z*). Its verdict: the design right, the approach "unusually well run", the plan
"ordered for the benchmark suite's per-class numbers rather than for the tier's first user"
([:32-38](../compiler_assessment_2026-09-26.md#L32)); "Twenty-seven tasks in, every speedup is a
benchmark number" ([:42-44](../compiler_assessment_2026-09-26.md#L42)).

The assessment was then checked by the main session before anything was taken. Asked what it
thought (*fde7a519, 2026-09-26T21:50Z*), the assistant agreed with the three main points, ran
probes, and found the assessment had *understated* one problem -- a two-boundary capture it called
unreachable failed in the browser's shipped configuration with no user code compiled -- and was
wrong about another: its escape-based design for exception handling was wrong for
`with-exception-handler`, `raise-continuable`, `guard`'s re-raise and `dynamic-wind`
(*fde7a519, 2026-09-26T21:52Z*). The plan records both what was taken (28-35 to reach the first
user, correctness and coverage first; 36-39 for showing it) and what was not
([compiler_plan.md:68-75](../compiler_plan.md#L68)), and three decisions entered *Decided*: the tier's
first user ([:375-379](../compiler_plan.md#L375)), a refused capture is not acceptable in a shipped
tier ([:380-384](../compiler_plan.md#L380)), the extension is not a goal and strict CSP degrades
gracefully ([:385-396](../compiler_plan.md#L385)). Its proposed fuzzer became task 31 and its
compliance suites in `npm test` task 29 ([compiler_plan_completed.md:42-44](../compiler_plan_completed.md#L42)).

**2026-10-14: a conversation, not a document.** After the stocktake with `sjscompiler`, Mark asked
where the project stood and whether it might be "at or near a local maximum" that larger
algorithmic changes could escape (*b7ef4476, 2026-10-14T22:44Z*), then questioned each of the
"deliberate" choices the assistant listed -- including whether every global must stay redefinable
and what other Schemes do (*b7ef4476, 2026-10-14T23:20Z*). The outcome is the plan note "a
different hill, decided with the user": the closed-world rule and twelve tasks, 114-125, ordered
with a ceiling and a profile first ([compiler_plan.md:246](../compiler_plan.md#L246);
[:339-346](../compiler_plan.md#L339)).

**2026-10-18: a second written assessment.** After the third stocktake Mark asked whether the
compiler, evaluator and interpreter were at or near a new local maximum and for approaches "based
on ideas or research that we haven't considered before" (*b7ef4476, 2026-10-18T05:35Z*). The answer,
[compiler_assessment_2026-10-18.md](../compiler_assessment_2026-10-18.md): within its design the code
generator is nearly at a local maximum -- what is left of the closed world's ceiling is 1.1-1.4x and
partly unsound, every other lever measured is small, and Chez is 3-11x faster where the ceiling is
spent ([:29-52](../compiler_assessment_2026-10-18.md#L29)). It surveyed seven approaches (A-G),
from known local calls to a WebAssembly backend, citing the literature
([:61-110](../compiler_assessment_2026-10-18.md#L61)), and proposed an order
([:112-121](../compiler_assessment_2026-10-18.md#L121)). Mark took the order without the WebAssembly
backend and skipped 137's remedy (*b7ef4476, 2026-10-18T17:05Z*; [compiler_plan.md:286](../compiler_plan.md#L286)).
Within the same day the two ceilings it proposed were measured (138: 1.03x, not built; 139: 1.08x,
becoming 142) and 140 found that the evaluator is 2-16% of a first run, which left task 125 "no case
in ordinary runs" ([compiler_plan.md:294-296](../compiler_plan.md#L294)).

**Stocktakes as the measurement half of a step-back.** Each stocktake added tasks: the first, 112
([:242](../compiler_plan.md#L242)); the second, 133 and 134 ([:272](../compiler_plan.md#L272)); the
third fed the assessment above.

## 9. Decisions made with Mark

**How decisions are recorded.** Phrases such as "decided with the user", "chosen with the user" or
"by the user" occur on 48 lines of `compiler_plan.md`, 25 of `compiler_plan_completed.md` and 4 of
the findings log (a `grep` count; a line can hold more than one). Of the plan's 23 *Decided* entries,
17 mention the user. In the transcripts the assistant asked 87 structured questions in 64
`AskUserQuestion` calls; 60 of the calls offered an option marked "(Recommended)". Mark answered 25
calls by choosing a recommended option, 26 with another option or his own text, dismissed 9 (usually
to ask a question first), refused 3 and answered 1 by a message (counted from the tool results).

**Examples, by kind.**

| kind | decision | source |
|---|---|---|
| goals and constraints | the four constraints; full multi-shot `call/cc`; full-fidelity debugging by default | *fde7a519, 2026-09-18T18:02Z, 18:20Z* |
| goals and constraints | the tier's first user is Scheme-JS itself; the extension is not a goal | *f72bbe47, 2026-09-26T20:17Z*; [compiler_plan.md:375-390](../compiler_plan.md#L375) |
| language of the system | the compiler, then the whole system, in Scheme | section 11 |
| measurement | targeted construct benchmarks; a broader set for the tier's policy; raw records kept | *fde7a519, 2026-09-24T23:10Z*; *b7ef4476, 2026-10-02T19:22Z*; *b7ef4476, 2026-10-12T20:12Z* |
| design between alternatives | the evaluator calls the system's Scheme directly (74); every Scheme procedure called the same way from JavaScript (72); integral JavaScript results arrive exact (47) | [compiler_plan.md:400-424](../compiler_plan.md#L400) |
| prototypes | 43 kept after Mark asked for more work on the flonum slowdown | *b7ef4476, 2026-10-05T23:10Z*; [compiler_plan.md:355-365](../compiler_plan.md#L355) |
| order | correctness gaps first (2026-10-04); 124, then 116's libraries, then 135, then 134 (2026-10-17) | [compiler_plan.md:122-125](../compiler_plan.md#L122), [:276](../compiler_plan.md#L276) |
| scope | 41 not urgent, page load acceptable for now | [compiler_plan.md:306](../compiler_plan.md#L306); *b7ef4476, 2026-10-07T21:39Z* |
| stopping | 68 closed; 95 not shipped; 137's remedy skipped | section 10 |

**What the records show about how decisions were reached.** Most decisions followed the same
sequence: the assistant measured, set out options with a recommendation, and Mark chose, often after
asking what an option meant or what it cost. Several turns changed direction because Mark asked a
question rather than chose an option. Asked to choose a tier policy, he asked which benchmarks it
rested on and widened them (task 80). Asking why `lowering.js` called the compiler through `call`
(*fde7a519, 2026-09-29T23:20Z*; *f710fb1d, 2026-09-30T17:33Z*) found a user-visible interop defect
and reordered the plan ([compiler_plan.md:91-101](../compiler_plan.md#L91)). Asking "Do we know
whether or not compiled Scheme is fast enough for task 68?" led to the ceiling first, then records
inline first (*b7ef4476, 2026-10-10T19:39Z, 19:41Z, 21:52Z*). R22 records two documentation errors
"both found by being asked a direct question" ([compiler_findings.md:535](../compiler_findings.md#L535)).
Mark also corrected the assistant's own proposals: when the measurements of lambda lifting changed
its course, he noted he had asked for it only because the assistant had suggested it (*fde7a519,
2026-09-21T18:19Z*).

## 10. Stopped, reversed and declined lines

**Task 68, the evaluator in Scheme -- built, then closed.** The evaluator was to be ported last,
"gated on speed" ([compiler_plan.md:89](../compiler_plan.md#L89)). Its ceiling was measured first
(1.8x, then 1.3x after task 109; [compiler_plan.md:236](../compiler_plan.md#L236)). Mark suggested a
worktree "in case it goes bad" (*b7ef4476, 2026-10-10T22:54Z*), and it was built on the branch now
named `evaluator-in-scheme-investigation`. It ran every suite as the default interpreter and reached
1.06-1.23x the JavaScript evaluator's time, but cost about 860 KB of generated code against the
JavaScript evaluator's 130 KB of source, sat near V8's optimization limits, and needed a bootstrap of
its own ([compiler_plan_completed.md:113](../compiler_plan_completed.md#L113)). Mark dismissed the
assistant's question about proceeding with the bootstrap (*b7ef4476, 2026-10-11T18:16Z*), asked
whether keeping the JavaScript evaluator for bootstrap had a downside (18:35Z), observed that there
was "not a big gain" for the complexity and cost (18:46Z), and on agreement stopped it (18:56Z). What
it found was moved to the main branch -- tasks 110 and 111, findings R148-R151 -- and the branch is
kept unmerged, 9 commits ahead ([compiler_plan.md:238](../compiler_plan.md#L238); memory
`task-68-worktree.md`).

**Ports decided against.** Task 61 (string, list, vector and other primitives into Scheme): written over
only four primitive operations, compiled Scheme made `string-append` 66x slower and `substring` 22x, so
"a primitive stays JavaScript" (R113; [compiler_plan.md:445-463](../compiler_plan.md#L445)); Mark had
questioned the value of porting primitives further (queued, *b7ef4476, 2026-10-04T03:03Z*). Task 65,
the numeric tower's dispatch, likewise, since dispatch was at most ~15% of the bignum programs
(R119). Two analysis tools stayed JavaScript, "decided with the user" (R128).

**Measured and not done.** 37(b), the escape fast path (R111); 95 (R138); 54(d), a known callee
entered past the arity test, 5-9% ([compiler_plan.md:234](../compiler_plan.md#L234)); 138, known
local calls at 1.03x ([compiler_plan_completed.md:135](../compiler_plan_completed.md#L135)); 58,
"measured and closed" ([compiler_plan.md:208](../compiler_plan.md#L208)); and four closed-world
tasks, 119-122, demoted to code size by R153 and R154.

**Reversals.** Compiling `call/cc` was built and left off by default because it slowed
`btsearch` and `ctak` (R49; the row "`call/cc` as a compiled call site" of `ROADMAP.md` at commit
`01ef22e`), then switched on in 37(a) once frames re-entered more than saved could fall back to closures
([compiler_plan_completed.md:105](../compiler_plan_completed.md#L105)). Stage 2b's "real IR" was
walked back by R16 and then noted as "back on the table" by R29/R30
([compiler_findings.md:3181-3187](../compiler_findings.md#L3181)). R29's "control-flow optimizer"
conclusion was overturned by R39 within a day. Strings crossing into JavaScript as their characters
was decided "on no user experience, to be revisited with some" (59, [compiler_plan.md:305](../compiler_plan.md#L305)).

**Declined or waiting.** CI for this branch (32, decided 2026-09-27: tests run by hand until the
merge; [compiler_plan.md:313](../compiler_plan.md#L313)); the Chrome extension and the
`debugger-take-3` branch (decided 2026-09-26 and 2026-10-04; [compiler_plan.md:385-390](../compiler_plan.md#L385));
a WebAssembly backend until stack switching ships unflagged ([compiler_plan.md:284](../compiler_plan.md#L284));
a faster evaluator (125) and a raw-double entry (88) until a program outside the kernels needs them.

## 11. Scheme first, and how it was enforced

**How the rule formed.** Mark raised the question on the second day: the compiler was being written
in JavaScript, Scheme was an option, and he was "willing to pay the cost" of a rewrite (*fde7a519,
2026-09-19T21:36Z*). On 2026-09-21 he favoured moving it to Scheme "sooner rather than later", so
that the compiler would become good enough to compile a performant compiler (*fde7a519,
2026-09-21T17:30Z*). The assistant's recommendation that day was to keep code generation in
JavaScript for fast iteration and port in order of provability ([CHANGES.md:5924-5931](../../CHANGES.md#L5924)).
Over the next three increments roughly 900 lines of JavaScript went into the compiler, each
justified as not porting "a moving target" -- R56: "The argument was sound every time it was made
and the port receded every time" ([compiler_findings.md:2069-2087](../compiler_findings.md#L2069)).
On 2026-09-23 Mark asked to "prioritize writing as much of the compiler code in Scheme initially",
building missing capabilities such as hash tables as Scheme over minimal JavaScript (*fde7a519,
2026-09-23T18:20Z*), and the plan recorded "New compiler code starts in Scheme"
([compiler_plan.md:499-504](../compiler_plan.md#L499)).

**Broken while written down.** On 2026-09-29 Mark found mostly new JavaScript in recent commits
(*fde7a519, 2026-09-29T20:55Z*) and widened the rule to the whole system, for dogfooding, for the
compiler as its own benchmark, and so that the system shows Scheme at its best
([compiler_plan.md:431-444](../compiler_plan.md#L431)). An audit that day "found about a third of
the JavaScript it added belonged in Scheme" ([compiler_plan.md:440-443](../compiler_plan.md#L440));
the memory file names tasks 34, 49 and 37 and the cause: "extending the open JavaScript file was
easiest" (`scheme-first-for-new-code.md`). The next day Mark asked whether something needed to change
to reinforce the preference (*f710fb1d, 2026-09-30T19:30Z*), then "Do we need a hook, perhaps?"
(19:32Z). The answer, per the memory file, was "enforcement at the moment of decision, not more
text": commit `55a4e7d` (2026-09-30) put the rule in one place, added a hook and added a count.

**The rule.** [CLAUDE.md:10-19](../../CLAUDE.md#L10) (a symlink to `.agent/rules/rules.md`, as is
`AGENTS.md`) lists what may be JavaScript -- the evaluator "for now", value representations and the
primitives over them, `runtime.js`, code generation and the save-and-resume protocol, and the cores
of libraries needing a JavaScript feature -- and requires, before adding a function to a `.js` file
under `src/`, naming the item that requires it. It also requires idiomatic Scheme "written from the
intent", general helpers as full SRFIs, Scheme tests for Scheme code, and a list of added JavaScript
in each task's outcome. The idiom and SRFI items trace to Mark's queued notes on 2026-09-24
(*fde7a519, 19:32Z* on transliteration; *19:52Z* on a `util.scm` of helpers most SRFIs define).

**The hook, read from its code.** [.claude/hooks/scheme_first.sh](../../.claude/hooks/scheme_first.sh),
registered as a `PreToolUse` hook on `Edit|Write|MultiEdit` in
[.claude/settings.json](../../.claude/settings.json). It needs `jq` and turns itself off with a
message if `jq` is missing; it acts only on paths matching `*/src/*.js` or `*/src/*.mjs` that are not
generated (first line "Auto-generated"); it counts function definitions in the new text minus the
old with four regular expressions (declarations, bound functions and arrows, object entries, methods);
if the count rose it reads the "What may be JavaScript" item from the rules file, so the two cannot
drift, and returns it as additional context asking the agent to name the item or write Scheme. It
never blocks: "a block would only make the edit be retried". It is written in shell because
"a hook that ran on the system being edited would fail exactly when its runtime is being worked on".
Its limits, from the code and the transcripts: files written through Bash are not seen (the memory
file says so); a definition whose parameters span lines is missed; an edit that replaces one function
with another adds nothing to the count; and any path containing `/src/` qualifies, so it fired once
on a scratch file outside the repository. In the transcripts it fired 42 times, on 31 distinct paths
(section 5 of [ai_assisted_process.md](ai_assisted_process.md)).

**The count, read from its code.** `npm run audit:languages -- <base>` runs
[scripts/language_balance.scm](../../scripts/language_balance.scm), itself Scheme: `git diff --numstat
--no-renames <base> -- src` plus untracked files under `src/`, classified by extension (`.scm`/`.sld`
against `.js`/`.mjs`), with generated files excluded by their first line, and a list of every
JavaScript file with lines added. Run against `e62530a` for this document: Scheme 20,281 lines added
and 279 removed; JavaScript 14,190 added and 8,572 removed. Counting files at points in history
(generated files excluded) shows the effect on the compiler directory:

| date | `src/compiler` JS | `src/compiler` Scheme | `src/` JS | `src/` Scheme |
|---|---|---|---|---|
| 2026-09-18 (`e62530a`) | -- | -- | 19,434 | 2,384 |
| 2026-09-22 (`c68680f`) | 3,055 | 753 | 23,050 | 3,127 |
| 2026-09-29 (`778d990`) | 1,643 | 4,499 | 24,340 | 10,133 |
| 2026-10-05 (`582c545`) | 1,789 | 6,045 | 22,580 | 18,236 |
| 2026-10-18 (`4f6d37d`) | 2,520 | 8,942 | 25,052 | 22,386 |

**What the rule cost, as recorded.** The emitter rewritten in Scheme generated code 7.5x more slowly
than the JavaScript (1.2 ms a procedure), and `dist/scheme.js` grew from 1.81 to 2.97 MB (task 20,
[compiler_plan_completed.md:33](../compiler_plan_completed.md#L33)). The compiler imports SRFI 151
"whatever it costs its start", 6.5-11 ms a start ([compiler_plan.md:493-498](../compiler_plan.md#L493)).
The rule's carve-outs were each decided on measurement: the primitives (R113), the numeric tower
(R119), the evaluator (68).

## 12. The method's own failures and costs

What the documents record against the method itself:

1. **A constraint went unmeasured for fourteen increments.** Every ranked list measured speed; the
   debugging constraint "moved further from satisfied at each one" until R54 found that a breakpoint
   in compiled code silently never fired ([CHANGES.md:5990-6003](../../CHANGES.md#L5990);
   [compiler_findings.md:1999](../compiler_findings.md#L1999)). `ROADMAP.md` now states the
   constraints at the top for that reason ([ROADMAP.md:28-30](../../ROADMAP.md#L28)).
2. **The tier reached no user for twenty-seven tasks**, the plan having been ordered for the suite's
   per-class numbers ([compiler_assessment_2026-09-26.md:426-436](../compiler_assessment_2026-09-26.md#L426)).
3. **Every early speedup was measured in an unsound configuration**: the soundness guard was
   "documented at length ... and tested -- and then the benchmarks were pointed at a different entry
   point" (R28, [compiler_findings.md:719-722](../compiler_findings.md#L719)).
4. **Instruments that claimed more than they checked** -- at least two dozen findings (section 5).
   Bugs were found "by benchmark correctness checks, not by tests"
   ([compiler_assessment_2026-09-26.md:399-407](../compiler_assessment_2026-09-26.md#L399)).
5. **Estimates from appearances** -- R4, R8, R19 -- and a ceiling that did not forecast (R148).
6. **Documents rotted in spite of the rules**: three stale claims in two days of reading (R0a; the
   archived roadmap phases, [CHANGES.md:6030-6035](../../CHANGES.md#L6030)); the append-only completed
   file overwritten ten times ([CHANGES.md:9034-9048](../../CHANGES.md#L9034)); line-number citations
   that no append-only log can keep true ([compiler_findings.md:89-92](../compiler_findings.md#L89)).
7. **The plan grew** from 82 to 504 lines, with 77 dated notes ahead of its table (section 7).
8. **The Scheme-first rule was broken while written down** and needed a hook; the hook has blind
   spots (section 11).
9. **Measurement is expensive and fragile.** A stocktake takes "Five hours or so" on a quiet machine
   ([.claude/skills/r7rs-stocktake/SKILL.md:46](../../.claude/skills/r7rs-stocktake/SKILL.md#L46));
   the first needed three rounds of re-measuring (same file, line 70); a multi-hour run for task
   133 was ruined when the laptop slept (memory `long-runs-lid-sleep.md`). All figures come from one
   Apple Silicon laptop (R0 records Node v24.11.1, [compiler_findings.md:70](../compiler_findings.md#L70)).
10. **Raw data was not kept between 2026-09-19 and 2026-10-12.** Stage 0's append-only history
    stopped after two snapshots; the figures of those weeks survive as numbers quoted in documents
    (section 5).
11. **The kernels are still most of the evidence.** The broader sets are small -- 23 corpus test
    programs, three synthetic page programs ([compiler_plan.md:52-53](../compiler_plan.md#L52) says
    22) -- and there are still no outside users ([compiler_plan.md:376-378](../compiler_plan.md#L376)).

## Where a document and the code disagree

Found while reading the tools for this file; the code is taken as authoritative.

| document says | code or data shows |
|---|---|
| `run_codegen.js`'s header: totals are compared across tiers "so a figure cannot come from code that computes something else" ([:24-25](../../benchmarks/run_codegen.js#L24)) | a disagreement prints `TIERS DISAGREE` beside the figure, which is still reported; nothing fails ([:573-577](../../benchmarks/run_codegen.js#L573)) |
| the plan: "22 corpus programs" ([compiler_plan.md:52-53](../compiler_plan.md#L52)) | `benchmarks/corpus/manifest.json` lists 23 `tests` entries; later rows say 23 |
| the plan: the next step buried "at line 883 of 1,003" ([compiler_plan.md:29-30](../compiler_plan.md#L29)) | `ROADMAP.md` at `01ef22e` has the row at line 883 of 1,008 lines |
| [CLAUDE.md:13](../../CLAUDE.md#L13): the hook fires "whenever an edit adds a JavaScript function under `src/`" | it matches any path containing `/src/` (including a scratch file), sees no Bash writes, misses multi-line parameter lists and net-zero replacements |
| [CLAUDE.md:35](../../CLAUDE.md#L35): browser tests at `http://localhost:8080/ui.html` | no `ui.html` exists; the browser test page is `web/tests.html` |
| the findings log: "Nothing here should link out to the design doc or `compiler_plan.md`" ([compiler_findings.md:37-38](../compiler_findings.md#L37)); the 2026-09-22 walkthrough: "no finding names a task" ([CHANGES.md:5977-5978](../../CHANGES.md#L5977)) | the log links to the design doc and the plan at lines 5, 6 and 2997, names one or the other in prose on nine more lines, and names tasks on 46 lines -- harmless for tasks, whose numbers have been stable since 2026-09-27 |
| memory `compiler-investigation.md` (lines 12-14): the full plan is at `~/.claude/plans/...-peaceful-noodle.md` | that file no longer exists; its content survives as R0 and the appendix |
