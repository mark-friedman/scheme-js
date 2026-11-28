# Compiler plan

What is being worked on in the compiler effort, in what order, blocked on what. **This is the only
place that ranks compiler work.** `../ROADMAP.md` holds the high-level arc of user-visible features,
planned and finished; `compiler_findings.md` holds numbered findings; `../CHANGES.md` holds
walkthroughs. None of those rank work.

**The rule that keeps it true:** read this before starting a task, update it when finishing one.
A plan nobody reads is how the last one rotted.

**How to read the table.** The *row order* is the suggested order, and rows move as priorities do.
The number is the task's name and does not change once the task has been cited, because
`../CHANGES.md` and `compiler_findings.md` are append-only and cite tasks by number; since
2026-09-27 a moved task keeps its number, so the numbers are no longer in order. `Depends on` is the
*binding* constraint, and names a task rather than a number: a task is blocked while a task it
depends on is unfinished. Several items are genuinely independent, so a row above another is not
a prerequisite of it.

**Why the `Evidence` column exists:** a rank you cannot argue with is a rank nobody checks. Each
entry cites the finding that puts it where it is, so a proposal to reorder can be answered with a
measurement instead of an opinion. Links go one way — this document points at
`compiler_findings.md` and never the reverse, because that log is append-only and a back-link would
have to be edited every time priorities move.

**Completed items** keep their numbers and collect at the bottom, compressed to one line each, so
the live work stays at the top. A finished task's row goes both here and at the end of
`compiler_plan_completed.md`, which keeps every one; this section keeps the fifteen most recent, and
the oldest row is dropped from here when a sixteenth arrives. The bound is on purpose: this file is
read in full at the start of every task, and an unbounded list of ✅ is exactly how the last plan
buried its own next step at line 883 of 1,003.

**Code-generation decisions are measured twice.** The canonical suite (`npm run benchmark:r7rs`)
decides whether a change ships -- it must improve a workload class and regress none -- but it is blind
to a construct its programs do not exercise hot: `case` dispatch got 20-30x faster compiled, and
worse interpreted, without moving a class. So each decision also gets a group in
`benchmarks/run_codegen.js` (`npm run benchmark:codegen`), timing that construct in the shapes that
decide its cost, in both tiers. Before designing, a ceiling (R61) and a profile (R71). Before and
after are two copies of the repository side by side, alike but for the change, never a copy against
the repository itself, which alone moved `fibc` by a fifth (R142).

**Decisions about compiling, and ports, are measured on more than kernels.** The canonical programs
are kernels -- a handful of procedures and one hot loop each, sized for native implementations --
and on the tier's policy they pointed the wrong way (80). So `benchmarks/run_tier.js --set all`,
which adds the repository's Scheme test files run as scripts, the corpus's own test programs and
synthetic programs in the shapes of a page's code, with `--policies` interleaving variants, decides
anything about what compiling costs or when the tier compiles (41, 58, 69, 77). A code-generation
change keeps the canonical suite and `run_codegen.js` as its gate and must not regress the corpus
and page sets either (37, 43, 54). A port of JavaScript to Scheme, whose cost falls on the
interpreted and start-up paths the kernels barely touch, is measured on the test-file and corpus
sets as well as `npm run benchmark:self-host` (63, 64, 66, 68). One process holds a long
comparison: since a library registry made for a while takes its scopes and interned syntax with it
(R106-R108), `--set all` with three policies runs in 1.2 GB, its live heap under 190 MB. The sets are
small -- 22 corpus programs, three synthetic -- and grow as more of the corpus's test suites run.

**New code, the interpreter's as well as the compiler's, is written in Scheme.** Not written in JavaScript and ported later — that
ordering never produced a port (R56). Where Scheme lacks a capability the compiler needs, build it as
a Scheme library over the minimum JavaScript. Unported JavaScript stays reachable: Scheme calls it
through interop, and it calls Scheme through the public interop too, `callSchemeProcedure` or a
procedure's plain call -- the compiler's Scheme included, whose exports `../src/compiler/lowering.js`
hands out once it has started it, and which never gains logic. A task's outcome names the JavaScript it could not avoid, and why, checked against
`npm run audit:languages -- <base>`. The rule in full, with what may be JavaScript, is *Scheme first*
in `../.agent/rules/rules.md`.

---

## Live

**Reordered 2026-09-26**, after an outside assessment of the whole effort
([compiler_assessment_2026-09-26.md](compiler_assessment_2026-09-26.md)), for the reason in
*Decided*: the tier's first user is this implementation, and twenty-seven tasks in, no user code
reaches it. 28-35 get it there -- correctness and test coverage first, then the refused shape, the
debugging policy, and the switch itself; 36-39 are what showing it to anyone needs; the rest are as
before, re-reasoned where the assessment changed the reason. Not everything in the assessment was
taken: its escape-based design for exception handling was wrong for most of the forms it covered,
and 37 carries the corrected version.

**Moved 2026-09-27:** 32 to the end, blocked on the merge into `main`, since this branch is to have no
CI of its own; 49 to just after 34, since mutable strings are an R7RS requirement agreed at the start
and the commonest reason real libraries do not load (R86).

**Reordered 2026-09-29:** as much of the interpreter and compiler as can be moves to Scheme (*Decided*),
and the ports are ranked against the other tasks by these criteria, heaviest first. (1) Never extend
JavaScript that is to become Scheme: a task that would change such code goes after its port, or is
written in Scheme as the port, so the work is done once. (2) Correctness and user-visible gaps keep
their places; ports ride along with them through (1). (3) Evidence before guesses: ports that give the
compiler real work rank above tasks with no evidence yet (54), and each records where compiled Scheme
loses to the JavaScript it replaced. (4) Small ports first, to settle how the evaluator's hooks call
Scheme and what it costs. (5) The reader and expander after that, since they need a bootstrap seed and a
start-up measurement. (6) The evaluator last, gated on speed. 51 is merged into 50, and 52 into 45.

**Reordered 2026-09-30:** JavaScript calling a compiled procedure as a plain function gets compiled
code's own calling convention -- its arguments and its result unconverted, a pending `TailCall`
object, a stack overflow on deep recursion -- so `../ROADMAP.md`'s constraint 1 fails in the
browser's default configuration, where the tier compiles a page's callbacks, and no test combines the
tier with JavaScript calling Scheme (70). Found by asking why `lowering.js` calls the compiler's
exports through `call` rather than directly: `call` works around exactly this, and the JavaScript
around the compiler -- `lowering.js`, `index.js`, `tiering.js` -- drives the compiler's Scheme from
outside, where ordinary calls would do. So 70, 71, 72 and 47 go first, as a user-visible correctness
gap, above 69's start-up time; 73 next, being small and independent; 74 ahead of the ports, since it
is criterion (4); 75 once 72-74 are done; 76 among the late ports; and 77, a goal decided the same
day, beside 41.

**Moved 2026-09-30, later,** after checking what the first tasks would write in JavaScript: most of
it need not be. 70's tests are Scheme, with a runner for both tiers. 74 moves up to follow 70, since
once the interpreter applies the tier's hooks, `call` is off the path 71 is about; 71 is kept only if
70's test still fails after 74. 47 begins by moving two file procedures to Scheme, and 78, which moves
the other two, comes with it. 69 tries its candidate that adds no JavaScript first. And 72 says where
its design lives, in `emit.scm`.

**Moved 2026-09-30, after 70:** 71 ahead of 74. 70 found that the tier abandons every compile it
starts beneath compiled code, so a procedure whose second call comes from compiled code is never
compiled (R93). 71's fix is one line; 74, which would also fix it, is a port.

**Added 2026-09-30, after 71:** 80, beside 69. Once 71 let the tier compile what it had been
abandoning, measuring the canonical programs under the tier found compiling to be most of a short
program's run (R94), a cost every CLI run and every page with the tier pays, as each pays 69's.

**Moved 2026-10-03:** 37 and 38 down beside 54. 37(b), next, was ranked on `run_escapes.js`, where an
escape costs several times a jump; counted in programs (R111), captures are rare and the scope recommended
covers few of them, so it is code generation without the evidence to rank it higher. 75 is next.

**Moved 2026-10-04, decided with the user:** the correctness gaps 55, 56, 57 and 48 first, then 67, 40, 63
and 45 as before. Debugging the system's own Scheme -- 62, and 84, which maps the shipped libraries for
DevTools -- waits until near the end: useful, but to a subset of users, and not until there are users. 58 moves
beside 37, since it pays only if many procedures stay declined, and since 37(a) few do.

**Added 2026-10-04, after 85:** 87, first, since it is a correctness gap and small: three keywords R7RS
requires that 85's audit found unimplemented (R116). The analyzer's special forms being found in every
environment, imported or not, which 85 also found, goes to 45, whose expander binds keywords in scopes.

**45 done 2026-10-05**, in the four increments decided with the user; its outcome is under *Completed*.
What it left: the seed and the library system know which names are special forms from a JavaScript
list (`SYNTAX_KEYWORDS` in `library_registry.js`), beside the expander's own (`special-form`), since the
seed must know them before any Scheme runs; the two are kept by hand.

**43 done 2026-10-06**, prototyped and kept as decided with the user; its outcome is under *Completed*.
What it left is 88, placed after 44: the flonum class is faster than before 43 overall, so `fibfp`, `fft`
and the rest rank below finishing the benchmark suite, which would measure interop and start-up, both
among 43's costs. Its start-up cost, the compiler's image, is 41's.

**Added 2026-10-05, after complex arithmetic was made exact:** 89, first. A correctness gap, so it ranks
with the others; it was to wait for 43, since it adds to the numeric primitives 43 wraps, and 43 is done.
Written as 88 on its own branch, and renumbered when merged, since 43's follow-up had taken 88.

**89 done 2026-10-06**; its outcome is under *Completed*. What it found is 90, first: the rest of Chibi's
tests are run as our copy rewrote them, which hid real failures in the number section (R122).

**90 done 2026-10-06**; its outcome is under *Completed*. Every Chibi test now runs as Chibi wrote it.

**66 done 2026-10-06**; its outcome is under *Completed*. What it found is 91, first: `run_tier.js`, on
which the tier's policy and every port are judged, loads each shipped library from source where a page
restores it from its table (R124), so its figures overstate everything a run does but compile. It is
small, and it corrects the instrument the tasks after it are ranked with. It found too that the
self-host benchmark's last row was mostly the printer (R125), now timed without it, and gave 54 and 41
evidence of their own.

**91 done 2026-10-06**; its outcome is under *Completed*. With libraries loaded as a page loads them,
the comparison behind the tier's policy (80) comes out as it did, so the policy stands; the figures are
under *Decided*. The tests that said they ran as a page did not either (R126), and now do.

**76 done 2026-10-06**, decided with the user at the size it turned out to be (R128): the build steps
and the self-host benchmark are Scheme programs; `decline_reasons.js` and `run_macro.js`, analysis
tools run by hand, stay JavaScript, as `index.js` keeps the entry points they and other tests call.
Its outcome is under *Completed*.

**44 half done 2026-10-06**: the interop, start-up and debugger-on axes and the coverage report are
in; what is left is two downloads, the user's to approve. The interop axis found 92, placed next:
JavaScript calling a compiled procedure costs what calling an interpreted one does, and the
constraint that sets this implementation apart is crossing that boundary.

**92 done 2026-10-06**; its outcome is under *Completed*.

**Moved 2026-10-06:** 88 down beside 54. Measured before building, its raw-double entry would serve
the canonical kernels: the programs that are not benchmarks make almost no inexact integers (the row
has the counts). 41 is next.

**41 measured 2026-10-06** (R132): the twins that can never run are under 2% of the code, so what is
left of 41 -- not shipping the twins at all -- waits on the user's judgement of page load.

**2026-10-07:** 44 is done. Vendoring `compiler` found a defect that stopped any program with a
procedure whose one parameter is named `set` (R134), and that a compiler error ends the program rather
than leaving the procedure interpreted: 93, first. The user judged page load and size acceptable for
now, so 41 moves down, its direction several runtime files a page chooses among.

**2026-10-07, later:** 93 and 94 are done. 94 found 95: a compiled program's library procedures share
V8's type feedback with the compiler's copies (R137). It is ranked first for the user to confirm; a
remedy that costs page size is theirs to decide.

**2026-10-07, last:** 95 measured and not shipped, decided with the user (R138): separating a
program's library code from the system's gains 2% on the compiled list class for 23 ms on every page's
start. 77 is next.

**2026-10-07, after 96:** the user chose to go ahead with 77 as scoped. Its increment (1) is done; (2)
to (5) are 97 to 99, ranked first. 99's command and output are the user's to spell.

**2026-10-07, after 98:** 98 is done; 100, programs that read, is added after 99, which it needs.

**2026-10-08, during 99:** 101 found and done (R141); 102, measuring pages through the bundle, added after 100.

**2026-10-08, after 99:** 99 is done; 103, `this` in compiled code, which classes need ahead of time, added after 102.

**2026-10-08, after 100:** 100 is done; 102 is next.

**2026-10-08, after 102 and 103:** both done; 104, `bv2string` on a page, which 102 found, takes 102's place.

**2026-10-08, after 104:** 104 done; 105, exact division in generated code, takes its place.

**2026-10-08, after 105:** 105 done; 58 measured and closed. **Decided with the user:** 37(c), compiled handlers, winds and `parameterize`, next -- its payoff now mostly programs compiled ahead of time, which refuse them.

**2026-10-08, after 106:** 106, 37(c1), done; 37(c2) is next. 107, found building 106, is added after 37: it breaks a user's build only when their program sits beside a file named like a system library's include, so it does not jump the queue.

**2026-10-08, after 108:** 108, 37(c2) and (c3) together, done, and 37 closed with it: its (b) was measured not worth doing. 107 is next.

**2026-10-08, after 38:** 107 was taken up in a session of its own; 38 is done. 88 is next.

**2026-10-08, after 53:** 88 and 54 wait, by their own rows, for code outside the benchmarks that needs them; 53 measured and closed. 59 waits for experience of strings crossing into JavaScript; 62 and 84 are next, and are the user's to choose between.

**2026-10-08, after 107:** 107 done; its outcome is under *Completed*. 62 and 84 are still next, the user's to choose between.

**2026-10-08, decided with the user:** 84 widened to debugging Scheme and JavaScript together in DevTools -- stepping between them past the system's code, values and names shown as each language's, and tested through the DevTools protocol; the libraries' maps and the formatters are now parts of it.

**2026-10-09, decided with the user:** 84's names are both readable generated names and source map scopes; stage (f) says why.

**2026-10-09, decided with the user:** a user's macro is placed at its use, as the system's are; stepping into templates moves to the scopes work, (f). (c) is done.

**2026-10-09, later:** 84, being worked on, is first in the table, and its stages, decisions and progress are under *84, in progress*, below the table: they had grown into a row of 9,700 characters that could not be read.

**2026-10-09, after 84:** 84 done, its outcome under *Completed* and its stages in `CHANGES.md`. Its source map scopes are made only while the tier compiles for DevTools, since DevTools' Scope pane does not read them yet (R146), and stepping into a macro's template did not come with them (R147). 88, 54 and 59 still wait, by their own rows, for evidence; 62 is next.

**2026-10-10, decided with the user:** 62 moves down, after 41: since 84, DevTools steps into the system's Scheme once its user takes it off the ignore list, the prebuilt tables being mapped, which leaves 62 only the REPL's debugger, for a subset of users. 88, 54 and 59 are to be considered next.

**2026-10-10, considered, and decided with the user:** of 88, 54 and 59, only 54 has its evidence. 88 still waits for code outside the benchmarks doing heavy integral inexact arithmetic, and 59 for experience of strings crossing into JavaScript. A profile of the compiled reader found its time in the calls the row names -- `memv` on characters 9.7%, record accessors 6.2%, an optional port's rest list and its sorting out 5.5%, `char=?` 4% -- so 54 goes first, in four items: characters and type predicates inline; record accessors and predicates; optional arguments without a rest list; a known callee entered past the arity test. Each item is measured on the canonical suite, `run_codegen.js` and `run_tier.js --set all`, two copies side by side.

**2026-10-10, after 54:** 54 done, its outcome under *Completed* and its items in `CHANGES.md`: characters and type predicates, record accessors and modifiers, and optional arguments compiled inline; a known callee entered past the arity test measured and not done. 88 and 59 wait, by their own rows, for evidence; 68 waits on compiled Scheme close enough to hand-written JavaScript on hot code, which 54 moved; 41 is not urgent, 62 is the REPL's debugger only, and 32 waits on the merge. What comes next is the user's to choose. 68's ceiling was measured after, with the user, and is in its row. One possible item came out of measuring 54(d), untried: a call of a procedure to itself made straight to its fast form when the global still holds it, past the test of the callee and the read of its raw entry but not past its arity test, so needing no second entry -- worth about 4.6% of a self-recursive call in isolation; the debugger's running of compiled code as its closures may rest on the raw entry, which would have to be checked first.

**2026-10-10, after 68's ceiling:** decided with the user -- records made and tested inline first, as 109, then 68 revisited. 109 done, its outcome under *Completed*: the ceiling went from 1.8 to 1.3 times the interpreter's time, and 68's row says what remains. Whether 1.3 is close enough is again the user's to decide.

**2026-10-11, 68 closed, decided with the user**, after building it on the branch `evaluator-in-scheme-investigation`: the evaluator stays JavaScript. It ran everything, and was made to run within 1.06 to 1.23 times the JavaScript evaluator's time interpreting, but bought users nothing measurable, cost them time and about 0.7 MB of bundle even after the JavaScript evaluator would have gone, sat on V8's optimization cliffs, and needed a bootstrap of its own to finish -- the outcome under *Completed*, the history in `CHANGES.md`, what it falsified in R148 to R151. What it found for the compiler: 110, done, and 111, below. Lexical addressing, which it pointed at for `parsing` and `compiler`, would serve the JavaScript evaluator as well. What comes next is the user's to choose.

**2026-10-12, after 111:** 111 done, its outcome under *Completed*: frames no longer save what an inline record read or make holds for itself (R152). What comes next is still the user's to choose.

**2026-10-12, taking stock:** the canonical suite run under every configuration of ours, from `main`'s interpreter to a program built ahead of time, and under Gambit, Racket, Chez, Chibi, Guile, BiwaScheme and LIPS, every run recorded (`r7rs_benchmark_results.md`, `../benchmarks/results/`). 112 added from it. What comes next is still the user's to choose.

**2026-10-14, the compiler as a program:** 113 done, its outcome under *Completed*. Run by every Scheme of the stocktake, the compiler compiling its own lowering pass takes 65 ms an iteration compiled up front against Chez's 13, Racket's 19 and Guile's and Gambit-C's 28-29: the room our generated code and runtime leave, on the compiler's own work, is 2.3 to 4.9 times (`r7rs_benchmark_results.md`). It is not one of 112's programs: the tier is 1.25 times compiling up front on it. Found on the way, and no task: the compiler's output depends on the order a call's arguments are evaluated in, which R7RS leaves to the implementation -- it numbers temporaries inside arguments, and under Chibi, which goes right to left, generates the same code numbered otherwise. Harmless while the interpreter and compiled code here both go left to right; it would show as a difference between the interpreted and compiled compiler if either changed. What comes next is still the user's to choose.

**2026-10-14, a different hill, decided with the user:** taking stock, the compiler as a program among the programs, found our compiled code 1.7-10x behind the native compilers by class, and near the top of what code generation a procedure at a time, over globals any call may redefine, can give: the call path was ruled out as a target (R61, R66), a known callee's direct entry measured at 5-9% (54(d)), and the ahead-of-time build, which sees the whole program, is no faster than compiling up front. The calling convention is not what holds it back: the native stack was 3.2-3.3x faster on ordinary calls than frames kept in an array (R10). Decided: outside the REPL, a definition never assigned within its unit may be compiled as a constant, as every native compiler compared is told (*Decided*). The plan from it, each step measured as before, in the rows' order: the rule, the ceiling and a profile first (114-116), the outliers alongside (117, 118, 112); the closed world ahead of time (119-121), then in the libraries (122) and in the programs the tier runs (123); types and ranges on it (124); a faster evaluator only on evidence (125). 115's ceiling re-ranks 119-124. Continuations at native speed are not pursued: they need the frames kept in an array, slower on every ordinary call and leaving DevTools no Scheme stack (R10, R11).

**2026-10-15, after 114:** 114 done, its outcome under *Completed*: the rule is in force, and nothing yet compiles differently for it. Next by the rows' order, none needing the user: the closed world's ceiling (115), a profile of `sjscompiler` (116), and the outliers (117, 118, 112).

**2026-10-15, after 115:** 115 done, its outcome under *Completed*: of what a closed world lets compiled code leave out, the primitive guards are the gain (1.16x, R153), the call path's tests and the protocol of capture are worth 1-3%, and V8 inlining our procedures nothing (R154). Re-ranked by it: 126, the guards left out where a closed unit imports the primitive, comes first of the closed world, then 123, which takes it to programs the tier runs, and 124, types and ranges, the rest of the distance to plain JavaScript on small integers; 119-122 move below 41, worth their smaller code only. The `list` class's distance from the native compilers is untouched by any of it: Chez is still 4.2x faster on `nboyer` and 9x on `deriv` after every switch, which makes 118's allocation profile, and 116's of the compiler, the next evidence. Next by the rows' order, none needing the user: 116, 117, 118, 112, then 126.

**2026-10-15, after 116:** 116 done, its outcome under *Completed*: built ahead of time is the faster, by 1.15x, once counts are equal (R155), and the compiler is 2.7-3.1x Chez's time an iteration, not 4.9. It found 127, the list procedures walking a whole list before searching it, which goes first, being cheap and reaching every program that searches a list; then 117, 118, 112 and 126 as before. Not yet a task, for want of a remedy to measure: up front, and so under the tier, the libraries' procedures run about 1.3x slower than the same procedures built ahead of time, because the system's expander and compiler run them first and leave V8's feedback for them polymorphic.

**2026-10-15, after 127:** 127 done, its outcome under *Completed*: the searches stop where they find their element, which buys the canonical suite nothing, since its searches are short or miss; `assq`'s time in the compiler is its search, each step guarded, so it waits on 126 (R156). Next by the rows' order: 117, `equal?`, whose slow part is a graph comparison with no interleaving.

**2026-10-15, after 117:** 117 done, its outcome under *Completed*: `equal` was mislabelled and mismeasured (R157), and `equal?` is 5.4 times faster on it. What remains of it is the union-find's hash table, a JavaScript `Map` reached through a primitive call, against Chez's 8.5 ns a pair. The stocktake's other figures are not affected: only `equal` ignores its count. Next by the rows' order: 118, `gcbench`'s allocation.

**2026-10-15, after 118:** 118 done, its outcome under *Completed*: `gcbench` was record procedures, not the collector (R158), and is 4.9 times faster. Found and not a task: an ahead build does not know the program's own record types, since it compiles before the program runs, so compiled code calls their procedures where the tier would do what they do; a call now costs a few ns more than the inline code (an accessor 5.5 against about 4), so this waits for a program it matters to. Next by the rows' order: 112, the tier slower than compiling up front on four programs, then 126.

**2026-10-15, after 112:** 112 done, its outcome under *Completed*: the four programs lag because procedures they make in top-level forms stay interpreted; compiling such forms at load was measured and not done, and 130, compiling hot closures the tier has no name for, is added for it. 112 found two wrong-answer bugs in compiled code, fixed as 128 and 129 (R159, R160). Next by the rows' order: 126, the primitive guards in closed units.

**2026-10-15, after 126:** 126 done, its outcome under *Completed*: built ahead of time 1.21x, every program's library code without guards. 123, the same in the tier, needs a scan of a program's definitions and a way through the debugger's exemption, both described in its row; whether the debugger's exemption should instead keep guards in code compiled while it is attached is a judgement about debugging, and may be the user's. Next by the rows' order: 123, then 124 and 130.

**2026-10-15, after 123:** 123 done, its outcome under *Completed*, with the user's decision for the debugger recorded under *Decided*: a closed program's code under the tier is 1.20x faster through the CLI. It found 131, a wrong answer built ahead of time, and 132, the harness running every canonical program open, which hid 123's gain from it and is to be fixed before the next stocktake. Next by the rows' order: 132, 131, then 124 and 130.

**2026-10-15, after 132:** 132 done: the harness runs our programs closed, and figures from here on are not comparable with the stocktake's of 2026-10-12, which was of open programs. Next by the rows' order: 131, then 124 and 130.

**2026-10-15, after 131:** 131 done. Next by the rows' order: 124, types and ranges, the largest item left of the closed world, then 130.

**2026-10-15, after 130:** chosen with the user before 124, and done: a closure the tier has no name for is compiled once hot. Next by the rows' order: 124, types and ranges.

**2026-10-16, the second stocktake** (`r7rs_benchmark_results.md`, *Taking stock, 2026-10-16*): since the first, compiled code is 1.05 to 2.4 times faster by class, bignums level, and every other Scheme's figures reproduce to 5%. It found 133 and 134. 133 is a diagnosis first, cheap, and is about what a program gets by default, so it could go before 124; that order is the user's to choose. Next by the rows' order: 124.

**2026-10-17, after 133:** chosen with the user before 124, and done, its outcome under *Completed*: a tail call through a procedure's own global looped only in a build (R161), and under the tier the call class is 1.15x faster. It explained four of the programs 133 listed, not `fibc`, `ctak` or `puzzle`, which still take 1.35-1.46 times their built time under the tier: 135, a diagnosis first, as 133 was. 134 is smaller by it: `compiler` 26.9 ms an iteration under the tier to 20.0. Next by the rows' order: 124.

**2026-10-17, the order decided with the user:** 124, then 116's libraries slower in-process, then 135 and what it leads to, then 134.

**2026-10-17, after 124:** 124 done, its outcome under *Completed*: small integers needed a cheaper test, not types and ranges inferred (R162), and the fixnum class is 1.10x faster under the tier, 1.11x built ahead of time. What inference was for, beyond the loops these kernels have, waits for a program that needs it: a sum past 32 bits takes the general test, and floats are still boxed where they cross calls (88). It found 136. Next, as decided: 116's libraries slower in-process, then 135, then 134.

**2026-10-17, 137 diagnosed:** R163; the remedy, a copy of the libraries' code of the program's own, costs start-up in the CLI and has no direct form in a page's bundle, so it waits on the user. Next, as decided: 135, then 134.

**2026-10-17, 137's sharing audited:** not a contained change (its row); the CLI now turns on Node's compile cache, which started a one-line program in 0.255 s rather than 0.35. Next, asked by the user: a new stocktake, and whether the compiler is near a local maximum and what approaches not yet considered could move it.

**2026-10-18, the third stocktake and an assessment** (`r7rs_benchmark_results.md`, *Taking stock, 2026-10-17*; [compiler_assessment_2026-10-18.md](compiler_assessment_2026-10-18.md)): since the second, calls in-process 1.16-1.21x and small integers 1.14-1.15x. Asked whether the compiler is near a local maximum: within its design, nearly -- what is left of the closed world's ceiling is 1.1-1.4x and unsound in part, every other lever measured is small, and Chez is 3-11x faster where the ceiling is spent. Proposed, for the user to rank: first the distance between the code we generate and the configurations users get (137's remedy, 135, 136, 134); then ceilings for 138 and 139, the next hill chosen by measurement; then 140 before 125. A WebAssembly backend waits for stack switching to ship unflagged.

**2026-10-18, the order taken, with the user:** the assessment's order, without the WebAssembly backend; 137's remedy skipped for now by the user's choice -- neither the program's own copy, CLI first, nor libraries shared, whose compiler would share the program's exception handlers, parameters and ports. Next: 135, then 136, 134, the ceilings of 138 and 139, and 140.

**2026-10-18, after 135:** 135 done, its outcome under *Completed*: V8 allocated the frames saved at captures, and when the stack runs out, in the old generation once the system had loaded (R164), and now they are made by constructors. In-process `ctak`, `fibc` and `puzzle` are within 1.05-1.13 times their built time. It moved `sum` 0.89x with its loop's code unchanged, which 136, next, has to explain with the rest of `sum`'s distance; then 134, the ceilings of 138 and 139, and 140.

**2026-10-18, after 136:** 136 done, its outcome under *Completed*: `sum`'s distance from plain JavaScript is the slow paths' calls, which keep TurboFan from compiling a loop as it compiles plain JavaScript's (R165), and 135's `sum` was an inlining limit crossed by two bytes of bytecode. Its remedy, a loop's slow paths taken out of it, is 141, after 140: what it is worth beyond `sum` is not yet known, and finding out is its first step. Next: 134, then the ceilings of 138 and 139, and 140.

**2026-10-18, after 134:** 134 done, its outcome under *Completed*: not the tier's but the stocktake's counts (R166); once warm the tier runs `compiler` as fast as up front, and what it costs is its compiling, 0.19 s a run, which is the compiler's own speed. Next: the ceilings of 138 and 139, then 140.

**2026-10-18, the ceilings of 138 and 139:** both measured, their outcomes under *Completed*. Calls to known local procedures made directly are worth 1.03x, as direct calls to globals were (R153), and are not built. A closure made as one function is worth 1.08x on the list class, up to 1.45x with its resumable form made only when needed: the largest lever measured since the closed world's, and the next hill, 142, ranked after 140 and before 141, whose worth beyond `sum` is not yet known. 142 changes the value representation and every place a procedure crosses into JavaScript, so its design goes to the user before it is built. Next: 140.

**2026-10-18, after 140:** 140 done, its outcome under *Completed*: the evaluator is 2-16% of a program's first run, so 125 has no case in ordinary runs, only in the REPL's debugger, where everything is interpreted. What a first run spends most on is the tier's compiling, half of it generating resumable forms (R167), which is now 143, ranked first: by its ceiling 1.11-1.44x on every set the tier runs, against 142's 1.08x on lists built ahead of time. Both change how code is generated or represented in ways with design choices, so both go to the user before they are built.

**2026-11-07, after 144:** 144 done, its outcome under *Completed*. Chrome 157's Scope pane reads the scopes, behind a feature of the browser that is off by default; when it is on by default, scopes could be made beyond the tier's compiling for DevTools, at the 30% the generation costs (R146's reason for limiting them is now only that the feature is off).

**2026-11-07, the fourth stocktake:** `docs/r7rs_benchmark_results.md`, *Taking stock, 2026-11-07*, with a 95% interval on every ratio now. Against 2026-10-17, with every other Scheme within 1%: continuations in-process 1.27-1.31x faster (135; `ctak` and `fibc` now 1.07-1.13 times their built time), the tier's `lattice` 1.73x and level with up front, `sum` 0.87-0.90x (135 past V8's inlining limit, 136; 141 is its remedy), every other class within 4%. The tier is within 1.08x of up front in every class, and built ahead of time within 1.08x of up front. No new compiler task: what it found is 141's, already ranked. The Stage 2a bake-off in 20 processes: B 17.7x the interpreter [17.6-17.7], A 13.0x, B over A 1.33-1.40 in every process, so the convention stands.

**2026-11-23, 145 made ready, first:** the engines' columns built and tried on a few small programs, every Scheme on JavaScript running correctly on all three engines but for the programs that open files, which no Scheme can in a shell. First because what it finds decides the order of 141-143, each of which is shaped by V8; run when the machine is quiet, at the user's word.

**2026-11-23, 145 widened: Hoot, and files in the shells.** Hoot, Spritely's compiler of Guile to WebAssembly, is now a column of the stocktake (`hoot`, in *Compiled, on V8*) and of the engines (`hoot-node`, `hoot-sm`, `hoot-jsc`): the Scheme on WebAssembly beside the Schemes on JavaScript, on the same three engines, which is the comparison a WebAssembly back end of ours would have to win. It runs all 52 programs the stocktake runs correctly, on all three engines. The shells now open files, through an `fs` the host file makes of their whole-file reads and writes, so each engine column runs the programs its stock column runs. Hoot joins the stocktake of 2026-11-07 as `sjscompiler` joined the first: measured on its own, on a quiet machine, into a file of its own, which `--report-only` (now taking several files) and the page's export read with the stocktake's. Trying every program once on the engine columns found the first thing of ours that is V8's alone, before any timing: on SpiderMonkey, `cpstak` under the tier and `maze` built ahead of time stop with SpiderMonkey's `InternalError: too much recursion`, where V8 and JavaScriptCore run them. Compiled code takes JavaScript stack from a budget of 65,536 slots (`compiledStack` in `src/core/interpreter/unwind.js`) before its frames move to the heap, and the budget was sized on V8; SpiderMonkey's shell recurses deeper than Node in a plain function (21,566 calls against 9,542), so it is not the stack's size but what a frame of our generated code costs on SpiderMonkey. Not yet a task: what the measured run finds on SpiderMonkey decides whether the budget should be per engine, smaller, or found by probing.

**2026-11-24, 145: every program once on every engine column.** Correct out of 52 on Node, SpiderMonkey and JavaScriptCore: ours interpreted 51/51/52 (`gcbench` over the pass's 60 s), the tier 52/51/52 and ahead of time 52/51/52 (the two SpiderMonkey recursions above, and nothing else), Hoot 52 on each, Gambit 47/48/48, BiwaScheme 30/29/30, LIPS 22/22/23, each failure of theirs one the stocktake has or a budget. So the stack budget is the only thing of ours an engine other than V8 breaks. Gambit's `sjscompiler` now links its SRFIs into the program, since a page's Gambit cannot load them, and failed on 4.9.5: SRFI 13 compiled again from its `.sld` fails in every procedure with optional start and end. Since Gambit 4.9.8 (the same day) the installation's own JavaScript build of each SRFI is linked instead, Gambit runs as Node on every engine as the stocktake's column does, and `sjscompiler` is right on all three. The stocktake's own `gambit-js` links them the same way; until then, under Node it loaded SRFI 1, 13 and 14 as source from a 2022 Gambit 4.9.4 at `/usr/local/Gambit` and interpreted them, so its `sjscompiler` cells up to the 2026-11-07 stocktake are not all compiled code. With 4.9.8 and the SRFIs linked, Gambit is right on 48 of 52 programs under V8 and 49 on SpiderMonkey and JavaScriptCore, each failure one the 2026-11-07 stocktake had (`graphs`, `matrix`, `equal`, and `quicksort` on V8).

**2026-11-24, 145 done: the suite on three engines, and the fifth stocktake.** Both in `docs/r7rs_benchmark_results.md`, *On three engines, 2026-11-24* and *Taking stock, 2026-11-24*. Nothing of ours moved since 2026-11-07; Gambit 4.9.8 and Hoot are new beside us, and built ahead of time is faster than both on V8 in every class. 145 was to reorder 141-143 by what holds on all three engines. Each holds, so the order stands. **141:** `sum` built ahead of time is 2.0 times plain JavaScript on V8, 1.33 on SpiderMonkey and 5.3 on JavaScriptCore, so the loop's distance from plain JavaScript is not V8's alone, and is widest on JavaScriptCore. **142:** the allocating, closure-making programs it is for are 2.1-3.1 times their V8 time on SpiderMonkey (`graphs` 2.93, `lattice` 2.63, `deriv` 2.45), where Gambit's are 1.0-1.6, and faster than on V8 on JavaScriptCore; whether a closure as one function is what SpiderMonkey charges for is for 139's ceiling to say, run there. **143:** the tier's compiling costs more off V8: the tier over built ahead of time is 1.06 over the 52 programs on V8, 1.09 on SpiderMonkey, 1.10 on JavaScriptCore, and on `compiler` 2.00, 2.67 and 2.55. New and first, **146**: the stack budget, the one failure. **88** gains evidence: floats are the class JavaScriptCore runs slower than V8, `sumfp` 6.7 times plain JavaScript there and `fibfp` 5.2. The first pass of the engines run was slowed 6% by JavaScriptCore engines left running past their budgets, and those programs were measured again (R169).

**2026-11-25, 147 added, with the rule for engines other than V8.** Asked by the user after reading 145: few users will run SpiderMonkey's or JavaScriptCore's shells and many will run Firefox and Safari, so what 145 found has to be checked in the browsers before it orders anything for them. 147 calibrates the browsers against the shells on a subset; its answer decides how much browser measuring later work needs. The rule that weighs the engines is under *Decided, so not open*.

**2026-11-25, 147 made ready.** The browsers are columns of the comparison (`benchmarks/lib/r7rs_browser_columns.js`), each run the shell's own scripts in a page that gives them a shell's functions; Chrome and Firefox headless by Puppeteer, Safari by `safaridriver`, whose remote automation the user has enabled. Every program of the subset ran once, correctly, under every column in all three browsers but Gambit's `graphs`, which Gambit fails on every engine. Seen in passing, at a count of one: `cpstak` and `maze`, which ran out of stack on SpiderMonkey's shell (146), run in Firefox under the tier and built ahead of time. Asked by the user the same day, and in the run: Chrome and Firefox run headed too, on one program of each class, so the report says whether headless times as the windowed browsers do; and a run whose page was hidden at any moment, a window in front of it or a locked screen, is refused rather than timed.

**2026-11-25, where Hoot is faster: 148 and 149 added, 142, 146 and 88 given evidence.** Asked by the user after the fifth stocktake, which found Hoot slower than us built ahead of time in every class but faster on four programs (`benchmarks/results/hoot-wins-2026-11-25/`). One reason is WebAssembly's: its tail calls grow no stack, and `cpstak`, every call a tail call, takes twice Hoot's time even written by hand in JavaScript. The rest are ours. `cpstak` spends a third of its time making closures, which is 142 (1.44x without the function facing JavaScript), and a stack budget of 2,000 slots gains 1.2x more, which bears on 146. `mbrotZ` is complex arithmetic's path through the tower: 20.9 ms, 6.3 with `mul` and `add` taking two inexact complex numbers first, against Hoot's 4.6 and 2.0 by hand; that is 148. `simplex` makes each loop inside another loop as a closure on every turn of the outer one, since such a loop is entered once but not in tail position; that is 149. `fft` is integral inexacts in data, 88's ground. 149 goes after 142: loops inside loops are common in any numeric code, and the cost is 142's, making a closure, in another place. 148 goes above 88: it is small, and it would put us ahead of Hoot on `mbrotZ`, but complex numbers are rare outside the benchmarks, so it waits behind the general work.

**2026-11-25, every open task reassessed**, after the engines, the browsers made ready and Hoot, and reordered by what each is worth to a program a user runs by default -- Chrome, the tier -- against its cost and how sure its figure is (the rule for engines under *Decided*):
1. **147** first. It is ready, needs three hours of a quiet machine and little else, and says three things: whether the off-V8 evidence below holds in Firefox and Safari; whether 146's failure reaches a browser (Firefox ran both programs at a count of one); and whether Chrome's V8, newer than Node's, behaves as the V8 every figure here was taken on.
2. **146** next, now as much about speed as about failure. If no browser fails, choosing the budget is a cheap sweep of the suite on V8 (`cpstak` 1.2x faster at 2,000 slots).
3. **143**, then **142**: the two largest levers measured, both needing a design for the user, which can be written while 147 runs.
   - 143 serves every program's first run under the tier, 1.11-1.44x by `run_tier.js` set. It serves more off V8, where the tier's compiling costs more: the tier over built ahead of time is 1.06 on V8, 1.09-1.10 elsewhere.
   - 142 serves code that makes closures: 1.08x on the list class built ahead of time, 1.44x on `cpstak`.
4. **149**, then **141**. Each begins with a cheap count of how many loops have its shape, and a copy made by hand; those decide whether either is built. 149 is a contained change to the emitter's Scheme. 141 is a second form of each loop, with an iteration that can be started again.
5. **137** below them, still the user's to choose. Its gain is measured on real programs: under the tier the corpus 20% faster, the test files 12%. But its remedy as measured:
   - costs a CLI program 16-65 ms of start-up, as much as it saves on a corpus program or more;
   - has no form for a page, which is where Chrome's users are;
   - has a costless form only as a redesign of which library instances are whose.
6. **148** whenever a short task is wanted: small, contained, and `mbrotZ` 3.3x. **88** after it, its evidence grown (`fft`, JavaScriptCore's floats) but still all from kernels.
7. The rest as before. 41's large lever is 143's mechanism, so it becomes a small step once 143 is built (its row).

**2026-11-25, 150 added: wins for Firefox and Safari that leave V8 as it is, if the browsers show the shells' gaps.** Asked by the user. Until now what SpiderMonkey and JavaScriptCore showed only confirmed the order of tasks chosen on V8 (141-143, 88); nothing set out to close their own gaps. The rule under *Decided* allows such work, so long as it is neutral on V8 or confined to a path V8 never takes, and is not code generated per engine. 150 is contingent on 147: it goes ahead only for a gap that the browser shows as its engine's shell does.

**2026-11-25, 147 done: Firefox and Safari follow their shells, and Chrome is not Node.** `docs/r7rs_benchmark_results.md`, *In the browsers, 2026-11-25*. Headless times as the windowed browsers do. Firefox takes 0.94-1.08 of its shell's time for compiled code by class, Safari 1.00-1.33 of its, so SpiderMonkey's and JavaScriptCore's shells stay the routine tool for those two, Safari about a fifth slower. Chrome against Node: interpreted 0.65-0.86, compiled level but for strings, 0.57 (`string`, which Node runs three times slower than Chrome or either shell; Node's, not a compiler task). Continuations built ahead of time measured 3.3 times slower in Chrome; diagnosed the same evening as **151**, they are Puppeteer's `Runtime` domain, which makes every throw of a plain object cost more, and without the protocol Chrome runs them at 0.76-0.90 of Node's time. So a program that throws often has to be timed in Chrome without the protocol, and the browser columns now run Chrome so (`benchmarks/lib/r7rs_chrome.js`). 146: no browser fails, so the budget is a sweep on V8. 150: open for floats and the loop in Safari and the closure-making programs in Firefox. Order now: 146, then as in the reassessment above.

**2026-11-26, designs for 143 and 142, put to the user.** Neither is built until the user chooses.
- **143, proposed (A).**
  1. The sites where a frame can be saved are numbered by a walk of the IR before either form is
     emitted. The fast form saves a site's number, and the twin, when it is made, maps it to its block.
  2. What a site saves comes from liveness over the fast form's own statements -- a backward
     analysis of its structured code (`if`, labelled loops, `break` and `continue`, returns) -- not
     from the twin's blocks.
  3. A twin made later is a function of its own, not in its factory's scope. It is given what it
     needs: the procedure's free variables, saved in each of its frames, and the unit's runtime,
     environment, constants and nested factories, in an object the unit keeps.
  4. The IR, the plan and the unit are kept on the procedure until its twin is made. That happens
     at the first resume of one of its frames, by a stub in the twin's place that generates it.
  5. The tier only: prebuilt tables and builds keep their twins, made ahead.

  The gain is R167's ceiling: first runs 1.44x on the canonical set, 1.26x on test files, 1.11x on
  the corpus and 1.14x on pages, and compiling 1.6-2.0x faster. The costs:
  - a second liveness analysis;
  - the IR of every compiled procedure kept alive;
  - a code path for late twins that the suites reach only through captures and deep recursion under
    the tier, so a test mode would make every twin late.

  Rejected:
  - (B) deferring only the twin's rendering, since its walk and liveness are most of its cost;
  - (C) saving every local in scope, since such frames were 57% of the generated code before
    liveness, and the tier would pay for that in compiling.
- **142, after 143.** A procedure compiled code makes is its fast form alone, marked as Scheme code by
  one property. The function facing JavaScript is made the first time the procedure crosses into
  JavaScript, and kept on it, so JavaScript sees one function for it. Its twin is made as 143 makes
  one. It changes the value representation: every place a value crosses into JavaScript, and every
  reader of `$resume`, `schemeName`, `$compiled` and `$environment`, has to take a procedure that is
  its own raw entry.

**2026-11-26, 146, 149 and 148 done, while 143 and 142 wait on the user.** Timed side by side on V8,
each against the tree before it (`benchmarks/results/before-after-2026-11-26/`). 146 keeps the budget
at 65,536 on every engine, and found two bugs: a procedure needing more than the whole room moved
forever (R170), and `maze`'s failure on SpiderMonkey was never the budget but a long quoted list
written as calls nested as deep as the list, which no engine parses past a few thousand and which
stopped builds of such programs on V8 too (R172). `cpstak`'s depth on SpiderMonkey goes to 150 as
evidence, with a candidate. 149 gains the list class 4-5%, and its work found R171. 148 makes `mbrotZ`
2.2-2.5 times faster. Next by the order of 2026-11-25: 141's count is done (52 of the suite's 449
loops, 65 of the corpus's 1,011), so its hand-made copies are next.

**2026-11-26, 141 done, while 143 and 142 wait on the user.** Its outcome under *Completed*, timed
side by side against the tree before it (`benchmarks/results/small-loops-2026-11-26/`). Its ceiling
was taken under the tier alone, where V8 inlines a loop's procedure into its caller and so knows
what the loop is given; built ahead of time it does not, and the change as first committed showed
there two faults the tier hid (R173, R174), both fixed. A ceiling for code V8 compiles is taken in
both columns from now on. Left from it, in 88: a loop on raw doubles comparing with an integral
flonum given to it. Next by the order of 2026-11-25: 137, the user's choice; then 88, 150, 59, 41,
119-122, 125, 62 and 32.

**2026-11-26, the user's choices.** **143:** design A, as proposed in the note above: sites numbered
in the IR, what each saves from liveness over the fast form's own statements, the twin generated at
the first resume of one of its frames, under the tier only. **142:** built after 143, as designed,
its twin made as 143 makes one. **137:** library instances shared by design -- which libraries are
the process's, and what the compiler and a program share of record types, parameters and ports --
written up for the user before any of it is built. Order: 143, 142, then 137's design.

**2026-11-26, 143 done.** Its outcome under *Completed*, timed side by side against the tree before
it (`benchmarks/results/late-twins-2026-11-26/`). Run once as a page runs them, `run_tier.js`'s sets
are 1.06-1.18x faster and compile 1.30-1.37x faster: between a quarter and a half of R167's ceiling,
the rest being the fast form finding and saving its frames, which the unsound ceiling did not do
(`fast-frames` is a quarter of generating fast forms). Compiled code is level. What it leaves --
a stub made with each closure, a call more at each resume, and builds running two liveness analyses
-- is written into 142's row, which removes all of it. `sjscompiler` measured 25% slower as first
committed, where the builds were 2% slower: its weak tables are association lists (R175), which also
showed two costs outside the compiler, `assq`'s pass with `list?` over a long list's rest and SRFI
151's conversions to `BigInt`. The second is **152**, ranked after 137's write-up: its evidence is
the tier's compiling, a tenth of generating fast forms. The first is the list library's, outside this
plan. Order: 142, then 137's design for the user, then 152, 88, 150, 59, 41, 119-122, 125, 62 and 32.

**2026-11-27, 142 done.** Its outcome under *Completed*, timed side by side against the tree before
it in three steps (`benchmarks/results/closures-2026-11-27/`). Built ahead of time it reaches 139's
ceiling soundly, the list class 1.088 where the unsound ceiling was 1.08 and `cpstak` 1.74 where
it was 1.44, and it takes back what 143 left: the stub made with each closure, the call more at
each resume, the builds' second liveness. Its first form gave a closure no raw entry, chosen by a
microbenchmark whose answer was its own call site's, and every compiled call to a closure missed a
load: `nboyer`, `sboyer` and `gcbench` 7-9% slower until corrected (R176). The interop contract
changed: a nested procedure reaching JavaScript unconverted, in a list or a record, is Scheme's own
representation, a function taking Scheme values as a primitive does (`docs/Interoperability.md`).
Whether it narrows Firefox's gap on the allocating programs, the third of 150's, is not measured;
150 measures it again before taking that gap up. Order: 137's design for the user, then 152, 88,
150, 59, 41, 119-122, 125, 62 and 32.

**2026-11-27, 137 designed, for the user.** [shared_library_instances_2026-11-27.md](shared_library_instances_2026-11-27.md)
answers the three questions the audit of 2026-10-17 left: which libraries are the process's (those
restored from the shipped libraries' table by their shipped text), how one the compiler loads in its
private registry outlives it (made in the seed's environment, its macros already putting their
scope's entry back), and what the system and the compiler then share with a program (one dynamic
environment and the current ports; SRFI 125's and 128's record types, which neither of them
imports). Its gain is to be measured again, R163's figures being from a compiler much changed
since. Not built: three decisions are the user's. 152 does not depend on it, so the order goes on:
152, 88, 150, 59, 41, 119-122, 125, 62 and 32, with 137 wherever the user puts it.

**2026-11-27, 152 done.** Its outcome under *Completed* (`benchmarks/results/bitwise-2026-11-27/`):
the tier's compiling 3-5% faster, about what 143's profile put under the bitwise operations. Two
faults found on the way, both fixed and tested: -2^53 returned as a number, and the path past 2^53
slower than before by combining the identity first. **What is left needs the user.** 88's levers
are a raw-double entry for procedures (`fibfp`), integral inexacts in data (`fft`), and a loop on
raw doubles holding raw an outer local it compares with, which today it drops so that an exact
bound does not fail its entry test: holding it raw means testing it for a real held as a double,
exact or not, in a variable of the copy's own. Each is a change to what is generated with a choice
in it, and 88 has waited since 2026-10-06 for code outside the benchmarks that needs it. After it,
150 starts with profiling in Safari; 59 is an interop form to name; 41, code size, the user set
aside as not urgent, and 119-122 were demoted to it; 125 waits on evidence; 62 is a design; 32
waits on the merge.

**2026-11-27, 137 built and measured.** Its outcome under *Completed*, timed side by side against the
tree before it (`benchmarks/results/shared-libraries-2026-11-27/`). The user's three decisions taken
as recommended. Built, it found twice what the design missed: primitives that answer for their
interpreter (R177), and that a shared procedure the program called ran on the seed's interpreter,
which the timing runs found as `port_tests` gone wrong under `run_tier.js` and which was wrong in
the CLI too (R178), fixed and tested in both tiers. It closes more than half of the list class's
distance to built ahead of time compiled up front and a third under the tier, not all of it; R163
put the list class under the tier at 1.05x with the program's own copy, and sharing measures
1.03-1.06. `sjscompiler`'s figures needed taking apart: its iterations are few, and the harness
calibrated different counts for the two trees, which read built ahead of time as 0.76. Two tasks
from it: 153, a crash older than 137 that the investigation met, ranked first; 154, `quicksort`
slower under the tier, its cause guessed. Order: 153, 154, then 88, 150, 59, 41, 119-122, 125, 62
and 32.

**2026-11-27, the user's choices for what is left.** **88:** both levers -- a loop on raw doubles
unboxing an integral flonum it compares with, then a raw-double entry for procedures whose
parameters stay inexact -- built in that order, each judged on the suite, `run_codegen.js` and
`run_tier.js`. **150:** Safari is driven over WebDriver by `safaridriver`, tested again today
(Safari 26.6.2: a session, a page, a script timed), which runs and times but reaches no profiler;
so each gap is profiled on its engine's shell and each change timed in the browser. **59:** its form
written up for the user, name and shape, before it is built. **41:** its large lever measured --
the libraries' resumable forms made when first needed, as 143 makes the tier's -- for the user's
judgement of page size. **62:** designed, for the user, before any of it is built. Order: 153, 154,
88, 150, 59's write-up, 41's measuring, 62's design; 119-122, 125 and 32 wait as before.

**2026-11-27, 153 done.** Its outcome under *Completed*: the five control primitives work as values
in compiled code, evaluated by the interpreter in progress (R179). Order: 154, then 88, 150, 59's
write-up, 41's measuring and 62's design.

**2026-11-27, 154 diagnosed.** Its outcome under *Completed*: two states of V8's by the process,
which 137 changes the odds of, set off by the tier changing a compiled procedure's raw entry under a
caller V8 has optimized (R180); no change made. A suite cell of such a program is to be read by its
samples. Order: 88, then 150, 59's write-up, 41's measuring and 62's design.

**2026-11-27, 88's first lever built.** A loop on raw doubles holds a double of an outer local it
compares a double with, a bound given to it, in a variable of its own made as it is entered, exact
or not (commit 8188afd): in `run_codegen.js` the loop given a flonum bound 4.0 times faster, 117 ns
against 469, within 8 of the loop with a constant bound; the suite level, none of its loops having
the shape (`benchmarks/results/loop-bounds-2026-11-27/`). Next, the second: a raw-double entry for
procedures whose parameters stay inexact, `fibfp`.

**2026-11-27, 88 done.** Its outcome under *Completed*: both levers built and measured, `fibfp`
3.2 times faster in both columns. Next: 150, its gaps measured again first, since 141, 142, 148, 149
and 88 changed what 147 measured; then 41's measuring. 59 and 62 wait on the user's decisions.

**2026-11-27, 150 begun.** Its gaps measured again on the shells and in the browsers, and Safari's
floats closed by unboxing under a unary `+` (its row); one change that served only JavaScriptCore's
shell measured and reverted. Next: 41's measuring, then 150's remaining gaps -- `sum` in Safari, and
Firefox's allocating programs, profiled in SpiderMonkey.

**2026-11-27, 41's lever measured.** In its row: 175 KB gzipped and 20 ms of a page's start, for the
user to weigh against carrying lowered forms and waiting for the compiler on a library frame's first
resume. Next: 150's remaining gaps; 59, 62 and 41 wait on the user.

**2026-11-27, the user's decisions on 59, 62 and 41.** **59:** `(js-opaque x)` as written up, built
now. **62:** its first step, the libraries and the compiler, with the write-up's other recommendations.
**41:** not worth building at this time; its row stays for the record. Order: 59, then 150's remaining
gaps, then 62.

**2026-11-27, 59 done.** Its outcome under *Completed*. Next: 150's remaining gaps, then 62.

**2026-11-27, 150 paused, its two gaps recorded.** `sum` in Safari: the cost is its loop as
JavaScriptCore compiles it inlined into its caller, no remedy found; Firefox's allocating programs:
a profiling setup for SpiderMonkey first (its row). Next: 62's first step, the libraries and the
compiler under `--debug-system`.

**2026-11-27, 62's first step done.** Its outcome under *Completed*; its second step, the library
system, reader and expander, and DevTools after, is 155. It found R181: the tier compiled nothing
while a program was debugged, a rule that had outlived its reason once the debugger chose closures by
breakpoint, and that kept a breakpoint in the compiler from ever firing; the tier now waits only while
the debugger runs every closure as itself. Left in the plan: 150 paused on a profiling setup for
SpiderMonkey; 41 not to be built now; 119-122 and 125 on evidence; 155 for the user to want; 32 on the
merge. Deferred by the user: the cumulative before-and-after assessment and the browser rerun.

**2026-11-27, 150 continued.** Safari's `sum` closed: the copy of a loop in variables of its own,
7.08 times faster on JavaScriptCore's shell, 6.19 in Safari, V8 level (R182). Firefox's allocating
programs profiled: their excess is in making closures and pairs, not in collecting garbage, and no
form tried gains more than 5% (R183); the next step is symbols for Firefox's native frames. Next, as
the user asked: the cumulative before-and-after run, then a stocktake and a new dashboard from it.

**2026-11-27, the cumulative before-and-after run.** The work of 2026-11-25 to 2026-11-27 timed as a
whole, `4ac24d5` against `9fb33e5` in turns A B B A (`benchmarks/results/cumulative-2026-11-27/`, and
a section in `docs/r7rs_benchmark_results.md`). Run once as a page runs it, the canonical set 1.30
times faster, every class 1.19-1.45, the corpus 1.53, compiling 1.43-1.55; built ahead of time the
classes 1.01-1.36, under the tier 1.00-1.37; no program slower beyond the noise in any column.
`run_codegen.js` found what the suite did not, and each slowdown was pinned to a commit by running its
group at the commits between: `case` compiled by the tier 1.3-3.1 times slower since 137, which is
156, ranked first because its cause is known and any code the tier compiles from those libraries'
macros into a primitive pays it, as `case` does with `eqv?`; and two small costs, tail calls 6-12% since 142 and an accessor of an
integer field 10% since 59, which are 157, after 150, since no program shows them. Next, as the user
asked: the stocktake, and a new dashboard from it.

**2026-11-28, the sixth stocktake** (`docs/r7rs_benchmark_results.md`, *Taking stock, 2026-11-27*). It
agrees with the cumulative run: against 2026-11-24, by class, the tier 1.01-1.36 times faster, built
ahead of time 1.00-1.35, the interpreted configurations level. Built ahead of time is now 0.91 of plain
JavaScript's time on floats and 1.23 on fixnums (from 1.62 and 1.88), faster than Gambit's JavaScript
and than Hoot in every class by more than before, and closer to Chez, Racket and Gambit's C in every
class but bignums and strings (calls 3.89-4.79 times their time, lists 3.29-5.39). It found two faults
in the harness, fixed in `91b41b4`: Gambit's compiler has no `let-values`, which 143 and 150 brought
into the compiler's Scheme, so `sjscompiler` failed under it; and macOS's nightly clearing of its
temporary directory emptied `main`'s copy mid-run. And one in Kawa, whose bytecode for 143's
`fast-frames` the JVM rejects, which is 158. Nothing it found changes the order: 156 first.

**2026-11-28, after 158.** The user asked for 158 before 156: done, its outcome under *Completed*.
Kawa runs `sjscompiler` again, and its cell, measured at `f1190b3`, is in the sixth stocktake's
records, report, page and dashboard. A program a Scheme of the comparison cannot compile is a cost of
writing the compiler's Scheme: whether to keep Kawa running it is a choice made each time, as here,
where the rewrite read as well. Next: 156.

**2026-11-28, 156 done.** Its outcome under *Completed*, timed side by side against the tree before
(`benchmarks/results/seed-strict-2026-11-28/`). `case` compiled is back where the cumulative run's A
had it, and nothing else moved beyond the noise: built ahead of time, which the change does not reach,
moved as much as the tier, 0.5-1% in three classes either way. The check the row asked for found
nothing to fix. A fallback noted on the seed's interpreter for a shared library, while the code asks
the program's, would need a shared library's import assigned. No path does that: a shared library is
restored from its table, nothing evaluates a form in its environment afterwards, and under
`--debug-system` the libraries are the registry's own. The run showed one thing more, 159: `case` on
exact integers calls `eqv?` for each clause, 15 times the cost of `case` on symbols, where since 43
`===` may be exact. Next: 150's last step, Firefox's native frames symbolicated, which needs Mozilla's
symbols or a SpiderMonkey built with its JIT's spew, a download for the user to approve; then 157 and
159.

| # | Task | Depends on | Why here | Evidence |
|---|---|---|---|---|
| 150 | **Wins for Firefox and Safari that leave V8 as it is** | 147 | **Contingent on 147: none of it starts unless the browsers show the same gaps as their engines' shells.** 145 found gaps on the shells that are not V8's: on JavaScriptCore, floats (`sumfp` built ahead of time 6.7 times plain JavaScript, `fibfp` 5.2, the float class 1.26x its V8 time) and the loop with slow paths (`sum` 5.3 times plain JavaScript, against 2.0 on V8); on SpiderMonkey, the allocating, closure-making programs (`graphs` 2.93, `lattice` 2.63, `deriv` 2.45 times their V8 time, where Gambit's are 1.0-1.6) and the tier's compiling (the tier over built ahead of time 1.09 against V8's 1.06, `compiler` 2.67 against 2.00). So far those figures only confirmed the order of tasks chosen on V8 (141, 142, 143, 88); none was diagnosed for its own engine. This task does that, for each gap 147 finds in Firefox or Safari as on the shell: profile it in the browser, say what the engine charges for, and look for a change that is neutral on V8 beyond the noise in every class, or confined to a path V8 never takes, under the rule in *Decided* (no code generated per engine). A gap the browser does not show is dropped: users run Firefox and Safari, not the shells. A gap whose cause turns out to be what 141, 142, 143 or 88 already removes goes to that task as evidence instead. Where it ranks is for 147's results to say; until then it is below every task with a V8 figure. **2026-11-25, 147's answer: the gaps are in the browsers, so 150 is open for three of them.** Floats in Safari: built ahead of time, `sumfp` 6.72 times plain JavaScript (6.74 on the shell) and `fibfp` 5.48 (5.22). The loop with slow paths in Safari: `sum` 6.62 times plain JavaScript (5.30). The allocating, closure-making programs in Firefox: built ahead of time, over Chrome, `graphs` 3.25, `lattice` 2.71, `deriv` 2.65, `maze` 2.03, `cpstak` 9.58. Dropped: floats in Firefox, which are the engine's own (`sumfp` is plain JavaScript's time there, 4.08 ms to 4.07); and the tier's compiling, 1.07-1.10 of built ahead of time over the subset without continuations in every browser and shell (Chrome 1.08), which is 143's everywhere. Still below every task with a V8 figure; its first step, when it comes, is `sumfp` profiled in Safari, a single loop on raw doubles that is plain JavaScript's time in Chrome and Firefox. **2026-11-26, `cpstak` in Firefox, from 146:** its tail calls, made directly, are JavaScript calls while the stack budget lasts, thousands of frames deep before each bounce off the trampoline, and on SpiderMonkey's shell a quarter of the budget makes it 2.22 times faster built ahead of time (15.7 ms to 7.1) where V8 gains 1.05. A quarter for everything costs `compiler` under the tier 1.67 there, so the candidate is a shorter chain for direct tail calls alone, which leaves recursion its depth; whether it is neutral on V8 is to be measured, and why depth costs SpiderMonkey so much is not yet found (without generational collection the shell overflows at the full budget). **2026-11-27, measured again and the first gap closed** (`benchmarks/results/engine-gaps-2026-11-27/`): since 147, `fibfp` in Safari is 1.42 times plain JavaScript (from 5.48, 88's procedures on raw doubles), `cpstak` in Firefox 4.03 Chrome's time (from 9.58, 142), the rest as they were. `sumfp`'s loop, profiled on JavaScriptCore's shell, ran in its optimizing tier but compared by the generic path, its values unboxed by a conditional one arm of which had only ever seen a box: unboxed under a unary `+`, `sumfp` is 4.07 times faster in Safari, `mbrot` 3.07, the flonum class 1.43, V8 level (`benchmarks/results/unboxed-numbers-2026-11-27/`); `sumfp` is 1.7 times plain JavaScript there. `sum`'s loop on the shell was slowed by an `if` testing a comparison's temporary against `false`, which JavaScriptCore did not fuse; tested as it is, it gained 10% on the shell and nothing in Safari, so it was reverted (`benchmarks/results/boolean-tests-2026-11-27/`). Left: `sum` in Safari, 4.6 times plain JavaScript: run in Safari over WebDriver, its loop's forms in plain JavaScript take 6.6 us as generated and 3.25 with the comparison tested as it is, as on the shell, but an iteration of the program takes about 21 us there, and profiled on JavaScriptCore's shell the time is the loop's after all, once JavaScriptCore has inlined `run` into the benchmark's thunk: 99% of the samples there, in the optimizing tier, about 2.5 ns a turn against 0.7 for the loop alone, iterations slowing as the count grows (13.9 us an iteration at 20,000 iterations, 24.5 at 200,000) -- the code JavaScriptCore makes for the inlined loop, with no remedy found yet; the allocating programs in Firefox, `graphs` 3.08, `lattice` 2.52, `deriv` 2.43, `maze` 1.96, `cpstak` 4.03 times Chrome's time, to profile in SpiderMonkey, whose shell has no profiler of its own (`--enable-perf` is for Linux's `perf`): the Gecko profiler driven through Firefox, or the shell's Gecko profiling functions sampled, is the setup it needs first. **2026-11-27, Safari's `sum` closed, Firefox profiled.** `sum`'s time was its loop inlined by JavaScriptCore's FTL into the benchmark's thunk, where the copy on small integers, sharing its variables with the ordinary loop, was slow at its test at the head of each iteration (R182): the copy now holds what it holds in variables of its own and tests its comparisons as they are, `sum` 7.08 times faster on the shell and 6.19 in Safari, 1.07 in Firefox, V8 and every class elsewhere level (`benchmarks/results/own-variables-2026-11-27/`). Firefox, profiled with its own profiler started from the environment and set beside Chrome's line by line (`benchmarks/results/firefox-profiles-2026-11-27/`): not garbage collection, 1.5-2.3% of its time, but where closures and pairs are made -- the prologues of procedures that make a closure, the two marks on each, `Cons` -- 2.83 s of `deriv`'s 4.18 against Chrome's 1.35; five forms tried by hand gained at most 5%, and 146's charge on tail calls nothing in Firefox (R183). Left: Firefox's native frames symbolicated, which needs Mozilla's symbols or a SpiderMonkey built with its JIT's spew. **2026-11-28, Firefox's native frames named** (`benchmarks/results/firefox-symbols-2026-11-28/`, R184): with Mozilla's symbols for that Firefox, the prologues' time is an `arguments` object made on every call for each procedure's arity test, `arguments.length`, which V8 never makes; and the engine and browser columns load the program built ahead of time as a classic script, so it ran sloppy, `arguments` aliased to the parameters, where a user's build, a module, is strict. A build now opens with `'use strict';`: the five allocating programs 1.01-1.36 times faster in Firefox and 1.03-1.10 in Chrome, the Node column unchanged, its build the same but that line. Strict, the test still costs Firefox, `deriv` 1.15 times its time without one; a rest parameter in its place, `function (a, ...$last)`, gained Firefox 1.12-1.26 more but cost Chrome up to 1.04 and left `cpstak` unfinished in Chrome, so not taken. What is left of this gap needs the arity test without `arguments`: the caller passing the count, as Gambit's JavaScript does, from compiled code and every path of the runtime and the interpreter that calls a raw entry, 3% dearer on V8 in isolation -- a change of the calling convention, for the user to weigh. | `benchmarks/results/engines-2026-11-24.md`; `benchmarks/results/browsers-2026-11-25.md`; `docs/r7rs_benchmark_results.md`, *In the browsers, 2026-11-25* |
| 157 | **Two constructs slower since 142 and 59** | — | Found by the cumulative run, each pinned to a commit by running its group at the commits between, and each slower when its group runs alone, in turns. Tail calls compiled, since `33f8432` (142, a nested procedure made as its fast form alone): a chain of three 7.9 ns to 8.9, ten mutual 95.5 to 101.5. An accessor of a field holding an integer compiled, since `b885da0` (59, `js-opaque`), 8.2 ns to 9.0, the one of a field holding a symbol level. Neither diagnosed. After 150, since no program of the suite shows either beyond the noise. | `run_codegen.js`'s `tail-calls` and `records` groups |
| 159 | **`case` on exact integers by `===`** | — | Found by 156's run (`benchmarks/results/seed-strict-2026-11-28/`). Compiled, `eqv?` against a constant is `===` only when the constant is a symbol, a boolean, `()` or a character (`identity-constant?` in `inline.scm`), and calls the primitive against any other, so `case` on exact integers pays a call a clause: 8 clauses, the last matching, 45.7 ns, against 3.0 on symbols. The rule's comment says numbers compare by value and exactness. Since 43 an exact integer within 2^53 is a JavaScript number and an integral inexact a `Flonum` box, so a key `===` to an exact integer datum is that integer, and `===` is `eqv?` against one -- if no integral inexact is ever a bare number and no exact integer within 2^53 a `BigInt`. Those two to check first; then `case` in `run_codegen.js` and the suite against the tree before. Small, and no program of the suite is known to spend its time there, so after 157. | `run_codegen.js`'s `case` group |
| 41 | **Smaller generated code** | — | **Decided with the user 2026-10-07: not urgent.** Page load and size are acceptable for now. Eventually, several runtime files for a page to choose among -- with and without the compiler, with and without the resumable twins -- where the runtime's size or a program's matters more. **Measured 2026-10-06 (R132):** the resumable twins are 47% of the libraries' generated code and 49% of the compiler's, but those that can never run are 1.9% and 1.3%; twins kept as text, made functions when first needed, save 9 ms of the libraries' 63 ms import and nothing of the download, 0.94 MB gzipped (the compiler 0.49 MB). The large lever left is not shipping twins, making one on a procedure's first suspension with the compiler a page fetches anyway -- about half the generated code -- which waits on the user's judgement of page load: a page runs its first script 196 ms after its navigation starts (`run_startup.js`). Since 34 every page also fetches the compiler after it starts, `dist/scheme_compiler.js`, whose own prebuilt table makes it about 2.2 MB -- most of it the compiler's own Scheme compiled twice over, so the same measurement and the same remedy serve it. Since 21 every page carries every shipped library compiled, so the generated code's size is now what a page pays for: SRFI 1, 125, 128 and 152 were 1.1 MB of `dist/scheme.js`'s 2.67 MB, now 3.04 MB, about 6 KB a procedure. Every procedure is emitted twice, fast and resumable, and a procedure none of whose callees can capture -- one that calls nothing able to call back into Scheme, say -- can never be suspended, so its resumable form is dead weight. **Measure first** how much of each table that is. The alternative, loading a library's table only when the library is imported, needs an asynchronous import, which the interpreter's `import` is not. 22's cell reads then made the generated code about 8% larger, and 26's direct tail calls 4.5-6% more, most of it the direct call and its fallback written out at each of about 1,200 tail call sites. 27's room on the stack added 6-9.5% more (4-6.5% gzipped): a line at the entry of each procedure that calls, a store before each call. 28's test of each callee for being a procedure 5.5% more for the libraries, 8% for the compiler; 31's operands in order 0.9% and 3.8%. Written in the Scheme emitter. Also worth measuring: materialising the resumable form from source text on its first capture where `new Function` is allowed, keeping the eager form for strict CSP. For scale, BiwaScheme is about 250 KB and Gambit's browser REPL 11-22 MB (`compiler_assessment_2026-09-26.md`, §4.2 E); not before the tier reaches users unless page load is judged too slow. Since 80, with a library's procedures waiting ten calls, the corpus's test programs still run slower with the tier than without, 20 or 21 of 23 measured as a page loads its libraries (91), compiling about 29% of the time, so less emitted per procedure is the lever there. Judged on `run_tier.js --set all`, not on the canonical suite alone (*Decisions about compiling* at the head of this file). **Since 67 and 63** the debugger's and the reader's tables, about 0.5 MB and 0.6 MB, have taken `dist/scheme.js` from 5.1 MB to 6.7. **Since 45** the expander's adds 1.2 MB more to `compiled_libraries.js`, from 45 KB of Scheme; holding the forms a table restores as JSON rather than as code that builds them took 0.2 MB back, and a start what parsing them cost: `compiled_libraries.js` is 6.9 MB and `dist/scheme.js` 8.1 MB. **Since 43** the compiler's own prebuilt image is 4.07 MB, from 3.41, all of it the emitter of loops on raw doubles -- about 600 KB of generated code for some 25 procedures, `emit-loop-copy!` alone 98 KB -- and a CLI start, which parses it, is 10-13 ms slower. **Since 66** `(scheme core)`'s table holds the printer's 21 procedures, 753 KB to 1,030 KB, `print-compound` alone 70 KB, and a CLI start is 3 ms slower. **2026-11-25:** its large lever, a resumable form made when first needed rather than shipped, is the mechanism 143 builds for the tier, so it becomes a small step once 143 is done; whether page size calls for it is still the user's judgement. **2026-11-27, its large lever measured for the user** (`benchmarks/results/library-twins-2026-11-27/`): the libraries' 911 resumable forms are 43% of their table; without them a page's bundle is 5,117 KB rather than 7,854, gzipped 715 rather than 890, and importing the table 40 ms rather than 60. Making them when first needed would take each library procedure's lowered form carried in the table, or its source lowered again, and the compiler, which a page fetches after it starts, waited for on a library frame's first resume: the user's judgement whether 175 KB and 20 ms are worth it. | R65, R66 |
| 119 | **Known globals and known calls, ahead of time** | The closed-world rule | **Demoted 2026-10-15 by 115 (R153):** a known callee called directly measured 1.00x over fifteen programs built ahead of time, 1.03x with its arity test gone too (`fib` and `tak` 1.11x and 1.09x), so it is worth its smaller code, which 41 weighs, and no more. Its primitive guards are 126. What 124 needs of it is the knowing -- which globals are never assigned, and which procedure a call reaches -- not the direct call. Was: which globals are never assigned; a call of a known procedure entered directly, past the cell, the callee test and the arity test -- 54(d) found a wrapper too dear for that, and in a closed world the callee can be given an unchecked entry instead. | R61, R66, R153 |
| 120 | **Procedures that cannot capture, without their resumable form** | Known globals and known calls | **Demoted 2026-10-15 by 115 (R153):** no stack room measured 1.02x, no check for a suspension 1.02x, so this is for 41's code size, not speed. An effect analysis over the closed world: a procedure that can reach no capture is emitted without its resumable form and capture checks; one that may recurse keeps its stack room, which deep recursion needs. Resumable forms are about half the generated code (R132). **2026-10-18, by 140:** under the tier a resumable form costs run time too, its generating half of the compiling (R167); 143 makes it when first needed, which covers these procedures and every other. | R12, R132, R153 |
| 121 | **Inlining** | Known globals and known calls | **Demoted 2026-10-15 by 115 (R154):** TurboFan refuses to inline nearly every procedure a program spends its time in, as over its bytecode limit, but allowed to it gained `nboyer` 1.5% and lost `deriv` 3% and `earley` 12%; an inliner of ours could add only what V8 cannot prove, worth about 2% each in stack room and capture checks (R153). Waits for a program whose procedures, inlined, would let the compiler remove something more. Was: a pass over the IR, in Scheme, between lowering and generation, small procedures and those called once inlined within a size budget, constants folded. | R153, R154 |
| 122 | **Libraries as closed units** | The closed-world rule; known globals and known calls | **Demoted 2026-10-15 by 115 (R153):** its gain, the primitive guards, is 126; what is left -- a library's own definitions never assigned in it compiled as constants, and imports from closed libraries as known calls, in the prebuilt tables -- measured 1.00-1.03x as known calls, and is worth its code size only. Few complications: a library restored from its table already has no closures for the debugger, and a definition at the REPL makes a new binding rather than changing the library's. | R153 |
| 125 | **A faster evaluator** | Programs the tier runs, as closed units | Only on evidence, after 119-123. Our interpreter is behind every native interpreter but Chibi -- 2.4-17x Gambit's by class, 4.5-60x Petite Chez's, 16x and 43x on `sjscompiler` -- a trampoline over heap frames, where the fast interpreters compile to closures. Worth it only if cold code, start-up or debugging show that interpreter speed matters to users; 68, the evaluator in Scheme, was closed for reasons of its own. **2026-10-18, by 140:** the evaluator is 2-16% of a program's first run under the tier, 4-21% with the interpreter's other modules, so its case is the REPL's debugger, which interprets everything. | `r7rs_benchmark_results.md` |
| 155 | **The library system, the reader and the expander open to the debugger; the mode for DevTools** | 62 | 62's second step, (c) in [debugging_system_scheme_2026-11-27.md](debugging_system_scheme_2026-11-27.md), after its first, the shipped libraries and the compiler under `--debug-system`. They read every other library's source, so something compiled has to start first: in the mode they would start from their tables, as now, and then be made again from their source, as closures with spans, for the program's registry to use from then on -- a second seed beside the first, the most work of the three. The debugger's own Scheme stays closed. And, decided with 62, DevTools after the Scheme debugger: the system's code compiled with source maps and scopes for DevTools in the mode, as a program's is under `--devtools`. Waits for the user to want either. | R95, R181 |
| 32 | **CI for `main`, when this branch merges, browser included** | The merge into `main` | `ci.yml` runs only on pushes and pull requests to `main`, runs the old numeric-tower benchmark, which measures nothing the compiler changes, and never loads the browser test page -- every browser test count in these documents was run by hand. **Decided 2026-09-27: no CI for this branch**, whose tests are run by hand as it is developed. When it merges, extend `main`'s CI to what the compiler changes: `npm test` -- the conformance suites in both configurations and the fuzzer's fixed seeds are inside it -- and the browser tests, headless. Puppeteer is a dev dependency since 2026-10-10, and the DevTools tests (`tests/devtools/`) already launch Chrome with it, so loading the browser test page so is the shortest path to the second. Replace the numeric-tower benchmark step. | — |


## Completed

The fifteen most recent. Every completed task, these included, is in [compiler_plan_completed.md](compiler_plan_completed.md) under the same number, and anything older is there only. Detail in `../CHANGES.md`; what each one *falsified* in `compiler_findings.md`.

| # | | Task | Outcome | Evidence |
|---|---|---|---|---|
| 146 | ✅ | The compiled-code stack budget, on SpiderMonkey | **Kept at 65,536 on every engine.** Swept on V8 over the suite: a quarter of it 0.99 in both tiers but `primes` 0.73 under the tier, a sixteenth 0.88 and 0.92; only `cpstak`, all tail calls, gains with less. On SpiderMonkey's shell a quarter makes `cpstak` built ahead of time 2.22 times faster and costs `compiler` under the tier 1.67 and `primes` 1.25, so no budget of its own; a shorter chain for tail calls goes to 150. The sweep found a procedure needing more than the whole room moving forever (R170), and `maze`'s failure on SpiderMonkey was a long quoted list the shell could not parse, which also stopped the build at 3,000 elements and crashed Node at 5,000 (R172); both fixed. | R170, R172, `benchmarks/results/stack-budget-2026-11-25/` |
| 149 | ✅ | A loop entered once, not in tail position, placed inside its procedure | 141 of the suite's 449 loops and 159 of the corpus's 1,011 have the shape. Placed where its value is wanted, in the fast form a labelled block left by `break`, in the twin a jump to a join block, never run on raw doubles. The list class 1.04-1.05x faster in both tiers, `triangl` 1.26-1.35, `destruc` 1.21-1.34, `simplex` 1.16-1.23, nothing slower; a loop whose value is wanted 2.3-3.0 times faster in `run_codegen.js`. Found on the way: a frame saved beside a loop on raw doubles named the wrong temporaries (R171), fixed. | R171, `benchmarks/results/loop-shapes-2026-11-25/`, `benchmarks/results/before-after-2026-11-26/` |
| 148 | ✅ | Inexact complex arithmetic without the tower's path | Compiled `+`, `-` and `*` take two inexact complex numbers in their slow paths before the tower (`addComplex` and the rest in `runtime.js`), `Complex` checks its parts without a closure, and `real-part` and `imag-part` are inline expansions. `mbrotZ` 2.2-2.5 times faster (23.5 ms to 9.55 built ahead of time; Hoot 4.6), the flonum class 1.10; in `run_codegen.js` `+` and `-` of two 2.0 times, `*` 1.4, the parts 1.7. | `benchmarks/results/before-after-2026-11-26/` |
| 141 | ✅ | Loops on small integers | A loop calling nothing but inlined primitives runs first as a copy holding its integer variables as small integers -- made 32-bit integers as it is entered, tested at the head of each iteration, and added, subtracted and compared by JavaScript's operators alone -- which leaves for the general loop at the head of an iteration when one no longer is; a loop on raw doubles holds its counter so. `sum` 2.29-2.41x faster in both tiers, `mbrot` 1.63-1.64x, the fixnum class 1.24-1.26x, nothing else moving; in `run_codegen.js` a sum of 1,001 turns 4.8 times faster. As first committed, `sum` built ahead of time gained nothing and `mbrotZ` lost 12%: the test at the head was not free where V8 could not tell the variables were 32-bit integers (R173), and a copy never entered, or holding only a counter beside other arithmetic, took V8's inlining budget (R174). Both fixed before this outcome was measured. | R173, R174, `benchmarks/results/slow-paths-2026-11-26/`, `benchmarks/results/small-loops-2026-11-26/` |
| 143 | ✅ | Resumable forms generated when first needed, under the tier | Under the tier a procedure's resumable form is made the first time one of its frames is resumed, by a stub in its place; the fast form numbers its suspension points and finds what each saves by liveness over its own statements (`fast-frames` in `liveness.scm`); prebuilt tables and builds make theirs at once. Run once as a page runs them, `run_tier.js`'s sets 1.06-1.18x faster (canonical 1.18, where R167's unsound ceiling was 1.44), compiling 1.30-1.37x; compiled code level in both tiers. Left for 142: making a closure 18.8 ns against 15.8, its stub a function more; a resume a call more (2-3%); builds ahead of time 2.0-2.5% slower, their resumable forms running a liveness of their own beside the fast form's. `sjscompiler` 0.79, its weak tables association lists (R175). | R175, `benchmarks/results/late-twins-2026-11-26/` |
| 142 | ✅ | A closure as one function, its resumable form made once for its lambda | A nested procedure is its fast form alone, marked by its lambda's descriptor (`CompiledLambda`) and its own raw entry, as a primitive is; the function facing JavaScript made the first time it crosses into JavaScript and kept on it (`facingFunction`); its resumable form made once for its lambda, its frames saving its free variables and checked against a liveness of its own only when made later. Built ahead of time the list class 1.088x faster, call 1.097x, continuation 1.123x -- `cpstak` 1.74x, `graphs` 1.48x, `lattice` 1.29x, `deriv` 1.19x -- 139's ceiling reached soundly; under the tier the same classes 1.065-1.112x. Making a closure 4.0 ns against 18.8 (15.8 before 143); resumes 2-6% faster; builds ahead of time 1.8% faster; run once as a page runs them 1.03-1.04x. Its first form, with no raw entry, ran `nboyer`, `sboyer` and `gcbench` 7-9% slower (R176). | R176, `benchmarks/results/closures-2026-11-27/` |
| 152 | ✅ | SRFI 151 on small integers without `BigInt` | SRFI 151's primitives work on numbers while their arguments and result are -- within 32 bits with JavaScript's operators, up to 2^53 as two halves -- and on `BigInt`s only past 2^53, -2^53 itself a `BigInt`. `bitwise-ior` and `bitwise-and` within 32 bits 12x faster, up to 2^53 2.3x, `bit-set?` 2.4-3.7x, past 2^53 level once the path there stopped combining the identity (0.77 as first committed). Run once as a page runs them, `run_tier.js`'s sets 1.01-1.03x faster, compiling 1.03-1.05x; builds and `sjscompiler` level. | `benchmarks/results/bitwise-2026-11-27/` |
| 137 | ✅ | The libraries' procedures slower in-process than built | Each shipped library restored from its table, by its shipped text, is made once for the process, in the seed's environment, and shared by the program's registry, the compiler's and the harnesses that stand for a page's; a library loaded from source, the compiler's own, and one choosing a primitive that answers for its interpreter (R177), with what imports them, stay a registry's. The compiler's warning that it failed goes to the error port current when it started. The distance to built ahead of time in the list class from 1.10 to 1.04 compiled up front and from 1.17 to 1.11 under the tier -- `equal` 1.19-1.21x, `destruc` 1.25-1.27x, `sjscompiler` 1.23x under the tier and 1.11x up front an iteration once warm -- built ahead of time level; `run_tier.js`'s corpus 1.31x and test files 1.19x, a registry after a process's first no longer restoring its libraries, compiling 1.05-1.11x; start-up level. `quicksort` under the tier 0.81 (154). Found by the runs: a shared procedure the program called ran on the seed's interpreter, which took a continuation the program took as its own and ran the rest of the program's form twice, in the CLI too (R178); fixed, such a call running on the program's interpreter. | R163, R177, R178, `benchmarks/results/shared-libraries-2026-11-27/` |
| 153 | ✅ | Control primitives reached as values by compiled code | `call/cc`, `dynamic-wind`, `call-with-values`, `with-exception-handler` and `eval` answer with an expression for the interpreter, which compiled code given one -- `(map with-exception-handler ...)`, a procedure the tier compiled applying `call/cc` -- could not run and failed on with a JavaScript `TypeError`, since before 137 (R179). Such an expression is now evaluated in a run nested in the run in progress, wherever compiled code, a driver or a primitive settling a tail call meets one (`runPendingExpression` in `values.js`), so a continuation captured inside passes out through the compiled frames. Not timed: it adds a test of the callee's type to calls of JavaScript functions with no raw entry, and code generation is unchanged. | R179, `tests/tiers/control_values_tests.scm` |
| 154 | ✅ | `quicksort` slower under the tier since 137 | **Diagnosed, not changed.** Not the compiler sharing the program's library procedures, the guess (R180): made not to share, the compiler leaves `quicksort` never slow but takes all of 137's gain. With 137 `quicksort` and `lattice` are each in one of two states by the process -- `quicksort` 3.0-3.2 ms an iteration, faster than before, or 4.0-4.2 in 8 processes of 20; `lattice` 0.044, never reached before, or 0.060 -- so a cell's median reads 0.81 or level. A slow `quicksort` process is one where V8 deoptimized the program's `helper` once for a wrong call target, the tier having compiled what it calls and so changed that procedure's raw entry, and the code made again is slower. A stable raw entry would cost every call an indirection. | R180, `benchmarks/results/tier-feedback-2026-11-27/` |
| 88 | ✅ | What the new number representation still costs | Both levers the user chose. A loop on raw doubles holds a double of an outer local it compares a double with, exact or not, in a variable of its own (`double-partners`): the loop given a flonum bound 4.0 times faster in `run_codegen.js`, the suite level. A procedure whose every value is provably inexact and which calls nothing but itself has an entry on raw doubles, entered when its arguments arrive inexact, its calls to itself direct, falling back the ordinary way when the stack has no room (`raw-double-function`): `fibfp` 3.25 times faster under the tier and 3.21 built ahead of time, half its time before 43; `fib-fp` 3.5x and a tail call to itself 14.8x in `run_codegen.js`; the rest level, compiling 0.97-1.01. Its first form left out the tier's units and qualified procedures on exact integers, `fib` 0.87. Left: `fft`, its data integral inexacts, which no expansion can unbox. | `benchmarks/results/loop-bounds-2026-11-27/`, `benchmarks/results/double-procedures-2026-11-27/` |
| 59 | ✅ | A Scheme value through JavaScript unchanged | As the user chose from the write-up: `(js-opaque x)` and `(js-opaque? x)` in `(scheme-js interop)`. JavaScript holds a wrapper it can only pass back, and wherever a value enters Scheme -- a function's result, a property read, an argument to a procedure JavaScript calls, a deep conversion -- the wrapper comes off, so a string comes back the same string, changes and all, an exact integer past 2^53 and an inexact integer come back themselves. `JsOpaque` in `js_interop.js`, taken off in its three incoming conversions. | `tests/tiers/js_opaque_tests.scm`, [string_identity_interop_2026-11-27.md](string_identity_interop_2026-11-27.md) |
| 62 | ✅ | Debugging the system's own Scheme: the shipped libraries and the compiler | Its first step, as the user chose: with `--debug-system` in the CLI or `scheme-debug-system` in a page's URL, each shipped library loads from its source, the registry's own, its table installed over the closures it made; the compiler too, in its registry, opened to the program's debugger (`open-registry-to-debugger!`), its interpreter joining the program's run, and the tier's `bound` and `due` applied by the evaluator in that run (`applied-in-program`). A breakpoint in `list.scm` fires, a step enters `map`, one in `driver.scm` fires during a tier compile which finishes on resume, and the debugger's own code is never stepped. Off, nothing changes but that the tier now compiles while only breakpoints are set, a rule that had outlived its reason (R181). A one-line program starts in 0.50 s in the mode, against 0.25. Its second step is 155. | `tests/functional/cli_debug_system_tests.js`; R181 |
| 158 | ✅ | `liveness.scm`'s `transfer` without a closure in its `tail` case, so Kawa runs `sjscompiler` | `(apply bitwise-ior (reads (cadr st)) (map reads (caddr st)))` in place of a fold over a closure, which Kawa 3.1.1 inlined into `before`'s and compiled to bytecode the JVM rejected. Kawa runs `sjscompiler` again, correctly, 13.4 s an iteration (13.6 on 2026-11-24), and its cell replaces the failure in the sixth stocktake's records, report, page and dashboard: the tier against Kawa on lists 0.37 over sixteen programs, from 0.43 on 2026-11-24. Chez's cell with the change is 13.99 ms, as without it, so the program's work is the same. | `f1190b3`; `benchmarks/results/stock-2026-11-27.jsonl` |
| 156 | ✅ | The seed's libraries closed again, so the tier takes their imports for their primitives | The library system's seed makes the environments of `(scheme-js special-forms)`, `(scheme core)` and `(scheme control)` as the library system makes any library's -- closed, holding only what each imports and defines, each import noted (`%environment-import!`) -- so `fixed-primitives` again takes `case`'s `eqv?` for the primitive, with no test on each use. In `run_codegen.js` `case` on symbols or characters compiled 1.28-3.07 times faster, where it was before 137: 8 clauses, the last matching, 5.8 ns to 3.0; characters, none matching, 4.6 to 1.5. The suite level in every class under the tier and built ahead of time, and run once as a page runs it. Nothing assigns a shared library's import, so the fallback such an assignment would note on the seed's interpreter, where the code asks the program's, is never reached. Found on the way: `case` on exact integers still calls `eqv?` (159). | `aca34be`; `benchmarks/results/seed-strict-2026-11-28/` |

## Decided, so not open

- **Chrome and V8 decide; Firefox and Safari weigh in but cannot overrule.** The principle the user's, 2026-11-25, for 147, given Chrome's share of users beside Safari's and Firefox's; the particulars proposed with it and open to revision: a change that slows V8 beyond the noise on any class does not land, whatever it gains elsewhere. One neutral on V8 that helps the others is worth taking; one that helps them at V8's cost is not, unless the cost is confined to a path V8 never takes, as probing the stack budget at start-up would be. Code generated differently per engine is avoided: it doubles what is tested for a minority of users. A ceiling or design measured in more than one engine is judged first on Chrome's figure.

- **Outside the REPL, a definition never assigned within its unit may be compiled as a constant.**
  Decided 2026-10-14 by the user, after taking stock: every native compiler compared is told as
  much -- upstream's Gambit prelude declares `block` and `standard-bindings`, Racket runs modules,
  whose definitions are constants unless assigned in them, and Chez top-level programs -- and R7RS
  calls assigning an imported binding an error. The REPL and its interaction environment keep every
  global redefinable at any moment, as now. The rule, decided with the user 2026-10-15, is 114's: a
  program that begins with import declarations is closed, one without stays open, and assigning a
  closed binding from outside its unit is an error when the code is expanded.

- **Code that took an import for its primitive falls back to closures when the import changes.**
  Decided 2026-10-15 by the user, for 123: the REPL's debugger may still assign a closed unit's import
  in a paused frame (114), and code the tier compiled with the import taken for its primitive would
  not see it. Chosen over keeping the tests in code compiled while the program could be debugged, and
  over withdrawing the debugger's exemption: when such an import changes, every procedure of such code
  runs as an interpreted closure from then on, and the tier compiles no more of it so.

- **Small exact integers are prototyped as JavaScript numbers, integral inexacts boxed.** Decided
  2026-10-05 by the user, for 43, after its profile: an integral JavaScript number in the safe range
  is an exact integer, a non-integral one an inexact real, and an inexact real with an integral value
  -- 3.0, -0.0 -- a box; exact integers beyond the safe range stay `BigInt`. It keeps the earlier
  decision that an integral number from JavaScript arrives exact (47). Chosen over boxing every
  inexact, which would make every float operation allocate, and over keeping `BigInt`, which leaves
  fixnum loops at `BigInt`'s floor, 12x a loop on numbers. A prototype: built, then measured --
  fixnum gains against what float code with integral values (`fibfp`, `sumfp`), the corpus and the
  pages pay -- and kept or reverted. **Kept**, decided 2026-10-06 by the user once the flonum class
  was faster than before overall (0.79x), with `fibfp`, `fft`, start-up and the tier sets' few
  percent left as costs (88, 41).

- **A procedural macro's procedure runs where the macro is defined.** Decided 2026-10-05 by the user,
  for increment 4 of 45: an `er-macro-transformer`'s or `define-macro`'s procedure is evaluated in
  the environment of the library or program that defines the macro -- its imports, and what it
  defined before -- as Chibi, Gauche and Guile do: one instance, no phase separation, so a library
  can share helper procedures with its macros and nothing is loaded twice; the price is that
  expansion can see the library's state as it runs. Chosen over a fixed fresh `(scheme base)` for
  every transformer, which keeps phases apart but leaves a library no way to use its own helpers, and
  over R6RS's `(import (for lib expand))`, a second instance of each library, beyond R7RS.
- **The tier's first user is this implementation, and the order reaches that user first.** Decided
  2026-09-26. Its REPLs, CLI and build come first, then public benchmark numbers for an announcement;
  there are no outside users, so the representative programs are the implementation's own Scheme and
  the public benchmark suites. Until then the order kept the canonical suite's per-class numbers
  moving, which worked, but left the tier compiling no user code at all.
- **A refused capture is not acceptable in a shipped tier.** Refusing valid R7RS is a bug, so
  unwinding through nested interpreters (30) is a dependency of enabling the tier (34), not a
  follow-up to it -- and since the compiled standard library already makes the refusal reachable
  (R76), it is a regression to fix regardless. Done in 30; the one refusal left, beneath a
  redefined inlined primitive, is of a program redefining a primitive the compiled code inlined.
- **The Chrome extension is not a goal.** Stated by the user for the 2026-09-26 assessment. In the
  browser, compiled code is debugged through DevTools with source maps (39); interpreted code keeps
  the REPL debugger. Nothing here depends on the `debugger-take-3` branch, where the extension lives.
  Decided 2026-10-04 by the user: that branch is ignored. The ports -- the debugger's logic (67), the
  reader (63), the expander (45) -- start from this branch's code, though `debugger-take-3` rewrote
  much of the same, and are not shaped to keep its API.
- **Strict Content-Security-Policy degrades gracefully; it is not a design constraint.** Decided
  2026-09-26: a strict CSP is not a stated target. Such a page already works -- prebuilt tables
  install the compiled libraries without generating code, `loadCompiler` reports itself unavailable,
  user code runs interpreted, and a test enforces it by making `Function` throw. Keep that. But an
  option that needs `new Function`, such as materialising a resumable form on first capture, is
  allowed as long as the eager form remains the CSP fallback.
- **Calling convention B** — native JS stack for non-tail calls, trampoline for tail calls,
  cooperative unwind for capture. Settled by the Stage 2a bake-off; see
  [compiler_design.md](compiler_design.md).
- **The evaluator calls the system's Scheme directly, with compiled frames kept from moving.** Decided
  2026-10-01 by the user, between two designs (74): called that way, through `callSchemeProcedure`,
  the tier's Scheme runs compiled or in the compiler's own interpreter, out of the program's debugger.
  Applied through the program's interpreter instead, it would run there (R95), which a mode letting
  the debugger pause in the system's code needs; that mode is wanted, and comes later (62).
- **Calling Scheme from JavaScript is public interop, the compiler's included.** Decided 2026-10-01 by
  the user: the compiler's JavaScript calls Scheme through no internal procedure, and whatever it uses
  an ordinary developer can use too -- the plain call, a call that converts nothing for JavaScript
  holding Scheme values, and the conversions in both directions, all exported from the bundle and
  documented, the plain call being exactly the conversions around the call that converts nothing (72,
  75). The evaluator may keep internal procedures of its own, and needs none once that call is public.
- **What crosses the JavaScript boundary is converted as the call says, never by a setting.** Decided
  2026-10-01 in 81, which was given the choice between connecting `js-auto-convert` and removing it.
  JavaScript chooses by the entry it calls -- the plain call, or `callSchemeProcedure` with the public
  conversions around it (72) -- a JavaScript function's arguments are converted throughout however
  Scheme calls it, and Scheme converts a value itself with `(scheme-js js-conversion)`. A parameter
  would make one JavaScript call return different kinds of value as the Scheme beneath it changed,
  and cost every call to a JavaScript function a look-up. If a program needs to hand JavaScript a
  value unconverted -- a vector JavaScript is to change, an exact integer beyond 2^53 -- the way is a
  form written at the call, not dynamic state.
- **Every Scheme procedure is called the same way from JavaScript, whatever its tier.** Decided
  2026-09-30 by the user, between two designs (72): a compiled procedure's plain call faces
  JavaScript, as a closure's does, and compiled code calls it through its raw entry, which costs a
  direct tail call a property load, to be measured. Wrapping a compiled procedure only where it
  leaves Scheme is the fallback, since each exit it missed would be the bug again.
- **The interpreter is a permanent tier**, not a transitional one: the CSP-safe execution mode, the
  differential oracle, the maximum-fidelity debug tier, and the compiler's own bootstrap.
- **Compiled code with no interpreter beneath it is a goal, ranked low.** Decided 2026-09-30 by the
  user, as part of a possible optimization level that minimizes compiled code size, perhaps with tree
  shaking (77, 41). It leaves the interpreter a permanent tier: it is a build that leaves the
  interpreter out of a program that does not need it.
- **As much of the interpreter and compiler as can be is Scheme.** Decided 2026-09-29 by the user,
  widening the compiler rule below to the whole system: for dogfooding; because a compiler is a good
  benchmark of itself, and the slow parts of the compiler's Scheme should suggest what to optimize next;
  because a Scheme system should be able to host an effective, performant interpreter and compiler
  written in Scheme; and because the system should show Scheme at its best. A caller's or callee's
  language decides nothing, since Scheme calls JavaScript and JavaScript calls Scheme. What stays
  JavaScript is the core runtime -- for now the evaluator, and for good the value representations,
  `../src/compiler/runtime.js`, code generation and the save-and-resume protocol -- and the cores of
  libraries that need JavaScript features: host input and output, reflection for interop, JavaScript
  classes, the `Map` under hash tables, Unicode tables, `BigInt`. An audit of this branch that day
  found about a third of the JavaScript it added belonged in Scheme -- the rule below had been kept
  for the compiler's passes and broken for everything around them, in 34, 49 and 37 among others --
  about 8% goes when the expander is Scheme, and the rest is core runtime. The system's own Scheme is
  to be debuggable on request (62).
- **The primitives stay JavaScript; what is above them is Scheme.** Decided 2026-10-03 by the user,
  in place of 61, which was to move `string.js`'s procedures -- and those of `list.js`, `vector.js`,
  `char.js`, `bytevector.js`, `exception.js` and `control.js` above their cores -- into `(scheme core)`
  (R113). Over only `string-length`, `string-ref`, `string-set!` and `make-string`, compiled Scheme made
  `string-append` 66x slower, `substring` 22x and `string=?` 40x: a string keeps its JavaScript text
  until it is changed, which is what makes those operations cheap, and a character loop gives that up,
  as no code generation can win back. Over cores that do the work on the whole string, the Scheme
  would only check the arguments, at 1.0-2.4x today's cost. The procedures that take a procedure --
  `map`, `for-each`, `vector-map`, `string-map` -- are Scheme already, and the control primitives hand
  their calls to the interpreter as tail calls, so no primitive calls Scheme back. So a primitive stays
  JavaScript; a new procedure above them is Scheme (56); and one that would call a Scheme procedure back
  from JavaScript is Scheme. `hash_table.js` and the class and record interop get a review for logic
  that is not their store, not a port. **The numeric primitives too**, decided 2026-10-05 by the user
  in place of 65, which was to move the numeric tower's dispatch -- which representation each
  argument has, how each pair combines -- out of `math.js`, `rational.js` and `complex.js` into
  Scheme: they check their arguments and do their work with JavaScript's own number and `BigInt`
  operations, and 42's profile found the dispatch at most about 15% of the bignum programs, whose
  time had been one primitive's algorithm (R119), so the port would buy no speed and risk the fixnum
  and flonum classes.
- **The compiler moves to Scheme**, above `../src/compiler/runtime.js`. That file stays JavaScript
  because it needs native JavaScript features — a `Map` behind hash tables — that neither generated
  code nor Scheme libraries can express, not because generated JavaScript calls it.
- **The library system's Scheme starts from a small JavaScript seed loader.** Decided 2026-10-03 by
  the user (64), between three bootstraps: a seed loader of about 60-100 lines for exactly
  `(scheme core)` and the library system's own library, at the cost of reading and running the
  library system's source at every start until tables install without running source (69, 63); a
  compiled seed image installed without running source, which would build that mechanism first;
  or the library system written in the subset of Scheme that exists before `(scheme core)` loads,
  without `cond`, `case` or records, rejected as not idiomatic. The speed of the ported code itself
  matters little -- it runs once per library, and loading is mostly reading and running a
  library's source -- unlike porting primitives that run in inner loops (61).
- **A library's procedures wait ten calls; a program's keep their rule.** Decided 2026-10-02 by the
  user (80), on `run_tier.js --set all`, today's policy run twice as a control within 2%. For a
  program's own procedures no simple change won: waiting longer moved nothing beyond the noise but
  the test files, and compiling at definition only what loops cost the page programs 35-41% and
  `cpstak`, `quicksort` and `graphs` 2-4x -- a procedure called once making closures called often.
  A library's procedures, compiled at their first call after loading whatever the policy, made 21
  of the corpus's 22 test programs slower with the tier than without; waiting ten calls, however
  they loop, made them 28% faster, none more than 15% slower, where a hundred cost one program 31%.
  **Measured again 2026-10-06 (91)**, the shipped libraries restored as a page restores them, which
  `run_tier.js` had read from source at every run (R124), today's policy twice as a control within 1%
  on every set but the page programs, 5%: the same. A program's: waiting ten or a hundred calls within 1-5% of today on the
  canonical, test-file and page sets; only loops at definition 9-13% faster on the test files, 22-27%
  slower on the page programs, and `cpstak`, `quicksort` and `graphs` 2-3x slower. A library's, on the
  corpus, 2,881-2,905 ms today and 2,589 without the tier: at the first call +57%, the second +20%,
  the hundredth -11% but `edn` +19%.
- **Decisions about compiling, and ports, are measured on more than kernels.** Decided 2026-10-02
  by the user; the rule, *Decisions about compiling, and ports, are measured on more than kernels*, is at the head of this file.
- **The compiler imports SRFI 151 for liveness, whatever it costs its start.** Decided 2026-10-02 by
  the user (80): bit sets cut compiling by a tenth, and by two fifths for a large procedure, while
  loading the library costs every start of the compiler 6.5-11 ms. The alternatives were liveness
  calling the library's `%` primitives without importing it, which would have the compiler use what
  is internal to a library, and lists until starting a library is cheap. The start is 69's to bring
  down, with the rest of the compiler's.
- **New compiler code starts in Scheme.** Decided 2026-09-23, after a third increment in a row added
  JavaScript to the compiler under the "don't port a moving target" argument — liveness among them,
  written after the move to Scheme had been decided. Capabilities Scheme lacks are built as Scheme
  libraries over minimal JavaScript, not worked around by writing the compiler code in JavaScript.
  Regular expressions are deliberately **not** on that list: the compiler only needed text scanning
  because the emitter produces strings, and a Scheme emitter producing data removes the need.
