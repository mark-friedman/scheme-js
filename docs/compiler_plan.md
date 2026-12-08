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

**2026-11-28, 150's symbols, 157 and 159 done.** 150: Mozilla's symbols named Firefox's native frames
(R184), the build is strict however it is loaded, and what is left of Firefox's gap on the allocating
programs is the arity test reading `arguments`, which only a change of the calling convention
removes, in its row for the user to weigh. 157 and 159, their outcomes under *Completed*, timed
together, each against the tree before it, A B C C B A (`benchmarks/results/case-tails-2026-11-28/`).
Every task left waits on the user or on evidence: 150's calling convention; 155 until the user
wants the debugger's second step; 41 decided not now; 119-122 and 125 demoted until a program
shows their need; 32 at the merge into `main`.

**2026-11-28, 150 closed; 160 next, then 161.** The user left the calling convention as it is, so 150
closes with Safari's gaps closed and Firefox's left at the arity test (*Decided*), and declined the
boxed record fields (*Decided*). Two tasks the stocktake and 150 showed, in the user's order: 160,
the program compiled in the process against the same program built ahead of time, the path a page
runs; then 161, `maze` in Firefox and Safari.

**2026-11-28, 160 done; 161 next, then 162.** 160's outcome is under *Completed*: the code compiled in the
process was the build's, and what differed was the record V8 keeps of each function the compiler
calls before the program (R185). What it left, up front over built ahead of time: `equal` 1.14, the
compiler's sharing of `equal?`, which 137 chose and R180 measured; `takl` 1.11, its code the build's,
no cause found; `mbrotZ` 1.13, `maze` 1.12, `ray` 1.11, `divrec` and `diviter` 1.16-1.17, not
profiled -- each a task only if a profile names a cause. 162 is the one change it left measured but
not taken, with `triangl`'s loss to `vector-ref` inline.

**2026-11-29, 161 done; 162 next.** 161's outcome is under *Completed*. Safari's excess on `maze` was
`quotient`'s `%`, which its JavaScriptCore computed on doubles and the shell's did not (R186), so a
program slow in one browser alone is profiled there, not on its shell. What is left of Firefox's
gap on `maze` is spread over every line, but for two causes with tasks of their own: 163, a global
`set!`, about 2% of its time in every engine, and 164, the library's numeric predicates, `odd?`
alone 6% in Chrome; both after 162, whose change is measured already. What is
left of `fmod` in Safari is `remainder`'s and `modulo`'s `%`, under 5% of its samples, and `modulo`
without `%` would be exact only below 2^52: not a task.

**2026-11-29, 162 done; 163, 164 and 165 next, timed together.** 162's outcome is under *Completed*.
The write inline cost `array1` on V8 alone, through the box its vector is held in for a loop placed
inline in its own procedure, which 165 removes. 163, 164 and 165 are committed one by one and timed
in one run, each against the tree before it, A B C D D C B A; then the comparison of the JavaScript
Schemes and the stocktake the user asked for.

**2026-11-29, 163-167 done; 168 added; the stocktake next.** Their outcomes are under *Completed*,
timed in two runs (`benchmarks/results/followups-2026-11-29/`): 163, 164 and 165 each against the
tree before it, A B C D D C B A, and then 166 and 167, two things that run found, D E F F E D. 164
had cost `ray` and `simplex` 4-5% under the tier and up front, a box going to the primitive, which
166 takes inline; 163 had cost `triangl` 10-12% under the tier and up front and 4% built ahead of
time, which 167 recovers built ahead of time and not in the process (R187), so 168. The user then
dropped the comparison on three engines for now, to have the stocktake sooner: the stocktake next,
and then a new dashboard, the user's request; 168 after, at the user's word. The user has since
given it: 168 after the stocktake and its dashboard, and then the comparison on three engines.

**2026-11-29, the seventh stocktake** (`docs/r7rs_benchmark_results.md`, *Taking stock, 2026-11-29*).
Ours compiled 0.97-1.08 times faster by class than on 2026-11-27, the tasks' own measurements again,
and nothing for a new row: `triangl` 0.94-0.95 in the process and 1.03 faster built ahead of time is
168's loss, measured by another method. Up front over built ahead of time is within 1.06 in every
class, `cpstak` 1.03 from 1.35 (160); what is left of the gap is `mbrotZ` 1.15, `diviter` 1.14
(unsteady) and `equal` 1.13. Next, the dashboard, then 168, then the comparison on three engines.

**2026-11-29, 168 done; 169 added.** 168's hypothesis, one record of V8's for the assigner's one
closure literal, was false; the loss was where the unit's cells fall in its closure context (R188,
`benchmarks/results/triangl-context-2026-11-29/`). 169 is its remedy, a code-generation change, so it
is timed A B B A with `run_codegen.js`; the comparison on three engines first, as the user ordered,
which measures the tree without it. The user's word: 169 after the engines' write-up.

**2026-11-30, the comparison on three engines** (`docs/r7rs_benchmark_results.md`, *On three engines,
2026-11-29*). What 146-167 gained on V8 holds on SpiderMonkey and JavaScriptCore, built ahead of time
1.04-1.52 and 1.16-1.95 times faster by class outside bignums and strings; built ahead of time is
faster than Gambit's JavaScript in every class on V8 and in all but continuations on the other two,
and than Hoot in every class on all three. Two things for new rows, after 169, which stays next: 170,
`cpstak` out of stack in SpiderMonkey's shell built ahead of time, where on 11-24 it ran; 171, `fft`
and `simplex` 0.89-0.91 of their 11-24 speed on JavaScriptCore where V8 and SpiderMonkey have them
faster. And one for whoever takes up floats on JavaScriptCore again: there `sumfp` under the tier is
a third of plain JavaScript's time and a fifth of the same program built ahead of time, which on V8
and SpiderMonkey are within 1% of each other; what JavaScriptCore does with the tier's loop is not
known. Calls are the gap to plain JavaScript left off V8 (`fib` 2.08 and 2.35 times its time), the
calling convention, kept.

**2026-11-30, 169 done; 170 next, then 171.** Its outcome is under *Completed*, timed A B B A
against the tree before it on V8, SpiderMonkey and JavaScriptCore
(`benchmarks/results/cells-first-2026-11-30/`). `triangl` in the process is as fast as built ahead
of time again, and nothing else moved anywhere. The construct-level group added for it showed
nothing either, though before 169 its procedure read five cells past the edge on every call, which
the machine code confirms. That falsified the part of R188 that priced every late read (R189), so
the rest of 169's row was left undone. The cells were not moved ahead of the runtime's aliases:
compiled code reads both, and moving one ahead of the other changes only which is past the edge.
Nor were the cells of guarded primitives moved after the rest. A unit declares its globals in the
order it meets them, so in `triangl`'s `attempt` the cells of `=`, `cons`, `cdr`, `vector-ref`,
`vector-set!` and `+` sit among the ones read on every turn (`*board*`, `*a*`, `*b*`, `*c*`), though
they are read only when a primitive has been replaced. Declaring them last would bring the hot cells
forward. That gets no row until a program needs it.

**2026-11-30, 170 done; 171 next.** Its outcome is under *Completed*
(`benchmarks/results/stack-measured-2026-11-30/`, R190). The one-size budget did not fail on
SpiderMonkey alone: a Web Worker's stack in Chrome holds half of what V8's main thread does, and
compiled code there could not recurse a few thousand deep, `cpstak` or not; `cpstak` failed there on
2026-11-24 already.
Nothing in the comparison runs a Worker, so nothing saw it; a Worker column beside the browsers'
pages would have, and gets no row until a user's program runs in one. The emitter's estimate of a
frame understating it is left as it is: the budget is now measured in its units, which absorbs the
error, and counting a call's arguments would change every procedure's code for nothing the measure
does not already cover. The measure runs at every start, 1.3 ms in Node and 2-3.5 in the shells, and
where the stack is small it ends by overflowing it once, which a debugger set to pause on caught
exceptions stops at; whether that start-up is worth trimming -- measuring when compiled code first
runs rather than as the runtime loads -- is for whoever next measures start-up (41).

**2026-11-30, 172 done, asked for by the user; 171 still next.** Asked whether the analyses of
higher-order procedures that native Scheme compilers rely on had been considered, the user had the
one most likely to pay on V8 measured as a ceiling: the library's higher-order procedures and list
searches inlined at their call sites. Its outcome is under *Completed*
(`benchmarks/results/inline-ceiling-2026-11-30/`, R191). It meets 121's condition for reopening on
the programs whose time is in `map`, `for-each` and SRFI 1's procedures called with a `lambda`
written at the call -- the compiler itself 1.14-1.16x -- but not across the suite, 1.035x. Whether
to build it, and where 121 then goes, is the user's to decide; nothing here moves it. What a build
would have to answer that the ceiling does not: the tier's compiling time, which grows with the
code, 18% on `sjscompiler`; and the libraries' own calls, which the ceiling left alone.

**2026-12-01, 173 done, asked for by the user; 174 and 175 added after 171, which is still next.**
After 172 the user asked that every procedure a program reaches, whose recursion the program's own
data makes deep, be written as a loop: `map`, `for-each`, `list-copy`, `make-list`, and the
expander's, `syntax-rules`' and the lowering's walks over a body, a template or an ellipsis's
matches. Its outcome is under *Completed* (`benchmarks/results/list-loops-2026-12-01/`). It found two
things it did not fix, each a row: `lattice` under the tier settles more often into the slower of
two states of V8's (174), and with nothing compiled `map`'s `reverse` costs the interpreter what the
recursion did not (175). Both rank after 171: one is one program in one column, the other a
configuration that does not ship. 172's ceiling had kept `map`'s recursion in the loop it placed at
each call, and 173's loops alone gained `deriv` more than that ceiling did, so 121's row now asks
for the ceiling to be measured again over them before a build is decided.

**2026-12-01, later, 175 done, asked for by the user; 174 and 171 as they were.** Its outcome is
under *Completed*. With nothing compiled the loss is a quarter (`deriv`) to a half (`peval`) smaller, and compiled `map` is
faster for it, but no form of the loop in Scheme gets back what the recursion cost the interpreter:
the reversal is a second interpreted pass. **For the user:** `reverse` as a JavaScript primitive
would take that back, at about the recursion's cost by the forms' figures, not measured; a primitive
over a whole list is not among what *Scheme first* lets be JavaScript, though `append` is one
already, so whether the rule takes `reverse` in is theirs to decide. (Decided 2026-12-02: it does;
176.)

**2026-12-02, 176 done, asked for by the user; 174 and 171 as they were.** The user decided that
*Scheme first* takes `reverse` in (*Decided*) and asked for it; its outcome is under *Completed*.
With nothing compiled the loss 173 made is gone -- `deriv` within 4% of the tree before 173, and
three programs faster than it -- and compiled code is as it was or slightly faster. At the user's
request `map`'s tests now cover more ways of returning from it twice through a continuation. It
found nothing that needs a row.

**2026-12-04, 171 done.** Bisection falsified the 160/162/164/166 float-check hypothesis (R192):
placing nested value-position loops inline (`3fd39cd`, 149) pushed `four1` past JavaScriptCore's
`maximumInliningCallerBytecodeCost` (10,000 bytes, disabling DFG/FTL inlining of `$mul`/`$sub`/`$add`)
and `simplex` past `maximumFTLCandidateBytecodeCost` (60,000 bytes). Lifting value-position loops
that contain an inner placed loop into flat unit-level helpers taking their free variables and
parameters directly, factoring `typeof x === 'number'` once in `numeric-arithmetic`, and replacing
`Number.isInteger(i) && i >= 0` with `typeof i === 'number' && (i >>> 0) === i` in `vector-index-test`
won across all three engines (`fft` JSC 1.228x vs base / 1.084x vs 11-24; `simplex` JSC 1.538x /
1.487x vs 11-24; V8 and SpiderMonkey faster on both). Zero JavaScript.

**2026-12-06, the eighth stocktake** (`docs/r7rs_benchmark_results.md`, *Taking stock, 2026-12-05*), the
first with the five modern programs, after Phases 1 to 4. Of the canonical programs, ours compiled are
1.09-1.94 times faster by class than on 2026-11-29 in floats, lists, vectors, strings and
continuations, and 0.96-0.98 in calls and fixnums: a regression, bisected to P1.1's global read
(`09db0ad`), `takl` 1.42 times slower in that commit alone. That was 179, done first: Phase 5's spikes
would otherwise have been measured against a baseline 1.08-1.42 times slower on the programs P5.1
names. The read before P1.1 is back, with P1.1's fix kept, level with what it was before P1.1 on
everything timed (R212).
Of the modern programs, `modular-adt` is furthest from the native compilers, 14.4 times Chez's time
built ahead of time, which P5.1 and P5.2's gates name. Then P5.1.

**2026-12-06, P5.1 done.** A call of a library procedure whose code the compiler knows is written as
that code where the call is (`src/compiler/cp0.scm`): `cadr` and its kin, and `map`, `for-each`,
`filter`, `filter-map`, `any`, `every`, `fold` and `vector-fold` given a lambda written in place. Built
ahead of time `deriv` 1.46x, `peval` 1.18x, `modular-adt` 1.12x, `sjscompiler` 1.09x. Timing it found
the compiler's image short of 42 procedures, `inline.scm`'s reached only through its tables, which ran
interpreted (R213); they are in it now, and the tier compiles the canonical programs 1.03x faster for
it alone. What the fix leaves is 180: the lambdas written inside those tables. Then P5.2, whose gate
names `modular-adt` again.

**2026-12-06, P5.2 done, as other than planned.** Its gate named three pieces, and the measurements
favoured none: a shared unit had measured 1.00-1.03x as known calls (R153), batching `new Function`
could save at most about 6% of the tier's time, and `modular-adt`, whose calls across libraries the
summaries were for, ran no faster with its small procedures written in by hand (R214). What was
built is what E1 named and P5.1 left out: a unit's own small procedures written where they are
called (`cp0.scm`), safe under the tier because the expander notes what code assigns as it expands
it. Built ahead `simplex` 1.70x, `compiler` 1.30x, `maze` 1.21x. The copies make their callers larger,
and under the tier the canonical programs, run once as a page runs them, are 0.975x as fast for the
compiling: 181. Timing it found `diviter` up front in one of two states whatever the code: 182. Then
P5.3.

**2026-12-06, P5.3 done, as other than planned.** Its gate was an effect analysis and an unchecked
entry, so that known calls could skip the tests of what a callee answered with. A ceiling showed the
cost was those tests at every call site, whatever the callee -- removed unsoundly, 1.107x on 27
programs built ahead -- and that the analysis's premise was false: a tail call made without room
answers with a pending call (R215). What was built is one boolean on the stack's record, set by
whatever answers a call with other than a value, which a call site reads instead: built ahead
1.074x, under the tier the canonical programs 1.058x, up front `list` 1.08x and `fixnum` 1.06x, the
generated code 3% smaller. It leaves 119 and 120 with less to gain still. Phase 5 is done; next,
Phase 6.

**2026-12-06, plain JavaScript translated faithfully** (`docs/r7rs_benchmark_results.md`, *Plain
JavaScript, translated faithfully, 2026-12-06*). 44 of the 57 programs now have a version in plain
JavaScript, the same algorithm on the same data (`benchmarks/r7rs/plain_js/README.md`), joined to the
eighth stocktake: the ceiling the plan's "ceiling first" rule asks for, one per program, measured
against ours at `e6a1c7e`, before 179 and Phase 5. Built ahead of time ours is, by class over both suites,
1.47 (bignums) to 5.83 (floats) times plain JavaScript's time; the old hand-written kernels had put it at
0.91-1.25, against slower programs than the ones the Scheme states. For Phase 6:
- **P6.4 has the most to win.** Floats are 5.83: `ray` 49.3, `fft` 35.7, `pnpoly` 9.8, `mbrotZ` 7.7,
  `simplex` 7.0. Chez, Gambit's C and Racket are 4.4-5.8 times plain JavaScript on the same programs, so
  floats unboxed would take ours past the native compilers, not only to them.
- **P6.1's gate has its ceilings:** `parsing` 4.4 and `symbolic-rewriter` 3.5 times plain JavaScript,
  which is what a `switch` over `parsing`'s lexer states can be measured against.
- **Records and `case-lambda`:** `modular-adt` is 19.8 times plain JavaScript's class instances, Chez 1.37;
  `lazy-streams` 9.3. No phase names them; the distance is recorded for the next ranking.
- **New, 183:** `lazy-streams` does not run in bounded space under ours.
Phase 6 stays next, in its order.

**2026-12-06, P6.1 closed at its gate, not built.** Its ceiling, `parsing`'s 31 lexer states that
call one another merged by hand into one `switch` loop, ran level, and `symbolic-rewriter` has no
procedures that call one another in tail position for it to merge (R216). The profile behind it showed
`char-whitespace?` testing each character with a Unicode regular expression, 7% of `parsing`: the
character predicates answer an ASCII character from its code now, `parsing` 1.075x built ahead. What
is left of `parsing`'s 4.4x is its small procedures' shared assigned variables, each held in a
one-element array, and the checks of the safe primitives, which no task names yet; recorded for the
next ranking. Next, P6.2.

**2026-12-06, P6.2's gate: escape by return, not by `throw`.** The planned `try`/`catch` ran `fibc`
8x slower by hand: V8 charges 170-900 ns for a `throw` in plain JavaScript and about 4.3 µs in
compiled Scheme, more than today's capture and a driver's jump (R217). Returning the unwind sentinel
to the call site in the continuation's region, with no frame saved, ran `fibc` 14x and `ctak` 18x
faster. §F2 is rewritten for that, and P6.2 is built next. A `guard` whose body returns costs 250 ns
at a loop and about 1 µs 20 calls deep today (`run_codegen.js --only guard`, a new group), what each
call of an `async-lambda` (R202) and each of `symbolic-rewriter`'s samples pays.

**2026-12-06, P6.2 built: a `call/cc` whose continuation only escapes is a region.** `escape.scm`
finds the sites, after cp0; each is a call of `R.callWithEscape`, and `(k v)` answers the unwind
sentinel, which every compiled frame passes on without saving itself, to the region; one saved by a
capture or a move is found by its token. Built ahead, A-B-B-A: `fibc` 9.84x, `ctak` 2.44x, `puzzle`
1.11x, `symbolic-rewriter` 1.05x, `maze` and `quicksort` level; compiled, a `guard` whose body returns
1.72x (255 -> 148 ns), one that raises 8.41x, one 20 calls deep 3.88x, an `async-lambda` call with no
wait 4.99x (723 -> 145 ns). `ctak` is short of the gate's 18x because a site in tail position whose
receiver ends in a call stays a capture, as R7RS's tail call of the receiver requires where it can
loop (R219); where the call cannot lead back, a region would do, which is 184, ranked after Phase 6
since `ctak`'s own site is not that case. The design's account of winds under the interpreter was
wrong (R218). Next, P6.3.

**2026-12-06, P6.3 closed at its gate, not built.** Each of its three pieces was measured by hand,
built ahead of time, before any was written (R220). Tail-filling builders: a list copied when a saved
frame resumes fails task 176's test of a returned list changed before a second return, so the copy
would have to be made at every save; and the gate's programs do not gain, `nboyer` 1.016x by hand,
`compiler`'s `merge` and `split` absent from its profile. `map` alone does: filling tails rather than
reversing, 1.4-2.1x an element, `deriv` 1.17x with its own `map` so written. Whether the library's
`map` may rest on R7RS's own guarantee, earlier returns unchanged, instead of task 176's is 185, a
decision for the user. The trampoline is reached 22 times in an iteration of `cpstak`'s 63,609 calls,
so registers save nothing. Closures without their `$RAW` store ran `cpstak` 1.09x and `quicksort`
0.92x, 0.992x over 24 programs. Next, P6.4.

**2026-12-06, P6.4's first part built: procedures on raw doubles calling one another.** A procedure
that only computes -- reads, arithmetic, vectors and lists built, calls of itself and of the unit's
other such procedures -- has a second entry on raw doubles (`raw.scm`), entered from beside its fast
form and failing back to it on any value it does not take; entries call one another through a key on
the callee, read through its global at each call. Built ahead, `ray` 4.43x (`0.885 -> 0.200 s`) of
the gate's 4.9x, the other 24 programs level, 1.063x over the 25. Raw doubles alone made 3.0x: the
rest was reading each value once, where `cp0`'s copies of `point-x` read it twice (R221). Under the
tier, calls between entries had never reached their callees (R222). Next, P6.4's second part:
`mbrotZ`'s complex numbers as two doubles in its loop on raw doubles (8.7x by hand), then `fft`'s
loops, which write a vector (4.3x).

**2026-12-06, P6.4's second part built: loops on complex numbers, as pairs of raw doubles.** A loop
whose variable is an inexact complex number, used only for its parts and in `+`, `-` and `*` with
another such number, is rewritten for its copy on raw doubles with each such number held as its two
parts (`complex.scm`), the arithmetic of the parts in the runtime's order, so the copy's doubles are
the ordinary loop's to the bit. Built ahead, `mbrotZ` 5.7x (`0.486 -> 0.085 s`), two-thirds of the
way to the hand ceiling's `0.057 s`: the rest is `count`'s first point, `(+ z0 (* z step))`, a real times a complex number
outside the loop, which stays generic. The other 24 programs' code is byte-identical to the first
part's. Next, P6.4's third part: `fft`'s loops, which write a vector (4.3x by hand).

**2026-12-07, P6.4's third part built, and P6.4 complete: loops that write vectors, reading first.** A
loop that computes with elements of a vector it writes is rewritten for its copy on raw doubles
(`writes.scm`): each element it multiplies, adds or subtracts beside a real is read as a double before
the iteration's first write, leaving for the ordinary loop where it is not an inexact real; a read
after a write is moved above it only where their indices differ by a nonzero constant or by locals
bound outside the loop, tested on entry -- `mmax` not 0, 1 or -1 in `fft`'s -- or it reads another
vector, tested not to be the same one; and a way out through a call becomes a leave. Built ahead,
`fft` 3.45x (`0.169 -> 0.049 s`), within 4% of the gate's hand copy run beside it; the other 24
programs' code byte-identical. A copy never entered costs its ordinary loop 1-2%, and 9% where the
copy ran first in the same process. `Float64Array` vectors were not built: the hand copy stored boxes
as this does, and `fft`'s vector is a global, which a typed array would change for every reader. P6.4
done: `ray` 4.43x, `mbrotZ` 5.7x, `fft` 3.45x. Next, Phase 7, and both of its steps wait on the
user: P7.1 is task 41's large lever, not shipping the libraries' resumable forms -- 175 KB of a
page's 890 KB gzipped and 20 ms of its 60 ms import, measured 2026-11-27 -- which the user judged
not urgent on 2026-10-07 and has yet to weigh at these figures; P7.2 waits on a demand for a faster
interpreter.

**2026-12-07, 185 built, measured and not kept: `map` keeps reversing.** `map` and cp0's rewriting of
it were built to fill their list's tails under R7RS's guarantee, testing at each element that the
loop's last pair was still one only it held and copying the list built so far where a continuation
had returned to the loop. With that test the gain was a fraction of P6.3's projection, which had
filled tails with no test, in a program's own `map` (R223): built ahead, `deriv` 1.04x, `peval`
1.02x, eight others level; with nothing compiled, `deriv` 1.32x slower. The user chose to go back,
recorded under *Decided*; `run_codegen.js` keeps a `map` group to measure the next attempt. Next,
Phase 7, whose two steps wait on the user, as above.

**2026-12-07, P7.2 asked for by the user and built: the interpreter 1.4-3.1x faster.** The user set
P7.1 aside and asked for P7.2, which is the demand task 125 waited on: the interpreter's speed
matters, for `--no-compile`, the REPL and the debugger (*Decided*). Three changes, each chosen by a
profile of the last: a primitive applied in place, as an operand or a test, rather than through a
frame and the trampoline; a call's and a `letrec`'s variables in slots, each local reference
assembled as a depth and a slot; and a `let`, 72-90% of the closures `earley`, `conform`, `compiler`
and `peval` made, applied as its lambda with no procedure made. Ten canonical programs, interpreted
with the libraries compiled, 1.41x (`conform`) to 3.08x (`earley`); with nothing compiled 1.60x
(`fibfp`) to 2.90x (`earley`); `run_evaluator.js`'s kernels 1.69-3.90x, so the evaluator written in
Scheme (68) is now 2.5x slower than the interpreter rather than level. The closure-threaded half of
P7.2 was not built: what is left is the trampoline's own dispatch, which closures in place of nodes
would keep, a continuation being taken by copying its frame stack. Task 125 closes with it. Next,
the stocktake the user asked for after it, the canonical and the modern programs together.

**2026-12-08, the ninth stocktake** (`docs/r7rs_benchmark_results.md`, *Taking stock, 2026-12-07*),
after 179, Phases 5 and 6 and P7.2, the canonical and the modern programs apart and together. Every
other Scheme within 3% of 2026-12-05, so what moved is ours. Interpreted, 1.4-2.8 times faster in every
class (P7.2): with nothing compiled ours now takes 0.17-0.60 of BiwaScheme's time by class. Compiled,
by class of the canonical programs: floats 2.25-2.30 times faster (P6.4; `ray` 8.6-9.4, `mbrotZ`
6.6-7.4, `fft` 5.1), continuations 2.7-3.2 (P6.2; `fibc` about 10), calls, fixnums and lists 1.25-1.38
(179 and P5.1-P5.3). Built ahead of time is now faster than Racket, Chez and Gambit's C on floats,
0.49-0.66 of their time, and within 1.38-1.56 of them on fixnums; Hoot is faster than it on one
program, `cpstak`. Against plain JavaScript's translations, 1.43-2.70 by class, from 1.47-5.83. Two
things for the compiler: 182, `diviter` up front, was in its slower state in every process, 3.0 µs
against the tier's 1.6, and alone makes the call class's tier over up front 0.92 (its row); and `ctak`
is bimodal by process with nothing compiled (0.078 or 0.105 s), under the tier and up front (0.011 or
0.0153), where on 2026-12-05 it was steady, which 182's row now notes. No new task. The furthest from
Chez built ahead of time are `ctak` 14.3, `modular-adt` 9.4, `cpstak` 9.0 and `dynamic` 7.3. P7.1 is set
aside by the user, which leaves no phase of `new_compiler_optimizer_plan.md` open: what comes next is the
user's to choose.

| # | Task | Depends on | Why here | Evidence |
|---|---|---|---|---|
| 180 | **The lambdas written in the compiler's tables run interpreted** | — | Found by P5.1 (R213). A table the compiler's library builds as it loads -- `inline-expansions`, `interop-expansions`, `bitwise-expansions` and six more in `inline.scm`, `fusions` in `cp0.scm` -- is a top-level form, which the image (`compiled_compiler.js`) keeps as a core form and runs through the interpreter when it loads (`RestoredForm` in `assembler.js`). The procedures such a form calls are compiled since R213's fix, but a `(lambda (ops) ...)` written in the form itself is made by the interpreter and stays an interpreted closure: 159 of them in `inline.scm`'s tables, each called at every call site its expansion is made for. Their cost was not measured: to time the tier's compiling of the canonical programs and the self-host benchmark with the tables' lambdas compiled -- written as named procedures, or the image compiling a table's form as it does a procedure -- against as now, and keep whichever the numbers favour. | R213 |
| 181 | **What copying small procedures costs the tier's compiling** | — | Found by P5.2. A copy makes its caller larger, and the tier compiles the caller as the program runs: the canonical programs, each run once as a page runs it, take 3,220 ms against 3,139 without copying, their compiling 1,928 against 1,837, most of it `compiler`'s (+35 ms) and `sjscompiler`'s (+48, though its own runs vary by 40). Up front and built ahead the same programs run faster (`compiler` 1.19x and 1.30x). Answering once for each procedure whether it may be copied took about 20 ms of it back. To find what the rest is -- lowering and generating the larger callers, or cp0's simplifying each copy again at each call -- and whether, say, a copy simplified once for each procedure and renamed at each call, or copying only in procedures the tier compiles a second time, keeps the run-time gains for less. | — |
| 174 | **`lattice` under the tier since 173** | — | Found by 173: under the tier `lattice` runs in one of two steady states, 0.044 or 0.058 ms an iteration, in either copy, and since 173 settles into the slower in 9 runs of 10 where it had in 2; built ahead of time it is 1.03x faster. Under `--trace-deopt` or `--cpu-prof` both copies ran in the faster every time, and with `--no-concurrent-recompilation` 173 was slow in 1 run of 4, so the state is V8's, reached when nothing perturbs the timing. To find what decides it without an instrument that hides it -- when the tier compiles `maps-rest` and the closures it passes `map`, against when V8 optimizes `map`'s loop -- and whether a form of the loop avoids it. | `benchmarks/results/list-loops-2026-12-01/` (`run3/equal.jsonl`) |
| 182 | **`diviter` up front in one of two states** | — | Found by P5.2: `run_fast.js` up front measured `diviter` at 1.6-1.9 µs an iteration in four runs of one copy and 3.1 and 3.6 in two, and at 1.6-1.7 in all six of the other's, though its procedures, built ahead, are the same text in both, and built ahead they run level (0.93-0.99 s against 0.93-0.97). P5.1's `diviter` 2.01x is likely the same two states, and a spike of P5.2's saw them between copies differing only in logging code. To find what decides the state -- the harness's `run-r7rs-benchmark`, whose code differs, or the heap the loop starts with -- before a figure for `diviter` up front is credited to a change. **2026-12-06, by P5.3:** five runs of the copy with P5.3 found `diviter` in its slower state, 2.8-3.8 µs, against two of five for the copy without (1.7-2.3 µs otherwise); built ahead the two run level, 0.781 s at best each. **2026-12-08, the ninth stocktake:** up front in the slower state in all five of its runs, 3.0 µs an iteration, and in six more afterwards, 2.8-3.4 at both its count and the tier's, against the tier's 1.6 and built ahead 1.58; on 2026-12-05 all three were 3.6-3.8. It alone makes the canonical call class's tier over up front 0.92. Since this stocktake `ctak` is in one of two states by process too: with nothing compiled 0.078 or 0.105 s an iteration (four processes of ten and six), and under the tier and up front 0.011 or 0.0153, where on 2026-12-05 it was steady in every column; whether the same thing decides both is not known. | — |
| 183 | **`lazy-streams` in bounded space** | — | Found 2026-12-06 by its plain JavaScript translation. R7RS gives `delay-force` so that a loop over a lazy stream runs in bounded space, and ours does not: `stream-pipeline` of `benchmarks/r7rs/src/lazy-streams.scm` over 1,000 elements runs in a 64 MB heap, over 50,000 does not, nor 200,000 in 128 MB (`node --max-old-space-size=N repl.js`). The plain translation ran out of memory the same way, with `lazy.scm`'s promises, until the stream's head was released before its loop: a JavaScript frame keeps alive an argument that the Scheme's tail call releases, here `stream-take-sum`'s `s`, which its named `let` rebinds. 3,000,000 elements then ran in 48 MB. To find what holds the head in ours -- the caller's frame across a tail call to another procedure, the loop's parameter, or the promise's box -- and to release it, with a test that runs the pipeline over a million elements in a small heap. | `docs/r7rs_benchmark_results.md`, 2026-12-06 |
| 184 | **A `call/cc` in tail position whose receiver ends in a call that cannot lead back to it** | — | Found by P6.2 (R219). R7RS has `call/cc` call its receiver in tail position, so a site whose receiver ends in a call of a procedure stays a capture: a region there keeps a frame that the tail call releases, and a loop through the site would grow without bound. Only a loop needs that. Where the callee is a procedure the unit defines for good that cannot reach the site's procedure again, the frame kept is bounded and the site could be a region. `run_codegen.js --only captures`'s `escape-from`, `(call/cc (lambda (k) (dive k n)))`, costs 1,036 ns an escape, unchanged by P6.2. Not `ctak`, whose tail callee is the site's own procedure. To find first how often the shape is met outside the benchmarks. | `run_codegen.js --only captures`; R219 |
| 41 | **Smaller generated code** | — | **Decided with the user 2026-10-07: not urgent.** Page load and size are acceptable for now. Eventually, several runtime files for a page to choose among -- with and without the compiler, with and without the resumable twins -- where the runtime's size or a program's matters more. **Measured 2026-10-06 (R132):** the resumable twins are 47% of the libraries' generated code and 49% of the compiler's, but those that can never run are 1.9% and 1.3%; twins kept as text, made functions when first needed, save 9 ms of the libraries' 63 ms import and nothing of the download, 0.94 MB gzipped (the compiler 0.49 MB). The large lever left is not shipping twins, making one on a procedure's first suspension with the compiler a page fetches anyway -- about half the generated code -- which waits on the user's judgement of page load: a page runs its first script 196 ms after its navigation starts (`run_startup.js`). Since 34 every page also fetches the compiler after it starts, `dist/scheme_compiler.js`, whose own prebuilt table makes it about 2.2 MB -- most of it the compiler's own Scheme compiled twice over, so the same measurement and the same remedy serve it. Since 21 every page carries every shipped library compiled, so the generated code's size is now what a page pays for: SRFI 1, 125, 128 and 152 were 1.1 MB of `dist/scheme.js`'s 2.67 MB, now 3.04 MB, about 6 KB a procedure. Every procedure is emitted twice, fast and resumable, and a procedure none of whose callees can capture -- one that calls nothing able to call back into Scheme, say -- can never be suspended, so its resumable form is dead weight. **Measure first** how much of each table that is. The alternative, loading a library's table only when the library is imported, needs an asynchronous import, which the interpreter's `import` is not. 22's cell reads then made the generated code about 8% larger, and 26's direct tail calls 4.5-6% more, most of it the direct call and its fallback written out at each of about 1,200 tail call sites. 27's room on the stack added 6-9.5% more (4-6.5% gzipped): a line at the entry of each procedure that calls, a store before each call. 28's test of each callee for being a procedure 5.5% more for the libraries, 8% for the compiler; 31's operands in order 0.9% and 3.8%. Written in the Scheme emitter. Also worth measuring: materialising the resumable form from source text on its first capture where `new Function` is allowed, keeping the eager form for strict CSP. For scale, BiwaScheme is about 250 KB and Gambit's browser REPL 11-22 MB (`compiler_assessment_2026-09-26.md`, §4.2 E); not before the tier reaches users unless page load is judged too slow. Since 80, with a library's procedures waiting ten calls, the corpus's test programs still run slower with the tier than without, 20 or 21 of 23 measured as a page loads its libraries (91), compiling about 29% of the time, so less emitted per procedure is the lever there. Judged on `run_tier.js --set all`, not on the canonical suite alone (*Decisions about compiling* at the head of this file). **Since 67 and 63** the debugger's and the reader's tables, about 0.5 MB and 0.6 MB, have taken `dist/scheme.js` from 5.1 MB to 6.7. **Since 45** the expander's adds 1.2 MB more to `compiled_libraries.js`, from 45 KB of Scheme; holding the forms a table restores as JSON rather than as code that builds them took 0.2 MB back, and a start what parsing them cost: `compiled_libraries.js` is 6.9 MB and `dist/scheme.js` 8.1 MB. **Since 43** the compiler's own prebuilt image is 4.07 MB, from 3.41, all of it the emitter of loops on raw doubles -- about 600 KB of generated code for some 25 procedures, `emit-loop-copy!` alone 98 KB -- and a CLI start, which parses it, is 10-13 ms slower. **Since 66** `(scheme core)`'s table holds the printer's 21 procedures, 753 KB to 1,030 KB, `print-compound` alone 70 KB, and a CLI start is 3 ms slower. **2026-11-25:** its large lever, a resumable form made when first needed rather than shipped, is the mechanism 143 builds for the tier, so it becomes a small step once 143 is done; whether page size calls for it is still the user's judgement. **2026-11-27, its large lever measured for the user** (`benchmarks/results/library-twins-2026-11-27/`): the libraries' 911 resumable forms are 43% of their table; without them a page's bundle is 5,117 KB rather than 7,854, gzipped 715 rather than 890, and importing the table 40 ms rather than 60. Making them when first needed would take each library procedure's lowered form carried in the table, or its source lowered again, and the compiler, which a page fetches after it starts, waited for on a library frame's first resume: the user's judgement whether 175 KB and 20 ms are worth it. | R65, R66 |
| 119 | **Known globals and known calls, ahead of time** | The closed-world rule | **2026-12-06, by P5.3:** the tests a call site made of what its callee answered with, which an unchecked entry for a known callee would also have skipped, are one test of the stack's record at every call site now (R215), so an unchecked entry would save the arity and callee tests alone. **Demoted 2026-10-15 by 115 (R153):** a known callee called directly measured 1.00x over fifteen programs built ahead of time, 1.03x with its arity test gone too (`fib` and `tak` 1.11x and 1.09x), so it is worth its smaller code, which 41 weighs, and no more. Its primitive guards are 126. What 124 needs of it is the knowing -- which globals are never assigned, and which procedure a call reaches -- not the direct call. Was: which globals are never assigned; a call of a known procedure entered directly, past the cell, the callee test and the arity test -- 54(d) found a wrapper too dear for that, and in a closed world the callee can be given an unchecked entry instead. | R61, R66, R153 |
| 120 | **Procedures that cannot capture, without their resumable form** | Known globals and known calls | **2026-12-06, by P5.3:** a call site's test for a suspension is now inside the one test of the stack's record, so dropping it for a callee that cannot capture saves nothing at run time; what is left is 41's code size. **Demoted 2026-10-15 by 115 (R153):** no stack room measured 1.02x, no check for a suspension 1.02x, so this is for 41's code size, not speed. An effect analysis over the closed world: a procedure that can reach no capture is emitted without its resumable form and capture checks; one that may recurse keeps its stack room, which deep recursion needs. Resumable forms are about half the generated code (R132). **2026-10-18, by 140:** under the tier a resumable form costs run time too, its generating half of the compiling (R167); 143 makes it when first needed, which covers these procedures and every other. | R12, R132, R153 |
| 121 | **Inlining** | Known globals and known calls | **Demoted 2026-10-15 by 115 (R154):** TurboFan refuses to inline nearly every procedure a program spends its time in, as over its bytecode limit, but allowed to it gained `nboyer` 1.5% and lost `deriv` 3% and `earley` 12%; an inliner of ours could add only what V8 cannot prove, worth about 2% each in stack room and capture checks (R153). Waits for a program whose procedures, inlined, would let the compiler remove something more. **Met 2026-11-30 by 172 for one kind of procedure (R191):** the library's higher-order procedures, placed at a call with a `lambda` written there, its body in the loop with no closure and no call, gained `deriv` 1.18x, `sjscompiler` 1.14-1.16x, `peval` 1.08-1.12x, but the suite of nineteen 1.035x; V8 does not get it from a loop of each call site's own (1.014x). Not yet decided to build. **2026-12-01, after 173:** the ceiling placed `map`'s loop as the library then had it, a recursion that is not a tail call. 173 made the library's own a loop, which alone gained `deriv` 1.23x and `matrix` 1.20x built ahead of time, more on `deriv` than the ceiling's 1.18x. What placing the body adds over 173's loops is not known: to be measured again before a build is decided. **Built 2026-12-06 by P5.1 for the library's procedures:** `cp0.scm` writes `map`, `for-each`, `filter`, `filter-map`, `any`, `every`, `fold`, `vector-fold` given a lambda in place, and the compositions of `car` and `cdr`, as the library's code at the call: `deriv` 1.46x, `peval` 1.18x, `sjscompiler` 1.09x built ahead of time, over 173's loops. A program's own procedures are not inlined, nor constants folded. **Built 2026-12-06 by P5.2 for a unit's own small procedures:** a body of at most 8 forms, copied 3 deep, where the expander has seen nothing assign the variable: built ahead `simplex` 1.70x, `compiler` 1.30x, `maze` 1.21x; the tier's compiling grows by it (181). Constants are still not folded. Was: a pass over the IR, in Scheme, between lowering and generation, small procedures and those called once inlined within a size budget, constants folded. | R153, R154, R191 |
| 122 | **Libraries as closed units** | The closed-world rule; known globals and known calls | **Demoted 2026-10-15 by 115 (R153):** its gain, the primitive guards, is 126; what is left -- a library's own definitions never assigned in it compiled as constants, and imports from closed libraries as known calls, in the prebuilt tables -- measured 1.00-1.03x as known calls, and is worth its code size only. Few complications: a library restored from its table already has no closures for the debugger, and a definition at the REPL makes a new binding rather than changing the library's. **2026-12-06, P5.2:** its summaries across libraries were not built: `modular-adt`, the program they were for, gained nothing from its small procedures written in by hand (R214), and an exported macro can expand to a `set!` of its library's variable in code the library never sees, so the prebuilt tables copy nothing. | R153, R214 |
| 155 | **The library system, the reader and the expander open to the debugger; the mode for DevTools** | 62 | 62's second step, (c) in [debugging_system_scheme_2026-11-27.md](debugging_system_scheme_2026-11-27.md), after its first, the shipped libraries and the compiler under `--debug-system`. They read every other library's source, so something compiled has to start first: in the mode they would start from their tables, as now, and then be made again from their source, as closures with spans, for the program's registry to use from then on -- a second seed beside the first, the most work of the three. The debugger's own Scheme stays closed. And, decided with 62, DevTools after the Scheme debugger: the system's code compiled with source maps and scopes for DevTools in the mode, as a program's is under `--devtools`. Waits for the user to want either. | R95, R181 |
| 32 | **CI for `main`, when this branch merges, browser included** | The merge into `main` | `ci.yml` runs only on pushes and pull requests to `main`, runs the old numeric-tower benchmark, which measures nothing the compiler changes, and never loads the browser test page -- every browser test count in these documents was run by hand. **Decided 2026-09-27: no CI for this branch**, whose tests are run by hand as it is developed. When it merges, extend `main`'s CI to what the compiler changes: `npm test` -- the conformance suites in both configurations and the fuzzer's fixed seeds are inside it -- and the browser tests, headless. Puppeteer is a dev dependency since 2026-10-10, and the DevTools tests (`tests/devtools/`) already launch Chrome with it, so loading the browser test page so is the shortest path to the second. Replace the numeric-tower benchmark step. | — |


## Completed

The fifteen most recent. Every completed task, these included, is in [compiler_plan_completed.md](compiler_plan_completed.md) under the same number, and anything older is there only. Detail in `../CHANGES.md`; what each one *falsified* in `compiler_findings.md`.

| # | | Task | Outcome | Evidence |
|---|---|---|---|---|
| P4.1 | ✅ | A body's definitions as `letrec` groups, *Fixing Letrec* | Definitions whose values are lambdas, never assigned and defined once, are bound as `letrec` groups, one for each strongly connected component (Tarjan), each just before the first of the body's other forms that needs it; a literal never assigned that nothing before it mentions is bound by `let`; the rest stay definitions; `letrec*` is a body of definitions (`lower-body-in`, `arranged-body` in `ir.scm`). Compiled: a loop of 100 defined inside 424 -> 54.5 ns (a named `let` 54.6), a procedure passed on 23.0 -> 12.4, a helper 25.0 -> 20.9; `benchmark:task` classes 0.991-1.026x, `lattice` 1.17x, `array1` 1.11x, `quicksort` 1.08x, the low spots 0.98-1.01x serially; `hash-text` 1.18x; the tier set level but the corpus's compiling 3-5% dearer, the lowering 1.13x slower on the same corpus (55.0 -> 61.9 ms a pass). Fixed on the way: two bodies of one procedure defining the same name shared one JavaScript variable (R204). `nboyer`/`sboyer` 1.01-1.06x, `earley` unchanged (R205). No JavaScript. | R204, R205 |
| P4.2 | ✅ | `let-values`, `define-values` and `call-with-values` received where their values are produced; `floor/` and `truncate/` on numbers | `call-with-values` whose operands are lambdas written in place, the producer taking and defining nothing and neither reading `this`, runs both bodies where the call is (`lower-values-in-place` in `ir.scm`, after Ashley and Dybvig): written `(values e ...)` of the consumer's count bind like a `let`, nothing allocated; other results are taken apart by plain runtime calls (`R.singleValue`, `R.spreadValues`, `R.valuesFrom`); the consumer's body in tail position, so a loop in a `let-values` is placed inline. `floor/`/`truncate/` of exact integers held as numbers divide as numbers; `values` made inline. Compiled: two values from a call 79.2 -> 12.7 ns, a loop of 100 receiving two 9,867 -> 1,018 ns, `define-values` of `floor/` 185 -> 16.9 ns; `values-pipeline` under the tier 13.5x (41.1 -> 3.05 ms), allocation 5.95 -> 0.40 KB a step; `benchmark:task` classes 0.999-1.041x, low spots level serially; tier set and same-corpus lowering level. Not built: `R.MV` registers, 9 ns a call against making every other caller handle them. Fixed on the way: `let-values`' later producers saw earlier clauses' bindings, both tiers; interpreted, two-clause `let-values` 13% and `define-values` 9% slower. JavaScript: `runtime.js` +50/-1 (sanctioned), `math.js` +29 (primitives on number representations). | R206 |
| P4.3 | ✅ | `apply` calls the procedure itself; `case-lambda` measured and left as it is | `apply` of the primitive with two to five operands calls `R.applyList`..`R.applyList3` (`apply-expansions` in `inline.scm`), guarded, which call a compiled procedure's raw entry or a primitive with the list's elements -- up to four taken apart into the call, more spread -- and return what it returns; anything else goes to the primitive. In tail position the helper is returned while there is room, otherwise `apply`'s call (`emit-tail-apply!`); the helper's frame is counted (`APPLY_CALL_ROOM`). Compiled: a list of two 49.4 -> 19.4 ns, an argument before a list of one 104.3 -> 18.7, from tail position 51.1 -> 19.0; built ahead of time `(apply f '(a b))` 50.4 -> 12.6 ns against 10.6 direct; `benchmark:task`, the tier set, `run_modern.js` and the same-corpus lowering level. Not built: a `case-lambda` form, its dispatch 0.8 ns a call, the rest V8's inlining, which the libraries' hot ones are too large for (R207). Fixed on the way: `apply` of an improper list passed a `.` symbol, both tiers; compiled recursion through `apply` 30,000 deep overflowed the stack. JavaScript: `runtime.js` +156 (sanctioned), `apply.js` +10/-10 (a fix in a primitive). | R207 |
| P4.4 | ✅ | `match` makes no closures, a quasiquote's constant parts are made once, `equal?` and `memv` against a literal compare in place | Each SRFI 241 clause is a loop entered once, its failures a call of the loop (`prepare-clause` in `match.scm`), which the compiler places inside the procedure: a failure is a jump, a match makes no closure. A quasiquote's parts with nothing to evaluate, and a list's tail of them, are one literal (`quasi` in `expander.scm`). `equal?` against a literal of up to twelve nodes whose leaves `===` compares, and `memv`/`memq`/`member` of a literal list of up to eight, compare where written (`literal-comparison-expansions` in `inline.scm`), only where the name is fixed (`library-procedure?` in `driver.scm`). Compiled: a match reaching its third clause 26.2 -> 7.1 ns, a quasiquote's constant tail 16.4 -> 3.9, in a program `equal?` against a list of three 44.3 -> 6.0, `member` 119 -> 6.8; `symbolic-rewriter` 17.8 -> 11.1 ms under the tier (1.60x), 3% slower interpreted; `benchmark:task`, `run_modern.js`'s others, the tier set and the lowering level. Not built: Maranget decision trees, no faster than the closure-free chain written by hand (R209). JavaScript: none under `src/`. | R209 |
| P4.5 | ✅ | A procedure's locals share one frame of the expander's environment; `syntax-rules` clauses compiled at their first use | `env-extend` adds a binding to a copy of the frame it is given, so a procedure's parameters and the locals its `let`s, `letrec`s and body's definitions bind share one frame, and `env-lookup` passes a frame's symbols when looking a macro's identifier up. Each `syntax-rules` clause is compiled the first time a use tries it into a matcher and a transcriber, what the macro alone decides worked out once (`compile-clause` in `syntax_rules.scm`). Expanding the canonical programs 110.5 -> 83.2 ms (1.33x), `cond` of five 52.7 -> 37.8 us, the test files' expansion 1.28x; a lambda of 512 parameters 5.5 -> 3.1 us a variable, a body of 512 definitions 25 -> 8.0; `run_tier.js` `corpus` 1.06x, `canonical` and `tests` 1.02x; the generated code unchanged, every `benchmark:task` program the same, start-up and self-host level. Not built: a hash for a large frame, which is copied rather than changed (R211); multi-word liveness sets, whose `BigInt` work is 11 ms of a 2.7 s build (R210). JavaScript: none under `src/`. | R210, R211 |
| 179 | ✅ | A global read as `(C.v ?? G())` again, its resolver finding the cell once | Found by the eighth stocktake and bisected to P1.1 (`09db0ad`): its read, `(C ? C.v : G())` with `C` starting `null`, made calls through globals 1.08-1.42x slower. The read is `(C.v ?? G())` again, `C` starting `R.UNRESOLVED`; `G` finds the cell only while `C` is that, and answers from it after, so a global holding `'()` costs a call, 1.6 ns a read, and is never looked up again (P1.1's fix, 12.5 ns before it). `(C ?? G()).v`, tried first, left ten tail calls 1.18x and `takl` 1.07x slower than before P1.1 (R212). A-B-B-A against `037a3ff`: up front `call` 1.109x, `fixnum` 1.062x, `string` 1.054x, `list` 1.032x (`takl` 1.44x, `modular-adt` 1.27x, `puzzle` 1.26x, `fib` 1.17x, `mazefun` 1.16x); built ahead `takl` 1.31x, `puzzle` 1.29x, `triangl` 1.19x, `fib` 1.15x, `cpstak` 0.99x; `run_codegen.js` `later cells` 23.3 -> 14.8 ns, ten tail calls 122 -> 86; `run_tier.js` canonical 1.035x, tests 1.016x; self-host 72.0 -> 66.5 ms; `modern-scheme` level. JavaScript: none added; `UNRESOLVED`'s comment in `runtime.js` corrected. | R212 |
| P5.1 | ✅ | Library procedures written where they are called (`cp0.scm`); a procedure over no variables made once; the compiler's image complete | Before a procedure is lowered, a call of a library procedure whose global is taken for good is rewritten as the library's code where the call is (`cp0.scm`): the 28 compositions of `car` and `cdr`, and `map`, `for-each`, SRFI 1 `filter`, `filter-map`, `any`, `every`, `fold` of one list and SRFI 133 `vector-fold` of one vector given a lambda written in place, as the library's loop with the lambda applied in it -- the library's tests in its order, its errors raised by the library procedure itself. Taken where an imported primitive is inlined (`usable-reference?`), each global relied on taken for good, a way-back closure made from the form as written (`rewritten-lambdas`); none for DevTools. A procedure over no free variables is made once, kept on its factory. Built ahead, A-B-B-A against `fab9853`: `deriv` 1.46x, `peval` 1.18x, `modular-adt` 1.12x, `sjscompiler` 1.09x, geometric mean 1.21x. Compiled: `map` of a lambda over ten 162.1 -> 52.8 ns, `fold` 95.5 -> 19.1, `filter` 3.16x, `any` 2.94x, `cadr` and kin 1.63x, passing a procedure over no variables 8.3 -> 4.7. `benchmark:task` classes 1.000-1.161x (`call` 1.161x, `fixnum` 1.104x; `diviter` 2.01x, `deriv` 1.51x, `primes` 1.38x), the low spots 0.98-1.02x serially; `run_tier.js` canonical and corpus 1.025x; `run_modern.js` and self-host level. Not built: folding, a program's own procedures inlined, `string-for-each` and `vector-for-each`. Found R213: the build left the 42 procedures of `inline.scm` reached only through its tables out of the compiler's image, so they ran interpreted; with them in, the tier's compiling of the canonical programs 1,850 -> 1,747 ms. JavaScript: none under `src/`. | R213 |
| P5.2 | ✅ | A unit's small procedures written where they are called (`cp0.scm`); a definition over an import noted as assigning it; `exact` as a small integer | A call of a procedure defined at the top level of the caller's own unit, whose body is at most 8 forms of copyable constants, references, `if`, sequences and calls, is written as the body, its parameters bound by a `let`, 3 bodies deep. The expander notes every `set!`, second top-level definition and definition over an import as it expands them (`%environment-assigned?`), and only a variable no code expanded so far assigns is copied from; under the tier the call's global is taken for good, so code expanded later that assigns it makes the copying code fall back; built ahead, the program's procedures defined once and assigned nowhere (`unit-procedures`). `exact` of a boxed inexact integer that fits in 32 bits is `v \| 0`. Built ahead, A-B-B-A against `b476025`: `simplex` 1.70x, `compiler` 1.30x, `maze` 1.21x, `quicksort` 1.12x, `dynamic` and `modular-adt` 1.05x, `deriv`, `peval`, `sjscompiler` level. Compiled: four calls of `matrix-ref` 21.2 -> 11.9 ns, an accessor in a loop 46.8 -> 27.1. Up front `flonum` 1.079x, `continuation` 1.034x, `list` 1.028x, the others 0.984-1.004x. `run_tier.js` canonical 0.975x, corpus 0.991x: the copies grow their callers, which the tier compiles as a page runs (181). Not built: the gate's shared unit (R153), batched `new Function` (about 6% of the tier's time), summaries across libraries -- `modular-adt`'s ceiling 1.00x (R214). A guard at each copy measured `compiler` 0.94x and was dropped. JavaScript: `library.js` +78/-5, the expander's notes of what it assigns, kept on the environment beside its imports. | R214 |
| P5.3 | ✅ | A call's ending is one test of the stack's record, `compiledStack.unsettled`, not a test of the value's class and one against the sentinel | Whatever answers a call with other than a value sets the record -- `pendingCall`, through which `R.tailCall`, the control primitives and every raise make their pending calls, and `R.capture`, `R.flush`, `R.reify` and the interpreter abandoning a run for a capture -- and a call site reads it, calling `R.settleAt` only when it is set: `if ($stack.unsettled) { $t = $settle($t, $d); if ($t === $UNWIND) {...} }`. Ceiling first, 27 programs built ahead: both tests removed, unsoundly, 1.107x; the loop out of line 1.004x; the record, prototyped, 1.092x. Built, A-B-B-A against `290a80d`: built ahead 1.074x (`list` 1.085x, `fixnum` 1.124x, `call` 1.067x, `flonum` 1.062x, none slower); up front `list` 1.071-1.080x, `fixnum` 1.06x, `vector` 1.05x, `string` 1.05-1.06x; `run_tier.js` canonical 1.058x, corpus 1.032x, page 1.072x; a compiled procedure passed in 5.5 -> 3.4 ns, recursion 1.08x; `call-with-values` of procedures passed in 0.91x, each ending in a pending call the shared `settleAt` makes; self-host 64.0 -> 58.7 ms; the generated code 2.7-3.7% smaller. Not built: the gate's effect analysis and unchecked entry (R215, R153). | R215 |
| P6.1 | ✅ | Contification closed at its gate; the character predicates answer an ASCII character from its code | **Closed, not built**, 2026-12-06. A ceiling built ahead, `parsing`'s 31 lexer states that call one another merged by hand into one `for (;;) switch (state)`, their 42 tail calls of one another jumps, ran level (0.749 s against 0.750): the states are made once for each file parsed and are about 10% of its time, most of which is `scanchar` and `consumechar`. `symbolic-rewriter` has nothing to merge: its `match` failures are jumps since P4.4, and its catamorphisms' procedure calls itself, not in tail position. The profile's `char-whitespace?`, a Unicode regular expression tested on a string made from each character (7%), is fixed in place: the five character predicates answer an ASCII character from its code, `parsing` 1.075x built ahead (0.699 s against 0.752). | R216 |
| P6.2 | ✅ | A `call/cc` whose continuation only escapes compiled as a region an escape returns to, not as a capture | `escape.scm` finds, after cp0, the `call/cc`s whose `k` is only called, handed to a procedure of the unit's that only calls it, or free in lambdas that run within the call's extent, `guard`'s among them; each is a call of `R.callWithEscape`, and `(k v)` goes back to the region's winds and handlers and answers the unwind sentinel, which every compiled frame passes on without saving itself. A region saved by a capture or a move is found by its token by the driver or run holding it; JavaScript between is passed by a throw. Built ahead, A-B-B-A: `fibc` **9.84x**, `ctak` **2.44x**, `puzzle` 1.11x, `symbolic-rewriter` 1.05x, `maze` and `quicksort` level; compiled, a `guard` whose body returns 1.72x (`255 -> 148 ns`), one that raises 8.41x, one 20 calls deep 3.88x; an `async-lambda` call with no wait 4.99x (`723 -> 145 ns`). `ctak` short of the gate's 18x: its site in tail position stays a capture (R219, 184). | `CHANGES.md`; R218, R219 |
| P6.3 | ✅ | Tail-filling list builders, trampoline registers and lighter closures closed at their gate | **Closed, not built**, 2026-12-06. By hand, built ahead: a list copied when a saved frame resumes fails task 176's test of a returned list changed before a second return, and a copy at every save is what keeping it costs; `nboyer` filling tails 1.016x, `compiler`'s `merge` and `split` not in its profile, `map` 0.6% of it. `map` filling tails is 1.4-2.1x faster an element, `deriv` 1.17x with its own `map` so written (185). `cpstak` reaches the trampoline 22 times an iteration among 63,609 calls. Closures as plain function expressions level; without their `$RAW` store `cpstak` 1.09x, `quicksort` 0.92x, 0.992x over 24 programs. | R220 |
| P6.4 | ✅ | Procedures on raw doubles calling one another; loops on complex numbers as pairs of raw doubles; loops that write vectors, reading first | Three parts, 2026-12-06 to 2026-12-07. A procedure that only computes has a second entry on raw doubles, entries calling one another through a key on the callee (`raw.scm`): `ray` 4.43x built ahead. A loop over an inexact complex number holds it as its two parts in its copy on raw doubles, the arithmetic in the runtime's order (`complex.scm`): `mbrotZ` 5.7x. A loop that computes with elements of a vector it writes is rewritten for its copy to read each such element as a double before the iteration's first write, a read after a write moved above it only where their indices differ by a nonzero constant or by locals tested on entry, a way out through a call a leave (`writes.scm`): `fft` 3.45x, within 4% of the hand copy. The other programs' code unchanged by the second and third parts. `Float64Array` vectors not built: the gate's copy stored boxes too, and `fft`'s vector is a global. | R221, R222 |
| 185 | ✅ | `map` filling its list's tails, under R7RS's guarantee rather than task 176's | **Built, measured and not kept**, 2026-12-07. `map` and cp0's rewriting of it added each pair after the last, testing that the last pair's tail was still `map`'s own symbol and copying the list built so far where a continuation had returned to the loop. Built ahead, `deriv` 1.04x, `peval` 1.02x, eight others level; the library's `map` 1.05-1.15x, its rewrite 1.12-1.16x; with nothing compiled `deriv` 1.32x slower, `peval` and `matrix` 3%; the libraries' table +0.6% gzipped. The user kept the reversing `map` and task 176's guarantee; `src/` is as it was. `run_codegen.js` gains a `map` group. | R223 |
| P7.2 | ✅ | A faster interpreter: primitives applied in place, locals in slots, a `let` made no procedure | Asked for by the user 2026-12-07, closing 125. A primitive applied as an operand or an `if`'s test is called where its value is wanted, its operands too, a pending call or an unwind finished on the trampoline with the waiting applications put beneath it (`applyInPlace` in `frames.js`). A call's and a `letrec`'s variables are slots of the array the call was evaluated into, laid out by the assembler (`FrameShape`, `LocalFrame`), each local reference a depth and a slot, a definition not yet made looked up around its frame. A lambda applied where it is written, every `let`, is applied as itself. Ten canonical programs, interpreted, 1.41x (`conform`) to 3.08x (`earley`); with nothing compiled 1.60x to 2.90x; `run_evaluator.js`'s kernels 1.69-3.90x. The closure-threaded half not built: the trampoline's dispatch, which it would keep, is what is left. `tests/tiers/local_frame_tests.scm` (35 tests, both tiers). JavaScript +752/-52, the evaluator. | `CHANGES.md` |

## Decided, so not open

- **The interpreter's speed matters.** Decided by the user 2026-12-07, in asking for P7.2: the
  evaluator is what `--no-compile`, the REPL and the debugger run, everything interpreted, so it is
  worth making faster where it is, the trampoline and heap frames that full continuations need
  kept. Built as P7.2; the closure-threaded interpreter it named was not needed for what it won and
  would keep the trampoline.

- **`map` builds its list reversed and reverses it, keeping task 176's guarantee.** Decided by the
  user 2026-12-07, closing 185. A `map` returned to again through a continuation builds its second
  list from the values computed the first time, whatever the program has done since to the list an
  earlier return gave, where R7RS asks only that the earlier list be left as it is; Gambit, Guile,
  Chibi, Hoot and Racket's `r7rs` promise the same. Filling tails under R7RS's guarantee was built
  and measured: built ahead `deriv` 1.04x and the rest within 2%, with nothing compiled `deriv` 1.32x
  slower (R223). Worth reopening only for a way of filling tails that costs nothing interpreted.

- **`reverse` is JavaScript, as `append` is.** Decided by the user 2026-12-02, for 176. The loops
  that build a list -- `map` and the rest of `list.scm`'s, the expander's, `syntax-rules`' and the
  lowering's walks -- build it reversed and reverse it once, and with nothing compiled a reversal in
  Scheme was a second interpreted pass as dear as the loop, which no form of it in Scheme avoided
  (175). The decision is for `reverse`; another procedure over a whole list would need its own.

- **The calling convention stays as it is: a procedure tests its own arity with `arguments.length`.**
  Decided by the user 2026-11-28, closing 150. SpiderMonkey makes an `arguments` object for the test
  on every call, which strict code still pays -- `deriv` in Firefox 1.15 times its time with no test
  (R184) -- and only the caller passing the count removes it, at 3% on V8 in isolation and a change
  to every path that calls a raw entry. A rest parameter in its place cost Chrome up to 4% and left
  `cpstak` unfinished there.

- **An integer read from a record's field keeps its lookup.** Decided by the user 2026-11-28: an
  accessor of a field holding an integer takes 8.1 ns against 3.7-4.0 for one holding a symbol, the
  difference `storedToScheme`'s lookup of the inexact integers Scheme stored, which storing them
  boxed would remove; JavaScript reading the record would then see a box, not a number. Not worth
  that cost.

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
