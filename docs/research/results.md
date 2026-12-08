# Measured results

Raw material for an evaluation section: what Scheme-JS's compiler has been measured to do, how it was
measured, and where the measurements are weak. Nothing here was re-measured for this document; every
figure is quoted from a record in the repository, with a link to the line it comes from. Where this
document computes something from recorded figures (a ratio of two recorded times), it says so.

Compiled from the branch `compiler-investigation` at `4f6d37d`, whose last commit is dated 2026-10-18;
nothing was committed between then and 2026-11-06, when this was written. The fourth stocktake, of
2026-11-07 at `3470f85`, was added on 2026-11-07 (§4); the third's figures are kept in §3.2 as history.

**Reading the ratios.** The sources use three conventions, and this document keeps each where it quotes:

- **Ours over theirs** (the stocktakes' cross-implementation tables): our time divided by theirs; above
  1, ours is slower. `5.26x` against Chez means Chez takes 1/5.26 of our time.
- **Times faster** (the stocktakes' *progression* and *what moved* tables, most task outcomes): the
  earlier or slower time over the later; above 1 is a gain.
- **New over old** (task 43's table only): the later time over the earlier; below 1 is a gain.

Every class figure is a **geometric mean over the programs both columns ran**, with that count in
parentheses where the source gives it. Of the usual means, only the geometric one ranks two
implementations the same whichever one the times are divided by (Fleming and Wallace 1986,
`fleming1986lie`). What it gives up is tracking total running time, which Smith (1988,
`smith1988single`) argued a single figure should; here a total would mean little, since each program's
size is the suite's choice rather than a workload's, so the longest-running programs would decide it.
The project never blends classes into one number
([r7rs_benchmark_results.md:17](../r7rs_benchmark_results.md#L17)); there is no overall figure anywhere
in its records.

---

## 1. Method

### 1.1 Machine and software

Every recorded result was taken on one machine: an Apple M1 Pro, 10 cores, 16 GB, macOS (Darwin 25.6.0),
Node v24.11.1 ([stock-2026-11-07.md:3](../../benchmarks/results/stock-2026-11-07.md#L3),
[performance_baseline.md:7](../performance_baseline.md#L7)). Each stocktake's records open with a
`session` line naming the machine, load, commit and every implementation's version
([compare_r7rs.js:58](../../benchmarks/compare_r7rs.js#L58)).

| implementation | version (2026-10-16, 2026-10-17 and 2026-11-07 sessions) | source |
|---|---|---|
| Node (runs ours, Gambit's JavaScript, BiwaScheme, LIPS, plain JavaScript) | v24.11.1 | [stock-2026-11-07.md:6](../../benchmarks/results/stock-2026-11-07.md#L6) |
| Gambit | 4.9.5, Homebrew, configured for `gcc-13`, run with a `gcc-13 -> gcc-16` shim | [stock-2026-11-07.md:7](../../benchmarks/results/stock-2026-11-07.md#L7), [L3](../../benchmarks/results/stock-2026-11-07.md#L3) |
| Racket CS | 8.6, with the `r7rs` package at `dfe5a96` | [stock-2026-11-07.md:8-9](../../benchmarks/results/stock-2026-11-07.md#L8) |
| Chez Scheme / Petite Chez | 10.4.1 | [stock-2026-11-07.md:10](../../benchmarks/results/stock-2026-11-07.md#L10) |
| Chibi | 0.12.0 | [stock-2026-11-07.md:11](../../benchmarks/results/stock-2026-11-07.md#L11) |
| Guile | 3.0.11 | [stock-2026-11-07.md:12](../../benchmarks/results/stock-2026-11-07.md#L12) |
| Kawa | 3.1.1 on Java 26.0.1 (OpenJDK 64-bit server VM) | [stock-2026-11-07.md:13-14](../../benchmarks/results/stock-2026-11-07.md#L13) |
| BiwaScheme | 0.7.5 | [stock-2026-11-07.md:15](../../benchmarks/results/stock-2026-11-07.md#L15) |
| LIPS | 1.0.0-beta.23.1 | [stock-2026-11-07.md:16](../../benchmarks/results/stock-2026-11-07.md#L16) |

### 1.2 Programs

**The canonical suite.** 51 programs vendored from `ecraven/r7rs-benchmarks` at upstream commit
`85f6acdc4cc4e2b857f307ba56bd0ba931dcccd1` ([UPSTREAM_COMMIT](../../benchmarks/r7rs/UPSTREAM_COMMIT)),
which upstream says were "taken with kind permission from the Larceny project, based on the Gabriel and
Gambit benchmarks" ([benchmarks/r7rs/README.md:3](../../benchmarks/r7rs/README.md#L3)). They were adopted
on 2026-09-18 because the project's own eight microbenchmarks had been found fitted to the optimizations
chosen against them (R20, below; [README.md:12](../../benchmarks/r7rs/README.md#L12)). A 52nd program,
`sjscompiler`, is this implementation's own compiler run as a benchmark (below). A 53rd entry, `read0`, is
kept but blocked. Each program belongs to one **workload class** ([manifest.js:77](../../benchmarks/r7rs/manifest.js#L77)):

| class | programs | count |
|---|---|---|
| call | `fib`, `tak`, `takl`, `ack`, `cpstak`, `deriv`, `divrec`, `diviter` | 8 |
| fixnum | `sum`, `primes`, `nqueens`, `puzzle` | 4 |
| bignum | `pi`, `chudnovsky` | 2 |
| flonum | `fibfp`, `sumfp`, `mbrot`, `mbrotZ`, `fft`, `simplex`, `pnpoly`, `ray`, `nucleic` | 9 |
| list | `browse`, `destruc`, `peval`, `scheme`, `maze`, `mazefun`, `quicksort`, `conform`, `earley`, `graphs`, `lattice`, `nboyer`, `sboyer`, `paraffins`, `compiler`, `sjscompiler`, `triangl`, `equal` | 18 |
| vector | `array1`, `bv2string`, `matrix`, `gcbench` | 4 |
| string | `string`, `read1`, `parsing`, `slatex` (and `read0`, blocked) | 4 |
| continuation | `ctak`, `fibc`, `dynamic` | 3 |

(Counted from [manifest.js:92-284](../../benchmarks/r7rs/manifest.js#L92).) `--profile default` runs 46
programs, leaving out the six marked `slow` (`ray`, `nucleic`, `conform`, `triangl`, `equal`, `gcbench`);
`--profile full`, which every stocktake used, runs all 52 ([manifest.js:297](../../benchmarks/r7rs/manifest.js#L297)).

- **Sizes are the manifest's, not upstream's.** Canonical `fib` is five repetitions of `fib(40)`, 143 s
  in Gambit's interpreter, so programs out of reach take replacement parameters, written out in the
  manifest, **each with its expected result derived from Gambit**, never from this implementation's own
  output ([README.md:64-80](../../benchmarks/r7rs/README.md#L64)). Results are therefore not directly
  comparable with upstream's published tables ([r7rs_benchmark_results.md:1239](../r7rs_benchmark_results.md#L1239)).
- **Program provenance and checks.** Each run checks its own answer (`run-r7rs-benchmark` in upstream's
  `common.scm`). `slatex`'s check accepts any answer, as upstream's does
  ([README.md:111](../../benchmarks/r7rs/README.md#L111)). `equal` does its work once whatever count it is
  given, so since 2026-10-15 it runs at a count of one (`ignoresCount`;
  [manifest.js:224](../../benchmarks/r7rs/manifest.js#L224), R157).
- **`compiler`** is Gambit's compiler, vendored at the pinned commit on 2026-10-07: 11,199 lines and
  1,346 definitions ([compiler_findings.md:3686](../compiler_findings.md#L3686)).
- **`sjscompiler`** is Scheme-JS's own compiler, made from `src/compiler/` by
  `benchmarks/r7rs/sjscompiler/make.scm`, compiling the 62 procedures of its own lowering pass to
  JavaScript, 348,437 characters an iteration ([r7rs_benchmark_results.md:632](../r7rs_benchmark_results.md#L632)).
  Every Scheme runs the same compiler on the same input; each gets the 26 SRFI 1, 151 and 152 procedures
  the compiler calls from its own SRFI implementations where they work, else Scheme-JS's portable Scheme,
  else SRFI 151's reference implementation; the compiler's weak tables are association lists in every
  Scheme, Scheme-JS included ([README.md:117-159](../../benchmarks/r7rs/README.md#L117),
  [r7rs_benchmark_results.md:703-715](../r7rs_benchmark_results.md#L703)).

**The Stage 0 programs.** Eight programs written for this project on 2026-09-18 (`fib`, `tak`,
`oddeven`, `nqueens`, `ctak`, `contfib`, `btsearch`, `threads`), seven after the set in Thivierge and
Feeley's SFP 2012 paper, written from its descriptions, plus `threads10` transcribed from its Figure 15 on
2026-10-07 ([performance_baseline.md:23-29](../performance_baseline.md#L23)). They are the history
behind the Stage 0-2b figures and no longer decide anything ([performance_baseline.md:42-65](../performance_baseline.md#L42)).

**The corpus.** Other people's R7RS code, pinned in [benchmarks/corpus/manifest.json](../../benchmarks/corpus/manifest.json)
(read 2026-09-27): 66 sources, 11 git repositories at commits and 55 Snow-Fort packages checked by
SHA-256; 24 measured, 42 dependencies (counted from the manifest). Downloads are never committed;
`benchmarks/corpus/fetch.js` fetches exactly what the manifest records
([corpus_decline_results.md:16-18](../corpus_decline_results.md#L16)).

### 1.3 Configurations of Scheme-JS

Each runs a program in a process of its own under a wall-clock budget
([r7rs_columns.js:6-19](../../benchmarks/lib/r7rs_columns.js#L6),
[r7rs_harness.js:39-55](../../benchmarks/lib/r7rs_harness.js#L39)):

| column | what it is |
|---|---|
| `sjs-main` | `main`'s interpreter, from a copy of `main`'s tree at `00e8359` (2026-09-21), from before the compiler effort, no debugger attached |
| `sjs-pure` | nothing compiled: the shipped tables emptied, so the library system's own seed (reader, expander, library system, `(scheme core)`) runs interpreted along with the program |
| `sjs-interp` | the system as shipped, every library restored compiled from its prebuilt table, the program interpreted (`node repl.js --no-compile`) |
| `sjs-tier` | the compiler tier attached as `node repl.js` runs a program; its compiling is inside the timed region |
| `sjs-upfront` | every definition of the program compiled as it is defined, before the timed loop starts; "no user's program is run so" |
| `sjs-ahead` | the program built once with `node repl.js --build PROGRAM -o OUT.mjs` and run as `node OUT.mjs` |
| `sjs-libsrc` | the libraries interpreted from source, the seed compiled: what the harness called "the interpreter" before 2026-10-12 |

Since 2026-10-15 every configuration but `sjs-main` is given each program **closed**, as the CLI runs a
user's: its own `(import ...)` first, then the harness's input as a quoted list and a `read` over it
([README.md:40-62](../../benchmarks/r7rs/README.md#L40), task 132). **Every figure of ours before
2026-10-15 is of open programs** ([r7rs_benchmark_results.md:500-509](../r7rs_benchmark_results.md#L500)).

### 1.4 The other implementations

Each is given the program as upstream's runner gives it, with upstream's vendored preludes and postludes,
but where noted ([r7rs_columns.js:22-58](../../benchmarks/lib/r7rs_columns.js#L22),
[README.md:217-245](../../benchmarks/r7rs/README.md#L217)):

| column | how it runs (from `r7rs_columns.js`) |
|---|---|
| `gambit-gsi` | `gsi FILE`, upstream's Gambit prelude ([L421](../../benchmarks/lib/r7rs_columns.js#L421)) |
| `gambit-js` | built once with `gsc -target js -exe`, run by the same Node as ours ([L426](../../benchmarks/lib/r7rs_columns.js#L426)) |
| `gambit-c` | built once with `gsc -exe` with upstream's `(declare (standard-bindings) (extended-bindings) (block))`, safe mode, plus `-D___SUPPORT_MULTIPLE_C_COMPILERS` ([L436](../../benchmarks/lib/r7rs_columns.js#L436), [r7rs_benchmark_results.md:930](../r7rs_benchmark_results.md#L930)) |
| `racket`, `racket-jit`, `racket-interp` | `racket`, compiling on load (not `raco make`), with `PLT_CS_JIT=1` or `PLT_CS_INTERP=1` for the last two; Racket's own libraries are machine code in every mode ([L455](../../benchmarks/lib/r7rs_columns.js#L455)) |
| `chez` | `chez --optimize-level 2 --program FILE`, on upstream's **Petite** wrapper (R6RS plus the few R7RS names), since Chez 10 has no R7RS libraries ([L471](../../benchmarks/lib/r7rs_columns.js#L471)) |
| `petite` | Petite Chez, the interpreter, as upstream runs it |
| `chibi` | `chibi-scheme` |
| `guile` | `guild compile -O3`, the result loaded; `guile-interp` runs the source with Guile's compiling off ([L488](../../benchmarks/lib/r7rs_columns.js#L488)) |
| `kawa` | `kawa --full-tailcalls FILE`, a prelude of ours that only names it ([L505](../../benchmarks/lib/r7rs_columns.js#L505)) |
| `biwascheme`, `lips` | preludes of ours, the program without its imports, its input as data ([L509](../../benchmarks/lib/r7rs_columns.js#L509)) |
| `plain-js` | hand-written JavaScript for seven programs: `fib`, `tak`, `ack`, `fibfp`, `sum`, `sumfp`, `nqueens` ([plain_js_kernels.js:26-83](../../benchmarks/r7rs/plain_js_kernels.js#L26)) |

The report groups each configuration of ours with the implementations it is fairly compared to
([r7rs_columns.js:555-581](../../benchmarks/lib/r7rs_columns.js#L555)): the interpreters (ours: `main`,
`pure`, `interp`) with BiwaScheme, LIPS, `gsi`, Racket's interpreter mode, Petite, Chibi and Guile's
interpreter; the tier with Racket's JIT mode, Guile and Kawa; ahead of time and up front with Gambit's
JavaScript and plain JavaScript; ahead of time with Racket, Chez and Gambit's C, "for scale".

### 1.5 The timing protocol (`benchmarks/compare_r7rs.js`)

As the code runs it:

1. **Timed inside the program**, by upstream's `run-r7rs-benchmark` with R7RS `current-jiffy`, for every
   implementation alike: process start, loading and compiling before the clock are outside it
   ([compare_r7rs.js:37-41](../../benchmarks/compare_r7rs.js#L37)). For `sjs-tier` the tier's compiling
   *is* inside it ([r7rs_harness.js:48](../../benchmarks/lib/r7rs_harness.js#L48)).
2. **One run per process**, each under a budget of 180 s ([compare_r7rs.js:110](../../benchmarks/compare_r7rs.js#L110)).
3. **Calibration** to a target of 1 s ([L108](../../benchmarks/compare_r7rs.js#L108)): a run under half the
   target is discarded and the count raised (at least doubled), up to four rounds
   ([r7rs_protocol.js:540-561](../../benchmarks/lib/r7rs_protocol.js#L540)); a column starts from a
   fraction of the count a column of similar speed needed (`HINTS`, [compare_r7rs.js:145](../../benchmarks/compare_r7rs.js#L145)).
   **The calibrating run that reaches the floor is kept as the first sample** ([L324](../../benchmarks/compare_r7rs.js#L324)).
4. **Samples**: five in all when a run takes under 10 s, three under 60 s, one beyond
   ([L185](../../benchmarks/compare_r7rs.js#L185)), the columns taking turns round by round so drift falls
   on all alike ([L330](../../benchmarks/compare_r7rs.js#L330)).
5. **The cell is the median** of its samples ([L341](../../benchmarks/compare_r7rs.js#L341)), reported per
   iteration, marked when its spread (largest over smallest sample) exceeds 1.15
   ([L124](../../benchmarks/compare_r7rs.js#L124)) or when the run spanned fewer than 500 ticks of the
   implementation's clock ([r7rs_protocol.js:577](../../benchmarks/lib/r7rs_protocol.js#L577)).
6. **Load**: the one-minute load average is recorded with every run and a warning printed before a program
   when it exceeds half the cores ([compare_r7rs.js:117](../../benchmarks/compare_r7rs.js#L117)).
7. **Everything is kept**: every run, calibrating ones included, as a line of JSON (count, the time the
   program printed, wall time, load, result lines, failure), with `build` and `cell` records
   ([README.md:252-263](../../benchmarks/r7rs/README.md#L252)).
8. **Summaries**: per class, the geometric mean over programs both columns ran of our time over theirs
   ([r7rs_compare.js:66](../../benchmarks/lib/r7rs_compare.js#L66)).

`benchmarks/run_r7rs.js`, the older single-implementation harness, takes **one** measurement per tier:
the calibration run that first reaches half the target, at a 120 s budget
([run_r7rs.js:66](../../benchmarks/run_r7rs.js#L66), [L117](../../benchmarks/run_r7rs.js#L117)), and
summarizes per class as a geometric mean of the per-program speed-ups.

### 1.6 The other measuring instruments

| harness | what it measures, as the code runs it |
|---|---|
| [`run_tier.js`](../../benchmarks/run_tier.js#L1) | Programs run once, start to end, as a page runs them (libraries restored from their tables, the tier attached, each top-level form through `runTopLevel`), over four sets: `canonical`, `tests` (the repository's Scheme test files, run after their harness), `corpus` (the corpus's own test programs), `page` (three synthetic programs in a page's shapes, `benchmarks/tier_programs/`). Reports the whole run, the time in the tier's hooks, names compiled, and the same run without the tier; best of 3 runs ([L113](../../benchmarks/run_tier.js#L113)), each in a fresh interpreter; `--policies` interleaves policy variants round by round. This set, not the canonical suite, decides anything about what compiling costs or when the tier compiles ([compiler_plan.md:41](../compiler_plan.md#L41)). |
| [`run_codegen.js`](../../benchmarks/run_codegen.js#L1) | Construct-level: a loop calling one small procedure with an argument read from a global, minus the same loop around a procedure returning 1, in ns a call; best of 5 runs ([L50](../../benchmarks/run_codegen.js#L50)) of 200,000 calls compiled and 1/20 as many interpreted ([L57](../../benchmarks/run_codegen.js#L57)); totals compared across tiers. 17 groups (`case`, `arithmetic`, `division`, `characters`, `records`, `nested loops`, `optional`, `vectors`, `tail-calls`, `calls`, `closures`, `javascript-calls`, `output`, `recursion`, `self-loops`, `deep-recursion`, `captures`). A code-generation change also gets a group here ([compiler_plan.md:32](../compiler_plan.md#L32)). |
| [`run_startup.js`](../../benchmarks/run_startup.js#L1) | Median of 9 starts ([L45](../../benchmarks/run_startup.js#L45)), each a fresh process or browser context: `node -e ""`, the CLI evaluating `1` with and without the tier, a Node process phase by phase, and a page in headless Chrome until its first `text/scheme` script runs and until the compiler arrives. |
| [`run_ahead_startup.js`](../../benchmarks/run_ahead_startup.js#L1) | Six small programs built ahead of time against the same programs run normally: size (raw and gzipped), Node spawn-to-exit, a page from navigation to finish; medians. |
| [`run_ahead.js`](../../benchmarks/run_ahead.js#L1) | The canonical suite built ahead of time at the tier's calibrated count, time per iteration compared with the tier's. |
| `run_bundle.js` | The canonical suite through the page's entry, source modules against `dist/scheme.js`, in Node and headless Chrome (task 102). |
| [`run_self_host.scm`](../../benchmarks/run_self_host.scm#L1) (`npm run benchmark:self-host`) | The compiler's `lower-lambda` over a corpus of lambdas, in three loads of the compiler's library (interpreted; compiled over an interpreted library; compiled with the library compiled), 3 passes each, answers checked to agree. |
| `run_macro.js` | The repository's Scheme test files as a transfer check, per-file geometric mean (R21). |
| [`record_progress.js`](../../benchmarks/record_progress.js#L1) | The Stage 0 programs, 5 runs each, appended to `benchmarks/history.json` and rendered into [performance_progress.md](../performance_progress.md); used for Stage 0 and Stage 1 only. |
| `decline_reasons.js`, `run_escapes.js`, `run_coverage.js`, `run_interop.scm`, `run_debugger.js`, `run_hash_tables.js` | Why the tier declines what it declines (corpus), the cost of an escaping capture, how concentrated a suite is on the compiler's inline expansions, interop calls, the debugger not stopping, hash tables. |

Two rules govern how these are used ([compiler_plan.md:32-58](../compiler_plan.md#L32)): a code-generation
change ships when it **improves at least one class and regresses none**
([r7rs_benchmark_results.md:1196](../r7rs_benchmark_results.md#L1196)); before designing, a **ceiling**
(an unsound prototype bounding the gain) and a **profile**; before and after are **two copies of the
repository side by side**, never a copy against the repository (R142).

### 1.7 Where the documents and the code disagree

The code wins in each case; these are listed for whoever writes the method section.

1. **"The first run is thrown away."** [r7rs_benchmark_results.md:910](../r7rs_benchmark_results.md#L910)
   (the September section) and the comment at [run_r7rs.js:105](../../benchmarks/run_r7rs.js#L105) say
   the calibration run is discarded. The code discards only calibration runs shorter than half the target;
   the run that reaches it is returned as the measurement ([r7rs_protocol.js:523](../../benchmarks/lib/r7rs_protocol.js#L523),
   [L547](../../benchmarks/lib/r7rs_protocol.js#L547)), and `run_r7rs.js` takes no further sample
   ([run_r7rs.js:117](../../benchmarks/run_r7rs.js#L117)). In `compare_r7rs.js` it is the first of the
   cell's samples ([L324](../../benchmarks/compare_r7rs.js#L324)). Since every run is a fresh process, no
   run is warm in either harness.
2. **"The `(import ...)` form is removed."** The header of [r7rs_harness.js:25](../../benchmarks/lib/r7rs_harness.js#L25)
   still says so; the code has run programs closed, imports kept, since task 132
   ([r7rs_harness.js:178](../../benchmarks/lib/r7rs_harness.js#L178)).
3. **"A program compiled ahead of time has no reader"** ([run_ahead.js:17](../../benchmarks/run_ahead.js#L17)):
   since task 100 a program that reads has the reader compiled in
   ([compiler_plan_completed.md:97](../compiler_plan_completed.md#L97)).
4. **"45 of its 52 in a default run"** ([performance_baseline.md:48](../performance_baseline.md#L48)):
   the manifest's default profile now selects 46 (since `sjscompiler` was added, 2026-10-14).
5. **"0.16-0.88 its time"** against Gambit's JavaScript ([r7rs_benchmark_results.md:221](../r7rs_benchmark_results.md#L221)):
   the report's bignum class is 0.016 ([stock-2026-10-17.md:120](../../benchmarks/results/stock-2026-10-17.md#L120)),
   so the range is 0.016-0.88. (Both in the 2026-10-17 section; the 2026-11-07 section gives the range
   right, 0.015-0.78, [r7rs_benchmark_results.md:105](../r7rs_benchmark_results.md#L105).)
6. **"0.41-0.70 times BiwaScheme's time"** for the interpreter ([r7rs_benchmark_results.md:205](../r7rs_benchmark_results.md#L205)):
   the report's continuation class is 0.73 over two programs ([stock-2026-10-17.md:91](../../benchmarks/results/stock-2026-10-17.md#L91)).
   The 2026-11-07 section has 0.41-0.74, which agrees with its report
   ([r7rs_benchmark_results.md:89](../r7rs_benchmark_results.md#L89)).
7. **LIPS "28 programs as before"** ([r7rs_benchmark_results.md:164](../r7rs_benchmark_results.md#L164)): it
   ran 27 in each earlier stocktake ([stock-2026-10-16.md:45](../../benchmarks/results/stock-2026-10-16.md#L45)),
   28 in the third, `lattice` now within budget. In the fourth it ran 28 again, `mbrot` within the budget
   and `lattice` over it ([r7rs_benchmark_results.md:144](../r7rs_benchmark_results.md#L144)).

---

## 2. The starting point (R0)

Measured 2026-09-18 on the machine above, Node v24.11.1, before any optimization
([compiler_findings.md:70-81](../compiler_findings.md#L70)). `fib(30)`, the same naive definition in each:

| system | `fib(30)` | relative to Scheme-JS |
|---|---|---|
| Racket CS (compiled) | 6.3 ms | 1000x faster |
| plain JavaScript on V8 | 10 ms | 650x faster |
| JavaScript, every value heap-boxed | 23 ms | 280x faster |
| JavaScript, `BigInt` arithmetic throughout | 28 ms | 230x faster |
| Gambit `gsi`, an interpreter | ~240 ms | 27x faster |
| **Scheme-JS (the interpreter)** | **6,524 ms** | — |

- **Where the time went**: a CPU profile of `fib(25)` put about 95% of the run in interpretive overhead
  and about 2.3% in arithmetic: `AppFrame.step` 23.2%, megamorphic dispatch 12.0%, AST node steps 11.5%,
  the trampoline 6.9%, environment lookup 5.9% ([compiler_findings.md:96-111](../compiler_findings.md#L96)).
  A second profile put evaluator overhead at 83.8% and primitive work at 2.8%
  ([performance_baseline.md:116-131](../performance_baseline.md#L116)).
- **One operator was worth 1.93x**: `<` was a variadic Scheme procedure; `fib(25)` 584 ms with it,
  303 ms with the binary primitive ([compiler_findings.md:137-145](../compiler_findings.md#L137)).
- **Start-up was not a problem**: 52 ms module import plus ~30 ms for 2,295 lines of bootstrap Scheme
  ([compiler_findings.md:149](../compiler_findings.md#L149)).
- **The numeric tower was judged "~3x, not the story"** from the two boxing rows. Later overturned for
  arbitrary-precision work (R29) and then explained differently again (R119); see §3.
- **Against other Schemes, Stage 0 programs at `quick` sizes**: 20-28x slower than Gambit's interpreter,
  21x to 2,646x slower than Racket CS; continuation programs relatively less bad (40-140x Racket) than
  plain calls (~1,400x) ([performance_baseline.md:89-109](../performance_baseline.md#L89)).
- **Step counts**: `fib(18)` cost 338,619 evaluator steps, about 40 a call
  ([performance_baseline.md:148](../performance_baseline.md#L148)).

---

## 3. Progress over time

### 3.1 Milestones, with before and after

Each row's figure is as its source states it; conditions are those of §1.1 unless named. Methods changed
along the way (what "the interpreter" meant; open then closed programs; Stage 0 programs then the
canonical suite), so figures in different rows are generally **not** comparable with each other (§7).

| date | milestone | measured | source |
|---|---|---|---|
| 2026-09-18 | Stage 1: the interpreter's representation | Stage 0 programs 2.57x geometric mean (`fib(25)` 593 → 136 ms); dispatches 2.68-5.67x fewer; the gap to `gsi` ~26x → ~8x; `fib(30)` 6,524 → 1,650 ms. The plan had predicted 10-30x. | [performance_progress.md:24-35](../performance_progress.md#L24), R4 [L265](../compiler_findings.md#L265), R7 [L305](../compiler_findings.md#L305), R8 [L315](../compiler_findings.md#L315) |
| 2026-09-18 | Stage 2a: the calling-convention bake-off | Two prototype compilers, median of 7, `quick` sizes: geometric mean over the interpreter **A (explicit frame stack) 13.0x, B (native stack, trampolined tail calls, cooperative unwind) 17.5x**; B up to 3.3x faster on calls, A 1.2-1.5x faster on capture-heavy programs; a 12-deep recursion shows 1 JavaScript frame under A and 13 under B; B's code 4.09x larger (95,008 against 23,244 bytes). B chosen. Re-measured 2026-11-07 at the same commit in 20 processes: A 13.0x (12.6-13.2), B 17.7x (17.3-18.0), every program on the same side. | R10 [L333-349](../compiler_findings.md#L333), R11 [L356-364](../compiler_findings.md#L356), R12 [L375-378](../compiler_findings.md#L375); [bakeoff-variance-2026-11-07.md](../../benchmarks/results/bakeoff-variance-2026-11-07.md) |
| 2026-09-18 | Stage 2b.1: the first tier | 5.35x geometric mean over the Stage 1 interpreter on four programs; `fib` 593 → 25 ms since Stage 0 | R17 [L447](../compiler_findings.md#L451) |
| 2026-09-18 | 2b.1b: primitives inlined | ~12x where the tier applies; `fib` 593 → ~8 ms (70-75x since Stage 0); primitives 0.0% of the compiled profile | R18 [L472](../compiler_findings.md#L476) |
| 2026-09-18 | The validity review | the ~12x was 1.39x per-file geometric mean on the repository's own Scheme test files; 98.0% of the microbenchmarks' calls landed on an inlined primitive against 34.2% in the test files; standing against `gsi` transferred (7-14x micro, 13.8x real code) | R20 [L494-503](../compiler_findings.md#L498), R23 [L549-558](../compiler_findings.md#L553) |
| 2026-09-18/19 | The canonical suite's first run | the sound (unit-level) continuation guard compiled something in **0 of 41** programs, the unsound one in 41: every tier figure so far was taken unsoundly; nine programs gave wrong answers under the tier (a boundary conversion); bignums the worst class at 52.8x `gsi` | R28 [L689-694](../compiler_findings.md#L693), R26 [L618](../compiler_findings.md#L622), [compiler_findings.md:155](../compiler_findings.md#L155) |
| 2026-09-19 | Increment 2c′: `letrec` a core form | tier over interpreter, by class: fixnum 1.01x → 11.95x, flonum 1.30x → 8.94x, vector 1.01x → 4.32x, list 1.09x → 1.60x; `nqueens` 0.97x → 27.0x. Overturned R29 ("the tier is a control-flow optimizer"), drawn while every named-`let` loop was uncompilable. | R39 [L1130-1150](../compiler_findings.md#L1139) |
| 2026-09-19 | 2b.2: resumable twins and the capture protocol | compiled frames take part in captured continuations; twin cost 2.06x per nesting level (lambda lifting later made it linear) | R40-R44 [L1205-1452](../compiler_findings.md#L1218) |
| 2026-09-20 | The library underneath | the lowering pass in Scheme ran 808 ms a pass over an interpreted standard library and 75 ms over a compiled one (10.8x) | R45 [L1466-1471](../compiler_findings.md#L1479) |
| 2026-09-21 | Coverage, not code generation | tier over interpreter by class went call 5.70x → 21.79x, list 1.92x → 10.14x, flonum 2.95x → 10.18x, continuation 1.00x → 3.18x; "not one of these gains came from changing how code is generated" | [r7rs_benchmark_results.md:1128-1150](../r7rs_benchmark_results.md#L1128), R46-R48 |
| 2026-09-21..26 | Code generation (tasks 18-27) | compiled over interpreted tier, commit `803ed49`, loaded machine: flonum 126.48x, call 86.70x, fixnum 58.47x, vector 39.08x, list 24.46x, continuation 4.32x, bignum 1.23x, string 1.04x | [r7rs_benchmark_results.md:1108-1121](../r7rs_benchmark_results.md#L1108) |
| 2026-09-27 | First comparison of compiled code with other Schemes (task 36) | ours over theirs, default sizes: against Gambit compiled to JavaScript call 0.89x, fixnum 1.10x, flonum 0.27x, string 0.04x, vector 1.20x, list 0.60x, bignum 1.65x, continuation 2.59x; against plain JavaScript call 2.5x, fixnum 6.3x, flonum 2.6x; `fib` 2.9x | [r7rs_benchmark_results.md:957-976](../r7rs_benchmark_results.md#L957) |
| 2026-09-27 | Top-level expressions compiled (task 35) | `nboyer` 16.1 → 0.23 s, `sboyer` 19.7 → 0.22 s: they had never been compiled | R84 [L2557-2570](../compiler_findings.md#L2570) |
| 2026-09-27 | The tier on by default (task 34) | `fib(30)` from the CLI 1,821 → 64 ms; `fib(25)` in the browser 166 → 16 ms | [compiler_plan_completed.md:49](../compiler_plan_completed.md#L49) |
| 2026-10-05 | Bignums profiled (task 42) | `pi` 560 → 2.0 ms and `chudnovsky` 10 → 0.15 ms compiled: 98% had been `exact-integer-sqrt`'s Newton iteration; the class 1.2x → 7x over the interpreter | R119 [L3405-3418](../compiler_findings.md#L3418) |
| 2026-10-06 | Small exact integers as JavaScript numbers (task 43) | new over old, compiled: fixnum 0.59x, vector 0.61x, flonum 0.79x, call 0.81x, list 0.82x, bignum **1.22x**; all 44 programs 0.81x; `fibfp` **1.81x**, `fft` 1.18x; a CLI start 10-13 ms slower | [CHANGES.md:12918-12932](../../CHANGES.md#L12918) |
| 2026-10-07 | Unwinds not `Error`s (task 96); captures finished without the interpreter (task 77) | compiled `ctak` 152 → 68 ms, `fibc` 104 → 36 ms; then `ctak` 1.65x, `fibc` 2.5x, the continuation class 1.6x, `puzzle` 7% slower | [compiler_plan_completed.md:91-92](../compiler_plan_completed.md#L91) |
| 2026-10-07/08 | Whole programs ahead of time (tasks 98, 99) | 43 of 45 default-profile programs ran at 0.52-1.02 times the tier's time, median 0.93 | [compiler_plan_completed.md:94](../compiler_plan_completed.md#L94) |
| 2026-10-08 | The runtime object, bundled (task 101) | through the page bundle `nboyer` 1.92x, `browse` 1.77x, `deriv` 1.37x faster; a frozen null-prototype namespace had kept V8 in dictionary mode | R141 [L3807-3820](../compiler_findings.md#L3820) |
| 2026-10-12 | **First stocktake** | §3.2 | [r7rs_benchmark_results.md:717](../r7rs_benchmark_results.md#L717) |
| 2026-10-15 | The closed world (tasks 114, 126, 123, 132) | primitive guards dropped for what a closed unit imports: ahead of time 1.21x over 15 programs (`array1` 1.96x), the tier 1.20x through the CLI; closed against open programs, the tier 1.22x, up front 1.24x | [compiler_plan_completed.md:125-127](../compiler_plan_completed.md#L125) |
| 2026-10-15 | `equal` and `gcbench` (tasks 117, 118) | `equal` ahead of time 10.4 → 1.91 s a run; `gcbench` 6.5 → 1.33 s (record procedures, not GC) | [compiler_plan_completed.md:120-121](../compiler_plan_completed.md#L120) |
| 2026-10-16 | **Second stocktake** | §3.2 | [r7rs_benchmark_results.md:261](../r7rs_benchmark_results.md#L261) |
| 2026-10-17 | Self tail calls in-process (133); 32-bit integer test (124) | under the tier call class 1.15x (`takl` 1.70x); fixnum 1.10x under the tier, 1.11x ahead (`sum` 1.28x) | [compiler_plan_completed.md:130-131](../compiler_plan_completed.md#L130) |
| 2026-10-17/18 | **Third stocktake** | §3.2 | [r7rs_benchmark_results.md:152](../r7rs_benchmark_results.md#L152) |
| 2026-10-18 | Saved frames by constructors (task 135) | under the tier `ctak` 1.63x, `fibc` 1.29x, the continuation class 1.28x; `sum` 0.89x (an inlining threshold, task 136) | [compiler_plan_completed.md:132-133](../compiler_plan_completed.md#L132) |
| 2026-11-07 | **Fourth stocktake**, with 95% intervals | §3.2, §4 | [r7rs_benchmark_results.md:24](../r7rs_benchmark_results.md#L24) |

### 3.2 The four stocktakes

Every configuration of ours and every other Scheme installed, on `--profile full`, columns taking turns
(`compare_r7rs.js --columns stock`).

| | first | second | third | fourth |
|---|---|---|---|---|
| date | 2026-10-12 | 2026-10-16 | night of 2026-10-17 (LIPS 2026-10-18) | night of 2026-11-07 |
| commit (ours) | `2f6dfc4`, `353fdcc` | `a942421` | `829dad6` | `3470f85` |
| programs | 51 (+ `sjscompiler` on 10-14, commit `9266bb4`) | 52 | 52 | 52 |
| runs / cells kept | 6,215 / 1,166 | 6,622 / 1,047 + 161 re-measured | 5,801 / 995 | 5,974 / 1,047 |
| load (one-minute) | 1.5-3.5 most of the run; 5-7 GB swap | 2.6 at the median run; 4.4-5.2 GB swap | 1.7 at the median run | 1.6 at the median run; 2.3 or less for nine runs in ten |
| programs run open/closed | open | closed | closed | closed |
| records | [stock-2026-10-12.jsonl](../../benchmarks/results/stock-2026-10-12.jsonl) | [stock-2026-10-16.jsonl](../../benchmarks/results/stock-2026-10-16.jsonl) | [stock-2026-10-17.jsonl](../../benchmarks/results/stock-2026-10-17.jsonl) | [stock-2026-11-07.jsonl](../../benchmarks/results/stock-2026-11-07.jsonl) |
| source | [r7rs_benchmark_results.md:717-729](../r7rs_benchmark_results.md#L717), [L890-894](../r7rs_benchmark_results.md#L890) | [L263-279](../r7rs_benchmark_results.md#L263), [L482-486](../r7rs_benchmark_results.md#L482) | [L152-167](../r7rs_benchmark_results.md#L152) | [L24-35](../r7rs_benchmark_results.md#L24) |

**From `main`'s interpreter to a program built ahead of time** (times faster, `main -> ahead`, over the
programs both ran; [L756-763](../r7rs_benchmark_results.md#L756), [L316-323](../r7rs_benchmark_results.md#L316),
[L191-198](../r7rs_benchmark_results.md#L191), [L73-82](../r7rs_benchmark_results.md#L73)):

| class | 2026-10-12 | 2026-10-16 | 2026-10-17 | 2026-11-07 |
|---|---|---|---|---|
| call | 269x (8) | 309x (8) | 309x (8) | 310x (8) |
| fixnum | 463x (4) | 614x (4) | 685x (4) | 662x (4) |
| bignum | 147x (2) | 147x (2) | 147x (2) | 147x (2) |
| flonum | 319x (9) | 344x (9) | 344x (9) | 345x (9) |
| list | 257x (15) | 291x (15) | 294x (15) | 294x (15) |
| vector | 2102x (2) | 2988x (2) | 3500x (2) | 3053x (2) |
| string | 1.35x (2) | 1.64x (2) | 1.64x (2) | 1.70x (2) |
| continuation | 31.6x (3) | 34.0x (3) | 33.9x (3) | 36.3x (3) |

`main` held every exact integer as a `BigInt`, which accounts for the vector and bignum figures: `array1`
33 s an iteration under `main` against 235 ms in this branch's interpreter
([L765-766](../r7rs_benchmark_results.md#L765)); `main` fails six programs and exceeds the budget on
`equal` ([L471-474](../r7rs_benchmark_results.md#L471)).

**Built ahead of time against Chez**, ours over theirs. The class membership changed between the first and
second (programs closed; `equal` at a count of one; `sjscompiler` added), so the like-for-like comparison is
the doc's "over the programs both stocktakes timed, `equal` left out" table, given in the last two columns
([L835-844](../r7rs_benchmark_results.md#L835), [L405-427](../r7rs_benchmark_results.md#L405),
[L226-235](../r7rs_benchmark_results.md#L226), [L110-119](../r7rs_benchmark_results.md#L110)):

| class | 10-12 | 10-16 | 10-17 | 11-07 | common programs, 10-12 → 10-16 |
|---|---|---|---|---|---|
| call | 6.16x | 5.33x | 5.26x | 5.26x | 6.16 → 5.33 (8) |
| fixnum | 3.77x | 2.86x | 2.54x | 2.62x | 3.77 → 2.86 (4) |
| bignum | 0.90x | 0.91x | 0.90x | 0.90x | 0.90 → 0.91 (2) |
| flonum | 2.19x | 2.04x | 2.05x | 2.05x | 2.19 → 2.04 (9) |
| list | 9.62x (17) | 6.27x (18) | 6.07x (18) | 6.04x (18) | 7.38 → 6.51 (16) |
| vector | 6.89x | 3.88x | 3.45x | 3.61x | 6.89 → 3.88 (4) |
| string | 4.75x (3) | 3.43x (4) | 3.48x (4) | 3.38x (4) | 3.95 → 3.43 (4) |
| continuation | 36.3x | 33.9x | 33.8x | 31.7x | 36.3 → 34.0 (3) |

**What moved between stocktakes** (each configuration's earlier time over its later, by class):
2026-10-12 → 10-16, compiled code 1.05-2.4x faster by class, bignums level, partly from running closed
([L289-308](../r7rs_benchmark_results.md#L289)); 2026-10-16 → 10-17, calls 1.16x under the tier and 1.21x
up front (task 133), small integers 1.14-1.15x in every compiled configuration (task 124), with every other
Scheme 1-3% faster on a quieter machine, so about 2% of each figure is the machine
([L171-185](../r7rs_benchmark_results.md#L171)); 2026-10-17 → 11-07, continuations 1.31x under the tier,
1.27x up front and 1.07x built ahead of time (task 135), the tier's `lattice` 1.73x, and `sum` and
`array1` slower built ahead of time (0.87x and 0.84x), with every other Scheme within 1%
([L44-69](../r7rs_benchmark_results.md#L44); §4.4).

**Reproducibility across stocktakes**: every other Scheme's figures in the second were the first's to
within 5% by class, but for `equal` and Racket's interpreter mode on bignums (10%)
([L487-489](../r7rs_benchmark_results.md#L487)); in the fourth, within 1% of the third in every class,
LIPS, installed again, aside ([L46-47](../r7rs_benchmark_results.md#L46)).

---

## 4. The latest stocktake (2026-11-07)

The fourth stocktake: commit `3470f85`, Apple M1 Pro, Node v24.11.1, every other implementation at the
versions of §1.1, the one-minute load 1.6 at the median run's end and 2.3 or less for nine runs in ten;
5,974 runs, 1,047 cells ([r7rs_benchmark_results.md:24-35](../r7rs_benchmark_results.md#L24)). Records
[stock-2026-11-07.jsonl](../../benchmarks/results/stock-2026-11-07.jsonl), report
[stock-2026-11-07.md](../../benchmarks/results/stock-2026-11-07.md), charts
[stock-2026-11-07.html](../../benchmarks/results/stock-2026-11-07.html). The one change since the third
stocktake to what a program compiles to is task 135 (saved frames made by constructors); tasks 134,
136 and 138-140 were measurements and 144 changed the source maps. The third stocktake's figures are
kept in §3.2; its full tables are in [stock-2026-10-17.md](../../benchmarks/results/stock-2026-10-17.md).

**Intervals.** Each ratio in the report carries, in brackets, a 95% interval from a percentile bootstrap
that resamples each cell's own samples (1,000 replicates, a fixed seed). It measures the noise between
runs on this machine, not the choice of programs, nor the process-to-process variance of V8's compiling,
which no single process can show; most intervals are within 1-2% of their figure. The widest of ours,
against Gambit's JavaScript on bignums (0.015x [0.012-0.017]), comes from Gambit's unsteady runs, nine of
its cells above a spread of 1.15 ([r7rs_benchmark_results.md:36-42](../r7rs_benchmark_results.md#L36)).
Process-to-process variance was measured separately, for the Stage 2a bake-off, in 20 fresh processes
(§3.1, [bakeoff-variance-2026-11-07.md](../../benchmarks/results/bakeoff-variance-2026-11-07.md)).

### 4.1 Compiled, against native compilers and V8

Built ahead of time (`sjs-ahead`), ours over theirs
([stock-2026-11-07.md:142-153](../../benchmarks/results/stock-2026-11-07.md#L142),
[L112-123](../../benchmarks/results/stock-2026-11-07.md#L112)):

| class | Chez | Racket CS | Gambit → C | Gambit → JS | plain JS |
|---|---|---|---|---|---|
| call | 5.26x [5.25-5.28] (8) | 4.25x [4.09-4.27] (8) | 4.37x [4.35-4.39] (8) | 0.61x [0.58-0.62] (8) | 1.15x [1.13-1.16] (3) |
| fixnum | 2.62x [2.60-2.63] (4) | 2.32x [2.29-2.33] (4) | 2.08x [2.07-2.09] (4) | 0.26x [0.25-0.28] (4) | 1.90x [1.89-1.92] (2) |
| bignum | 0.90x [0.90-0.93] (2) | 0.76x [0.73-0.76] (2) | 0.56x [0.56-0.58] (2) | 0.015x [0.012-0.017] (2) | |
| flonum | 2.05x [2.04-2.05] (9) | 1.72x [1.71-1.72] (9) | 2.18x [2.17-2.18] (9) | 0.21x [0.20-0.21] (9) | 1.62x [1.60-1.62] (2) |
| list | 6.04x [6.01-6.05] (18) | 3.69x [3.67-3.70] (18) | 4.30x [4.29-4.32] (18) | 0.30x [0.30-0.30] (15) | |
| vector | 3.61x [3.60-3.64] (4) | 2.18x [2.16-2.20] (4) | 1.48x [1.48-1.49] (4) | 0.25x [0.25-0.26] (3) | |
| string | 3.38x [3.22-3.41] (4) | 1.31x [1.30-1.33] (4) | 3.42x [3.40-3.47] (4) | 0.15x [0.15-0.16] (4) | |
| continuation | 31.7x [31.4-32.1] (3) | 7.40x [7.30-7.50] (3) | 8.98x [8.83-9.10] (3) | 0.78x [0.77-0.81] (3) | |

Against Chez, 2.05 to 6.04 times its time on the six classes outside bignums and continuations (2.05 to
6.07 in the third stocktake), 31.7 on continuations (33.8); faster than Gambit's JavaScript in every
class, at 0.015-0.78 of its time (0.016-0.88). Gambit's C backend now builds `compiler`, so its list
figure covers 18 programs, from 17 ([r7rs_benchmark_results.md:121-123](../r7rs_benchmark_results.md#L121)).

Compiled up front (`sjs-upfront`) against Gambit's JavaScript: call 0.66x, fixnum 0.27x, bignum 0.015x,
flonum 0.22x, list 0.32x, vector 0.27x, string 0.16x, continuation 0.83x [0.82-0.86]; against plain
JavaScript 1.17x, 1.92x, 1.62x ([stock-2026-11-07.md:125-136](../../benchmarks/results/stock-2026-11-07.md#L125)).
In the third stocktake compiled up front was slower than Gambit's JavaScript on continuations (1.10x);
after task 135 it is faster in every class too. The report does not set the tier beside Gambit's
JavaScript.

### 4.2 The tier, against Schemes that compile as the program runs

`sjs-tier`, its compiling inside the time
([stock-2026-11-07.md:95-106](../../benchmarks/results/stock-2026-11-07.md#L95)):

| class | Racket JIT mode | Guile -O3 | Kawa |
|---|---|---|---|
| call | 4.05x [4.04-4.06] (8) | 1.80x [1.80-1.81] (8) | 0.63x [0.62-0.63] (8) |
| fixnum | 2.31x [2.30-2.33] (4) | 1.24x [1.24-1.26] (4) | 0.36x [0.35-0.36] (4) |
| bignum | 0.75x [0.73-0.77] (2) | 3.00x [2.99-3.04] (2) | 0.0013x [0.0013-0.0014] (2) |
| flonum | 1.67x [1.66-1.68] (9) | 0.70x [0.65-0.70] (9) | 0.27x [0.27-0.27] (9) |
| list | 2.82x [2.81-2.83] (18) | 2.65x [2.64-2.66] (17) | 0.42x [0.42-0.42] (16) |
| vector | 1.90x [1.89-1.91] (4) | 1.65x [1.64-1.66] (4) | 0.25x [0.25-0.26] (4) |
| string | 1.29x [1.26-1.30] (4) | 1.91x [1.87-1.93] (4) | 0.56x [0.56-0.57] (3) |
| continuation | 6.72x [6.66-6.84] (3) | 0.81x [0.80-0.83] (3) | 0.47x [0.46-0.48] (3) |

Continuations under the tier went from 8.84x Racket's JIT mode and 1.06x Guile in the third stocktake to
6.72x and 0.81x: task 135's frames.

### 4.3 Interpreted, against interpreters, and the Schemes written in JavaScript

`sjs-interp`, the program interpreted over the compiled system
([stock-2026-11-07.md:78-89](../../benchmarks/results/stock-2026-11-07.md#L78)):

| class | BiwaScheme | LIPS | Gambit `gsi` | Racket interp. | Petite Chez | Chibi | Guile interp. |
|---|---|---|---|---|---|---|---|
| call | 0.69x (8) | 0.016x (8) | 10.6x (8) | 5.83x (8) | 58.3x (8) | 14.7x (8) | 9.64x (8) |
| fixnum | 0.66x (3) | 0.045x (3) | 11.5x (4) | 6.09x (4) | 59.8x (4) | 20.6x (4) | 10.1x (4) |
| bignum | | 0.0013x (2) | 2.26x (2) | 2.37x (2) | 4.36x (2) | 0.0058x (2) | 7.45x (2) |
| flonum | 0.44x (6) | 0.030x (6) | 11.8x (9) | 6.83x (9) | 46.4x (9) | 7.59x (9) | 9.51x (9) |
| list | 0.62x (9) | 0.0018x (4) | 11.5x (18) | 5.51x (18) | 39.1x (18) | 4.70x (18) | 8.16x (17) |
| vector | 0.41x (1) | 0.066x (1) | 7.80x (4) | 5.24x (4) | 36.2x (4) | 15.6x (3) | 5.88x (4) |
| string | 0.47x (1) | 0.0076x (2) | 3.79x (4) | 1.36x (4) | 7.02x (4) | 0.26x (4) | 2.92x (4) |
| continuation | 0.74x (2) | 0.098x (2) | 10.2x (3) | 4.74x (3) | 44.5x (3) | 1.93x (3) | 3.69x (3) |

Intervals are omitted here; they are in the report, within a few percent of each figure, the widest
Petite Chez's string cell, 7.02x [6.54-7.12]. The interpreter is where it was in the third
stocktake: every figure within 4% of it, but for LIPS, installed again
([r7rs_benchmark_results.md:89](../r7rs_benchmark_results.md#L89)).

The two JavaScript-hosted Schemes ran few programs: BiwaScheme 30 of 52 (two wrong, 19 failed, one over
budget), LIPS 28 (one wrong, 15 failed, eight over the 180 s budget)
([stock-2026-11-07.md:44-45](../../benchmarks/results/stock-2026-11-07.md#L44)), so their vector,
string and continuation figures rest on one or two programs. The first stocktake records why: BiwaScheme
lacks `exact-integer?`, `exact`, `square`, `string->utf8` and file ports, among others; LIPS reads a
symbol followed by `;;` with the semicolons as part of it ([L883-886](../r7rs_benchmark_results.md#L883)). The comparison of compiled code with them is not
tabulated by the report; their times sit in its per-program table.

### 4.4 Our progression

Times faster, each configuration over the one before
([stock-2026-11-07.md:155-168](../../benchmarks/results/stock-2026-11-07.md#L155)):

| class | main → pure | pure → interp | interp → tier | tier → up front | up front → ahead | main → ahead |
|---|---|---|---|---|---|---|
| call | 2.34x [2.29-2.36] (8) | 1.15x [1.14-1.18] (8) | 108x [107-109] (8) | 0.99x [0.97-1.00] (8) | 1.08x [1.07-1.11] (8) | 310x [308-312] (8) |
| fixnum | 2.41x [2.39-2.43] (4) | 0.98x [0.98-0.99] (4) | 269x [266-271] (4) | 1.00x [0.99-1.02] (4) | 1.04x [1.02-1.04] (4) | 662x [658-667] (4) |
| bignum | 23.7x [23.4-23.8] (2) | 1.05x [1.05-1.07] (2) | 5.85x [5.76-5.87] (2) | 1.01x [1.00-1.02] (2) | 1.00x [0.97-1.01] (2) | 147x [143-147] (2) |
| flonum | 2.47x [2.44-2.48] (9) | 1.01x [1.00-1.02] (9) | 129x [128-130] (9) | 1.02x [1.01-1.02] (9) | 1.06x [1.05-1.06] (9) | 345x [343-346] (9) |
| list | 1.99x [1.98-2.00] (15) | 1.37x [1.36-1.37] (17) | 66.5x [66.2-66.9] (18) | 1.08x [1.07-1.08] (18) | 1.06x [1.06-1.07] (18) | 294x [293-296] (15) |
| vector | 18.9x [18.6-19.3] (2) | 1.03x [1.02-1.04] (4) | 114x [113-114] (4) | 1.02x [0.99-1.02] (4) | 1.05x [1.04-1.07] (4) | 3053x [3010-3095] (2) |
| string | 0.13x [0.13-0.13] (2) | 3.76x [3.71-3.78] (4) | 4.01x [3.96-4.08] (4) | 1.02x [1.00-1.03] (4) | 1.02x [1.01-1.02] (4) | 1.70x [1.69-1.72] (2) |
| continuation | 2.11x [2.09-2.13] (3) | 1.96x [1.95-1.98] (3) | 7.95x [7.80-8.02] (3) | 1.04x [1.03-1.06] (3) | 1.06x [1.04-1.07] (3) | 36.3x [35.7-36.7] (3) |

`main → pure` on strings is a **loss** (0.13x): with nothing compiled, `read` is the library system's
Scheme, interpreted, where `main`'s reader is JavaScript ([L767-770](../r7rs_benchmark_results.md#L767)).
The tier is within 1.08x of up front in every class, and built ahead of time within 1.08x of up front in
every class; continuations had been 1.25x up front to ahead in the third stocktake
([r7rs_benchmark_results.md:84-85](../r7rs_benchmark_results.md#L84)).

**What moved since the third stocktake** (times faster, over the programs both timed; every other Scheme
within 1% of 2026-10-17 in every class, LIPS aside;
[r7rs_benchmark_results.md:44-69](../r7rs_benchmark_results.md#L44)):

| ours | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| `sjs-tier` | 1.00x (8) | 1.01x (4) | 1.00x (2) | 1.00x (9) | 1.04x (18) | 1.00x (4) | 1.03x (4) | 1.31x (3) |
| `sjs-upfront` | 1.01x (8) | 1.01x (4) | 1.00x (2) | 1.00x (9) | 1.01x (18) | 1.00x (4) | 1.02x (4) | 1.27x (3) |
| `sjs-ahead` | 1.00x (8) | 0.97x (4) | 1.00x (2) | 1.00x (9) | 1.01x (18) | 0.96x (4) | 1.03x (4) | 1.07x (3) |
| `sjs-interp` | 1.01x (8) | 1.01x (4) | 1.02x (2) | 1.01x (9) | 1.00x (18) | 1.00x (4) | 1.03x (4) | 1.00x (3) |

- Continuations in-process 1.31x under the tier and 1.27x up front, from task 135's frames: `ctak` 1.65x
  and `fibc` 1.35x under the tier; in-process is now 1.07-1.13 times built ahead of time on both, from
  1.48-1.50.
- The tier's `lattice` 1.73x faster, now level with up front (1.71 times it before).
- Two programs built ahead of time slower. `array1` 0.84x: on 2026-10-17 its five runs split between 0.63
  and 0.74 ms and the median fell on the fast mode; now all five are 0.75, the same as up front. `sum`
  0.87x built ahead of time and 0.90x up front: task 135 grew the thunk the benchmark times from 459
  bytes of bytecode to 461, past V8's inlining limit of 460, and the loop reaches plain JavaScript's speed
  only inlined into a caller that gives it a constant (task 136, R165). Task 141 is the remedy. These two
  are the fixnum and vector classes' 0.97x and 0.96x built ahead of time, and the reason the plain
  JavaScript fixnum figure rose from 1.77x to 1.90x.

### 4.5 Selected programs

Milliseconds an iteration, the cell's median, from the report's table
([stock-2026-11-07.md:170-227](../../benchmarks/results/stock-2026-11-07.md#L170)); `*` marks a spread
above 1.15.

| program | class | `main` | interp. | tier | up front | ahead | Chez | Gambit → JS | plain JS | BiwaScheme |
|---|---|---|---|---|---|---|---|---|---|---|
| `fib` | call | 578.00 | 179.60 | 1.169 | 1.166 | 1.169 | 0.3857 | 1.767 | 0.9289 | 429.97 |
| `tak` | call | 164.00 | 57.87 | 0.3004 | 0.2992 | 0.2951 | 0.1034 | 0.5964 | 0.2503 | 89.38 |
| `deriv` | call | 0.0984 | 0.0310 | 0.0009 | 0.0009 | 0.0008 | 0.0001 | 0.0008 | | 0.0246 |
| `sum` | fixnum | 25.95 | 9.479 | 0.0119 | 0.0119 | 0.0125 | 0.0114 | 0.0430 | 0.0057 | 21.59 |
| `nqueens` | fixnum | 625.00 | 297.33 | 1.323 | 1.325 | 1.243 | 0.4172 | 5.186* | 0.7563 | 392.73 |
| `pi` | bignum | 546.93 | 4.274 | 2.126 | 2.121 | 2.146 | 3.480 | 228.50* | | failed |
| `fibfp` | flonum | 569.00 | 179.60 | 2.449 | 2.440 | 2.415 | 1.263 | 9.196 | 0.9271 | 427.92 |
| `sumfp` | flonum | 2568 | 969.00 | 0.9370 | 0.9376 | 0.9405 | 4.470 | 47.52 | 0.9371 | 2242 |
| `earley` | list | 3095 | 1442 | 8.000 | 8.143 | 7.500 | 1.649 | 27.91* | | failed |
| `nboyer` | list | 37786 | 19178 | 154.00 | 153.17 | 149.00 | 30.60 | 431.50 | | 14055 |
| `compiler` | list | failed | 179.00 | 19.28 | 7.742 | 9.030 | 0.5580 | 18.19 | | failed |
| `sjscompiler` | list | failed | 2337 | 72.25 | 54.38 | 58.56 | 13.82 | 8923 | | failed |
| `equal` (a run) | list | over | 2563 | 2132 | 2126 | 1560 | 430.05 | over | | over |
| `gcbench` | vector | failed | 104629 | 1318 | 1307 | 1261 | 459.04 | 6793 | | failed |
| `string` | string | 3.886 | 1.958 | 1.329 | 1.326 | 1.288 | 8.314 | 567.00 | | 4.176 |
| `read1` | string | 3.605 | 4.130 | 4.039 | 4.083 | 3.762 | 0.2228 | 10.59 | | failed |
| `ctak` | continuation | 280.67 | 121.14 | 28.70 | 29.04 | 26.88 | 0.5997 | 27.17 | | 144.46 |
| `fibc` | continuation | 372.33 | 106.75 | 11.76 | 11.77 | 10.42 | 0.2537 | 11.21 | | 163.64 |

Note that the tier's `compiler` and `sjscompiler` cells, and up front's against ahead of time on both,
are distorted by different calibrated counts (R155, R166; §5.1): `compiler` 2.49 times an iteration under
the tier, `sjscompiler` 1.33, the same once warm at equal counts
([r7rs_benchmark_results.md:127-128](../r7rs_benchmark_results.md#L127)).

### 4.6 Where it is farthest from Chez, and why, as the documents explain it

- **Continuations, 31.7x** (33.8x in the third stocktake). "Every capture has each compiled frame beneath
  it save itself as an object, which a native stack keeps in place"
  ([L846-848](../r7rs_benchmark_results.md#L846)). This is the cost the bake-off accepted for calling
  convention B, which was 1.2-1.5x slower than an explicit frame stack on capture-heavy programs and
  faster on everything else (R10). Racket (7.40x) and Gambit's C (8.98x) are much closer than Chez;
  against Gambit's JavaScript, the explicit-stack design on the same V8, it takes 0.78 of its time (0.88x
  in the third). A second cost, V8 pretenuring saved frames into the old generation, was found after the
  third stocktake and removed by task 135 (R164); the fourth measures the change: continuations 1.31x
  faster under the tier, 1.27x up front and 1.07x built ahead of time, `ctak` 1.65x under the tier
  (§4.4).
- **Lists, 6.04x; calls, 5.26x.** The third assessment: profiled built ahead of time, `deriv` (10.7x Chez),
  `nboyer` (4.9x), `earley` (4.6x) and `fib` (3.0x) spend 60-80% of their time in their own compiled code
  and 4-11% collecting garbage; "the distance is spread over every call's protocol -- the callee read from a
  cell or a box, tested to be a procedure, its raw entry looked up, the stack's room set, and after the
  call the checks for a pending tail call and a capture -- and every allocation, none of it alone worth
  much, which is what a local maximum looks like" ([compiler_assessment_2026-10-18.md:45-50](../compiler_assessment_2026-10-18.md#L45)).
  The fourth stocktake has the same ratios on those four programs (10.7, 4.9, 4.6, 3.0;
  [r7rs_benchmark_results.md:132-133](../r7rs_benchmark_results.md#L132)).
  The closed-world ceiling found nothing that reaches the list class's distance
  ([compiler_findings.md:4056](../compiler_findings.md#L4056)).
- **Where it is level or ahead**: bignums (0.90x Chez, 0.56x Gambit's C), V8's own `BigInt` once
  `exact-integer-sqrt` was fixed (R119); `sumfp` at 0.21 times Chez's time and `sum` at 1.09 (0.94 in the
  third stocktake, before task 135 pushed its thunk past V8's inlining limit; §4.4)
  ([r7rs_benchmark_results.md:132-133](../r7rs_benchmark_results.md#L132)); `array1` 1.84; the `string`
  program (1.29 ms against Chez's 8.31), whose operations are JavaScript's on whole strings, though the
  class is 3.38x because `read1`, `parsing` and `slatex` are slower
  ([L875-876](../r7rs_benchmark_results.md#L875)).
- **Against plain JavaScript** on the seven kernels: 1.15x on calls, 1.90x on small integers, 1.62x on
  floats ([r7rs_benchmark_results.md:105-106](../r7rs_benchmark_results.md#L105)), where R0 measured 650x
  interpreted. The third stocktake had 1.77x on small integers; the difference is `sum` (§4.4). The
  remaining distance on `sum`'s loop is V8 keeping a loop with a never-taken call in it tagged and
  un-unrolled: 1.05 ns a step against plain JavaScript's 0.57, 0.51 with the slow paths moved out (R165,
  [sum-loop README:25-34](../../benchmarks/results/sum-loop-2026-10-18/README.md#L25)).

---

## 5. Tier, up front and ahead of time; start-up; size; compile time

### 5.1 Tier against up front against ahead of time

- **At the stocktake's calibrated counts**, in the fourth stocktake the tier is within 1.08x of up front
  in every class (lists 1.08x, continuations 1.04x) and up front within 1.00-1.08x of ahead of time in
  every class ([L73-85](../r7rs_benchmark_results.md#L73)). In the third the tier had been 1.11x up
  front on lists and 1.08x on continuations, and up front 1.25x ahead of time on continuations
  ([L189-201](../r7rs_benchmark_results.md#L189)); task 135 closed the continuation gaps.
- **At equal counts the tier and up front are the same once warm.** On `compiler`: 4.96 and 4.95 ms an
  iteration, ahead of time 4.60; what differs is a fixed part of each run, 0.41 s under the tier and 0.22 up
  front, the tier's compiling; the second and third stocktakes' 2.55-2.64x divided it by 28 iterations
  under the tier and 94 up front (the fourth's figure is 2.49x, for the same reason). At 28 iterations each the tier is 1.52x, at 200 1.16x
  ([compiler-counts README:11-31](../../benchmarks/results/compiler-counts-2026-10-18/README.md#L11), R166).
- **Ahead of time is faster than up front at every count on `sjscompiler`**, 1.15x past the first
  iteration (35.7 against 40.9 ms); the first iteration costs 217 ms in both, about 45 of it the program's
  own check ([L571-591](../r7rs_benchmark_results.md#L571), R155).
- **Why in-process code trails a build**: each library procedure is made three times in-process (seed,
  compiler and program registries), and V8 does not specialize optimized code to a closure context once a
  function has more than one closure: `sjscompiler` 27.9 ms an iteration built, 33.2 up front; a build given
  two unused extra closures, 32.6 (R163 [L4188](../compiler_findings.md#L4201)). Not fixed: a per-program
  copy costs 65 ms of a CLI start ([compiler_plan.md:300](../compiler_plan.md#L300)).

### 5.2 Start-up

| what | measured | conditions / source |
|---|---|---|
| R0, before the compiler | 52 ms module import + ~30 ms bootstrap Scheme | [compiler_findings.md:149](../compiler_findings.md#L149) |
| every page had been starting the compiler (task 21) | a page's start-up 193 → 61 ms (about 110 ms had been bootstrapping the compiler) once every shipped library had a prebuilt table; importing SRFI 125 300 → 25 ms | [compiler_plan_completed.md:34](../compiler_plan_completed.md#L34), R65 [L2239-2241](../compiler_findings.md#L2252) |
| library system moved to Scheme (task 64) | +87 ms CLI without the tier, +118 with, +77 a page; the estimate had been 5-10 ms | R109 [L3227](../compiler_findings.md#L3240) |
| tables restore libraries without running source (task 69) | `(display 1)` from the CLI 359 → 228 ms with the tier, 213 → 168 without; a page 155 → 113 ms; the compiler's cold start ~200 → 95 ms | [compiler_plan_completed.md:63](../compiler_plan_completed.md#L63) |
| `run_startup.js` (2026-10-06) | a page's first `text/scheme` script at 196 ms after navigation, the compiler at 281 ms; Node: 119 ms importing modules, 56 ms making an interpreter, 17 ms restoring `(scheme base)` and `(scheme write)`; the CLI evaluates `1` in 231 ms without the tier, 301 with | R129 [L3564-3576](../compiler_findings.md#L3577) |
| the compiler's arrival on a page (later run) | 91 ms after the first script (294.5 against 203.2 ms, median of seven) | R144 [L3878](../compiler_findings.md#L3891) |
| a program built ahead of time (task 99) | Node spawn to exit 45-50 ms against `node repl.js`'s 300-345; a page finished 30-34 ms after navigation against 204-334 | [compiler_plan_completed.md:96](../compiler_plan_completed.md#L96) |
| with Node's compile cache (2026-10-17) | a one-line program 0.255 s | [compiler_assessment_2026-10-18.md:118](../compiler_assessment_2026-10-18.md#L118) |
| task 43's number representation | a CLI start 10-13 ms slower (288-292 against 274-279 ms) | [CHANGES.md:12928](../../CHANGES.md#L12928) |

### 5.3 Code size

| when | what | size | source |
|---|---|---|---|
| 2026-09-18 | bake-off prototypes' generated code | A 23,244 B; B 95,008 B (4.09x) | R12 [L378](../compiler_findings.md#L378) |
| 2026-09-19 | resumable twins nested | 2.06x per level of nesting (8.3 MB at depth 12) | R44 [L1417](../compiler_findings.md#L1430) |
| task 10 (lambda lifting) | corpus generated source | 24.36 → 12.80 MB | R51 [L1858](../compiler_findings.md#L1871) |
| task 14 (liveness) | corpus generated; frame literals; `dist/scheme.js` | 12.75 → 5.93 MB; 7.21 → 0.40 MB; 1.84 → 1.53 MB | R55 [L2016-2029](../compiler_findings.md#L2029) |
| task 20 (emitter in Scheme) | `dist/scheme.js` | 1.81 → 2.97 MB | [compiler_plan_completed.md:33](../compiler_plan_completed.md#L33) |
| task 21 (compiler split out) | `dist/scheme.js` | 2.97 → 2.67 MB (424 → 340 KB gzipped) | [compiler_plan_completed.md:34](../compiler_plan_completed.md#L34) |
| 2026-09-26 | bundle and compiler; other runtimes | 3.04 MB (~340 KB gz) + 2.03 MB compiler; BiwaScheme ~250 KB, LIPS ~150 KB + ~100 KB Scheme, Gambit's JavaScript browser REPL 11-22 MB, Brython 869 KB + 4.55 MB, Pyodide ~6.4 MB minimal (published figures) | [compiler_assessment_2026-09-26.md:264-275](../compiler_assessment_2026-09-26.md#L264) |
| 2026-10-06 | resumable forms' share | 47% of the libraries' generated code (3,206 of 6,782 KB), 49% of the compiler's; never-runnable twins 1.9% and 1.3%; gzipped bundle 0.94 MB | R132 [L3616-3630](../compiler_findings.md#L3629) |
| task 41 row (current) | `compiled_libraries.js`; `dist/scheme.js`; compiler image | 6.9 MB; 8.1 MB; 4.07 MB (3.41 before task 43) | [compiler_plan.md:306](../compiler_plan.md#L306) |
| task 99 | a small program built ahead of time | ~1 MB, 160 KB gzipped, against 8.4 MB, 920 KB gzipped a page loads | [compiler_plan_completed.md:96](../compiler_plan_completed.md#L96) |
| task 68 (closed) | the evaluator written in Scheme, compiled | ~860 KB of generated code, against the JavaScript evaluator's 130 KB of source | [compiler_plan_completed.md:113](../compiler_plan_completed.md#L113) |

Individual code-generation choices each cost size, recorded per task: cell reads +8%, direct tail calls
+4.5-6%, stack room +6-9.5%, the callee test +5.5-8%, operands in order +0.9-3.8%
([compiler_plan.md:306](../compiler_plan.md#L306)); saved-frame constructors +3.6%
([compiler_plan_completed.md:132](../compiler_plan_completed.md#L132)).

### 5.4 Compile time and the cost of self-hosting

- **The lowering pass in Scheme against JavaScript**: about 18x (70 ms a pass against 3.8 ms, plus 7 ms
  marshalling) when the JavaScript one was deleted; 19.6x with everything compiled, 305x interpreted, in
  the first measurement over 952 lambdas (R52 [L1945](../compiler_findings.md#L1958), R45
  [L1466-1471](../compiler_findings.md#L1479)). The emitter in Scheme generates code 7.5x slower than the
  JavaScript one did, 1.2 ms a procedure ([compiler_plan_completed.md:33](../compiler_plan_completed.md#L33)).
- **The bootstrap order matters**: compiling `ir.scm` against an interpreted library is worth 1.45x,
  against a compiled one 13.68x; `npm run prebuild` ran the chain in 0.62 s then
  ([compiler_findings.md:1945-1947](../compiler_findings.md#L1945)).
- **`benchmark:self-host` across time**: 75 ms a pass (R45), 53.2 and 51.1 ms (task 38), 67.7-70.2 ms
  (task 111) ([compiler_plan_completed.md:106](../compiler_plan_completed.md#L106),
  [L114](../compiler_plan_completed.md#L114)). R70 records that the figure is not comparable across a change
  to a macro, and the corpus grew (952, then 993 lambdas, R52), so these are not a series.
- **The compiler as a program, against other Schemes** (2026-10-14, commit `9266bb4`, load 1.2-2.2,
  [L653-671](../r7rs_benchmark_results.md#L653)): ms an iteration, Chez 13.2, Racket 18.7, Racket JIT 24.4,
  Guile 27.8, Gambit → C 28.9, Petite 54.0, **ours up front 65.2, ahead 73.3, tier 81.4**, `gsi` 144, Guile
  interpreted 150, Racket interpreted 341, **ours interpreted 2,304, nothing compiled 4,562**, Gambit → JS
  9,089, Kawa 12,410, Chibi 12,450. Compiling is worth 35x on the compiler itself (2,304 → 65 ms).
  Corrected the next day: an iteration past the first is 3.1x Chez's up front and 2.7x built ahead of time,
  not 4.9x (R155).
- **What compiling costs a program under the tier**: `scheme` spent 355 of its 380 ms in the tier's hooks,
  `fib` 102 of 111 ms (R94 [L2742](../compiler_findings.md#L2755)); compiling the canonical programs fell from
  3,859 ms to about 1,280 in task 80 ([compiler_plan_completed.md:61](../compiler_plan_completed.md#L61));
  compiling a procedure the policy would leave alone costs 0.08-0.19 ms (R144 [L3865](../compiler_findings.md#L3878)).
- **Where a first run goes now** (task 140, `run_tier.js --runs 1 --no-plain` under `--cpu-prof`,
  2026-10-18, [interpreted-share README:13-23](../../benchmarks/results/interpreted-share-2026-10-18/README.md#L13)):

  | | canonical | test files | corpus | pages |
  |---|---|---|---|---|
  | the evaluator | 2.0% | 7.0% | 15.6% | 3.0% |
  | the interpreter's other modules | 1.9% | 3.9% | 5.1% | 4.0% |
  | the tier, deciding and compiling | 63.6% | 46.2% | 41.3% | 52.1% |
  | compiled code, the program's | 14.6% | 2.1% | 3.8% | 14.2% |
  | compiled code, the libraries' | 7.1% | 21.9% | 21.1% | 12.4% |
  | expanding forms | 4.9% | 11.4% | 3.7% | 9.6% |
  | primitives | 3.2% | 4.6% | 4.7% | 4.0% |
  | the runtime | 2.0% | 1.6% | 4.0% | 0.8% |
  | total ms | 5,465 | 2,210 | 2,726 | 374 |

  Of the tier's time, generating resumable forms is 48.5-56.7%, the code that runs 16.1-22.6%
  ([L35-41](../../benchmarks/results/interpreted-share-2026-10-18/README.md#L35)). This is the self-hosting
  cost made visible: under the tier, the compiler's own speed is run time (R167).
- **Policy and its measurement**: a procedure that loops or makes procedures is compiled when bound, any
  other on its second call; a library's procedures wait ten calls after it loads (decided on `run_tier.js
  --set all`; the corpus's programs 28% faster than compiling at the first call)
  ([compiler_plan.md:476-490](../compiler_plan.md#L476)). Even so, 20 or 21 of 23 corpus programs ran slower
  with the tier than without ([compiler_plan.md:306](../compiler_plan.md#L306)).

---

## 6. Ceilings measured, and other alternatives the measurements decided against

Each idea was measured before (or instead of) being built, usually as an unsound prototype bounding its
gain. "Not built" means on the evidence; the revisit condition is the source's where it gives one.

| idea | measured | outcome | source |
|---|---|---|---|
| Lexical addressing in the interpreter | all variable lookup ~15% of runtime, so ~1.17x at best | skipped | R4 [L268-274](../compiler_findings.md#L268) |
| A direct, guarded self-recursive call | 7% slower (`fib(30)` 82.7 against 76.7 ms) | removed | R19 [L476-490](../compiler_findings.md#L480) |
| Explicit frame stack (convention A) | 13.0x against B's 17.5x; 1 visible frame against 13 | B chosen | R10, R11 |
| The global accessor cached (cell) / the raw-call lookup skipped | 1.50x on calls / nothing measurable | the first built (task 22), the second not | R66 [L2248-2264](../compiler_findings.md#L2261) |
| Direct calls to known procedures (open world) | 1.00x on every class that stayed correct | not built | R68 [L2279](../compiler_findings.md#L2292) |
| Hash tables in the compiler's lowering | lists average 1.85 (`assq`) and 6.8 (`memq`) entries | not done | [compiler_plan_completed.md:30](../compiler_plan_completed.md#L30) |
| Vector checks inline like `car`'s | slower than the primitive | a runtime helper instead | R72, [compiler_plan_completed.md:38](../compiler_plan_completed.md#L38) |
| Every tail call made directly | 1.2-1.4x on six programs, but overflowed `cpstak` and `fft` and made `fibc` 2.6x slower | built with a stack budget | R73, [compiler_plan_completed.md:39](../compiler_plan_completed.md#L39) |
| A known callee entered past the arity test (open world) | at most 5-9% of a self-recursive call; its wrapper cost calls between procedures a quarter more | not done | [compiler_plan_completed.md:110](../compiler_plan_completed.md#L110) |
| The closed world's switches (15 programs, ahead of time) | known callee 1.00x; + no arity test 1.03x; no stack room 1.02x; no capture check 1.02x; **no primitive guard 1.16x** (up to 1.78x); all five 1.31x; + unchecked arithmetic 1.45x | only the guards built (tasks 126, 123); known calls, protocol removal and inlining demoted to code size | R153 [L4023-4044](../compiler_findings.md#L4036), [ceiling README:33-50](../../benchmarks/results/ceiling-2026-10-15/README.md#L33) |
| V8 allowed to inline our large procedures | `nboyer` 1.5% faster, `deriv` 3% and `earley` 12% slower | an inliner of ours waits | R154 [L4046](../compiler_findings.md#L4059) |
| Types and ranges inferred for small integers | every test left out 1.09x on `sum`; a 32-bit test first 1.28x | the test built (task 124), no inference | R162 [L4169](../compiler_findings.md#L4182) |
| Calls to known local procedures (task 138) | 1.01-1.06x on seven programs, 1.03x geometric mean | not worth building for speed | [compiler_plan_completed.md:135](../compiler_plan_completed.md#L135), [ceilings README:17-29](../../benchmarks/results/ceilings-138-139-2026-10-18/README.md#L17) |
| A closure as one function (task 139) | list class 1.08x over 16 programs (`graphs` 1.37x, `lattice` 1.31x) | planned soundly as task 142 | [compiler_plan_completed.md:136](../compiler_plan_completed.md#L136) |
| No resumable forms under the tier (task 140) | 1.11-1.44x on the `run_tier.js` sets; compiling 1.6-2.0x faster | planned as task 143, forms made when first needed | R167, [interpreted-share README:53-58](../../benchmarks/results/interpreted-share-2026-10-18/README.md#L53) |
| Dropping `source` from every pair | `earley` 15.2-15.5 against 16.3 ms; `sboyer` slower; the rest level | not done | [compiler_plan_completed.md:107](../compiler_plan_completed.md#L107) |
| A program's own copy of its libraries' code (task 95) | `destruc`, `peval`, `scheme` 10-18% faster, the list class 2%; every page 23 ms slower to start | not shipped | [compiler_plan_completed.md:90](../compiler_plan_completed.md#L90) |
| Compiling every top-level form that makes procedures (task 112) | canonical set 4,450 → 4,656 ms, test files 1,678 → 2,671 ms | not done; hot unnamed closures compiled at 200 calls instead (task 130) | [compiler_plan_completed.md:122](../compiler_plan_completed.md#L122) |
| Compiling every procedure at definition | 0.08-0.19 ms a procedure, not 1 ms; buys nothing in a normal run | policy kept, for a different reason (a page waits for the compiler) | R144 |
| Inner loops of declined procedures (task 58) | 9 of 2,422 corpus definitions declined for a control form | not done | [compiler_plan_completed.md:102](../compiler_plan_completed.md#L102) |
| An escape fast path (37b) | covers 9 of 77 corpus captures in its local scope; `puzzle` at most 10% | moved down; revisit with the callback scope | R111 [L3263-3288](../compiler_findings.md#L3276) |
| Declining procedures that capture (the old default) | faster on 3 of 9 capturing programs (`btsearch` 4.5x), slower on 5 (`quicksort` 21x); escapes 1.5-3.9x faster compiled | captures compiled, re-entered ones switched back | R90 [L2661](../compiler_findings.md#L2674), R86 |
| Primitives (strings) in Scheme (task 61) | `string-append` 66x, `substring` 22x, `string=?` 40x slower over four primitives | primitives stay JavaScript | [compiler_plan.md:445-456](../compiler_plan.md#L445) |
| Numeric tower dispatch in Scheme (task 65) | dispatch at most ~15% of `chudnovsky` | primitives stay JavaScript | R119, [compiler_plan.md:457-463](../compiler_plan.md#L457) |
| The evaluator in Scheme (task 68) | 1.06x the JavaScript evaluator on its kernels, 1.23x on the canonical suite interpreted, up to 1.9x on `parsing` and `compiler`; ~860 KB more on a page | closed 2026-10-11; branch kept | [compiler_plan_completed.md:113](../compiler_plan_completed.md#L113) |
| A faster evaluator (task 125) | the evaluator is 2-16% of a first run | waits; its case is the REPL's debugger, 64-268x the tier's time | R167, [compiler_plan.md:311](../compiler_plan.md#L311) |
| Raw-double entries for `fibfp`-like procedures (task 88) | boxes concentrated in four kernels (`quicksort`, `fft`, `fibfp`, `mbrotZ`) | waits for non-benchmark code that needs it | [compiler_plan.md:304](../compiler_plan.md#L304) |
| Remainder by division in Chrome (task 104) | 2.5x faster beyond V8's small integers in Chrome, 15% slower in Node's small case | not kept | [compiler_plan_completed.md:100](../compiler_plan_completed.md#L100) |
| Omitting never-runnable twins (task 41) | 1.9% of the libraries' code | the large lever is not shipping twins at all | R132 |
| Lazy basic block versioning; continuations by generators; start-up snapshots | researched, not measured: V8 already types the tests once they are in a typable form; every call made resumable is slower (true of generators and CPS; the assessment wrongly grouped Loitsch's and Stopify's lazy schemes with them, see [considered_and_rejected.md](considered_and_rejected.md) §2.5); start-up matters little | not recommended | [compiler_assessment_2026-10-18.md:79-130](../compiler_assessment_2026-10-18.md#L79) |
| A WebAssembly backend | not measured | revisit when stack switching ships unflagged | [compiler_assessment_2026-10-18.md:86-94](../compiler_assessment_2026-10-18.md#L86) |

---

## 7. Threats to validity, as the documents record them

- **Kernels, not applications.** The canonical programs are "a handful of procedures and one hot loop
  each" ([compiler_plan.md:41](../compiler_plan.md#L41)); on the tier's policy they pointed the wrong way
  (task 80). The project's first suite was fitted to its optimizations: ~12x there was 1.39x on its own Scheme
  (R20). The canonical suite is almost as concentrated on inline expansions, 88.7% of calls a program against
  91.1% (R130), though R135 found the share does not separate kernels from applications (`compiler`, an
  application, 92.0%). Hence the transfer checks (`run_tier.js` sets, `run_macro.js`).
- **Three classes rest on two to four programs** (bignum, string, vector; continuation on three)
  ([L1244-1245](../r7rs_benchmark_results.md#L1244)); BiwaScheme's and LIPS's class figures on one or two.
- **What the intervals measure.** Only the fourth stocktake gives intervals, and they are of the noise
  between runs within a cell (a bootstrap over each cell's samples), most within 1-2%; they say nothing of
  the choice of programs or of V8's process-to-process variance. That variance was measured for the
  Stage 2a bake-off only, in 20 processes (B 17.3-18.0x, A 12.6-13.2x;
  [bakeoff-variance-2026-11-07.md](../../benchmarks/results/bakeoff-variance-2026-11-07.md)).
- **Different counts, different shares of the first iteration.** Calibrating each column to a second's run
  divides any fixed per-run cost (the tier's compiling, V8 warming a large program) by different counts
  (R155, R166). `compiler` and `sjscompiler` must be compared at equal counts.
- **Side-by-side copies.** A copy of the repository and the repository ran identical code differently,
  `fibc` about a fifth slower, cause not found; before and after are compared from two copies of equal
  standing (R142 [L3828-3843](../compiler_findings.md#L3841)).
- **The process's history.** A codegen comparison must run in a process that has run other code first: a
  never-taken call in a hot loop's branch cost 7x (R120); V8's pretenuring of saved frames depended on what
  the process had loaded (R164); OSR left a long-running loop 20% slower (R150); an inlining threshold
  (460 bytes of bytecode) made `sum` 0.89x with unchanged loop code ([sum-loop README:44-52](../../benchmarks/results/sum-loop-2026-10-18/README.md#L44)).
- **Node against a page.** Figures from source modules are not what a page runs: the bundled runtime object
  was in dictionary mode until task 101 (R141); Chrome against Node differs by 1.4-3.2x on some programs
  (`bv2string` 2.7x slower, `string` 3.2x faster) ([compiler_plan_completed.md:98](../compiler_plan_completed.md#L98)).
- **The harness did not run programs as users run them**, three times over: libraries read into the
  program's environment (R136); libraries loaded from source rather than restored from tables in
  `run_tier.js` (R124, R126); programs open rather than closed (task 132). Each was found and fixed, and
  figures before each fix are of the old setup.
- **What "the interpreter" means changed**: libraries interpreted from source (`sjs-libsrc`, before
  2026-10-12) against restored compiled (`sjs-interp`), so tier-over-interpreter ratios from September
  (e.g. 126x) and from the stocktakes (e.g. 130x) are not one series.
- **Machine load.** One machine, in use: load 1.5-3.5 with 5-7 GB swap in the first stocktake; a Gambit
  build of `compiler` to C left GCC running 45 minutes; `slatex` raises macOS indexing; programs measured
  through spikes were measured again and agreed to 1-8% ([L482-486](../r7rs_benchmark_results.md#L482),
  [L890-894](../r7rs_benchmark_results.md#L890)). In the third, `compiler`'s first pass ran beside Gambit's
  GCC build and every column was 7-45% slower, so the earlier stocktakes' `compiler` figures are suspect
  ([L242-246](../r7rs_benchmark_results.md#L242)). The September reference times were one run each on a
  loaded machine, ±2x per program ([L998-1002](../r7rs_benchmark_results.md#L998)); the closed-world ceiling
  ran at load 2.2-7.8 ([ceiling README:7](../../benchmarks/results/ceiling-2026-10-15/README.md#L7)).
- **Measurement bugs found in the apparatus**: timing that could not resolve the work; analysis charged to
  ours only; Racket's millisecond clock (R24); a `read` shim that ignored its port (R27); `equal`'s native
  figures divided by counts it never ran (R157); a profile whose sampling overhead was 66% of samples
  (R19); the stocktake page rounding a five-digit time into a different magnitude
  ([CHANGES.md:16247-16252](../../CHANGES.md#L16247)).
- **Comparability with the others.** Our sizes, not upstream's; Chez on the Petite wrapper (R6RS) because
  Chez 10 has no R7RS libraries; Kawa and the JavaScript Schemes on preludes of ours; Racket compiles on load;
  `slatex`'s check accepts anything; LIPS reinstalled at the same version ran `deriv`, `primes`, `simplex`
  1.4-6x slower ([L163-166](../r7rs_benchmark_results.md#L163), [L494-498](../r7rs_benchmark_results.md#L494)).
- **Conflicting baseline figures.** Stage 0's `fib(25)` is 564.5 ms in [performance_baseline.md:91](../performance_baseline.md#L91),
  591.7 ms in its raw data [baseline_standard.json](../../benchmarks/baseline_standard.json), and 593 ms in
  [performance_progress.md:26](../performance_progress.md#L26); `history.json`'s Stage 1 commit `044aa69`
  is reachable from no branch. Bignums against `gsi` are 52.8x (R0's note, R29) and 53.2x
  ([L1068](../r7rs_benchmark_results.md#L1068)), measured before and after increment 2c′.
- **Counts that disagree.** Task 113's outcome says eighteen columns ran `sjscompiler`
  ([compiler_plan_completed.md:115](../compiler_plan_completed.md#L115)); its report shows 17 that ran and
  three that failed ([sjscompiler-2026-10-14.md:25-44](../../benchmarks/results/sjscompiler-2026-10-14.md#L25)).
- **ROADMAP's delivered table is stale against the stocktakes**: "2.5x plain JavaScript on calls", "lists
  (1.7x)" against Gambit's JavaScript, and per-class "against the interpreter" figures (`fixnum` 143-144x
  ... `continuation` 2.7x) added with task 43 without a recorded method
  ([ROADMAP.md:257](../../ROADMAP.md#L257)); the third stocktake has 1.15x, 0.30x and 109-268x, the fourth 1.15x, 0.30x and 108-269x.

---

## 8. Candidate figures for a paper

| figure | data | notes |
|---|---|---|
| Per class, built ahead of time over Chez, Racket and Gambit-C, four stocktakes | `stock-2026-10-{12,16,17}.jsonl` and `stock-2026-11-07.jsonl` cell records; the class tables at [L110-119](../r7rs_benchmark_results.md#L110), [L226-235](../r7rs_benchmark_results.md#L226), [L405-414](../r7rs_benchmark_results.md#L405), [L835-844](../r7rs_benchmark_results.md#L835) | log scale; mark the change of program set between the first and second |
| The configuration ladder, `main` → `pure` → `interp` → `tier` → up front → ahead, per class | [L73-82](../r7rs_benchmark_results.md#L73) (with intervals) or the per-program cells | log scale; shows that nearly all the gain is `interp → tier` |
| Every program, ours ahead of time against Chez (scatter) and against plain JavaScript (seven points) | [stock-2026-11-07.md:170-227](../../benchmarks/results/stock-2026-11-07.md#L170) | the stocktake page already draws similar charts ([stock-2026-11-07.html](../../benchmarks/results/stock-2026-11-07.html)) |
| Schemes on V8: ours (interp, tier, ahead) against BiwaScheme, LIPS, Gambit → JS, plain JS | the same | note BiwaScheme's and LIPS's coverage |
| The compiler as a program across 17 columns | [L653-671](../r7rs_benchmark_results.md#L653), [sjscompiler-2026-10-14.jsonl](../../benchmarks/results/sjscompiler-2026-10-14.jsonl) | add the equal-count correction (R155) |
| Iterations against ms an iteration, ahead and up front, `sjscompiler` | [L574-582](../r7rs_benchmark_results.md#L574) | a methods figure: why calibrated counts mislead |
| The closed-world ceiling, switch by switch | [ceiling README:33-50](../../benchmarks/results/ceiling-2026-10-15/README.md#L33), its `.jsonl` | the "what not to build" figure |
| Where a first run goes under the tier | [interpreted-share README:13-41](../../benchmarks/results/interpreted-share-2026-10-18/README.md#L13), `runs-*.json` | stacked bars by set |
| The progress timeline: `fib` from 6,524 ms (`fib(30)`, R0) through Stages 1-2b | R0, R4, R8, R17, R18 | `fib(30)` and `fib(25)` must not share an axis (R8) |
| Tier over interpreter by class, before and after `letrec` (R39) and the library (R45-R48) | [L1132-1141](../r7rs_benchmark_results.md#L1132), R39 table | the "coverage, not code generation" story |
| Start-up phases, page and CLI, and ahead of time | R129, task 99 | |
| Corpus decline reasons | [corpus_decline_results.md:36-46](../corpus_decline_results.md#L36), [L111-117](../corpus_decline_results.md#L111) | 98% of control declines end at `call/cc` |
