# Measured results

Raw material for an evaluation section: what Scheme-JS's compiler has been measured to do, how it was
measured, and where the measurements are weak. Nothing here was re-measured for this document; every
figure is quoted from a record in the repository, with a link to the line it comes from. Where this
document computes something from recorded figures (a ratio of two recorded times), it says so.

Compiled from the branch `compiler-investigation` at `4f6d37d`, whose last commit is dated 2026-10-18;
nothing was committed between then and 2026-11-06, when this was written. The fourth stocktake, of
2026-11-07 at `3470f85`, was added on 2026-11-07. Brought up to date on 2026-12-08 at `4ba11f0`: tasks
145-185, the optimizer plan's milestones P0.1-P7.2 (§3.3), the engines and browsers runs (§5.5), and
stocktakes five to nine; §4 is now the ninth, of 2026-12-07 at `d2f8d86`; the earlier stocktakes'
figures are kept in §3.2 as history, and the fourth's section whole, as it was, in §3.4.

Line links into [r7rs_benchmark_results.md](../r7rs_benchmark_results.md) and
[compiler_plan.md](../compiler_plan.md) were re-pointed on 2026-12-08 to those files at `4ba11f0`; the
first grows at its top with every stocktake, the second is rewritten, so a link may drift again. Links
into the append-only logs (findings, completed tasks, `CHANGES.md`) do not move. Links into the harness's
code (`benchmarks/`) carry the line numbers of `4f6d37d` and were not re-checked.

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
[performance_baseline.md:7](../performance_baseline.md#L7)). Node v24.11.1 carries V8
13.6.233.10-node.28 (`node -p process.versions.v8`, run on the machine 2026-12-08). The records name
Node's version, not V8's, but a Node release ships one V8, and all 35 `session` lines in
`benchmarks/results/*.jsonl`, 2026-10-12 to 2026-12-07, name v24.11.1. Each stocktake's records open with a
`session` line naming the machine, load, commit and every implementation's version
([compare_r7rs.js:58](../../benchmarks/compare_r7rs.js#L58)).

| implementation | version (2026-10-16, 2026-10-17 and 2026-11-07 sessions) | source |
|---|---|---|
| Node (runs ours, Gambit's JavaScript, BiwaScheme, LIPS, plain JavaScript) | v24.11.1, V8 13.6.233.10-node.28 | [stock-2026-11-07.md:6](../../benchmarks/results/stock-2026-11-07.md#L6) |
| Gambit | 4.9.5, Homebrew, configured for `gcc-13`, run with a `gcc-13 -> gcc-16` shim | [stock-2026-11-07.md:7](../../benchmarks/results/stock-2026-11-07.md#L7), [L3](../../benchmarks/results/stock-2026-11-07.md#L3) |
| Racket CS | 8.6, with the `r7rs` package at `dfe5a96` | [stock-2026-11-07.md:8-9](../../benchmarks/results/stock-2026-11-07.md#L8) |
| Chez Scheme / Petite Chez | 10.4.1 | [stock-2026-11-07.md:10](../../benchmarks/results/stock-2026-11-07.md#L10) |
| Chibi | 0.12.0 | [stock-2026-11-07.md:11](../../benchmarks/results/stock-2026-11-07.md#L11) |
| Guile | 3.0.11 | [stock-2026-11-07.md:12](../../benchmarks/results/stock-2026-11-07.md#L12) |
| Kawa | 3.1.1 on Java 26.0.1 (OpenJDK 64-bit server VM) | [stock-2026-11-07.md:13-14](../../benchmarks/results/stock-2026-11-07.md#L13) |
| BiwaScheme | 0.7.5 | [stock-2026-11-07.md:15](../../benchmarks/results/stock-2026-11-07.md#L15) |
| LIPS | 1.0.0-beta.23.1 | [stock-2026-11-07.md:16](../../benchmarks/results/stock-2026-11-07.md#L16) |

From the fifth stocktake (2026-11-24) on, two versions differ and one implementation is new: Gambit is
4.9.8, configured for `gcc-16`, with its SRFIs linked into the JavaScript build as Gambit built them,
where until the fourth Gambit's JavaScript interpreted them from a 2022 install, so its `sjscompiler`
cells to the fourth were not all compiled code; and Hoot 0.10.0, Spritely's compiler of Guile to
WebAssembly, is a column, run by the same Node
([stock-2026-12-07.md:7-19](../../benchmarks/results/stock-2026-12-07.md#L7),
[r7rs_benchmark_results.md:1476-1499](../r7rs_benchmark_results.md#L1476)). Every other version is
the table's. The engines runs add SpiderMonkey 162.0b1 and JavaScriptCore build 327649, as jsvu
installs their shells; the browsers run Chrome 158.0.8127.37, Firefox 160.0.1 and Safari 26.6.2 (§5.5).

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
  comparable with upstream's published tables ([r7rs_benchmark_results.md:2936](../r7rs_benchmark_results.md#L2936)).
- **Program provenance and checks.** Each run checks its own answer (`run-r7rs-benchmark` in upstream's
  `common.scm`). `slatex`'s check accepts any answer, as upstream's does
  ([README.md:111](../../benchmarks/r7rs/README.md#L111)). `equal` does its work once whatever count it is
  given, so since 2026-10-15 it runs at a count of one (`ignoresCount`;
  [manifest.js:224](../../benchmarks/r7rs/manifest.js#L224), R157).
- **`compiler`** is Gambit's compiler, vendored at the pinned commit on 2026-10-07: 11,199 lines and
  1,346 definitions ([compiler_findings.md:3686](../compiler_findings.md#L3686)).
- **`sjscompiler`** is Scheme-JS's own compiler, made from `src/compiler/` by
  `benchmarks/r7rs/sjscompiler/make.scm`, compiling the 62 procedures of its own lowering pass to
  JavaScript, 348,437 characters an iteration ([r7rs_benchmark_results.md:2329](../r7rs_benchmark_results.md#L2329)).
  Every Scheme runs the same compiler on the same input; each gets the 26 SRFI 1, 151 and 152 procedures
  the compiler calls from its own SRFI implementations where they work, else Scheme-JS's portable Scheme,
  else SRFI 151's reference implementation; the compiler's weak tables are association lists in every
  Scheme, Scheme-JS included ([README.md:117-159](../../benchmarks/r7rs/README.md#L117),
  [r7rs_benchmark_results.md:2400-2412](../r7rs_benchmark_results.md#L2400)).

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

**The modern programs** (from 2026-12-03, in the stocktakes from the eighth, 2026-12-05). Five programs
written for this implementation in R7RS's newer idioms, the manifest's `suite: 'modern'`
([manifest.js:283-310](../../benchmarks/r7rs/manifest.js#L283),
[benchmarks/r7rs/README.md:180-200](../../benchmarks/r7rs/README.md#L180)), each in a class:
`modular-adt` (records and `case-lambda`) and `lazy-streams` (promises) are calls, `values-pipeline`
(multiple values) a fixnum program, `hash-text` (SRFI 125's hash tables, SRFI 152's strings) a string
program, and `symbolic-rewriter` (SRFI 241's `match`) a list program. With one or two programs a class,
a modern class's figure is a program's. The stocktakes report them apart from the canonical programs
and then both together, by class, never as one figure
([r7rs_benchmark_results.md:173-178](../r7rs_benchmark_results.md#L173),
[L234-238](../r7rs_benchmark_results.md#L234)). They were written for the optimizer plan's Phase 0
(P0.2, §3.3); two of their early figures were later found to measure the wrong thing (R206, R208; §7).

**The plain JavaScript translations** (from 2026-12-06). Until then the `plain-js` column was seven
hand-written kernels; it is now a translation of 39 canonical programs and all five modern ones, each
the same algorithm on the same data, under rules in
[plain_js/README.md](../../benchmarks/r7rs/plain_js/README.md): a list a chain of pairs, a vector a
packed array, a record a class, a hash table a `Map`, promises in SRFI 45's three states, multiple values
an object, every self tail call a jump, integers past 2^53 `BigInt`s, and none of Scheme's checks. Each
translation was reviewed against its Scheme, and the rules tightened wherever one was cheaper than the
algorithm the Scheme states. The 13 programs without one need proper tail calls (`cpstak`), `call/cc`
(`ctak`, `fibc`), are large (`compiler`, `sjscompiler`, `slatex`, `scheme`, `dynamic`, `nucleic`), or
were in no batch (`conform`, `triangl`, `equal`, `gcbench`)
([r7rs_benchmark_results.md:388-407](../r7rs_benchmark_results.md#L388),
[L481-489](../r7rs_benchmark_results.md#L481)). **Ratios against plain JavaScript before 2026-12-06 are
against the old kernels and cannot share an axis with the translations**: on the seven programs both
had, the translations run 1.30-1.74 times faster than the kernels did, the old ones having made each
procedure a closure at every call ([L409-418](../r7rs_benchmark_results.md#L409)).

**The host-JavaScript programs** (P0.2, 2026-12-03). `dom-scene` (a mock DOM and canvas scene updated
through `js-ref`, `js-set!`, `js-invoke`, `js-obj` and `define-class`) and `event-loop` (callbacks from
JavaScript into Scheme, `async-lambda` promise chains, `guard` and `parameterize`), each beside a plain
JavaScript version, run by `benchmarks/run_host_js.js` only
([new_compiler_optimizer_plan.md:124-126](../new_compiler_optimizer_plan.md#L124)). They are in no
stocktake; their figures are in §3.3.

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
2026-10-15 is of open programs** ([r7rs_benchmark_results.md:2197-2206](../r7rs_benchmark_results.md#L2197)).

### 1.4 The other implementations

Each is given the program as upstream's runner gives it, with upstream's vendored preludes and postludes,
but where noted ([r7rs_columns.js:22-58](../../benchmarks/lib/r7rs_columns.js#L22),
[README.md:217-245](../../benchmarks/r7rs/README.md#L217)):

| column | how it runs (from `r7rs_columns.js`) |
|---|---|
| `gambit-gsi` | `gsi FILE`, upstream's Gambit prelude ([L421](../../benchmarks/lib/r7rs_columns.js#L421)) |
| `gambit-js` | built once with `gsc -target js -exe`, run by the same Node as ours ([L426](../../benchmarks/lib/r7rs_columns.js#L426)) |
| `gambit-c` | built once with `gsc -exe` with upstream's `(declare (standard-bindings) (extended-bindings) (block))`, safe mode, plus `-D___SUPPORT_MULTIPLE_C_COMPILERS` ([L436](../../benchmarks/lib/r7rs_columns.js#L436), [r7rs_benchmark_results.md:2627](../r7rs_benchmark_results.md#L2627)) |
| `racket`, `racket-jit`, `racket-interp` | `racket`, compiling on load (not `raco make`), with `PLT_CS_JIT=1` or `PLT_CS_INTERP=1` for the last two; Racket's own libraries are machine code in every mode ([L455](../../benchmarks/lib/r7rs_columns.js#L455)) |
| `chez` | `chez --optimize-level 2 --program FILE`, on upstream's **Petite** wrapper (R6RS plus the few R7RS names), since Chez 10 has no R7RS libraries ([L471](../../benchmarks/lib/r7rs_columns.js#L471)) |
| `petite` | Petite Chez, the interpreter, as upstream runs it |
| `chibi` | `chibi-scheme` |
| `guile` | `guild compile -O3`, the result loaded; `guile-interp` runs the source with Guile's compiling off ([L488](../../benchmarks/lib/r7rs_columns.js#L488)) |
| `kawa` | `kawa --full-tailcalls FILE`, a prelude of ours that only names it ([L505](../../benchmarks/lib/r7rs_columns.js#L505)) |
| `biwascheme`, `lips` | preludes of ours, the program without its imports, its input as data ([L509](../../benchmarks/lib/r7rs_columns.js#L509)) |
| `plain-js` | to the fourth stocktake, hand-written JavaScript for seven programs: `fib`, `tak`, `ack`, `fibfp`, `sum`, `sumfp`, `nqueens` ([plain_js_kernels.js:26-83](../../benchmarks/r7rs/plain_js_kernels.js#L26)); from 2026-12-06 the 44 faithful translations of §1.2, run by the same Node as ours |
| `hoot` | from the fifth stocktake, Hoot 0.10.0: each program compiled by Guile Hoot to WebAssembly and run by the same Node as ours |

The report groups each configuration of ours with the implementations it is fairly compared to
([r7rs_columns.js:555-581](../../benchmarks/lib/r7rs_columns.js#L555)): the interpreters (ours: `main`,
`pure`, `interp`) with BiwaScheme, LIPS, `gsi`, Racket's interpreter mode, Petite, Chibi and Guile's
interpreter; the tier with Racket's JIT mode, Guile and Kawa; ahead of time and up front with Gambit's
JavaScript and plain JavaScript (and, from the fifth, Hoot); ahead of time with Racket, Chez and
Gambit's C, "for scale".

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
| `r7rs_shell_columns.js`, `r7rs_browser_columns.js`, `r7rs_chrome.js` (`benchmarks/lib/`, 2026-11-24/25) | The stocktake's columns on SpiderMonkey's and JavaScriptCore's shells (jsvu), and in Chrome, Firefox and Safari, each browser running the shells' scripts in a page (Chrome and Firefox headless through Puppeteer, Safari through `safaridriver`; a run whose page was hidden is refused); `r7rs_chrome.js` runs Chrome with nothing attached, since task 151 found Puppeteer's DevTools protocol made throws costlier ([r7rs_benchmark_results.md:1322-1342](../r7rs_benchmark_results.md#L1322), §5.5). |
| [`run_fast.js`](../../benchmarks/run_fast.js#L1) (`benchmark:quick`, `:task`, `:phase`; P0.1, 2026-12-03) | A differential runner for one change: it skips programs whose generated JavaScript (with the library code it reaches and `runtime.js`) hashes the same in both trees, reuses calibrated counts from a cache, and times the rest A-B-B-A on paired workers, half the cores, stopping early once the result is clear; quick warm in about 4 s ([compiler_plan_completed.md:176](../compiler_plan_completed.md#L176)). The optimizer arc's per-milestone figures are mostly its. |
| `run_modern.js`, `run_host_js.js` (P0.2) | The modern programs on Scheme-JS alone, checking the tier's answers against `--no-compile`'s; the host-JavaScript programs against their plain JavaScript versions, interpreted and under the tier. `run_modern.js`'s `heap(tier)` column is not allocation (R206). |

Two rules govern how these are used ([compiler_plan.md:32-58](../compiler_plan.md#L32)): a code-generation
change ships when it **improves at least one class and regresses none**
([r7rs_benchmark_results.md:2893](../r7rs_benchmark_results.md#L2893)); before designing, a **ceiling**
(an unsound prototype bounding the gain) and a **profile**; before and after are **two copies of the
repository side by side**, never a copy against the repository (R142). Two more were added later. Across
engines, **Chrome and V8 decide; Firefox and Safari weigh in but cannot overrule**: a change that slows V8
beyond the noise on any class does not land, and code generated differently per engine is avoided (the
user's principle, 2026-11-25; [compiler_plan.md:963](../compiler_plan.md#L963)). For the optimizer arc
(2026-12-03 on), its estimated speedups are hypotheses, not measurements; a milestone of size M or L first
gets an unsound ceiling where one can be hand-edited in generated JavaScript in about 20 minutes, or a
minimal Scheme prototype where it cannot; and its **keep bar** is correctness across all suites plus a
targeted class at least 5% faster or targeted programs at least 15%, or bundle or compile latency materially
less, or an R7RS or tier gap closed, with no class on V8 regressed; otherwise it is reverted and recorded as
a finding ([new_compiler_optimizer_plan.md:31-36](../new_compiler_optimizer_plan.md#L31)).

### 1.7 Where the documents and the code disagree

The code wins in each case; these are listed for whoever writes the method section.

1. **"The first run is thrown away."** [r7rs_benchmark_results.md:2607](../r7rs_benchmark_results.md#L2607)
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
5. **"0.16-0.88 its time"** against Gambit's JavaScript ([r7rs_benchmark_results.md:1918](../r7rs_benchmark_results.md#L1918)):
   the report's bignum class is 0.016 ([stock-2026-10-17.md:120](../../benchmarks/results/stock-2026-10-17.md#L120)),
   so the range is 0.016-0.88. (Both in the 2026-10-17 section; the 2026-11-07 section gives the range
   right, 0.015-0.78, [r7rs_benchmark_results.md:1802](../r7rs_benchmark_results.md#L1802).)
6. **"0.41-0.70 times BiwaScheme's time"** for the interpreter ([r7rs_benchmark_results.md:1902](../r7rs_benchmark_results.md#L1902)):
   the report's continuation class is 0.73 over two programs ([stock-2026-10-17.md:91](../../benchmarks/results/stock-2026-10-17.md#L91)).
   The 2026-11-07 section has 0.41-0.74, which agrees with its report
   ([r7rs_benchmark_results.md:1786](../r7rs_benchmark_results.md#L1786)).
7. **LIPS "28 programs as before"** ([r7rs_benchmark_results.md:1861](../r7rs_benchmark_results.md#L1861)): it
   ran 27 in each earlier stocktake ([stock-2026-10-16.md:45](../../benchmarks/results/stock-2026-10-16.md#L45)),
   28 in the third, `lattice` now within budget. In the fourth it ran 28 again, `mbrot` within the budget
   and `lattice` over it ([r7rs_benchmark_results.md:1841](../r7rs_benchmark_results.md#L1841)).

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
| 2026-09-21 | Coverage, not code generation | tier over interpreter by class went call 5.70x → 21.79x, list 1.92x → 10.14x, flonum 2.95x → 10.18x, continuation 1.00x → 3.18x; "not one of these gains came from changing how code is generated" | [r7rs_benchmark_results.md:2825-2847](../r7rs_benchmark_results.md#L2825), R46-R48 |
| 2026-09-21..26 | Code generation (tasks 18-27) | compiled over interpreted tier, commit `803ed49`, loaded machine: flonum 126.48x, call 86.70x, fixnum 58.47x, vector 39.08x, list 24.46x, continuation 4.32x, bignum 1.23x, string 1.04x | [r7rs_benchmark_results.md:2805-2818](../r7rs_benchmark_results.md#L2805) |
| 2026-09-27 | First comparison of compiled code with other Schemes (task 36) | ours over theirs, default sizes: against Gambit compiled to JavaScript call 0.89x, fixnum 1.10x, flonum 0.27x, string 0.04x, vector 1.20x, list 0.60x, bignum 1.65x, continuation 2.59x; against plain JavaScript call 2.5x, fixnum 6.3x, flonum 2.6x; `fib` 2.9x | [r7rs_benchmark_results.md:2654-2673](../r7rs_benchmark_results.md#L2654) |
| 2026-09-27 | Top-level expressions compiled (task 35) | `nboyer` 16.1 → 0.23 s, `sboyer` 19.7 → 0.22 s: they had never been compiled | R84 [L2557-2570](../compiler_findings.md#L2570) |
| 2026-09-27 | The tier on by default (task 34) | `fib(30)` from the CLI 1,821 → 64 ms; `fib(25)` in the browser 166 → 16 ms | [compiler_plan_completed.md:49](../compiler_plan_completed.md#L49) |
| 2026-10-05 | Bignums profiled (task 42) | `pi` 560 → 2.0 ms and `chudnovsky` 10 → 0.15 ms compiled: 98% had been `exact-integer-sqrt`'s Newton iteration; the class 1.2x → 7x over the interpreter | R119 [L3405-3418](../compiler_findings.md#L3418) |
| 2026-10-06 | Small exact integers as JavaScript numbers (task 43) | new over old, compiled: fixnum 0.59x, vector 0.61x, flonum 0.79x, call 0.81x, list 0.82x, bignum **1.22x**; all 44 programs 0.81x; `fibfp` **1.81x**, `fft` 1.18x; a CLI start 10-13 ms slower | [CHANGES.md:12918-12932](../../CHANGES.md#L12918) |
| 2026-10-07 | Unwinds not `Error`s (task 96); captures finished without the interpreter (task 77) | compiled `ctak` 152 → 68 ms, `fibc` 104 → 36 ms; then `ctak` 1.65x, `fibc` 2.5x, the continuation class 1.6x, `puzzle` 7% slower | [compiler_plan_completed.md:91-92](../compiler_plan_completed.md#L91) |
| 2026-10-07/08 | Whole programs ahead of time (tasks 98, 99) | 43 of 45 default-profile programs ran at 0.52-1.02 times the tier's time, median 0.93 | [compiler_plan_completed.md:94](../compiler_plan_completed.md#L94) |
| 2026-10-08 | The runtime object, bundled (task 101) | through the page bundle `nboyer` 1.92x, `browse` 1.77x, `deriv` 1.37x faster; a frozen null-prototype namespace had kept V8 in dictionary mode | R141 [L3807-3820](../compiler_findings.md#L3820) |
| 2026-10-12 | **First stocktake** | §3.2 | [r7rs_benchmark_results.md:2414](../r7rs_benchmark_results.md#L2414) |
| 2026-10-15 | The closed world (tasks 114, 126, 123, 132) | primitive guards dropped for what a closed unit imports: ahead of time 1.21x over 15 programs (`array1` 1.96x), the tier 1.20x through the CLI; closed against open programs, the tier 1.22x, up front 1.24x | [compiler_plan_completed.md:125-127](../compiler_plan_completed.md#L125) |
| 2026-10-15 | `equal` and `gcbench` (tasks 117, 118) | `equal` ahead of time 10.4 → 1.91 s a run; `gcbench` 6.5 → 1.33 s (record procedures, not GC) | [compiler_plan_completed.md:120-121](../compiler_plan_completed.md#L120) |
| 2026-10-16 | **Second stocktake** | §3.2 | [r7rs_benchmark_results.md:1958](../r7rs_benchmark_results.md#L1958) |
| 2026-10-17 | Self tail calls in-process (133); 32-bit integer test (124) | under the tier call class 1.15x (`takl` 1.70x); fixnum 1.10x under the tier, 1.11x ahead (`sum` 1.28x) | [compiler_plan_completed.md:130-131](../compiler_plan_completed.md#L130) |
| 2026-10-17/18 | **Third stocktake** | §3.2 | [r7rs_benchmark_results.md:1849](../r7rs_benchmark_results.md#L1849) |
| 2026-10-18 | Saved frames by constructors (task 135) | under the tier `ctak` 1.63x, `fibc` 1.29x, the continuation class 1.28x; `sum` 0.89x (an inlining threshold, task 136) | [compiler_plan_completed.md:132-133](../compiler_plan_completed.md#L132) |
| 2026-11-07 | **Fourth stocktake**, with 95% intervals | §3.2 | [r7rs_benchmark_results.md:1721](../r7rs_benchmark_results.md#L1721) |
| 2026-11-24 | The suite on SpiderMonkey and JavaScriptCore (task 145); Gambit 4.9.8 and Hoot added | ours interpreted 0.84-0.98 of its V8 time on SpiderMonkey, 0.47-0.59 on JavaScriptCore; ours compiled 1.5-2.6 times its V8 time on SpiderMonkey outside bignums and strings (Gambit's JavaScript 0.91-1.54), faster than on V8 on JavaScriptCore but for floats (1.26); built ahead faster than Gambit's JavaScript in every class but continuations, and than Hoot in every class, on all three | [compiler_plan_completed.md:139](../compiler_plan_completed.md#L139); §5.5 |
| 2026-11-24 | **Fifth stocktake** | §3.2 | [r7rs_benchmark_results.md:1474](../r7rs_benchmark_results.md#L1474) |
| 2026-11-25 | The browsers (task 147); continuations in Chrome (task 151) | headless is what users see (0.96-1.04); Firefox is its shell, Safari its shell a fifth slower; `ctak` and `fibc` built ahead 3.3 times their Node time in Chrome was the harness: Puppeteer's `Runtime` domain made `ctak` 3.9 times slower | [compiler_plan_completed.md:140-141](../compiler_plan_completed.md#L140); §5.5 |
| 2026-11-26 | A loop entered once placed inside its procedure (149); loops on small integers (141); resumable forms made when first needed (143) | 149: the list class 1.04-1.05x in both tiers, `triangl` 1.26-1.35x, `destruc` 1.21-1.34x. 141: `sum` 2.29-2.41x, `mbrot` 1.63-1.64x, the fixnum class 1.24-1.26x. 143: `run_tier.js`'s sets run once 1.06-1.18x (canonical 1.18x, where R167's unsound ceiling was 1.44x), compiling 1.30-1.37x | [compiler_plan_completed.md:143](../compiler_plan_completed.md#L143), [L145-146](../compiler_plan_completed.md#L145) |
| 2026-11-27 | A closure as one function (142); the libraries shared in-process (137); raw doubles (88) | 142, built ahead: list 1.088x, call 1.097x, continuation 1.123x (`cpstak` 1.74x, `graphs` 1.48x), 139's ceiling reached soundly; making a closure 4.0 ns against 18.8. 137: the list class's distance to built ahead 1.10 → 1.04 up front, 1.17 → 1.11 under the tier; `run_tier.js`'s corpus 1.31x. 88: `fibfp` 3.25x under the tier, 3.21x built ahead | [compiler_plan_completed.md:147](../compiler_plan_completed.md#L147), [L149](../compiler_plan_completed.md#L149), [L152](../compiler_plan_completed.md#L152) |
| 2026-11-27/28 | Before and after the month (`4ac24d5` against `9fb33e5`); **sixth stocktake** | run once as a page runs them, classes 1.19-1.45x, corpus 1.53x; built ahead 1.006-1.359x by class; §3.2 | [r7rs_benchmark_results.md:1286-1320](../r7rs_benchmark_results.md#L1286), [L1126](../r7rs_benchmark_results.md#L1126) |
| 2026-11-28 | Up front against built ahead (160); wins for Firefox and Safari leaving V8 as it is (150) | 160: up front over built ahead `cpstak` 1.02 from 1.35, `puzzle` 1.06 from 1.13; `nucleic` 1.21-1.28x in every column; the cause V8 keeping one record of each function for every caller (R185). 150: Safari `sumfp` 1.67 times plain JavaScript from 6.78; builds strict however loaded (R184), Firefox over Chrome `graphs` 2.79 from 3.08 | [compiler_plan_completed.md:160](../compiler_plan_completed.md#L160), [L159](../compiler_plan_completed.md#L159) |
| 2026-11-29 | `maze` in Firefox and Safari (161); `vector-set!`, global `set!`, parities inline (162-167); **seventh stocktake** | `maze` built ahead 1.82x in Safari, 1.19x in Firefox, 1.11-1.21x on V8; `odd?` of a small integer 12.9 → 1.2 ns; a global assigned 16.3 → 5.0 ns; §3.2 | [compiler_plan_completed.md:161-167](../compiler_plan_completed.md#L161); [r7rs_benchmark_results.md:973](../r7rs_benchmark_results.md#L973) |
| 2026-11-30 | The stack budget measured on the engine (170); library procedures inlined, a ceiling (172) | 170: compiled code gets three quarters of a measured stack, at most 65,536 (64,422 on V8 in Node, 32,818 in a Chrome Worker); the measure 1.3 ms at load. 172: built ahead, 1.035x over nineteen programs and `fib`, `deriv` 1.18x; the gain is the body placed, not the call site's own loop (R191) | [compiler_plan_completed.md:170-171](../compiler_plan_completed.md#L170) |
| 2026-12-02 | Lists built in loops (173); `map`'s reversal (175); `reverse` a JavaScript primitive (176) | 173, built ahead: `map` over one list 1.6-6x, `deriv` 1.23x, sixteen programs 1.036x; but with nothing compiled `deriv` 0.70. After 176, with nothing compiled `deriv` 0.965 of the tree before 173; compiled, level | [compiler_plan_completed.md:172-174](../compiler_plan_completed.md#L172) |
| 2026-12-03..07 | **The optimizer plan**, P0.1-P7.2 | §3.3 | [new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md); [compiler_plan_completed.md:175-206](../compiler_plan_completed.md#L175) |
| 2026-12-05/06 | **Eighth stocktake**, the modern programs in it for the first time | §3.2 | [r7rs_benchmark_results.md:493](../r7rs_benchmark_results.md#L493) |
| 2026-12-06 | Plain JavaScript as faithful translations (44 programs) | built ahead over plain JavaScript, canonical classes 1.47-5.83x; on the seven programs both had, the translations run 1.30-1.74 times faster than the earlier hand kernels, so the earlier ratios flattered us and the two series do not share an axis | [r7rs_benchmark_results.md:388-489](../r7rs_benchmark_results.md#L388) |
| 2026-12-07 | **Ninth stocktake** | §3.2, §4 | [r7rs_benchmark_results.md:24](../r7rs_benchmark_results.md#L24) |

### 3.2 The stocktakes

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
| source | [r7rs_benchmark_results.md:2414-2426](../r7rs_benchmark_results.md#L2414), [L2587-2591](../r7rs_benchmark_results.md#L2587) | [L1960-1976](../r7rs_benchmark_results.md#L1960), [L2179-2183](../r7rs_benchmark_results.md#L2179) | [L1849-1864](../r7rs_benchmark_results.md#L1849) | [L1721-1732](../r7rs_benchmark_results.md#L1721) |

| | fifth | sixth | seventh | eighth | ninth |
|---|---|---|---|---|---|
| date | 2026-11-24 | night of 2026-11-27 | 2026-11-29 | night of 2026-12-05 | night of 2026-12-07 |
| commit (ours) | `246c912` | `cf2883b` (cells again at `91b41b4`, `f1190b3`) | `aa9511b` | `e6a1c7e` (plain JavaScript joined from `4326e87`) | `d2f8d86` |
| programs | 52 | 52 | 52 | 52 + 5 modern | 52 + 5 modern |
| runs / cells | 6,186 / 1,099 | 6,320 / 1,150 | 6,413 / 1,162 | 6,877 / 1,250 | 7,383 / 1,328 (1,241 once re-measured cells replace the first) |
| load (one-minute, median run's end / nine runs in ten) | 1.5 / 2.1 | 1.5 / 2.1 | 2.5 / 3.2 | 1.5 / 2.0 | 1.5 / 2.2 |
| new | Gambit 4.9.8 (from 4.9.5), Hoot 0.10.0 | | | the modern programs; plain JavaScript as translations (2026-12-06) | |
| records | [stock-2026-11-24.jsonl](../../benchmarks/results/stock-2026-11-24.jsonl) | [stock-2026-11-27.jsonl](../../benchmarks/results/stock-2026-11-27.jsonl) | [stock-2026-11-29.jsonl](../../benchmarks/results/stock-2026-11-29.jsonl) | [stock-2026-12-05.jsonl](../../benchmarks/results/stock-2026-12-05.jsonl) | [stock-2026-12-07.jsonl](../../benchmarks/results/stock-2026-12-07.jsonl) |
| source | [r7rs_benchmark_results.md:1474](../r7rs_benchmark_results.md#L1474) | [L1126](../r7rs_benchmark_results.md#L1126) | [L973](../r7rs_benchmark_results.md#L973) | [L493](../r7rs_benchmark_results.md#L493) | [L24-37](../r7rs_benchmark_results.md#L24) |

Every stocktake is indexed in [benchmarks/results/stocktakes.json](../../benchmarks/results/stocktakes.json)
(from `4ba11f0`).

**From `main`'s interpreter to a program built ahead of time** (times faster, `main -> ahead`, over the
programs both ran; [L2453-2460](../r7rs_benchmark_results.md#L2453), [L2013-2020](../r7rs_benchmark_results.md#L2013),
[L1888-1895](../r7rs_benchmark_results.md#L1888), [L1770-1779](../r7rs_benchmark_results.md#L1770),
[L1509-1518](../r7rs_benchmark_results.md#L1509), [L1170-1179](../r7rs_benchmark_results.md#L1170),
[L1021-1030](../r7rs_benchmark_results.md#L1021),
[stock-2026-12-05.md:167-180](../../benchmarks/results/stock-2026-12-05.md#L167),
[r7rs_benchmark_results.md:85-96](../r7rs_benchmark_results.md#L85); the program counts are the same in all
nine). `main` is the same commit throughout, so a column's rise is the compiled code's; the ninth's
continuations, 157x from 49.0x, are P6.2's (§3.3):

| class | 2026-10-12 | 2026-10-16 | 2026-10-17 | 2026-11-07 | 11-24 | 11-27 | 11-29 | 12-05 | 12-07 |
|---|---|---|---|---|---|---|---|---|---|
| call | 269x (8) | 309x (8) | 309x (8) | 310x (8) | 308x | 340x | 339x | 332x | 455x |
| fixnum | 463x (4) | 614x (4) | 685x (4) | 662x (4) | 660x | 883x | 920x | 869x | 1114x |
| bignum | 147x (2) | 147x (2) | 147x (2) | 147x (2) | 147x | 148x | 150x | 150x | 153x |
| flonum | 319x (9) | 344x (9) | 344x (9) | 345x (9) | 343x | 464x | 495x | 533x | 1194x |
| list | 257x (15) | 291x (15) | 294x (15) | 294x (15) | 295x | 334x | 350x | 382x | 484x |
| vector | 2102x (2) | 2988x (2) | 3500x (2) | 3053x (2) | 3214x | 3324x | 3357x | 4010x | 4117x |
| string | 1.35x (2) | 1.64x (2) | 1.64x (2) | 1.70x (2) | 1.71x | 1.77x | 1.72x | 2.48x | 2.78x |
| continuation | 31.6x (3) | 34.0x (3) | 33.9x (3) | 36.3x (3) | 35.8x | 40.7x | 42.9x | 49.0x | 157x |

`main` held every exact integer as a `BigInt`, which accounts for the vector and bignum figures: `array1`
33 s an iteration under `main` against 235 ms in this branch's interpreter
([L2462-2463](../r7rs_benchmark_results.md#L2462)); `main` fails six programs and exceeds the budget on
`equal` ([L2168-2171](../r7rs_benchmark_results.md#L2168)).

**Built ahead of time against Chez**, ours over theirs. The class membership changed between the first and
second (programs closed; `equal` at a count of one; `sjscompiler` added), so the like-for-like comparison is
the doc's "over the programs both stocktakes timed, `equal` left out" table, given in the last two columns
([L2532-2541](../r7rs_benchmark_results.md#L2532), [L2102-2124](../r7rs_benchmark_results.md#L2102),
[L1923-1932](../r7rs_benchmark_results.md#L1923), [L1807-1816](../r7rs_benchmark_results.md#L1807)):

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

**Every stocktake against Chez, followed through.** From `4ba11f0` the stocktake report follows each
configuration of ours against Chez compiled -- the same version, 10.4.1, in all nine, so a line moves
only when ours does -- each step from one stocktake to the next measured over the programs both have,
so that a program joining later, or `equal`'s miscounted first cell, moves no line; each line ends at the
latest stocktake's own figure ([stock-2026-12-07.md:399-516](../../benchmarks/results/stock-2026-12-07.md#L399),
[r7rs_benchmark_results.md:301-331](../r7rs_benchmark_results.md#L301)). Its first column therefore differs
from the table above where membership changed (lists 7.04x against 9.62x). Built ahead of time, ours over
Chez, canonical programs:

| class | 10-12 | 10-16 | 10-17 | 11-07 | 11-24 | 11-27 | 11-29 | 12-05 | 12-07 |
|---|---|---|---|---|---|---|---|---|---|
| call (8) | 6.16 | 5.33 | 5.26 | 5.26 | 5.25 | 4.79 | 4.81 | 4.92 | 3.59 |
| fixnum (4) | 3.77 | 2.86 | 2.54 | 2.62 | 2.62 | 1.96 | 1.91 | 2.00 | 1.56 |
| bignum (2) | 0.90 | 0.91 | 0.90 | 0.90 | 0.90 | 0.90 | 0.89 | 0.89 | 0.86 |
| flonum (9) | 2.19 | 2.04 | 2.05 | 2.05 | 2.04 | 1.51 | 1.41 | 1.32 | 0.59 |
| list (17-18) | 7.04 | 6.27 | 6.07 | 6.04 | 6.01 | 5.39 | 5.18 | 4.69 | 3.58 |
| vector (4) | 6.89 | 3.88 | 3.45 | 3.61 | 3.47 | 3.23 | 3.15 | 2.69 | 2.55 |
| string (4) | 3.95 | 3.43 | 3.48 | 3.38 | 3.31 | 3.30 | 3.35 | 1.72 | 1.53 |
| continuation (3) | 36.3 | 33.9 | 33.8 | 31.7 | 31.8 | 28.7 | 26.7 | 23.2 | 7.32 |

The same report's first and last points for the other configurations (`sjs-interp`; `sjs-tier`):
call 617 → 292, 7.61 → 3.78; fixnum 730 → 256, 4.54 → 1.59; bignum 5.47 → 2.64, 0.91 → 0.85; flonum
282 → 110, 2.39 → 0.61; list 456 → 202, 10.8 → 4.00; vector 437 → 203, 9.68 → 2.71; string 15.7 → 7.21,
4.16 → 1.58; continuation 277 → 167, 49.2 → 9.61. The interpreted figures barely moved until the
ninth (P7.2), but for strings at the eighth; the compiled ones fell in steps, most at 10-16, 11-27, 12-05
for strings, and 12-07. `main`, the same commit throughout, stays within 3% of its first figure in six
classes and within 5% and 12% on strings and vectors (two programs each): the noise between stocktakes
([r7rs_benchmark_results.md:303-326](../r7rs_benchmark_results.md#L303)).

**What moved between stocktakes** (each configuration's earlier time over its later, by class):
2026-10-12 → 10-16, compiled code 1.05-2.4x faster by class, bignums level, partly from running closed
([L1986-2005](../r7rs_benchmark_results.md#L1986)); 2026-10-16 → 10-17, calls 1.16x under the tier and 1.21x
up front (task 133), small integers 1.14-1.15x in every compiled configuration (task 124), with every other
Scheme 1-3% faster on a quieter machine, so about 2% of each figure is the machine
([L1868-1882](../r7rs_benchmark_results.md#L1868)); 2026-10-17 → 11-07, continuations 1.31x under the tier,
1.27x up front and 1.07x built ahead of time (task 135), the tier's `lattice` 1.73x, and `sum` and
`array1` slower built ahead of time (0.87x and 0.84x), with every other Scheme within 1%
([L1741-1766](../r7rs_benchmark_results.md#L1741); §3.4.4).

From the fifth on (built ahead of time unless named; each stocktake's *What moved* section):

- **11-07 → 11-24**: nothing of ours moved (every configuration within 1% by class but single cells:
  the tier's `lattice` in its slow mode, `array1` built ahead in its fast one). Gambit 4.9.8's
  interpreter 1.16-1.39x faster than 4.9.5's, its C 0.99-1.25x, its JavaScript both ways (floats
  0.81x, `sjscompiler` 6.4x since its SRFIs are now compiled)
  ([L1489-1506](../r7rs_benchmark_results.md#L1489)).
- **11-24 → 11-27**, tier / up front / ahead: call 1.08 / 1.05 / 1.09, fixnum 1.31 / 1.31 / 1.33, flonum
  1.36 / 1.36 / 1.35, list 1.17 / 1.15 / 1.11, vector 1.11 / 1.11 / 1.07, continuation 1.10 / 1.12 /
  1.10; `fibfp` 3.2 (88), `sum` 2.3-2.4 (141), `mbrotZ` 2.1-2.3 (148), `cpstak` 1.78 ahead and 1.51
  under the tier (142), `mbrot` 1.64 (141), `graphs` 1.43-1.51 (142), `destruc` 1.33-1.49 (149, 137),
  `triangl` 1.31-1.39 (149); slower in no class ([L1140-1167](../r7rs_benchmark_results.md#L1140)).
- **11-27 → 11-29**: classes 0.97-1.08; `maze` 1.60 / 1.59 / 1.44 (161, 164, 163), `nucleic` 1.29-1.31
  in the process and 1.23 ahead (160), `destruc` 1.21-1.22 (164), `matrix` and `dynamic` 1.11-1.15
  (159), `fft` 1.14 ahead (162); `triangl` 0.94-0.95 in the process, what 163 cost it (168)
  ([L985-1018](../r7rs_benchmark_results.md#L985)).
- **11-29 → 12-05** (tasks 168-178 and Phases 0-4): call 0.97 / 0.98 / 0.98, fixnum 0.97 / 0.97 / 0.96,
  flonum 1.10 / 1.09 / 1.10, list 1.13 / 1.11 / 1.10, vector 1.17 / 1.18 / 1.17, string 1.92 / 1.94 /
  1.90, continuation 1.14 / 1.14 / 1.16; `parsing` 5.7-6.0 (3.4-3.8 of it a string's changed range
  joined alone, `3d558ff`), `read1` 2.1 (P2.3), `simplex` 1.4-1.5 (P1.5). The calls and fixnums lost
  to a regression -- `takl` 0.71-0.78, `puzzle` 0.77-0.80, `fib` 0.87 -- which the stocktake bisected to
  P1.1's global read (R212) and task 179 fixed ([L507-549](../r7rs_benchmark_results.md#L507)).
- **12-05 → 12-07** (179, Phases 5 and 6, P7.2): §4.4.

**Reproducibility across stocktakes**, continued: in each of the fifth to ninth every other Scheme is
within 1-3% of the stocktake before in every class but a few named unsteady cells (Gambit's JavaScript
on bignums, Kawa on fixnums or strings), and the reports say "the machine is the same"
([L1501-1506](../r7rs_benchmark_results.md#L1501), [L1164-1167](../r7rs_benchmark_results.md#L1164),
[L1014-1018](../r7rs_benchmark_results.md#L1014), [L546-549](../r7rs_benchmark_results.md#L546),
[L61-63](../r7rs_benchmark_results.md#L61)).

**Reproducibility across stocktakes**: every other Scheme's figures in the second were the first's to
within 5% by class, but for `equal` and Racket's interpreter mode on bignums (10%)
([L2184-2186](../r7rs_benchmark_results.md#L2184)); in the fourth, within 1% of the third in every class,
LIPS, installed again, aside ([L1743-1744](../r7rs_benchmark_results.md#L1743)).

---

### 3.3 The optimizer arc, P0.1-P7.2 (2026-12-03 to 2026-12-07)

The plan [new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md) was written on 2026-12-03
(`19cae2e`), after the seventh stocktake and tasks 168-176, as eight phases of milestones, P0 to P7,
each with an estimated gain the plan itself calls a hypothesis, a ceiling or prototype first for the
larger ones, and a keep bar (§1.6). Its milestones ran 2026-12-03 to 2026-12-07 in 55 commits,
`19cae2e` to `d2f8d86`, with tasks 177-185 found along the way. Each milestone's outcome is a row of
[compiler_plan_completed.md:175-206](../compiler_plan_completed.md#L175) and an entry in `CHANGES.md`;
the plan's own entry for each repeats it at more length
([new_compiler_optimizer_plan.md:373-414](../new_compiler_optimizer_plan.md#L373)).

**Conditions.** Unless a row names others: before and after are two copies of the tree side by side,
timed A-B-B-A (gate 3 of the plan's protocol, mostly through `run_fast.js`, §1.6), the "before" the
commit preceding the milestone or the one named; "built ahead" is `sjs-ahead`, "up front" `sjs-upfront`;
a class is the canonical programs' geometric mean, times faster; a construct is `run_codegen.js`'s,
compiled, ns. The modern and host-JavaScript programs are reported apart from the canonical classes, and
the host-JavaScript ones (`dom-scene`, `event-loop`) are in no stocktake: this table is all there is of
them. The arc's whole effect, measured the stocktake's way, is the eighth stocktake (after Phases 0-4)
and the ninth (after 179, Phases 5-6 and P7.2): §3.2 and §4.4.

| milestone | date, commit | what | measured | source |
|---|---|---|---|---|
| P0.1 | 12-03, `230fe51` | `run_fast.js`, a differential harness | warm `benchmark:quick` about 4.1 s; hashing all 46 programs about 3.9 s | [CPC:176](../compiler_plan_completed.md#L176) |
| P0.2 | 12-03, `fc37a36` | the modern and host-JavaScript programs; `run_codegen.js` groups | (instruments) | [CPC:177](../compiler_plan_completed.md#L177) |
| P1.1 | 12-03, `09db0ad` | a global holding `'()` not looked up at every read | that read 12.5 → 2.5 ns; but calls through globals 1.08-1.42x slower, found by the eighth stocktake and bisected (R212), undone by 179 | [CPC:178](../compiler_plan_completed.md#L178), [r7rs_benchmark_results.md:530-540](../r7rs_benchmark_results.md#L530) |
| P1.2 | 12-03, `d21e4ae` | the interop `WeakMap` read only once a box is stored | a record's integer field read 18.3 → 6.9 ns, written 15.0 → 5.0; `dom-scene` 99.49 → 93.70 ms | [CPC:179](../compiler_plan_completed.md#L179) |
| P1.3 | 12-03, `9a32226` | SRFI 45's `delay-force` in bounded space | a 100,000-deep chain in constant space; `force` of a forced promise 19.3 → 15.0 ns | [CPC:180](../compiler_plan_completed.md#L180) |
| P1.4 | 12-03, `45835f5` | `dynamic-wind`, `parameterize`, `guard` and the handlers compiled under the tier | no control form declined in the system's own Scheme; `event-loop` 3.17x (81.00 → 25.57 ms; 86.9 → 34.0 times plain JavaScript's); `symbolic-rewriter` 4.03x, a figure R208 later voided (the program raised and caught an error every iteration) | [CPC:181](../compiler_plan_completed.md#L181), [CHANGES.md:18447](../../CHANGES.md#L18447), R208 |
| P1.5 (171) | 12-04, `6f2801f` | nested value-position loops lifted out, for JavaScriptCore | three engines, A-B-B-A: `fft` 1.228x on JavaScriptCore, 1.012x V8, 1.054x SpiderMonkey; `simplex` 1.538x, 1.176x, 1.184x | [CPC:175](../compiler_plan_completed.md#L175), R192 |
| P2.1 | 12-04, `e3d7444` | `/`, unary `-`, `min`/`max`, rounding, `list`, bytevectors and others inline | `destruc` 1.724x, `nboyer` 1.228x, `simplex` 1.194x; list 1.075x, vector 1.065x, flonum 1.057x, string 1.040x; `min`/`max` 49x; `compiled_compiler.js` 240 KB smaller | [CPC:182](../compiler_plan_completed.md#L182) |
| P2.2 | 12-04, `fa04373` | SRFI 151 inline; small rationals as numbers | rational `+` and `<` 4.21x, `bit-set?` 2.70-3.41x; whole programs 1.024-1.028x; `mbrotZ` 0.73x, found at the phase's checkpoint and fixed there (1.09x) | [CPC:183](../compiler_plan_completed.md#L183), [CHANGES.md:18669-18675](../../CHANGES.md#L18669) |
| P2.3 | 12-04, `5a536ff` | the reader scanning a buffered port in bulk; strings | `read1` 2.232x, `parsing` 1.33x, the string class 1.300x, `sjscompiler` 1.261x; `hash-text` 6.10x | [CPC:184](../compiler_plan_completed.md#L184) |
| P2.4 | 12-04, `5313774` | `case` as `switch` | a character `case` of 8 clauses 1.65x; `parsing` 1.048x | [CPC:185](../compiler_plan_completed.md#L185) |
| Phase 2 | 12-04, `576f5f8` | the checkpoint against Phase 1's (`203f84d`), 46 programs | string 1.434x, vector 1.121x, continuation 1.106x, flonum about 1.09x, list 1.090x, bignum 1.025x, call 1.011x, fixnum 0.991x; `event-loop` 23.80 ms, 29.2 times plain JavaScript's | [CHANGES.md:18667-18688](../../CHANGES.md#L18667) |
| P3.1 | 12-04, `a44cba9` | `js-ref`, `js-set!`, `js-invoke`, `js-obj`, `js-new` at their call sites | a property read 8.9x, a two-argument method call 4.75x; `dom-scene` under the tier 1.39x (90.66 → 65.02 ms), `event-loop` level | [CPC:186](../compiler_plan_completed.md#L186) |
| P3.2 | 12-05, `32e68cc` | procedures of 0-3 parameters facing JavaScript at their arity | a callback 1.53-1.84x; `event-loop` 1.02x (R194) | [CPC:187](../compiler_plan_completed.md#L187) |
| P3.3 | 12-05, `3c63d18`-`03e4dd8` | `define-class` methods run compiled | a field read through `this` 39x; `dom-scene` under the tier 9.4x (67.3 → 7.15 ms); closed-world records not built on a ceiling (R200) | [CPC:188](../compiler_plan_completed.md#L188) |
| P3.4 | 12-05, `5fe88aa`, `3950b8e` | SRFI 125 fast paths; `async-lambda` as a Scheme transform | an `equal?` table of symbols 3.29x; `hash-text` under the tier 1.19x; two waits 1,059 ns against 270 by hand | [CPC:189](../compiler_plan_completed.md#L189) |
| P4.1 | 12-05, `7be6418` | a body's definitions as `letrec` groups (*Fixing Letrec*) | a loop defined inside a body 424 → 54.5 ns; `lattice` 1.17x, `array1` 1.11x; classes 0.991-1.026x; the lowering 1.13x slower on the same corpus | [CPC:192](../compiler_plan_completed.md#L192) |
| P4.2 | 12-05, `6f2d391` | multiple values received where produced | `values-pipeline` under the tier 13.5x (41.1 → 3.05 ms); classes 0.999-1.041x | [CPC:193](../compiler_plan_completed.md#L193) |
| P4.3 | 12-05, `a1d0a68` | `apply` calling the procedure itself | 2.55-5.57x on `apply`; `case-lambda` left as it is, its dispatch 0.8 ns (R207) | [CPC:194](../compiler_plan_completed.md#L194) |
| P4.4 | 12-05, `e9bd1dc` | `match` without closures; constant quasiquotes; literal comparisons | a match reaching its third clause 26.2 → 7.1 ns; `symbolic-rewriter` under the tier 1.60x (17.8 → 11.1 ms), 3% slower interpreted | [CPC:195](../compiler_plan_completed.md#L195) |
| P4.5 | 12-05, `fcb7c32` | the expander's frames shared; `syntax-rules` clauses compiled at first use | expanding the canonical programs 1.33x (110.5 → 83.2 ms); `run_tier.js` corpus 1.06x; the generated code unchanged | [CPC:196](../compiler_plan_completed.md#L196) |
| 179 | 12-06, `fab9853` | P1.1's regression undone | against `037a3ff`, up front: call 1.109x, fixnum 1.062x (`takl` 1.44x); built ahead `takl` 1.31x, `puzzle` 1.29x; self-host 72.0 → 66.5 ms | [CPC:197](../compiler_plan_completed.md#L197) |
| P5.1 | 12-06, `b476025` | library procedures written where called (`cp0.scm`) | built ahead, against `fab9853`: `deriv` 1.46x, `peval` 1.18x, `modular-adt` 1.12x, `sjscompiler` 1.09x (their geometric mean 1.21x); `run_fast.js` call 1.161x, fixnum 1.104x | [CPC:198](../compiler_plan_completed.md#L198) |
| P5.2 | 12-06, `290a80d` | a unit's own small procedures written where called | built ahead, against `b476025`: `simplex` 1.70x, `compiler` 1.30x, `maze` 1.21x; up front flonum 1.079x; `run_tier.js` canonical 0.975x, the copies growing what the tier compiles (task 181); across libraries, `modular-adt`'s ceiling 1.00x (R214) | [CPC:199](../compiler_plan_completed.md#L199) |
| P5.3 | 12-06, `3815a7b` | a call's ending one test of the stack's record | ceiling 1.107x (27 programs built ahead, unsound), prototype 1.092x; built 1.074x (list 1.085x, fixnum 1.124x, call 1.067x, flonum 1.062x, none slower); `run_tier.js` canonical 1.058x; self-host 64.0 → 58.7 ms; generated code 2.7-3.7% smaller | [CPC:200](../compiler_plan_completed.md#L200) |
| P6.1 | 12-06, `c54ed5f` | contification: **closed at its gate** | `parsing`'s 31 lexer states merged by hand, level (0.749 s against 0.750); the profile's character predicates fixed instead, `parsing` 1.075x | [CPC:201](../compiler_plan_completed.md#L201), R216 |
| P6.2 | 12-06, `a0b3f9b`, `0f4ab61` | an escaping `call/cc` compiled as a region | the plan's design by `throw` 8x slower at its gate (R217); built ahead `fibc` 9.84x, `ctak` 2.44x (short of the gate's 18x: its site in tail position stays a capture, R219, task 184); a `guard` that returns 1.72x, one that raises 8.41x; an `async-lambda` call 4.99x | [CPC:202](../compiler_plan_completed.md#L202) |
| P6.3 | 12-06, `958b2be` | tail-filling builders, trampoline registers, lighter closures: **closed at its gate** | by hand, built ahead: `nboyer` filling tails 1.016x; closures without their raw store `cpstak` 1.09x, `quicksort` 0.92x | [CPC:203](../compiler_plan_completed.md#L203), R220 |
| P6.4 | 12-06/07, `7494659`, `ca5826a`, `d03856d` | procedures on raw doubles; complex loops as pairs of doubles; vector-writing loops reading first | built ahead against `958b2be`: `ray` 4.43x, `mbrotZ` 5.72x, `fft` 3.45x, the gate's hand ceilings 4.9x, 8.7x and 4.3x; the other 24 programs built ahead within 1% but `maze` 1.035x, `deriv` 1.029x and `array1` 0.981x | [CPC:204](../compiler_plan_completed.md#L204), [new_compiler_optimizer_plan.md:311](../new_compiler_optimizer_plan.md#L311), [L410](../new_compiler_optimizer_plan.md#L410), R221, R222 |
| 185 | 12-07, `206835d` | `map` filling its tails under R7RS's guarantee: **built, measured, not kept** | built ahead `deriv` 1.04x, `peval` 1.02x; with nothing compiled `deriv` 1.32x slower; the user kept task 176's reversing `map` | [CPC:205](../compiler_plan_completed.md#L205), R223 |
| P7.1 | -- | a production bundle without resumable forms | set aside by the user, who asked for P7.2 | [compiler_plan.md:858-860](../compiler_plan.md#L858), [CHANGES.md:21068](../../CHANGES.md#L21068) |
| P7.2 | 12-07, `d2f8d86` | a faster interpreter: primitives applied in place, locals in slots, a `let` no procedure | ten programs interpreted 1.41x (`conform`) to 3.08x (`earley`), with nothing compiled 1.60x to 2.90x; `run_evaluator.js`'s kernels 1.69-3.90x | [CPC:206](../compiler_plan_completed.md#L206), [CHANGES.md:21121-21160](../../CHANGES.md#L21121) |

Three things the table does not show. **The estimates were hypotheses, and several fell short or were
falsified at their gate**: P6.1 and P6.3 were closed without being built; P6.2's design was replaced
after its gate showed it slower (R217); P5.3 was built as one boolean rather than the effect analysis
the plan described, which its ceiling showed was not where the cost was (R215). **The findings log grew
by 32 entries, R192 to R223, from 2026-12-04 to 2026-12-07**, each a belief the arc's measurements
overturned. **The modern programs moved most where a milestone was aimed at them**: `values-pipeline`
13.5x (P4.2) and `hash-text` 6.10x (P2.3), each a single milestone's measurement under the tier, not a
stocktake's; the stocktakes' view of the same programs is §4.5.

### 3.4 The fourth stocktake (2026-11-07), kept as history

This was §4 until 2026-12-08, when §4 became the ninth stocktake. It is kept whole, its figures as they
were measured, so that what a reader cited as the stocktake of 2026-11-07 can still be found; §3.4.1-3.4.6
were §4.1-4.6.

The fourth stocktake: commit `3470f85`, Apple M1 Pro, Node v24.11.1, every other implementation at the
versions of §1.1, the one-minute load 1.6 at the median run's end and 2.3 or less for nine runs in ten;
5,974 runs, 1,047 cells ([r7rs_benchmark_results.md:1721-1732](../r7rs_benchmark_results.md#L1721)). Records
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
its cells above a spread of 1.15 ([r7rs_benchmark_results.md:1734-1739](../r7rs_benchmark_results.md#L1734)).
Process-to-process variance was measured separately, for the Stage 2a bake-off, in 20 fresh processes
(§3.1, [bakeoff-variance-2026-11-07.md](../../benchmarks/results/bakeoff-variance-2026-11-07.md)).

#### 3.4.1 Compiled, against native compilers and V8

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
figure covers 18 programs, from 17 ([r7rs_benchmark_results.md:1818-1820](../r7rs_benchmark_results.md#L1818)).

Compiled up front (`sjs-upfront`) against Gambit's JavaScript: call 0.66x, fixnum 0.27x, bignum 0.015x,
flonum 0.22x, list 0.32x, vector 0.27x, string 0.16x, continuation 0.83x [0.82-0.86]; against plain
JavaScript 1.17x, 1.92x, 1.62x ([stock-2026-11-07.md:125-136](../../benchmarks/results/stock-2026-11-07.md#L125)).
In the third stocktake compiled up front was slower than Gambit's JavaScript on continuations (1.10x);
after task 135 it is faster in every class too. The report does not set the tier beside Gambit's
JavaScript.

#### 3.4.2 The tier, against Schemes that compile as the program runs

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

#### 3.4.3 Interpreted, against interpreters, and the Schemes written in JavaScript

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
([r7rs_benchmark_results.md:1786](../r7rs_benchmark_results.md#L1786)).

The two JavaScript-hosted Schemes ran few programs: BiwaScheme 30 of 52 (two wrong, 19 failed, one over
budget), LIPS 28 (one wrong, 15 failed, eight over the 180 s budget)
([stock-2026-11-07.md:44-45](../../benchmarks/results/stock-2026-11-07.md#L44)), so their vector,
string and continuation figures rest on one or two programs. The first stocktake records why: BiwaScheme
lacks `exact-integer?`, `exact`, `square`, `string->utf8` and file ports, among others; LIPS reads a
symbol followed by `;;` with the semicolons as part of it ([L2580-2583](../r7rs_benchmark_results.md#L2580)). The comparison of compiled code with them is not
tabulated by the report; their times sit in its per-program table.

#### 3.4.4 Our progression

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
Scheme, interpreted, where `main`'s reader is JavaScript ([L2464-2467](../r7rs_benchmark_results.md#L2464)).
The tier is within 1.08x of up front in every class, and built ahead of time within 1.08x of up front in
every class; continuations had been 1.25x up front to ahead in the third stocktake
([r7rs_benchmark_results.md:1781-1782](../r7rs_benchmark_results.md#L1781)).

**What moved since the third stocktake** (times faster, over the programs both timed; every other Scheme
within 1% of 2026-10-17 in every class, LIPS aside;
[r7rs_benchmark_results.md:1741-1766](../r7rs_benchmark_results.md#L1741)):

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

#### 3.4.5 Selected programs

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
([r7rs_benchmark_results.md:1824-1825](../r7rs_benchmark_results.md#L1824)).

#### 3.4.6 Where it is farthest from Chez, and why, as the documents explain it

- **Continuations, 31.7x** (33.8x in the third stocktake). "Every capture has each compiled frame beneath
  it save itself as an object, which a native stack keeps in place"
  ([L2543-2545](../r7rs_benchmark_results.md#L2543)). This is the cost the bake-off accepted for calling
  convention B, which was 1.2-1.5x slower than an explicit frame stack on capture-heavy programs and
  faster on everything else (R10). Racket (7.40x) and Gambit's C (8.98x) are much closer than Chez;
  against Gambit's JavaScript, the explicit-stack design on the same V8, it takes 0.78 of its time (0.88x
  in the third). A second cost, V8 pretenuring saved frames into the old generation, was found after the
  third stocktake and removed by task 135 (R164); the fourth measures the change: continuations 1.31x
  faster under the tier, 1.27x up front and 1.07x built ahead of time, `ctak` 1.65x under the tier
  (§3.4.4).
- **Lists, 6.04x; calls, 5.26x.** The third assessment: profiled built ahead of time, `deriv` (10.7x Chez),
  `nboyer` (4.9x), `earley` (4.6x) and `fib` (3.0x) spend 60-80% of their time in their own compiled code
  and 4-11% collecting garbage; "the distance is spread over every call's protocol -- the callee read from a
  cell or a box, tested to be a procedure, its raw entry looked up, the stack's room set, and after the
  call the checks for a pending tail call and a capture -- and every allocation, none of it alone worth
  much, which is what a local maximum looks like" ([compiler_assessment_2026-10-18.md:45-50](../compiler_assessment_2026-10-18.md#L45)).
  The fourth stocktake has the same ratios on those four programs (10.7, 4.9, 4.6, 3.0;
  [r7rs_benchmark_results.md:1829-1830](../r7rs_benchmark_results.md#L1829)).
  The closed-world ceiling found nothing that reaches the list class's distance
  ([compiler_findings.md:4056](../compiler_findings.md#L4056)).
- **Where it is level or ahead**: bignums (0.90x Chez, 0.56x Gambit's C), V8's own `BigInt` once
  `exact-integer-sqrt` was fixed (R119); `sumfp` at 0.21 times Chez's time and `sum` at 1.09 (0.94 in the
  third stocktake, before task 135 pushed its thunk past V8's inlining limit; §3.4.4)
  ([r7rs_benchmark_results.md:1829-1830](../r7rs_benchmark_results.md#L1829)); `array1` 1.84; the `string`
  program (1.29 ms against Chez's 8.31), whose operations are JavaScript's on whole strings, though the
  class is 3.38x because `read1`, `parsing` and `slatex` are slower
  ([L2572-2573](../r7rs_benchmark_results.md#L2572)).
- **Against plain JavaScript** on the seven kernels: 1.15x on calls, 1.90x on small integers, 1.62x on
  floats ([r7rs_benchmark_results.md:1802-1803](../r7rs_benchmark_results.md#L1802)), where R0 measured 650x
  interpreted. The third stocktake had 1.77x on small integers; the difference is `sum` (§3.4.4). The
  remaining distance on `sum`'s loop is V8 keeping a loop with a never-taken call in it tagged and
  un-unrolled: 1.05 ns a step against plain JavaScript's 0.57, 0.51 with the slow paths moved out (R165,
  [sum-loop README:25-34](../../benchmarks/results/sum-loop-2026-10-18/README.md#L25)).

---

## 4. The latest stocktake (2026-12-07)

The ninth stocktake: commit `d2f8d86`, from 21:33 on 2026-12-07, four hours and forty minutes, on mains
power and awake throughout; Apple M1 Pro, Node v24.11.1, every other implementation at the versions of
§1.1; the one-minute load 1.5 at the median run's end and 2.2 or less for nine runs in ten; 7,383 runs,
1,328 cells, 1,241 once the cells measured again replace the first
([r7rs_benchmark_results.md:24-37](../r7rs_benchmark_results.md#L24)). It came after task 179, Phases 5
and 6 and P7.2 (§3.3), 19 commits after the eighth. Records
[stock-2026-12-07.jsonl](../../benchmarks/results/stock-2026-12-07.jsonl), report
[stock-2026-12-07.md](../../benchmarks/results/stock-2026-12-07.md), charts
[stock-2026-12-07.html](../../benchmarks/results/stock-2026-12-07.html). Programs: the 52 canonical and
the 5 modern, reported apart and then together, never as one figure; plain JavaScript is the faithful
translations, measured in a stocktake for the first time. `pi`, `chudnovsky`, `peval` and `ctak` were
measured again afterwards, having run under load to 5-16; all four came back within 0.2% of the first at
the median over the 22 columns ([L359-386](../r7rs_benchmark_results.md#L359)). The fourth stocktake's
section is kept in §3.4.

**Intervals.** As in the fourth (§3.4): each ratio carries a 95% percentile-bootstrap interval over each
cell's own samples, the noise between runs on this machine, not the choice of programs nor V8's
process-to-process variance. The widest of ours here is the tier against Racket's JIT on continuations,
1.86x [1.66-1.87], from `ctak`'s two states (§4.4).

### 4.1 Compiled, against native compilers and V8

Built ahead of time (`sjs-ahead`), canonical programs, ours over theirs
([r7rs_benchmark_results.md:139-172](../r7rs_benchmark_results.md#L139)):

| class | Chez | Racket CS | Gambit → C | Gambit → JS | Hoot | plain JS |
|---|---|---|---|---|---|---|
| call | 3.59x [3.57-3.61] (8) | 2.91x [2.88-2.94] (8) | 2.96x [2.95-2.98] (8) | 0.40x [0.39-0.41] (8) | 0.28x [0.28-0.28] (8) | 1.57x [1.55-1.58] (7) |
| fixnum | 1.56x [1.55-1.59] (4) | 1.38x [1.38-1.41] (4) | 1.56x [1.54-1.59] (4) | 0.14x [0.14-0.15] (4) | 0.23x [0.23-0.24] (4) | 1.63x [1.61-1.66] (4) |
| bignum | 0.86x [0.86-0.86] (2) | 0.72x [0.71-0.72] (2) | 0.64x [0.63-0.64] (2) | 0.014x [0.013-0.014] (2) | 0.0084x [0.0083-0.0084] (2) | 1.43x [1.42-1.43] (2) |
| flonum | 0.59x [0.58-0.59] (9) | 0.49x [0.49-0.49] (9) | 0.66x [0.66-0.66] (9) | 0.048x [0.047-0.049] (9) | 0.17x [0.17-0.17] (9) | 2.63x [2.63-2.64] (8) |
| list | 3.58x [3.57-3.60] (18) | 2.19x [2.18-2.21] (18) | 2.81x [2.80-2.83] (18) | 0.17x [0.17-0.17] (15) | 0.15x [0.14-0.15] (18) | 2.54x [2.53-2.56] (12) |
| vector | 2.55x [2.53-2.58] (4) | 1.54x [1.53-1.56] (4) | 1.11x [1.10-1.12] (4) | 0.12x [0.12-0.13] (3) | 0.17x [0.16-0.17] (4) | 1.88x [1.87-1.91] (3) |
| string | 1.53x [1.49-1.58] (4) | 0.59x [0.59-0.61] (4) | 1.64x [1.62-1.71] (4) | 0.066x [0.065-0.068] (4) | 0.013x [0.013-0.013] (4) | 2.70x [2.65-2.73] (3) |
| continuation | 7.32x [7.25-7.35] (3) | 1.72x [1.70-1.73] (3) | 2.40x [2.37-2.41] (3) | 0.18x [0.18-0.19] (3) | 0.044x [0.043-0.044] (3) | |

- **Against the native compilers**, floats are now faster than all three, 0.49-0.66 of their time, from
  1.10-1.49 at the eighth; with bignums, and strings against Racket, three classes where ours built
  ahead is the faster. Every other class is closer to all three: calls 2.91-3.59 from 3.99-4.92,
  fixnums 1.38-1.56 from 1.77-2.00, lists 2.19-3.58 from 2.88-4.69, continuations 1.72-7.32 from
  5.43-23.2. The fourth stocktake had Chez at 2.05-6.04 outside bignums and continuations, and 31.7 on
  continuations (§3.4.1).
- **Against the Schemes compiled to V8**, faster than Gambit's JavaScript and Hoot in every class, and
  further ahead than at the eighth in floats (0.048 and 0.17, from 0.11 and 0.37) and continuations
  (0.18 and 0.044, from 0.58 and 0.14). Hoot is faster on one program, `cpstak` (0.39 ms against 1.24),
  where at the eighth it was four.
- **Against plain JavaScript's translations**, 1.43-2.70 times its time by class, from 1.47-5.83 on
  2026-12-06: floats 2.63 from 5.83, calls 1.57 from 2.22, fixnums 1.63 from 2.08, lists 2.54 from 3.12.
  These are not comparable with the fourth's 1.15-1.90, which were against the old kernels (§1.2).

Compiled up front (`sjs-upfront`) against Gambit's JavaScript: 0.46, 0.14, 0.013, 0.049, 0.18, 0.13,
0.068, 0.23 (call to continuation); against Hoot 0.32, 0.24, 0.0083, 0.17, 0.16, 0.17, 0.013, 0.056;
against plain JavaScript 1.82, 1.65, 1.42, 2.68, 2.67, 1.96, 2.82
([stock-2026-12-07.md:134-145](../../benchmarks/results/stock-2026-12-07.md#L134)).

### 4.2 The tier, against Schemes that compile as the program runs

`sjs-tier`, its compiling inside the time, canonical programs
([r7rs_benchmark_results.md:121-133](../r7rs_benchmark_results.md#L121)):

| class | Racket JIT mode | Guile -O3 | Kawa |
|---|---|---|---|
| call | 2.73x [2.69-2.73] (8) | 1.21x [1.21-1.22] (8) | 0.42x [0.41-0.42] (8) |
| fixnum | 1.35x [1.35-1.36] (4) | 0.73x [0.72-0.73] (4) | 0.21x [0.20-0.21] (4) |
| bignum | 0.71x [0.71-0.71] (2) | 2.83x [2.80-2.85] (2) | 0.0012x [0.0012-0.0013] (2) |
| flonum | 0.46x [0.46-0.46] (9) | 0.19x [0.19-0.19] (9) | 0.073x [0.073-0.073] (9) |
| list | 1.63x [1.62-1.64] (18) | 1.51x [1.51-1.52] (17) | 0.26x [0.26-0.26] (16) |
| vector | 1.35x [1.33-1.36] (4) | 1.17x [1.15-1.18] (4) | 0.18x [0.18-0.18] (4) |
| string | 0.59x [0.56-0.59] (4) | 0.86x [0.85-0.88] (4) | 0.38x [0.38-0.38] (3) |
| continuation | 1.86x [1.66-1.87] (3) | 0.22x [0.20-0.22] (3) | 0.13x [0.12-0.13] (3) |

Faster than Racket's JIT mode on floats (0.46 from 1.06 at the eighth), bignums and strings; closer on
calls (2.73 from 3.77), fixnums (1.35 from 1.74), lists (1.63 from 2.11) and continuations (1.86 from
5.00). Faster than compiled Guile on fixnums, floats, strings and continuations; faster than Kawa in
every class. The fourth stocktake had Racket's JIT at 1.29-6.72 by class, bignums apart (§3.4.2).

### 4.3 Interpreted, against interpreters, and the Schemes written in JavaScript

`sjs-interp`, the program interpreted over the compiled system, after P7.2
([stock-2026-12-07.md:87-97](../../benchmarks/results/stock-2026-12-07.md#L87)):

| class | BiwaScheme | LIPS | Gambit `gsi` | Racket interp. | Petite Chez | Chibi | Guile interp. |
|---|---|---|---|---|---|---|---|
| call | 0.33x | 0.0078x | 6.66x | 2.80x | 28.0x | 7.05x | 4.63x |
| fixnum | 0.23x | 0.016x | 5.18x | 2.13x | 21.0x | 7.22x | 3.54x |
| bignum | | 0.00066x | 1.33x | 1.18x | 2.17x | 0.0029x | 3.68x |
| flonum | 0.15x | 0.010x | 5.44x | 2.66x | 18.0x | 2.94x | 3.70x |
| list | 0.24x | 0.00087x | 5.90x | 2.39x | 17.1x | 2.07x | 3.45x |
| vector | 0.18x | 0.029x | 4.30x | 2.44x | 16.9x | 6.96x | 2.73x |
| string | 0.38x | 0.0042x | 2.71x | 0.71x | 3.65x | 0.14x | 1.51x |
| continuation | 0.48x | 0.061x | 7.52x | 2.86x | 26.9x | 1.16x | 2.23x |

Program counts and intervals are in the report. P7.2 moved ours against every interpreter: the program
interpreted runs in 0.15-0.48 of BiwaScheme's time, from 0.41-0.71 at the eighth, 1.3-7.5 times Gambit's
interpreter's, from 2.7-14.4, and 2.2-28 times Petite Chez's, from 4.4-58. With nothing compiled
(`sjs-pure`), as `--no-compile`, the REPL and its debugger run, 0.17-0.60 of BiwaScheme's time, from
0.42-0.79, 4.7-12.7 times Gambit's interpreter's, from 9.3-18.2, and 11-45 times Petite Chez's, from
19-66, bignums apart ([r7rs_benchmark_results.md:110-115](../r7rs_benchmark_results.md#L110)). The
JavaScript-hosted Schemes still run few programs: BiwaScheme 32 of the 57, LIPS 30
([L364-367](../r7rs_benchmark_results.md#L364)).

### 4.4 Our progression, and what moved since the eighth

Times faster, each configuration over the one before, canonical programs
([r7rs_benchmark_results.md:85-96](../r7rs_benchmark_results.md#L85)):

| class | main → pure | pure → interp | interp → tier | tier → up front | up front → ahead | main → ahead |
|---|---|---|---|---|---|---|
| call | 4.50x [4.48-4.54] (8) | 1.24x [1.23-1.25] (8) | 77.1x [76.8-77.8] (8) | 0.92x [0.92-0.95] (8) | 1.14x [1.11-1.15] (8) | 455x [451-458] (8) |
| fixnum | 5.95x [5.91-6.01] (4) | 1.14x [1.12-1.15] (4) | 161x [160-163] (4) | 1.00x [1.00-1.01] (4) | 1.02x [1.00-1.02] (4) | 1,114x [1,092-1,122] (4) |
| bignum | 42.9x [42.8-44.3] (2) | 1.16x [1.13-1.17] (2) | 3.10x [3.08-3.11] (2) | 1.00x [1.00-1.01] (2) | 0.99x [0.99-0.99] (2) | 153x [153-154] (2) |
| flonum | 5.73x [5.69-5.75] (9) | 1.11x [1.10-1.12] (9) | 181x [180-183] (9) | 1.01x [1.00-1.01] (9) | 1.03x [1.02-1.03] (9) | 1,194x [1,189-1,196] (9) |
| list | 4.44x [4.42-4.46] (15) | 1.76x [1.75-1.77] (18) | 50.5x [50.2-50.7] (18) | 1.05x [1.04-1.05] (18) | 1.07x [1.06-1.08] (18) | 484x [480-485] (15) |
| vector | 38.2x [37.7-38.7] (2) | 1.08x [1.07-1.10] (4) | 74.8x [73.3-75.6] (4) | 1.03x [1.01-1.04] (4) | 1.03x [1.02-1.05] (4) | 4,117x [4,030-4,163] (2) |
| string | 0.38x [0.37-0.38] (2) | 2.97x [2.95-3.15] (4) | 4.57x [4.53-4.59] (4) | 1.01x [1.00-1.02] (4) | 1.02x [0.99-1.03] (4) | 2.78x [2.73-2.80] (2) |
| continuation | 4.08x [3.92-4.12] (3) | 1.69x [1.66-1.75] (3) | 17.4x [17.2-19.4] (3) | 1.03x [0.92-1.04] (3) | 1.27x [1.27-1.29] (3) | 157x [156-159] (3) |

From the interpreter to the tier is less than at the eighth in every class but continuations, because
the interpreter is the faster (calls 77x from 114, fixnums 161 from 347); continuations 17.4 from 10.2,
by P6.2. `main → pure` on strings is still a loss, 0.38x, from 0.13x in the fourth (§3.4.4 gives the
reason the fourth recorded). The tier is within 1.05 of up front but on calls,
where it is the faster (0.92, `diviter` alone, below); built ahead is within 1.07 of up front but calls,
1.14, and continuations, 1.27, by `ctak` ([L98-106](../r7rs_benchmark_results.md#L98)).

**What moved since 2026-12-05**, the eighth's time over the ninth's, so above 1 is faster now;
`sjscompiler` left out of the canonical rows, since the compiler it compiles changed with the phases
([r7rs_benchmark_results.md:39-79](../r7rs_benchmark_results.md#L39)):

| class | nothing compiled | interpreted | tier | up front | built ahead |
|---|---|---|---|---|---|
| call | 1.91 | 2.04 | 1.38 | 1.28 | 1.37 |
| fixnum | 2.46 | 2.78 | 1.29 | 1.30 | 1.28 |
| bignum | 1.82 | 2.04 | 1.02 | 1.03 | 1.03 |
| flonum | 2.31 | 2.53 | 2.30 | 2.28 | 2.25 |
| list | 2.19 | 2.17 | 1.29 | 1.25 | 1.32 |
| vector | 1.99 | 2.10 | 1.04 | 1.04 | 1.06 |
| string | 1.76 | 1.54 | 1.12 | 1.12 | 1.14 |
| continuation | 1.40 | 1.58 | 2.69 | 2.67 | 3.16 |
| modern: call | 2.16 | 1.70 | 1.31 | 1.32 | 1.29 |
| modern: fixnum | 1.41 | 1.90 | 1.30 | 1.30 | 1.18 |
| modern: list | 1.94 | 2.12 | 1.28 | 1.29 | 1.20 |
| modern: string | 2.05 | 2.61 | 1.09 | 1.10 | 1.11 |

`main`'s interpreter, unchanged, is within 1% in every class, and every other Scheme within 3%, but
Kawa's strings (1.09) and its one modern fixnum program (0.94); plain JavaScript within 1% of its run of
2026-12-06 but strings, 0.98. The movers, as the stocktake attributes them:

- **Interpreted, 1.4-2.8x in every class: P7.2.** With nothing compiled every program is faster, most
  1.8-2.6x (`mbrotZ` 3.6, `fft` 3.5; `ctak` 1.14, `string` 1.17 the least); `equal` now runs with nothing
  compiled, in 124 s, where it was over the budget.
- **Floats, 2.25-2.30x compiled: P6.4.** `ray` 8.6-9.4x, `mbrotZ` 6.6-7.4x, `fft` 5.1x, `nucleic`
  2.5-2.6x, `simplex` 1.9x; `fibfp`, `sumfp`, `mbrot`, `pnpoly` within 5%.
- **Continuations, 2.7-3.2x compiled: P6.2.** `fibc` about 10x, `ctak` 1.56-1.58x under the tier and up
  front and 2.45x built ahead, `dynamic` 1.22-1.26x.
- **Calls, fixnums and lists, 1.25-1.38x compiled: task 179 and P5.1-P5.3.** `diviter` 2.3x under the
  tier and built ahead, `deriv` 1.6-1.75x, `conform` 1.5-1.8x, `takl` 1.4x; `modular-adt` 1.53-1.56x.

**Two programs of ours have two states.** `diviter` up front took 3.0 µs an iteration against 1.60 under
the tier and 1.58 built ahead, in every process, six more afterwards 2.8-3.4 (task 182); it alone makes
the call class's tier over up front 0.92. `ctak` is bimodal by process: with nothing compiled 0.078 or
0.105 s an iteration, under the tier and up front 0.011 or 0.0153; each cell is the median, so the
slower state ([L337-346](../r7rs_benchmark_results.md#L337)). In-process over built ahead: `diviter`
1.91, `ctak` 1.78 from 1.13, `conform` 1.29; built ahead is the slower on `values-pipeline`, 0.88
([L347-349](../r7rs_benchmark_results.md#L347)).

### 4.5 The modern programs, and both suites together

The five modern programs, one or two to a class, so a class's figure is a program's
([r7rs_benchmark_results.md:173-232](../r7rs_benchmark_results.md#L173)). Built ahead, ours over theirs:

| class (programs) | Chez | Racket CS | Gambit → C | Gambit → JS | Hoot | plain JS |
|---|---|---|---|---|---|---|
| call (`modular-adt`, `lazy-streams`) | 6.94x | 1.77x | 2.86x | 0.21x | 0.091x | 10.5x |
| fixnum (`values-pipeline`) | 1.22x | 0.39x | 0.58x | 0.056x | 0.19x | 1.82x |
| string (`hash-text`) | 0.92x | 0.74x | 0.81x | 0.026x | 0.042x | 1.60x |
| list (`symbolic-rewriter`) | 4.54x | 1.84x | 2.19x | 0.12x | 0.37x | 2.92x |

Under the tier against Racket's JIT mode: call 1.48x, fixnum 0.33x, string 0.61x, list 0.91x
(`symbolic-rewriter` faster than Racket's JIT, from 1.17). Program by program against Chez, built ahead:
`hash-text` 0.92 (from 1.02 at the eighth), `values-pipeline` 1.22 (from 1.44), `symbolic-rewriter`
4.54 (from 5.47), `lazy-streams` 5.11 (from 5.59), `modular-adt` 9.4 (from 14.4), and `modular-adt`
12.9 times plain JavaScript's class instances (from 19.8). The tier is within 1.01 of up front on all
five; built ahead is within 1.05 of up front on four and slower on `values-pipeline`, 0.88.

**Both suites together**, the 57 programs in their classes, never one figure over all
([L234-300](../r7rs_benchmark_results.md#L234)): the modern programs add two calls, a fixnum, a string
and a list. Built ahead against Chez, calls 4.09 (10 programs, from 3.59 canonical alone, by
`modular-adt`), fixnums 1.49 (5), strings 1.38 (5, by `hash-text`); the tier against Racket's JIT,
calls 2.41 and fixnums 1.02. The other four classes are the canonical figures.

### 4.6 Selected programs

Milliseconds an iteration, the cell's median, from the report's table
([stock-2026-12-07.md:665-730](../../benchmarks/results/stock-2026-12-07.md#L665)); `*` marks a spread
above 1.15. The fourth stocktake's table is §3.4.5.

| program | class | `main` | interp. | tier | up front | ahead | Chez | Gambit → JS | Hoot | plain JS | BiwaScheme |
|---|---|---|---|---|---|---|---|---|---|---|---|
| `fib` | call | 574.00 | 95.10 | 1.138 | 1.136 | 1.075 | 0.3850 | 1.774 | 11.24 | 0.7071 | 427.05 |
| `tak` | call | 167.50 | 22.94 | 0.2835 | 0.2831 | 0.2705 | 0.1033 | 0.5905* | 2.420 | 0.1627 | 89.08 |
| `cpstak` | call | 218.50 | 36.10 | 1.252 | 1.260 | 1.241 | 0.1378 | 3.184* | 0.3867 | | 105.37 |
| `sum` | fixnum | 26.38 | 3.091 | 0.0051 | 0.0051 | 0.0051 | 0.0114 | 0.0432 | 0.0380 | 0.0040 | 21.54 |
| `nqueens` | fixnum | 615.00 | 95.60 | 1.019 | 1.015 | 0.9522 | 0.4171 | 4.419 | 3.258 | 0.4369 | 391.72 |
| `pi` | bignum | 547.52 | 2.969 | 2.080 | 2.085 | 2.098 | 3.476 | 260.70* | 521.06 | 1.937 | failed |
| `fibfp` | flonum | 561.50 | 98.30 | 0.7661 | 0.7559 | 0.7551 | 1.263 | 9.095 | 13.81 | 0.7071 | 428.24 |
| `sumfp` | flonum | 2543 | 333.67 | 0.9353 | 0.9352 | 0.9382 | 4.469 | 47.05 | 11.13 | 1.291 | 2251 |
| `mbrotZ` | flonum | 2769 | 255.50 | 1.308 | 1.304 | 1.262 | 3.230 | 70.00* | 4.660 | 1.092 | failed |
| `fft` | flonum | 2612 | 247.75 | 1.365 | 1.369 | 1.398 | 2.612 | 25.60 | 3.228 | 0.1990 | 1586 |
| `ray` | flonum | 15585 | 5428 | 18.67 | 18.93 | 17.60 | 32.34 | 743.00 | 531.22 | 3.086 | failed |
| `earley` | list | 3087 | 454.50 | 5.279 | 5.280 | 5.238 | 1.646 | 35.67 | 24.69 | 2.161 | failed |
| `nboyer` | list | 37161 | 8605 | 117.25 | 117.43 | 114.00 | 30.57 | 424.00 | 691.90 | 53.91 | 13967 |
| `compiler` | list | failed | 106.86 | 4.758 | 3.226 | 2.636 | 0.5576 | 30.81 | 15.77 | | failed |
| `sjscompiler` | list | failed | 1220 | 49.62 | 40.12 | 48.82 | 20.39 | 1917 | 38952 | | failed |
| `equal` (a run) | list | over | 1813 | 1632 | 1594 | 1414 | 428.51 | over | 7513 | | over |
| `gcbench` | vector | failed | 55178 | 1191 | 1165 | 1155 | 458.86 | 7115 | 8934 | | failed |
| `string` | string | 3.927 | 1.623 | 1.325 | 1.325 | 1.281 | 8.297 | 558.00 | 131.74 | 1.272 | 4.233 |
| `read1` | string | 3.590 | 1.533 | 1.516 | 1.512 | 1.420 | 0.2228 | 10.65 | 37.08 | 0.2667 | failed |
| `parsing` | string | failed | 170.80 | 2.429 | 2.451 | 2.359 | 0.7079 | 7.190 | 2919 | 0.6424 | failed |
| `ctak` | continuation | 282.00 | 71.00 | 15.15* | 15.34 | 8.605 | 0.5999 | 26.86 | 165.90 | | 142.41 |
| `fibc` | continuation | 369.00 | 75.50 | 1.083 | 1.100 | 0.9518 | 0.2541 | 11.05 | 64.21 | | 162.78 |
| `modular-adt` | modern call | 999.00 | 191.20 | 4.086 | 4.085 | 3.885 | 0.4126 | 31.44 | 64.25 | 0.3004 | failed |
| `values-pipeline` | modern fixnum | 2068 | 280.00 | 2.027 | 2.023 | 2.287 | 1.873 | 40.64 | 11.85 | 1.257 | failed |
| `lazy-streams` | modern call | 6787 | 1127 | 59.41 | 59.33 | 60.00 | 11.73 | 160.80 | 437.65 | 7.033 | 1748 |
| `hash-text` | modern string | 2183 | 15.35 | 1.704 | 1.690 | 1.629 | 1.778 | 61.96 | 38.62 | 1.015 | 1174 |
| `symbolic-rewriter` | modern list | failed | 166.20 | 1.744 | 1.757 | 1.715 | 0.3774 | 14.67 | 4.617 | 0.5874 | failed |

Against the fourth stocktake's table (§3.4.5), built ahead: `fibfp` 2.415 → 0.7551 ms, `nqueens` 1.243 →
0.9522, `earley` 7.500 → 5.238, `nboyer` 149.00 → 114.00, `read1` 3.762 → 1.420, `ctak` 26.88 → 8.605,
`fibc` 10.42 → 0.9518 [computed from the two tables]. The tier's `compiler` and `sjscompiler`, and up
front's against ahead on both, are still at unequal calibrated counts (R166, §5.1): `compiler` 1.47
times up front an iteration under the tier, `sjscompiler` 1.24 ([L334-336](../r7rs_benchmark_results.md#L334)).

### 4.7 Where it is farthest from Chez, and why, as the documents explain it

Built ahead of time, against Chez's time ([r7rs_benchmark_results.md:350-358](../r7rs_benchmark_results.md#L350)):
ahead of or near it on `string` 0.15, `mbrot` 0.17, `sumfp` 0.21, `mbrotZ` 0.39, `sum` 0.44, `fft` and
`ray` 0.54, `fibfp` and `pi` 0.60, `hash-text` 0.92; farthest on `ctak` 14.3 (from 35.2 at the eighth),
`modular-adt` 9.4 (from 14.4), `cpstak` 9.0, `dynamic` 7.3, `read1` 6.4, `graphs` 5.6, `scheme` 5.5;
`fibc` 3.7 from 38.2.

- **Continuations, 7.32x** (31.7x in the fourth, 23.2x in the eighth). P6.2 compiles a `call/cc` whose
  continuation only escapes as a region an escape returns to, not a capture: `fibc` 9.84x built ahead.
  `ctak` gained 2.44x, short of its gate's 18x, because its `call/cc` in tail position stays a capture
  (R219; task 184). What a capture costs is still calling convention B's, every compiled frame beneath it
  saving itself (R10; §3.4.6). The plan's own first design, a `throw` for each escape, was 8x slower at
  its gate: V8 charges 170-900 ns a `throw` in plain JavaScript and about 4.3 µs in compiled Scheme (R217).
- **`modular-adt`, 9.4x Chez and 12.9x plain JavaScript.** Its records and `case-lambda`
  ([L227-232](../r7rs_benchmark_results.md#L227)). `case-lambda`'s dispatch is 0.8 ns a call; what a small
  one loses is V8's inlining (R207). Inlining its procedures across libraries had a ceiling of 1.00x
  (R214); P5.1's library procedures gained it 1.12x and task 179 1.27x up front.
- **Calls, 3.59x; lists, 3.58x.** The fourth stocktake's explanation, a distance spread over every call's
  protocol and every allocation (§3.4.6), is what Phases 5 and 6 went after: P5.3 made a call's ending
  one test of a boolean (its unsound ceiling, both tests gone, 1.107x over 27 programs); P5.1 and P5.2
  wrote procedures where they are called; P6.3's tail-filling builders and lighter closures were closed
  at their gate, `nboyer` 1.016x (R220). `cpstak`, all tail calls, reaches the trampoline 22 times an
  iteration among 63,609 calls (R220); Hoot runs it in 0.39 ms against our 1.24.
- **Floats, 0.59x: ahead of Chez.** P6.4's procedures on raw doubles and its loops on complex numbers and
  vectors (§3.3); against plain JavaScript the class is still 2.63x, `fft` 7.0 and `ray` 5.7
  ([L355-358](../r7rs_benchmark_results.md#L355)). `sumfp` 0.73 of plain JavaScript's time is V8's
  tiering, not the translation ([L409-419](../r7rs_benchmark_results.md#L409)).
- **Strings, 1.53x**, from 3.38x in the fourth: `parsing` 5.7-6.0x at the eighth (a changed string's
  range joined alone, `3d558ff`) and `read1` 2.1x (P2.3, the reader scanning in bulk); `read1` is still
  6.4 times Chez's and 5.3 times plain JavaScript's. The `string` program is 0.15 of Chez's time, its work
  JavaScript's own on whole strings.
- **Bignums, 0.86x**: V8's `BigInt`, as since R119.

---

## 5. Tier, up front and ahead of time; start-up; size; compile time

### 5.1 Tier against up front against ahead of time

- **In the ninth stocktake**, the tier is within 1.05 of up front in every canonical class but calls,
  where it is the faster, 0.92, by `diviter` alone, whose up front cell is in the slower of two states
  (task 182); built ahead is within 1.07 of up front but calls, 1.14, and continuations, 1.27, by `ctak`
  (up front 1.78 times built ahead, from 1.13). Of the modern programs, the tier is within 1.01 of up
  front on all five, and built ahead is the slower on `values-pipeline`, 0.88
  ([r7rs_benchmark_results.md:98-106](../r7rs_benchmark_results.md#L98), [L189-191](../r7rs_benchmark_results.md#L189),
  [L334-349](../r7rs_benchmark_results.md#L334)). `compiler` is 1.47 times up front an iteration under the
  tier and `sjscompiler` 1.24, at unequal counts (below).
- **At the stocktake's calibrated counts**, in the fourth stocktake the tier is within 1.08x of up front
  in every class (lists 1.08x, continuations 1.04x) and up front within 1.00-1.08x of ahead of time in
  every class ([L1770-1782](../r7rs_benchmark_results.md#L1770)). In the third the tier had been 1.11x up
  front on lists and 1.08x on continuations, and up front 1.25x ahead of time on continuations
  ([L1886-1898](../r7rs_benchmark_results.md#L1886)); task 135 closed the continuation gaps.
- **At equal counts the tier and up front are the same once warm.** On `compiler`: 4.96 and 4.95 ms an
  iteration, ahead of time 4.60; what differs is a fixed part of each run, 0.41 s under the tier and 0.22 up
  front, the tier's compiling; the second and third stocktakes' 2.55-2.64x divided it by 28 iterations
  under the tier and 94 up front (the fourth's figure is 2.49x, for the same reason). At 28 iterations each the tier is 1.52x, at 200 1.16x
  ([compiler-counts README:11-31](../../benchmarks/results/compiler-counts-2026-10-18/README.md#L11), R166).
- **Ahead of time is faster than up front at every count on `sjscompiler`**, 1.15x past the first
  iteration (35.7 against 40.9 ms); the first iteration costs 217 ms in both, about 45 of it the program's
  own check ([L2268-2288](../r7rs_benchmark_results.md#L2268), R155).
- **Why in-process code trails a build**: each library procedure is made three times in-process (seed,
  compiler and program registries), and V8 does not specialize optimized code to a closure context once a
  function has more than one closure: `sjscompiler` 27.9 ms an iteration built, 33.2 up front; a build given
  two unused extra closures, 32.6 (R163 [L4188](../compiler_findings.md#L4201)). Not fixed as of
  2026-11-06: a per-program copy costs 65 ms of a CLI start. *Superseded 2026-11-27:* task 137 made each
  shipped library once for the process, shared by the seed's, the compiler's and the program's
  registries; the list class's distance to built ahead went from 1.10 to 1.04 up front and from 1.17 to
  1.11 under the tier, start-up level ([compiler_plan_completed.md:149](../compiler_plan_completed.md#L149)).
  What was left, task 160 found, was not the code but what it calls: V8 keeps one record of each function
  for every caller, so the runtime's helpers and primitives the compiler had called first were
  specialized for it (R185); with a fallback entry and inline `vector-ref`, up front over built ahead
  `cpstak` 1.02 from 1.35, `puzzle` 1.06 from 1.13 ([L160](../compiler_plan_completed.md#L160)).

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
| the libraries' resumable forms cut to stubs (task 41's lever, measured 2026-11-27, not built) | importing a page's table 40 ms rather than 60 | [CHANGES.md:17479-17485](../../CHANGES.md#L17479) |
| `--debug-system` (task 62), each shipped library loaded from source | a one-line program 0.50 s against 0.25 | [CHANGES.md:17534](../../CHANGES.md#L17534) |
| the stack measured as the runtime loads (task 170) | 1.3 ms at load in Node | [compiler_plan_completed.md:170](../compiler_plan_completed.md#L170) |
| the expander's shared frames (P4.5, 2026-12-05) | the CLI with the tier 280-284 ms, a page's first script 276-287 ms, before and after alike | [CHANGES.md:19969-19970](../../CHANGES.md#L19969) |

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
| task 41 row (current) | `compiled_libraries.js`; `dist/scheme.js`; compiler image | 6.9 MB; 8.1 MB; 4.07 MB (3.41 before task 43) | [compiler_plan.md:897](../compiler_plan.md#L897) |
| task 99 | a small program built ahead of time | ~1 MB, 160 KB gzipped, against 8.4 MB, 920 KB gzipped a page loads | [compiler_plan_completed.md:96](../compiler_plan_completed.md#L96) |
| task 68 (closed) | the evaluator written in Scheme, compiled | ~860 KB of generated code, against the JavaScript evaluator's 130 KB of source | [compiler_plan_completed.md:113](../compiler_plan_completed.md#L113) |
| 2026-11-27 (task 41's lever, not built) | a page's bundle with the libraries' 911 resumable forms cut to stubs (43% of their table) | 5,117 KB against 7,854; gzipped 715 KB against 890 | [CHANGES.md:17479-17485](../../CHANGES.md#L17479) |
| 2026-11-30 (task 172, a ceiling) | library procedures inlined at their call sites, by macros | the builds 0-18% larger | [compiler_plan_completed.md:171](../compiler_plan_completed.md#L171) |
| P2.1 (2026-12-04) | `compiled_compiler.js` | 5,827 → 5,587 KB | [CHANGES.md:18503](../../CHANGES.md#L18503) |
| P3.4 (2026-12-05) | `compiled_libraries.js`, with the `async-lambda` transformer | 8.12 → 8.87 MB | [CHANGES.md:19102-19103](../../CHANGES.md#L19102) |
| P5.3 (2026-12-06) | generated code, the stack's record tested once | 2.7% smaller for the libraries, 3.7% for the compiler | [compiler_plan_completed.md:200](../compiler_plan_completed.md#L200) |
| task 185 (not kept) | the libraries' table with `map` filling its tails | +0.6% gzipped | [compiler_plan_completed.md:205](../compiler_plan_completed.md#L205) |

Individual code-generation choices each cost size, recorded per task: cell reads +8%, direct tail calls
+4.5-6%, stack room +6-9.5%, the callee test +5.5-8%, operands in order +0.9-3.8%
([compiler_plan.md:897](../compiler_plan.md#L897)); saved-frame constructors +3.6%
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
  [L114](../compiler_plan_completed.md#L114)); in the optimizer arc 70.4 → 67.6 ms over 2,567 lambdas
  (P2.1), 69.4 ms over 2,578 at Phase 2's checkpoint, 70.8 ms over 2,642 (P4.5), 72.0 → 66.5 ms over
  2,674 (task 179), 66.7 → 63.9 ms (P5.2) and 64.0 → 58.7 ms over 2,676 (P5.3)
  ([CHANGES.md:18503](../../CHANGES.md#L18503), [L18688](../../CHANGES.md#L18688),
  [L19972](../../CHANGES.md#L19972), [L20068](../../CHANGES.md#L20068), [L20280](../../CHANGES.md#L20280),
  [L20392](../../CHANGES.md#L20392)). R70 records that the figure is not comparable across a change to a
  macro, and the corpus grew (952, then 993 lambdas, R52; 2,567 to 2,676 within the arc), so these are not
  one series; each before-and-after pair is.
- **What the arc's milestones did to compiling.** P4.1's `letrec` groups made the lowering 1.13x slower on
  the same corpus (55.0 → 61.9 ms a pass); P4.5's shared frames and `syntax-rules` clauses compiled at
  first use made expanding the canonical programs 1.33x faster (110.5 → 83.2 ms); P5.1 found 42 of
  `inline.scm`'s procedures left out of the compiler's image and so interpreted (R213), and with them in,
  the tier's compiling of the canonical programs went 1,850 → 1,747 ms; P5.3, 1,885 → 1,779 ms
  ([compiler_plan_completed.md:192](../compiler_plan_completed.md#L192), [L196](../compiler_plan_completed.md#L196),
  [L198](../compiler_plan_completed.md#L198);
  [new_compiler_optimizer_plan.md:404](../new_compiler_optimizer_plan.md#L404)). P5.2's copies of a
  unit's procedures made `run_tier.js`'s canonical set 0.975x, the copies growing what the tier compiles as a
  page runs (task 181).

### 5.5 Other engines and the browsers

Every figure elsewhere in this document is V8's. Three runs measured the others, each **Scheme against
itself on V8** (its time on another engine over its time on V8, run the same way), not engines against
each other. Shells by jsvu: SpiderMonkey 162.0b1, JavaScriptCore 327649; browsers Chrome 158.0.8127.37,
Firefox 160.0.1, Safari 26.6.2. Which engine decides is a rule of the user's (§1.6): Chrome and V8.

**On three engines, 2026-11-24** (task 145; 52 programs, 24 columns, 1,113 cells, 8,907 runs, commit
`246c912`; [r7rs_benchmark_results.md:1605-1720](../r7rs_benchmark_results.md#L1605)):

- Ours interpreted is faster off V8: 0.84-0.98 of its V8 time on SpiderMonkey, 0.47-0.59 on
  JavaScriptCore, as BiwaScheme's is (0.35-0.54 there).
- Ours compiled is 1.5-2.6 times its V8 time on SpiderMonkey outside bignums and strings, where Gambit's
  JavaScript is 0.91-1.54 and plain JavaScript 1.14-2.26; on JavaScriptCore faster than on V8 but for
  floats (0.66-0.98; floats 1.26), where Gambit's is 0.48-0.79. "Of the speed our compiled code has on
  V8, a part is V8's."
- Standing holds: built ahead against Gambit's JavaScript, V8 0.016-1.01 of its time by class,
  SpiderMonkey 0.013-1.63, JavaScriptCore 0.023-1.34, faster in every class but continuations on all
  three; against Hoot faster in every class on every engine.
- Built ahead over the plain JavaScript kernels, V8 / SpiderMonkey / JavaScriptCore: calls 1.22 / 1.72 /
  2.02, small integers 2.06 / 1.72 / 2.76, floats 1.64 / 2.25 / 5.93.
- Allocation: the programs that allocate most 2.1-3.1 times as slow on SpiderMonkey as on V8 built ahead
  (`gcbench` 3.06), Gambit's 1.0-1.6; on JavaScriptCore ours gains on them (0.38-0.91).
- The tier over built ahead 1.06 / 1.09 / 1.10 over all programs; on `compiler` 2.00 / 2.67 / 2.55.
- The one thing another engine broke: the stack budget, sized on V8. `cpstak` under the tier and `maze`
  built ahead ran out of stack on SpiderMonkey's shell (tasks 146, 170; `maze`'s was a long quoted list,
  R172).

**In the browsers, 2026-11-25** (task 147; 19 programs, 6 Schemes, 48 columns, 678 cells, 3,664 runs,
commit `60ba1a6`; [L1322-1473](../r7rs_benchmark_results.md#L1322)). Each browser over its engine's
shell, by class:

| Scheme | Chrome over Node | Firefox over SpiderMonkey | Safari over JavaScriptCore |
|---|---|---|---|
| ours, interpreted | 0.65-0.86 | 1.05-1.10; strings 1.44 | 1.11-1.28 |
| ours, the tier | 0.57-1.08 | 0.77-1.08; lists 1.23 | 1.00-1.33; continuations 1.56 |
| ours, ahead of time | 0.58-1.03; continuations 3.31, the harness's | 0.77-1.08 | 1.06-1.32; continuations 1.44 |
| Gambit, to JavaScript | 0.70-1.07 | 1.02-1.08 | 1.05-1.21 |
| Hoot | 0.87-1.04 | 1.00-1.08 | 1.04-1.53; small integers 2.41 |
| plain JavaScript | 1.00-1.09 | 1.01-1.03 | 1.04-1.10 |

Headless is what users see (0.96-1.04 of a windowed run). Firefox is its shell; Safari is its shell
about a fifth slower, mostly the browser's; so the shells stand for the browsers and stay the routine
tool ([compiler_plan_completed.md:140](../compiler_plan_completed.md#L140)). Ours built ahead, over its
Chrome time: Firefox calls 4.27, fixnum 1.17, flonum 3.07, list 2.39, vector 3.71; Safari calls 1.19,
flonum 2.69, list 1.50, vector 0.84 ([L1358-1376](../r7rs_benchmark_results.md#L1358)).

**A harness artifact (task 151).** Continuations built ahead measured 3.3 times slower in Chrome than in
Node. In a Chrome with no DevTools protocol attached, `ctak` built ahead takes 29.7 ms and `fibc` 14.1,
0.76 and 0.90 of Node's time. Puppeteer enables the protocol's `Runtime` domain on every page, and that
alone makes `ctak` built ahead 3.9 times slower (1.666 s for 14 iterations against 0.423): it makes a
JavaScript throw of anything but an `Error` cost more, a plain object thrown from 200 frames deep 11.8 µs,
27.5 with `Runtime`, 24.1 with `Debugger`; built ahead, a continuation is invoked by throwing a plain
object to its driver. Six programs without continuations time the same either way, so the other Chrome
cells stand; the browser columns have run Chrome with nothing attached since (`r7rs_chrome.js`)
([L1398-1416](../r7rs_benchmark_results.md#L1398), [compiler_plan_completed.md:141](../compiler_plan_completed.md#L141)).
A page with DevTools open still pays it.

**What the runs led to.** Task 150 closed Safari's three gaps without changing V8's code (`sumfp` 1.67
times plain JavaScript in Safari, from 6.78) and found the shells and browsers loading the build as a
sloppy script (R184; strict since `80b5291`), Firefox over Chrome on `graphs` 2.79 from 3.08; the rest of
Firefox's gap, an `arguments` object made on every call for the arity test, was left by the user's
decision of 2026-11-28 ([L159](../compiler_plan_completed.md#L159)). Task 161 took `maze` built ahead 1.82
times faster in Safari and 1.19 in Firefox ([L161](../compiler_plan_completed.md#L161)). Task 170 measures
the stack as the runtime loads and gives compiled code three quarters of it, at most 65,536 (32,818 in a
Chrome Worker), so `cpstak` runs on every engine ([L170](../compiler_plan_completed.md#L170)). P1.5 (task
171) recovered JavaScriptCore's `fft` and `simplex` (§3.3).

**On three engines again, 2026-11-29** (after 146-167; commit `ac0b719`, 6,502 runs;
[r7rs_benchmark_results.md:818-972](../r7rs_benchmark_results.md#L818)). Ours built ahead against itself
on 11-24, outside bignums and strings: V8 1.16-1.52 times faster, SpiderMonkey 1.04-1.52, JavaScriptCore
1.16-1.95; floats 1.49 / 1.52 / 1.69, `fibfp` 3.3 / 4.5 / 4.1; on JavaScriptCore `sum` 6.25 times and
`sumfp` 4.04. Compiled on SpiderMonkey, 1.55-2.40 times its V8 time (1.5-2.6 on 11-24). Against Gambit's
JavaScript, V8 0.013-0.84, SpiderMonkey 0.013-1.43, JavaScriptCore 0.022-1.09, slower off V8 in
continuations only. Over the plain JavaScript kernels: calls 1.15 / 1.70 / 1.98, small integers 1.22 /
1.45 / 1.11, floats 0.91 / 1.06 / 1.46. JavaScriptCore's `fft` and `simplex` 0.89-0.91 of their 11-24
speed (task 171), and `cpstak` built ahead out of stack on SpiderMonkey (task 170). No engine or browser
run has been made since the optimizer arc began; P1.5's three-engine figures (§3.3) are the arc's only
ones off V8.
- **The compiler as a program, against other Schemes** (2026-10-14, commit `9266bb4`, load 1.2-2.2,
  [L2350-2368](../r7rs_benchmark_results.md#L2350)): ms an iteration, Chez 13.2, Racket 18.7, Racket JIT 24.4,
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
  ([compiler_plan.md:1102-1116](../compiler_plan.md#L1102)). Even so, 20 or 21 of 23 corpus programs ran slower
  with the tier than without ([compiler_plan.md:897](../compiler_plan.md#L897)).

---

## 6. Ceilings measured, and other alternatives the measurements decided against

Each idea was measured before (or instead of) being built, usually as an unsound prototype bounding its
gain. "Not built" means on the evidence; the revisit condition is the source's where it gives one.

| idea | measured | outcome | source |
|---|---|---|---|
| Lexical addressing in the interpreter | all variable lookup ~15% of runtime, so ~1.17x at best | skipped; *built 2026-12-07 as part of P7.2* (locals in slots, with primitives applied in place and `let`s made no procedure: interpreted 1.41-3.08x on ten programs; §3.3) | R4 [L268-274](../compiler_findings.md#L268), [compiler_plan_completed.md:206](../compiler_plan_completed.md#L206) |
| A direct, guarded self-recursive call | 7% slower (`fib(30)` 82.7 against 76.7 ms) | removed | R19 [L476-490](../compiler_findings.md#L480) |
| Explicit frame stack (convention A) | 13.0x against B's 17.5x; 1 visible frame against 13 | B chosen | R10, R11 |
| The global accessor cached (cell) / the raw-call lookup skipped | 1.50x on calls / nothing measurable | the first built (task 22), the second not | R66 [L2248-2264](../compiler_findings.md#L2261) |
| Direct calls to known procedures (open world) | 1.00x on every class that stayed correct | not built | R68 [L2279](../compiler_findings.md#L2292) |
| Hash tables in the compiler's lowering | lists average 1.85 (`assq`) and 6.8 (`memq`) entries | not done | [compiler_plan_completed.md:30](../compiler_plan_completed.md#L30) |
| Vector checks inline like `car`'s | slower than the primitive | a runtime helper instead | R72, [compiler_plan_completed.md:38](../compiler_plan_completed.md#L38) |
| Every tail call made directly | 1.2-1.4x on six programs, but overflowed `cpstak` and `fft` and made `fibc` 2.6x slower | built with a stack budget | R73, [compiler_plan_completed.md:39](../compiler_plan_completed.md#L39) |
| A known callee entered past the arity test (open world) | at most 5-9% of a self-recursive call; its wrapper cost calls between procedures a quarter more | not done | [compiler_plan_completed.md:110](../compiler_plan_completed.md#L110) |
| The closed world's switches (15 programs, ahead of time) | known callee 1.00x; + no arity test 1.03x; no stack room 1.02x; no capture check 1.02x; **no primitive guard 1.16x** (up to 1.78x); all five 1.31x; + unchecked arithmetic 1.45x | only the guards built (tasks 126, 123); known calls, protocol removal and inlining demoted to code size | R153 [L4023-4044](../compiler_findings.md#L4036), [ceiling README:33-50](../../benchmarks/results/ceiling-2026-10-15/README.md#L33) |
| V8 allowed to inline our large procedures | `nboyer` 1.5% faster, `deriv` 3% and `earley` 12% slower | an inliner of ours waits; *its ceiling measured 2026-11-30 (task 172, below) and built as P5.1 and P5.2* | R154 [L4046](../compiler_findings.md#L4059) |
| Types and ranges inferred for small integers | every test left out 1.09x on `sum`; a 32-bit test first 1.28x | the test built (task 124), no inference | R162 [L4169](../compiler_findings.md#L4182) |
| Calls to known local procedures (task 138) | 1.01-1.06x on seven programs, 1.03x geometric mean | not worth building for speed | [compiler_plan_completed.md:135](../compiler_plan_completed.md#L135), [ceilings README:17-29](../../benchmarks/results/ceilings-138-139-2026-10-18/README.md#L17) |
| A closure as one function (task 139) | list class 1.08x over 16 programs (`graphs` 1.37x, `lattice` 1.31x) | planned soundly as task 142; *built 2026-11-27, the ceiling reached: list 1.088x, call 1.097x built ahead* | [compiler_plan_completed.md:136](../compiler_plan_completed.md#L136), [L147](../compiler_plan_completed.md#L147) |
| No resumable forms under the tier (task 140) | 1.11-1.44x on the `run_tier.js` sets; compiling 1.6-2.0x faster | planned as task 143, forms made when first needed; *built 2026-11-26: the sets 1.06-1.18x (canonical 1.18x against the ceiling's 1.44x), compiling 1.30-1.37x* | R167, [interpreted-share README:53-58](../../benchmarks/results/interpreted-share-2026-10-18/README.md#L53), [compiler_plan_completed.md:146](../compiler_plan_completed.md#L146) |
| Dropping `source` from every pair | `earley` 15.2-15.5 against 16.3 ms; `sboyer` slower; the rest level | not done | [compiler_plan_completed.md:107](../compiler_plan_completed.md#L107) |
| A program's own copy of its libraries' code (task 95) | `destruc`, `peval`, `scheme` 10-18% faster, the list class 2%; every page 23 ms slower to start | not shipped | [compiler_plan_completed.md:90](../compiler_plan_completed.md#L90) |
| Compiling every top-level form that makes procedures (task 112) | canonical set 4,450 → 4,656 ms, test files 1,678 → 2,671 ms | not done; hot unnamed closures compiled at 200 calls instead (task 130) | [compiler_plan_completed.md:122](../compiler_plan_completed.md#L122) |
| Compiling every procedure at definition | 0.08-0.19 ms a procedure, not 1 ms; buys nothing in a normal run | policy kept, for a different reason (a page waits for the compiler) | R144 |
| Inner loops of declined procedures (task 58) | 9 of 2,422 corpus definitions declined for a control form | not done | [compiler_plan_completed.md:102](../compiler_plan_completed.md#L102) |
| An escape fast path (37b) | covers 9 of 77 corpus captures in its local scope; `puzzle` at most 10% | moved down; revisit with the callback scope | R111 [L3263-3288](../compiler_findings.md#L3276) |
| Declining procedures that capture (the old default) | faster on 3 of 9 capturing programs (`btsearch` 4.5x), slower on 5 (`quicksort` 21x); escapes 1.5-3.9x faster compiled | captures compiled, re-entered ones switched back | R90 [L2661](../compiler_findings.md#L2674), R86 |
| Primitives (strings) in Scheme (task 61) | `string-append` 66x, `substring` 22x, `string=?` 40x slower over four primitives | primitives stay JavaScript | [compiler_plan.md:1071-1082](../compiler_plan.md#L1071) |
| Numeric tower dispatch in Scheme (task 65) | dispatch at most ~15% of `chudnovsky` | primitives stay JavaScript | R119, [compiler_plan.md:1083-1089](../compiler_plan.md#L1083) |
| The evaluator in Scheme (task 68) | 1.06x the JavaScript evaluator on its kernels, 1.23x on the canonical suite interpreted, up to 1.9x on `parsing` and `compiler`; ~860 KB more on a page | closed 2026-10-11; branch kept | [compiler_plan_completed.md:113](../compiler_plan_completed.md#L113) |
| A faster evaluator (task 125) | the evaluator is 2-16% of a first run | waited; its case is the REPL's debugger, 64-268x the tier's time; *built 2026-12-07 as P7.2 when the user asked for it, the interpreter 1.4-3.1x faster; the closure-threaded half not built* | R167, [compiler_plan_completed.md:206](../compiler_plan_completed.md#L206) |
| Raw-double entries for `fibfp`-like procedures (task 88) | boxes concentrated in four kernels (`quicksort`, `fft`, `fibfp`, `mbrotZ`) | waited for non-benchmark code that needs it; *built 2026-11-27 as the user chose, `fibfp` 3.25x under the tier; extended across procedures, complex loops and vector writes by P6.4 (below)* | [compiler_plan_completed.md:152](../compiler_plan_completed.md#L152) |
| Remainder by division in Chrome (task 104) | 2.5x faster beyond V8's small integers in Chrome, 15% slower in Node's small case | not kept | [compiler_plan_completed.md:100](../compiler_plan_completed.md#L100) |
| Omitting never-runnable twins (task 41) | 1.9% of the libraries' code | the large lever is not shipping twins at all; *that lever measured 2026-11-27 (a page's bundle 5,117 KB against 7,854, import 40 ms against 60, below); as P7.1, set aside by the user* | R132 |
| Lazy basic block versioning; continuations by generators; start-up snapshots | researched, not measured: V8 already types the tests once they are in a typable form; every call made resumable is slower (true of generators and CPS; the assessment wrongly grouped Loitsch's and Stopify's lazy schemes with them, see [considered_and_rejected.md](considered_and_rejected.md) §2.5); start-up matters little | not recommended | [compiler_assessment_2026-10-18.md:79-130](../compiler_assessment_2026-10-18.md#L79) |
| A WebAssembly backend | not measured | revisit when stack switching ships unflagged | [compiler_assessment_2026-10-18.md:86-94](../compiler_assessment_2026-10-18.md#L86) |
| The stack budget smaller, for SpiderMonkey (task 146) | on V8 a quarter of it 0.99 in both tiers but `primes` 0.73 under the tier; on SpiderMonkey a quarter makes `cpstak` built ahead 2.22x faster and costs `compiler` under the tier 1.67x and `primes` 1.25x | kept at 65,536; later measured on each engine as it loads (task 170) | [compiler_plan_completed.md:142](../compiler_plan_completed.md#L142), [L170](../compiler_plan_completed.md#L170) |
| The libraries' resumable forms cut to stubs (task 41's lever, 2026-11-27) | 43% of their table; a page's bundle 5,117 KB against 7,854 (715 against 890 gzipped), importing it 40 ms against 60 | for the user to judge; P7.1 set aside | [CHANGES.md:17479-17485](../../CHANGES.md#L17479) |
| Library procedures inlined at their call sites (task 172, a ceiling by macros) | built ahead 1.035x over nineteen programs and `fib`, `deriv` 1.18x; a call site's own loop with the `lambda` still called 1.014x: the gain is the body placed (R191); builds 0-18% larger | built as P5.1 (cp0) | [compiler_plan_completed.md:171](../compiler_plan_completed.md#L171) |
| Closed-world records (P3.3) | inline record procedures slower than calls (`gcbench` 1.69 s inline, 1.32 s called) | not built | R200, [compiler_plan_completed.md:188](../compiler_plan_completed.md#L188) |
| A native `async` (P3.4) | a call's fixed 700 ns is the `guard`, which it would need too | not built; the lever was a cheaper `guard` (P6.2) | R202, [compiler_plan_completed.md:189](../compiler_plan_completed.md#L189) |
| Multiple values in registers (P4.2) | 9 ns a call, against every other caller handling them | not built | [compiler_plan_completed.md:193](../compiler_plan_completed.md#L193) |
| A multi-entry `case-lambda` (P4.3) | its dispatch 0.8 ns a call; what a small one loses is V8's inlining | not built | R207 |
| Maranget decision trees for `match` (P4.4) | no faster than the closure-free chain written by hand | not built; the chain built | R209 |
| A hash for a large expander frame; multi-word liveness sets (P4.5) | the frame is copied, not changed; the sets' `BigInt` work 11 ms of a 2.7 s build | not built | R210, R211 |
| Inlining procedures across libraries (P5.2's gate) | `modular-adt`'s ceiling 1.00x; a guard at each copy `compiler` 0.94x | neither built; a unit's own procedures copied instead | R214, [compiler_plan_completed.md:199](../compiler_plan_completed.md#L199) |
| Effect analysis and unchecked entries (P5.3's gate) | both call-site tests removed, unsoundly, 1.107x over 27 programs built ahead; one boolean, prototyped, 1.092x; the arity and callee tests an unchecked entry also saves 1.00-1.03x (R153) | built as the boolean, 1.074x; no analysis, no unchecked entry | R215, [compiler_plan_completed.md:200](../compiler_plan_completed.md#L200) |
| Contification of `parsing`'s lexer (P6.1's gate) | its 31 states merged by hand into one `switch`, level (0.749 s against 0.750) | **closed at its gate**; the character predicates fixed instead, 1.075x | R216, [compiler_plan_completed.md:201](../compiler_plan_completed.md#L201) |
| Escape-only `call/cc` as `try` and `throw` (P6.2's design) | `fibc` 8x slower: a `throw` 170-900 ns in plain JavaScript, about 4.3 µs in compiled Scheme; the ceiling by return, `ctak` 18x | built as regions an escape returns to: `fibc` 9.84x, `ctak` 2.44x | R217, R219, [compiler_plan_completed.md:202](../compiler_plan_completed.md#L202) |
| Tail-filling list builders, trampoline registers, lighter closures (P6.3's gate) | a list copied when a saved frame resumes fails task 176's test, and keeping it costs a copy at every save; `nboyer` filling tails 1.016x; `cpstak` reaches the trampoline 22 times an iteration among 63,609 calls; closures without their raw store `cpstak` 1.09x, `quicksort` 0.92x, 0.992x over 24 | **closed at its gate** | R220, [compiler_plan_completed.md:203](../compiler_plan_completed.md#L203) |
| `map` filling its tails under R7RS's guarantee (task 185) | built ahead `deriv` 1.04x, the library's `map` 1.05-1.15x; with nothing compiled `deriv` 1.32x slower | built, measured, not kept (the user) | R223, [compiler_plan_completed.md:205](../compiler_plan_completed.md#L205) |
| Floats across procedures, complex loops, vector writes (P6.4's gate, by hand) | `ray` 4.9x, `mbrotZ` 8.7x, `fft` 4.3x | built: 4.43x, 5.72x, 3.45x (`fft` within 4% of the hand copy); `Float64Array` vectors not built, the gate's copy storing boxes too | R221, R222, [new_compiler_optimizer_plan.md:311](../new_compiler_optimizer_plan.md#L311) |

---

## 7. Threats to validity, as the documents record them

- **Kernels, not applications.** The canonical programs are "a handful of procedures and one hot loop
  each" ([compiler_plan.md:41](../compiler_plan.md#L41)); on the tier's policy they pointed the wrong way
  (task 80). The project's first suite was fitted to its optimizations: ~12x there was 1.39x on its own Scheme
  (R20). The canonical suite is almost as concentrated on inline expansions, 88.7% of calls a program against
  91.1% (R130), though R135 found the share does not separate kernels from applications (`compiler`, an
  application, 92.0%). Hence the transfer checks (`run_tier.js` sets, `run_macro.js`).
- **Three classes rest on two to four programs** (bignum, string, vector; continuation on three)
  ([L2941-2942](../r7rs_benchmark_results.md#L2941)); BiwaScheme's and LIPS's class figures on one or two.
- **What the intervals measure.** Every stocktake from the fourth on gives intervals (the first three do
  not), and they are of the noise between runs within a cell (a bootstrap over each cell's samples), most within 1-2%; they say nothing of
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
  through spikes were measured again and agreed to 1-8% ([L2179-2183](../r7rs_benchmark_results.md#L2179),
  [L2587-2591](../r7rs_benchmark_results.md#L2587)). In the third, `compiler`'s first pass ran beside Gambit's
  GCC build and every column was 7-45% slower, so the earlier stocktakes' `compiler` figures are suspect
  ([L1939-1943](../r7rs_benchmark_results.md#L1939)). The September reference times were one run each on a
  loaded machine, ±2x per program ([L2695-2699](../r7rs_benchmark_results.md#L2695)); the closed-world ceiling
  ran at load 2.2-7.8 ([ceiling README:7](../../benchmarks/results/ceiling-2026-10-15/README.md#L7)).
- **Measurement bugs found in the apparatus**: timing that could not resolve the work; analysis charged to
  ours only; Racket's millisecond clock (R24); a `read` shim that ignored its port (R27); `equal`'s native
  figures divided by counts it never ran (R157); a profile whose sampling overhead was 66% of samples
  (R19); the stocktake page rounding a five-digit time into a different magnitude
  ([CHANGES.md:16247-16252](../../CHANGES.md#L16247)).
- **Comparability with the others.** Our sizes, not upstream's; Chez on the Petite wrapper (R6RS) because
  Chez 10 has no R7RS libraries; Kawa and the JavaScript Schemes on preludes of ours; Racket compiles on load;
  `slatex`'s check accepts anything; LIPS reinstalled at the same version ran `deriv`, `primes`, `simplex`
  1.4-6x slower ([L1860-1863](../r7rs_benchmark_results.md#L1860), [L2191-2195](../r7rs_benchmark_results.md#L2191)).
- **Conflicting baseline figures.** Stage 0's `fib(25)` is 564.5 ms in [performance_baseline.md:91](../performance_baseline.md#L91),
  591.7 ms in its raw data [baseline_standard.json](../../benchmarks/baseline_standard.json), and 593 ms in
  [performance_progress.md:26](../performance_progress.md#L26); `history.json`'s Stage 1 commit `044aa69`
  is reachable from no branch. Bignums against `gsi` are 52.8x (R0's note, R29) and 53.2x
  ([L2765](../r7rs_benchmark_results.md#L2765)), measured before and after increment 2c′.
- **Counts that disagree.** Task 113's outcome says eighteen columns ran `sjscompiler`
  ([compiler_plan_completed.md:115](../compiler_plan_completed.md#L115)); its report shows 17 that ran and
  three that failed ([sjscompiler-2026-10-14.md:25-44](../../benchmarks/results/sjscompiler-2026-10-14.md#L25)).
- **ROADMAP's delivered table is stale against the stocktakes**: "2.5x plain JavaScript on calls", "lists
  (1.7x)" against Gambit's JavaScript, and per-class "against the interpreter" figures (`fixnum` 143-144x
  ... `continuation` 2.7x) added with task 43 without a recorded method
  ([ROADMAP.md:257](../../ROADMAP.md#L257)); the third stocktake has 1.15x, 0.30x and 109-268x, the fourth 1.15x, 0.30x and 108-269x.
  *Superseded by 2026-12-08:* the delivered row now quotes the ninth stocktake (flonums 0.49-0.66 of the
  native compilers' time, 1.43-2.70x plain JavaScript's translations, `flonum` 181x ... `bignum` 3.1x
  against the interpreter, [ROADMAP.md:263](../../ROADMAP.md#L263)); its figures for the tier against
  Gambit's JavaScript are not a table of the stocktake's and were not traced here.
- **Two states in one program.** Some cells are bimodal by process, so a median is one state: the tier's
  `lattice` (fast or slow mode, 11-07 to 11-29), `array1` built ahead, `diviter` up front (task 182, in
  its slow state in every process of the ninth), `ctak` with nothing compiled and under the tier (0.078
  or 0.105 s; 0.011 or 0.0153) ([r7rs_benchmark_results.md:337-346](../r7rs_benchmark_results.md#L337),
  [L1491-1499](../r7rs_benchmark_results.md#L1491)). A class with three programs moves with one of them.
- **V8's records follow the first caller.** V8 keeps one record of each function for every caller, so the
  same compiled code runs at different speeds after different code has called it first (R185): in-process
  figures and builds differ for that reason, not their code (§5.1). R212's regression (P1.1's global read,
  1.08-1.42x on calls) was not in P1.1's own measurement (a construct, `later cells`, 24.2 → 23.9 ns) and
  was found by the eighth stocktake ([compiler_plan_completed.md:178](../compiler_plan_completed.md#L178), [L197](../compiler_plan_completed.md#L197)).
- **A benchmark that measured an error.** `symbolic-rewriter`, one of the five modern programs, raised and
  caught an unbound-variable error on every iteration until R208 (2026-12-05), so P1.4's 4.03x on it is
  void; and `run_modern.js`'s `heap(tier)` column, read as allocation, is not (R206).
- **Builds loaded as sloppy scripts** in the shells and browsers before `80b5291` (2026-11-28), which cost
  Firefox an `arguments` object on every call (R184): engine and browser figures from 11-24 and 11-25
  are of the sloppy build.
- **The harness changed what it measured in Chrome**: Puppeteer's protocol made a non-`Error` throw from
  200 frames 11.8 → 27.5 µs and `ctak` built ahead 3.9 times slower, so every Chrome cell with continuations built ahead before task 151 is the harness's (§5.5).
- **A Scheme's version changed between stocktakes**: Gambit 4.9.5 to 4.9.8 between the fourth and fifth,
  moving its interpreter 1.16-1.39x and its JavaScript both ways; a table against Gambit across that line
  is two Gambits. Chez, 10.4.1 in all nine, is the stable reference (§3.2).
- **`sjscompiler` changes with the compiler**: it is the compiler compiling its own lowering pass, so
  every other Scheme took 1.4-1.8 times as long on it at the eighth as at the seventh, and 0.94-1.04 at the
  ninth; it is left out of *what moved* ([r7rs_benchmark_results.md:41-44](../r7rs_benchmark_results.md#L41),
  [L509-513](../r7rs_benchmark_results.md#L509)).
- **Plain JavaScript is two series**: the hand kernels to the eighth stocktake, the faithful translations
  from 2026-12-06, which run 1.30-1.74 times faster on the programs both have (§1.2). Ratios across the
  line do not share an axis.
- **Per-milestone figures are not stocktake figures.** The arc's milestones were mostly timed by
  `run_fast.js` at equal counts on a subset, or by `run_codegen.js` on a construct (§3.3); a milestone's
  "1.074x" and a stocktake's class ratio are different measurements of different things. Where this
  document computes a ratio from two recorded times it marks it "[computed]".

---

## 8. Candidate figures for a paper

| figure | data | notes |
|---|---|---|
| Per class, built ahead of time over Chez, Racket and Gambit-C, the first four stocktakes (all nine against Chez: below) | `stock-2026-10-{12,16,17}.jsonl` and `stock-2026-11-07.jsonl` cell records; the class tables at [L1807-1816](../r7rs_benchmark_results.md#L1807), [L1923-1932](../r7rs_benchmark_results.md#L1923), [L2102-2111](../r7rs_benchmark_results.md#L2102), [L2532-2541](../r7rs_benchmark_results.md#L2532) | log scale; mark the change of program set between the first and second |
| The configuration ladder, `main` → `pure` → `interp` → `tier` → up front → ahead, per class | [L1770-1779](../r7rs_benchmark_results.md#L1770) (with intervals) or the per-program cells | log scale; shows that nearly all the gain is `interp → tier` |
| Every program, ours ahead of time against Chez (scatter) and against plain JavaScript (seven points) | [stock-2026-11-07.md:170-227](../../benchmarks/results/stock-2026-11-07.md#L170) | the stocktake page already draws similar charts ([stock-2026-11-07.html](../../benchmarks/results/stock-2026-11-07.html)) |
| Schemes on V8: ours (interp, tier, ahead) against BiwaScheme, LIPS, Gambit → JS, plain JS | the same | note BiwaScheme's and LIPS's coverage |
| The compiler as a program across 17 columns | [L2350-2368](../r7rs_benchmark_results.md#L2350), [sjscompiler-2026-10-14.jsonl](../../benchmarks/results/sjscompiler-2026-10-14.jsonl) | add the equal-count correction (R155) |
| Iterations against ms an iteration, ahead and up front, `sjscompiler` | [L2271-2279](../r7rs_benchmark_results.md#L2271) | a methods figure: why calibrated counts mislead |
| The closed-world ceiling, switch by switch | [ceiling README:33-50](../../benchmarks/results/ceiling-2026-10-15/README.md#L33), its `.jsonl` | the "what not to build" figure |
| Where a first run goes under the tier | [interpreted-share README:13-41](../../benchmarks/results/interpreted-share-2026-10-18/README.md#L13), `runs-*.json` | stacked bars by set |
| The progress timeline: `fib` from 6,524 ms (`fib(30)`, R0) through Stages 1-2b | R0, R4, R8, R17, R18 | `fib(30)` and `fib(25)` must not share an axis (R8) |
| Tier over interpreter by class, before and after `letrec` (R39) and the library (R45-R48) | [L2829-2838](../r7rs_benchmark_results.md#L2829), R39 table | the "coverage, not code generation" story |
| Start-up phases, page and CLI, and ahead of time | R129, task 99 | |
| Corpus decline reasons | [corpus_decline_results.md:36-46](../corpus_decline_results.md#L36), [L111-117](../corpus_decline_results.md#L111) | 98% of control declines end at `call/cc` |
| Each configuration of ours over Chez across all nine stocktakes, per class | [stock-2026-12-07.md:399-660](../../benchmarks/results/stock-2026-12-07.md#L399) (canonical, modern, both), the `history.csv` the stocktake skill exports | the stocktake page already draws it, interpreters and compiled configurations on scales of their own (`4ba11f0`); Chez 10.4.1 throughout is what makes it one series |
| The ninth stocktake's ladder and its comparison with the fourth | [r7rs_benchmark_results.md:85-96](../r7rs_benchmark_results.md#L85), [L1770-1779](../r7rs_benchmark_results.md#L1770) | `interp → tier` shrank because the interpreter got faster (P7.2), not because the tier slowed |
| The optimizer arc, milestone by milestone | §3.3's sources | one panel per kind of measurement (whole program built ahead, construct, host-JavaScript); never one axis |
| Ceiling against built, for the gated milestones | P5.3 1.107/1.074, P6.4 4.9/4.43, 8.7/5.72, 4.3/3.45, P6.2 18/2.44 (`ctak`), P6.1 and P6.3 level | the "what a ceiling predicts" figure |
| The modern programs against Chez and plain JavaScript, eighth and ninth | [r7rs_benchmark_results.md:173-232](../r7rs_benchmark_results.md#L173) | one or two programs a class: label programs, not classes |
| Each Scheme on SpiderMonkey and JavaScriptCore against itself on V8; each browser against its shell | [engines-2026-11-24.md](../../benchmarks/results/engines-2026-11-24.md), [engines-2026-11-29.md](../../benchmarks/results/engines-2026-11-29.md), [browsers-2026-11-25.md](../../benchmarks/results/browsers-2026-11-25.md) | before the optimizer arc; Chrome's continuations built ahead are the harness's (task 151) |
