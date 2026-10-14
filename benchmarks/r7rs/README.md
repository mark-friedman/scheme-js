# Canonical R7RS benchmarks

Vendored from [`ecraven/r7rs-benchmarks`](https://github.com/ecraven/r7rs-benchmarks),
upstream commit recorded in [`UPSTREAM_COMMIT`](UPSTREAM_COMMIT). Upstream states the
programs were *"Taken with kind permission from the Larceny project, based on the Gabriel
and Gambit benchmarks."* Individual files carry their own copyright notices where their
authors added them; those are left intact. Upstream ships no repository-level licence
file, which is worth knowing before these are redistributed further.

## Why a second benchmark suite

The eight programs in `benchmarks/programs/` were written in Stage 0 of the compiler
effort, against this implementation, and every optimization since was chosen by measuring
against them. Suite and optimizations ended up fitted to each other: 98% of the
microbenchmarks' procedure calls land on a primitive the compiler inlines, against 34% in
the test files, and the ~12x the compiler tier reports there is 1.39x on the project's own
Scheme. That is recorded as R20 in [`docs/compiler_findings.md`](../../docs/compiler_findings.md).

These programs are the correction. Nobody on this project chose them, they predate it by
decades, they are what the Scheme implementation community actually quotes, and published
results exist for more than twenty implementations — so a Gambit or Racket number that
disagrees with the published one is evidence about *our harness* before it is evidence
about anything else.

They also cover workloads the eight do not touch at all: flonums, bignums, complex
numbers, bytevectors, strings, records, `dynamic-wind`, parsing, and symbolic processing
of a size no microbenchmark reaches.

## How a run is assembled

Upstream concatenates

    <implementation prelude>  <program>.scm  common.scm  common-postlude.scm

and pipes `inputs/<program>.input` to standard input. The program reads a repetition
count, its own parameters and the expected result, and hands them to
`run-r7rs-benchmark`, which runs the thunk that many times, **checks the result**, and
prints the elapsed time measured with R7RS `current-jiffy`.

The other Schemes are run that way, with their own vendored preludes, but where
*The comparison's columns*, below, says otherwise. This implementation differs in two
respects, both in `benchmarks/lib/r7rs_harness.js`:

- The `(import ...)` form is removed, and the standard libraries are imported at the top
  level instead, as the REPL imports them (`withBenchmarkInterpreter` in
  `benchmarks/lib/harness.js`), each run in a library registry of its own: read from their
  source and interpreted for the interpreter tier, restored from the tables the bundle ships
  for the compiled tier. A macro of theirs then means what it means in a user's program;
  until 2026-10-07 their files were read straight into the program's environment, where a
  program could take over the names a macro's expansion uses (R136).
- `read` called with no argument draws from the input text through a string port rather
  than from standard input, which has no meaning in a browser. A call *with* a port still
  reads from that port — `dynamic`, `read0`, `read1` and `sum1` open their own data
  files, and an earlier shim that ignored the argument made all four return wrong answers
  rather than fail.

The harness prelude is evaluated but never handed to the compiler tier. It is scaffolding
this project wrote; compiling it would mean reporting a measurement of the test rig as if
it were the workload.

## Sizes

Canonical sizes are out of reach: upstream's `fib` input asks for five repetitions of
`fib(40)`, which takes Gambit's *interpreter* 143 seconds. Programs that need a smaller
size carry replacement parameters in [`manifest.js`](manifest.js), written out in full so
that reading the manifest tells you exactly what ran. The canonical `.input` files stay in
the tree verbatim and are used unchanged wherever the manifest supplies no override, so
those results remain directly comparable to the published tables.

**Every replacement parameter set had its expected result derived from Gambit**, never
from our own output. A benchmark whose expected value came from the implementation under
test cannot detect that the implementation is wrong — and on this suite, three programs
turned out to be wrong.

Repetition counts are calibrated per implementation and results reported per iteration.
Racket's clock ticks a thousand times a second, so a count that gives this interpreter a
second of work gives Racket one or two ticks, and two ticks is not a measurement.

## What is not here

- `cat`, `tail`, `wc`, `sum1` — need `inputs/bib` (4.5 MB) and `inputs/sum1.data`
  (1.1 MB). Host file I/O is also not a meaningful axis in a browser; the text axis
  deserves its own treatment rather than these.
- `mperm` — a GC benchmark that allocates over 100 MB by design.
- The remaining upstream programs and the other twenty-odd implementation preludes.

## Programs this implementation cannot run

Kept in the manifest rather than dropped: each is the evidence for a conformance gap, and
each becomes available the moment its gap closes. The suite found four on its first run.
`parsing` has run since its gap closed; `gcbench`, `matrix` and `slatex` since the harness reads
every program with dot notation off -- they name procedures like `node.left`, which R7RS §7.1.1
allows; and `equal` since `equal?` terminates on circular structure, though slowly (`'slow'`:
about 444 s an iteration interpreted, 12 s compiled, where Gambit takes 0.08 s).

| Programs | Gap |
|---|---|
| `read0` | Does not finish within the correctness runner's 120 s in either tier: it reads every two-character string from `a` and U+0000 to `a` and U+10FFFF, twice each, and exercises reader syntax we do not accept. It and `parsing` were also blocked on `read-char` and `peek-char` returning strings rather than characters; `parsing` runs since that was fixed. |

## A program that writes files

`slatex` typesets `inputs/slatex-data/test.tex`, SLaTeX's manual, which upstream keeps beside
the inputs and this copy vendored on 2026-10-13, with `slatex.sty`, from the same commit:
until then each iteration only searched for the missing file. It writes auxiliary files
into `outputs/` under where it runs, under new names each iteration -- thousands in a long
run -- so every harness runs it in `outputs/slatex/`, which git ignores, with `inputs/`
linked into it and an `outputs/` of its own, keeping them apart from `ray`'s
(`workingDirectory` in `../lib/r7rs_protocol.js`). Its check accepts any result, as upstream's does: its time is
of real work, but an answer it gets wrong is not caught.

The manifest's `inMeans: false` keeps a program that measures nothing out of every mean;
no program has it now.

## Running

```
npm run benchmark:r7rs                  # this implementation, both tiers, by workload class
npm run benchmark:r7rs-implementations  # two of ours against Gambit (gsi, C, JS), Racket and plain JS
```

Both accept `--profile full` to include the `slow` entries — programs with no parameter
that can be reduced without changing what they measure — and `--target SECONDS` to change
the calibration target.

### The comparison's columns

`benchmarks/compare_r7rs.js` runs each program under columns, each a configuration of ours
or another Scheme (`../lib/r7rs_columns.js`), chosen with `--columns`:

- `default` — the interpreter with its libraries interpreted from source (`sjs-libsrc`), every
  definition compiled before the clock starts (`sjs-upfront`), Gambit, Racket and plain
  JavaScript, as this script has always run;
- `stock` — every configuration of ours a user can run, and every other Scheme there is:
  - `sjs-main`, `main`'s interpreter, from a copy of its tree that `../lib/main_snapshot.js`
    extracts once (`--main-src DIR` gives one instead);
  - `sjs-pure`, nothing of ours compiled, the library system's seed included;
  - `sjs-interp`, the system compiled and the program interpreted, as `node repl.js --no-compile`;
  - `sjs-tier`, the compiler tier as `node repl.js` runs it, its compiling timed with the program;
  - `sjs-upfront`;
  - `sjs-ahead`, the program built with `node repl.js --build` and run as one file;
  - Gambit's interpreter and compilers to C and JavaScript;
  - Racket CS in its three modes: machine code, `PLT_CS_JIT` and `PLT_CS_INTERP`;
  - Chez Scheme compiled and Petite Chez interpreting;
  - Chibi;
  - Guile compiled with `-O3` and interpreting;
  - Kawa, which compiles to JVM bytecode;
  - BiwaScheme and LIPS, Schemes written in JavaScript;
  - plain JavaScript;
- `all`, or names separated by commas.

A column whose Scheme is not installed is reported as not available, with the reason. LIPS
is not looked for on `PATH`: `--lips` names its `bin/lips.js`, or `R7RS_LIPS` does.

The other Schemes are given the programs as upstream's runner gives them, with upstream's
preludes and postludes, vendored in `src/`, and upstream's commands, but for these:

- **Chez Scheme 10 has no R7RS libraries.** Upstream ran it with its programs' imports
  against a directory of libraries on its author's machine, never published. So Chez is
  given upstream's wrapper for Petite Chez instead — R6RS, with an R7RS
  `define-record-type` and the few R7RS names the programs use, the programs' imports
  removed — run compiled, at upstream's `--optimize-level 2`. Its clock counts seconds as
  exact fractions made from nanoseconds, so it resolves a nanosecond whatever its
  `jiffies-per-second` of 1 says.
- **BiwaScheme and LIPS**, which upstream does not run, get preludes of ours, in
  `preludes/`: BiwaScheme's defines the clock and the two other names `common.scm` calls
  that BiwaScheme lacks, and nothing else; LIPS's only names it. Neither can read the input
  from standard input as the protocol does — BiwaScheme's `read` of a string port gives its
  first datum every time, and LIPS's of standard input gives the first and ends the
  program — so each is given its input as data, as a program built ahead of time is.
- **Guile** is compiled with upstream's `guild compile -O3`, to a file of its own, which is
  loaded; `guile-interp` runs the source with Guile's own compiling turned off.
- **Kawa** gets a prelude of ours, in `preludes/`, which only names it: upstream's wrapper for
  Kawa, if it has one, is not among the files vendored here. Otherwise it is given the program
  as upstream gives it, imports kept and input on standard input, and runs it with
  `kawa --full-tailcalls`, R7RS's proper tail calls. Without that, Kawa makes only a procedure's
  calls to itself into jumps: `cpstak` runs out of Java stack and `ray` gives a wrong answer.
  With it, Kawa 3.1.1 fails three programs of its own accord: `conform` and `parsing` are
  compiled to bytecode the JVM rejects, in either mode, and `compiler` stops on a
  `ClassCastException` that the default mode does not raise.
- **Racket** compiles each program when it loads it, in each mode, where upstream runs
  `raco make` first: the time inside the program is the same, and the mode then applies to
  the program.

Each cell is calibrated, from a column of about the same speed where there is one, then
measured again at the same count — five runs in all when one is under ten seconds, three
under a minute, one beyond — the columns taking turns, and reported as its median, marked
when its runs spread by more than 15% or its clock could not resolve them.

### What a comparison records

`--out FILE.jsonl` writes everything as it happens, a line of JSON each: a `session` record
(machine, versions, commits, each column's clock); a `build` record of each build; a `run`
record of **every run**, the calibrating ones too — its count, the total the program
printed, the time per iteration, how long its process took, the load average, the lines
the program printed its result with, and what failed — and a `cell` record of each cell's
samples and median. `--resume` measures only the cells the file lacks, and with `--again`
measures the programs `--only` names again, their new cells replacing the old;
`--report-only FILE` reports from it; `--markdown FILE` writes the report as Markdown.
Before each program it warns when the one-minute load average is above `--max-load`, by
default half the cores: one program runs at a time, and until then it has a core to itself.

```
node benchmarks/compare_r7rs.js --columns stock --profile full --out results.jsonl --markdown results.md
```

The older `--tiers` and `--ours` still work with the default columns: `--tiers` narrows ours
to `interpreter` or `compiled`, and `--ours` takes their figures from a saved
`benchmark:r7rs` run instead of measuring them.

### Gambit's compiler

`gsc` builds each program twice, with upstream's `GambitC-prelude.scm` declarations, and
the harness runs each build at every calibrated count:

- **to C**, a native executable;
- **to JavaScript** (`-target js`), one self-contained file run by the same Node as
  scheme-js-4. Same engine, same target language: the reference closest to our compiler.
  It needs nothing beyond Gambit and Node. (Gambit 4.9.5 has no WebAssembly target —
  `gsc -target wasm` reports the module unavailable.)

The C build needs the C compiler Gambit was configured with, and a Homebrew Gambit names a
versioned GCC — `gsc -exe` fails with `gcc-13: command not found` once Homebrew's GCC has
moved on. The comparison sees to that itself: when the configured compiler is missing, it
puts a link under that name to the newest `gcc-NN` installed ahead on the `PATH` of `gsc`,
and nothing else, and on macOS gives `gsc` the Command Line Tools as its developer
directory, since the selected Xcode may lack its compiler. Passing `-cc` to `gsc` instead
is not a substitute, since it also drops every C flag Gambit was configured with. The
harness also passes the define that lets code from a newer compiler load into the older
runtime; see `GSC_C_OPTIONS` in `../lib/r7rs_columns.js`. If a trial build still fails,
Gambit compiled to C is reported as not available, with the reason, and the comparison
runs without it.
