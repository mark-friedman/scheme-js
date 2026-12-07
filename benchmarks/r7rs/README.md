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
*The comparison's columns*, below, says otherwise. This implementation is given each program
as one closed program, as a user runs one, in every configuration of ours but `main`'s
interpreter (`benchmarks/lib/r7rs_harness.js`, `assembleAhead` in
`benchmarks/lib/r7rs_protocol.js`):

- Its own `(import ...)` form first, so that it is closed: since 2026-10-15 the compiler takes
  what a closed program imports for the primitives it holds, which it cannot in an open one
  (`docs/compiler_design.md`, *What a unit may assume*). Until then the import form was
  removed and the standard libraries imported at the top level instead, so that every program
  ran open, and every figure before 2026-10-15 is of open programs. The libraries are in a
  library registry of each run's own (`withBenchmarkInterpreter` in `benchmarks/lib/harness.js`):
  read from their source and interpreted where nothing is to be compiled, restored from the
  tables the bundle ships otherwise.
- Then its input, as a quoted list, and a `read` that, called with no argument, takes the
  next datum of it rather than reading standard input, which has no meaning in a browser. A
  call *with* a port still reads from that port — `dynamic`, `read0`, `read1` and `sum1`
  open their own data files, and an earlier shim that ignored the argument made all four
  return wrong answers rather than fail. These are defined inside the program, after its
  imports, the `read` over the one it imported, so that the program sees them. The tier may
  compile them with the program; they run a few times a run, before its clock starts.
- `main`'s interpreter, which has no closed programs, is still given the program with its
  import form removed and the harness's definitions in a prelude.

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

## This implementation's compiler, as a program

`sjscompiler` is ours, not upstream's: this implementation's compiler, which is Scheme,
compiling to JavaScript the 62 procedures of its own lowering pass. Every Scheme that runs it
runs the same compiler on the same input, so set beside each other they say how much of what
the compiler costs here is the compiler and how much is the Scheme running it. Where the
compiler uses weak tables the program costs more than the compiler does: here a weak table is an
association list searched with `assq`, where the compiler has a `WeakMap`, so a change adding
lookups in one is judged on the compiler's own builds (R175 in `docs/compiler_findings.md`).
`sjscompiler/make.scm` makes it from `src/compiler/`, and is run again whenever the compiler
changes (`npm run build:sjscompiler`; `tests/unit/sjscompiler_tests.js` fails until it is):

- `src/sjscompiler.scm`, the program: the passes that turn a lambda into JavaScript, each
  file as it is but for its record types, which come first, since Guile's SRFI 9 makes a
  record's procedures macros that code above the definition cannot use; between stand-ins
  for what the passes take from the JavaScript host (`sjscompiler/host.scm`) and the
  benchmark around them (`sjscompiler/driver.scm`).
- `inputs/sjscompiler.data`, the corpus, as the expander gives it, and
  `inputs/sjscompiler.input`, with what compiling it must give. That is Scheme-JS's own
  compiler's answer, not Gambit's as for the manifest's replacement sizes, since the
  program is that compiler; Gambit, Racket, Chez, Chibi, Guile and Kawa give the same.
- `glue/sjscompiler/<scheme>.scm`: what each Scheme needs to run it that R7RS-small lacks.

The program's check reads the generated JavaScript as R7RS leaves it alike everywhere:
without digits, in lower case and in any order, since the compiler numbers temporaries in
the order a call's arguments are evaluated, which R7RS leaves to the implementation, and
writes base 16 in names, whose digits' case it leaves too (`digest` in
`sjscompiler/driver.scm`).

### Glue

The compiler calls 26 procedures of SRFIs 1, 151 and 152. Each Scheme gives them from its
own implementation of those SRFIs, or of SRFI 13, 60 or 130 where they have the same
procedure, with an adapter where only a name or an argument's place differs; where it has
none that works, from Scheme-JS's, which are portable Scheme; and where that is not
portable -- Scheme-JS's bitwise operations are JavaScript primitives -- from SRFI 151's
reference implementation. `make.scm` says which for each Scheme, and why. The harness
inserts a Scheme's glue after the program's import declaration (`programGlue` in
`../lib/r7rs_protocol.js`); each column names its Scheme. Chez gets a prelude of its own
for the program (`glue/sjscompiler/chez-prelude.scm`), since upstream's takes no record
field without a modifier.

The reference implementation is other people's code and is not kept here:
`references.json` pins it, `node benchmarks/r7rs/fetch_references.js` fetches it into
`downloads/`, which git ignores, and a glue file names the lines it copies with
`;;@reference`. LIPS's, `main`'s and Hoot's glue need it.

What it found, 2026-10-14:

- **Every Scheme runs it but three.** `main`'s interpreter writes a record's field names
  into a JavaScript class as they are, which a field like `calls-unknown?` breaks;
  BiwaScheme's `define-record-type` refuses R7RS's form; LIPS's reads a field named
  `self` as a property.
- **Some Schemes' own SRFI procedures could not serve.** Racket's SRFI 1 takes Racket's
  immutable pairs, and its R7RS's pairs are mutable. Chibi's SRFI 130 `string-every`
  answers `#f` whenever it is given a start, and Kawa's `string-contains-right` reads past
  the start of a string shorter than what it looks for. A program Gambit compiles to C, as
  the harness builds it, stops before it starts when it imports Gambit's SRFI 1.
- **The compiler was not quite R7RS.** Two of its record types had the names of
  procedures, which R7RS forbids and Scheme-JS took as the second replacing the first; they
  are `<original-scopes>` and `<loop-target>` now. Upstream's Chez prelude asks `exact?`
  whether a symbol is exact, in its `exact-integer?`, which R6RS refuses.

## The modern programs

Five more programs are ours too, the manifest's `suite: 'modern'`: written for this
implementation (`../modern/`, which `../run_modern.js` runs on Scheme-JS alone) in the
idioms R7RS and its SRFIs added, which upstream's programs, written before them, do not use.
They are here in the suite's form -- each reads its size and expected answer from
`inputs/<program>.input` and hands its work to `run-r7rs-benchmark` -- so that every Scheme
can run them, and a comparison reports them apart from the canonical programs and with them.

| program | class | what it uses |
|---|---|---|
| `modular-adt` | call | records with `case-lambda` constructors, SRFI 133's `vector-unfold` and `vector-fold` |
| `values-pipeline` | fixnum | `let-values`, `let*-values`, `define-values`, `floor/`, `truncate/`, `letrec*` |
| `lazy-streams` | call | `(scheme lazy)`'s `delay`, `delay-force` and `force`, iterated in constant space |
| `hash-text` | string | SRFI 125's tables under SRFI 128's comparators, SRFI 152's strings |
| `symbolic-rewriter` | list | SRFI 241's `match`, SRFI 2's `and-let*`, SRFI 26's `cut`, `guard`, `parameterize` |

`modular-adt`'s three libraries (`../modern/libs/`) are its own definitions here, since no two
Schemes are told where to find a program's own libraries the same way. Each expected answer
is Gambit's, as for the manifest's replacement sizes, and Scheme-JS gives the same.

### Their glue

What R7RS-small lacks each Scheme gives in `glue/<program>/<scheme>.scm`: its own library of
the SRFI where it has one -- Chibi's SRFI 125, 128 and 133, Guile's and Kawa's SRFI 2 and 26
-- or of another with the same procedure, as SRFI 13's and 130's `string-contains`;
otherwise Scheme-JS's, copied from `src/extras/scheme/` where that is portable Scheme; and
otherwise code written for the glue, which each file marks. The hash tables are each Scheme's
own -- Gambit's tables, Racket's, R6RS's hashtables, Hoot's, SRFI 69's -- behind the three
SRFI 125 procedures the program calls; `main` and LIPS, which have none, get a small one
written here. `match` is Scheme-JS's own expander, the procedure its explicit-renaming macro
calls, called from whatever procedural macro each Scheme has -- a `syntax-case` transformer,
`define-macro`, or Chibi's explicit renaming -- so that every Scheme runs the same expansion of
each `match`. Chez gets a prelude of its own for the five (`glue/<program>/chez-prelude.scm`,
the same for each), giving it R7RS's records, `error`, `floor/`, `truncate/` and promises, which
an R6RS Scheme has not. Unlike `sjscompiler`'s, this glue is not generated by a script kept
here: it was written once, for these programs, and each file says where each piece came from.

Making them run found what each Scheme's documentation does not say, which the glue works
around and its header records:

- Gambit's interpreter cannot import its own SRFI libraries from a program (each stops with
  "define-library form expected"), and its `syntax-rules` refuses a pattern after an ellipsis
  and does not rename a definition a template introduces.
- Kawa's evaluation of a macro's transformer returns its own code, not the value, for a `cond`
  clause whose test is an `and`; the copy of `match`'s expander in its glue has its `and`s
  written as the `if`s they mean.
- LIPS's reader takes `'>` as syntax of its own, so `'>=` reads as `'>` and `=`.
- Hoot's `(scheme base)` has no `syntax-case`, which is in `(hoot syntax)`, and its SRFI 13's
  `string-hash` and `string-contains` are syntax that cannot be compiled.
- Guile's default environment has no `guard`; its `(scheme base)` has.

What no glue gives is a gap, which a comparison reports: BiwaScheme's `define-record-type` is
R6RS's (`modular-adt`), its `syntax-rules` does not put a pattern variable into a `lambda` in a
template (`values-pipeline`), and its `guard` fails (`symbolic-rewriter`); `main`'s `guard`
refuses a clause whose test is `#t` (`symbolic-rewriter`).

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
  - Hoot, which compiles to WebAssembly, run on the same Node (below);
  - BiwaScheme and LIPS, Schemes written in JavaScript;
  - plain JavaScript: each program that has one translated faithfully, the same algorithm on the
    same data (`plain_js/README.md` gives the rules and says which programs have none);
- `engines` — every Scheme on JavaScript on each of three engines (below);
- `all`, or names separated by commas.

A column whose Scheme is not installed is reported as not available, with the reason. LIPS
is the `lips` on `PATH`, unless `--lips` or `R7RS_LIPS` names another `bin/lips.js`.

### Other JavaScript engines

Every other figure here is V8's, and much of the compiler's work has followed what V8
rewards. The `engines` columns (`../lib/r7rs_shell_columns.js`) run each Scheme on
JavaScript on V8 under Node, on SpiderMonkey and on JavaScriptCore — the engines of Chrome,
Firefox and Safari — to say which gains are V8's alone, and how this implementation stands
among the other Schemes on JavaScript where V8's choices do not apply. A column is a Scheme
and an engine, `<scheme>-<engine>`: `sjs-interp`, `sjs-tier` and `sjs-ahead` of ours,
`gambit-js`, `hoot`, `biwascheme`, `lips` and `plain-js`, each on `node`, `sm` and `jsc`. The
report has a group for each engine, ours beside the others on it. Each engine column runs the
programs its stock column runs, the ones that open files included.

The two shells are installed by [jsvu](https://github.com/GoogleChromeLabs/jsvu), from each
engine's own builds, under `~/.jsvu`:

```
npx jsvu@3.0.6 --os=mac64arm --engines=spidermonkey,javascriptcore
```

or `R7RS_SPIDERMONKEY` and `R7RS_JSC` name other shells: macOS's own, Safari's engine, is
`/System/Library/Frameworks/JavaScriptCore.framework/Versions/A/Helpers/jsc`. Each session
record keeps the shells' versions and jsvu's record of what it installed.

A shell has no Node — no `process`, no `fs`, no standard input as a stream — so a run is a
list of scripts the shell runs in turn: `../lib/js_shell_host.js`, what a shell lacks of the
host the programs expect, files after Node's `fs` among it; one the harness writes, giving
the program its count, its input or its file as JavaScript globals, and the host the Scheme
looks for; then the program. The `node` columns run the same scripts under Node, so that a
Scheme's figures on the three engines come from one way of running it. They are not the
stock columns' figures, and differ from them in these ways:

- **Ours** run from the source tree. `sjs-interp` and `sjs-tier` go through
  `../lib/r7rs_shell_driver.mjs` and `runProgramBody`, the code `sjs-interp` and `sjs-tier`
  run under Node (`../lib/r7rs_program_run.js`). `sjs-ahead` is built once for the three
  engines, its count read from the global `R7RS_COUNT` rather than the environment.
- **Gambit's JavaScript runtime** knows only Node and the browser, and takes Node's path
  wherever there is no `window`. On every engine it runs as Node: in a shell, the host file
  gives it a `process` and a `require` with the little of Node's `fs`, `os`, `buffer`, `vm` and
  `child_process` it asks for, and its standard input is the program's input. Its program is
  upstream's, unchanged, built once, with the SRFIs it imports linked in, so that it never
  looks for a library in `/usr/local/Gambit`, where its runtime would, nor in a shell's files.
  Each is linked as the installation compiled it to JavaScript
  (`lib/srfi/13/13@gambit409008@js/13.js`), not compiled again from its `.sld`: SRFI 13
  compiled from its `.sld` by `gsc` 4.9.5 or 4.9.8 fails in every procedure that takes
  optional start and end arguments, `string-every` among them.
- **Hoot** is built once for the three engines, as the stock column builds it, and run by
  `../lib/r7rs_hoot_driver.mjs` through Hoot's runtime, which takes its Node path on every
  engine: in a shell, the host file makes a `process` that names Node and gives its `fs`.
- **BiwaScheme and LIPS** run from their ES module builds (`../lib/r7rs_shell_embedded.mjs`),
  as their command-line programs run a file, each given the little of a browser it reads as it
  loads. Under Node, LIPS takes its Node path whatever it is given; in a shell, its browser
  path.
- **Files.** The seven programs that open files (`read1`, `parsing`, `dynamic`, `ray`,
  `slatex`, `sjscompiler`, `compiler`) open them through Node's `fs` under Node and, in a
  shell, through the host file's, made of the shell's own whole-file reads and writes. Ours
  and Hoot reach it by a `process` that names Node, which their runtimes check for; Gambit
  and LIPS are handed it. A file is written whole when it is closed, and a deleted one only
  marked gone, since neither shell can delete a file. BiwaScheme has no file ports anywhere.

The run, which takes some hours, most of them LIPS's, as a stocktake's do:

```
caffeinate -i node benchmarks/compare_r7rs.js --columns engines --profile full \
  --out benchmarks/results/engines-<date>.jsonl --markdown benchmarks/results/engines-<date>.md
```

The standalone chart page and the dashboard are drawn for the stock columns, and show
nothing of an engines run: its report is the markdown.

### In the browsers

Few users will run SpiderMonkey's or JavaScriptCore's shell; many will run Firefox and Safari.
The `browsers` columns (`../lib/r7rs_browser_columns.js`) run the Schemes of the engines
columns, but BiwaScheme and LIPS, in Chrome, Firefox and Safari: `sjs-interp`, `sjs-tier`,
`sjs-ahead`, `gambit-js`, `hoot` and `plain-js`, each `-chrome`, `-firefox` and `-safari`. A
browser is its engine and more — another build of it, a page's main-thread stack, heap
limits of its own — so the first question is whether a browser follows its engine's shell:
`--columns browser-calibration` runs each browser column beside the same Scheme on the
shell of its engine (Chrome beside Node, Firefox beside SpiderMonkey's shell, Safari beside
JavaScriptCore's), program by program, and the report sets each browser against its shell,
and Firefox and Safari against Chrome, by class.

A run in a browser is the run a shell is given, unchanged: the same list of scripts, run in
turn in one global, in a page of its own. `../lib/r7rs_browser_page.js` gives the page what
a shell has and the host file builds on — `print`, `readFile` (a synchronous request to the
server, a relative name the run's directory's), `writeFile` (kept in the page), `quit` and
`load` — and decides when the run has ended, which a shell's process says by exiting: at
`quit`, when the host's output is flushed, or once the scripts have loaded, soon after the
run prints its result line, an error, or anything at all. It then posts what the run printed.
`../lib/r7rs_browser_server.js` serves it, on the loopback address only, each file at its own
absolute path under the source tree, the system's temporary directory and Hoot's tree, every
response cross-origin isolating the page — Firefox and Safari coarsen `performance.now()` to
a millisecond otherwise — and caching nothing. A run is refused, its time not taken, if its
page was not isolated, or was hidden at any moment of the run — a window in front of it, a
locked screen — when a browser slows its timers and macOS may lower its priority
(`pageVerdict`). Gambit's runtime and Hoot's take a page for a browser's program, which reads no
input and writes to the console, and are told otherwise as they are served, at the one test
each makes; a Hoot whose runtime no longer has that test is refused rather than served.
`../lib/r7rs_browser_service.js` runs on a thread of its own: it opens each run in a fresh
page — a browser context of its own in Chrome and Firefox, sharing nothing with the run
before it, a window of its own in Safari — waits for its result, and closes it, starting the
browser again if a page busy past its budget will not close. The comparison waits for it as
for a shell's process.

The browsers are the ones installed in `/Applications`, or `R7RS_CHROME` and
`R7RS_FIREFOX` name others: what users run, at their own settings, not builds for testing.
Chrome is started as a user starts it, with a profile of its own and nothing else, and told
over its DevTools protocol to open each page, with nothing attached to the page
(`../lib/r7rs_chrome.js`): Puppeteer enables the protocol's `Runtime` domain on every page it
opens, which makes every JavaScript throw of anything but an `Error` cost more, and timed
continuations built ahead of time at 3.3 times their real cost. Firefox is driven by
Puppeteer, over WebDriver BiDi. Both run headless, so that no page is ever hidden behind a
window. That headless times as the windowed browsers
users see is measured, not assumed: `chrome-headed` and `firefox-headed` run each Scheme with
its windows on one program of each class (`HEADED_PROGRAMS`), and the report sets each beside
the same browser headless. Their windows open and close as they run; leave them be, and keep
the screen unlocked: a page hidden as it runs is refused. Headed Chrome is started through
LaunchServices (`open -n -a`), which puts it in front. Safari has no headless mode; it is driven by `safaridriver`, which it
ships, and its remote automation must be enabled once: in Safari's settings, Advanced,
"Show features for web developers", then Developer, "Allow remote automation"; then
`safaridriver --enable`, which asks for an administrator's password. Its automation window
must stay in front for the whole run. The session record keeps each browser's version.

The run: the programs of `BROWSER_PROGRAMS` (`--only browsers`), two or more of each class and
the ones the engines run singled out; the report sets each browser against its engine's shell,
Firefox and Safari against Chrome, and the headed browsers against headless. Quit your own Chrome, Firefox and Safari first, since
the browsers are started apart from them and would share the machine with them:

```
caffeinate -dis node benchmarks/compare_r7rs.js --columns browser-calibration --only browsers \
  --profile full --out benchmarks/results/browsers-<date>.jsonl --markdown benchmarks/results/browsers-<date>.md
```

### Hoot

[Hoot](https://spritely.institute/hoot/), Spritely's compiler of Guile Scheme to
WebAssembly, is the `hoot` column: the Scheme on WebAssembly beside the Schemes on
JavaScript, on the same engines. It compiles a program with `guild compile-wasm`, at its
default optimization, to a module run by its JavaScript runtime, `reflect.js` (here by
`../lib/r7rs_hoot_driver.mjs`). Upstream's runner has no Hoot, so its prelude is ours,
`preludes/Hoot-prelude.scm`, and goes after the program's import declaration: Hoot takes a
program only if it begins with its one import declaration, which is also why
`sjscompiler`'s glue for Hoot has its imports joined to the program's (`mergeGlueImports`
in `../lib/r7rs_protocol.js`). Node 24 runs Hoot's code only with
`--experimental-wasm-exnref`, for WebAssembly's exception references; SpiderMonkey and
JavaScriptCore run it as they are.

Hoot 0.10.0 gives a wrong answer for two of SRFI 60's procedures, which `sjscompiler`'s
glue for it therefore takes from SRFI 151's reference implementation: its `bit-set?`
answers the bit's value rather than a boolean, so 0, which is true, for a clear bit; and its
`bitwise-and` of a bignum and a negative fixnum answers 0 (`(bitwise-and (expt 2 48) -1)`).
`read0` fails Hoot's reader on some of its test strings and then runs past its budget.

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
  It needs nothing beyond Gambit and Node. Each SRFI the program imports is linked in as
  Gambit's installation built it to JavaScript, as on the other engines (below), rather than
  loaded as the program runs from `/usr/local/Gambit`, which may hold another version of
  Gambit. (Gambit 4.9.5 has no WebAssembly target — `gsc -target wasm` reports the module
  unavailable.)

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
