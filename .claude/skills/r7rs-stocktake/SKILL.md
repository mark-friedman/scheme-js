---
name: r7rs-stocktake
description: Re-run scheme-js-4's benchmark stocktake -- the canonical R7RS suite (51 programs, and Scheme-JS's own compiler as a 52nd, `sjscompiler`) and the five modern programs written in R7RS's newer idioms (records, case-lambda, multiple values, promises, hash tables, match) under every Scheme-JS configuration (main's interpreter, nothing compiled, interpreted, the compiler tier, compiled up front, built ahead of time) and every other Scheme installed (Gambit, Racket CS's three modes, Chez and Petite, Chibi, Guile, Kawa, Hoot on WebAssembly, BiwaScheme, LIPS, plain JavaScript) -- and produce its records, report (canonical, modern and both together), standalone chart page, results-document section, CHANGES entry and, if wanted, the dashboard. Use it whenever the user wants new or refreshed cross-implementation benchmark numbers, to "take stock" again, to compare Scheme-JS with Gambit or Racket after compiler work, to regenerate or update the benchmark charts, page or dashboard, or to add a Scheme, a configuration or a program to that comparison -- even when they don't say "stocktake".
---

# The R7RS stocktake

A stocktake measures every program of `benchmarks/r7rs/` under every column of
`benchmarks/lib/r7rs_columns.js` with `benchmarks/compare_r7rs.js --columns stock`, keeps every
run, and turns the result into:

| output | where | made by |
|---|---|---|
| every run, build and cell, as JSON lines | `benchmarks/results/stock-<date>.jsonl` | `compare_r7rs.js --out` |
| the report: setup, coverage, groups, progression, Scheme-JS over time, every program | `benchmarks/results/stock-<date>.md` | `compare_r7rs.js --markdown --history` |
| the stocktake's line in the index of every stocktake | `benchmarks/results/stocktakes.json` | you |
| a standalone page of charts | `benchmarks/results/stock-<date>.html` | `scripts/export_datasets.mjs` + `scripts/build_page.mjs` |
| a dated section, tables and findings | top of `docs/r7rs_benchmark_results.md` | you, from the report |
| an entry | end of `CHANGES.md` (append-only) | you |
| what the run found for the compiler | `docs/compiler_plan.md`, a row and a dated note | you |
| optionally, the dashboard | a claude.ai Artifact of the Dashboard type | `references/dashboard.md` |

The programs are two suites, by the `suite` of each entry in `benchmarks/r7rs/manifest.js`:
the canonical ones, upstream's, and the modern ones (`suite: 'modern'`), written for Scheme-JS in
the idioms R7RS added (`benchmarks/r7rs/README.md`, "The modern programs"). The report gives the
group tables and the progression for each suite, then for both together, and its every-program
table in two parts; the page has a chip to choose among the three. A modern program needs glue for
most Schemes, since what it exercises is mostly what R7RS-small leaves to SRFIs; a Scheme that
cannot run one is a gap the coverage section reports, not a fault to work around.

The first stocktake, 2026-10-12, is the model for all of these: its files are in
`benchmarks/results/`, its section is the first one in `docs/r7rs_benchmark_results.md`, and its
CHANGES entry is "Taking stock". Read them before writing the new ones, so the numbers can be set
beside each other and the reader sees what changed.

## Before running

1. **Tables current.** The harness refuses to time a library whose prebuilt table is stale, rather
   than measure a configuration no user runs, so a run that starts is timing current tables. If it
   refuses, `npm run prebuild` regenerates them. That rewrites committed files, so in a checkout
   other work shares, tell the user before running it, and commit what it changes (step 2).
2. **`sjscompiler` current.** One program of the suite is the compiler itself, made from
   `src/compiler/` (`benchmarks/r7rs/README.md`, "This implementation's compiler, as a
   program"). After any change to the compiler, `npm run build:sjscompiler`, or every Scheme
   runs the old compiler and Scheme-JS's answer differs from the one it checks against.
   `node benchmarks/r7rs/fetch_references.js` first, once: LIPS's and `main`'s glue for it
   copy SRFI 151's reference implementation, which is fetched, not kept.
3. **Commit first.** Each session record names `git rev-parse HEAD`, so commit any change to the
   harness or the compiler before the run, or the records will name the wrong code.
4. **What is installed.** `node benchmarks/compare_r7rs.js --columns stock --probe`
   lists each column as available, with its clock, or why not. `references/installing.md` says how
   each one was installed and what each needs. Installing anything is a download: name the
   package, its source and its size, and wait for the user's yes for each. LIPS is the `lips` on
   `PATH`, installed globally, unless `--lips` names another `bin/lips.js`.
5. **The machine.** Five hours or so, during which anything else CPU-heavy on the machine skews
   the figures. Tell the user how long, and ask them to leave the machine as quiet as they can.
   Don't run tests, builds or other benchmarks yourself meanwhile.

## Running

Run it in the background, under `caffeinate` so the machine does not sleep, with its console log
in the scratchpad:

```
caffeinate -i node benchmarks/compare_r7rs.js --columns stock --profile full \
  --out benchmarks/results/stock-<date>.jsonl --markdown benchmarks/results/stock-<date>.md \
  > <scratchpad>/stock.log 2>&1
```

Start a second background command that logs the load average, swap and largest process every 30
seconds while the comparison runs (`references/reading-results.md` has it): when a cell looks
wrong afterwards, that log says whether the machine was the cause.

If the run stops partway, the same command with `--resume` measures only the cells the file lacks.

## Checking the run

Before writing anything up, read `references/reading-results.md` and work through its checks. The
first stocktake needed three rounds of re-measuring:
- a build that timed out left its compiler running in the background;
- two load spikes from elsewhere on the machine;
- a check of the harness's own that fired falsely.

The checks:
- **Load per program.** Every `run` record has the load average when it finished. Programs whose
  runs saw load well above the machine's quiet level are measured again with
  `--resume --again --only a,b,c` into the same file. The later cells replace the earlier in every
  report, and the earlier runs stay in the file as raw data.
- **Cells with a time and an error**, or that fail where the last stocktake ran them: a harness
  fault, or a regression, to understand before reporting.
- **Builds that failed** (`no build`): report them with the reason, rather than retrying an
  unbounded build.

Then add the stocktake to `benchmarks/results/stocktakes.json`: its date, as its files are named,
and its records files, any program measured on its own for it included. And

```
node benchmarks/compare_r7rs.js --report-only <records> --history benchmarks/results/stocktakes.json \
  --markdown <report>
```

rewrites the report from the final records, with **Scheme-JS over time**: each configuration of
ours against Chez, class by class, at every stocktake the index names. Chez is the base because it
has been the same version in every stocktake (`HISTORY_BASE` in `benchmarks/lib/r7rs_compare.js`
says why); if a stocktake ever has another, the section says so, and a step there may be Chez's,
not ours. Each step between two stocktakes is measured over the programs both have, so a program
joining, or measured wrongly once, moves no line.

## Producing the page

From the repository's root:

```
node .claude/skills/r7rs-stocktake/scripts/export_datasets.mjs benchmarks/results/stock-<date>.jsonl <scratchpad>/stock-data \
  --history benchmarks/results/stocktakes.json
node .claude/skills/r7rs-stocktake/scripts/build_page.mjs <scratchpad>/stock-data benchmarks/results/stock-<date>.html
node .claude/skills/r7rs-stocktake/scripts/check_page.mjs benchmarks/results/stock-<date>.html <scratchpad>/stock-page
```

The export writes the four data files the charts read: `times.csv`, `outcomes.csv`, `columns.csv`
and `setup.json`; with `--history`, a fifth, `history.csv`, the points of the report's Scheme-JS
over time, which the page draws as two charts per class, the interpreters and the compiled
configurations each on its own scale. Without it the page leaves that card out. It takes several records files before the output directory, read as one: a
program measured on its own afterwards joins the stocktake's page without its records being copied
into the stocktake's file, as `sjscompiler-2026-10-14.jsonl` joined `stock-2026-10-12.jsonl`. The machine's description comes from the session records. Records from before
2026-10-14 name only the processor and its cores, so for those, describe it in full with
`--machine`; for the 2026-10-12 records, `--machine "Apple M1 Pro, 10 cores, 16 GB, macOS"`. The build embeds them in the page. The check loads the page in headless Chrome,
fails on any console error or an empty chart, the charts over time included, and saves light and
dark screenshots. Look at the
screenshots: a check that passes says the charts drew, not that they read well.

The charts are `assets/page.html`, the same page the dashboard runs, so a change to them is made
once, there. `assets/shell.html` is what lets it stand alone: its colours for light and dark, d3
from cdnjs, and a stand-in for the dashboard's `dash` interface. The stand-in gives a blank cell
as null, as the dashboard does, so a page that works in one works in the other.

## Writing it up

- **`docs/r7rs_benchmark_results.md`**: a new dated section at the top, above the older ones,
  which are left as they are: earlier figures are history. Follow the 2026-10-12 section's
  structure:
  1. what ran, and where;
  2. the columns;
  3. the progression;
  4. one table per group;
  5. what else it showed;
  6. coverage;
  7. caveats.

  Take every number from the report, and say what moved since the last stocktake.
- **`CHANGES.md`**: an entry at the end, never an edit above it.
- **`docs/compiler_plan.md`**: a finding that is compiler work gets a row and a dated note, with
  its numbers as evidence. One that is not, such as a library procedure's algorithm, goes in the
  results section and to the user.
- **Never blend suites without saying so.** Each suite's tables come first; the combined ones say
  they are combined.
- **Never blend classes.** The suite reports each workload class separately, because one number
  over all of them is how the project's early microbenchmarks misled it. Keep that in every table
  and sentence.
- **Commit** the records, report, page and documents together, with the project's attribution
  line, and tell the user the commit.

## The dashboard

Offer it, and build it only on a yes. Ask whether to update the existing dashboard or make a new
one, since an update replaces what anyone with the link sees. `references/dashboard.md` has the
steps, and what the first one taught.

## Changing the comparison

- **A new Scheme or configuration:** a column in `benchmarks/lib/r7rs_columns.js`, with its group
  in `GROUPS`. Its upstream prelude goes vendored in `benchmarks/r7rs/src/`. A prelude of ours, for
  a Scheme without one of upstream's here, goes in `benchmarks/r7rs/preludes/`. A column given its
  input as data names it as `prelude`, as BiwaScheme's and LIPS's do. One otherwise run as
  upstream assembles a program names it as `wrapper: { ownPrelude }`, as Kawa's does. Then:
  - add it to the `stock` set in `compare_r7rs.js`;
  - add it to `COLUMN_META` in `scripts/export_datasets.mjs`;
  - add it to `sxShort` in `assets/page.html`;
  - add it to the README's list in `benchmarks/r7rs/README.md`.
- **A new program:** an entry in `benchmarks/r7rs/manifest.js`. A program that writes many files
  sets `writesFiles`. One that needs what R7RS-small lacks has glue for each Scheme,
  `benchmarks/r7rs/glue/<program>/<scheme>.scm`, inserted after its import declaration, the
  column naming its Scheme (`scheme`); `sjscompiler`'s are made by its `make.scm`, which
  says where each procedure comes from: the Scheme's own SRFI libraries, else Scheme-JS's
  portable ones, else a reference implementation.
- **A new Scheme**, for `sjscompiler`: an entry in `schemes` in
  `benchmarks/r7rs/sjscompiler/make.scm`, saying what it has built in and what its glue
  imports, then `npm run build:sjscompiler`; `tests/unit/sjscompiler_tests.js` fails for a
  column with no glue.
- **Tests:** a change to the harness keeps `tests/unit/r7rs_protocol_tests.js` and
  `r7rs_compare_tests.js` passing, with the full Node and browser suites as for any change.
