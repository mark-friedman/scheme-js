# Library procedures inlined at their call sites, a ceiling (172), 2026-11-30

What an inliner of the compiler's own would gain by placing the standard library's higher-order
procedures and list searches at their call sites, as Chez's source-level inliner and the flow-directed
inliners of the literature do: `map` and `for-each`, SRFI 1's `fold`, `reduce`, `filter`, `remove`,
`any`, `every`, `map-in-order`, `append-map`, `filter-map` and `find`, and `assq`, `assv`, `assoc`,
`memq`, `memv` and `member`. Measured as a ceiling first, as 138 and 139 were
(`benchmarks/results/ceilings-138-139-2026-10-18/`).

## The prototype

`inline.patch` applies to commit `3d558ff`. Not a pass of the compiler's but macros over each program's
own text, so that one compiler compiles every variant: `benchmarks/r7rs/inline_ceiling.scm` defines,
for each name, a macro that turns a call into the library procedure's own loop, placed at the call.
Where the procedure argument is a `lambda` written at the call, its body goes in the loop, bound to the
element, with no closure made and no call. Any other procedure argument is evaluated once, into a
variable, and called. Each call site gets a loop of its own.

The loops keep the library's checks and the order in which it calls the procedure; the test that a
`lambda` written at the call is a procedure is left out, as an inliner would leave it out. What would
raise an error is handed to the library procedure, imported as `%lib-<name>`, which raises it, and a
search longer than 32 pairs hands the rest to the library procedure, which checks that it is a list,
as `search-list` in `src/core/scheme/list.scm` does. A call with other arguments than these, such as
`map` over two lists, calls the library procedure.

`inlineCeiling` in `benchmarks/lib/r7rs_protocol.js` adds the macros when `SJS_CEILING` names a set,
for each name the program imports and defines no procedure of itself, after the import declarations
and the glue: `all`, `ho` (the higher-order procedures), `search` (the searches), and `hocopy`, the
higher-order loops copied to each call site but a `lambda` written there still made as a closure and
called, to tell what the copy gains from what placing the body gains. The expander lets a program still
pass the name as a value, `(apply map list rows)`, which reaches the library procedure.

Only the program's call sites: calls inside the libraries, the reader's or SRFI 1's own, are left as
they are, and `map`'s loop is still a procedure of its own that recurses through the call protocol,
made as a closure at each call of `map`.

## Method

`run.mjs` builds each program ahead of time once per variant in the patched copy, then times every
variant at one count, the program's per-iteration time in the stocktake of 2026-11-29 scaled to two
seconds, so that each variant holds the same share of its first iterations; round by round, the variants
of a program one after another, their order rotated each round, five rounds. Each run is
`node PROGRAM.mjs` with `R7RS_COUNT` set, as the stocktake's `sjs-ahead` column runs a program, and
its time the harness's own, which it prints only for a right answer: every run answered rightly.
`summarize.mjs` gives the median of each and the speed-up over no switch, no switch's median over the
variant's. On mains power, kept awake, load 2.3-4.5, another session working beside both runs.

    git archive 3d558ff | tar -x -C <copy>
    ln -s "$PWD/node_modules" <copy>/node_modules
    (cd <copy> && git apply <this-dir>/inline.patch)
    (cd <copy> && node <this-dir>/run.mjs <copy> <work-dir> all-ho-search.jsonl 5 2)
    (cd <copy> && INLINE_PROGRAMS=deriv,sjscompiler,peval,lattice,conform,compiler,fib \
       INLINE_VARIANTS=base,ho,hocopy node <this-dir>/run.mjs <copy> <work-dir> ho-hocopy.jsonl 5 2)

The programs are the nineteen whose own text calls one of the names, and `fib`, which calls none:
its four builds are the same byte for byte but for the path of their source, so what it shows is the
noise. It moved 1.02-1.05 in both runs, its runs spreading 1.06, so a single program's 5% is not
evidence here; the programs below that gained more have no run of the two variants in common.

## Everything, the higher-order procedures, the searches

`all-ho-search.jsonl`:

| program | count | ms an iteration, no switch | all | ho | search | spread, no switch |
|---|---|---|---|---|---|---|
| browse | 770 | 2.62 | 1.04x | 1.00x | 1.04x | 1.01 |
| compiler | 257 | 4.87 | 1.03x | 1.02x | 1.02x | 1.07 |
| conform | 109 | 17.7 | 1.04x | 1.00x | 1.04x | 1.02 |
| deriv | 2882170 | 0.000682 | 1.18x | 1.18x | 1.00x | 1.03 |
| dynamic | 61 | 28.4 | 0.98x | 0.98x | 1.00x | 1.01 |
| earley | 257 | 7.16 | 0.99x | 1.00x | 1.00x | 1.02 |
| graphs | 825 | 2.37 | 1.01x | 1.01x | 1.01x | 1.01 |
| lattice | 49194 | 0.0407 | 1.08x | 1.05x | 1.03x | 1.02 |
| matrix | 1019 | 1.89 | 1.01x | 1.01x | 1.00x | 1.03 |
| mazefun | 3704 | 0.528 | 1.00x | 1.00x | 1.00x | 1.02 |
| nboyer | 13 | 146 | 1.04x | 1.00x | 1.03x | 1.01 |
| nucleic | 32 | 60.0 | 1.00x | 1.00x | 1.00x | 1.03 |
| parsing | 123 | 4.46 | 1.00x | 1.00x | 1.00x | 1.01 |
| peval | 466 | 3.99 | 1.12x | 1.09x | 1.02x | 1.01 |
| puzzle | 550 | 3.72 | 1.00x | 1.00x | 1.01x | 1.01 |
| sboyer | 14 | 143 | 1.04x | 1.00x | 1.05x | 1.01 |
| scheme | 17162 | 0.116 | 1.01x | 1.00x | 1.01x | 1.01 |
| sjscompiler | 34 | 37.7 | 1.16x | 1.14x | 1.04x | 1.05 |
| slatex | 64 | 27.5 | 0.97x | 1.01x | 0.96x | 1.12 |
| fib | 1706 | 1.24 | 1.03x | 1.02x | 1.03x | 1.06 |

The geometric mean over the nineteen, `fib` left out: all 1.035x, the higher-order procedures 1.024x,
the searches 1.013x. What gains is the programs whose time is in `map`, `for-each` and SRFI 1's
procedures called with a `lambda` written at the call: `deriv` 1.18x, whose `map` makes a closure at
every call of `deriv`; `sjscompiler` 1.16x, the compiler itself; `peval` 1.12x; `lattice` 1.08x. The
searches add at most 3-5%, on `browse`, `conform`, `nboyer` and `sboyer`. `slatex`, whose base runs
spread 1.12, and `dynamic`, 0.98, are level within what `fib` shows.

The builds grew with everything inlined: 0-1% on most programs, 6% on `conform` and `peval`, 9-10% on
`compiler`, `slatex` and `dynamic`, and 18% on `sjscompiler`, whose text has about 180 such calls with
a `lambda`. Built ahead of time that is size, not time; under the tier it would be compiling time,
which this does not measure.

## A loop of each call site's own, or the body placed

`ho-hocopy.jsonl`, on the six that gained most and `fib`:

| program | count | ms an iteration, no switch | ho | hocopy | spread, no switch |
|---|---|---|---|---|---|
| deriv | 2882170 | 0.000670 | 1.18x | 1.03x | 1.02 |
| sjscompiler | 34 | 36.3 | 1.14x | 1.07x | 1.07 |
| peval | 466 | 3.84 | 1.08x | 1.00x | 1.02 |
| lattice | 49194 | 0.0391 | 1.04x | 1.03x | 1.01 |
| conform | 109 | 17.1 | 1.01x | 1.00x | 1.02 |
| compiler | 257 | 4.60 | 1.01x | 0.96x | 1.03 |
| fib | 1706 | 1.24 | 1.05x | 1.05x | 1.06 |

The geometric mean over the six: placed 1.074x, copied 1.014x. A loop of each call site's own, whose
call of the procedure argument meets only that site's closures, gains almost nothing: V8 does not
inline the closure into the loop from the site's records, or what it saves the closure made at each
call takes back. What gains is the body placed in the loop, no closure made and no call: `deriv` 1.18
against 1.03, `peval` 1.08 against 1.00. Only `sjscompiler` gains half of it from the copies alone,
1.07 of 1.14: its library procedures are called from many places with many closures, the case in
which V8's records of the one library procedure are least use.
