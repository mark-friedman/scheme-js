# The closed world's ceiling, 2026-10-15

What a compiler that may take its globals for constants could gain at most, measured before building any
of it. Fifteen canonical programs, at least one of each class, and `sjscompiler` (the compiler as a
program), were built ahead of time by a compiler with unsound switches, `switches.patch` on commit
`ad4c8bf`. Each switch set ran against baselines from the same copy with the switches off, interleaved
with the switch sets (`run.sh`), on an Apple M1 Pro with other work running (load 2.2-7.8). The four
baselines agree within about 3%, except `sjscompiler`'s last two, about 10% below its first two.

An ahead build compiles the program and every library it uses from source, so each switch applied to
the libraries' code as well as the program's.

## The switches

| switch | what the emitted code leaves out | sound in a closed world? |
|---|---|---|
| `known` | a global procedure called directly: its entry read once into a local, with no cell read, no test that it is a procedure, and no test for a raw entry | only for a callee never assigned |
| `noarity` | the test of a procedure's argument count | only where every call is known and right |
| `noguard` | the test that an inlined primitive's global is still the primitive (`W.intact \|\| read === P`) | for what a closed unit imports, by task 114's rule |
| `noroom` | the stack room kept for deep recursion, at entry and at each call | no: deep recursion overflows |
| `nocapture` | the test after a call that it suspended for a capture | only where no callee can capture |
| `unchecked` | the type and range tests around inlined `+ - *` and comparisons | no: floats, big integers and strings go wrong |

`all` is the first five together; `all-unchecked` adds `unchecked`.

## Results

Each switch set's speed-up over the geometric mean of the four baselines; WRONG where the program's own
check of its result failed, `failed` where it raised. The geometric means are over the programs each ran
correctly. `node table.mjs . known known-noarity noarity noroom noguard nocapture all unchecked
all-unchecked` prints the table from the records.

| program | class | base ms | known | known+noarity | noarity | noroom | noguard | nocapture | all | unchecked | all-unchecked | plain JS | Chez |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| fib | call | 1.40 | 1.04x | 1.11x | 1.06x | 1.04x | 1.07x | 1.00x | 1.32x | 1.16x | 1.73x | 1.48x | 3.56x |
| tak | call | 0.376 | 1.03x | 1.09x | 1.04x | 1.04x | 1.26x | 1.01x | 1.49x | 1.09x | 1.76x | 1.48x | 3.58x |
| ack | call | 1.26 | 0.99x | 1.01x | 1.02x | 1.06x | 1.20x | 1.02x | 1.16x | 1.17x | 1.38x | 1.19x | 5.96x |
| deriv | call | 0.000876 | 0.99x | 1.00x | 1.01x | 1.02x | 1.05x | 1.06x | 1.26x | 1.02x | 1.25x | — | 11.25x |
| sum | fixnum | 0.0171 | 0.99x | 0.99x | 1.00x | 0.98x | 1.20x | 0.99x | 1.23x | 3.18x | 3.22x | 2.92x | 1.45x |
| nqueens | fixnum | 2.33 | 0.98x | 1.02x | 1.00x | 1.00x | 1.60x | 1.04x | 1.79x | 1.24x | 2.68x | 2.95x | 5.38x |
| puzzle | fixnum | 7.04 | 0.99x | 1.01x | 1.01x | 0.99x | 1.18x | WRONG | WRONG | 1.08x | WRONG | — | 3.97x |
| fibfp | flonum | 2.60 | 1.01x | 1.03x | 1.01x | 1.02x | 1.04x | 1.02x | 1.08x | WRONG | WRONG | 2.71x | 2.00x |
| sumfp | flonum | 0.950 | 1.01x | 1.00x | 1.01x | 1.01x | 1.00x | 1.01x | 1.00x | 1.00x | 1.02x | 1.01x | 0.21x |
| ray | flonum | 191 | 1.03x | 1.05x | 0.97x | 1.02x | 0.99x | 1.01x | 1.17x | 0.29x | 0.31x | — | 5.72x |
| maze | list | 0.385 | 1.05x | 1.09x | 1.04x | 1.06x | 1.01x | WRONG | WRONG | 1.09x | WRONG | — | 6.23x |
| earley | list | 8.80 | 1.02x | 1.02x | 1.03x | 1.01x | 1.10x | 1.07x | 1.40x | 1.03x | 1.56x | — | 5.15x |
| nboyer | list | 173 | 0.94x | 1.02x | 1.02x | 1.03x | 1.11x | 1.01x | 1.27x | 1.03x | 1.28x | — | 5.38x |
| sjscompiler | list | 67.3 | 1.08x | 1.12x | 1.08x | 1.04x | 1.12x | failed | failed | failed | failed | — | 4.58x |
| array1 | vector | 1.47 | 0.89x | 0.98x | 1.05x | 0.98x | 1.78x | 0.98x | 1.80x | 1.53x | 2.13x | — | 3.48x |
| **geomean** | | | **1.00x** | **1.03x** | **1.02x** | **1.02x** | **1.16x** | **1.02x** | **1.31x** | **1.10x** | **1.45x** | | |

The last two columns are the baseline over plain JavaScript's time and over Chez's, from the first
baseline's run: how much faster each is than our code with no switch.

Where the unsound switches broke a program, they did so as expected: `nocapture` left `puzzle` and
`maze` wrong and `sjscompiler` raising, since each suspends a call somewhere -- `puzzle` and `maze`
call `call/cc` -- and the switch let the suspension's marker pass on as the call's value; `unchecked` made `fibfp` concatenate its boxed inexacts as strings, `ray` 3.4x slower on the
same boxes taken by JavaScript's operators, and `sjscompiler` mix a `BigInt` with a number.

## Inlining

In place of procedures inlined by hand, V8 was asked to inline them. Built ahead of time from `ad4c8bf`
with no switch, `nboyer`'s procedures were refused by TurboFan's inliner as too large
(`--trace-turbo-inlining`, "Cannot consider ... (reason: 5)", over the 460-byte bytecode limit):
`rewrite`, `rewrite-args`, `one-way-unify1`, `apply-subst` and the rest, all of what the program spends
its time in. Raising the limit (`--max-inlined-bytecode-size=4000
--max-inlined-bytecode-size-cumulative=8000`) let V8 inline them -- `rewrite` into `rewrite-args`,
`apply-subst` into `apply-subst-lst`, `assq` into `apply-subst` -- and gained nothing. Seconds a run,
three runs each, the limit as shipped and raised:

| program | count | 460 bytes | 4,000 bytes |
|---|---|---|---|
| nboyer | 8 | 1.298 1.301 1.313 | 1.279 1.285 1.287 |
| deriv | 1,500,000 | 1.278 1.278 1.280 | 1.312 1.315 1.319 |
| earley | 150 | 1.238 1.239 1.239 | 1.390 1.393 1.404 |

`nboyer` 1.5% faster, `deriv` 3% and `earley` 12% slower.

## What it says

- **A known callee called directly gains nothing**, 1.00x, and with its arity test gone 1.03x: what V8
  makes of the cell read and the two tests leaves nothing for a closed world to remove. Only `fib` and
  `tak`, nothing but calls, gain 9-11% with both.
- **The stack room and the capture check gain 2% each.** A procedure that cannot capture is worth
  finding for its size, not its speed.
- **The primitive guards are the closed world's gain**, 1.16x alone and up to 1.78x (`array1`), 1.60x
  (`nqueens`): the one switch task 114's rule makes sound, for what a closed unit imports.
- **Unchecked arithmetic is the rest of the gap to plain JavaScript**: with it and the rest, `sum`,
  `nqueens`, `fib` and `tak` run at 0.84-1.1x plain JavaScript's time. It needs types and ranges known.
- **Inlining the program's procedures gains nothing** where V8 does it, which sees the same code an
  inliner of ours would produce and folds what inlining makes constant -- an argument count, a
  callee. What an inliner of ours could add is only what V8 cannot prove: the stack room and capture
  checks that `noroom` and `nocapture` show are worth 2% each.
- **The gap to Chez in the `list` and `call` classes is untouched**: after every switch, Chez is still
  about 9x faster on `deriv`, 4.2x on `nboyer`, 3.3x on `earley` and 2x on `fib`. Nothing a switch
  removed is where those programs spend their time.

## Files

- `switches.patch` -- the switches, against `src/compiler/emit.scm` and `src/compiler/inline.scm` at
  `ad4c8bf`; an experiment, never to be applied to the branch.
- `run.sh` -- the runs, in the order they were made.
- `table.mjs` -- the table above, from the records.
- `*.jsonl` -- `compare_r7rs.js`'s records, one file a switch set. A first attempt at `all`, `known`
  and `known-noarity` raised in every program using a library's procedure, before `known` learned to
  find a global of another unit, and is not kept. The output of `fibfp`'s wrong runs, 1.8 MB of
  `[object Object]`, is cut to its first 300 characters, its length kept as `linesTruncated`.
