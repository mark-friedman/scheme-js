# A unit's cells before its resolvers, timed, 2026-11-30

Task 169 against the tree before it, on V8 in Node and on SpiderMonkey and JavaScriptCore:

- **A** `674285e`, the tree before 169;
- **B** `e44232c`, 169: `global-accessors` in `src/compiler/emit.scm` declares every global's cell
  (and its assigner's variable, and the primitive's cell a guarded global keeps) before any
  resolver `G` or assigner maker `A`, where they had alternated, global by global.

Node 24.11.1, SpiderMonkey and JavaScriptCore as jsvu installs them, on an Apple M1 Pro on mains
power, 01:50 to 05:29; no sleep in `pmset -g log`. The load was a little above the machine's quiet
level throughout: one-minute load median 2.40, five-minute 2.03-3.65 (`run/memory.log`, every 30
seconds), with two short spikes. At 03:37 the one-minute load reached 6.8, near the end of the
suite's second A pass (`array1` to `slatex`); at 05:14 it reached 4.6, in the engines' second A pass
(`peval` to `mazefun`). None of the programs those spikes ran over moved in both passes.

`run.sh` times every code-generation group of `benchmarks/run_codegen.js`, both tiers; the canonical
suite under the tier, compiled up front in the process and built ahead of time, profile full; and
the suite under the tier and built ahead of time on SpiderMonkey and JavaScriptCore. It measures
each in turns, A B B A. Each copy is a clone at its commit, with 169's `run_codegen.js`.
`zsh run.sh <out> A=<copy> B=<copy>`; `run/` holds the records, the logs, `run.log` (when each
measurement started, at what load) and `memory.log`. `node analyze.mjs run` prints the tables
below.

Ratios are A's time over B's, the median of each cell's samples, above 1 B faster: the first pass's
then the second's. A program is listed where both passes moved it more than 3% the same way.

## On V8

| class | under the tier | compiled up front | built ahead of time |
|---|---|---|---|
| call (8) | 0.995 1.007 | 1.001 0.991 | 0.993 1.005 |
| fixnum (4) | 0.990 1.003 | 0.989 1.009 | 0.994 1.007 |
| bignum (2) | 0.993 1.007 | 0.988 0.997 | 1.004 1.006 |
| flonum (9) | 0.996 1.007 | 0.995 1.002 | 1.001 1.006 |
| list (18) | 0.981 1.007 | 1.002 1.006 | 0.997 1.001 |
| vector (4) | 0.995 1.003 | 1.005 0.999 | 0.997 1.003 |
| string (4) | 1.008 0.987 | 1.000 0.997 | 0.999 0.997 |
| continuation (3) | 1.003 1.006 | 1.002 0.998 | 1.001 0.993 |

One program moved: `triangl`, 1.11 [1.10 1.12] under the tier and 1.08 [1.07 1.09] compiled up
front, and not built ahead of time (1.005, 1.017). Milliseconds an iteration, each run's median:

| | A-1 | B-1 | B-2 | A-2 |
|---|---|---|---|---|
| under the tier | 104.4 | 94.9 | 93.5 | 105.1 |
| compiled up front | 100.1 | 93.2 | 93.1 | 101.3 |
| built ahead of time | 94.7 | 94.2 | 93.4 | 95.0 |

So in the process `triangl` now runs as it does built ahead of time, which it had not since task
163 (`benchmarks/results/followups-2026-11-29/`): the loss task 168 traced to where `attempt`'s
cells fall in its unit's closure context (`benchmarks/results/triangl-context-2026-11-29/`) is gone.
Built ahead of time a unit has only the runtime's aliases it uses, so its cells were within reach
before 169 as well.

## On SpiderMonkey and JavaScriptCore

Nothing moved. `triangl` 1.003 1.000 under the tier on SpiderMonkey, 0.994 1.001 on
JavaScriptCore, and 1.00 built ahead of time on both: the limit 169 works around is V8's on ARM64.
Every class 0.990-1.012 in both passes on SpiderMonkey, 0.992-1.025 on JavaScriptCore in the
first; in the second pass the other classes 0.995-1.008, and the call class 1.06 under the tier
and 1.04 built ahead of time, from
`diviter` alone, 1.40 and 1.46 [1.00 in the first pass], a program of 3-4 µs whose samples within
one cell are 1.4 apart: A-2's cell drew mostly from the slower of its two levels.

`ray` built ahead of time on JavaScriptCore was 1.12 and 1.04. Its time takes discrete levels from
run to run, 153, 156, 163 and 171 ms here, and A's own code ran it in 148.8 ms on 2026-11-29
(`benchmarks/results/engines-2026-11-29.jsonl`); not 169's.

## run_codegen.js

Every group level, both tiers: no row with both of B's runs outside both of A's by more than
0.5 ns but deep recursion, 1-3% slower in B's runs, and two inexact complex numbers' `+` and `-`,
74.6 and 75.6 ns against 73.2 and 73.5. Both rows vary as much between two runs of one tree:
deep recursion 1.706 and 1.760 ms in the same tree, complex `+` and `-` 73.0 to 75.2 ns
(`benchmarks/results/followups-2026-11-29/run-2/`, F; `run-1/`, D).

The new group, 'later cells', ns a call less the baseline's:

| | A-1 | B-1 | B-2 | A-2 |
|---|---|---|---|---|
| the last eight of fourteen globals named | 7.0 | 7.2 | 6.9 | 7.1 |
| the first eight, for comparison | 7.0 | 7.3 | 6.9 | 7.2 |

It shows nothing, and not because the group misses what it aims at. `later_cells_code.mjs` builds
the group and runs its loop under V8's printers. In A, `last-eight`'s cells for `g10` to `g14` are
context slots 32 to 40 (the bytecode's `LdaCurrentContextSlot [32]`, ...), past what one ARM64
`ldur` reaches, 255 bytes, slot 30; its TurboFan code reads five of the eight cells its taken branch
names as `movz xN, #0x10f` ... `#0x14f` and `ldr xN, [x2, xN]`, and the loop does not inline it
("Inlined functions (count = 0)"), so it reads them on every call. In B all eight are slots 18 to
25, each one `ldur`. Five loads of two instructions where one would do, every call, cost under a
third of a nanosecond, the group's noise. What made `triangl`'s nine cost it a tenth of its time is
not that (R189).
