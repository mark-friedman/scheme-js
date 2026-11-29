# Four follow-ups, timed, and two found by timing them, 2026-11-29

Tasks 163, 164 and 165, the follow-ups of tasks 161 and 162, timed together on V8 in Node; then
tasks 166 and 167, two things that run found, timed against 165. Node 24.11.1, an Apple M1 Pro on
mains power, no sleep in `pmset -g log`; the first run at a load of 1.3-2.3, the second at 1.9-2.9
in its first pass and 2.7-3.75 in its second.

`run.sh` times every code-generation group of `benchmarks/run_codegen.js`, in both tiers, and the
canonical suite under the tier, compiled up front in the process and built ahead of time, profile
full, the copies in order and then in reverse. Each copy is a clone at its commit with the
checkout's `run_codegen.js` of the time copied in, so that every copy in a run runs the same
workloads. `run-1/` and `run-2/` hold each run's records and logs.

Ratios below are the earlier tree's time over the later's, the median of each pass, above 1 the
later faster; the two passes' own ratios in brackets where a program moved. A program is listed
where both passes moved it the same way by more than 3%.

## The first run: 163, 164 and 165

`zsh run.sh run-1 A=<9a46d3d> B=<259474b> C=<00ece81> D=<d87b479>`, 07:11 to 10:56.

- **163, a global `set!` through an assigner made on its first assignment.** In `run_codegen.js`,
  a global assigned compiled 16.3 ns to 5.0, 3.3 times faster; read, level. The suite level in
  every class and column, but for `maze` 1.04-1.05 faster in every column, and `triangl` slower,
  0.89-0.90 under the tier and up front and 0.96 built ahead of time.
- **164, `zero?`, `positive?`, `negative?`, `odd?` and `even?` inline.** Compiled, `odd?` of a small
  exact integer 12.9 ns to 1.2, `even?` of one past 32 bits 45.1 to 1.5, `zero?` and `positive?` of
  an exact integer 8.0-8.1 to 1.2, `zero?` of an inexact real 8.1 to 1.2. In the suite, every
  column: `maze` 1.22-1.25, `destruc` 1.22-1.24, `puzzle` 1.08, `fibc` 1.08; the fixnum class
  1.02, list 1.02-1.03, continuation 1.03. But `ray` 0.95-0.96 and `simplex` 0.96 under the tier
  and up front: their reals are often integral, and an integral inexact real is held in a box,
  which went to the primitive through `R.callBinding`, where the Scheme procedures had compared it
  with zero through the runtime's `R.gt` and the rest (166).
- **165, a definition only a placed loop refers to, not boxed.** `array1` 1.10-1.13 faster under
  the tier and up front, 1.21-1.23 built ahead of time, what task 162 had cost it and more: the
  vector class 1.03-1.05. In `run_codegen.js` the vector a procedure defines and fills in a `do`
  loop of 100, 378 ns to 363, the same as bound by `let`. Under the tier only, `triangl` 0.95-0.96,
  `sjscompiler` and `slatex` 0.97, `quicksort` 1.05 [1.07 1.04]: 165 does not change `triangl`'s
  code, which has no internal definition, and under the tier the compiler runs in the program's
  process, whose own changed code changes what V8 records of the helpers both call (task 160).

`diviter` up front moved by 1.14 one way from A to B and back from B to C, in both passes: B's copy
alone, level from A to D.

## What `triangl` lost with 163

`triangl`'s `attempt` assigns the answer, `(set! *answer* ...)`, on the branch where the board is
solved, once an iteration. Built ahead of time from A and from B, the code of `attempt` is the
same but for that branch and one declaration, the unit's `let S5 = null` beside the global's cell.
`triangl`'s definitions built from each with a loop timing 20 iterations five times, the
median, the builds in turn, four rounds a session (`triangl_variants.py` makes the builds edited by
hand, `time_triangl.sh` times them), ms an iteration:

| build | first session | second session |
|---|---|---|
| A: `E.set("*answer*", $t6)` | 89.9-94.7 | |
| B: `(S5 ?? (S5 = R.globalAssigner(E, "*answer*")))($t6)` | 92.5-98.6 | 92.1-98.9 |
| B with `attempt` as A's | 91.1-94.7 | 91.5-93.5 |
| B with the assigner made by a function of the unit's, `(S5 ?? A5())($t6)` | | 87.8-90.0, two runs 92.6 and 95.0 |

The first round of the first session ran at a load of 4.5, the Node test suite just finished. The
table is all the sessions printed; nothing else of them is kept.

So, built ahead of time, the loss was `attempt` writing the unit's variable itself: written in a
function of its own, as a global's cell is by its resolver `G`, the assigner costs nothing, and
`attempt` is faster than before 163 (167). In the process, the second run found, it was not.

## The second run: 166 and 167

`zsh run.sh run-2 D=<d87b479> E=<3427dcb> F=<49d3ff7>`, 11:24 to 14:11. Its second pass ran at a
higher load than any before it, and several list programs moved 2-4% in that pass alone.

- **166, the signs and parities inline for an inexact integer's box.** Compiled, `positive?` of a
  boxed inexact integer 24.2 ns to 2.8 and `odd?` of one 113.2 to 3.1; interpreted, `odd?` of one
  296 to 209, the primitive taking the box directly. But `even?` of an exact integer past 32 bits
  1.5 to 1.8 in all four of its runs: the body tests the number's type again, which the test
  before it has already decided. In the suite `simplex` 1.06-1.07 under the tier and up front and
  1.05 built ahead of time, `ray` 1.07-1.08 and 1.04 [1.01 1.08]: what 164 cost them and more,
  each about 1.03 faster than the tree before 164 under the tier and up front, across the two
  runs. Under the tier `quicksort` 0.94 [0.96 0.92] and `sjscompiler` 0.93 [0.91 0.96], both back
  with 167: the two programs unsteady under the tier (task 154, and the compiler in the process).
- **167, 163's assigner made by a function of the unit's.** In `run_codegen.js` a global assigned
  5.1 ns to 5.0. Built ahead of time `triangl` recovered: 93.2-95.0 ms an iteration, its runs
  91-95, against 165's 101.7-103.0 in this run and the tree before 163's 95.3-96.0 in the first.
  In the process it did not: under the tier 100.3-103.8 and up front 99.4-101.0, 1.00-1.03 faster
  than 166, where the tree before 163 ran 92.0-92.7 in both, its runs within 2% of each other;
  since 163 a cell's runs range over 10-15%. So what 163 cost `triangl` in the process is not, or
  not only, `attempt` writing the unit's variable (task 168). `slatex` built ahead of time 1.04
  [1.02 1.07].

From 165 to 167, D over F: `simplex` 1.05-1.07 and `ray` 1.07-1.09 under the tier and up front;
built ahead of time `triangl` 1.09, `slatex` 1.08, `simplex` 1.05; every class 0.99-1.02 in every
column.
