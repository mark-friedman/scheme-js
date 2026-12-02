# Lists built in loops (2026-12-01)

Task 173. Procedures a user's program reaches whose recursion depth the user controls -- the length
of a list, of a body, of a template -- each rewritten from a recursion that is not a tail call into
a loop that gathers its results reversed and reverses them once:

- `map`, `for-each` over several lists, `list-copy` and `make-list` (`src/core/scheme/list.scm`);
  `map` and `for-each` also have a case of their own for two lists, which makes no list of each
  step's elements to apply the procedure to;
- the expander's `expand-each`, over a body's forms, and `quasi` and `list-items`, over a
  quasiquoted list (`src/core/scheme/expander.scm`);
- `syntax-rules`' `pair-count`, over the input an ellipsis matches, and the template variables
  `transcribe-repeated` keeps (`src/core/scheme/syntax_rules.scm`);
- the lowering's `lower-each` and `lower-sequence` (`src/compiler/ir.scm`).

A loop that filled in its last pair's tail would build no list twice, but `map` must not change a
list it has already returned when a continuation captured in its procedure is called again (R7RS
6.10), so the results are consed in reverse and reversed.

A: `031e20f`, the tree before. B: the change, committed alone in its clone as `fd31cc2`. Each a git
clone, side by side, the corpus's and the references' downloads and `node_modules` linked in.
`sjscompiler`'s program and input are regenerated from the compiler's sources, so they differ
between the two.

## The constructs (`micro.scm`, `run.sh`)

Built ahead of time by each copy, nanoseconds an element, the best of five, A B B A. The two
passes agreed to within a few percent:

| | 3 | 10 | 1,000 | 10,000 | 100,000 |
|---|---|---|---|---|---|
| `map`, one list | 26 → 16 | 20.5 → 10.5 | 23.3 → 7.7 | 53 → 8.7 | 69 → 13.2 |
| `map`, two lists | 148 → 36 | 129 → 20 | 129 → 12.3 | 171 → 12.7 | 184 → 17.9 |
| `for-each`, two lists | 132 → 13.7 | 117 → 9.7 | 109 → 7 | 109 → 7 | 109 → 7 |
| `list-copy` | 12 → 9.3 | 9.3 → 6.2 | 13.7 → 5.2 | 42 → 5 | 63 → 7.5 |
| `make-list` | 20 → 7 | 15 → 3.3 | 17.5 → 1.5 | 51 → 1.7 | 66 → 2.5 |

`map` over one list is 1.6x faster at three elements and 5-6x from ten thousand, where the
recursion's frames outgrew the stack budget and moved to the heap. Two lists and `for-each` over
two gained most, 4-16x, from the case of their own as much as from the loop.

`expand.scm`, each copy's command line, milliseconds, the best of three: an ellipsis matching
20,000 forms 20 → 10; a body of 20,000 expressions 159 → 158 and a procedure of 3,000 calls
defined and compiled 2,150 → 2,140, both level.

## The suite at equal counts (`equal.mjs`, `run2.sh`)

`run.sh`'s first comparison (`run/`, `analyze.mjs`) is kept for the record and not used: the load
rose to 10 during B's passes, and `compare_r7rs.js` calibrates a count for each run, so a copy
calibrated under load got a smaller one (`lattice` 13,119 against 20,708), which on a short program
moves the time by itself (R155). `fib` and `tak`, which call none of the rewritten procedures, came
out 2-7% slower in B there.

`equal.mjs` times each program at one count in both copies, the count the stocktake's time scaled to
two seconds, three rounds, the copies' order swapped each round; median of the rounds, A's time over
B's (`node equal_summary.mjs run2/equal.jsonl`):

| program | under the tier | built ahead of time |
|---|---|---|
| `deriv` | 1.196 | 1.234 |
| `matrix` | 1.171 | 1.202 |
| `dynamic` | 1.087 | 1.096 |
| `peval` | 1.061 | 1.072 |
| `lattice` | **0.755** | 1.036 |
| `sjscompiler` | 1.019 | 1.006 |
| `compiler`, `conform`, `earley`, `browse`, `graphs`, `scheme`, `nboyer`, `sboyer`, `mazefun` | 0.98-1.01 | 1.00-1.01 |
| `slatex` | 0.90 (spread 1.19) | 0.95 (spread 1.42) |
| `fib`, `tak` | 1.000 | 1.000 |

Over the sixteen, without the two controls: built ahead of time 1.036x in geometric mean, under the
tier 1.027x without `lattice` and 1.008x with it. Every run answered rightly.

Ten more rounds of the two odd ones (`run3/equal.jsonl`):

- `slatex` is noise: 24-46 ms an iteration in either copy, B 1.05x faster under the tier this time
  and 1.015x built ahead.
- `lattice` under the tier is bimodal, 0.044 or 0.058 ms an iteration, in both copies: A ran in the
  fast state in 8 rounds of 10, B in the slow one in 9 of 10. Built ahead, B is 1.03x faster in every
  round. Under `--trace-deopt` and under `--cpu-prof` both copies ran in the fast state every time,
  B slightly faster; with `--no-concurrent-recompilation` B was slow in 1 run of 4. A steady state V8
  settles into when nothing perturbs the timing, which the tier with B's `map` reaches more often.
  Not found: task 174.

## Interpreted (`equal.mjs` with `EQUAL_COLUMNS`)

The same, three rounds (`run3/interpreted.jsonl`), the libraries compiled and the program
interpreted, as the system ships (`sjs-interp`), and nothing compiled (`sjs-pure`):

| program | system compiled, program interpreted | nothing compiled |
|---|---|---|
| `deriv` | 1.038 | **0.697** |
| `peval` | 1.010 | 0.951 |
| `lattice` | 0.997 | 0.952 |
| `matrix` | 1.001 | 1.011 |
| `dynamic` | 1.008 | 1.013 |
| `fib` | 1.012 | 0.994 |

With nothing compiled, `map` itself is interpreted, and there a recursion costs the interpreter no
more than a loop: the loop's `reverse` -- a call, its `list?` check and a second pass -- is extra.
`deriv` maps over lists of two and three elements, where that fixed cost is most of the call. Task
175.

## Programs run as a page runs them (`run_tier.js --set all`, `run2.sh`)

Since the expander and the lowering changed, and both call `map` throughout: each copy's
`benchmarks/run_tier.js --set all`, A B B A, 172 programs -- the canonical ones, the repository's test
files, the corpus's tests and the page-shaped programs -- each run from start to end with its
expanding and compiling counted. Each program's two runs under a copy averaged, A over B, geometric
mean (`node tier_summary.mjs run2` prints the lesser of each copy's two runs, a little lower):

| set | programs | whole run | compiling | without the tier |
|---|---|---|---|---|
| canonical | 46 | 1.024 | 1.033 | 1.013 |
| tests | 100 | 1.048 | 1.041 | 1.033 |
| corpus | 23 | 1.009 | 1.023 | 1.010 |
| page | 3 | 1.025 | 1.017 | 1.000 |
| all | 172 | 1.036 | 1.036 | 1.024 |

None ran wrongly. A copy's own two runs came out up to 1.022x apart, so a set's 1-2% is near the
noise; the direction is the same in every set and in both pairs. `datum_label_literal_tests` ran
2.1x faster and `rest_list_tests` 1.9x, in all four runs: each builds lists of 20,000 to 100,000
elements with `make-list`.

## Files

- `run.sh`, `analyze.mjs`, `run/`, `run.log`: the first comparison, its suite figures superseded;
  `micro.scm` and `expand.scm` and their figures are from it.
- `equal.mjs`, `equal_summary.mjs`, `run2.sh`, `run2/equal.jsonl`: the suite at equal counts.
- `run3/equal.jsonl`: `lattice` and `slatex`, ten rounds; `run3/interpreted.jsonl`: the interpreted
  columns.
- `tier_summary.mjs`, `run2/tier-*.json`: `run_tier.js --set all` under each copy.
- Task 175: `forms.scm`, `forms-interpreted.txt`, `forms-ahead.txt`; `run4.sh`, `run4.log`, `run4/`
  (`micro-*.txt`, and `equal.jsonl`, which `node equal_summary.mjs run4/equal.jsonl` reads for A, B
  and C).
- Task 176: `forms-interpreted-prim.txt`, `forms-ahead-prim.txt`; `run5.sh`, `run5.log`, `run5/`
  (`micro-*.txt`, `equal.jsonl` for A, C and D, and `tier-C-*.json` and `tier-D-*.json`, which
  `node tier_summary.mjs run5 C D` reads).

The programs each script builds (`built-A`, `built-B`, `micro-*.mjs`) were removed afterwards; the
scripts make them again.

## Task 175: `map`'s reversal without `reverse` (`forms.scm`, `run4.sh`)

With nothing compiled, `map` is interpreted, and there its loop's `reverse` -- a call of a global,
a `list?` check, a named `let`'s closure and a second pass -- had made `deriv` 0.70. `forms.scm`
times forms of `map` over one list as a program's own procedures, interpreted and built ahead of
time, nanoseconds an element (`forms-interpreted.txt`, `forms-ahead.txt`):

| form | interpreted, 2 | interpreted, 100 | built ahead, 2 | built ahead, 100 |
|---|---|---|---|---|
| the recursion before 173 | 2,435 | 1,360 | 25.3 | 23.0 |
| 173's loop and `reverse` | 4,505 | 2,600 | 15.7 | 8.0 |
| the loop and an unchecked `reverse-onto` of its own | 3,940 | 2,530 | 12.0 | 6.0 |
| the loop and a named `let` in its exit | 4,240 | 2,660 | 10.0 | 5.3 |
| `reverse` rewritten as its check and `reverse-onto` | 4,250 | 2,505 | 17.3 | 8.7 |
| a second lambda of the loop's `letrec` | 4,030 | 2,575 | 28.3 | 11.7 |
| a vector from `list->vector`, `vector->list` | 4,125 | 1,760 | 43.7 | 9.7 |

Two earlier runs of the same forms, while they were being chosen, gave the unchecked `reverse-onto`
3,830-3,845 interpreted on two elements, the figure `list.scm`'s comment cites.

No loop gets back what the recursion cost the interpreter: the reversal is a second interpreted
pass, as dear as the first. Of the Scheme, `reverse-onto` is the cheapest interpreted and faster than
`reverse` compiled; the named `let` is the fastest compiled. `map` and the helpers for three or more
lists now call `reverse-onto`.

`run4.sh` times copy C, which is B with that change, beside A and B: `micro.scm` A B C C B A, and
`equal.mjs` in all four columns, three rounds (`run4/`). A's time over each:

| program | nothing compiled, B → C | system compiled, B → C | tier, B → C | built ahead, B → C |
|---|---|---|---|---|
| `deriv` | 0.698 → 0.749 | 1.001 → 1.006 | 1.178 → 1.236 | 1.228 → 1.309 |
| `peval` | 0.940 → 0.968 | 1.001 → 1.001 | 1.054 → 1.078 | 1.066 → 1.089 |
| `lattice` | 0.955 → 0.971 | 1.001 → 0.997 | 1.027 → 0.771 | 1.032 → 1.046 |
| `matrix` | 1.021 → 1.030 | 1.004 → 1.004 | 1.168 → 1.172 | 1.199 → 1.208 |
| `dynamic` | 1.000 → 1.013 | 1.014 → 1.012 | 1.086 → 1.088 | 1.102 → 1.091 |
| `sjscompiler` | 0.980 → 0.980 | 0.997 → 0.995 | 1.007 → 1.007 | 1.002 → 0.994 |
| `fib` | 1.010 → 1.000 | 1.006 → 1.005 | 1.000 → 1.000 | 1.000 → 1.000 |

`lattice` under the tier is task 174's two states again, this time with B in the fast one and C in
the slow. In `micro.scm`, built ahead of time, `map` over one list is 1.23x faster in C than in B on
three elements and 1.05-1.07x on longer lists, over two lists 1.04-1.07x. C's `list-copy` called
`reverse-onto` as well, and was 0.77x B's on three elements and 0.86-0.95x on longer lists, a call
where its own loop had compiled into its own function; it keeps its own loop, as in B.

What is left with nothing compiled -- `deriv` 0.75, `peval` and `lattice` 0.97 -- is the second pass
itself. Only `reverse` as a JavaScript primitive, which would make it a loop the interpreter does not
step through, or the recursion, which costs compiled code what 173 gained, would take it back; from
the forms' figures, a primitive would leave `map` interpreted at about the recursion's cost. Not
measured, and not done: a primitive over a whole list is not among what *Scheme first* lets be
JavaScript. (The user decided otherwise for `reverse`: task 176, below.)

## Task 176: `reverse` a JavaScript primitive (`forms.scm`, `run5.sh`)

The user's decision, after 175: `reverse` in JavaScript, as `append` is, in
`src/core/primitives/list.js`, and `map` and the helpers for three or more lists calling it rather
than `reverse-onto`, which is gone. `list-copy` keeps its own loop: it reverses onto the tail an
improper list ends in, which `reverse` does not take.

`forms.scm` has a form `prim`, the loop reversed by the library's `reverse`, now the primitive
(`forms-interpreted-prim.txt`, `forms-ahead-prim.txt`; the other forms timed again beside it):

| form | interpreted, 2 | interpreted, 100 | built ahead, 2 | built ahead, 100 |
|---|---|---|---|---|
| the recursion before 173 | 2,365 | 1,340 | 24.7 | 22.0 |
| 173's loop and the Scheme `reverse` | 4,460 | 2,585 | 15.3 | 7.7 |
| 175's loop and `reverse-onto` | 3,790 | 2,475 | 11.7 | 6.0 |
| the loop and a named `let` in its exit | 4,170 | 2,650 | 10.0 | 5.3 |
| the loop and the primitive `reverse` | 2,525 | 1,405 | 12.0 | 5.7 |

Interpreted, the primitive leaves `map`'s loop within 7% of the recursion; built ahead of time it is
level with `reverse-onto` on two elements and faster on longer lists. Its first form checked the
list with `isList`, which walks it, before a second walk built the reversal: the same interpreted,
but 12.7-13.0 ns built ahead on two elements and 6.7 on a hundred, slower than `reverse-onto`. It now
walks once, consing as it goes, with a second pointer at half speed that meets the first only if the
list is circular.

`map`'s tests (`tests/core/scheme/list_building_tests.scm`) gained continuations taken in the
procedure over three lists, three returns, a continuation taken at the first and at the last
element, and a list `map` returned changed by `set-car!` before a second return. They pass with the
libraries compiled and with nothing compiled, every library read from source and interpreted (the
tables emptied first, as `sjs-pure` runs). Against two wrong `map`s defined over the library's -- one
filling in each new pair's tail, one reversing its results in place -- every test of a second return
fails, the two from before 176 included, but the continuation taken at the first element, where
nothing has been gathered to change.

`run5.sh` times copy D, this tree, beside A and C: `micro.scm` A C D D C A, `equal.mjs` in all four
columns, three rounds, and `run_tier.js --set all` under C and D, C D D C (`run5/`, `run5.log`). D
differs from C in `reverse` and in `list-copy`, which in C called `reverse-onto` and in D keeps its
own loop; none of the programs timed at equal counts calls `list-copy`. A's time over each
(`node equal_summary.mjs run5/equal.jsonl`):

| program | nothing compiled, C → D | system compiled, C → D | tier, C → D | built ahead, C → D |
|---|---|---|---|---|
| `deriv` | 0.747 → **0.965** | 0.992 → 1.005 | 1.229 → 1.249 | 1.305 → 1.304 |
| `peval` | 0.959 → 0.990 | 1.003 → 0.988 | 1.086 → 1.086 | 1.082 → 1.084 |
| `lattice` | 0.962 → 1.017 | 1.007 → 1.005 | 1.049 → 1.032 | 1.050 → 1.056 |
| `matrix` | 1.012 → 1.080 | 0.985 → 0.988 | 1.174 → 1.194 | 1.223 → 1.233 |
| `dynamic` | 0.999 → 1.021 | 1.011 → 1.014 | 1.100 → 1.089 | 1.089 → 1.092 |
| `sjscompiler` | 0.977 → 1.063 | 0.987 → 0.975 | 0.961 → 1.034 | 0.998 → 1.007 |
| `fib` | 1.013 → 1.002 | 0.989 → 1.009 | 1.000 → 0.967 | 1.007 → 1.002 |

With nothing compiled, `deriv` is back within 4% of the tree before 173, and `peval` and `lattice`
level with it; `matrix` and `sjscompiler`, which reverse lists of their own, are 6-8% faster than it.
With anything compiled the columns are as they were, within each copy's spread of 1-10% over its
three rounds: `fib`, which reverses nothing, moved as far as any. `lattice` under the tier spread
1.36 in every copy, task 174's two states, here mostly the fast one.

`micro.scm`, built ahead of time, the two passes agreeing to within 0.7 ns: `map` over one list
13.3 → 13.0 ns an element on three elements, 10.0 → 9.0 on ten, 7.3 → 6.7 on a thousand, 12.3 → 11.7
on a hundred thousand; over two lists 1-7% faster; `for-each` and `make-list` level. `list-copy`
12.0 → 9.3 on three, its own loop again, as in B.

`run_tier.js --set all`, C over D, geometric mean of each program's lesser run: the whole run 0.995,
compiling 0.997, without the tier 0.984. Each copy's own two runs were 5-7% apart, the machine
slower in the later, so all three are level. The last is 0.998 without `list_walk_tests` and
`list_building_tests`, which D runs with the tests 176 added, one of them reversing a list of
100,000 (`node tier_summary.mjs run5 C D`).

Node: 10,990 passed, none failed, 8 skipped; the browser, 10,419 passed.

