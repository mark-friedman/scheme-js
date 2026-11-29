# `maze` in Firefox and Safari, 2026-11-29

Task 161. Built ahead of time, `maze` took 2.01 times Chrome's time in Firefox and 1.54 in Safari,
where the other allocating programs were 0.80-0.97 in Safari (`../engine-gaps-2026-11-28/`); not
the arity test's `arguments` (R184), which strict mode and a rest parameter left as it was. Profiled
in both, at commit `0659deb`: Firefox 160.0.1 with its own profiler, its native frames named from
Mozilla's symbols as in `../firefox-symbols-2026-11-28/`; Safari 26 by sampling its web content
process with macOS's `sample`, which names JavaScriptCore's own functions. Chrome 158, Node
24.11.1, SpiderMonkey's shell 162.0b1, JavaScriptCore's shell at WebKit 327649, an Apple M1 Pro on
mains power. `maze` is Olin Shivers's hexagonal maze; it emulates bitwise operations by recursion,
its `bitwise-and` halving both operands with `div` until one is 0 or -1, and its `div` and `mod`
asking `exact-integer?` of each operand before `quotient` or `remainder`.

## Firefox

5,000 iterations in a page: Firefox 3.32 s, Chrome 1.39. Profiled at 1 ms, the two engines' time
by function was alike -- `div` 16.7% in Firefox and 16.8% in Chrome, `bitwise-and` 10.7% and 12.5%
-- and Firefox took longer on every line. Line by line (`compare_lines.mjs` of
`../firefox-profiles-2026-11-27/`), its excess was greatest where `div` called `exact-integer?`
through the generic call path: the cell read, the test that the callee is a procedure, the read of
its raw entry, the call, the loop for a tail call and the test for a suspension, 0.02-0.05 s each,
nothing in Chrome, which inlined them away; the primitive's wrapper,
`if (arguments.length === 1 && isHeldReal(x))`, 0.045 s, an `arguments` object made on every call
as R184 found for the arity test; and `Environment.set`, 0.06 s against 0.02, `maze`'s
`(set! output (cons c output))` for each character it writes.

With `exact-integer?` inline, Firefox 2.70 s, 1.23 times faster, Chrome 1.37. Profiled again, in
Firefox's busiest functions 93-100% of the samples were the JavaScript itself, with no native
function above it: what is left is spread over every line, the function entries' arity test (R184), the
generic calls of `odd?`, `zero?` and the record accessors, which are Scheme procedures of the
library rather than primitives, and `Environment.set`'s four lookups in maps.

## Safari

Safari's time was 1.27 times its engine's shell's, where on the other allocating programs it was
1.08-1.12. Sampled over 4 s of a run of 25,000 iterations, 607 of the
main thread's 2,624 samples, 23%, were in `fmod`, the C library's remainder of doubles, and its
stubs; on JavaScriptCore's shell, 88 of 2,222, 4%. Its source was `quotient`'s inline form,
`((a - a % b) / b + 0)`: Safari's JavaScriptCore, older than the shell's WebKit, computed the `%` on
doubles, `maze`'s operands having passed through the division. Each quotient rewritten in the
build as `(Math.trunc(a / b) + 0)` (`rewrite_quotient.mjs`): Safari 1.00-1.03 s against 1.58-1.67,
`fmod` 90 samples of 1,955; JavaScriptCore's shell 0.94 against 1.28; Node 1.29 against 1.38;
Chrome 1.30 against 1.36; Firefox 2.75 against 2.68.

Truncating the division is exact for every exact integer a number holds: below 2^53 the
division's rounding is less than the distance from the true quotient to the next integer, so it
cannot reach it.

## The change

Commit `1dd236d`: `exact-integer?` inline, `typeof x === 'number' ? Number.isInteger(x) : typeof x
=== 'bigint'`, of any value; and a quotient the division truncated, inline and in the primitive's
own fast path. `remainder` and `modulo` keep `%`: what `fmod` is left in Safari is theirs, under
5% of its samples, and `modulo` without `%` would be exact only below 2^52.

`maze`, 5,000 iterations, built ahead of time from the tree before (A, `0659deb`) and with the
change (B), seconds, each run three times in turn in the browsers and twice on the shells:

| | A | B | A over B |
|---|---|---|---|
| Chrome | 1.360-1.369 | 1.292-1.300 | 1.05 |
| Firefox | 3.276-3.281 | 2.752-2.763 | 1.19 |
| Safari | 1.821-1.933 | 1.001-1.013 | 1.82 |
| Node | 1.397-1.420 | 1.286-1.305 | 1.09 |
| SpiderMonkey's shell | 2.591-2.637 | 2.281-2.309 | 1.14 |
| JavaScriptCore's shell | 1.460-1.488 | 0.933-0.936 | 1.58 |

Firefox over Chrome 2.13 from 2.40; Safari over Chrome 0.77 from 1.34-1.41.

On V8, the canonical suite in Node under the tier, compiled up front in the process and built ahead
of time, profile full, A B B A in one run of the two copies (`run.sh`; records `A-1.jsonl` and the
rest), A's time over B's, above 1 where B is faster, the two pairs' ratios in brackets:

| | under the tier | up front | built ahead of time |
|---|---|---|---|
| `maze` | 1.19 [1.19 1.19] | 1.18 [1.18 1.17] | 1.10 [1.10 1.11] |
| `compiler` | 1.03 [1.03 1.03] | 1.02 [1.02 1.02] | 1.07 [1.05 1.08] |
| `matrix` | 1.02 [1.02 1.03] | 1.03 [1.03 1.02] | 1.01 [1.01 1.01] |
| `bv2string` | 0.87 [0.88 0.87] | 0.89 [0.89 0.89] | 0.91 [0.92 0.90] |
| `quicksort` | 0.96 [0.96 0.96] | 1.00 [1.01 1.00] | 1.01 [1.00 1.01] |

Every other program 0.97-1.03 in each column, but `lattice` under the tier, 1.17 [1.36 1.03], a
pass of A unsteady. By class, lists 1.01-1.02 and vectors 0.97-0.98, `bv2string`'s, the rest
0.99-1.00. In the code-generation benchmark (`codegen-*.json`), compiled, a quotient of small
integers 1.19 times faster, beyond 2^31 2.01; remainder and modulo as they were.

## The quotient of 32-bit integers

`bv2string` makes its random numbers dividing by 8 and 16384. With only its own quotients put back
as `%` in B's build, it ran as fast as A in Node, 3.81 s for 2,000 iterations against B's 4.14-4.17;
V8 deoptimized nothing in either, and the time was in the generator's two procedures, presumably
dividing doubles where it had divided integers. Of two 32-bit integers, the quotient truncated by
`| 0` instead, JavaScript's idiom for integer division -- but for -2^31 over -1, whose quotient 32
bits cannot hold -- and others by `Math.trunc` as before (`rewrite_int32.mjs` of the build, seconds,
each run two or three times in turn):

| | A, `%` | B, `Math.trunc` | `\| 0` |
|---|---|---|---|
| Node, `bv2string`, 2,000 iterations | 3.81 | 4.14-4.17 | 3.82-3.84 |
| Node, `maze`, 5,000 | 1.41-1.42 | 1.28-1.29 | 1.27-1.29 |
| Chrome, `bv2string` | 6.37-6.41 | 5.21-5.22 | 5.24-5.28 |
| Chrome, `maze` | 1.36-1.37 | 1.29-1.30 | 1.27 |
| Firefox, `bv2string` | 8.09-8.12 | 8.10-8.18 | 8.06 |
| Firefox, `maze` | 3.27-3.28 | 2.75-2.76 | 2.75-2.77 |
| Safari, `bv2string` | 2.20-2.22 | 2.16-2.17 | 2.11-2.13 |
| Safari, `maze` | 1.82-1.93 | 1.01-1.02 | 0.99-1.00 |
| JavaScriptCore's shell, `bv2string` | 4.04 | 4.00 | 3.97-3.98 |
| JavaScriptCore's shell, `maze` | 1.48 | 0.93-0.94 | 0.93 |
| SpiderMonkey's shell, `bv2string` | 7.42-7.43 | 7.44-7.45 | 7.40-7.42 |
| SpiderMonkey's shell, `maze` | 2.58-2.59 | 2.28-2.29 | 2.29-2.30 |

Commit `78d254e` makes it the inline form; the primitive keeps `Math.trunc`, its call costing more
than the division.

On V8, the canonical suite again in one run of B (`1dd236d`) and the change (C, `78d254e`), B C C
B (records in `int32/`), B's time over C's, above 1 where C is faster:

| | under the tier | up front | built ahead of time |
|---|---|---|---|
| `bv2string` | 1.12 [1.12 1.12] | 1.12 [1.11 1.12] | 1.08 [1.08 1.08] |
| `maze` | 1.02 [1.01 1.02] | 1.01 [1.02 1.01] | 1.01 [1.01 1.01] |

Every other program 0.97-1.03 in each column, but `lattice` under the tier, 0.83 [0.93 0.74],
unsteady again, the other way, and 1.00 compiled up front and ahead of time. By class, vectors
1.02-1.03, `bv2string`'s, the rest 0.99-1.00. In the code-generation benchmark, a quotient of small
integers 3.1 ns in both, A's 3.7; beyond 2^31, 4.0 against B's 3.4, the tests of 32 bits failing
before `Math.trunc`, and A's 6.9; a digit and the rest, `remainder` and `quotient` by 10, 0.7
against 0.9-1.0. The groups without a division moved within their noise, B's first pass of the
record constructors alone slower.

## Files

- `safari_time.mjs`: times pages in Safari over WebDriver, `node safari_time.mjs <root> <port>
  <rounds> <page>...`, each page as `profile_page.mjs` of `../firefox-profiles-2026-11-27/` writes
  it.
- `safari_sample.sh`: samples Safari's web content process while a page runs in it.
- `rewrite_quotient.mjs`: the trial's rewriting of a build's quotients as `Math.trunc`;
  `rewrite_int32.mjs`, as `| 0` of 32-bit integers.
- `build_ahead.mjs`: builds a program of the suite in a copy of the tree, as the column of the
  program built ahead of time does, `node build_ahead.mjs <copy> <program> <dir>`.
- `run.sh`: the timing runs on V8; the first's records `A-1.jsonl` and the rest and
  `codegen-*.json`, the second's the same in `int32/`.
