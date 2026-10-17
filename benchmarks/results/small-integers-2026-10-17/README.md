# Small integers, tested as 32-bit integers first, 2026-10-17

Task 124. A sum or difference compiled inline was tested as two numbers whose result needs no
deciding -- `typeof` of each, then `Number.isInteger` and `Number.isSafeInteger` calls on the result
and the operands -- and that test, not its presence, was what kept small integers behind plain
JavaScript: V8 kept the values as doubles through it. The test now has, as an alternative within the
one condition, that both operands are integers of 32 bits, `typeof x === 'number' && (x | 0) === x`,
whose sum or difference is a safe integer; and a safe exact integer constant is asked nothing
(`numeric-arithmetic` and `small-integers-test` in `src/compiler/inline.scm`).

Each part was measured in a copy of the repository at the commit before, `5b65e5c` (`base`), and in
the working tree, run in turn, on an Apple M1 Pro on mains power, at load 1.3 to 2.5.

## The suite (`suite/`)

The whole canonical suite, under the tier and built ahead of time, two rounds each side, and
interpreted, one; then `run_tier.js --set all`, two rounds each (`run.sh`; `node table.mjs .` prints
the comparison). Of the form before the constants were folded, which only shortens the test of a
constant operand (`folded/`, below).

| configuration | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| tier | 1.01x | 1.10x | 1.02x | 1.01x | 1.01x | 1.05x | 1.00x | 1.00x |
| built ahead of time | 1.01x | 1.11x | 1.00x | 1.01x | 1.01x | 1.06x | 0.98x | 1.01x |
| interpreted | 1.00x | 1.04x | 1.02x | 1.01x | 1.00x | 0.98x | 0.99x | 1.00x |

Under the tier `sum` 1.28x, `array1` 1.17x, `nqueens` 1.16x, `fib` 1.10x; built ahead of time `sum`
1.29x, `array1` 1.28x, `nqueens` 1.15x, `fib` 1.10x. No program under the tier below 0.98x; built
ahead of time the string class's 0.98x is `slatex`, one of whose rounds read 34.9 ms against 29.3.
Interpreted, one round each side, the classes 0.98x to 1.04x.

## The forms (`forms/`)

Three versions in turn, two rounds each, on eighteen programs -- the floats', the small integers', and
two that had read slower -- under the tier and built ahead of time: before (`base`); the 32-bit test
as a conditional of its own before the general one (`v1`); the 32-bit test, then the runtime's
operation, with no general test inline (`v2`). `node three.mjs .` prints them.

| | tier, fixnum | tier, flonum | built, fixnum | built, flonum |
|---|---|---|---|---|
| `v1` | 1.11x | 1.00x | 1.11x | 1.00x |
| `v2` | 1.13x | 0.99x | 1.12x | 1.00x |

`v2` was slower on floats outside the loops on raw doubles (`fft` 0.94x and `ray` 0.97x under the
tier) and compiled no faster though its code was shorter. `v1` made `triangl` 3-5% slower, its
procedure grown past what V8 would inline. The form shipped, the 32-bit test as an alternative within
the one condition, built ahead of time alone, seven programs, three runs each (`v3-built.txt`):
`sum` 1.29x, `nqueens` 1.16x, `fib` 1.11x, `array1` 1.22x where `v1` gave 1.09x, `triangl` 1.00x
where `v1` gave 0.97x, `fft` 1.00x, and `ray` 0.92-0.93 s in all three.

## The constants folded (`folded/`)

The form shipped against `base`: `run_tier.js --set all`, three rounds each, then the eighteen
programs, two rounds each (`node two.mjs .`). Under the tier fixnum 1.11x, flonum 1.00x, `array1`
1.17x; built ahead of time fixnum 1.11x, flonum 1.00x, `array1` 1.27x, `triangl` 1.00x.

The sets, total ms with the tier's hooks' share in parentheses: canonical 4,392 / 4,667 / 4,401
(2,774 / 2,965 / 2,783) before and 4,522 / 4,542 / 4,519 (2,938 / 2,943 / 2,938) after; the test files
1,258 / 1,331 / 1,249 (572 / 600 / 565) and 1,315 / 1,335 / 1,318 (628 / 614 / 622); the corpus and
the page programs level. The hooks' share is what `run_tier.js` reports as compiling, and it covers
more than compiling: the hook for a top-level form takes the form back to Scheme data and looks for a
loop in it. A CPU profile of three runs of the test files found the compiler's own code 1.5% slower
(863 ms to 876) and the whole process 17,352 ms before against 17,249 after, so where the 3-6% goes
is not known.

## What is left

`sum` in the suite still takes 1.9 times plain JavaScript's time an iteration. Its loop taken out of
the runtime and run alone, in the generated form, is within 5% of plain JavaScript's; in the runtime
it takes about 1.1 ns a step against 0.6, the same at a thousand steps an iteration and at ten
thousand, so not the harness. A total beyond 2^31 fails the 32-bit test and takes the general one:
at a hundred thousand steps an iteration, 1.9 ns a step.
