# Canonical R7RS benchmark results

First run of the vendored Gabriel/Gambit/Larceny suite, 2026-09-18, darwin/arm64, Node v24.11.1,
against the Stage 2b increment 1b implementation. Methodology, provenance and sizing are in
[benchmarks/r7rs/README.md](../benchmarks/r7rs/README.md).

Reproduce with:

```bash
npm run benchmark:r7rs
```

```bash
npm run benchmark:r7rs-implementations
```

**Results are reported per workload class and never blended into one number.** There is no average
Scheme program to weight the classes against, so a single figure would bake a guess about an unknown
target workload into every future decision — which is exactly how the eight microbenchmarks in
`benchmarks/programs/` came to report a 12x that turned out to be 1.39x on real code.

---

## Taking stock, 2026-12-07

The ninth stocktake, two days after the eighth. It was taken after task 179, Phases 5 and 6, and P7.2 of
[new_compiler_optimizer_plan.md](new_compiler_optimizer_plan.md), 19 commits in all, and it reports the
canonical and the modern programs apart and then together, as the eighth did. The programs, sizes,
method and machine are as on 2026-12-05 (below), and every other Scheme is the same version. The run was
at commit `d2f8d86`, from 21:33 on 2026-12-07, for four hours and forty minutes, on mains power and
awake throughout. The one-minute load was 1.5 at the median run's end and 2.2 or less for nine runs in
ten. Four programs were measured again afterwards, the later cells replacing the earlier (under
*Coverage*). Every run is in [benchmarks/results/stock-2026-12-07.jsonl](../benchmarks/results/stock-2026-12-07.jsonl)
(7,383 runs; 1,328 cells, 1,241 once the cells measured again replace the first), the report beside it
as [stock-2026-12-07.md](../benchmarks/results/stock-2026-12-07.md), and the charts as
[stock-2026-12-07.html](../benchmarks/results/stock-2026-12-07.html). Plain JavaScript is the faithful
translations of 2026-12-06 (below), here measured in the stocktake itself for the first time.

### What moved since 2026-12-05

Ours, by class: 2026-12-05's time over this run's, so above 1 is faster now. `sjscompiler` is left
out of the canonical rows: it is the compiler compiling its own lowering pass, which changed with the
phases, so every other Scheme takes 0.94-1.04 times as long on it as on 2026-12-05, and ours compiled
0.73-0.78 times.

| class | nothing compiled | interpreted | tier | up front | built ahead |
|---|---|---|---|---|---|
| call | 1.91 | 2.04 | 1.38 | 1.28 | 1.37 |
| fixnum | 2.46 | 2.78 | 1.29 | 1.30 | 1.28 |
| bignum | 1.82 | 2.04 | 1.02 | 1.03 | 1.03 |
| flonum | 2.31 | 2.53 | 2.30 | 2.28 | 2.25 |
| list | 2.19 | 2.17 | 1.29 | 1.25 | 1.32 |
| vector | 1.99 | 2.10 | 1.04 | 1.04 | 1.06 |
| string | 1.76 | 1.54 | 1.12 | 1.12 | 1.14 |
| continuation | 1.40 | 1.58 | 2.69 | 2.67 | 3.16 |
| modern: call | 2.16 | 1.70 | 1.31 | 1.32 | 1.29 |
| modern: fixnum | 1.41 | 1.90 | 1.30 | 1.30 | 1.18 |
| modern: list | 1.94 | 2.12 | 1.28 | 1.29 | 1.20 |
| modern: string | 2.05 | 2.61 | 1.09 | 1.10 | 1.11 |

`main`'s interpreter, which nothing since has changed, is within 1% in every class, and every other
Scheme within 3%, but for Kawa's strings, 1.09, and its one modern fixnum program, 0.94. Plain
JavaScript is within 1% of its own run of 2026-12-06 in every class but strings, 0.98.

- **Interpreted, 1.4-2.8 times faster in every class:** P7.2. With nothing compiled, where the
  libraries are interpreted too, every program is faster, most 1.8-2.6 times: `mbrotZ` 3.6, `fft` 3.5,
  `mbrot` 3.4 and `paraffins` 3.0 the most, `ctak` 1.14, `string` 1.17, `fibc` 1.22 and `pi` 1.31 the
  least. `equal` runs with nothing compiled, in 124 s,
  where on 2026-12-05 it was over the three-minute budget.
- **Floats, 2.25-2.30 times faster compiled:** P6.4's procedures and loops on raw doubles. `ray`
  8.6-9.4 times, `mbrotZ` 6.6-7.4, `fft` 5.1, `nucleic` 2.5-2.6 and `simplex` 1.9; `fibfp`, `sumfp`,
  `mbrot` and `pnpoly` within 5%.
- **Continuations, 2.7-3.2 times faster compiled:** P6.2, a `call/cc` whose continuation only
  escapes compiled as a region. `fibc` about 10 times, `ctak` 1.56-1.58 under the tier and up front
  and 2.45 built ahead, `dynamic` 1.22-1.26.
- **Calls, fixnums and lists, 1.25-1.38 times faster compiled:** task 179's global read, which undid
  2026-12-05's regression, and P5.1-P5.3's procedures written where they are called. `diviter`
  2.3 under the tier and built ahead, `deriv` 1.6-1.75, `conform` 1.5-1.8, `takl` 1.4, `primes`,
  `puzzle`, `maze` and `divrec` 1.4-1.5; of the modern programs, `modular-adt` 1.53-1.56.

### The canonical programs

The 51 programs of upstream's suite and `sjscompiler`, 52 in all.

#### Our progression

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| call | 4.50x [4.48-4.54] (8) | 1.24x [1.23-1.25] (8) | 77.1x [76.8-77.8] (8) | 0.92x [0.92-0.95] (8) | 1.14x [1.11-1.15] (8) | 454.9x [451.1-458.2] (8) |
| fixnum | 5.95x [5.91-6.01] (4) | 1.14x [1.12-1.15] (4) | 161.4x [159.7-163.4] (4) | 1.00x [1.00-1.01] (4) | 1.02x [1.00-1.02] (4) | 1114.1x [1092.3-1122.1] (4) |
| bignum | 42.9x [42.8-44.3] (2) | 1.16x [1.13-1.17] (2) | 3.10x [3.08-3.11] (2) | 1.00x [1.00-1.01] (2) | 0.99x [0.99-0.99] (2) | 153.3x [153.1-154.2] (2) |
| flonum | 5.73x [5.69-5.75] (9) | 1.11x [1.10-1.12] (9) | 181.3x [179.9-182.7] (9) | 1.01x [1.00-1.01] (9) | 1.03x [1.02-1.03] (9) | 1194.1x [1188.5-1196.4] (9) |
| list | 4.44x [4.42-4.46] (15) | 1.76x [1.75-1.77] (18) | 50.5x [50.2-50.7] (18) | 1.05x [1.04-1.05] (18) | 1.07x [1.06-1.08] (18) | 484.1x [480.4-485.3] (15) |
| vector | 38.2x [37.7-38.7] (2) | 1.08x [1.07-1.10] (4) | 74.8x [73.3-75.6] (4) | 1.03x [1.01-1.04] (4) | 1.03x [1.02-1.05] (4) | 4116.8x [4030.4-4162.6] (2) |
| string | 0.38x [0.37-0.38] (2) | 2.97x [2.95-3.15] (4) | 4.57x [4.53-4.59] (4) | 1.01x [1.00-1.02] (4) | 1.02x [0.99-1.03] (4) | 2.78x [2.73-2.80] (2) |
| continuation | 4.08x [3.92-4.12] (3) | 1.69x [1.66-1.75] (3) | 17.4x [17.2-19.4] (3) | 1.03x [0.92-1.04] (3) | 1.27x [1.27-1.29] (3) | 156.9x [155.9-158.5] (3) |

From `main`'s interpreter to nothing compiled is 4.1-6.0 times in every class but bignums, vectors and
strings, from 2.0-2.9. From the interpreter to the tier is less than on 2026-12-05 in every class but continuations,
because the interpreter is the faster: calls 77x from 114, fixnums 161 from 347, lists 50.5 from 85.4,
vectors 74.8 from 151. Continuations are 17.4 from 10.2, by P6.2. The tier is within 1.05 of up front in
every class but calls, where it is the faster, 0.92: `diviter` alone, whose up front cell is in the
slower of the two states task 182 records (under *What else it showed*). Built ahead of time is within
1.07 of up front in every class but calls, 1.14, and continuations, 1.27 from 1.08, by `ctak`. From
`main`'s interpreter to built ahead of time, floats are 1,194x from 533, continuations 157 from 49, calls
455 from 332, fixnums 1,114 from 869 and lists 484 from 382.

#### The groups

Interpreted, P7.2 moved ours against every interpreter. With nothing compiled, as `--no-compile`,
the REPL and its debugger run, ours takes 0.17-0.60 of BiwaScheme's time by class, from 0.42-0.79, 4.7-12.7
times Gambit's interpreter's, from 9.3-18.2, and 11-45 times Petite Chez's, from 19-66, bignums apart.
The program interpreted (`sjs-interp`) runs in 0.15-0.48 of BiwaScheme's time, from 0.41-0.71, 1.3-7.5
times Gambit's interpreter's, from 2.7-14.4, and 2.2-28 times Petite Chez's, from 4.4-58. Against
Racket's interpreter mode it is 0.71-2.86, and faster on strings.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 2.73x [2.69-2.73] (8) | 1.21x [1.21-1.22] (8) | 0.42x [0.41-0.42] (8) |
| fixnum | 1.35x [1.35-1.36] (4) | 0.73x [0.72-0.73] (4) | 0.21x [0.20-0.21] (4) |
| bignum | 0.71x [0.71-0.71] (2) | 2.83x [2.80-2.85] (2) | 0.0012x [0.0012-0.0013] (2) |
| flonum | 0.46x [0.46-0.46] (9) | 0.19x [0.19-0.19] (9) | 0.073x [0.073-0.073] (9) |
| list | 1.63x [1.62-1.64] (18) | 1.51x [1.51-1.52] (17) | 0.26x [0.26-0.26] (16) |
| vector | 1.35x [1.33-1.36] (4) | 1.17x [1.15-1.18] (4) | 0.18x [0.18-0.18] (4) |
| string | 0.59x [0.56-0.59] (4) | 0.86x [0.85-0.88] (4) | 0.38x [0.38-0.38] (3) |
| continuation | 1.86x [1.66-1.87] (3) | 0.22x [0.20-0.22] (3) | 0.13x [0.12-0.13] (3) |

Faster than Racket's JIT on floats now, 0.46 of its time from 1.06, as well as bignums and strings, and
closer to it on calls (2.73 from 3.77), fixnums (1.35 from 1.74), lists (1.63 from 2.11) and
continuations (1.86 from 5.00). Faster than compiled Guile on fixnums, floats, strings and
continuations, and within 1.21 of it on calls, 1.51 on lists. Faster than Kawa in every class.

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.40x [0.39-0.41] (8) | 0.28x [0.28-0.28] (8) | 1.57x [1.55-1.58] (7) |
| fixnum | 0.14x [0.14-0.15] (4) | 0.23x [0.23-0.24] (4) | 1.63x [1.61-1.66] (4) |
| bignum | 0.014x [0.013-0.014] (2) | 0.0084x [0.0083-0.0084] (2) | 1.43x [1.42-1.43] (2) |
| flonum | 0.048x [0.047-0.049] (9) | 0.17x [0.17-0.17] (9) | 2.63x [2.63-2.64] (8) |
| list | 0.17x [0.17-0.17] (15) | 0.15x [0.14-0.15] (18) | 2.54x [2.53-2.56] (12) |
| vector | 0.12x [0.12-0.13] (3) | 0.17x [0.16-0.17] (4) | 1.88x [1.87-1.91] (3) |
| string | 0.066x [0.065-0.068] (4) | 0.013x [0.013-0.013] (4) | 2.70x [2.65-2.73] (3) |
| continuation | 0.18x [0.18-0.19] (3) | 0.044x [0.043-0.044] (3) |  |

Faster than Gambit's JavaScript and Hoot in every class, and further ahead in floats (0.048 and 0.17 of
their time, from 0.11 and 0.37), continuations (0.18 and 0.044, from 0.58 and 0.14), calls and lists.
Hoot is faster on one program now, `cpstak`, 0.39 ms to our 1.24, where on 2026-12-05 it was four. Against
plain JavaScript's faithful translations, ours built ahead takes 1.43-2.70 times its time by class,
from 1.47-5.83 on 2026-12-06: floats 2.63 from 5.83, calls 1.57 from 2.22, fixnums 1.63 from 2.08,
lists 2.54 from 3.12.

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 2.91x [2.88-2.94] (8) | 3.59x [3.57-3.61] (8) | 2.96x [2.95-2.98] (8) |
| fixnum | 1.38x [1.38-1.41] (4) | 1.56x [1.55-1.59] (4) | 1.56x [1.54-1.59] (4) |
| bignum | 0.72x [0.71-0.72] (2) | 0.86x [0.86-0.86] (2) | 0.64x [0.63-0.64] (2) |
| flonum | 0.49x [0.49-0.49] (9) | 0.59x [0.58-0.59] (9) | 0.66x [0.66-0.66] (9) |
| list | 2.19x [2.18-2.21] (18) | 3.58x [3.57-3.60] (18) | 2.81x [2.80-2.83] (18) |
| vector | 1.54x [1.53-1.56] (4) | 2.55x [2.53-2.58] (4) | 1.11x [1.10-1.12] (4) |
| string | 0.59x [0.59-0.61] (4) | 1.53x [1.49-1.58] (4) | 1.64x [1.62-1.71] (4) |
| continuation | 1.72x [1.70-1.73] (3) | 7.32x [7.25-7.35] (3) | 2.40x [2.37-2.41] (3) |

Floats are now faster than all three, 0.49-0.66 of their time, from 1.10-1.49; with bignums, and
strings against Racket, that makes three classes where ours built ahead is the faster. Closer to all
three in every other class: calls 2.91-3.59 from 3.99-4.92, fixnums 1.38-1.56 from 1.77-2.00, lists
2.19-3.58 from 2.88-4.69, and continuations 1.72-7.32 from 5.43-23.2.

### The modern programs

`modular-adt` (records and `case-lambda`; a call), `values-pipeline` (multiple values; fixnums),
`lazy-streams` (promises; calls), `hash-text` (SRFI 125's hash tables and SRFI 152's strings; strings)
and `symbolic-rewriter` (SRFI 241's `match`; lists), as on 2026-12-05. With one or two programs a
class, a class's figure here is a program's.

#### Our progression

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| call | 3.47x [3.44-3.52] (2) | 1.62x [1.58-1.63] (2) | 29.8x [29.5-30.3] (2) | 1.00x [0.98-1.01] (2) | 1.02x [1.00-1.04] (2) | 170.6x [166.9-171.3] (2) |
| fixnum | 5.57x [5.53-6.96] (1) | 1.33x [1.06-1.35] (1) | 138.1x [130.0-138.3] (1) | 1.00x [0.99-1.06] (1) | 0.88x [0.87-0.93] (1) | 904.4x [888.2-954.2] (1) |
| string | 22.2x [22.0-22.8] (1) | 6.40x [6.17-6.44] (1) | 9.01x [8.94-9.34] (1) | 1.01x [1.00-1.02] (1) | 1.04x [1.02-1.05] (1) | 1339.8x [1322.3-1361.1] (1) |
| list |  | 1.50x [1.48-1.54] (1) | 95.3x [93.0-96.2] (1) | 0.99x [0.99-1.00] (1) | 1.02x [1.02-1.03] (1) |  |

The tier is within 1.01 of up front on all five, as before. Built ahead of time is within 1.05 of up
front on four and slower on `values-pipeline`, 0.88 from 0.97. `main` still cannot run
`symbolic-rewriter`, so its list row is empty.

#### The groups

`sjs-interp`, the program interpreted, runs in 0.56-7.4 times Gambit's interpreter's time, from 1.5-13.9,
and 0.98-16.4 times Petite Chez's, from 2.6-31.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 1.48x [1.46-1.48] (2) | 1.24x [1.13-1.24] (2) | 0.35x [0.34-0.36] (2) |
| fixnum | 0.33x [0.32-0.35] (1) | 0.48x [0.47-0.51] (1) | 0.057x [0.055-0.060] (1) |
| string | 0.61x [0.60-0.61] (1) | 0.20x [0.20-0.21] (1) | 0.26x [0.26-0.26] (1) |
| list | 0.91x [0.91-0.92] (1) | 1.94x [1.93-1.96] (1) | 0.40x [0.39-0.41] (1) |

`symbolic-rewriter` is now faster under the tier than under Racket's JIT, 0.91 from 1.17.

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.21x [0.21-0.22] (2) | 0.091x [0.090-0.093] (2) | 10.5x [10.5-10.7] (2) |
| fixnum | 0.056x [0.052-0.059] (1) | 0.19x [0.18-0.20] (1) | 1.82x [1.72-1.85] (1) |
| string | 0.026x [0.026-0.027] (1) | 0.042x [0.042-0.043] (1) | 1.60x [1.59-1.63] (1) |
| list | 0.12x [0.11-0.12] (1) | 0.37x [0.37-0.38] (1) | 2.92x [2.91-3.20] (1) |

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 1.77x [1.75-1.82] (2) | 6.94x [6.90-7.11] (2) | 2.86x [2.84-2.93] (2) |
| fixnum | 0.39x [0.37-0.39] (1) | 1.22x [1.16-1.24] (1) | 0.58x [0.55-0.59] (1) |
| string | 0.74x [0.73-0.75] (1) | 0.92x [0.91-0.93] (1) | 0.81x [0.80-0.82] (1) |
| list | 1.84x [1.80-1.85] (1) | 4.54x [4.53-4.55] (1) | 2.19x [2.18-2.19] (1) |

Program by program, built ahead of time, against Chez's time:
- **`hash-text`:** faster than Chez now, 0.92 from 1.02, and than Racket and Gambit's C.
- **`values-pipeline`:** 1.22 from 1.44, and faster than Racket and Gambit's C.
- **`symbolic-rewriter`:** 4.54 from 5.47, and **`lazy-streams`** 5.11 from 5.59.
- **`modular-adt`:** 9.4 from 14.4, the furthest of the five still: its records and `case-lambda`, and
  12.9 times plain JavaScript's class instances, from 19.8.

### Both suites together

The 57 programs, the canonical and the modern, in their classes: never one figure over all of them.
The modern programs add two calls, a fixnum, a string and a list to the canonical classes; the other
four classes are as the canonical programs have them.

#### Our progression

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| call | 4.27x [4.26-4.31] (10) | 1.31x [1.30-1.32] (10) | 63.8x [63.5-64.3] (10) | 0.94x [0.93-0.96] (10) | 1.12x [1.09-1.12] (10) | 373.9x [370.7-375.9] (10) |
| fixnum | 5.87x [5.84-6.16] (5) | 1.18x [1.12-1.19] (5) | 156.4x [154.2-158.0] (5) | 1.00x [1.00-1.01] (5) | 0.99x [0.97-1.00] (5) | 1068.6x [1051.4-1079.3] (5) |
| bignum | 42.9x [42.7-44.3] (2) | 1.16x [1.13-1.17] (2) | 3.10x [3.07-3.11] (2) | 1.00x [1.00-1.01] (2) | 0.99x [0.99-0.99] (2) | 153.3x [153.1-154.1] (2) |
| flonum | 5.73x [5.69-5.76] (9) | 1.11x [1.10-1.12] (9) | 181.3x [179.9-182.7] (9) | 1.01x [1.00-1.01] (9) | 1.03x [1.02-1.03] (9) | 1194.1x [1188.2-1196.8] (9) |
| list | 4.44x [4.42-4.46] (15) | 1.75x [1.74-1.75] (19) | 52.2x [51.9-52.4] (19) | 1.04x [1.04-1.05] (19) | 1.07x [1.06-1.07] (19) | 484.1x [480.1-485.1] (15) |
| vector | 38.2x [37.7-38.7] (2) | 1.08x [1.07-1.11] (4) | 74.8x [73.3-75.8] (4) | 1.03x [1.02-1.04] (4) | 1.03x [1.02-1.04] (4) | 4116.8x [4029.1-4162.6] (2) |
| string | 1.47x [1.46-1.48] (3) | 3.47x [3.44-3.63] (5) | 5.24x [5.20-5.27] (5) | 1.01x [1.00-1.02] (5) | 1.03x [1.00-1.03] (5) | 21.8x [21.5-22.0] (3) |
| continuation | 4.08x [3.91-4.12] (3) | 1.69x [1.67-1.75] (3) | 17.4x [17.2-19.4] (3) | 1.03x [0.92-1.04] (3) | 1.27x [1.27-1.29] (3) | 156.9x [155.9-158.7] (3) |

#### The groups

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 2.41x [2.38-2.42] (10) | 1.22x [1.19-1.22] (10) | 0.41x [0.40-0.41] (10) |
| fixnum | 1.02x [1.02-1.03] (5) | 0.67x [0.67-0.68] (5) | 0.16x [0.16-0.16] (5) |
| bignum | 0.71x [0.71-0.71] (2) | 2.83x [2.80-2.85] (2) | 0.0012x [0.0012-0.0013] (2) |
| flonum | 0.46x [0.46-0.46] (9) | 0.19x [0.19-0.19] (9) | 0.073x [0.073-0.073] (9) |
| list | 1.58x [1.57-1.59] (19) | 1.54x [1.53-1.54] (18) | 0.26x [0.26-0.27] (17) |
| vector | 1.35x [1.33-1.37] (4) | 1.17x [1.15-1.18] (4) | 0.18x [0.18-0.18] (4) |
| string | 0.59x [0.57-0.60] (5) | 0.65x [0.64-0.66] (5) | 0.34x [0.34-0.35] (4) |
| continuation | 1.86x [1.66-1.87] (3) | 0.22x [0.20-0.22] (3) | 0.13x [0.12-0.13] (3) |

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.35x [0.35-0.36] (10) | 0.23x [0.22-0.23] (10) | 2.39x [2.38-2.41] (9) |
| fixnum | 0.12x [0.11-0.12] (5) | 0.22x [0.22-0.23] (5) | 1.66x [1.65-1.69] (5) |
| bignum | 0.014x [0.013-0.014] (2) | 0.0084x [0.0083-0.0084] (2) | 1.43x [1.42-1.43] (2) |
| flonum | 0.048x [0.047-0.049] (9) | 0.17x [0.17-0.17] (9) | 2.63x [2.63-2.64] (8) |
| list | 0.17x [0.17-0.17] (16) | 0.15x [0.15-0.15] (19) | 2.57x [2.55-2.60] (13) |
| vector | 0.12x [0.12-0.13] (3) | 0.17x [0.16-0.17] (4) | 1.88x [1.87-1.91] (3) |
| string | 0.055x [0.054-0.056] (5) | 0.016x [0.016-0.017] (5) | 2.37x [2.33-2.39] (4) |
| continuation | 0.18x [0.18-0.19] (3) | 0.044x [0.043-0.044] (3) |  |

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 2.64x [2.62-2.66] (10) | 4.09x [4.08-4.13] (10) | 2.94x [2.93-2.97] (10) |
| fixnum | 1.07x [1.06-1.09] (5) | 1.49x [1.47-1.51] (5) | 1.28x [1.26-1.30] (5) |
| bignum | 0.72x [0.71-0.72] (2) | 0.86x [0.86-0.86] (2) | 0.64x [0.63-0.64] (2) |
| flonum | 0.49x [0.49-0.49] (9) | 0.59x [0.58-0.59] (9) | 0.66x [0.66-0.66] (9) |
| list | 2.17x [2.16-2.19] (19) | 3.62x [3.61-3.64] (19) | 2.77x [2.76-2.79] (19) |
| vector | 1.54x [1.53-1.56] (4) | 2.55x [2.53-2.58] (4) | 1.11x [1.10-1.12] (4) |
| string | 0.62x [0.62-0.64] (5) | 1.38x [1.35-1.42] (5) | 1.42x [1.41-1.47] (5) |
| continuation | 1.72x [1.70-1.73] (3) | 7.32x [7.25-7.35] (3) | 2.40x [2.37-2.41] (3) |

With the modern programs, each class moves as its programs pull it:
- **Calls:** closer to Racket's JIT under the tier, 2.41 from 2.73, by `modular-adt` and `lazy-streams`,
  and further from Chez built ahead, 4.09 from 3.59, by `modular-adt`'s 9.4.
- **Fixnums:** level with Racket's JIT under the tier, 1.02, and with Racket built ahead, 1.07, by
  `values-pipeline`.
- **Strings:** 1.38 times Chez's from 1.53, by `hash-text`.

### Over time, against Chez

From this stocktake on, the report and the charts also follow each configuration of ours from one
stocktake to the next, against Chez compiled: the same version, 10.4.1, in all nine stocktakes, and
timed on every program in each. The fastest other Scheme on each program would say more about where
ours stands, but it moves too: Gambit's upgrade from 4.9.5 to 4.9.8 between 2026-11-07 and 2026-11-24
made `main`'s interpreter, unchanged, look up to a tenth slower against it. Each step between two
stocktakes is measured over the programs both have, so the programs that joined later, and `equal`,
whose Chez time in the first stocktake was divided by a repetition count the program ignores, move no
line. `main`'s interpreter, the same commit throughout, stays within 3% of its first figure in six
classes, and within 5% on strings and 12% on vectors, two programs each: the noise between stocktakes.

Of the canonical programs, ours over Chez at the first stocktake and at this one:

| class | interpreted | compiler tier | built ahead of time |
|---|---|---|---|
| call | 617 → 292 | 7.61 → 3.78 | 6.16 → 3.59 |
| fixnum | 730 → 256 | 4.54 → 1.59 | 3.77 → 1.56 |
| bignum | 5.47 → 2.64 | 0.91 → 0.85 | 0.90 → 0.86 |
| flonum | 282 → 110 | 2.39 → 0.61 | 2.19 → 0.59 |
| list | 456 → 202 | 10.8 → 4.00 | 7.04 → 3.58 |
| vector | 437 → 203 | 9.68 → 2.71 | 6.89 → 2.55 |
| string | 15.7 → 7.21 | 4.16 → 1.58 | 3.95 → 1.53 |
| continuation | 277 → 167 | 49.2 → 9.61 | 36.3 → 7.32 |

The interpreted figures moved little before P7.2, in this stocktake, but for strings at 2026-12-05;
the compiled ones fell in steps, most at 2026-10-16, 2026-11-27, 2026-12-05 for strings, and this
stocktake. The modern programs have two stocktakes so far. Every point is in the report's *Scheme-JS
over time*, and the charts draw them, the interpreters and the compiled configurations each on its
own scale.

### What else it showed

- **The tier against compiling up front:** `diviter` 0.53, below; `compiler` 1.47 and `sjscompiler`
  1.24 an iteration, each at unequal counts (R166); then `dynamic` 1.13, `matrix` 1.10 and `peval` 1.08.
  Every other program is within 1.07.
- **`diviter` up front is in the slower of two states, in every process.** It took 3.0 µs an iteration
  up front, against 1.60 under the tier and 1.58 built ahead; on 2026-12-05 all three were 3.6-3.8. Six
  more processes afterwards took 2.8-3.4 µs up front, at the stocktake's count and the tier's, and the
  tier 1.6.
  This is task 182, now in its slow state every time: it makes the call class's tier over up front 0.92.
- **`ctak` is bimodal by process,** in three of our columns. With nothing compiled, a process runs at
  0.078 or 0.105 s an iteration: the first measurement got the faster in five processes of six, the
  second the slower in all five, and ten more afterwards four and six. Under the
  tier and up front a process runs at 0.011 or 0.0153. On 2026-12-05 every process was in one state.
  Each cell reported is the median, so the slower state.
- **In-process against the build**, up front over built ahead of time: `diviter` 1.91 (above), `ctak`
  1.78 from 1.13, `conform` 1.29, `takl` and `fibc` 1.16, `scheme` and `equal` 1.13. Built ahead is the
  slower on `values-pipeline`, 0.88.
- **Against the native compilers, built ahead of time,** against Chez's time: `string` 0.15, `mbrot`
  0.17, `sumfp` 0.21, `mbrotZ` 0.39, `sum` 0.44, `fft` and `ray` 0.54, `fibfp` and `pi` 0.60, `hash-text`
  0.92. The furthest are `ctak` 14.3 from 35.2, `modular-adt` 9.4 from 14.4, `cpstak` 9.0, `dynamic`
  7.3, `read1` 6.4, `graphs` 5.6 and `scheme` 5.5; `fibc` is 3.7 from 38.2.
- **Against plain JavaScript, program by program:** closest `sumfp` 0.73 (V8's tiering, 2026-12-06),
  `string` 1.01, `fibfp` 1.07, `pi` 1.08, `divrec` and `primes` 1.12, `mbrotZ` 1.15. Furthest
  `modular-adt` 12.9, `pnpoly` 9.7, `lazy-streams` 8.5, `fft` 7.0 from 35.7, `ray` 5.7 from 49.3,
  `read1` 5.3.

### Coverage and caveats

Every configuration of ours ran every program, but for `main`'s seven failures and `equal` over its
budget, as before. `equal` with nothing compiled now runs, in 124 s.

Of the other Schemes, every cell ran or failed as on 2026-12-05 but one: LIPS runs `mbrot`, in 177 s,
three seconds inside the budget, so it runs 30 of the 57. Every other count is 2026-12-05's: Gambit's C
and interpreter, Racket's three modes, Chez, Petite Chez and Hoot all 57; Chibi and Guile 56; Kawa 54;
Gambit's JavaScript 53; BiwaScheme 32; plain JavaScript 44, the programs translated.

Measured again afterwards, at a median load of 1.7, but for a spike to 7.9 during `chudnovsky`'s
measurement:
- **`pi`, `chudnovsky` and `peval`,** whose runs saw load to 5.1, 5.4 and 4.8, the last with a median
  of 3.9.
- **`ctak`,** which saw load to 16, since it runs after `slatex`, which raises the load to 15 itself as
  it writes its files.

All four came back within 0.2% of the first at the median over the 22 columns, and the spike, seen in
both runs of the bignum programs, moved none of `chudnovsky`'s figures. Of single cells, Gambit's
JavaScript `pi` and Kawa's `chudnovsky` moved by 13-14%, and our `ctak` with nothing compiled by 25%,
in its two states (above). Unsteady cells of ours, spread above 1.15: `ctak` under the tier, `diviter`
up front, and `slatex` and `values-pipeline` with nothing compiled.

The caveats are 2026-12-05's: one machine, our sizes not upstream's, the tier's compiling in its
figures, preludes for the Schemes that need them, and glue for the modern programs, from each Scheme's
own libraries where it has them.

---

## Plain JavaScript, translated faithfully, 2026-12-06

The plain-JavaScript column had seven hand-written kernels. It now has a translation of 39 of the
canonical programs and all five modern ones, each the same algorithm on the same data, under the rules
in [benchmarks/r7rs/plain_js/README.md](../benchmarks/r7rs/plain_js/README.md): a list a chain of pairs,
a vector a packed array, a record a class, a hash table a `Map`, promises in SRFI 45's three states,
multiple values an object, every self tail call a jump, integers past 2^53 `BigInt`s and the rest
numbers, and none of Scheme's checks. So the distance to it is what our compiling and Scheme's semantics
cost on the same engine, program by program. Every translation was reviewed against its Scheme, and
the rules were tightened wherever a translation was cheaper than the algorithm the Scheme states.

The column was timed on its own and joined to the eighth stocktake (below), as `sjscompiler` joined the
first: at commit `4326e87`, from 16:12 on 2026-12-06, for four minutes, on mains power, the one-minute
load 1.7 at the median run's end and 2.3 at most. Every run is in
[benchmarks/results/plain-js-2026-12-06.jsonl](../benchmarks/results/plain-js-2026-12-06.jsonl) (301
runs, 44 cells, none wrong or unsteady); [plain-js-2026-12-06.md](../benchmarks/results/plain-js-2026-12-06.md)
is the stocktake's report made again from both files, and [stock-2026-12-05.html](../benchmarks/results/stock-2026-12-05.html)
is rebuilt from both. **Every other column is the stocktake's, at `e6a1c7e`**, before task 179 and
Phase 5, which have since made ours faster on several of these programs (built ahead of time `deriv`
1.46x, `simplex` 1.70x, `takl` about 1.3x; `docs/compiler_plan.md`).

### The old kernels flattered us

On the seven programs both had, the new versions are 1.30-1.74 times faster than the old: `fib` 0.71 ms
an iteration from 0.93, `tak` 0.16 from 0.25, `nqueens` 0.44 from 0.76. The old kernels made each
procedure a closure at every call, reached through its context, which costs `fib` 1.31x by itself (0.925
ms in that shape, 0.704 as a declaration); `nqueens`'s worked on arrays. So the stocktake's figures of
ours against plain JavaScript, 1.25 on calls, 1.18 on fixnums and 0.91 on floats, were each against a
slower program than the one the Scheme states. The exception is `sumfp`, 1.30 ms from 0.94, which is V8's
tiering, not the translation: its loop runs in 0.93 ms with `--no-maglev`, and by default V8 ends in
TurboFan code compiled after Maglev's, which runs it at 1.24.

### Ours against plain JavaScript

Ours over plain JavaScript's time, by class: above 1, ours is slower. The geometric mean over the
programs both ran, how many in parentheses.

| class | canonical, ahead | canonical, up front | modern, ahead | both, ahead | 2026-12-05's kernels, ahead |
|---|---|---|---|---|---|
| call | 2.22 (7) | 2.38 | 13.6 (2) | 3.32 (9) | 1.25 (3) |
| fixnum | 2.08 (4) | 2.15 | 2.15 (1) | 2.10 (5) | 1.18 (2) |
| bignum | 1.47 (2) | 1.46 | | 1.47 (2) | |
| flonum | 5.83 (8) | 6.05 | | 5.83 (8) | 0.91 (2) |
| list | 3.12 (12) | 3.23 | 3.50 (1) | 3.15 (13) | |
| vector | 2.01 (3) | 2.07 | | 2.01 (3) | |
| string | 3.17 (3) | 3.27 | 1.79 (1) | 2.75 (4) | |

Under the tier, over both suites, ours is 1.45-6.07 times plain JavaScript's time by class, within 1.01
of up front in each. Program by program, built ahead of time:
- **Furthest:** `ray` 49.3, `fft` 35.7, `modular-adt` 19.8, `pnpoly` 9.8, `lazy-streams` 9.3, `mbrotZ`
  7.7, `simplex` 7.0, `read1` 6.7, `mazefun` 4.6, `parsing` 4.4, `takl` 4.1.
- **Closest:** `sumfp` 0.72 (V8's tiering, above), `fibfp` 1.07, `string` 1.07, `pi` 1.09, `sum` 1.28,
  `array1` 1.29, `ack` 1.37.
- **Lists,** where the plan's allocation work is: 2.35 (`paraffins`) to 4.57 (`mazefun`), `nboyer` 2.51
  and `sboyer` 3.00, `deriv` 2.98.

### The native compilers against plain JavaScript

The same ratio for the other Schemes, over both suites:

| class | chez | gambit-c | racket | sjs-ahead |
|---|---|---|---|---|
| call | 0.64 | 0.86 | 1.01 | 3.32 |
| fixnum | 1.12 | 1.31 | 1.56 | 2.10 |
| bignum | 1.67 | 2.25 | 2.00 | 1.47 |
| flonum | 4.81 | 4.35 | 5.81 | 5.83 |
| list | 0.71 | 0.93 | 1.16 | 3.15 |
| vector | 0.74 | 1.02 | 1.10 | 2.01 |
| string | 1.83 | 1.68 | 4.25 | 2.75 |

Chez is faster than V8 on the same programs written by hand in calls, lists and vectors (0.64-0.74 of
its time), and Gambit's C in calls and lists (0.86 and 0.93); in fixnums they take 1.12 and 1.31. On floats V8 is 4.4-5.8 times faster than all three, and ours is where
Racket is: a Scheme's floats are boxed where V8 keeps a double unboxed, or as a small integer where it
is integral, which the README's *Constants* notes for `ray` (22% of its time) and `simplex` (15%). So the
float class's distance is the boxing every Scheme here pays, and unboxing would take ours past the native
compilers rather than to them; on the other classes the native compilers say how much of the distance
a Scheme can close. Bignums are 1.47: both run the same `BigInt` arithmetic and the same square-root
algorithm, which is 45% of `pi`'s plain time.

### What else it showed

- **`lazy-streams` does not run in bounded space under ours.** R7RS's `delay-force` exists so that a
  loop over a lazy stream runs in bounded space. Ours fits 1,000 elements in a 64 MB heap but not
  50,000, nor 200,000 in 128 MB. The plain translation ran out of memory in the same way until the
  stream's head was released before its loop (3,000,000 elements now run in 48 MB): a JavaScript frame
  keeps an argument alive that the Scheme's tail call releases, which is the likely holder in ours too.
  Task 183.
- **`modular-adt`,** records and `case-lambda`, is the furthest of the modern programs, 19.8 times plain
  JavaScript's class instances, where Chez is 1.37.
- **Strings flatter both columns:** V8 makes `substring` and `string-append` share their parts (sliced
  strings and ropes), so `string` and `parsing` cost less on V8 than in a Scheme that copies, ours
  included, since ours uses the same strings.

### Coverage and caveats

44 of the 57 programs have a translation. Of the 13 without: `cpstak`, whose tail calls need more
stack than a main thread has without proper tail calls; `ctak` and `fibc`, which need `call/cc`; the
large `compiler`, `sjscompiler`, `slatex`, `scheme`, `dynamic` and `nucleic`; and `conform`, `triangl`,
`equal` and `gcbench`, which no batch included. Every translation gives the right answer under Node,
SpiderMonkey, JavaScriptCore and Chrome, at the default stack size. The plain column measures V8 on
code written by hand, with V8's own quirks: integral float literals are small integers, Maglev can leave
a loop in slower code (`sumfp`), and strings share their parts. One machine, as for the stocktake.

---

## Taking stock, 2026-12-05

The eighth stocktake, a week after the seventh. It was taken after tasks 168 to 178 and Phases 1 to 4 of
[new_compiler_optimizer_plan.md](new_compiler_optimizer_plan.md), and it is the first with the five
modern programs (`benchmarks/r7rs/README.md`, *The modern programs*), which this section reports apart
from the canonical ones and with them. The canonical programs, sizes, method and machine are as on 2026-11-29
(below). The run was at commit `e6a1c7e`, from 23:18 on 2026-12-05, for four hours and three quarters, on
mains power and awake throughout. The one-minute load was 1.5 at the median run's end and 2.0 or less for
nine runs in ten. Two programs and three cells were measured again afterwards, the later cells replacing
the earlier (under *Coverage*). Every run is in [benchmarks/results/stock-2026-12-05.jsonl](../benchmarks/results/stock-2026-12-05.jsonl)
(6,877 runs, 1,250 cells), the report beside it as [stock-2026-12-05.md](../benchmarks/results/stock-2026-12-05.md),
and the charts as [stock-2026-12-05.html](../benchmarks/results/stock-2026-12-05.html), whose chips choose
the canonical programs, the modern ones or both. Every other Scheme is the version it was on 2026-11-29.

### What moved since 2026-11-29

Of the canonical programs, ours compiled, by class: 2026-11-29's time over this run's, so above 1 is
faster now. `sjscompiler` is left out: it is the compiler compiling its own lowering pass, both of which
grew with the phases, so every other Scheme takes 1.4-1.8 times as long on it as on 2026-11-29, and
ours compiled 1.03-1.08 times.

| class | tier | up front | built ahead |
|---|---|---|---|
| call | 0.97 | 0.98 | 0.98 |
| fixnum | 0.97 | 0.97 | 0.96 |
| bignum | 1.02 | 1.01 | 1.01 |
| flonum | 1.10 | 1.09 | 1.10 |
| list | 1.13 | 1.11 | 1.10 |
| vector | 1.17 | 1.18 | 1.17 |
| string | 1.92 | 1.94 | 1.90 |
| continuation | 1.14 | 1.14 | 1.16 |

Faster: `parsing` 5.7-6.0 times, 3.4-3.8 of it from joining only the range of a changed string
(`3d558ff`); `read1` 2.1, the reader scanning a buffered port's text in bulk (P2.3); `lattice` 1.9 under the tier and 1.4 up front and built ahead of time; `destruc` 1.7; `deriv`
1.6-1.7; `dynamic` 1.5-1.6; `browse` 1.5; `simplex` 1.4-1.5, whose nested loops 171 lifted out (P1.5).
The rest is tasks 169 to 176 and the phases' work, not taken apart program by program here.

Slower: the call and fixnum classes, by `takl` 0.71-0.78, `puzzle` 0.77-0.80, `fib` 0.87 and `tak`
0.93 in all three columns. Plain JavaScript's `fib` and `tak` ran as on 2026-11-29, so the machine did not
change. This is a regression, bisected afterwards in copies of the tree at eleven commits since 2026-11-29,
each compiled up front and timed in turns. The four programs ran as before up to `6c00dcc`, the last
commit before the phases. From `09db0ad`, P1.1, they were 1.08-1.42 times slower (`takl` 0.77 s to 1.10 s
for 400 iterations), and nothing since moved them. P1.1 read a global as `(C ? C.v : G())`, where it had
been `(C.v ?? G())`, so that a global holding `'()` is not resolved again at every read. Built ahead of time
and edited by hand to read `(C ?? G()).v`, the resolver returning the cell, which keeps P1.1's fix, `takl`
ran 1.31 times faster than as built, `puzzle` 1.28 and `fib` 1.15, as fast as the read before P1.1. That is
task 179. `conform` 0.88-0.92, `triangl` 0.86-0.93, `mazefun` 0.92-0.93, and `diviter` and `divrec` 0.90-0.91
(tier, built ahead) make calls through globals too, but they were not bisected.

Interpreted, within 3% in every class but strings and continuations: nothing compiled is 1.39 times
faster on strings and 1.18 on continuations, the program interpreted 1.25 and 1.04. Both are the reader:
`read1` 3.4 and 2.1, and `dynamic`, which reads its input, 1.57 and 1.08.

Every other Scheme is within 3% in every class but two. Gambit's JavaScript's bignums are 1.07, by
`pi` 1.25, unsteady both times (spreads 1.52 and 1.57). Kawa's strings are 0.91, by `slatex` 0.76,
unsteady both times (1.25 and 1.31).

### The canonical programs

The 51 programs of upstream's suite and `sjscompiler`, 52 in all.

#### Our progression

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| call | 2.35x [2.33-2.37] (8) | 1.17x [1.16-1.18] (8) | 113.6x [112.5-114.4] (8) | 1.00x [1.00-1.01] (8) | 1.07x [1.06-1.07] (8) | 331.9x [329.5-333.4] (8) |
| fixnum | 2.41x [2.39-2.44] (4) | 1.01x [1.00-1.02] (4) | 346.8x [340.5-348.6] (4) | 1.00x [0.99-1.01] (4) | 1.03x [1.03-1.03] (4) | 868.6x [862.5-874.5] (4) |
| bignum | 23.7x [23.1-23.8] (2) | 1.04x [1.04-1.07] (2) | 6.15x [6.11-6.20] (2) | 1.00x [0.99-1.00] (2) | 0.99x [0.98-0.99] (2) | 149.9x [149.3-150.5] (2) |
| flonum | 2.48x [2.47-2.50] (9) | 1.02x [1.01-1.02] (9) | 200.0x [198.6-200.9] (9) | 1.01x [1.01-1.02] (9) | 1.04x [1.03-1.04] (9) | 532.9x [528.7-535.1] (9) |
| list | 2.01x [2.00-2.02] (15) | 1.38x [1.37-1.39] (17) | 85.4x [85.1-85.7] (18) | 1.08x [1.08-1.08] (18) | 1.02x [1.02-1.02] (18) | 382.1x [380.9-383.8] (15) |
| vector | 19.1x [18.9-19.4] (2) | 1.03x [1.02-1.03] (4) | 150.9x [149.8-151.8] (4) | 1.03x [1.02-1.04] (4) | 1.02x [1.01-1.03] (4) | 4010.2x [3979.0-4041.0] (2) |
| string | 0.24x [0.24-0.24] (2) | 3.40x [3.36-3.42] (4) | 6.27x [6.01-6.35] (4) | 1.02x [1.00-1.06] (4) | 1.00x [0.98-1.02] (4) | 2.48x [2.40-2.54] (2) |
| continuation | 2.87x [2.85-2.89] (3) | 1.50x [1.49-1.51] (3) | 10.2x [10.1-10.3] (3) | 1.04x [1.03-1.05] (3) | 1.08x [1.07-1.08] (3) | 49.0x [48.7-49.4] (3) |

From the interpreter to the tier, floats are 200x from 186, lists 85.4 from 77.6, vectors 151 from 131,
strings 6.27 from 4.08 and continuations 10.2 from 9.34. Calls are 114 from 119 and fixnums 347 from
369: P1.1's global read (above). The tier is within 1.08 of up front in every class, lists from 1.10. Built
ahead of time is within 1.08 of up front in every class. From `main`'s interpreter to built ahead of time,
strings are 2.48x from 1.72.

#### The groups

`sjs-interp`, the program interpreted, runs in 0.41-0.71 times BiwaScheme's time, 2.7-14.4 times Gambit's
interpreter's and 4.4-58 times Petite Chez's, as on 2026-11-29 within 3% but for strings: 4.21 times
Gambit's interpreter's from 5.23, and 5.66 times Petite Chez's from 7.05.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 3.77x [3.75-3.81] (8) | 1.68x [1.67-1.70] (8) | 0.58x [0.57-0.59] (8) |
| fixnum | 1.74x [1.73-1.77] (4) | 0.94x [0.94-0.96] (4) | 0.27x [0.26-0.27] (4) |
| bignum | 0.72x [0.72-0.73] (2) | 2.89x [2.88-2.91] (2) | 0.0013x [0.0013-0.0013] (2) |
| flonum | 1.06x [1.05-1.06] (9) | 0.44x [0.44-0.45] (9) | 0.17x [0.17-0.17] (9) |
| list | 2.11x [2.10-2.12] (18) | 1.97x [1.97-1.98] (17) | 0.31x [0.31-0.31] (16) |
| vector | 1.41x [1.39-1.41] (4) | 1.22x [1.21-1.23] (4) | 0.19x [0.18-0.19] (4) |
| string | 0.66x [0.65-0.69] (4) | 0.98x [0.97-1.02] (4) | 0.38x [0.35-0.40] (3) |
| continuation | 5.00x [4.98-5.05] (3) | 0.60x [0.60-0.61] (3) | 0.34x [0.34-0.35] (3) |

Faster than Racket's JIT on strings, 0.66 from 1.28, and closer to it on floats (1.06 from 1.13), lists
(2.11 from 2.38), vectors (1.41 from 1.64) and continuations (5.00 from 5.63). Further from it on calls,
3.77 from 3.62, and fixnums, 1.74 from 1.67: P1.1's read. Against compiled Guile, strings are 0.98 from
1.89, lists 1.97 from 2.25 and vectors 1.22 from 1.42. Faster than Kawa in every class.

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.57x [0.55-0.57] (8) | 0.39x [0.38-0.39] (8) | 1.25x [1.24-1.26] (3) |
| fixnum | 0.18x [0.16-0.19] (4) | 0.30x [0.30-0.30] (4) | 1.18x [1.17-1.18] (2) |
| bignum | 0.015x [0.012-0.016] (2) | 0.0086x [0.0086-0.0086] (2) |  |
| flonum | 0.11x [0.11-0.11] (9) | 0.37x [0.37-0.38] (9) | 0.91x [0.91-0.91] (2) |
| list | 0.23x [0.23-0.24] (15) | 0.19x [0.19-0.19] (18) |  |
| vector | 0.13x [0.12-0.13] (3) | 0.17x [0.17-0.18] (4) |  |
| string | 0.074x [0.073-0.076] (4) | 0.015x [0.015-0.015] (4) |  |
| continuation | 0.58x [0.57-0.59] (3) | 0.14x [0.14-0.14] (3) |  |

Faster than Gambit's JavaScript and Hoot's WebAssembly in every class, and further ahead on strings
(0.074 and 0.015 of their time, from 0.14 and 0.028), lists, vectors and continuations. Against plain
JavaScript's hand-written programs, floats are 0.91 of its time as before and fixnums 1.18 from 1.22;
calls are 1.25 from 1.15, by P1.1's read. Hoot is still faster on the same single programs: `cpstak` 0.39 ms to our
1.33, `mbrotZ` 4.6 to 8.3, `fft` 3.2 to 7.1 (from 7.3) and `simplex` 0.0047 to 0.0050 (from 0.0073).

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 3.99x [3.97-4.01] (8) | 4.92x [4.87-4.94] (8) | 4.06x [4.05-4.08] (8) |
| fixnum | 1.77x [1.76-1.78] (4) | 2.00x [1.98-2.00] (4) | 1.99x [1.98-1.99] (4) |
| bignum | 0.74x [0.73-0.74] (2) | 0.89x [0.88-0.89] (2) | 0.66x [0.64-0.66] (2) |
| flonum | 1.10x [1.10-1.11] (9) | 1.32x [1.31-1.33] (9) | 1.49x [1.48-1.50] (9) |
| list | 2.88x [2.87-2.89] (18) | 4.69x [4.67-4.70] (18) | 3.68x [3.66-3.69] (18) |
| vector | 1.63x [1.61-1.64] (4) | 2.69x [2.68-2.71] (4) | 1.18x [1.17-1.18] (4) |
| string | 0.69x [0.68-0.71] (4) | 1.72x [1.68-1.78] (4) | 1.89x [1.86-1.97] (4) |
| continuation | 5.43x [5.41-5.46] (3) | 23.2x [23.1-23.3] (3) | 7.60x [7.56-7.64] (3) |

Closer to all three in floats, lists, vectors, strings and continuations. Strings are now faster than
Racket, 0.69 of its time from 1.32, and 1.72-1.89 times Chez's and Gambit's C from 3.35-3.63. Lists are
2.88-4.69 from 3.16-5.18, continuations 5.43-23.2 from 6.24-26.7. Calls and fixnums are 2-5% further
away, by P1.1's read.

### The modern programs

`modular-adt` (records and `case-lambda`; a call), `values-pipeline` (multiple values; fixnums),
`lazy-streams` (promises; calls), `hash-text` (SRFI 125's hash tables and SRFI 152's strings; strings)
and `symbolic-rewriter` (SRFI 241's `match`; lists). They are measured here for the first time, so
nothing has moved. What R7RS-small lacks, each Scheme's glue gives, from its own libraries where it has
them (`benchmarks/r7rs/README.md`, *Their glue*), so a figure against another Scheme is partly its
libraries'. With one or two programs a class, a class's figure here is a program's.

#### Our progression

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| call | 1.61x [1.59-1.62] (2) | 2.06x [2.04-2.08] (2) | 38.5x [38.3-39.0] (2) | 1.00x [0.99-1.00] (2) | 1.04x [1.03-1.04] (2) | 132.4x [131.4-133.2] (2) |
| fixnum | 3.95x [3.89-4.00] (1) | 0.98x [0.98-1.00] (1) | 202.1x [199.0-202.9] (1) | 1.00x [1.00-1.02] (1) | 0.97x [0.97-0.98] (1) | 765.5x [755.1-773.7] (1) |
| string | 10.9x [10.8-11.2] (1) | 5.03x [4.92-5.08] (1) | 21.5x [21.3-21.7] (1) | 1.00x [0.99-1.01] (1) | 1.03x [1.02-1.03] (1) | 1208.3x [1199.9-1226.3] (1) |
| list |  | 1.37x [1.33-1.38] (1) | 158.0x [156.3-162.4] (1) | 0.99x [0.98-1.00] (1) | 1.10x [1.07-1.11] (1) |  |

From the interpreter to the tier, 21.5x on strings (`hash-text`) to 202x on fixnums (`values-pipeline`).
The tier is within 1.01 of up front on all five. Built ahead of time is within 1.10 of up front, the
furthest `symbolic-rewriter`. `main` cannot run `symbolic-rewriter`, so its list row is empty: its
`guard` rejects a clause whose test is `#t`.

#### The groups

`sjs-interp`, the program interpreted, runs in 1.5-18.9 times Gambit's interpreter's time, and
2.6-31 times Petite Chez's.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 1.93x [1.91-1.94] (2) | 1.63x [1.61-1.64] (2) | 0.46x [0.45-0.47] (2) |
| fixnum | 0.42x [0.42-0.43] (1) | 0.62x [0.62-0.63] (1) | 0.078x [0.077-0.079] (1) |
| string | 0.67x [0.66-0.67] (1) | 0.22x [0.22-0.22] (1) | 0.29x [0.28-0.29] (1) |
| list | 1.17x [1.16-1.18] (1) | 2.49x [2.48-2.51] (1) | 0.51x [0.51-0.52] (1) |

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.28x [0.27-0.29] (2) | 0.12x [0.11-0.12] (2) |  |
| fixnum | 0.065x [0.062-0.066] (1) | 0.23x [0.23-0.23] (1) |  |
| string | 0.029x [0.029-0.030] (1) | 0.047x [0.047-0.047] (1) |  |
| list | 0.14x [0.14-0.15] (1) | 0.45x [0.44-0.46] (1) |  |

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 2.29x [2.28-2.30] (2) | 8.98x [8.87-9.00] (2) | 3.70x [3.67-3.71] (2) |
| fixnum | 0.45x [0.45-0.46] (1) | 1.44x [1.44-1.45] (1) | 0.68x [0.67-0.69] (1) |
| string | 0.82x [0.81-0.82] (1) | 1.02x [1.02-1.03] (1) | 0.90x [0.90-0.90] (1) |
| list | 2.19x [2.15-2.25] (1) | 5.47x [5.43-5.62] (1) | 2.63x [2.60-2.70] (1) |

Program by program, built ahead of time:
- **`values-pipeline`:** faster than Racket and Gambit's C, 0.45 and 0.68 of their time, and 1.44 times
  Chez's.
- **`hash-text`:** level with Chez, 1.02, and faster than Racket and Gambit's C, 0.82 and 0.90.
- **`lazy-streams`:** 5.6 times Chez's, and **`symbolic-rewriter`** 5.5 times.
- **`modular-adt`:** 14.4 times Chez's 0.41 ms and 1.44 times Racket's. Its records and `case-lambda` are
  the furthest of the five from the native compilers.

Under the tier, `values-pipeline` and `hash-text` are faster than Racket's JIT and compiled Guile, and
`symbolic-rewriter` 2.49 times Guile's time. On V8, all five are faster than Gambit's JavaScript
(0.03-0.41 of its time) and Hoot (0.05-0.45).

### Both suites together

The 57 programs, the canonical and the modern, in their classes: never one figure over all of them.
The modern programs add two calls, a fixnum, a string and a list to the canonical classes. The other
four classes are as the canonical programs have them.

#### Our progression

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| call | 2.18x [2.16-2.19] (10) | 1.31x [1.30-1.32] (10) | 91.5x [90.7-92.1] (10) | 1.00x [1.00-1.01] (10) | 1.06x [1.06-1.06] (10) | 276.2x [274.4-277.2] (10) |
| fixnum | 2.66x [2.64-2.68] (5) | 1.00x [1.00-1.01] (5) | 311.3x [306.4-312.7] (5) | 1.00x [1.00-1.01] (5) | 1.02x [1.02-1.02] (5) | 846.9x [841.2-852.0] (5) |
| bignum | 23.7x [23.1-23.8] (2) | 1.04x [1.03-1.07] (2) | 6.15x [6.12-6.21] (2) | 1.00x [0.99-1.00] (2) | 0.99x [0.98-0.99] (2) | 149.9x [149.3-150.4] (2) |
| flonum | 2.48x [2.47-2.50] (9) | 1.02x [1.01-1.02] (9) | 200.0x [198.5-200.9] (9) | 1.01x [1.01-1.02] (9) | 1.04x [1.03-1.04] (9) | 532.9x [528.5-535.0] (9) |
| list | 2.01x [2.00-2.02] (15) | 1.38x [1.37-1.39] (18) | 88.2x [87.9-88.5] (19) | 1.07x [1.07-1.08] (19) | 1.02x [1.02-1.03] (19) | 382.1x [380.8-383.7] (15) |
| vector | 19.1x [18.9-19.3] (2) | 1.03x [1.02-1.04] (4) | 150.9x [149.8-151.8] (4) | 1.03x [1.02-1.03] (4) | 1.02x [1.01-1.03] (4) | 4010.2x [3979.0-4042.2] (2) |
| string | 0.85x [0.85-0.87] (3) | 3.67x [3.63-3.69] (5) | 8.02x [7.75-8.11] (5) | 1.01x [1.00-1.05] (5) | 1.00x [0.99-1.02] (5) | 19.5x [19.1-19.8] (3) |
| continuation | 2.87x [2.85-2.89] (3) | 1.50x [1.48-1.51] (3) | 10.2x [10.1-10.3] (3) | 1.04x [1.03-1.05] (3) | 1.08x [1.07-1.08] (3) | 49.0x [48.7-49.4] (3) |

#### The groups

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 3.30x [3.28-3.33] (10) | 1.67x [1.66-1.68] (10) | 0.55x [0.55-0.56] (10) |
| fixnum | 1.31x [1.31-1.33] (5) | 0.87x [0.86-0.88] (5) | 0.21x [0.21-0.21] (5) |
| bignum | 0.72x [0.72-0.73] (2) | 2.89x [2.87-2.91] (2) | 0.0013x [0.0013-0.0013] (2) |
| flonum | 1.06x [1.05-1.06] (9) | 0.44x [0.44-0.45] (9) | 0.17x [0.17-0.17] (9) |
| list | 2.05x [2.04-2.05] (19) | 2.00x [1.99-2.01] (18) | 0.32x [0.32-0.32] (17) |
| vector | 1.41x [1.39-1.41] (4) | 1.22x [1.21-1.22] (4) | 0.19x [0.18-0.19] (4) |
| string | 0.66x [0.66-0.68] (5) | 0.73x [0.72-0.75] (5) | 0.35x [0.33-0.37] (4) |
| continuation | 5.00x [4.98-5.05] (3) | 0.60x [0.60-0.61] (3) | 0.34x [0.34-0.35] (3) |

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.49x [0.48-0.50] (10) | 0.31x [0.30-0.31] (10) | 1.25x [1.24-1.26] (3) |
| fixnum | 0.15x [0.14-0.15] (5) | 0.28x [0.28-0.28] (5) | 1.18x [1.17-1.18] (2) |
| bignum | 0.015x [0.012-0.016] (2) | 0.0086x [0.0086-0.0086] (2) |  |
| flonum | 0.11x [0.11-0.11] (9) | 0.37x [0.37-0.38] (9) | 0.91x [0.91-0.91] (2) |
| list | 0.23x [0.22-0.23] (16) | 0.20x [0.20-0.20] (19) |  |
| vector | 0.13x [0.12-0.13] (3) | 0.17x [0.17-0.18] (4) |  |
| string | 0.062x [0.061-0.063] (5) | 0.018x [0.018-0.019] (5) |  |
| continuation | 0.58x [0.57-0.59] (3) | 0.14x [0.14-0.14] (3) |  |

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 3.57x [3.56-3.59] (10) | 5.54x [5.51-5.56] (10) | 3.99x [3.98-4.00] (10) |
| fixnum | 1.35x [1.34-1.35] (5) | 1.87x [1.86-1.88] (5) | 1.61x [1.60-1.61] (5) |
| bignum | 0.74x [0.73-0.74] (2) | 0.89x [0.88-0.89] (2) | 0.66x [0.64-0.66] (2) |
| flonum | 1.10x [1.10-1.11] (9) | 1.32x [1.31-1.33] (9) | 1.49x [1.48-1.50] (9) |
| list | 2.84x [2.82-2.85] (19) | 4.73x [4.71-4.74] (19) | 3.62x [3.60-3.63] (19) |
| vector | 1.63x [1.61-1.64] (4) | 2.69x [2.68-2.71] (4) | 1.18x [1.17-1.18] (4) |
| string | 0.72x [0.71-0.73] (5) | 1.55x [1.52-1.59] (5) | 1.63x [1.61-1.68] (5) |
| continuation | 5.43x [5.41-5.46] (3) | 23.2x [23.1-23.3] (3) | 7.60x [7.56-7.64] (3) |

With the modern programs, each class moves as its programs pull it:
- **Calls against Racket's JIT:** 3.30 from 3.77. Under the tier `modular-adt` is 1.12 times its time
  and `lazy-streams` 3.33. Against Chez they are 5.54 from 4.92, by `modular-adt`.
- **Fixnums against Racket and Gambit's C:** 1.35 and 1.61 built ahead of time, from 1.77 and 1.99, by
  `values-pipeline`.
- **Strings against Chez:** 1.55 from 1.72.

### What else it showed

- **The tier against compiling up front:** `compiler` 2.52 times an iteration and `sjscompiler` 1.32,
  each at unequal counts (R166). Then `dynamic` 1.14, `nucleic` 1.11 and `matrix` 1.10. Every other
  program is within 1.07, `lattice` included, which was 1.41. All five modern programs are within 1.01.
- **In-process against the build**, up front over built ahead of time: `takl` 1.21, `deriv` 1.19,
  `mbrotZ` 1.16, `ray` 1.14, and `ctak`, `fibc` and `conform` 1.13; of the modern programs,
  `symbolic-rewriter` 1.10 and `modular-adt` 1.07.
- **Within reach of the native compilers on some programs.** Built ahead of time, against Chez's time:
  `string` 0.15, `mbrot` 0.17, `sumfp` 0.21, `sum` 0.45, `fibfp` 0.60, `pi` 0.61 and `hash-text` 1.02.
  The reader moved most: `parsing` 4.0 times from 22.9, `read1` 8.0 from 16.7, and `deriv` 5.3 from
  8.9. The furthest are the continuations and records: `fibc` 38.2, `ctak` 35.2, `modular-adt` 14.4,
  `compiler` 12.6, `cpstak` 9.6 and `dynamic` 9.2.

### Coverage and caveats

Every configuration of ours ran every program, with these exceptions, all as before:
- `main`'s six canonical failures, plus `symbolic-rewriter`, above;
- `equal`, over the budget for `main` and `sjs-pure`.

Of the other Schemes:
- **Gambit's C and interpreter, Racket's three modes, Chez, Petite Chez and Hoot:** all 57.
- **Gambit's JavaScript:** 53, failing three canonical programs as before.
- **Kawa:** 54, failing three canonical programs as before.
- **Chibi and Guile:** 56 each.
- **BiwaScheme:** 32. It fails `modular-adt` (its records are R6RS's), `values-pipeline` (its `syntax-rules`
  does not substitute a pattern variable inside a `lambda`) and `symbolic-rewriter`.
- **LIPS:** 29. It runs `modular-adt` and `lazy-streams`, in 55 and 132 s an iteration, and is over the
  three-minute budget on the other three.

Every canonical cell ran or failed as on 2026-11-29 but one. `sjscompiler` failed under Chez and Petite
Chez: since P4.1 the compiler uses `fold-right`, so its glue defines SRFI 1's, and Chez refuses a program
that defines what its prelude imports from R6RS. The prelude leaves `fold-right` out of R6RS's names, as it
does `cons*`, `filter`, `find` and `remove` (`c2ab2cf`); both cells were measured again, Chez at 21.7 ms an
iteration. One cell of ours was unsteady: `slatex` under the tier (spread 1.20).

Measured again afterwards:
- **`sjscompiler` under Chez and Petite Chez,** after the fix above.
- **`conform` and `ctak`,** whose runs saw load to 5.8 and 13.4 (`ctak` runs after `slatex`, which raises
  the load to 14 itself as it writes its files). Measured again at 1.2 to 2.4, from 04:10, they came back
  within 2% of the first in every column, medians 1.001 and 1.000.
- **Racket's `deriv`.** Its calibration doubled the count from readings of zero, and ran out of rounds
  at 8,000 iterations, three ticks of its millisecond clock. Racket's `deriv` is 1e-7 s an iteration, and
  on 2026-11-29 it had read one tick at 4,000. A zero now grows the count tenfold (`68b3a3b`), and the
  cell is 94 ns an iteration at about 10 million, from 99.

The caveats are 2026-10-16's: one machine, our sizes not upstream's, the tier's compiling in its
figures, and preludes for the Schemes that need them. To them the modern programs add glue: a Scheme
without SRFI 125, 133 or 241 runs portable Scheme for them, so its figure is partly that code's.

## On three engines, 2026-11-29

The comparison of 2026-11-24 (below) again, after tasks 146 to 167: every Scheme of the stocktake that
runs on JavaScript, and Hoot, run the same way on V8 (Node 24.11.1, V8 13.6), SpiderMonkey (162.0b1)
and JavaScriptCore (build 327649), the engines of Chrome, Firefox and Safari, the last two by their
shells as jsvu installs them, the same versions as before. The 52 programs of the full profile, 24
columns, 1,113 cells, at commit `ac0b719`, from 19:14 on 2026-11-29 to 00:08, the nine programs that
saw load measured again after it (below). Every run is in
[benchmarks/results/engines-2026-11-29.jsonl](../benchmarks/results/engines-2026-11-29.jsonl) (6,502
runs), the report as [engines-2026-11-29.md](../benchmarks/results/engines-2026-11-29.md).

**The figures are each Scheme against itself on another engine**, its time on SpiderMonkey or
JavaScriptCore over its time on V8, and then each of ours against itself on 2026-11-24, on each
engine. As before, the V8 columns are not quite the stocktake's: built ahead of time reads its count
from a global, which moves single programs 0.66-1.51 times from the stocktake's cells (0.955 over all
of them), and LIPS runs its ES module build. Every other Scheme's V8 cells agree with the stocktake's
within 1.5% over all its programs.

### Each Scheme on SpiderMonkey, against itself on V8

Time on SpiderMonkey over time on V8: above 1, slower than on V8. Geometric means over the programs
both ran.

| Scheme | call | fixnum | bignum | flonum | list | vector | string | continuation | programs, from-to |
|---|---|---|---|---|---|---|---|---|---|
| ours, interpreted | 0.99x (8) | 0.95x (4) | 0.87x (2) | 0.87x (9) | 0.96x (18) | 0.94x (4) | 0.95x (4) | 1.03x (3) | 0.60-2.00 |
| ours, the tier | 2.15x (7) | 1.78x (4) | 1.06x (2) | 1.67x (9) | 1.94x (18) | 2.06x (4) | 1.02x (4) | 1.89x (3) | 0.52-4.31 |
| ours, ahead of time | 2.13x (7) | 1.87x (4) | 1.03x (2) | 1.71x (9) | 2.06x (18) | 2.40x (4) | 1.05x (4) | 1.55x (3) | 0.50-4.31 |
| Gambit, to JavaScript | 1.54x (8) | 1.22x (4) | 1.06x (2) | 1.14x (9) | 1.28x (15) | 1.03x (3) | 1.20x (4) | 0.90x (3) | 0.59-2.34 |
| Hoot, to WebAssembly | 2.08x (8) | 3.03x (4) | 1.08x (2) | 1.82x (9) | 1.87x (18) | 2.19x (4) | 1.19x (4) | 5.38x (3) | 0.65-8.95 |
| BiwaScheme | 1.44x (8) | 1.11x (3) | | 0.78x (6) | 1.51x (9) | 0.81x (1) | 0.97x (1) | 1.40x (2) | 0.63-2.23 |
| LIPS | 1.07x (8) | 1.05x (3) | 1.03x (2) | 1.03x (5) | 1.07x (4) | 1.05x (1) | 1.03x (2) | 0.88x (2) | 0.85-1.32 |
| plain JavaScript | 1.16x (3) | 1.47x (2) | | 2.26x (2) | | | | | 1.04-4.31 |

### Each Scheme on JavaScriptCore, against itself on V8

| Scheme | call | fixnum | bignum | flonum | list | vector | string | continuation | programs, from-to |
|---|---|---|---|---|---|---|---|---|---|
| ours, interpreted | 0.52x (8) | 0.49x (4) | 0.61x (2) | 0.51x (9) | 0.56x (18) | 0.52x (4) | 0.56x (4) | 0.60x (3) | 0.37-0.86 |
| ours, the tier | 0.85x (8) | 0.66x (4) | 0.99x (2) | 0.89x (9) | 0.84x (18) | 0.66x (4) | 0.74x (4) | 0.94x (3) | 0.31-2.56 |
| ours, ahead of time | 0.89x (8) | 0.67x (4) | 0.97x (2) | 1.11x (9) | 0.88x (18) | 0.71x (4) | 0.75x (4) | 0.65x (3) | 0.31-2.21 |
| Gambit, to JavaScript | 0.77x (8) | 0.81x (4) | 0.57x (2) | 0.47x (9) | 0.60x (15) | 0.64x (3) | 0.74x (4) | 0.50x (3) | 0.35-1.78 |
| Hoot, to WebAssembly | 0.82x (8) | 1.31x (4) | 0.67x (2) | 1.49x (9) | 0.94x (18) | 1.23x (4) | 1.01x (4) | 0.94x (3) | 0.56-3.04 |
| BiwaScheme | 0.51x (8) | 0.42x (3) | | 0.43x (6) | 0.54x (9) | 0.41x (1) | 0.34x (1) | 0.54x (2) | 0.32-0.78 |
| LIPS | 0.87x (8) | 0.88x (3) | 0.88x (2) | 0.88x (5) | 0.88x (4) | 0.91x (1) | 0.80x (2) | 0.61x (2) | 0.55-0.94 |
| plain JavaScript | 0.53x (3) | 0.72x (2) | | 0.72x (2) | | | | | 0.51-1.00 |

### Ours since 2026-11-24, on each engine

Time on 2026-11-24 over time now, each column against itself on the same engine: above 1, faster
now. Every other Scheme's figures are within 1% of 2026-11-24 in every class on every engine but
Gambit's bignums and strings on V8, 0.95 and 0.96, so the machine and the engines are as they were.

| engine | ours | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|---|
| V8 | interpreted | 1.02x (8) | 1.01x (4) | 1.01x (2) | 1.00x (9) | 1.02x (18) | 1.00x (4) | 0.99x (4) | 1.00x (3) |
| V8 | the tier | 1.13x (8) | 1.38x (4) | 1.03x (2) | 1.47x (9) | 1.22x (18) | 1.15x (4) | 0.99x (4) | 1.25x (3) |
| V8 | ahead of time | 1.16x (8) | 1.52x (4) | 1.19x (2) | 1.49x (9) | 1.31x (18) | 1.17x (4) | 1.00x (4) | 1.20x (3) |
| SpiderMonkey | interpreted | 0.97x (8) | 0.96x (4) | 0.98x (2) | 0.97x (9) | 0.98x (18) | 0.97x (4) | 0.98x (4) | 0.96x (3) |
| SpiderMonkey | the tier | 1.04x (7) | 1.19x (4) | 1.07x (2) | 1.56x (9) | 1.24x (18) | 1.29x (4) | 1.03x (4) | 1.13x (3) |
| SpiderMonkey | ahead of time | 1.04x (7) | 1.21x (4) | 1.01x (2) | 1.52x (9) | 1.23x (17) | 1.28x (4) | 1.00x (4) | 1.14x (3) |
| JavaScriptCore | interpreted | 0.97x (8) | 0.97x (4) | 0.98x (2) | 0.98x (9) | 0.98x (18) | 0.97x (4) | 0.98x (4) | 0.99x (3) |
| JavaScriptCore | the tier | 1.16x (8) | 1.92x (4) | 1.02x (2) | 2.10x (9) | 1.25x (18) | 1.25x (4) | 1.00x (4) | 1.04x (3) |
| JavaScriptCore | ahead of time | 1.16x (8) | 1.95x (4) | 1.02x (2) | 1.69x (9) | 1.23x (18) | 1.19x (4) | 1.01x (4) | 1.22x (3) |

### What it showed

- **What 146-167 gained on V8 holds on the other two engines, and on JavaScriptCore more.** Built
  ahead of time, by class outside bignums and strings: V8 1.16-1.52 times faster, SpiderMonkey
  1.04-1.52, JavaScriptCore 1.16-1.95. Floats gain most everywhere, 1.49, 1.52 and 1.69 built ahead
  of time; `fibfp` 3.3, 4.5 and 4.1. JavaScriptCore's small integers 1.95 and floats under the tier
  2.10 are 141's loops on small integers and 150's work for Safari: `sum` built ahead of time 6.25
  times faster there, `sumfp` 4.04.
  Calls gain least off V8, 1.04 on SpiderMonkey: what is left there is the calling convention, which
  stays as it is (the plan, 2026-11-28).
- **Each Scheme against itself on V8, the picture of 11-24 holds.** Ours compiled is 1.55-2.40 times as
  slow on SpiderMonkey as on V8 outside bignums and strings (1.5-2.6 on 11-24), where Gambit's is
  0.90-1.54 and plain JavaScript 1.16-2.26. On JavaScriptCore it is faster than on V8 in every
  class, but floats built ahead of time, 1.11 from 1.26; under the tier floats are 0.89 there.
  Our interpreter is faster on both other engines than on V8, 0.49-0.61 of V8's time on
  JavaScriptCore.
- **Where we stand among the Schemes, on every engine.** Built ahead of time, against Gambit's
  JavaScript, by class: V8 0.013-0.84 its time, SpiderMonkey 0.013-1.43, JavaScriptCore 0.022-1.09
  (on 11-24, 0.016-1.01, 0.013-1.63, 0.023-1.34). Faster in every class on V8 now; on the other two
  slower in continuations only. Continuations' three programs are not alike: `dynamic` 0.37-0.79 of
  Gambit's time, `ctak` 1.20, 1.91 and 1.34 and `fibc` 1.31, 1.95 and 1.45 on V8, SpiderMonkey and
  JavaScriptCore, so even on V8 two of the three are slower than Gambit's. Against Hoot, faster in
  every class on every engine: V8 0.0084-0.38, SpiderMonkey 0.0081-0.36, JavaScriptCore 0.012-0.40.
- **Against plain JavaScript.** Built ahead of time over plain JavaScript, on V8, SpiderMonkey and
  JavaScriptCore: calls 1.15, 1.70, 1.98 (11-24: 1.22, 1.72, 2.02); small integers 1.22, 1.45, 1.11
  (2.06, 1.72, 2.76); floats 0.91, 1.06, 1.46 (1.64, 2.25, 5.93). By program:
  - `sum` is faster than plain JavaScript's on all three, 0.92, 0.94 and 0.85 of its time (on 11-24
    2.0, 1.33 and 5.3).
  - `sumfp` is plain JavaScript's time on V8 and SpiderMonkey and 1.67 times it on JavaScriptCore
    (6.7 on 11-24); `fibfp` 0.82, 1.13 and 1.28 (2.7, 5.0 and 5.2).
  - Calls are the gap left: `fib` 1.26, 2.08 and 2.35, `tak` 1.17, 1.82 and 1.96.
- **The tier's floats on JavaScriptCore beat plain JavaScript.** `sumfp` under the tier takes 0.313
  ms there, a third of plain JavaScript's 0.932 and a fifth of the same program built ahead of time,
  1.56; `fibfp` 0.396, against 0.476 and 0.609. On V8 and SpiderMonkey the tier, the build and plain
  JavaScript are within 1% on `sumfp`. So JavaScriptCore does something with the tier's loop that it
  does not do with the build's, nor with plain JavaScript's; not looked into.
- **Two float programs lost on JavaScriptCore what they gained elsewhere.** `fft` 0.89-0.90 of its
  11-24 speed in both compiled columns, and `simplex` 0.89-0.91, where V8 has them 1.10-1.34 times
  faster and SpiderMonkey 1.16-1.64; `earley` 0.93-0.96 too, and `dynamic` 0.91 under the tier.
  Interpreted, all four are within 1% of 11-24 there but `simplex`, 0.94. Something of 146-167 that
  V8 and SpiderMonkey like JavaScriptCore does not: task 171.
- **`cpstak` on SpiderMonkey's stack.** It now runs out of stack in both compiled columns: under the
  tier as on 11-24, there after one timed run (see the caveats), and built ahead of time where on
  11-24 it ran, 17.5 ms. `maze` built ahead of time, which failed on 11-24, runs, since 146 found that
  failure was a quoted list (R172). The stack budget of compiled code was sized on V8 and kept by 146;
  something since takes `cpstak` built ahead of time past what SpiderMonkey's shell allows: task 170.
- **Allocation on SpiderMonkey** as on 11-24: the programs that allocate most are 2.1-3.3 times as
  slow there as on V8 built ahead of time, `gcbench` 3.27, `diviter` 3.19, `graphs` 2.48, `deriv`
  2.29, `lattice` 2.16, `peval` 2.12, `array1` 2.07 (3.00 on 11-24); Gambit's 0.97-2.34 on the same
  programs. On JavaScriptCore ours gains on them, 0.32-0.84.
- **The tier's compiling off V8**: the tier over built ahead of time is 1.11 over all 52 programs on
  V8, 1.08 on SpiderMonkey and 1.06 on JavaScriptCore (1.06, 1.09, 1.10 on 11-24); on `compiler`,
  whose iterations carry the compiling, 2.38, 2.79 and 2.75 (2.00, 2.67, 2.55).
- **Hoot's continuations on SpiderMonkey** are still 5.4 times its V8 time by class (`ctak` 8.7,
  1,443 ms to 167, `fibc` 9.0), the largest of any Scheme's; on JavaScriptCore 0.94.
- **Ours interpreted is 2-4% slower on SpiderMonkey and JavaScriptCore than on 11-24**, 0.96-0.98 in
  every class, and level on V8; the other Schemes, within 1%, say it is ours. The evaluator, the
  primitives and the libraries, compiled by each date's compiler, have all changed since.

### Coverage and caveats

Correct on all three engines: ours interpreted, 52 of 52; the tier and built ahead of time 52 on V8
and JavaScriptCore, 51 on SpiderMonkey (`cpstak`, above); Hoot 52 on each; Gambit 48 on V8 (as the
stocktake) and 49 on the others; BiwaScheme 30 on each; LIPS 27, 27 and 28, their failures the
stocktake's or budgets.

- **Load.** The median run ended at a load of 2.3, nine in ten under 3.2; this machine with the app
  open idles near 2. The nine programs whose runs saw more -- `puzzle`, `ray`, `nucleic`, `maze`,
  `nboyer`, `sjscompiler`, `equal`, `slatex`, `ctak` -- were measured again on all 24 columns after
  the run. Their first cells were 1.002 times the second at the median, each program within 0.6% at
  its median, none changing from running to failing but LIPS's `maze` on V8, over its 180 s budget the
  second time; so this time the load moved nothing. `slatex` raises the load to 8-15 itself as it
  writes its files, in both passes, and `ctak` runs after it, so `ctak` was measured a third time,
  alone, at 1.7-2.2: within 2% of both. The later cells replace the earlier in the report. No
  engine was left running after a run (the process groups of 11-24).
- **A cell timed and then failing.** Under the tier on SpiderMonkey, `cpstak`'s calibration finished,
  one timed run, and its next run ran out of stack. The harness keeps such a cell's samples and its
  error, and the report counted it as run, with that one time. Now the report counts a cell with an
  error as failed (`rowsFromRecords` in `benchmarks/lib/r7rs_compare.js`, a test in
  `tests/unit/r7rs_compare_tests.js`), and the records stay as written. It is the only such cell in
  any records file of `benchmarks/results/`.
- **`sjscompiler` is the compiler of each commit**, 1,800 lines longer than on 11-24, so across the
  two dates it is not one program: interpreted it is 0.91-0.97 of its 11-24 speed, under the tier on
  JavaScriptCore 0.74. It is one of the list class's 18.
- **Shells, not browsers.** The engines run as their shells, with their default settings; a browser
  may set them otherwise (*In the browsers, 2026-11-25*). SpiderMonkey's shell is a beta,
  JavaScriptCore's a build of the trunk.
- One machine, an Apple M1 Pro; plain JavaScript has seven programs; the other caveats are the
  stocktake's.

## Taking stock, 2026-11-29

The seventh stocktake, two days after the sixth, taken after tasks 156 to 167 and the end of 150.
The same programs, sizes, method and machine as 2026-11-27 (below), at commit `aa9511b`, from 14:16 on
2026-11-29, on mains power and awake throughout; the one-minute load 2.5 at the median run's end and
3.2 or less for nine runs in ten. Three programs were measured again afterwards, the later cells replacing the
earlier (under *Coverage*). Every run is in
[benchmarks/results/stock-2026-11-29.jsonl](../benchmarks/results/stock-2026-11-29.jsonl) (6,413 runs,
1,162 cells), the report beside it as [stock-2026-11-29.md](../benchmarks/results/stock-2026-11-29.md),
and the charts as [stock-2026-11-29.html](../benchmarks/results/stock-2026-11-29.html). Every other
Scheme is the version it was on 2026-11-27.

### What moved since 2026-11-27

Ours compiled, by class, 2026-11-27's time over this run's, so above 1 is faster now:

| class | tier | up front | built ahead |
|---|---|---|---|
| call | 1.03 | 1.05 | 0.99 |
| fixnum | 1.04 | 1.04 | 1.02 |
| bignum | 1.01 | 1.02 | 1.01 |
| flonum | 1.05 | 1.06 | 1.05 |
| list | 1.04 | 1.04 | 1.03 |
| vector | 1.04 | 1.04 | 1.03 |
| string | 0.99 | 0.97 | 1.00 |
| continuation | 1.07 | 1.06 | 1.08 |

The largest movers: `maze` 1.60 under the tier, 1.59 up front and 1.44 built ahead of time (161, 164,
163); `nucleic` 1.29-1.31 in the process and 1.23 built ahead of time (160); `cpstak` 1.30 under the
tier and up front and level built ahead of time, 160 having closed the gap between them; `destruc`
1.21-1.22 (164); `puzzle` 1.12-1.20 (164, 160, 162); `ray` 1.14-1.16 in the process (160, 166);
`matrix` 1.11-1.15 and `dynamic` 1.11-1.14 (159); `fft` 1.14 built ahead of time (162). Up front's
strings 0.97 are `slatex`, 0.93, and `parsing`, 0.97; `slatex` raises the load to 15 itself as it
writes its files, and was 0.95 built ahead of time and 0.97 under the tier, its spreads 1.05-1.12
both times. Of single programs, `triangl` 0.95 under the tier and 0.94 up front and 1.03 faster built
ahead of time: what 163 cost it in the process, task 168. `sjscompiler` under the tier 0.92, at eight
iterations where 2026-11-27 chose nine, which spreads its compiling over fewer (R166). The interpreted
configurations are within 3% in every class, but nothing compiled's continuations, 1.16: `fibc` 1.56
faster, its `zero?` a primitive since 164 where it was a procedure of `(scheme base)` that this
configuration interprets.

Every other Scheme is within 2% in every class but Gambit's JavaScript's fixnums 0.95 (`primes` 0.82,
unsteady both times, spreads 1.39 and 1.56) and bignums 1.07 (`chudnovsky` 1.15, spreads 1.20 and
1.19), and Kawa's fixnums 0.94 (`sum` 0.80, back near its time on 2026-11-24, after 1.31 on
2026-11-27). The machine is the same.

### Our progression

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.35x [2.33-2.36] (8) | 1.16x [1.15-1.17] (8) | 119x [118-120] (8) | 0.98x [0.96-1.00] (8) | 1.06x [1.04-1.09] (8) | 339x [335-341] (8) |
| fixnum | 2.42x [2.40-2.43] (4) | 0.99x [0.99-1.00] (4) | 369x [366-371] (4) | 1.00x [0.99-1.00] (4) | 1.04x [1.02-1.04] (4) | 920x [901-927] (4) |
| bignum | 23.5x [23.4-23.6] (2) | 1.04x [1.03-1.06] (2) | 6.14x [6.01-6.18] (2) | 1.00x [0.99-1.02] (2) | 0.99x [0.99-1.01] (2) | 150x [149-150] (2) |
| flonum | 2.48x [2.47-2.50] (9) | 1.01x [1.00-1.02] (9) | 186x [186-188] (9) | 1.02x [1.01-1.02] (9) | 1.04x [1.04-1.05] (9) | 495x [493-497] (9) |
| list | 2.02x [2.01-2.03] (15) | 1.36x [1.35-1.37] (17) | 77.6x [76.5-78.0] (18) | 1.10x [1.09-1.11] (18) | 1.03x [1.02-1.03] (18) | 350x [349-351] (15) |
| vector | 19.0x [18.6-19.3] (2) | 1.03x [1.02-1.05] (4) | 131x [130-132] (4) | 1.02x [1.01-1.03] (4) | 1.03x [1.01-1.04] (4) | 3357x [3254-3389] (2) |
| string | 0.13x [0.13-0.13] (2) | 3.78x [3.52-3.80] (4) | 4.08x [4.06-4.38] (4) | 1.01x [0.99-1.01] (4) | 1.02x [1.01-1.04] (4) | 1.72x [1.71-1.76] (2) |
| continuation | 2.47x [2.43-2.49] (3) | 1.70x [1.68-1.73] (3) | 9.34x [9.31-9.45] (3) | 1.04x [1.03-1.04] (3) | 1.05x [1.04-1.06] (3) | 42.9x [42.4-43.4] (3) |

The interpreter to the tier grew in every class but strings: fixnums 369x from 348, floats 186 from
175, vectors 131 from 125, calls 119 from 114, lists 77.6 from 73.8, continuations 9.34 from 8.70,
bignums 6.14 from 5.92. The tier is within 1.10 of up front in every class, the lists' 1.10 `lattice`'s
slow mode and `compiler` again. Built ahead of time is within 1.06 of up front in every class, calls
from 1.13: up front's `cpstak` is 1.03 times built ahead of time, from 1.35 (160). Nothing compiled's
continuations are 2.47 times `main`'s, from 2.17, by `fibc`.

### The groups

`sjs-interp`, the program interpreted: 0.41-0.72 times BiwaScheme's time, 2.7-14.6 times Gambit's
interpreter's, 4.5-59.3 times Petite Chez's, as on 2026-11-27 within 3%.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 3.62x [3.57-3.64] (8) | 1.62x [1.61-1.63] (8) | 0.56x [0.55-0.57] (8) |
| fixnum | 1.67x [1.66-1.69] (4) | 0.91x [0.90-0.91] (4) | 0.26x [0.26-0.27] (4) |
| bignum | 0.73x [0.73-0.74] (2) | 2.94x [2.91-2.98] (2) | 0.0014x [0.0013-0.0014] (2) |
| flonum | 1.13x [1.13-1.14] (9) | 0.48x [0.48-0.48] (9) | 0.19x [0.18-0.19] (9) |
| list | 2.38x [2.37-2.42] (18) | 2.25x [2.24-2.29] (17) | 0.36x [0.35-0.36] (16) |
| vector | 1.64x [1.63-1.65] (4) | 1.42x [1.41-1.43] (4) | 0.22x [0.21-0.22] (4) |
| string | 1.28x [1.22-1.29] (4) | 1.89x [1.87-1.90] (4) | 0.56x [0.52-0.56] (3) |
| continuation | 5.63x [5.60-5.65] (3) | 0.68x [0.67-0.68] (3) | 0.39x [0.39-0.39] (3) |

Closer to Racket's JIT in every class but strings: calls 3.62 from 3.75, fixnums 1.67 from 1.75, floats
1.13 from 1.22, lists 2.38 from 2.50, continuations 5.63 from 5.99. Further ahead of compiled Guile on
fixnums (0.91 from 0.95), floats (0.48 from 0.51) and continuations (0.68 from 0.72), and closer on
calls and lists. Faster than Kawa in every class; its fixnums 0.26 from 0.29 are Kawa's own `sum`.

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.55x [0.54-0.56] (8) | 0.38x [0.37-0.38] (8) | 1.15x [1.15-1.16] (3) |
| fixnum | 0.17x [0.16-0.18] (4) | 0.28x [0.28-0.29] (4) | 1.22x [1.22-1.23] (2) |
| bignum | 0.014x [0.013-0.017] (2) | 0.0086x [0.0086-0.0087] (2) | |
| flonum | 0.12x [0.11-0.12] (9) | 0.40x [0.40-0.40] (9) | 0.90x [0.90-0.91] (2) |
| list | 0.26x [0.26-0.26] (15) | 0.21x [0.21-0.21] (18) | |
| vector | 0.15x [0.14-0.15] (3) | 0.20x [0.20-0.21] (4) | |
| string | 0.14x [0.14-0.14] (4) | 0.028x [0.027-0.028] (4) | |
| continuation | 0.68x [0.67-0.69] (3) | 0.16x [0.16-0.16] (3) | |

Faster than Gambit's JavaScript and than Hoot's WebAssembly in every class, a little more than before
(Hoot's floats 0.40 from 0.43). Against plain JavaScript's hand-written programs, as on 2026-11-27:
floats 0.90 of its time, fixnums 1.22, calls 1.15. Hoot is still faster
on the same single programs: `cpstak` 0.39 ms to our 1.37, `mbrotZ` 4.7 to 9.8, `fft` 3.3 to 7.3 (from
8.3), `simplex` 0.0048 to 0.0073.

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 3.88x [3.86-3.93] (8) | 4.81x [4.80-4.87] (8) | 3.97x [3.96-4.01] (8) |
| fixnum | 1.68x [1.66-1.72] (4) | 1.91x [1.90-1.95] (4) | 1.90x [1.88-1.94] (4) |
| bignum | 0.74x [0.74-0.75] (2) | 0.89x [0.88-0.89] (2) | 0.66x [0.66-0.66] (2) |
| flonum | 1.19x [1.18-1.19] (9) | 1.41x [1.41-1.42] (9) | 1.60x [1.59-1.60] (9) |
| list | 3.16x [3.15-3.17] (18) | 5.18x [5.16-5.19] (18) | 4.08x [4.06-4.09] (18) |
| vector | 1.90x [1.88-1.93] (4) | 3.15x [3.13-3.19] (4) | 1.37x [1.36-1.39] (4) |
| string | 1.32x [1.30-1.33] (4) | 3.35x [3.29-3.39] (4) | 3.63x [3.59-3.70] (4) |
| continuation | 6.24x [6.17-6.32] (3) | 26.7x [26.5-27.0] (3) | 8.70x [8.61-8.81] (3) |

Closer to all three in fixnums, floats, lists, vectors and continuations, by 2-8%: floats 1.19-1.60
times their time from 1.27-1.71, lists 3.16-5.18 from 3.29-5.39, continuations 6.24-26.7 from
6.69-28.7. Calls, bignums and strings did not move.

### What else it showed

- **The tier against compiling up front**: `compiler` 2.48 times an iteration and `sjscompiler` 1.33,
  each at unequal counts (R166); `lattice` 1.41, its slow mode; `dynamic` 1.12, `nucleic` 1.12,
  `matrix` 1.09; every other program within 1.07.
- **In-process against the build**, up front over built ahead of time: `mbrotZ` 1.15, `diviter` 1.14
  (unsteady up front, spread 1.33), `equal` 1.13, `takl` 1.09 from 1.20, `puzzle` 1.06 from 1.14,
  `cpstak` 1.03 from 1.35.
- **Within reach of the native compilers on some programs**: built ahead of time, `string` 0.16 times
  Chez's time, `mbrot` 0.18, `sumfp` 0.21, `sum` 0.45, `fibfp` 0.60, `pi` 0.61; and 8.9 times on
  `deriv`, 4.8 on `nboyer`, 4.6 on `earley`. The furthest are the continuations and the reader:
  `fibc` 37.5, `ctak` 35.3, `parsing` 22.9, `read1` 16.7, `dynamic` 14.4.

### Coverage and caveats

Every configuration of ours ran every program but `main`'s six failures and `equal` over the budget
for `main`'s and `sjs-pure`, as before. Gambit's C ran all 52, its JavaScript 48 as before, Hoot all
52, Kawa 49. Every cell failed or ran as on 2026-11-27 but LIPS's `mbrot`, over the three-minute budget
at 180.0 s, where it took 177.5 s on 2026-11-27. Unsteady cells of ours: up front's `diviter` (spread
1.33), the tier's `quicksort` (1.33), interpreted `slatex` (1.31); `bv2string` nothing compiled and
`string` interpreted measured over about 500 ticks of the millisecond clock.

`slatex` raised the load to 15 itself, as in every stocktake. `ctak`, which runs next and saw load from
15 to 3.7, and `cpstak` and `nboyer`, whose runs saw load to 4.2 and 6.7, were measured again at 1.7 to
2.6, from 18:39; within 3% of the first in every column, medians 1.005, 1.016 and 1.011. The caveats
are 2026-10-16's: one machine, our sizes not upstream's, the tier's compiling in its figures, preludes
for the Schemes that need them.

## Taking stock, 2026-11-27

The sixth stocktake, three days after the fifth, taken after the compiler work of 2026-11-25 to
2026-11-27 that the next section times as a whole. The same programs, sizes, method and machine as
2026-11-24 (below), at commit `cf2883b`, from 23:47 on 2026-11-27, on mains power and awake
throughout; the one-minute load 1.5 at the median run's end and 2.1 or less for nine runs in ten.
Nine programs were measured again afterwards at `91b41b4`, which fixes two faults the run found in the
harness (under *Coverage*), and Kawa's `sjscompiler` at `f1190b3`, once task 158 let Kawa run it, the
later cells replacing the earlier. Every run is in
[benchmarks/results/stock-2026-11-27.jsonl](../benchmarks/results/stock-2026-11-27.jsonl) (6,320 runs,
1,150 cells), the report beside it as [stock-2026-11-27.md](../benchmarks/results/stock-2026-11-27.md),
and the charts as [stock-2026-11-27.html](../benchmarks/results/stock-2026-11-27.html). Every other
Scheme is the version it was on 2026-11-24.

### What moved since 2026-11-24

Ours compiled, by class, 2026-11-24's time over this run's, so above 1 is faster now:

| class | tier | up front | built ahead |
|---|---|---|---|
| call | 1.08 | 1.05 | 1.09 |
| fixnum | 1.31 | 1.31 | 1.33 |
| bignum | 1.01 | 1.00 | 1.01 |
| flonum | 1.36 | 1.36 | 1.35 |
| list | 1.17 | 1.15 | 1.11 |
| vector | 1.11 | 1.11 | 1.07 |
| string | 1.03 | 1.02 | 1.00 |
| continuation | 1.10 | 1.12 | 1.10 |

The cumulative run, by another method, found the same: built ahead of time 1.01-1.36 by class, the
tier 1.00-1.37. The largest movers are its movers: `fibfp` 3.2 in each compiled configuration (88),
`sum` 2.3-2.4 (141), `mbrotZ` 2.1-2.3 (148), `cpstak` 1.78 built ahead of time and 1.51 under the tier
(142), `mbrot` 1.64 (141), `graphs` 1.43-1.51 (142), `destruc` 1.33-1.49 (149, 137), `triangl`
1.31-1.39 (149), `puzzle` 1.30-1.32. Slower in no class; of single cells, up front's `divrec` 0.89 and
`diviter` 0.91, the second unsteady both times, and built ahead of time's `string` 0.97. The
interpreted configurations are within 2% in every class, but `main`'s strings 0.95 and continuations
0.97, its code unchanged: those are the cells measured again, at the end.

Every other Scheme is within 2% in every class but Gambit's JavaScript's bignums, 0.87 (`pi` and
`chudnovsky`, unsteady both times, spreads to 1.68), and its lists 0.97 (`compiler` 0.76), and Kawa's
fixnums 1.07 (`sum` 1.31). The machine is the same.

### Our progression

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.35x [2.33-2.37] (8) | 1.17x [1.15-1.18] (8) | 114x [113-115] (8) | 0.97x [0.95-0.99] (8) | 1.13x [1.11-1.15] (8) | 340x [339-342] (8) |
| fixnum | 2.40x [2.36-2.42] (4) | 1.00x [0.99-1.02] (4) | 348x [344-350] (4) | 1.00x [0.99-1.01] (4) | 1.05x [1.04-1.07] (4) | 883x [872-889] (4) |
| bignum | 23.5x [23.3-23.7] (2) | 1.06x [1.05-1.07] (2) | 5.92x [5.90-5.96] (2) | 1.00x [0.99-1.00] (2) | 1.01x [1.00-1.01] (2) | 148x [147-148] (2) |
| flonum | 2.47x [2.45-2.48] (9) | 1.01x [1.01-1.02] (9) | 175x [174-176] (9) | 1.01x [1.01-1.02] (9) | 1.04x [1.04-1.05] (9) | 464x [462-466] (9) |
| list | 1.99x [1.98-1.99] (15) | 1.38x [1.38-1.39] (17) | 73.8x [72.6-75.2] (18) | 1.09x [1.07-1.11] (18) | 1.03x [1.03-1.04] (18) | 334x [333-335] (15) |
| vector | 19.0x [18.8-19.1] (2) | 1.05x [1.04-1.05] (4) | 125x [124-126] (4) | 1.02x [1.01-1.02] (4) | 1.04x [1.04-1.05] (4) | 3324x [3307-3341] (2) |
| string | 0.14x [0.13-0.14] (2) | 3.75x [3.72-3.83] (4) | 4.11x [4.04-4.15] (4) | 1.02x [1.02-1.05] (4) | 1.00x [0.97-1.01] (4) | 1.77x [1.74-1.79] (2) |
| continuation | 2.17x [2.15-2.18] (3) | 1.99x [1.97-1.99] (3) | 8.70x [8.69-8.78] (3) | 1.05x [1.04-1.05] (3) | 1.04x [1.03-1.05] (3) | 40.7x [40.4-41.0] (3) |

The interpreter to the tier grew in every class but bignums and strings: fixnums 348x from 268, floats
175 from 130, vectors 125 from 114, calls 114 from 108, lists 73.8 from 64.2, continuations 8.70 from
7.91. The tier is within 1.09 of up front in every class, the lists' 1.09 `lattice`'s slow mode again.
Built ahead of time is within 1.13 of up front, calls the furthest, from 1.08: `cpstak` up front is 1.35
times built ahead of time, from 1.15, as 142 gained it more built ahead of time (1.78) than in the
process (1.51).

### The groups

`sjs-interp`, the program interpreted: 0.41-0.71 times BiwaScheme's time, 2.7-14.5 times Gambit's
interpreter's, 4.4-58.9 times Petite Chez's, as on 2026-11-24 within 3%.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 3.75x [3.74-3.77] (8) | 1.68x [1.67-1.68] (8) | 0.58x [0.57-0.58] (8) |
| fixnum | 1.75x [1.74-1.77] (4) | 0.95x [0.95-0.96] (4) | 0.29x [0.29-0.29] (4) |
| bignum | 0.75x [0.74-0.75] (2) | 2.98x [2.96-2.99] (2) | 0.0014x [0.0013-0.0014] (2) |
| flonum | 1.22x [1.21-1.22] (9) | 0.51x [0.51-0.51] (9) | 0.20x [0.19-0.20] (9) |
| list | 2.50x [2.45-2.54] (18) | 2.36x [2.31-2.39] (17) | 0.37x [0.36-0.38] (16) |
| vector | 1.70x [1.69-1.71] (4) | 1.47x [1.45-1.48] (4) | 0.22x [0.22-0.23] (4) |
| string | 1.26x [1.24-1.29] (4) | 1.86x [1.73-1.90] (4) | 0.55x [0.55-0.56] (3) |
| continuation | 5.99x [5.97-6.00] (3) | 0.72x [0.72-0.72] (3) | 0.41x [0.41-0.41] (3) |

Closer to Racket's JIT in every class but bignums, which did not move (fixnums 1.75 from 2.31, floats
1.22 from 1.66, lists 2.50 from 2.90). Faster than compiled Guile now on fixnums (0.95 from 1.25), as
on floats (0.51 from 0.70) and continuations. Faster than Kawa in every class, by more than before
in all but bignums and strings: lists 0.37 from 0.43, over the same sixteen, `sjscompiler` among them,
at 0.0045 of Kawa's 13.4 s.

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.54x [0.52-0.55] (8) | 0.38x [0.37-0.38] (8) | 1.15x [1.15-1.16] (3) |
| fixnum | 0.18x [0.17-0.19] (4) | 0.29x [0.29-0.30] (4) | 1.23x [1.23-1.24] (2) |
| bignum | 0.013x [0.012-0.016] (2) | 0.0087x [0.0087-0.0087] (2) | |
| flonum | 0.12x [0.12-0.13] (9) | 0.43x [0.43-0.43] (9) | 0.91x [0.91-0.91] (2) |
| list | 0.27x [0.27-0.27] (15) | 0.22x [0.22-0.22] (18) | |
| vector | 0.15x [0.14-0.15] (3) | 0.21x [0.21-0.21] (4) | |
| string | 0.14x [0.13-0.14] (4) | 0.027x [0.027-0.028] (4) | |
| continuation | 0.71x [0.70-0.72] (3) | 0.17x [0.17-0.17] (3) | |

Faster than Gambit's JavaScript and than Hoot's WebAssembly in every class, by more than before. Against
plain JavaScript's hand-written programs, floats 0.91 of its time, from 1.62: `fibfp` 0.76 ms to its
0.93 (88), `sumfp` level; fixnums 1.23 from 1.88, `sum` 0.0052 ms to its 0.0057. Hoot is still faster
on single programs: `cpstak` 0.39 ms to our 1.35 (from 2.41), `mbrotZ` 4.7 to 9.8 (from 22.9), `fft`
3.2 to 8.3, `simplex` 0.0047 to 0.0074 (from 0.0088).

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 3.89x [3.84-3.90] (8) | 4.79x [4.77-4.80] (8) | 3.96x [3.94-3.97] (8) |
| fixnum | 1.74x [1.71-1.75] (4) | 1.96x [1.96-1.98] (4) | 1.95x [1.92-1.97] (4) |
| bignum | 0.75x [0.75-0.75] (2) | 0.90x [0.89-0.90] (2) | 0.67x [0.66-0.67] (2) |
| flonum | 1.27x [1.26-1.28] (9) | 1.51x [1.51-1.52] (9) | 1.71x [1.70-1.71] (9) |
| list | 3.29x [3.28-3.31] (18) | 5.39x [5.38-5.41] (18) | 4.24x [4.22-4.26] (18) |
| vector | 1.96x [1.94-1.96] (4) | 3.23x [3.22-3.25] (4) | 1.41x [1.40-1.42] (4) |
| string | 1.30x [1.28-1.34] (4) | 3.30x [3.27-3.42] (4) | 3.57x [3.50-3.69] (4) |
| continuation | 6.69x [6.65-6.73] (3) | 28.7x [28.4-28.8] (3) | 9.38x [9.30-9.43] (3) |

Closer to all three in every class but bignums and strings, which did not move: calls 3.89-4.79 times
their time from 4.24-5.25, fixnums 1.74-1.96 from 2.31-2.62, floats 1.27-1.71 from 1.71-2.31, lists
3.29-5.39 from 3.66-6.01, continuations 6.69-28.7 from 7.45-31.8.

### What else it showed

- **The tier against compiling up front**: `compiler` 2.49 times an iteration, at unequal counts
  (R166); `lattice` 1.39, its slow mode, unsteady; `sjscompiler` 1.24; `dynamic` 1.13, `nucleic` 1.11,
  `slatex` 1.08; every other program within 1.08.
- **In-process against the build**, up front over built ahead of time: `cpstak` 1.35, `takl` 1.20,
  `nucleic` 1.17, `equal` 1.15, `mbrotZ` 1.14, `puzzle` 1.14.
- **Within reach of the native compilers on some programs**: built ahead of time, `string` 0.15 times
  Chez's time, `mbrot` 0.18, `sumfp` 0.21, `sum` 0.46, `fibfp` 0.60; and 8.9 times on `deriv`, 4.9 on
  `nboyer`, 4.5 on `earley`.

### Coverage and caveats

Every configuration of ours ran every program but `main`'s six failures and `equal` over the budget
for `main`'s and `sjs-pure`, as before. Gambit's C ran all 52, its JavaScript 48 as before (`graphs`
and `matrix` fail in SRFI 1's `fold`, `quicksort` exhausts V8's stack, `equal` is over the budget), and
Hoot all 52. Two faults in the harness, fixed in `91b41b4` and their cells measured again:
- **`sjscompiler` failed under both of Gambit's compilers**, where it ran on 2026-11-24: Gambit 4.9.8's
  compiler, unlike its interpreter, has no `let-values` or `let*-values`, and compiles either as a call
  to an unbound variable. The compiler's Scheme has used them since 143 (`liveness.scm`) and 150.
  Gambit's glue now gives both by its `receive`; measured again, 1,476 ms an iteration compiled to
  JavaScript and 32.6 to C, against 1,400 and 31.4 on 2026-11-24.
- **`main`'s copy was emptied at 03:35** by macOS's nightly clearing of old files from its temporary
  directory, and the seven programs after it under `main` failed to load its interpreter. Measured
  again once the copy was made afresh, which the harness now does for a copy older than a day.

Kawa's `sjscompiler` failed in the run, which it did not on 2026-11-24: the JVM rejected Kawa's
bytecode for `liveness.scm`'s `fast-frames` ("Bad type on operand stack"), added by 143, at the
closure `(lambda (arg set) ...)` in its `tail` case. Task 158 (`f1190b3`) wrote that case without the
closure, as `(apply bitwise-ior (reads (cadr st)) (map reads (caddr st)))`, the same set, and Kawa's
cell measured again runs correctly, 13.4 s an iteration against 13.6 on 2026-11-24. Its input's
generated names renumbered, its answer did not; Chez's cell, measured with the change, is 13.99 ms
as in the run, so the program's work is the same. Racket's `deriv` measured unsteady (spread
1.33) at 0.38 us, four times its usual time, and measured again 0.098, as on 2026-11-24. `slatex`
raised the load to 15 itself, as in every stocktake; `ctak`, next, was measured again at 2.6 or less,
within 3% of the first (median 1.017). The caveats are 2026-10-16's: one machine, our sizes not
upstream's, the tier's compiling in its figures, preludes for the Schemes that need them.

## Three days of compiler work, before and after, 2026-11-27

The compiler's changes from 2026-11-25 to 2026-11-27 -- tasks 146, 149, 148, 141, 143, 142, 152, 137,
153, 154, 88, 59, 150 so far and 62's first step -- timed as a whole on V8 (Node 24.11.1, an Apple M1
Pro): commit `4ac24d5` against `9fb33e5`, each with its own prebuilt tables and `sjscompiler`, in turns
A B B A. Records, script and every table in `benchmarks/results/cumulative-2026-11-27/`.

A's time over B's, so above 1 is faster, by class:

| class | run once, as a page runs it | built ahead of time | under the tier, warm | interpreted, warm |
|---|---|---|---|---|
| call | 1.278 | 1.091 | 1.076 | 1.016 |
| fixnum | 1.217 | 1.331 | 1.310 | 1.017 |
| bignum | 1.438 | 1.006 | 1.003 | 0.995 |
| flonum | 1.422 | 1.359 | 1.370 | 1.009 |
| list | 1.251 | 1.119 | 1.139 | 1.017 |
| vector | 1.367 | 1.083 | 1.109 | 1.017 |
| string | 1.447 | 1.009 | 1.018 | 0.995 |
| continuation | 1.187 | 1.125 | 1.120 | 1.015 |

"Run once" is `run_tier.js`'s canonical set at its test size -- load, compile and run each program
once, as a page does -- and the corpus run so is 1.53 times faster, the test files 1.38, the page
scripts 1.22; compiling 1.39-1.55. The other columns are the suite's 52 programs, an iteration once
warm. The largest movers built ahead of time: `fibfp` 3.21 (88), `mbrotZ` 2.41 (148), `sum` 2.39 (141),
`cpstak` 1.71 (142), `mbrot` 1.64 (141), `graphs` 1.50 (142), `triangl` 1.37 (149), `destruc` 1.33 and
`matrix` 1.31. **No program is slower beyond the noise in any column** -- none below 0.985 in both
pairs but `parsing` interpreted, 0.98 -- and none run once is slower by more than 5%.

`run_codegen.js` found five constructs slower, each pinned to a commit by running its group at the
commits between: `case` on symbols or characters compiled by the tier, 1.3-3.1 times slower, since 137
(task 156: the seed's three libraries, now the program's, have environments that are not strict, so
the compiler no longer takes their imports for their primitives, and the test it adds puts `case`'s
procedure past V8's inlining limit; built ahead of time it is as it was); tail calls 6-12% since 142;
an accessor of an integer field 10% since 59 (task 157). Each task's own measurement is set beside
this run's in the results directory's README, without subtracting one from another.

## In the browsers, 2026-11-25

Task 147: the Schemes of the engines run (*On three engines, 2026-11-24*, below) in the browsers users
run -- Chrome 158.0.8127.37, Firefox 160.0.1 and Safari 26.6.2 -- beside the same Schemes on the
engines' shells, at one commit. Users run this implementation in Node and in browsers, almost never in
SpiderMonkey's or JavaScriptCore's shells, so the engines run's figures stand for Firefox and Safari
only as far as each browser follows its engine's shell. This says how far.

A calibration, not a full run: 19 programs, two or more of each class and the ones the engines run
singled out, under ours interpreted, the tier and built ahead of time, Gambit's JavaScript, Hoot and
plain JavaScript (four programs), each on Node, SpiderMonkey's shell, JavaScriptCore's shell, Chrome,
Firefox and Safari; and Chrome and Firefox with their windows on one program of each class. 48 columns,
678 cells, 3,664 runs, at commit `60ba1a6`, from 17:20 to 19:02 on 2026-11-25. Every run is in
[benchmarks/results/browsers-2026-11-25.jsonl](../benchmarks/results/browsers-2026-11-25.jsonl), the
report as [browsers-2026-11-25.md](../benchmarks/results/browsers-2026-11-25.md). How a browser runs a
program -- the shell's own scripts, in a page that gives them a shell's functions -- is in
[benchmarks/lib/r7rs_browser_columns.js](../benchmarks/lib/r7rs_browser_columns.js)'s header and
`benchmarks/r7rs/README.md`, *In the browsers*. Chrome and Firefox ran headless, driven by Puppeteer;
Safari in a window, driven by `safaridriver`. Every page was cross-origin isolated, so its clock was
not coarsened, and none was hidden at any moment of a run; a page that was would have been refused.

### Each browser against its engine's shell

Each Scheme's time in the browser over its time on the shell of the browser's engine, from the
lowest class to the highest of the eight (geometric means over each class's programs; the report has
every class, with intervals). Above 1, slower in the browser.

| Scheme | Chrome over Node | Firefox over SpiderMonkey | Safari over JavaScriptCore |
|---|---|---|---|
| ours, interpreted | 0.65-0.86 | 1.05-1.10; strings 1.44 | 1.11-1.28 |
| ours, the tier | 0.57-1.08 | 0.77-1.08; lists 1.23 | 1.00-1.33; continuations 1.56 |
| ours, ahead of time | 0.58-1.03; continuations 3.31, the harness's (below) | 0.77-1.08 | 1.06-1.32; continuations 1.44 |
| Gambit, to JavaScript | 0.70-1.07 | 1.02-1.08 | 1.05-1.21 |
| Hoot, to WebAssembly | 0.87-1.04 | 1.00-1.08 | 1.04-1.53; small integers 2.41 |
| plain JavaScript | 1.00-1.09 | 1.01-1.03 | 1.04-1.10 |

### Firefox and Safari against Chrome

Each Scheme's time in Firefox or Safari over its time in Chrome, by class. Above 1, slower than in
Chrome.

| | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| **Firefox**, ours, the tier | 2.66x | 1.22x | 1.37x | 3.46x | 3.20x | 2.97x | 1.33x | 1.94x |
| ours, ahead of time | 4.27x | 1.17x | 1.10x | 3.07x | 2.39x | 3.71x | 1.28x | 0.39x |
| Gambit, to JavaScript | 1.96x | 1.61x | 1.51x | 0.94x | 1.97x | 1.26x | 1.21x | 0.97x |
| plain JavaScript | | 1.51x | | 2.05x | | | | |
| **Safari**, ours, the tier | 0.95x | 1.16x | 1.58x | 2.71x | 1.71x | 0.62x | 1.13x | 1.30x |
| ours, ahead of time | 1.19x | 1.12x | 1.30x | 2.69x | 1.50x | 0.84x | 1.10x | 0.25x |
| Gambit, to JavaScript | 0.77x | 1.26x | 0.88x | 0.56x | 1.04x | 0.65x | 1.06x | 0.62x |
| plain JavaScript | | 0.80x | | 0.68x | | | | |

Built ahead of time, continuations are faster in Firefox and Safari than in Chrome only because the
harness slowed them in Chrome (below). Ours interpreted is 1.13-1.36 times its Chrome time in Firefox (strings
2.22) and 0.70-0.89 in Safari (strings 1.07).

### What it showed

- **Headless is what users see.** With their windows, Chrome and Firefox take 0.96-1.04 of their
  headless time for every Scheme in every class, but for ours interpreted on `deriv` in Firefox
  (0.93), Gambit's `pi` in Chrome (1.17, its interval 0.87-1.26) and Gambit's `string` in Firefox
  (1.07). Headless figures stand for the browsers.
- **Firefox is its shell.** Compiled code in Firefox takes 0.94-1.08 of its SpiderMonkey shell time
  in every class but strings (0.77) and lists under the tier (1.23, from `compiler`, whose Firefox
  cell is unsteady: 82.4 ms, against 45.0 on the shell); Gambit, Hoot and plain JavaScript 1.00-1.08.
  SpiderMonkey's shell stands for Firefox.
- **Safari is its shell, a fifth slower.** Ours and Gambit take 1.00-1.33 of their JavaScriptCore
  shell time by class, plain JavaScript 1.04-1.10, so it is mostly the browser's, not ours. The
  exceptions are our continuations (1.44 built ahead of time, 1.56 under the tier), and Hoot, 1.04-1.53
  and small integers 2.41. JavaScriptCore's shell stands for Safari, at about 1.2 times its time.
- **Chrome is not Node, both ways.** Ours interpreted is faster in Chrome (0.65-0.86 of Node's time);
  compiled code is about level (0.81-1.08 by class) but for two classes:
  - **Strings, faster in Chrome**: 0.57-0.58 of Node's time compiled, all of it `string` (under the
    tier 0.47 ms in Chrome, 1.41 in Node). Node is the outlier: the same program takes 0.75 ms on
    SpiderMonkey's shell and 0.45 on JavaScriptCore's. Gambit's and Hoot's string class is level in
    Chrome (0.99 and 0.96).
  - **Continuations built ahead of time, 3.3 times slower in Chrome -- the harness's, not users'**:
    `ctak` 121.9 ms in Chrome against 39.1 in Node, `fibc` 55.4 against 15.8, headed the same. Run
    the same day in a Chrome with no DevTools protocol attached, its page posting its time to the
    same server, `ctak` built ahead of time takes 29.7 ms and `fibc` 14.1, 0.76 and 0.90 of Node's
    time, and under the tier `ctak` takes 23.9 ms either way. Puppeteer enables the protocol's
    `Runtime` domain on every page, and enabled one at a time, `Runtime` alone makes `ctak` built
    ahead of time 3.9 times slower (1.666 s for 14 iterations against 0.423), `Debugger` alone 1.8
    times, the two together 4.8; `Page`, `Network`, `Log` and `Profiler` nothing. What they charge
    for is a JavaScript throw: on a test page, a plain object thrown and caught from 200 frames deep
    costs 11.8 us, 27.5 with `Runtime` enabled and 24.1 with `Debugger`; an `Error` 11.8, 12.3 and
    24.1 -- as if `Runtime` made V8 record a stack trace at the throw of anything that does not
    carry one already, which an `Error` does. Built ahead of time, compiled code invokes a
    continuation by throwing a plain object to the driver that runs it (`NativeJump` in
    `src/core/interpreter/unwind.js`), from as deep in the JavaScript stack as the program is; the
    tier's `ctak`, at 23.9 ms with the protocol or without, evidently does not throw so, though
    why was not looked into. Six programs without continuations (`deriv`,
    `graphs`, `lattice`, `cpstak`, `string`, `nqueens`) time the same with and without the protocol,
    so the other Chrome cells stand. A page with DevTools open, which enables both domains, does
    pay it.
- **The stack budget fails no browser.** `cpstak` under the tier and `maze` built ahead of time,
  which run out of stack on SpiderMonkey's shell (task 146), run in Firefox: 6.95 ms (unsteady, its
  samples spread 2.9) and 0.69 ms. The time follows the shell where the failure does not: `cpstak`
  built ahead of time takes 17.1 ms in Firefox, 16.8 on the shell, 1.79 in Chrome.
- **The gaps the shells showed are in the browsers.** Each is the shell's within a few tenths:
  - Floats in Safari: built ahead of time, `sumfp` 6.72 times plain JavaScript (6.74 on the shell),
    `fibfp` 5.48 (5.22). In Chrome 1.01 and 2.30, in Firefox 1.00 and 5.21.
  - The loop with slow paths in Safari: `sum` 6.62 times plain JavaScript (5.30 on the shell), 1.77
    in Chrome, 1.27 in Firefox.
  - Allocating, closure-making programs in Firefox: built ahead of time, over Chrome, `graphs` 3.25,
    `lattice` 2.71, `deriv` 2.65, `maze` 2.03, `cpstak` 9.58; SpiderMonkey's shell over Chrome 2.6-3.2
    (`cpstak` 9.4). In Safari 0.92-1.36, `cpstak` 2.05.
  - Floats in Firefox are not ours: `sumfp` built ahead of time is plain JavaScript's time there (4.08
    ms to 4.07), and plain JavaScript is 2.05 times its Chrome time on floats.
  - The tier's compiling: the tier over built ahead of time is 1.07 over the 17 programs without
    continuations in Node and 1.08 in Chrome; with them, 1.03 and 0.91, the harness's slowing of
    continuations built ahead of time in Chrome (above). Over all 19: SpiderMonkey 1.09, Firefox 1.08,
    JavaScriptCore 1.09, Safari 1.07. On `compiler`, Node 2.02, Chrome 1.58, SpiderMonkey 2.73,
    Firefox 6.36 (the unsteady cell above), JavaScriptCore 2.57, Safari 2.54.
- **Where we stand among the Schemes holds in the browsers.** Built ahead of time against Gambit's
  JavaScript, by class, it is faster in every class but calls and continuations in Firefox and Safari,
  and but continuations in Chrome: 5.2 times Gambit's time on them as the harness measured them, and
  about 1.3 without the protocol (`ctak` 29.7 ms to Gambit's 25.3, `fibc` 14.1 to 9.9), against 1.44
  in Node. The calls of this subset are three programs, one of them `cpstak`.

### Coverage and caveats

Every program ran correctly under every column of ours in all three browsers. On the shells, ours
failed `cpstak` under the tier and `maze` built ahead of time on SpiderMonkey, as in the engines run;
Gambit failed `graphs` everywhere, as in every stocktake.

- **Load.** The machine's load average was 1.8-5.2 by program at the median, and above 6 for a few
  minutes in the programs from `deriv` to `nqueens`, at `maze` and `graphs`, and at `string` and
  `read1`, mostly right after a program's builds. Of the 220 cells sampled both above and below a
  load of 6, in 208 the samples above it were within 4% of those below it, and in the rest within
  7.5%, but for Gambit's `sum` (0.91-1.12), unsteady at any load; no cell was sampled at a load
  above 6 only. Nothing was measured again.
- **Unsteady cells.** 21 of 678 cells' samples spread more than 1.15, most of them Gambit's in Chrome
  and Node; ours in the browsers, `cpstak` and `compiler` under the tier in Firefox, `fibfp` under the
  tier and `fibfp` and `array1` built ahead of time in Safari.
- **A subset.** 19 programs: two or three a class, and plain JavaScript four. A class's mean here is
  not the stocktake's, which has every program; it says how a browser moves against its shell, which
  is what it was run for.
- **Automation.** Chrome and Firefox run under Puppeteer, Chrome over the DevTools protocol and
  Firefox over WebDriver BiDi, each run in a fresh browser context; Safari under `safaridriver`, each
  run in a new window. A user's browser is driven by none of them. In Chrome the protocol's `Runtime`
  domain, which Puppeteer enables, makes every JavaScript throw of anything but an `Error` cost more,
  so a program that throws often is mismeasured there: continuations built ahead of time, above.
  Since then the Chrome columns run Chrome with no protocol attached to the page
  (`benchmarks/lib/r7rs_chrome.js`); this run's Chrome cells were taken under Puppeteer.
  Whether Firefox's and Safari's automation does the same to anything is not known; their
  continuations built ahead of time take their shells' time in Firefox and 1.44 of it in Safari,
  where everything else takes about 1.2.
- **Not measured:** iOS Safari, which needs a device rather than the simulator, which runs on the
  Mac's processor; a page's start-up, which `benchmarks/run_startup.js` measures; one machine, an
  Apple M1 Pro.

## Taking stock, 2026-11-24

The fifth stocktake, two and a half weeks after the fourth, with nothing changed in what a program
compiles to since: 144 changed the source maps, and the work since was 145's, below. What is new is
beside us: Gambit is 4.9.8, from 4.9.5, with its SRFIs linked into the JavaScript build as Gambit
built them, and Hoot 0.10.0, Spritely's compiler of Guile to WebAssembly, is a column, the Scheme on
WebAssembly beside the Schemes on JavaScript. The same programs, sizes, method and machine as
2026-11-07 (below), at commit `246c912`, the night of 2026-11-24, on mains power and awake throughout,
after the engines run (next section); the one-minute load 1.5 at the median run's end and 2.1 or less
for nine runs in ten. Every run is in
[benchmarks/results/stock-2026-11-24.jsonl](../benchmarks/results/stock-2026-11-24.jsonl) (6,186 runs,
1,099 cells), the report beside it as [stock-2026-11-24.md](../benchmarks/results/stock-2026-11-24.md),
and the charts as [stock-2026-11-24.html](../benchmarks/results/stock-2026-11-24.html). LIPS is
1.0.0-beta.23.1, as before, now installed globally.

### What moved since 2026-11-07

Nothing of ours. Every configuration is within 1% of 2026-11-07 in every class, but `main`'s and
built ahead of time's vectors (1.04x, two and four programs) and the tier's lists (0.97x, 18), each
one cell:
- **`lattice` under the tier**, 0.59x: 0.096 ms an iteration with a spread of 1.25, against 0.058
  up front. 2026-11-07 measured it again for the same spread and got 0.058; in the engines run, the
  same night, V8's tier gave 0.058. The tier's `lattice` has two modes, and this run's median fell on
  the slow one.
- **`array1` built ahead of time**, 1.19x: 0.64 ms with a spread of 1.18, the fast mode 2026-10-17
  had and 2026-11-07 did not.

Every other Scheme but Gambit is within 1% in every class too (Kawa's bignums 1.08x, `chudnovsky`),
so the machine is the same. Gambit 4.9.8's interpreter is 1.16-1.39x faster than 4.9.5's by class,
and its C 0.99-1.25x. Its JavaScript moved both ways: floats 0.81x and vectors 0.61x (`array1` 0.24x,
`simplex` 0.57x, `pnpoly` 0.48x, `puzzle` 0.48x), `mbrotZ` 1.54x, and `sjscompiler` 6.4x faster,
since its SRFIs, until now interpreted from a 2022 Gambit's source, are compiled.

### Our progression

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.32x [2.31-2.34] (8) | 1.15x [1.14-1.16] (8) | 108x [107-109] (8) | 0.99x [0.97-1.00] (8) | 1.08x [1.07-1.11] (8) | 308x [306-310] (8) |
| fixnum | 2.40x [2.38-2.42] (4) | 0.99x [0.98-0.99] (4) | 268x [264-270] (4) | 1.01x [1.00-1.02] (4) | 1.03x [1.03-1.04] (4) | 660x [654-664] (4) |
| bignum | 23.7x [23.6-24.0] (2) | 1.04x [1.04-1.05] (2) | 5.93x [5.84-5.95] (2) | 1.01x [1.00-1.02] (2) | 1.00x [0.98-1.01] (2) | 147x [144-149] (2) |
| flonum | 2.47x [2.46-2.48] (9) | 1.00x [0.99-1.01] (9) | 130x [129-131] (9) | 1.01x [1.01-1.01] (9) | 1.06x [1.05-1.06] (9) | 343x [341-343] (9) |
| list | 1.99x [1.99-2.00] (15) | 1.37x [1.36-1.38] (17) | 64.2x [63.8-65.0] (18) | 1.11x [1.09-1.11] (18) | 1.07x [1.06-1.07] (18) | 295x [294-296] (15) |
| vector | 18.4x [18.2-18.5] (2) | 1.03x [1.02-1.03] (4) | 114x [113-115] (4) | 1.02x [1.02-1.03] (4) | 1.08x [1.04-1.09] (4) | 3214x [2953-3233] (2) |
| string | 0.13x [0.13-0.13] (2) | 3.73x [3.70-3.76] (4) | 3.98x [3.83-4.05] (4) | 1.03x [1.01-1.07] (4) | 1.02x [0.99-1.03] (4) | 1.71x [1.70-1.73] (2) |
| continuation | 2.10x [2.07-2.12] (3) | 1.98x [1.94-1.99] (3) | 7.91x [7.86-8.05] (3) | 1.03x [1.02-1.04] (3) | 1.06x [1.05-1.07] (3) | 35.8x [35.3-36.1] (3) |

The tier is within 1.11x of up front in every class, the list class's 1.11 from 1.08 being
`lattice`'s slow mode; built ahead of time is within 1.08x of up front in every class.

### The groups

`sjs-interp`, the program interpreted: 0.41-0.73 times BiwaScheme's time, 2.7-14.7 times Gambit's
interpreter's (from 2.3-11.8, Gambit's being faster), 4.4-59.7 times Petite Chez's.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 4.05x [4.04-4.07] (8) | 1.81x [1.81-1.82] (8) | 0.63x [0.63-0.63] (8) |
| fixnum | 2.31x [2.28-2.34] (4) | 1.25x [1.24-1.27] (4) | 0.36x [0.35-0.36] (4) |
| bignum | 0.75x [0.75-0.77] (2) | 3.02x [2.96-3.07] (2) | 0.0014x [0.0014-0.0015] (2) |
| flonum | 1.66x [1.65-1.66] (9) | 0.70x [0.66-0.70] (9) | 0.27x [0.26-0.27] (9) |
| list | 2.90x [2.87-2.92] (18) | 2.73x [2.70-2.76] (17) | 0.43x [0.43-0.44] (16) |
| vector | 1.90x [1.89-1.91] (4) | 1.64x [1.64-1.66] (4) | 0.25x [0.25-0.25] (4) |
| string | 1.30x [1.27-1.35] (4) | 1.94x [1.86-2.01] (4) | 0.56x [0.54-0.60] (3) |
| continuation | 6.65x [6.63-6.69] (3) | 0.80x [0.80-0.81] (3) | 0.46x [0.46-0.47] (3) |

`sjs-ahead` on V8, against the Schemes compiled to run on it:

| class | gambit-js | hoot | plain-js |
|---|---|---|---|
| call | 0.60x [0.58-0.61] (8) | 0.41x [0.41-0.41] (8) | 1.14x [1.14-1.16] (3) |
| fixnum | 0.24x [0.23-0.24] (4) | 0.39x [0.39-0.39] (4) | 1.88x [1.86-1.91] (2) |
| bignum | 0.015x [0.014-0.016] (2) | 0.0088x [0.0088-0.0089] (2) | |
| flonum | 0.17x [0.16-0.17] (9) | 0.58x [0.58-0.58] (9) | 1.62x [1.62-1.62] (2) |
| list | 0.31x [0.30-0.31] (15) | 0.24x [0.24-0.24] (18) | |
| vector | 0.15x [0.14-0.15] (3) | 0.23x [0.22-0.23] (4) | |
| string | 0.14x [0.14-0.14] (4) | 0.028x [0.027-0.028] (4) | |
| continuation | 0.80x [0.78-0.81] (3) | 0.19x [0.19-0.19] (3) | |

Faster than Gambit's JavaScript in every class, as before, and than Hoot's WebAssembly in every class:
0.009-0.58 its time, by class. Hoot is faster on single programs: `cpstak` 0.39 ms to our 2.41, `mbrotZ`
(complex numbers) 4.6 to 22.9, `fft` 3.2 to 8.4, `simplex` 0.0047 to 0.0088. Looked into on
2026-11-25 ([benchmarks/results/hoot-wins-2026-11-25/](../benchmarks/results/hoot-wins-2026-11-25/README.md)),
one of the reasons is WebAssembly's: its tail calls grow no stack, and `cpstak`, every call a tail
call, takes twice Hoot's time even written by hand in JavaScript. The rest are ours: making a closure
is a third of `cpstak`'s time; complex arithmetic takes a long path through the tower, and `mbrotZ`
takes 6.3 ms with a fast path for it; `fft`'s values are integral inexacts, which are boxes; and
`simplex` makes each loop inside another loop as a closure on every turn of the outer one. Hoot is
furthest behind on strings (0.028) and bignums (0.0088). In Hoot 0.10.0's source, its bignums are
JavaScript `BigInt`s reached by a call out of WebAssembly for each operation, and its `string-set!`
builds the string again around the one character.

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 4.24x [4.22-4.26] (8) | 5.25x [5.23-5.27] (8) | 4.34x [4.32-4.36] (8) |
| fixnum | 2.31x [2.30-2.33] (4) | 2.62x [2.61-2.63] (4) | 2.61x [2.58-2.62] (4) |
| bignum | 0.76x [0.75-0.77] (2) | 0.90x [0.90-0.92] (2) | 0.67x [0.67-0.68] (2) |
| flonum | 1.71x [1.70-1.72] (9) | 2.04x [2.03-2.05] (9) | 2.31x [2.30-2.32] (9) |
| list | 3.66x [3.64-3.68] (18) | 6.01x [6.00-6.04] (18) | 4.71x [4.69-4.73] (18) |
| vector | 2.09x [2.08-2.18] (4) | 3.47x [3.45-3.62] (4) | 1.51x [1.50-1.57] (4) |
| string | 1.31x [1.28-1.34] (4) | 3.31x [3.28-3.38] (4) | 3.59x [3.56-3.68] (4) |
| continuation | 7.45x [7.39-7.48] (3) | 31.8x [31.6-31.9] (3) | 10.4x [10.4-10.5] (3) |

Against Chez and Racket, as on 2026-11-07 within 1-4%. Against Gambit's C, further behind than
before (fixnums 2.61 from 2.08, lists 4.71 from 4.30, continuations 10.4 from 8.98): Gambit 4.9.8's
C is the faster.

### What else it showed

- **The tier against compiling up front**: `compiler` 2.54 times an iteration, at unequal counts
  (R166); `lattice` 1.69, its slow mode, above; `sjscompiler` 1.33; `slatex` 1.15, its tier cell unsteady;
  `nucleic` 1.13, `dynamic` 1.12; every other program within 1.08.
- **In-process against the build**: `takl` 1.20 times built ahead of time, `conform` 1.19, `nucleic`
  1.17, `fibc` 1.12, `peval` 1.12, `puzzle` 1.10, `ctak` 1.09.
- **Within reach of the native compilers on some programs**: `sumfp` 0.21 times Chez's time, `sum`
  1.08, `array1` 1.55; and 10.7 times on `deriv`, 4.9 on `nboyer`, 4.5 on `earley`.

### Coverage and caveats

Every configuration of ours ran every program but `main`'s six failures and `equal` over the budget
for `main`'s and `sjs-pure`, as before. Hoot ran all 52. Gambit's JavaScript ran 48, as on
2026-11-07: `graphs` and `matrix` fail in SRFI 1's `fold` ("(Argument 1, kons) PROCEDURE expected"),
`quicksort` exhausts V8's stack, and `equal` is over the budget. Every other Scheme as before. The
caveats are 2026-10-16's: one machine, our sizes not upstream's, the tier's compiling in its figures,
preludes for the Schemes that need them. `slatex` raised the load to 14 itself, as macOS indexed the
files it writes, as in every stocktake; `ctak`, which runs next, was measured again at a load of 1.1-3.6,
its figures within 2% of the first (median 1.001).

## On three engines, 2026-11-24

Task 145: every Scheme of the stocktake that runs on JavaScript, and Hoot, run the same way on V8
(Node 24.11.1, V8 13.6), SpiderMonkey (162.0b1) and JavaScriptCore (build 327649), the engines of
Chrome, Firefox and Safari, the last two by their shells as jsvu installs them. Every earlier figure
is V8's, and much of the compiler's work has been shaped by what V8 does; this says which of it holds
elsewhere. The 52 programs of the full profile, 24 columns (each Scheme on each engine; plain
JavaScript has seven programs), 1,113 cells, at commit `246c912`, from 19:00 on 2026-11-24, the
programs that saw load measured again the next morning (below). Every run is in
[benchmarks/results/engines-2026-11-24.jsonl](../benchmarks/results/engines-2026-11-24.jsonl) (8,907
runs), the report as [engines-2026-11-24.md](../benchmarks/results/engines-2026-11-24.md); how the
columns run is in [benchmarks/lib/r7rs_shell_columns.js](../benchmarks/lib/r7rs_shell_columns.js)'s
header and `benchmarks/r7rs/README.md`, *Other JavaScript engines*.

**The figures here are each Scheme against itself on another engine**, its time on SpiderMonkey or
JavaScriptCore over its time on V8, run the same way on all three. The V8 columns of this run are not
the stocktake's: built ahead of time reads its count from a global, not from a constant, which moves
single programs 0.72-1.48x (1.04x over all of them) from the stocktake's cells, and LIPS runs its ES
module build, 2.6 times slower under Node than its command-line program. Every other Scheme's V8
cells agree with the stocktake's within 1.5%.

### Each Scheme on SpiderMonkey, against itself on V8

Time on SpiderMonkey over time on V8: above 1, slower than on V8. Geometric means over the programs
both ran.

| Scheme | call | fixnum | bignum | flonum | list | vector | string | continuation | programs, from-to |
|---|---|---|---|---|---|---|---|---|---|
| ours, interpreted | 0.94x (8) | 0.90x (4) | 0.84x (2) | 0.84x (9) | 0.92x (18) | 0.91x (4) | 0.94x (4) | 0.98x (3) | 0.61-1.76 |
| ours, the tier | 2.16x (7) | 1.54x (4) | 1.11x (2) | 1.78x (9) | 1.97x (18) | 2.30x (4) | 1.06x (4) | 1.71x (3) | 0.58-4.31 |
| ours, ahead of time | 2.36x (8) | 1.49x (4) | 0.88x (2) | 1.75x (9) | 1.96x (17) | 2.62x (4) | 1.05x (4) | 1.47x (3) | 0.50-6.61 |
| Gambit, to JavaScript | 1.54x (8) | 1.23x (4) | 1.12x (2) | 1.14x (9) | 1.29x (15) | 1.05x (3) | 1.25x (4) | 0.91x (3) | 0.58-2.12 |
| Hoot, to WebAssembly | 2.08x (8) | 3.03x (4) | 1.08x (2) | 1.82x (9) | 1.87x (18) | 2.19x (4) | 1.19x (4) | 5.36x (3) | 0.65-8.80 |
| BiwaScheme | 1.44x (8) | 1.11x (3) | | 0.78x (6) | 1.51x (9) | 0.82x (1) | 1.08x (1) | 1.40x (2) | 0.63-2.23 |
| LIPS | 1.09x (8) | 1.05x (3) | 1.05x (2) | 1.02x (5) | 1.07x (4) | 1.04x (1) | 1.06x (2) | 0.88x (2) | 0.85-1.36 |
| plain JavaScript | 1.14x (3) | 1.47x (2) | | 2.26x (2) | | | | | 1.04-4.31 |

### Each Scheme on JavaScriptCore, against itself on V8

| Scheme | call | fixnum | bignum | flonum | list | vector | string | continuation | programs, from-to |
|---|---|---|---|---|---|---|---|---|---|
| ours, interpreted | 0.50x (8) | 0.47x (4) | 0.59x (2) | 0.50x (9) | 0.54x (18) | 0.50x (4) | 0.55x (4) | 0.59x (3) | 0.37-0.87 |
| ours, the tier | 0.87x (8) | 0.92x (4) | 0.98x (2) | 1.27x (9) | 0.86x (18) | 0.72x (4) | 0.75x (4) | 0.79x (3) | 0.35-4.73 |
| ours, ahead of time | 0.89x (8) | 0.86x (4) | 0.84x (2) | 1.26x (9) | 0.83x (18) | 0.72x (4) | 0.76x (4) | 0.66x (3) | 0.33-6.69 |
| Gambit, to JavaScript | 0.76x (8) | 0.79x (4) | 0.60x (2) | 0.48x (9) | 0.61x (15) | 0.66x (3) | 0.77x (4) | 0.50x (3) | 0.35-1.76 |
| Hoot, to WebAssembly | 0.82x (8) | 1.31x (4) | 0.67x (2) | 1.50x (9) | 0.94x (18) | 1.23x (4) | 1.00x (4) | 0.93x (3) | 0.56-3.03 |
| BiwaScheme | 0.52x (8) | 0.42x (3) | | 0.43x (6) | 0.54x (9) | 0.41x (1) | 0.35x (1) | 0.53x (2) | 0.32-0.79 |
| LIPS | 0.87x (8) | 0.87x (3) | 0.88x (2) | 0.88x (5) | 0.87x (4) | 0.91x (1) | 0.80x (2) | 0.60x (2) | 0.55-0.93 |
| plain JavaScript | 0.53x (3) | 0.72x (2) | | 0.71x (2) | | | | | 0.51-1.00 |

### What it showed

- **Our interpreter is faster on both other engines than on V8**, and twice as fast on
  JavaScriptCore: 0.47-0.59 of V8's time by class, as BiwaScheme's is (0.35-0.54). Interpreters,
  which are JavaScript written by hand, gain on JavaScriptCore; what ours does is the evaluator's, which
  stays JavaScript.
- **Our compiled code is 1.5-2.6 times as slow on SpiderMonkey as on V8**, outside bignums and
  strings, where Gambit's is 0.91-1.54 times and plain JavaScript 1.14-2.26. On JavaScriptCore it is
  faster than on V8 in every class but floats (0.66-0.98; floats 1.26), where Gambit's is 0.48-0.79.
  So of the speed our compiled code has on V8, a part is V8's: SpiderMonkey takes it away, and
  JavaScriptCore gives Gambit more of a gain than it gives us.
- **Where we stand among the Schemes holds on every engine.** Built ahead of time, against Gambit's
  JavaScript, by class: V8 0.016-1.01 its time, SpiderMonkey 0.013-1.63, JavaScriptCore 0.023-1.34
  (the engines report's tables). Faster in every class but continuations on all three; on
  continuations level on V8 and slower on the other two (`ctak` 21.2 ms to Gambit's 12.8 on
  JavaScriptCore). The margin narrows most on SpiderMonkey: calls 0.96 its time from 0.62 on V8,
  vectors 0.38 from 0.14, lists 0.43 from 0.31. Against Hoot, faster in every class on every engine:
  V8 0.010-0.58, SpiderMonkey 0.008-0.56, JavaScriptCore 0.013-0.49. BiwaScheme and LIPS are far
  behind on all three.
- **Further from plain JavaScript off V8.** Built ahead of time over plain JavaScript, on V8,
  SpiderMonkey and JavaScriptCore: calls 1.22, 1.72, 2.02; small integers 2.06, 1.72, 2.76; floats 1.64,
  2.25, 5.93. By program:
  - `sumfp`, a loop over floats with integral values, is plain JavaScript's time on V8 and
    SpiderMonkey (0.94 ms and 4.04, plain 0.94 and 4.04) and 6.7 times it on JavaScriptCore (6.28 ms
    to 0.93).
  - `sum`, the loop task 141 is about, is 2.0 times plain JavaScript on V8, 1.33 on SpiderMonkey and
    5.3 on JavaScriptCore (0.0205 ms to 0.0039).
  - `fibfp` is 2.7, 5.0 and 5.2 times.
- **Allocation on SpiderMonkey.** The programs that allocate most are 2.1-3.1 times as slow there as
  on V8 built ahead of time: `gcbench` 3.06, `array1` 3.00, `diviter` 3.07, `graphs` 2.93, `lattice`
  2.63, `deriv` 2.45, `peval` 2.09. Gambit loses 1.0-1.6 on the same programs (`diviter` 2.1; `graphs` it fails), and on JavaScriptCore
  ours gains on them (0.38-0.91).
- **`cpstak` on SpiderMonkey**: 16.8 ms built ahead of time, 6.6 times V8's 2.5, and under the tier
  it stops with `too much recursion`, as `maze` built ahead of time does. Both are what the stack
  budget of compiled code (`compiledStack` in `src/core/interpreter/unwind.js`), sized on V8, does on
  an engine whose frames cost more: the one way an engine other than V8 breaks our code.
- **The tier's compiling costs more off V8**: the tier over built ahead of time is 1.06 over all 52
  programs on V8, 1.09 on SpiderMonkey and 1.10 on JavaScriptCore; on `compiler`, whose iterations
  carry the compiling, 2.00, 2.67 and 2.55.
- **Hoot's continuations on SpiderMonkey** are 5.4 times its V8 time by class (`ctak` 8.7, 1,442 ms to
  166), the largest of any Scheme's; on JavaScriptCore 0.93.

### Coverage and caveats

Correct on all three engines: ours interpreted, 52 of 52; the tier and built ahead of time 52 on V8
and JavaScriptCore, 51 on SpiderMonkey (`cpstak` and `maze`, above); Hoot 52 on each; Gambit 48 on V8
(as the stocktake) and 49 on the others, `quicksort` running there; BiwaScheme 30 on each, LIPS 27,
27 and 28, their failures the stocktake's or budgets.

- **The first pass of the run was slowed by itself.** jsvu's `jsc` is a shell script that starts the
  engine without `exec`, so when a run went over its budget the harness killed the script and left
  the engine running, at full speed, with nothing to stop it. Each such engine held a core; the load
  was 3-6 for the programs from `fib` to `browse` and some later ones. Once found, the stray engines
  were killed. The harness now starts each run in its own process group and kills the group after
  it (`runCommand` in `benchmarks/lib/r7rs_columns.js`), which a test checks with a script that
  leaves a child behind. The 29 programs that ran at that load were measured again on all 24 columns
  at a load of 1.1-3.6 (median 1.6). Their first cells were 1.061 times the second at the median,
  1.04-1.07 on every column, and none changed from running to failing or back, so the stray
  engines slowed every column alike: the ratios within the first pass were nearly right, the times
  were not. The later cells replace the earlier in the report.
- **Shells, not browsers.** The engines run as their shells, with their default settings; a browser
  may set them otherwise, and a page has more to do. SpiderMonkey's shell is a beta, JavaScriptCore's
  a build of the trunk.
- One machine, an Apple M1 Pro; plain JavaScript has seven programs; the other caveats are the
  stocktake's.

## Taking stock, 2026-11-07

The fourth stocktake, three weeks after the third, after task 135 (saved frames made by constructors, so that V8 stops allocating them in the old
generation), the one change since to what a program compiles to; 134, 136, 138-140 were measurements
and diagnoses, and 144 changed the source maps. The same programs, sizes, columns and
method as 2026-10-17 (below), on the same machine, at commit `3470f85`, the night of 2026-11-07, on mains
power and awake throughout, the one-minute load 1.6 at the median run's end and 2.3 or less for nine
runs in ten. Every run is in
[benchmarks/results/stock-2026-11-07.jsonl](../benchmarks/results/stock-2026-11-07.jsonl) (5,974 runs,
1,047 cells), the report beside it as [stock-2026-11-07.md](../benchmarks/results/stock-2026-11-07.md),
and the charts as [stock-2026-11-07.html](../benchmarks/results/stock-2026-11-07.html). LIPS is
1.0.0-beta.23.1, as before, installed again outside the repository.

**New in this report: intervals.** Each ratio in the report now carries, in brackets, a 95% interval
from a percentile bootstrap that resamples each cell's own samples (1,000 replicates, a fixed seed):
`5.26x [5.25-5.28] (8)`. It measures the noise between runs on this machine, not the choice of
programs or the process-to-process variance of V8's compiling, which no single process can show. Most
intervals are within 1-2% of their figure; the widest of ours, against Gambit's JavaScript on bignums
(0.015x [0.012-0.017]), comes from Gambit's unsteady runs, nine of its cells above a spread of 1.15.

### What moved since 2026-10-17

How many times faster each configuration of ours is than in the third stocktake, over the programs both
timed. Every other Scheme's figures are within 1% of 2026-10-17 in every class (LIPS, a new
installation again, aside), so the machine is the same and none of what follows is it.

| ours | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| `sjs-tier` | 1.00x (8) | 1.01x (4) | 1.00x (2) | 1.00x (9) | 1.04x (18) | 1.00x (4) | 1.03x (4) | 1.31x (3) |
| `sjs-upfront` | 1.01x (8) | 1.01x (4) | 1.00x (2) | 1.00x (9) | 1.01x (18) | 1.00x (4) | 1.02x (4) | 1.27x (3) |
| `sjs-ahead` | 1.00x (8) | 0.97x (4) | 1.00x (2) | 1.00x (9) | 1.01x (18) | 0.96x (4) | 1.03x (4) | 1.07x (3) |
| `sjs-interp` | 1.01x (8) | 1.01x (4) | 1.02x (2) | 1.01x (9) | 1.00x (18) | 1.00x (4) | 1.03x (4) | 1.00x (3) |

- **Continuations in-process**, 1.31x under the tier and 1.27x up front: 135's frames. `ctak` 1.65x
  under the tier and `fibc` 1.35x; in-process is now 1.07-1.13 times built ahead of time on both, from
  1.48-1.50.
- **The tier's `lattice`**, 1.73x faster, now level with up front (1.71 times it before), which 135's
  commit did not report; up front and built ahead of time are within 1% of 2026-10-17 on it.
- **Two programs built ahead of time slower.** `array1`, 0.84x: on 2026-10-17 its five runs split
  between 0.63 and 0.74 ms, and the median fell on the fast mode; now all five are 0.75, the same as up
  front. `sum`, 0.87x built ahead of time and 0.90x up front, steady at 12.4 and 11.9 µs in three fresh
  runs against 10.8 and 10.75 on 2026-10-17 (13.9 and 14.1 on 2026-10-16): the 0.89x that 135's commit
  reported, with its loop's code unchanged. Task 136 found why: the loop reached plain JavaScript's
  speed only inlined into a caller that gave it a constant (R165), and 135 grew the thunk the benchmark
  times from 459 bytes of bytecode to 461, past V8's limit for inlining, 460. Task 141 is the remedy.
  `sum` is now 1.09 times Chez's time, from 0.94.

### Our progression

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.34x [2.29-2.36] (8) | 1.15x [1.14-1.18] (8) | 108x [107-109] (8) | 0.99x [0.97-1.00] (8) | 1.08x [1.07-1.11] (8) | 310x [308-312] (8) |
| fixnum | 2.41x [2.39-2.43] (4) | 0.98x [0.98-0.99] (4) | 269x [266-271] (4) | 1.00x [0.99-1.02] (4) | 1.04x [1.02-1.04] (4) | 662x [658-667] (4) |
| bignum | 23.7x [23.4-23.8] (2) | 1.05x [1.05-1.07] (2) | 5.85x [5.76-5.87] (2) | 1.01x [1.00-1.02] (2) | 1.00x [0.97-1.01] (2) | 147x [143-147] (2) |
| flonum | 2.47x [2.44-2.48] (9) | 1.01x [1.00-1.02] (9) | 129x [128-130] (9) | 1.02x [1.01-1.02] (9) | 1.06x [1.05-1.06] (9) | 345x [343-346] (9) |
| list | 1.99x [1.98-2.00] (15) | 1.37x [1.36-1.37] (17) | 66.5x [66.2-66.9] (18) | 1.08x [1.07-1.08] (18) | 1.06x [1.06-1.07] (18) | 294x [293-296] (15) |
| vector | 18.9x [18.6-19.3] (2) | 1.03x [1.02-1.04] (4) | 114x [113-114] (4) | 1.02x [0.99-1.02] (4) | 1.05x [1.04-1.07] (4) | 3053x [3010-3095] (2) |
| string | 0.13x [0.13-0.13] (2) | 3.76x [3.71-3.78] (4) | 4.01x [3.96-4.08] (4) | 1.02x [1.00-1.03] (4) | 1.02x [1.01-1.02] (4) | 1.70x [1.69-1.72] (2) |
| continuation | 2.11x [2.09-2.13] (3) | 1.96x [1.95-1.98] (3) | 7.95x [7.80-8.02] (3) | 1.04x [1.03-1.06] (3) | 1.06x [1.04-1.07] (3) | 36.3x [35.7-36.7] (3) |

The tier is within 1.08x of up front in every class; built ahead of time within 1.08x of up front in
every class, continuations from 1.25x.

### The groups

`sjs-interp`, the program interpreted, is where it was: 0.41-0.74 times BiwaScheme's time, 2.3-11.8 times
Gambit's interpreter's, 4.4-59.8 times Petite Chez's.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 4.05x [4.04-4.06] (8) | 1.80x [1.80-1.81] (8) | 0.63x [0.62-0.63] (8) |
| fixnum | 2.31x [2.30-2.33] (4) | 1.24x [1.24-1.26] (4) | 0.36x [0.35-0.36] (4) |
| bignum | 0.75x [0.73-0.77] (2) | 3.00x [2.99-3.04] (2) | 0.0013x [0.0013-0.0014] (2) |
| flonum | 1.67x [1.66-1.68] (9) | 0.70x [0.65-0.70] (9) | 0.27x [0.27-0.27] (9) |
| list | 2.82x [2.81-2.83] (18) | 2.65x [2.64-2.66] (17) | 0.42x [0.42-0.42] (16) |
| vector | 1.90x [1.89-1.91] (4) | 1.65x [1.64-1.66] (4) | 0.25x [0.25-0.26] (4) |
| string | 1.29x [1.26-1.30] (4) | 1.91x [1.87-1.93] (4) | 0.56x [0.56-0.57] (3) |
| continuation | 6.72x [6.66-6.84] (3) | 0.81x [0.80-0.83] (3) | 0.47x [0.46-0.48] (3) |

`sjs-ahead` on V8: faster than Gambit's JavaScript in every class (0.015-0.78 its time), and 1.15 times
plain JavaScript's time on calls, 1.90 on small integers, 1.62 on floats.

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 4.25x [4.09-4.27] (8) | 5.26x [5.25-5.28] (8) | 4.37x [4.35-4.39] (8) |
| fixnum | 2.32x [2.29-2.33] (4) | 2.62x [2.60-2.63] (4) | 2.08x [2.07-2.09] (4) |
| bignum | 0.76x [0.73-0.76] (2) | 0.90x [0.90-0.93] (2) | 0.56x [0.56-0.58] (2) |
| flonum | 1.72x [1.71-1.72] (9) | 2.05x [2.04-2.05] (9) | 2.18x [2.17-2.18] (9) |
| list | 3.69x [3.67-3.70] (18) | 6.04x [6.01-6.05] (18) | 4.30x [4.29-4.32] (18) |
| vector | 2.18x [2.16-2.20] (4) | 3.61x [3.60-3.64] (4) | 1.48x [1.48-1.49] (4) |
| string | 1.31x [1.30-1.33] (4) | 3.38x [3.22-3.41] (4) | 3.42x [3.40-3.47] (4) |
| continuation | 7.40x [7.30-7.50] (3) | 31.7x [31.4-32.1] (3) | 8.98x [8.83-9.10] (3) |

Against Chez, built ahead of time takes 2.05 to 6.04 times its time outside bignums and continuations,
from 2.05 to 6.07; continuations 31.7, from 33.8. Gambit's C now builds `compiler`, so its list
figure covers 18 programs, from 17.

### What else it showed

- **The tier against compiling up front**: `compiler` 2.49 times an iteration, which at equal counts is
  the same time once warm (R166); `sjscompiler` 1.33, for the same reason; `nucleic` 1.17, `dynamic`
  1.14; every other program within 1.08, `lattice` among them.
- **In-process against the build**: `takl` 1.20 times built ahead of time, `fibc` 1.13, `puzzle` 1.11,
  `ctak` 1.07, `ack` 1.05.
- **Within reach of the native compilers on some programs**: `sumfp` 0.21 times Chez's time, `sum`
  1.09, `array1` 1.84; and 10.7 times on `deriv`, 4.9 on `nboyer`, 4.6 on `earley`.
- **The Stage 2a bake-off with its variance.** Run again in 20 fresh processes, each the median of
  seven runs ([benchmarks/results/bakeoff-variance-2026-11-07.md](../benchmarks/results/bakeoff-variance-2026-11-07.md),
  at the bake-off's last working commit, `e62530a`, since its manifest has drifted from the current
  benchmarks): convention B 17.7 times the interpreter (processes 17.3-18.0, 95% interval of the median
  17.6-17.7), A 13.0 (12.6-13.2), B over A 1.36 (1.33-1.40). The ranking the project's design rests on
  holds in every process.

### Coverage and caveats

Every configuration of ours ran every program but `main`'s six failures and `equal` over the budget for
`main`'s and `sjs-pure`, as before. Gambit's C built `compiler`, which it could not before. LIPS ran 28
programs as before, `mbrot` now within the budget and `lattice` now over it. Every other Scheme as
before. The caveats are 2026-10-16's: one machine, our sizes not upstream's, the tier's compiling in its
figures, preludes for the Schemes that need them. `slatex` raised the load to 15 itself, as macOS
indexed the files it writes; `ctak`, which ran next, saw load up to 13 and was measured again at 1.3-3.8,
its figures agreeing to 2%. `lattice` was measured again too, for its tier cell's spread of 1.63; the
cell came back at a spread of 1.05 and 1.35 times faster, and the other columns agreed to 1%.

## Taking stock, 2026-10-17

The third stocktake, a day after the second and after tasks 133 (a tail call through a procedure's own
global loops in-process too) and 124 (sums of small integers tested as 32-bit integers first), with the
CLI's compile cache on, which no column's timing includes. The same programs, sizes and method as
2026-10-16 (below), on the same machine, at commit `829dad6`, the night of 2026-10-17, on mains power
and awake throughout, the one-minute load 1.7 at the median run's end. Every run is in
[benchmarks/results/stock-2026-10-17.jsonl](../benchmarks/results/stock-2026-10-17.jsonl) (5,801 runs,
995 cells), the report beside it as [stock-2026-10-17.md](../benchmarks/results/stock-2026-10-17.md),
and the charts as [stock-2026-10-17.html](../benchmarks/results/stock-2026-10-17.html).

The columns are 2026-10-16's. LIPS, whose installation outside the repository had lost its files, was
installed again at the same version and measured the next day into the same records: 28 programs as
before, `lattice` now within the budget, most within 7% of 2026-10-16 but `deriv`, `primes` and
`simplex`, 1.4 to 6 times slower on the new installation. Each figure is ours over theirs, a geometric
mean over the class's programs both ran: above 1, ours is slower.

### What moved since 2026-10-16

How many times faster each configuration of ours is than in the second stocktake, over the programs both
timed. Every other Scheme's figures are 1-3% faster too, on a quieter machine (load 1.7 against 2.6),
so about 2% of each figure below is the machine.

| ours | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| `sjs-tier` | 1.16x (8) | 1.15x (4) | 1.02x (2) | 1.02x (9) | 1.05x (18) | 1.07x (4) | 1.03x (4) | 1.02x (3) |
| `sjs-upfront` | 1.21x (8) | 1.14x (4) | 1.02x (2) | 1.02x (9) | 1.06x (18) | 1.06x (4) | 1.05x (4) | 1.03x (3) |
| `sjs-ahead` | 1.02x (8) | 1.15x (4) | 1.01x (2) | 1.02x (9) | 1.05x (18) | 1.14x (4) | 0.99x (4) | 1.00x (3) |
| `sjs-interp` | 1.01x (8) | 1.03x (4) | 1.02x (2) | 1.02x (9) | 1.02x (18) | 1.02x (4) | 1.01x (4) | 1.02x (3) |

- **Calls in-process**, 1.16x under the tier and 1.21x up front, built ahead of time level: 133's loops,
  which a build had always had. `takl` under the tier takes 1.19 times its built time, from 2.0.
- **Small integers**, 1.14-1.15x in every compiled configuration, and vectors 1.07-1.14x: 124's test.
  `sum` takes 0.94 times Chez's time and `nqueens` 1.64 times plain JavaScript's, from 1.97.

### Our progression

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.33x (8) | 1.14x (8) | 109x (8) | 0.98x (8) | 1.09x (8) | 309x (8) |
| fixnum | 2.43x (4) | 0.97x (4) | 268x (4) | 1.00x (4) | 1.08x (4) | 685x (4) |
| bignum | 23.7x (2) | 1.03x (2) | 5.98x (2) | 1.01x (2) | 1.00x (2) | 147x (2) |
| flonum | 2.48x (9) | 1.00x (9) | 130x (9) | 1.01x (9) | 1.05x (9) | 344x (9) |
| list | 2.00x (15) | 1.37x (17) | 64.0x (18) | 1.11x (18) | 1.06x (18) | 294x (15) |
| vector | 19.9x (2) | 1.03x (4) | 114x (4) | 1.01x (4) | 1.09x (4) | 3500x (2) |
| string | 0.13x (2) | 3.73x (4) | 4.00x (4) | 1.02x (4) | 1.01x (4) | 1.64x (2) |
| continuation | 2.12x (3) | 1.96x (3) | 6.03x (3) | 1.08x (3) | 1.25x (3) | 33.9x (3) |

Built ahead of time is now within 1.09x of up front on calls, from 1.29x; the tier is level with up
front but on lists (1.11x, `compiler` and `lattice`) and continuations.

### The groups

`sjs-interp`, the program interpreted, is where it was: 0.41-0.70 times BiwaScheme's time, 2.3-11.8 times
Gambit's interpreter's, 4.5-60 times Petite Chez's.

`sjs-tier` against the Schemes that compile as the program runs:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 4.03x (8) | 1.81x (8) | 0.63x (8) |
| fixnum | 2.33x (4) | 1.26x (4) | 0.36x (4) |
| bignum | 0.75x (2) | 3.01x (2) | 0.0014x (2) |
| flonum | 1.66x (9) | 0.70x (9) | 0.26x (9) |
| list | 2.95x (18) | 2.75x (17) | 0.44x (16) |
| vector | 1.90x (4) | 1.65x (4) | 0.25x (4) |
| string | 1.32x (4) | 1.96x (4) | 0.59x (3) |
| continuation | 8.84x (3) | 1.06x (3) | 0.61x (3) |

`sjs-ahead` on V8: faster than Gambit's JavaScript in every class (0.16-0.88 its time), and 1.15 times
plain JavaScript's time on calls, 1.77 on small integers, 1.62 on floats.

`sjs-ahead` against the native compilers:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 4.20x (8) | 5.26x (8) | 4.39x (8) |
| fixnum | 2.25x (4) | 2.54x (4) | 2.02x (4) |
| bignum | 0.76x (2) | 0.90x (2) | 0.56x (2) |
| flonum | 1.72x (9) | 2.05x (9) | 2.18x (9) |
| list | 3.71x (18) | 6.07x (18) | 4.05x (17) |
| vector | 2.08x (4) | 3.45x (4) | 1.42x (4) |
| string | 1.37x (4) | 3.48x (4) | 3.51x (4) |
| continuation | 7.93x (3) | 33.8x (3) | 9.62x (3) |

### What else it showed

- *(2026-10-18: at equal counts `compiler` takes the same time an iteration under the tier and up front
  once warm, 4.96 and 4.95 ms; the 2.55 divides a fixed 0.19 s of the tier's compiling by 28 iterations
  against up front's 94 (R166).)*
- **The tier against compiling up front**: `compiler` 2.55 times (19.8 ms an iteration against 7.8) and
  `lattice` 1.71, as before, and `sjscompiler` 1.36, whose time an iteration falls with the count each column calibrates (R155); `dynamic` 1.14, `nucleic` 1.12, and every other program within 1.1. The first pass of `compiler` ran while
  Gambit's build of it to C kept GCC busy, and every column's figure for it was 7-45% slower than
  measured again at load 2.0: the stocktakes before measured it under the same build, and their
  `compiler` figures are suspect.
- **In-process against the build**, after 133: `fibc` 1.48 times built ahead of time under the tier,
  `ctak` 1.50, `puzzle` 1.27; `takl` 1.19, `ack` 1.05.
- **Within reach of the native compilers on some programs**: `sum` 0.94 times Chez's time, `sumfp` 0.21,
  `array1` 1.54; and 10.7 times on `deriv`, 4.9 on `nboyer`, 4.6 on `earley`.

### Coverage and caveats

Coverage is 2026-10-16's: every configuration of ours ran every program but `main`'s six failures and
`equal` over the budget for `main`'s and `sjs-pure`; Gambit's C could not build `compiler`; the other
Schemes as before. The caveats are 2026-10-16's: one machine, our sizes not upstream's, the tier's
compiling in its figures, preludes for the Schemes that need them. `ctak` and `compiler`, whose first
runs saw load above 4, were measured again at 1.7 and 2.0; `ctak`'s figures agreed to 5%.


## Taking stock, 2026-10-16

The second stocktake, four days and tasks 112-132 after the first (*Taking stock, 2026-10-12*,
below): every configuration of ours, `main`'s interpreter and every other Scheme installed here, on
the 51 programs of `--profile full` and `sjscompiler`, this implementation's compiler as a program, at
the manifest's sizes, each cell the median of up to five runs, the columns taking turns
(`benchmarks/compare_r7rs.js --columns stock`). Apple M1 Pro, 10 cores, 16 GB, Node v24.11.1, commit
`a942421`, `main` at `00e8359`. Every run is kept in
[benchmarks/results/stock-2026-10-16.jsonl](../benchmarks/results/stock-2026-10-16.jsonl) (6,622 runs,
1,047 cells and 161 cells of programs measured again), the full report, every program under every
column, is [benchmarks/results/stock-2026-10-16.md](../benchmarks/results/stock-2026-10-16.md), and the
charts are [benchmarks/results/stock-2026-10-16.html](../benchmarks/results/stock-2026-10-16.html).

The columns are the first stocktake's, and Kawa 3.1.1, which compiles a program to JVM bytecode as it
loads it, among the Schemes that compile as the program runs. Two things are measured differently:
every configuration of ours but `main`'s interpreter runs a program closed, as
the CLI runs a user's (132), where the first stocktake gave the tier and up front each program open;
and `equal`, which does its work once whatever count it is given, runs at a count of one (117), so
every Scheme's figure for it is now a run, where the natives' were a run divided by a count.

Each figure below is ours over theirs, a geometric mean over the class's programs both ran (how many in
parentheses): above 1, ours is slower.

### What moved since 2026-10-12

How many times faster each configuration of ours is than in the first stocktake, over the programs both
timed, each the earlier time over the later:

| ours | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| `sjs-main` | 1.01x (8) | 0.99x (4) | 1.01x (2) | 0.98x (9) | 0.99x (15) | 0.94x (2) | 0.99x (2) | 0.99x (3) |
| `sjs-pure` | 1.01x (8) | 0.99x (4) | 1.01x (2) | 1.01x (9) | 0.98x (16) | 1.01x (4) | 0.98x (4) | 0.99x (3) |
| `sjs-interp` | 1.01x (8) | 0.98x (4) | 1.01x (2) | 0.99x (9) | 1.08x (17) | 1.00x (4) | 1.07x (4) | 0.98x (3) |
| `sjs-tier` | 1.18x (8) | 1.47x (4) | 1.01x (2) | 1.09x (9) | 1.60x (17) | 2.39x (4) | 1.12x (4) | 1.06x (3) |
| `sjs-upfront` | 1.12x (8) | 1.50x (4) | 1.02x (2) | 1.08x (9) | 1.31x (17) | 1.69x (4) | 1.09x (4) | 1.05x (3) |
| `sjs-ahead` | 1.16x (8) | 1.32x (4) | 1.01x (2) | 1.06x (9) | 1.25x (17) | 1.78x (4) | 1.15x (4) | 1.07x (3) |

- **Compiled code is 1.05 to 2.4 times faster by class**, bignums level. Much of it is the closed
  world: a closed unit's code tests no primitive it imports (126, 123). Built ahead of time, which ran
  closed in both stocktakes, is the compiler's gain alone: small integers 1.32x, vectors 1.78x --
  `nqueens` 1.60x, `array1` 1.61x.
- **Programs fixed one at a time** carry the list and vector figures: `equal` 6.5 times faster built
  ahead of time (117), `gcbench` 5.0 (118), and under the tier `scheme` 8.7, `matrix` 4.7 and
  `lattice` 3.2 (112, 130). Without those five, the list class is 1.13x built ahead of time and 1.23x
  under the tier, vectors 1.34x and 1.26x.
- **Interpreted, the libraries' code** is faster: `read1` 1.49x as the system ships (6.2 ms to 4.2), its
  time in `read`, library code whose table 126 built without primitive guards, the likeliest cause. The
  interpreter itself has not changed; nor has `main`'s.

### Our progression

How many times faster each configuration is than the one before it.

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.36x (8) | 1.14x (8) | 94.8x (8) | 0.94x (8) | 1.29x (8) | 309x (8) |
| fixnum | 2.44x (4) | 0.97x (4) | 240x (4) | 1.01x (4) | 1.07x (4) | 614x (4) |
| bignum | 23.7x (2) | 1.02x (2) | 5.97x (2) | 1.01x (2) | 1.00x (2) | 147x (2) |
| flonum | 2.50x (9) | 1.00x (9) | 130x (9) | 1.02x (9) | 1.05x (9) | 344x (9) |
| list | 2.01x (15) | 1.36x (17) | 62.1x (18) | 1.11x (18) | 1.07x (18) | 291x (15) |
| vector | 20.4x (2) | 1.02x (4) | 108x (4) | 1.02x (4) | 1.02x (4) | 2988x (2) |
| string | 0.13x (2) | 3.73x (4) | 3.93x (4) | 1.00x (4) | 1.07x (4) | 1.64x (2) |
| continuation | 2.10x (3) | 1.95x (3) | 6.05x (3) | 1.06x (3) | 1.29x (3) | 34.0x (3) |

- The tier is now worth 62 to 240 times the interpreter on calls, integers, floats, lists and vectors,
  from 44 to 161, and 4 to 6 on strings, bignums and continuations, where the time is in the runtime,
  as before.
- **Compiling up front gains little on the tier but on lists** (1.11x), from 1.34x: of the four
  programs on which the tier was slowest, two are level with it now (*What else it showed*).
- **Built ahead of time is still the fastest on calls and continuations**, 1.29x up front's, a gap that
  has not moved since the first stocktake (*What else it showed*).

### Interpreters, the program interpreted

`sjs-interp`, the program interpreted on the compiled system:

| class | biwascheme | lips | gsi | racket-interp | petite | chibi | guile-interp |
|---|---|---|---|---|---|---|---|
| call | 0.69x (8) | 0.016x (8) | 10.8x (8) | 5.87x (8) | 58.6x (8) | 14.8x (8) | 9.75x (8) |
| fixnum | 0.67x (3) | 0.045x (3) | 11.6x (4) | 6.04x (4) | 59.7x (4) | 20.7x (4) | 10.3x (4) |
| bignum | | 0.0014x (2) | 2.34x (2) | 2.46x (2) | 4.53x (2) | 0.0060x (2) | 7.62x (2) |
| flonum | 0.44x (6) | 0.044x (5) | 11.9x (9) | 6.85x (9) | 46.3x (9) | 7.66x (9) | 9.69x (9) |
| list | 0.62x (9) | 0.0018x (4) | 11.5x (18) | 5.40x (18) | 39.1x (18) | 4.72x (18) | 8.30x (17) |
| vector | 0.41x (1) | 0.066x (1) | 7.83x (4) | 5.20x (4) | 36.1x (4) | 15.8x (3) | 5.96x (4) |
| string | 0.49x (1) | 0.0081x (2) | 3.93x (4) | 1.42x (4) | 7.28x (4) | 0.27x (4) | 3.07x (4) |
| continuation | 0.74x (2) | 0.10x (2) | 10.3x (3) | 4.77x (3) | 44.9x (3) | 1.95x (3) | 3.74x (3) |

The interpreter has not changed, and these figures are within a few percent of the first stocktake's
report, but for lists, whose means now take in `equal` as a run and `sjscompiler`, and strings, 1.07
times faster with the libraries' code.

### Compiling as the program runs

`sjs-tier` against Racket's JIT mode, Guile, and Kawa:

| class | racket-jit | guile | kawa |
|---|---|---|---|
| call | 4.65x (8) | 2.07x (8) | 0.71x (8) |
| fixnum | 2.59x (4) | 1.39x (4) | 0.44x (4) |
| bignum | 0.76x (2) | 3.04x (2) | 0.0016x (2) |
| flonum | 1.67x (9) | 0.70x (9) | 0.26x (9) |
| list | 3.03x (18) | 2.85x (17) | 0.45x (16) |
| vector | 2.01x (4) | 1.74x (4) | 0.27x (4) |
| string | 1.37x (4) | 2.03x (4) | 0.61x (3) |
| continuation | 8.92x (3) | 1.08x (3) | 0.62x (3) |

Against Racket's JIT mode and Guile, over the programs both stocktakes timed, `equal` left out, then
and now:

| class | racket-jit | guile |
|---|---|---|
| call | 5.42 -> 4.65 (8) | 2.44 -> 2.07 (8) |
| fixnum | 3.82 -> 2.59 (4) | 2.06 -> 1.39 (4) |
| bignum | 0.75 -> 0.76 (2) | 3.01 -> 3.04 (2) |
| flonum | 1.81 -> 1.67 (9) | 0.77 -> 0.70 (9) |
| list | 4.70 -> 3.16 (16) | 4.23 -> 2.84 (16) |
| vector | 4.82 -> 2.01 (4) | 4.19 -> 1.74 (4) |
| string | 1.53 -> 1.37 (4) | 2.27 -> 2.03 (4) |
| continuation | 9.49 -> 8.92 (3) | 1.14 -> 1.08 (3) |

The tier is faster than Kawa in every class, 1.4 to 4 times and 600 on bignums; level with Guile on
continuations and ahead of it on floats, and 1.4 to 3 times behind it elsewhere.

### Compiled, on V8

`sjs-ahead` against Gambit compiled to JavaScript, run by the same Node, and plain JavaScript:

| class | gambit-js | plain-js |
|---|---|---|
| call | 0.60x (8) | 1.18x (3) |
| fixnum | 0.29x (4) | 2.20x (2) |
| bignum | 0.016x (2) | |
| flonum | 0.20x (9) | 1.64x (2) |
| list | 0.30x (15) | |
| vector | 0.27x (3) | |
| string | 0.16x (4) | |
| continuation | 0.86x (3) | |

Faster than Gambit's JavaScript in every class, 1.2 to 6 times and 60 on bignums, and within 1.2 to
2.2 times of plain JavaScript, from 1.4 to 3: `fib` 1.31 ms against plain JavaScript's 0.94, `nqueens`
1.51 against 0.77.

### Compiled to machine code, for scale

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 4.30x (8) | 5.33x (8) | 4.44x (8) |
| fixnum | 2.48x (4) | 2.86x (4) | 2.27x (4) |
| bignum | 0.76x (2) | 0.91x (2) | 0.57x (2) |
| flonum | 1.72x (9) | 2.04x (9) | 2.19x (9) |
| list | 3.81x (18) | 6.27x (18) | 4.11x (17) |
| vector | 2.32x (4) | 3.88x (4) | 1.59x (4) |
| string | 1.34x (4) | 3.43x (4) | 3.46x (4) |
| continuation | 7.91x (3) | 33.9x (3) | 9.52x (3) |

Over the programs both stocktakes timed, `equal` left out, then and now:

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 4.90 -> 4.30 (8) | 6.16 -> 5.33 (8) | 5.13 -> 4.44 (8) |
| fixnum | 3.32 -> 2.48 (4) | 3.77 -> 2.86 (4) | 3.01 -> 2.27 (4) |
| bignum | 0.76 -> 0.76 (2) | 0.90 -> 0.91 (2) | 0.57 -> 0.57 (2) |
| flonum | 1.82 -> 1.72 (9) | 2.19 -> 2.04 (9) | 2.34 -> 2.19 (9) |
| list | 4.66 -> 4.14 (16) | 7.38 -> 6.51 (16) | 4.68 -> 4.13 (15) |
| vector | 4.17 -> 2.32 (4) | 6.89 -> 3.88 (4) | 2.83 -> 1.59 (4) |
| string | 1.54 -> 1.34 (4) | 3.95 -> 3.43 (4) | 4.03 -> 3.46 (4) |
| continuation | 8.51 -> 7.91 (3) | 36.3 -> 34.0 (3) | 10.3 -> 9.52 (3) |

Within 1.3 to 6.3 times of the native compilers but for continuations, 7.9 to 34; level with them, or
ahead, on bignums. Over the programs both stocktakes timed, from 1.5-7.4 to 1.3-6.5, and on vectors
1.6 times Gambit's C, from 2.8.

### What else it showed

- *(2026-10-18: `compiler`'s 2.64 compared different counts; at equal counts the tier is as fast an
  iteration as up front once warm (R166).)*
- **The tier is slower than compiling up front on two programs, from four**: `compiler` 2.64 times
  (26.9 ms an iteration against 10.2), and `lattice` 1.69 times, whose five runs under the tier were
  0.096 to 0.101 ms an iteration but one at 0.060, up front's speed (0.057). `scheme` is level, from
  7.5 times, and `matrix` 1.05, from 4.3 (112, 130). Under the tier `compiler` has 837 of its 1,349
  definitions compiled, and up front 1,041. Recorded in `docs/compiler_plan.md`.
- **Compiled in-process, call-heavy programs take up to twice as long as built ahead of time**: up
  front against built ahead of time, `takl` 1.98 times (3.50 ms against 1.76), `fibc` 1.58, `ctak`
  1.53, `ack` 1.43, `mazefun` 1.43, `diviter` 1.36; the tier is level with up front on them. `takl`
  was 1.99 in the first stocktake, before any of the closed world. `takl` calls none of the libraries'
  procedures, so this is not the libraries' code running slower in-process (116). Recorded in
  `docs/compiler_plan.md`.

  > **2026-10-17 (task 133):** a tail call through a procedure's own global looped only in a build:
  > in-process the global holds the closure the code runs for, and the test of identity failed. Under
  > the tier `takl` is 1.20 times its built time, `ack` 1.09, `tak` 1.03, `mazefun` 1.17, and the call
  > class 1.15x faster; `fibc`, `ctak` and `puzzle` keep their gap, for another reason
  > (`benchmarks/results/self-loops-2026-10-17/`).
- **`equal`, measured as a run**: built ahead of time 1.60 s, under the tier 2.22, against Gambit's C
  0.25 s, its interpreter 0.28, Chez 0.43, Petite Chez 0.46, Racket 1.58 and Kawa 2.37; Chibi 25.6 s,
  and Guile, compiled or interpreting, over the budget.
- **`gcbench`**: 1.29 s built ahead of time, from 6.41 -- Racket 1.01, Guile 1.07, Chez 0.46, Kawa
  2.80, Gambit's C 5.38.
- **`read1`**, its time in `read`: 3.83 ms built ahead of time and 4.18 as shipped, where `main`'s
  reader, written in JavaScript, takes 3.59 -- 1.07 and 1.16 times its time, from 1.7 as shipped. Chez
  takes 0.22 ms.
- **`sjscompiler`**: 74 ms an iteration built ahead of time, 86 under the tier, 69 up front, against
  Chez's 13.2, Racket's 19.1, Guile's 28.9 and Gambit's C 29.6. Not set beside its run of 2026-10-14:
  the program is the compiler of the commit measured, which has grown since.
- **Slower since the first stocktake**: `conform` with nothing compiled, 1.18 times (3.03 s to 3.56),
  and within 9% the rest -- `slatex` up front 1.09, `ctak` under the tier 1.08, `fibc` up front 1.07;
  not looked into.

### Coverage

As in the first stocktake: every configuration of ours ran every program, but `main`, which fails six
-- `compiler` (immutable strings), `sjscompiler` (a JavaScript syntax error), `gcbench`, `matrix` and
`slatex` (dot notation), `parsing` (`read-char` gave strings) -- and exceeds the budget on `equal`, as
`sjs-pure` does. Gambit compiled to C could not build `compiler`, its GCC past the build's budget;
Gambit's JavaScript fails `quicksort` (the JavaScript stack), `graphs` and `matrix` (its own `fold`),
and exceeds the budget on `equal`. Kawa ran 49 of 52: `conform` and `parsing` fail the JVM's
verifier, and `compiler` a cast. BiwaScheme ran 30, answering `puzzle` and `conform` wrongly; LIPS ran
27, nine over the 180-second budget; Chibi exceeds it on `gcbench`, and Guile on `equal`.

### Caveats

- **One machine, in use.** The one-minute load average was 2.6 at the median run's end, 4.5 or less
  for nine runs in ten, on ten cores, with 4.4 to 5.2 GB of swap in use. The eight programs whose runs
  saw more -- `earley`, `graphs`, `nucleic`, `ctak`, `fib`, `pnpoly`, `peval`, `chudnovsky` -- were
  measured again at a median of 1.6 to 2.3, and came out within 8% of the first time, most within 3%.
  Each run's load is recorded.
- **It reproduces.** Every other Scheme's figures are the first stocktake's to within 5% by class, but
  for `equal` and Racket's interpreter mode on bignums (10%); so are `main`'s interpreter's, but for
  `array1`, 11% slower at 37 s an iteration.
- **Our gains since the first stocktake include running programs closed**, which is what a user's
  program gets: the fifteen programs of the closed world's ceiling ran 1.22 times faster closed under
  the tier and 1.24 times up front (*Our programs, run closed from 2026-10-15*). Built ahead of time
  ran closed in both.
- **Our sizes, not upstream's**: the manifest's, the same for every column.
- **The tier's figures include its compiling**, spread over runs of about a second.
- **Chez and Petite Chez ran on upstream's Petite wrapper**; BiwaScheme and LIPS on preludes of ours,
  and Kawa on one that only names it, with `--full-tailcalls`.
- **`slatex`'s check accepts any answer**, as upstream's does.

## Our programs, run closed from 2026-10-15

Until now every configuration of ours but the ahead-of-time build ran a canonical program with its
import form removed and the harness's input and `read` given in a prelude, so that every program ran
open. Since task 114 a program with an import form is closed, and since task 123 the tier compiles it
taking what it imports for the primitives; a user's program run by the CLI is closed. So the harness now
gives each program closed, as the build does (`benchmarks/r7rs/README.md`), and **every figure of ours
before 2026-10-15 in this document is of open programs**. The fifteen programs of the closed world's
ceiling, at `165959c` and one run, against two runs open at the same commit: under the tier 1.22x --
`sum` 1.95x, `array1` 1.67x, `nqueens` 1.54x -- and compiled up front 1.24x.

## `gcbench`, 2026-10-15

Profiled built ahead of time at one iteration (`benchmarks/summarize_profile.js`), `gcbench` spent 3%
of its 6.5 s in the garbage collector and 60% in the runtime's record procedures: the class every
record type's records are made by, 38% alone, setting each field by a name held in a variable, and the
constructor, accessor and modifier, one function each for every record type
(`src/core/primitives/record.js`). Its record type is defined inside the procedure `gcbench`, so the
record procedures are local, and compiled code calls them rather than making and reading the records
itself, which it does for a global holding one when the code is compiled (task 109); an ahead build,
compiling the program before running it, never sees one either. Moved to the top level, the record
type ran no faster built ahead of time.

Each record type's class and procedures are now made from text for it, its fields named in its code,
where the host allows `new Function`, and the generic ones remain where a strict
Content-Security-Policy forbids it. A run built ahead of time, three each: 6.48, 6.49, 6.38 s before;
1.32, 1.34, 1.34 after -- against Racket's 1.0, Chez's 0.46 and Gambit's C 5.4. The class must be
declared under its name: named by a computed key, or renamed, V8 did not inline its constructor, and the
run took 1.9 s. `sjscompiler` built ahead of time ran 2.5% faster, and in `run_codegen.js`'s `records`
group, a constructor passed as a value went from 64 ns a call to 27 compiled, an accessor from 9.6 to
5.5, and making a record interpreted from 410 ns to 359; what compiled code does itself was level.


`equal?` past its first budget of 1,000 pairs and vectors had compared the rest as graphs alone,
every pair through a hash table, and called itself for each car, so a structure 5,000 deep through
its cars outgrew compiled code's stack room on every comparison. It now interleaves stretches as
trees and as graphs, as Adams and Dybvig's algorithm does, and keeps the cdrs still to compare on a
list, so that no depth takes stack (`src/core/scheme/equality.scm`).

The program's five parts, each repeated as the program repeats it, built ahead of time, and the same
in Chez Scheme, compiled as a top-level program (ms):

| part | before | after | Chez |
|---|---:|---:|---:|
| 1, a graph of 100! leaves as a tree, 100 times | 200 | 137 | 30 |
| 2, a tree of 13,700 pairs, nothing shared, 8 times | 294 | 65 | 21 |
| 3, vectors of 1,000, 1,000 times | 26 | 29 | 4 |
| 4, 2,000 of one shared tree against 2,000 of another, 2,000 times | 1,421 | 833 | 169 |
| 5, 5,000 deep through cars, 5,000 times | 8,276 | 867 | 208 |
| all | 10,217 | 1,931 | 432 |

A run of `equal` under `compare_r7rs.js` (five each): built ahead of time 10.4 s to 1.91, compiled up
front 12.1 to 2.74, the tier 12.4 to 2.78, the program interpreted 12.4 to 3.12.

**The stocktake's figures for `equal` were divided by counts it never ran.** The program passes
`run-r7rs-benchmark` a count of 1 of its own and does its work once a run; the harness's count
replaces its first input, which only its circular case read, and that case is commented out
upstream. Calibration found every native Scheme's run too short and raised the count -- Chez's runs
took 0.45 s at counts 1, 2, 4, 9 and 20 alike -- and the time a run took was divided by it: Chez's
"15 ms" is 0.43 s at a count of 28, Gambit's C's "0.85 ms" 0.24 s at 276, Gambit's interpreter's
0.28 s at 318, Petite Chez's 0.44 s at 24. Ours and Racket's ran at a count of one and are right.
The manifest now marks `equal` as ignoring its count, and the harness runs it at one. So, a run
against a run: built ahead of time, ours is now 4.4 times Chez's, 8 times Gambit's C, and faster than
Racket's 1.6 s. The program compares no circular structure at all.

## Where `sjscompiler`'s time goes, 2026-10-15

`sjscompiler` built ahead of time and compiled up front, each run alone at the same counts, commit
`2a9aa56`, load about 1.5, then profiled with `node --cpu-prof` at 120 iterations and summarized over
the timed run by `benchmarks/summarize_profile.js`.

**Built ahead of time is faster than compiling up front, at every count.** Seconds a run, and ms an
iteration:

| iterations | ahead | | up front | |
|---:|---:|---:|---:|---:|
| 1 | 0.219 | 219 | 0.217 | 217 |
| 3 | 0.333 | 111 | 0.341 | 114 |
| 7 | 0.510 | 72.8 | 0.533 | 76.1 |
| 11 | 0.685 | 62.2 | 0.715 | 65.0 |
| 20 | 1.016 | 50.8 | 1.120 | 56.0 |
| 40 | 1.724 | 43.1 | 1.937 | 48.4 |
| 80 | 3.150 | 39.3 | 3.573 | 44.6 |

An iteration past the first costs 35.7 ms ahead of time and 40.9 up front (40 to 80), 1.15x. The
first costs 217: about 45 ms of it is the program's check of its answer, which upstream's harness
makes once a run inside the clock, and most of the rest V8 running the build's 7.6 MB before it has
optimized what it runs -- 420 functions optimized in a run of one iteration. A second's run
therefore holds a different share of that first iteration in each column, by the count its
calibration chose: the 2026-10-14 table below compared ahead of time at 7 iterations with up front
at 11, and its 1.12x the other way was that. Against Chez's 13.2, an iteration past the first is
2.7 times as long built ahead of time, and 3.1 up front, where the table gives 4.9.

**Where an iteration goes**, built ahead of time, over the timed run of 120 (4.79 s):

| origin | share |
|---|---:|
| the program's own code, the compiler | 33.3% |
| `(scheme core)`: `assq` 13.1%, `reverse` 3.7%, `map` 2.9%, `memq` 1.3% | 26.6% |
| the runtime: exact integers, `string-append`, `append`, multiple values | 13.1% |
| the garbage collector | 11.4% |
| `(srfi 1)`: `fold` 2.9%, `map-in-order` 2.2%, `append-map` 1.7% | 11.1% |
| `(srfi 151)` and `(srfi 152)` | 3.0% |

`assq` is the stand-in for the compiler's weak tables, association lists in every Scheme
(`benchmarks/r7rs/sjscompiler/host.scm`), but most of its time is ours: `assq`, like `memq`,
`memv`, `member`, `assv`, `assoc`, `length`, `reverse` and `list-set!` in
`src/core/scheme/list.scm`, first walks the whole list with `list?` to check it, so a search for a
key at the front of a table walks all of it. V8 inlines that walk into `assq`, whose self time it
is.

> **Later the same day (task 127):** not most of it. With no `list?` at all in `assq`, `memq` and
> `reverse`, `sjscompiler` was 4-5% faster, and with the searches checking as they go, level:
> `list?`'s walk is a primitive's, about 1.2 ns an element, and `assq`'s time is its own search, about
> 6 ns an element, each step's `car`, `eq?` and `cdr` guarded.

**Up front, the same libraries are slower.** The window of the up-front run, 5.35 s against 4.79,
holds 2.61 s in the prebuilt tables' library code against 1.95 s in the same procedures built ahead
of time -- `assq` 866 ms against 630, `reverse` 240 against 178, `map-in-order` 162 against 106 --
and V8 deoptimized 292 times in the run against 49. Up front, the libraries' procedures are the ones
the system's expander and compiler have already run before the clock, on their own data; `assq`,
`reverse`, `fold` and `map-in-order` were optimized three or four times each, deoptimized for
`wrong map` and `wrong call target`, where built ahead of time each was optimized once.

> **2026-10-17 (task 137):** not what the system taught V8 about them: with their feedback cleared before
> the timed run, 1% back. In-process each library procedure is made three times from the one table --
> in the system's, the compiler's and the program's registries -- and V8 does not specialize the
> optimized code of a function with more than one closure; a build given two unused closures more of
> each procedure was as slow as up front (`benchmarks/results/library-closures-2026-10-17/`).

## The compiler as a program, 2026-10-14

This implementation's compiler, which is Scheme, run as a program by every column of the
stocktake: `sjscompiler`, made from `src/compiler/` by `benchmarks/r7rs/sjscompiler/make.scm`,
compiling to JavaScript the 62 procedures of its own lowering pass, 348,437 characters of
JavaScript an iteration (digits aside). Every Scheme runs the same compiler on the same input, so
side by side they say how much of what compiling costs here is the compiler and how much is the
Scheme running it. One program, of the `list` class: the comparison it makes is of Schemes on
this workload, and blends nothing. How it is made, and what each Scheme was given for the SRFI
procedures it calls, is in [benchmarks/r7rs/README.md](../benchmarks/r7rs/README.md) ("This
implementation's compiler, as a program").

`compare_r7rs.js --columns stock --profile full --only sjscompiler`, each cell the median of five
runs of about a second (three for the two slowest), on the 2026-10-12 machine at load 1.2 to 2.2,
commit `9266bb4`. Every run is in
[benchmarks/results/sjscompiler-2026-10-14.jsonl](../benchmarks/results/sjscompiler-2026-10-14.jsonl)
(98 runs) and the report in
[benchmarks/results/sjscompiler-2026-10-14.md](../benchmarks/results/sjscompiler-2026-10-14.md);
every cell's runs agree within 9%. Its figures are on the stocktake's page,
[benchmarks/results/stock-2026-10-12.html](../benchmarks/results/stock-2026-10-12.html), and its
dashboard as well, beside the 51 programs', which are unchanged: in the `list` class's means it is
one program of 18, measured two days and a commit later.

| column | ms per iteration | ours compiled up front over it |
|---|---:|---:|
| Chez Scheme, compiled | 13.2 | 4.94 |
| Racket CS, machine code | 18.7 | 3.49 |
| Racket CS, JIT mode | 24.4 | 2.67 |
| Guile, compiled (-O3) | 27.8 | 2.35 |
| Gambit, compiled to C | 28.9 | 2.26 |
| Petite Chez, interpreter | 54.0 | 1.21 |
| **Scheme-JS, compiled up front** | **65.2** | 1 |
| **Scheme-JS, built ahead of time** | **73.3** | 0.89 |
| **Scheme-JS, compiler tier** | **81.4** | 0.80 |
| Gambit, interpreter (gsi) | 144 | 0.45 |
| Guile, interpreter | 150 | 0.43 |
| Racket CS, interpreter mode | 341 | 0.19 |
| **Scheme-JS, program interpreted** | **2,304** | 0.028 |
| **Scheme-JS, nothing compiled** | **4,562** | 0.014 |
| Gambit, compiled to JavaScript | 9,089 | 0.0072 |
| Kawa, compiled to JVM bytecode | 12,410 | 0.0053 |
| Chibi, interpreter | 12,450 | 0.0052 |

What it showed:

- **Compiled, Scheme-JS runs its own compiler 2.3 to 4.9 times slower than the native
  compilers** -- Chez 4.9, Racket 3.5, Guile and Gambit's C 2.3 -- on the same code, the same
  association lists and the same algorithms. That is the room there is in our generated code and
  runtime for the compiler's own work, as the native Schemes bound it; the rest of what compiling
  costs is the compiler's.
- **Compiling is worth 35 times** on the compiler itself (2,304 ms interpreted to 65), and
  with the program interpreted, the system it runs on being compiled is worth 2 (4,562 to
  2,304).

> **2026-10-15:** built ahead of time is not slower: at equal counts it is 1.15x faster, and its 1.12x
> here compared 7 iterations with 11, a first iteration of 217 ms weighing differently in each; and
> an iteration past the first, compiled up front, is 3.1 times Chez's, not 4.9, and built ahead of
> time 2.7 (*Where `sjscompiler`'s time goes*, above).

- **The tier is 1.25 times compiling up front here**, and built ahead of time 1.12: not one of
  the four programs task 112 is about, which lag by 3 to 7.5. The tier's runs, at eight iterations
  each, spent about 730 ms compiling the program.
- **Petite Chez, an interpreter, is within 1.21 of ours compiled**, and Gambit's interpreter is
  slower than ours compiled by only 2.2.
- **Kawa runs it at Chibi's speed**, 12.4 s, 940 times Chez; Gambit's JavaScript takes 9.1 s,
  139 times ours on the same Node.

Coverage: the three that cannot run it fail on records, each in its own way. `main`'s interpreter
writes a record's field names into a JavaScript class as they are, which `calls-unknown?` breaks;
BiwaScheme's `define-record-type` refuses R7RS's form; LIPS's reads a field named `self` as a
property. Gambit built it to C in 49 s, Guile compiled it in 7 s, and `node repl.js --build` built
it in 17 s.

Caveats:

- **Each Scheme got the SRFI procedures the compiler calls as it has them**: its own SRFI 1, 151
  and 152, or SRFI 13, 60 or 130's, where those work; else Scheme-JS's portable code. Racket's
  SRFI 1 takes immutable pairs and its R7RS's are mutable, so Racket ran ours; Chez has no SRFIs
  and ran ours, but its own bitwise operations; Gambit compiled to C could not load Gambit's
  libraries and ran Gambit's built-ins and ours. The README lists each.
- **The weak tables the compiler keeps are association lists here**, in every Scheme ours
  included, where Scheme-JS's compiler keeps JavaScript `WeakMap`s: R7RS has no table keyed by
  identity. The tables a lambda's compiling makes are small.
- **The program's check ignores digits, case and order** in what was generated, which R7RS leaves
  to the implementation: Chibi evaluates arguments right to left and so numbers the compiler's
  temporaries otherwise. A wrong character anywhere still fails it.

## Taking stock, 2026-10-12

Every configuration of this implementation a user can run, `main`'s interpreter from before the
compiler effort, and every other Scheme installable here, on all 51 programs of `--profile full`, at
the manifest's sizes, each cell the median of up to five runs, the columns taking turns
(`benchmarks/compare_r7rs.js --columns stock`, described in
[benchmarks/r7rs/README.md](../benchmarks/r7rs/README.md)). Apple M1 Pro, 10 cores, 16 GB, Node
v24.11.1, commits `2f6dfc4` and `353fdcc`, `main` at `00e8359`. **Every run is kept**, the
calibrating ones too, in [benchmarks/results/stock-2026-10-12.jsonl](../benchmarks/results/stock-2026-10-12.jsonl)
(6,215 runs, 1,166 cells, with each run's count, time, wall time, load and result lines), and the
full report, every program under every column, is
[benchmarks/results/stock-2026-10-12.md](../benchmarks/results/stock-2026-10-12.md); the
sections below September's, from *What is run* on, are the September run and are not revised.

The columns:

| ours | what it is |
|---|---|
| `sjs-main` | `main`'s interpreter (Stage 0), from a copy of its tree, no debugger attached |
| `sjs-pure` | nothing compiled, the library system's reader, expander and `(scheme core)` included |
| `sjs-interp` | the system compiled, the program interpreted: `node repl.js --no-compile` |
| `sjs-tier` | the compiler tier as `node repl.js` runs a program, its compiling in the time |
| `sjs-upfront` | every definition compiled before the clock starts, as September's "compiled tier" |
| `sjs-ahead` | built with `node repl.js --build` and run as one file |

Theirs: Gambit 4.9.5 interpreting (`gsi`) and compiled to C and to JavaScript; Racket CS 8.6 as
machine code, in JIT mode and in interpreter mode; Chez Scheme 10.4.1 compiled and Petite Chez
interpreting; Chibi 0.12; Guile 3.0.11 compiled with `-O3` and interpreting; BiwaScheme 0.7.5 and
LIPS 1.0.0-beta.23.1, Schemes written in JavaScript; and plain JavaScript for seven programs.

Each figure below is ours over theirs, a geometric mean over the class's programs both ran (how
many in parentheses): above 1, ours is slower.

### Our progression

How many times faster each configuration is than the one before it.

| class | main -> pure | pure -> interp | interp -> tier | tier -> upfront | upfront -> ahead | main -> ahead |
|---|---|---|---|---|---|---|
| call | 2.36x (8) | 1.14x (8) | 81.1x (8) | 0.99x (8) | 1.25x (8) | 269x (8) |
| fixnum | 2.44x (4) | 0.98x (4) | 161x (4) | 0.99x (4) | 1.22x (4) | 463x (4) |
| bignum | 23.7x (2) | 1.02x (2) | 5.99x (2) | 1.01x (2) | 1.01x (2) | 147x (2) |
| flonum | 2.45x (9) | 1.01x (9) | 118x (9) | 1.02x (9) | 1.07x (9) | 319x (9) |
| list | 2.04x (15) | 1.32x (16) | 43.7x (17) | 1.34x (17) | 1.14x (17) | 257x (15) |
| vector | 19.4x (2) | 1.04x (4) | 45.1x (4) | 1.44x (4) | 0.97x (4) | 2102x (2) |
| string | 0.12x (2) | 3.41x (4) | 3.76x (4) | 1.03x (4) | 1.02x (4) | 1.35x (2) |
| continuation | 2.11x (3) | 1.96x (3) | 5.64x (3) | 1.07x (3) | 1.26x (3) | 31.6x (3) |

- The interpreter itself is twice as fast as `main`'s, and 20 times on bignums and vectors, where
  `main` held every exact integer as a `BigInt` (43): `array1` 33 s an iteration to 235 ms.
- With nothing compiled, strings are 8 times slower than `main`: `read1` and `parsing` spend their
  time in `read`, which is the library system's Scheme, here interpreted (`read1` 446 ms against
  `main`'s JavaScript reader's 3.6). Compiled, as shipped, it is 6.2 ms -- still 1.7 times the
  JavaScript reader, and fifteen times Gambit's interpreter (0.40 ms).
- The compiler is worth 44 to 161 times on calls, small integers, floats, lists and vectors, and 4
  to 6 on strings, bignums and continuations, where the time is in the runtime.
- A program built ahead of time runs up to a quarter faster than the same code compiled under the
  interpreter.

### Interpreters, the program interpreted

`sjs-interp`, the program interpreted on the compiled system, as BiwaScheme and LIPS are on the same
V8 and the others on a native runtime:

| class | biwascheme | lips | gsi | racket-interp | petite | chibi | guile-interp |
|---|---|---|---|---|---|---|---|
| call | 0.70x (8) | 0.016x (8) | 10.7x (8) | 5.84x (8) | 58.7x (8) | 14.8x (8) | 9.74x (8) |
| fixnum | 0.67x (3) | 0.045x (3) | 11.5x (4) | 6.00x (4) | 59.5x (4) | 20.4x (4) | 10.2x (4) |
| bignum | | 0.0014x (2) | 2.36x (2) | 2.26x (2) | 4.55x (2) | 0.0060x (2) | 7.68x (2) |
| flonum | 0.44x (6) | 0.044x (5) | 11.8x (9) | 6.83x (9) | 46.2x (9) | 7.59x (9) | 9.63x (9) |
| list | 0.61x (9) | 0.0018x (4) | 17.3x (17) | 5.89x (17) | 51.0x (17) | 6.18x (17) | 7.85x (16) |
| vector | 0.42x (1) | 0.066x (1) | 7.81x (4) | 5.26x (4) | 36.4x (4) | 15.6x (3) | 5.98x (4) |
| string | 0.48x (1) | 0.0098x (2) | 3.62x (3) | 1.13x (3) | 7.59x (3) | 0.17x (3) | 3.18x (3) |
| continuation | 0.74x (2) | 0.097x (2) | 10.2x (3) | 4.75x (3) | 44.6x (3) | 1.92x (3) | 3.70x (3) |

The fastest of the three Scheme interpreters written in JavaScript here, 1.4 to 2.4 times as fast
as BiwaScheme and far beyond LIPS, and behind every interpreter for a native runtime but Chibi,
which it is ahead of on bignums and strings: 1.1 to 7 times Racket's interpreter mode, 2.4 to 17
times Gambit's, 4.5 to 60 times Petite Chez's, the fastest interpreter measured.

### Compiling as the program runs

`sjs-tier` against Racket's JIT mode, which compiles each function when it is first called, and
Guile, compiled to bytecode ahead of time and compiling hot code to machine code as it runs:

| class | racket-jit | guile |
|---|---|---|
| call | 5.42x (8) | 2.44x (8) |
| fixnum | 3.82x (4) | 2.06x (4) |
| bignum | 0.75x (2) | 3.01x (2) |
| flonum | 1.81x (9) | 0.77x (9) |
| list | 4.84x (17) | 4.23x (16) |
| vector | 4.82x (4) | 4.19x (4) |
| string | 1.64x (3) | 2.71x (3) |
| continuation | 9.49x (3) | 1.14x (3) |

### Compiled, on V8

`sjs-ahead` against Gambit compiled to JavaScript, run by the same Node, and plain JavaScript:

| class | gambit-js | plain-js |
|---|---|---|
| call | 0.70x (8) | 1.39x (3) |
| fixnum | 0.38x (4) | 3.01x (2) |
| bignum | 0.016x (2) | |
| flonum | 0.22x (9) | 1.65x (2) |
| list | 0.44x (14) | |
| vector | 0.57x (3) | |
| string | 0.16x (3) | |
| continuation | 0.93x (3) | |

Faster than Gambit's JavaScript in every class, 1.1 to 6 times and 60 times on bignums, and Gambit's
fails four programs (`quicksort` exhausts the JavaScript stack; `graphs` and `matrix` call Gambit's
own `fold` where they define theirs; `equal` exceeds the budget). Within 1.4 to 3 times of what V8
does with the same kernels written in JavaScript.

### Compiled to machine code, for scale

| class | racket | chez | gambit-c |
|---|---|---|---|
| call | 4.90x (8) | 6.16x (8) | 5.13x (8) |
| fixnum | 3.32x (4) | 3.77x (4) | 3.01x (4) |
| bignum | 0.76x (2) | 0.90x (2) | 0.57x (2) |
| flonum | 1.82x (9) | 2.19x (9) | 2.34x (9) |
| list | 4.75x (17) | 9.62x (17) | 7.65x (16) |
| vector | 4.17x (4) | 6.89x (4) | 2.83x (4) |
| string | 1.66x (3) | 4.75x (3) | 5.05x (3) |
| continuation | 8.51x (3) | 36.3x (3) | 10.3x (3) |

Within 1.7 to 10 times of the native compilers but for continuations, 8.5 to 36 times, where every
capture has each compiled frame beneath it save itself as an object, which a native stack keeps in
place; level with them, or ahead, on bignums, which are V8's own `BigInt`.

### What else it showed

- **The tier is slower than compiling everything up front on four programs**, in steady state:
  `scheme` 7.5 times, `lattice` 4.9, `matrix` 4.3, `compiler` 3.0, and level on the other 47. Not
  warm-up -- at ten times the count `scheme` still takes 1.16 ms an iteration under the tier against
  0.16 -- nor procedures left interpreted by name: the tier compiles all 94 of `scheme`'s. Recorded
  in `docs/compiler_plan.md`.

  > **2026-10-15 (task 112):** procedures left interpreted without a name: those the programs make in
  > top-level forms and keep in data, which the tier interprets -- `scheme`'s `car`, `cdr` and `cons`
  > for the program it interprets. Under the tier as DevTools has it, which compiles every form,
  > `scheme` takes 0.057 s for 200 iterations against 0.29, up front 0.052.
> **2026-10-15:** not circular structure -- the program's circular case is commented out upstream --
> and the natives' figures here are a run divided by a count the program ignores: Chez's run takes
> 0.43 s, Gambit's C's 0.24. Ours is now 1.9 s built ahead of time (*`equal`, 2026-10-15*, above).

- **`equal?` on circular structure** takes 10 to 12 s an iteration of `equal` in every configuration
  of ours that finishes it, where Gambit takes 0.88 ms, Chez 15 ms and Racket 1.6 s; Chibi takes
  25 s, and Guile does not finish.
- **`gcbench`**, allocation and collection: 5.8 s an iteration against Gambit's C 5.4 s, Racket's
  1.0 s, Chez's 0.46 s.

  > **2026-10-15:** not allocation and collection, which took 3% of it: its record type is made inside
  > a procedure, and the runtime's record procedures for every type were 60%. With each record type's
  > own, 1.33 s built ahead of time (*`gcbench`, 2026-10-15*, above).
- **Strings** are a class we lead in: `string` 1.45 ms against Chez's 8.3 and Gambit's 4.7 compiled,
  since its operations are JavaScript's on whole strings.

### Coverage

Every configuration of ours ran every program, but `main`, which fails five as expected -- `compiler`
(immutable strings), `gcbench`, `matrix` and `slatex` (dot notation), `parsing` (`read-char` gave
strings) -- and exceeds the budget on `equal`, as `sjs-pure` does. Gambit compiled to C could not
build `compiler`: GCC needed more than this machine's 16 GB and ran past 40 minutes. BiwaScheme ran
30 of 51 -- it lacks `exact-integer?`, `exact`, `square`, `string->utf8` and file ports, among
others, and answered `puzzle` and `conform` wrongly; LIPS ran 27, slowly, with nine over the 180-second budget,
and reads a symbol followed by `;;` with the comment's semicolons as part of the symbol.

### Caveats

- **One machine, in use.** The load average was 1.5 to 3.5 for most of the run, on ten cores, with
  5 to 7 GB of swap in use. A Gambit build to C of `compiler` that timed out left GCC running for
  45 minutes, and two other spikes reached `matrix` and `gcbench`; the eight programs measured
  through them were measured again, and `slatex` and `dynamic` a third time, at the same figures to
  1%: the load `slatex` raises is macOS indexing the files it writes. Each run's load is recorded.
- **Our sizes, not upstream's**: the manifest's, the same for every column.
- **The tier's figures include its compiling**, spread over runs of about a second; a program that
  runs longer pays less of it.
- **Chez and Petite Chez ran on upstream's Petite wrapper** -- R6RS with the few R7RS names the
  programs use -- since Chez 10 has no R7RS libraries; BiwaScheme and LIPS on preludes of ours.
- **`slatex`'s check accepts any answer**, as upstream's does. Its input data were vendored for this
  run; before, it measured a search for a missing file.

## What is run

Every program is assembled the way upstream assembles it -- the program, then `common.scm`, then a
call to `(run-benchmark)` -- and timed **inside the program** by `run-r7rs-benchmark` in
`common.scm`, using R7RS `current-jiffy` around the repetitions. Nothing outside that loop is
timed: not starting the process, not loading the library, not compiling. Each measurement is a
fresh process, the repetition count is calibrated per implementation until a run takes at least
half a second, the first run is thrown away, and times are reported **per iteration**. Sizes are
reduced from canonical where the canonical run is out of reach; the manifest records each one, with
an expected value derived from Gambit.

scheme-js-4 runs in two configurations, set up by `benchmarks/lib/r7rs_harness.js`. The programs'
own `(import ...)` is removed and a small harness prelude supplies `read` from the input text;
that prelude is always interpreted.

| | **Interpreter tier** | **Compiled tier** |
|---|---|---|
| Standard library | Its Scheme sources, **interpreted** | The same sources, every procedure then **compiled to JavaScript** at start-up |
| The program's procedure `define`s | Interpreted | Each defined by the interpreter, then **compiled from the closure** that made (`tryCompileClosure`) -- including `common.scm`'s `hide` and the timing loop `run-r7rs-benchmark` |
| Top-level expressions, and `define`s of values | Interpreted | **Compiled as a thunk** and called once (`tryCompileExpression`) -- which is where `nboyer` and `sboyer` make their procedures |

Procedures that capture continuations are compiled too; `run_r7rs.js --decline-captures` restores
the old rule that declined them and whatever reaches them. The harness compiles everything before
the clock starts, where the tier a user gets compiles the same code by its own policy
(`src/compiler/tier.scm`) as the program runs.

The references run upstream's own preludes, unmodified, on the program with its `(import ...)`
intact. Both Gambit compilers build each program once, with upstream's `(declare
(standard-bindings) (extended-bindings) (block))`, in safe mode, and the build is run at every
calibrated count; Racket compiles on load, before the program starts its clock.

| Reference | What it is |
|---|---|
| Gambit `gsi` | Gambit's interpreter |
| Gambit compiled to JavaScript | `gsc -target js -exe`, run by the same Node as us -- the like-for-like reference for our compiler |
| Gambit compiled to C | `gsc -exe`, native code; needs the C compiler Gambit was configured with (`benchmarks/r7rs/README.md`) |
| Racket CS | Racket on Chez Scheme's native compiler |
| plain JavaScript | What a JavaScript programmer would write, for seven programs (`benchmarks/r7rs/plain_js_kernels.js`) |

---

## The compiled tier against other implementations

2026-09-27, darwin/arm64, Node v24.11.1, after task 33. Both our tiers -- the interpreter, and the
compiled tier as a user would run it, the standard library and the program's definitions compiled --
against Gambit's interpreter, Racket CS, Gambit compiled to JavaScript (`gsc -target js`, run by
the same Node), and, for seven programs, plain JavaScript (`benchmarks/r7rs/plain_js_kernels.js`).
The manifest's default sizes throughout, the same for every implementation, so per-iteration times
compare; canonical sizes would take hours and are what published results use. Gambit compiled to C
is not in this table: its build failed here, which is not the machine lacking a toolchain but
Homebrew's Gambit naming a C compiler that is not installed -- see *Gambit compiled to C*, below.
Reproduce with `node benchmarks/compare_r7rs.js`, or `--ours` with a saved `run_r7rs.js` run to
measure only the references.

Our time over theirs, per class, geometric mean; below 1 we are faster:

| class | vs Gambit compiled to JavaScript | vs Racket CS | vs Gambit's interpreter | vs plain JavaScript |
|---|---|---|---|---|
| call | 0.89x (0.42-1.53) | 6.4x | 0.14x | 2.5x (fib, tak, ack) |
| fixnum | 1.10x (0.41-2.23) | 10.3x | 0.19x | 6.3x (sum, nqueens) |
| flonum | 0.27x (0.05-1.06) | 2.2x | 0.11x | 2.6x (fibfp, sumfp) |
| list | 0.60x (was 2.04x) | 7.4x (was 20.8x) | 0.20x | -- |
| vector | 1.20x | 6.4x | 0.26x | -- |
| string | 0.04x | 0.46x | 1.48x | -- |
| bignum | 1.65x | 87x | 45x | -- |
| continuation | 2.59x | 24.7x | 3.9x | -- |

- **Against the other Scheme compiled to JavaScript** we are level on calls and fixnums, 4x faster on
  flonums (unboxed JavaScript numbers where Gambit boxes), 25x faster on strings (ours are JavaScript
  strings), and behind on lists, bignums and continuations. Gambit's calling convention is the one
  the stage 2a bake-off rejected, an explicit frame stack: its captures are cheaper, as expected.
- **The founding 650x gap to plain JavaScript** on `fib(30)` is 2.9x on `fib` now, and 2.0-2.9x on
  the call kernels. On fixnum loops it is 3.4-12x: exact integers are `BigInt`, which the plain
  versions do not pay for.
- **`nboyer` and `sboyer` were the outliers**: 16 and 20 s compiled, barely faster than the
  interpreter's 21 and 24 s, and 40x and 53x behind Gambit compiled to JavaScript -- most of the list
  class's gap. They had never been compiled: every procedure in them is assigned from inside one
  top-level `let`, and the tier compiled only top-level definitions (R84). With top-level
  expressions compiled (task 35) they take 0.20 s each, ahead of Gambit's 0.41 and 0.37 s; `scheme`
  and `lattice` went 7-8x faster for the same reason; the list row above is re-measured with them.
  **`pi` and `chudnovsky`** are no faster compiled than interpreted, as known: bignum arithmetic.
- **`ctak`** is slower compiled than interpreted (167 against 134 ms): its procedures capture, so
  they are declined, and the capture unwinds through the compiled ones between.
- Gambit compiled to JavaScript failed on `quicksort` and `graphs`, both Gambit's own failures:
  `quicksort` exhausts the JavaScript stack on the canonical 10,000-element input, and `graphs`
  defines its own three-argument `fold`, which the JavaScript target replaces with Gambit's built-in
  SRFI-1 `fold` ("(Argument 1, kons) PROCEDURE expected"). Gambit compiled to C runs both.

### Gambit compiled to C

It builds, with three workarounds recorded in `benchmarks/r7rs/README.md`: a link for the versioned
GCC Homebrew's Gambit names, `DEVELOPER_DIR` where the selected Xcode is broken, and a define that
lets code from a newer GCC load into the older runtime, which the harness now always passes. Its
column is missing from the table above only because the table was taken before it built.

The references' times, measured 2026-09-26, are below. They do not depend on our code, so they can
be set against any later `run_r7rs.js` run; only ratios were kept before, and ratios cannot be
recombined. **Taken on a loaded machine** -- another benchmark run and an IDE were using about two
of eight performance cores -- and one run each: two runs of `gsc` on `fib` gave 354 and 820 µs, so
read single programs as ±2x.

| Program | Class | Gambit `gsi` | Gambit to C | Gambit to JS | Racket CS |
|---|---|---|---|---|---|
| `fib` | call | 22.3 ms | 819.7 µs | 3.6 ms | 1.2 ms |
| `tak` | call | 14.0 ms | 120.3 µs | 664.5 µs | 120.7 µs |
| `takl` | call | 57.1 ms | 442.7 µs | 7.9 ms | 792.0 µs |
| `ack` | call | 18.7 ms | 253.7 µs | 2.0 ms | 348.8 µs |
| `cpstak` | call | 11.5 ms | 266.1 µs | 3.7 ms | 225.0 µs |
| `deriv` | call | 2.9 µs | 0.1 µs | 1.0 µs | 0.1 µs |
| `divrec` | call | 49.8 µs | 1.9 µs | 8.5 µs | 1.9 µs |
| `diviter` | call | 52.5 µs | 1.7 µs | 6.4 µs | 1.4 µs |
| `sum` | fixnum | 1.0 ms | 14.3 µs | 46.0 µs | 13.3 µs |
| `primes` | fixnum | 3.1 ms | 62.7 µs | 586.6 µs | 76.9 µs |
| `nqueens` | fixnum | 28.4 ms | 594.2 µs | 5.4 ms | 517.0 µs |
| `puzzle` | fixnum | 117.6 ms | 3.3 ms | 50.1 ms | 2.2 ms |
| `pi` | bignum | 6.3 ms | 6.1 ms | 196.5 ms | 4.7 ms |
| `chudnovsky` | bignum | 504.2 µs | 249.0 µs | 8.7 ms | 184.3 µs |
| `fibfp` | flonum | 23.3 ms | 877.7 µs | 9.9 ms | 2.0 ms |
| `sumfp` | flonum | 106.9 ms | 4.9 ms | 50.7 ms | 6.3 ms |
| `mbrot` | flonum | 71.4 ms | 3.3 ms | 24.8 ms | 4.7 ms |
| `mbrotZ` | flonum | 77.1 ms | 8.4 ms | 117.9 ms | 3.9 ms |
| `fft` | flonum | 65.8 ms | 3.2 ms | 16.4 ms | 3.0 ms |
| `simplex` | flonum | 91.7 µs | 1.4 µs | 20.2 µs | 1.8 µs |
| `pnpoly` | flonum | 82.0 µs | 2.6 µs | 16.5 µs | 4.2 µs |
| `browse` | list | 29.1 ms | 519.7 µs | 6.4 ms | 1.0 ms |
| `destruc` | list | 18.2 ms | 433.2 µs | 4.4 ms | 509.0 µs |
| `peval` | list | 34.8 ms | 765.3 µs | 12.2 ms | 882.0 µs |
| `scheme` | list | 624.4 µs | 30.5 µs | 433.0 µs | 27.8 µs |
| `maze` | list | 4.6 ms | 44.8 µs | 610.2 µs | 73.7 µs |
| `mazefun` | list | 8.3 ms | 173.8 µs | 2.2 ms | 207.9 µs |
| `quicksort` | list | 44.9 ms | 1.3 ms | fails | 3.4 ms |
| `earley` | list | 138.9 ms | 4.0 ms | 32.1 ms | 3.1 ms |
| `graphs` | list | 37.7 ms | 784.7 µs | fails | 570.0 µs |
| `lattice` | list | 320.8 µs | 9.9 µs | 128.9 µs | 7.7 µs |
| `nboyer` | list | 1.85 s | 59.6 ms | 427.0 ms | 70.8 ms |
| `sboyer` | list | 2.24 s | 38.5 ms | 396.5 ms | 38.8 ms |
| `paraffins` | list | 9.0 ms | 692.5 µs | 2.3 ms | 284.5 µs |
| `array1` | vector | 25.8 ms | 529.4 µs | 1.9 ms | 530.0 µs |
| `bv2string` | vector | 16.4 ms | 963.2 µs | 10.2 ms | 1.4 ms |
| `string` | string | 13.9 ms | 4.9 ms | 591.0 ms | 12.8 ms |
| `read1` | string | 438.7 µs | 524.0 µs | 12.6 ms | 5.7 ms |
| `ctak` | continuation | 14.4 ms | 2.8 ms | 27.8 ms | 2.0 ms |
| `fibc` | continuation | 11.1 ms | 1.1 ms | 11.7 ms | 912.0 µs |
| `dynamic` | continuation | 54.9 ms | 7.3 ms | 84.1 ms | 21.2 ms |

Gambit compiled to C is up to 100x faster than its interpreter (`maze`), and least where the work
is in the runtime rather than the program, since the interpreter calls the same compiled runtime:
level on `pi` and `read1`, 2-3x on `chudnovsky` and `string`. Gambit's JavaScript backend loses that runtime: its
bignums are 14-bit digits in JavaScript (`##bignum.adigit-width` is 14 in `_gambit.js`), 32x
slower than its C build on `pi`, and its mutable strings make `string` 591 ms.

## How far behind we are, by workload class

Geometric mean of per-iteration time relative to each reference, interpreter tier, 41 programs.
Gambit `gsi` is an *interpreter*, so it is the fair comparison for ours; Racket CS is a compiler.

| Workload class | vs Gambit `gsi` | range | programs |
|---|---|---|---|
| Strings and characters | **1.5x** | 0.3x – 8.9x | 2 |
| Vectors, bytevectors | 11.1x | 10.9x – 11.3x | 2 |
| Small exact integers | 11.2x | 9.4x – 15.3x | 4 |
| Procedure call | 12.1x | 8.3x – 20.6x | 8 |
| Inexact / complex | 13.1x | 8.0x – 17.7x | 7 |
| Symbolic / list | 14.5x | 3.5x – 34.4x | 13 |
| `call/cc`, `dynamic-wind` | 19.8x | 10.9x – 44.2x | 3 |
| Bignums | **53.2x** | 30.1x – 94.0x | 2 |

**Quote the worst class, not the best.** Against Gambit's interpreter that is bignums at 53.2x.

Making `letrec` a core form (increment 2c′) sped the *interpreter* up on symbolic code as a side
effect — `lattice` 18.7 → 10.7 ms, `graphs` 1.00 s → 662 ms, `earley` 2.10 → 1.59 s — which is the
removed cost of a per-reference scope-registry lookup plus a list allocated and walked to deliver
each lambda.

### Bignums are not a coverage problem

`pi` compiled **0 of 9** definitions for most of this work, all of them blocked by `values`, which
made coverage the obvious explanation for the class sitting at 1.2x — and coverage had already been
the answer three times running. It compiles **9 of 9** now and measures **1.00x**. So the class
really is bound by BigInt arithmetic, code generation cannot reach it, and the remaining gap against
Gambit is worth profiling in the numeric tower rather than the compiler.

> **Corrected 2026-10-05 (task 42, R119):** profiled, it was neither BigInt arithmetic nor the
> tower. `pi` and `chudnovsky` spent 98% of their time in `exact-integer-sqrt`, whose Newton
> iteration started from the integer itself. With a root that doubles its precision each step, `pi`
> takes 2.0 ms compiled (560 ms before; Gambit's interpreter 6.3 ms, Racket CS 4.7 ms) and
> `chudnovsky` 0.15 ms (10 ms before; 0.50 and 0.18 ms), and the class is 7x faster compiled than
> interpreted. The tables on this page were measured before.

### Two results worth reading closely

**We are faster than both references on strings** — 0.3x of Gambit on `string`, which builds a
half-megabyte string by repeated `string-append` and `substring`. That is the payoff of representing
Scheme strings as JavaScript strings, where V8's ropes make append close to free. It is also the
*same* decision that makes `string-set!` throw, so the mutable `SchemeString` proposed for increment
4 has a real cost attached — see R31 for the immutable-until-mutated design that keeps it.

**Bignums are the worst class by a wide margin.** The strategy document puts the whole numeric tower
at "roughly 3x, not the story", measured on `fib`, whose values fit in a machine word. That does not
hold for arbitrary-precision work, and the compiler tier does not help either (1.11x).

---

## What the compiler tier is worth, by workload class

**2026-09-26, commit `803ed49`** -- after tasks 18-27 in `compiler_plan.md`, before 28-36, and so
before top-level expressions were compiled; on the same loaded machine as the reference times
above. Compiled tier over interpreter tier, same run:

| Workload class | speedup | 2026-09-21, below | programs |
|---|---|---|---|
| Inexact / complex | **126.48x** | 10.18x | 7 |
| Procedure call | **86.70x** | 21.79x | 8 |
| Small exact integers | **58.47x** | 16.18x | 4 |
| Vectors, bytevectors | **39.08x** | 15.19x | 2 |
| Symbolic / list | **24.46x** | 10.14x | 13 |
| `call/cc`, `dynamic-wind` | **4.32x** | 3.18x | 3 |
| Bignums | 1.23x | 1.22x | 2 |
| Strings and characters | 1.04x | 1.22x | 2 |

Loop contification, primitive guards that survive a call, cell-based global reads, flonum fast
paths, inline vector access, direct tail calls and deep recursion on the heap, measured together.
`nboyer` and `sboyer` gained only 1.2x here -- the same thing task 36 found, and compiling top-level
expressions fixed (above).

Re-measured 2026-09-21, with the standard library compiled ahead of time and `apply` supported.
A compiled procedure can now take part in a captured continuation, so the guard that holds some
definitions back is a speed heuristic rather than a soundness requirement.

| Workload class | speedup | before this run of work | programs |
|---|---|---|---|
| Procedure call | **21.79x** | 5.70x | 8 |
| Small exact integers | **16.18x** | 10.52x | 4 |
| Vectors, bytevectors | **15.19x** | 17.12x | 2 |
| Inexact / complex | **10.18x** | 2.95x | 7 |
| Symbolic / list | **10.14x** | 1.92x | 13 |
| `call/cc`, `dynamic-wind` | **3.18x** | 1.00x | 3 |
| Strings and characters | 1.22x | 1.19x | 2 |
| Bignums | 1.22x | 1.07x | 2 |

**Every program returns the right answer**, `read1` included — it used to fail under the tier
because `call-with-input-file` closed the port before a compiled thunk's pending tail call ran.

**Not one of these gains came from changing how code is generated.** All of it was coverage: the
standard library was interpreted underneath compiled code (**R46**), `apply` was wrongly treated as
a control operation and blocked `map` and `for-each` (**R46**), `let` expanded into nested
procedures that could not be emitted (**R47**), and `call-with-values` blocked the shared `hide`
idiom that all 51 programs use (**R48**).

**839 of 1089 definitions compile.** What remains is 229 top-level definitions that are not
procedures and 21 reaching `call/cc`.



### The library underneath was most of what the earlier figures measured

`list`, `call` and `continuation` are the three classes that spend their time inside the standard
library, and they are the three that moved: 2.4x, 2.2x and 2.9x. The numeric classes, which do not,
did not move at all. The library is itself Scheme, so until it was compiled, compiled code crossed
into the interpreter on its hottest path — and that boundary, not code generation, was what the
symbolic figures were reporting. `peval` went 1.21x → 6.96x and `scheme` 1.30x → 6.54x without any
change to how code is generated. See **R45** and **R46**.

### The regressions the library introduced, and how they went away

Compiling the library on its own made four programs *slower* — `earley` 1.00x → 0.87x, `sum` 5.62x
→ 4.05x, `sumfp` 3.35x → 2.17x, `takl` 25.66x → 20.93x — because the tier boundary costs the same
in both directions, and a partly-compiled program's interpreted procedures then called compiled
library code and paid the crossing the other way.

Raising coverage was the right response rather than reverting, and it worked: `earley` is now
**21.41x** with 6 of 8 definitions compiled, up from 4 of 8. `paraffins` 1.38x → 23.33x, `fft`
1.00x → 12.21x, `mbrotZ` 1.05x → 13.10x, `simplex` 1.14x → 13.59x.

Four programs are 4–11% lower than their best recorded figure (`fibfp`, `tak`, `array1`, `ack`).
Re-measured at a five-times-longer target they are unchanged, so that is run-to-run variance on
short benchmarks rather than a regression.

### This table replaced a very different one, and the reason matters

Before increment 2c′ the same measurement read: fixnum 1.01x, flonum 1.30x, vector 1.01x, list
1.09x. That supported a confident conclusion (R29) that the tier was "a control-flow optimizer" and
that five of seven classes were not control-flow-bound — a conclusion used to reorder the roadmap.

It was wrong, and wrong for a mundane reason: **named `let`, `do` and internal definitions could not
be compiled at all**, so the hot loop of every fixnum, flonum and vector program was running
interpreted. The tier was not being measured. `sum` went 0.99x → 5.71x and `nqueens` 0.97x → 27.0x
on a change that touched no code generation whatsoever.

What survives is the bignum finding: 1.11x, because BigInt arithmetic genuinely dominates there and
code generation cannot reach it. The generalisation to small-integer code does not survive. See
**R39**.

The decision rule is unchanged and needs no weighting: **ship an optimization when it improves at
least one class and regresses none.**

### Coverage

**827 of 1089 definitions across the corpus are compiled**, up from 623 before `apply` was
supported and 807 before binding chains could be emitted. A histogram of why the rest are
declined — the measurement that found both problems — now reads:

| count | reason |
|---|---|
| 229 | the definition is not a procedure at all |
| 21 | reaches `call/cc` |

Those 21 are the entire remaining real decline list — ctak(3), fibc(2), maze(5), puzzle(3),
read0(7). The library itself is **61 of 61**.

## Correctness: the suite is clean

No wrong answers and no errors under either tier. Getting here took two fixes:

- **Increment 2a** — values crossing from interpreted code into compiled code no longer have
  JavaScript auto-conversion applied. Nine programs recovered, six of which had been returning a
  *wrong answer with no error*.
- **Increment 2b′** — the continuation guard is now a call-graph closure rather than a per-procedure
  name check, which fixed `maze` (R34) and catches the `btsearch` shape as well.

Neither was detectable by the tests as they stood; both now have regression coverage.

## Conformance: six programs cannot run at all

| Programs | Gap |
|---|---|
| `gcbench`, `matrix`, `slatex` | identifiers containing `.` are rejected by **extended dot notation**, a deliberate and tested interop feature |
| `parsing`, `read0` | `read-char` / `peek-char` return JavaScript strings, not Scheme characters |
| `equal` | `equal?` does not terminate on circular structure, which R7RS §6.1 requires |

Tracked in [ROADMAP.md](../ROADMAP.md) and recorded as **R25**.

---

## Caveats

- Sizes are reduced from canonical wherever the canonical run is out of reach; the manifest records
  every substitution and its Gambit-derived expected value. Results at canonical sizes would be
  directly comparable to the tables published by `ecraven/r7rs-benchmarks`; these are not.
- `nboyer` and `sboyer` take 23 and 26 seconds per iteration here and dominate the wall-clock cost
  of a run without dominating any reported figure, because everything is per-class and per-iteration.
- Three classes rest on two or three programs each. Treat `vector`, `string` and `bignum` as
  directional until step 3 of the benchmark plan adds more.
