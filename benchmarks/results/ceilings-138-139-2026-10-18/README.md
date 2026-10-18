# Two ceilings: known local calls (138) and a closure as one function (139), 2026-10-18

Proposed by `docs/compiler_assessment_2026-10-18.md` as the next hills, each measured first as an unsound
prototype, as the closed world was (`benchmarks/results/ceiling-2026-10-15/`). Each patch applies to
commit `f019dd8` and adds a switch read from `SJS_CEILING`. The programs were built ahead of time, so the
switch applied to the libraries' code as well as the program's. Three baselines from the same copy were
interleaved with two runs with the switch (`run-138.sh`, `run-139.sh`), on mains power, load 1.5-3.1.
Speed-ups are the baselines' geometric mean over the switch's.

## 138: calls to known local procedures

`localknown.patch`: a call, or a direct tail call, in the fast form to a local bound to a `lambda`, by
`letrec` or an internal definition, and never assigned, calls the callee's raw entry directly. It skips
the test that the callee is a procedure and the branch for a callee with no raw entry. Unsound for a
local that holds anything else; the box such a local is read from stays.

| program | speed-up |
|---|---|
| compiler | 1.06x |
| nboyer | 1.06x |
| earley | 1.04x |
| sjscompiler | 1.02x |
| peval | 1.02x |
| scheme | 1.02x |
| deriv | 1.01x |

The geometric mean is 1.03x. It is the size of R153's `known` switch for globals, 1.00-1.03x, and
`compiler`'s 1.06 is 1.03 without its third baseline, the slowest by 10%. `earley`, whose time is in
`deriv-trees` and its calls to such locals, gains 4%.

## 139: a closure as one function

`onefn.patch`: a nested procedure is its fast form alone, marked callable directly
(`$fn[$PRIM] = true`). No function facing JavaScript is made over it (`R.markProcedure`), and so none of
that function's properties are set. Unsound for a procedure JavaScript calls, which would get Scheme's
representation and a pending tail call.

| program | class | speed-up |
|---|---|---|
| graphs | list | 1.37x |
| lattice | list | 1.31x |
| deriv | call | 1.19x |
| peval | list | 1.13x |
| conform | list | 1.09x |
| compiler | list | 1.08x |
| paraffins | list | 1.08x |
| quicksort | list | 1.07x |
| mazefun | list | 1.06x |
| destruc | list | 1.06x |
| maze | list | 1.05x |
| sjscompiler | list | 1.04x |
| scheme | list | 1.03x |
| triangl | list | 1.03x |
| browse | list | 1.01x |
| nboyer | list | 1.00x |
| earley | list | 0.99x |
| primes | fixnum | 0.99x |

The list class gains 1.08x over 16 programs.

Each closure still makes its resumable form, a second function over the same free variables. With
`notwin` as well, which makes none (unsound wherever a frame is saved), timed by hand, two runs each of
the builds in turn:

| program | base, s | onefn, s | onefn + notwin, s |
|---|---|---|---|
| deriv | 0.343, 0.344 | 0.292, 0.293 | 0.279, 0.281 |
| graphs | 0.561, 0.562 | 0.414, 0.416 | 0.386, 0.388 |
| lattice | 0.444, 0.449 | 0.352, 0.352 | 0.332, 0.335 |
| peval | 0.506, 0.509 | 0.451, 0.451 | 0.439, 0.440 |

So the twin is 3-7% more: together `graphs` 1.45x, `lattice` 1.33x, `deriv` 1.23x, `peval` 1.15x.
