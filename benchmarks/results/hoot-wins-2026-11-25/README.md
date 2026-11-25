# Where Hoot is faster, 2026-11-25

The stocktake of 2026-11-24 found Hoot, compiled to WebAssembly, slower than us built ahead of time
in every class, but faster on four programs: `cpstak` 0.39 ms to our 2.41, `mbrotZ` 4.6 to 22.9,
`fft` 3.2 to 8.4, `simplex` 0.0047 to 0.0088. This says why. Each program was built alone with a
timing loop of its own (`cpstak.scm`, `mbrotZ.scm`, `fft.scm`, `simplex.scm`; the suite's programs,
the harness replaced), profiled with `node --cpu-prof`, and patched in its build to take one cost
away (`patch.mjs`), and two were written by hand in JavaScript as a ceiling (`cpstak_hand.mjs`,
`mbrotZ_hand.mjs`). The patches say what a cost is worth, not how to remove it: `nowrap` breaks every
procedure that crosses into JavaScript, and `complex` is checked on these programs alone. `run.sh` builds, patches and times everything;
`timings.txt` is its output, at commit `045033d`, Node 24.11.1, an Apple M1 Pro. Times are
milliseconds an iteration, the median of three runs. This folder's sizes are not the stocktake's
for `fft`, so its time here is not comparable with the stocktake's; the profile's shares are what
matter there.

## `cpstak`: real tail calls, and the cost of making a closure

Every call in `cpstak` is a tail call, and each step makes three closures.

| form | ms |
|---|---|
| ours, built ahead of time | 2.45 |
| no function facing JavaScript over a nested procedure (`nowrap`) | 1.70 |
| that, and a stack budget of 2,000 slots, not 65,536 (`budget=2000`) | 1.41 |
| by hand, tail calls direct while a budget lasts, as ours are; a budget of 10-1,000 calls | 0.78-0.97 |
| Hoot | 0.39 |

- **A third of our time is making closures.** A `lambda` is made as its fast function, a function
  facing JavaScript over it (`createCompiledProcedure` in `src/core/interpreter/values.js`, through
  `markProcedure` in `src/compiler/runtime.js`), and its resumable form, with about eight property
  stores between them. Without the function facing JavaScript, 1.44x faster.
- **The stack budget costs another 1.2x here.** A tail call is a JavaScript call while the budget
  lasts, so `cpstak` runs about 4,000 frames deep before each bounce off the trampoline; at 2,000
  slots it is shallower and faster. The hand version agrees: deeper is slower.
- **The rest is WebAssembly's tail calls.** JavaScript on V8 has none, so even by hand `cpstak` needs
  the trampoline, or it overflows the stack; at its best by hand, it is twice Hoot's time. Hoot's
  `return_call` grows no stack, which is the one case its design (every non-tail call through an
  explicit stack, its `tailify` pass) favours.

## `mbrotZ`: complex arithmetic's path through the tower

| form | ms |
|---|---|
| ours, built ahead of time | 20.9 |
| `mul` and `add` taking two inexact complex numbers first (`complex`) | 6.3 |
| by hand, a class of two doubles behind one type test | 2.0 |
| Hoot | 4.6 |

`(* z z)` on a complex number goes: the inline test, `mul`, `heldDouble` twice, `otherwise`,
`mulReals` and its `realKind`, the `*` primitive's rest-argument arrow (`foldingReals` in
`src/core/primitives/math.js`), `mulReals` again, `isNumber` twice, `toTower` twice, `genericMul`,
`isComplex`, `complexMul`, `heldAsDoubles` twice, the `Complex` constructor -- which makes a
validating closure each time -- and `fromTower`. Profiled, `count`'s own code is 26%, and the rest of
the top is that path: the rest-argument arrow 14%, `addReals` 11%, `mulReals` 9%, `isNumber` 8%,
`genericAdd` 7%, `genericMul` 6%. With the patch, `count` is 56% and `mul` 15%; what is left is
`real-part` and `imag-part`, each a call to a global procedure, `imagPart` 12%. Hoot holds a complex
number as a struct of two doubles, and `real-part` is a `struct.get`.

## `fft`: integral inexacts in data

53% of the profile is the out-of-line `sub` (19%), `mul` (18%) and `add` (16%), and 8% more
`inexactReal` and `Flonum`. The data vector starts as `0.0`, so every value stays an integral
inexact, a `Flonum` box, and every inline expansion's test fails. The inner loop is also a closure
made by the loop around it (below), less costly here, since its loops are long.

## `simplex`: loops inside loops are closures

The build has 41 closure makers for 20 loops. A `do` loop in the body of another is entered once, but
not in tail position -- the outer loop goes round after it -- so it is not placed inside its procedure
(*Loops* in `docs/compiler_design.md`) and is made as a closure on every turn of the loop around it:
in `simp3`, `$mk$fn47_7_15(n, kp, a, ii, ip)` once for each `ii`. The matrices are 6 by 5, so each
loop runs a few times and making it is a large part of running it. Its profile's top is these loop
closures; `matrix-ref` and `matrix-set!`, each a call to a global procedure, are 5% and 4%. Guile
contifies such a loop: its one continuation is known, so it becomes a label in the same function.
Its values are integral inexacts too (`740.0`, `-1.0`, `0.0`), as `fft`'s are.
