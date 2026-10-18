# `sum`'s loop in the runtime, 2026-10-18

Task 136: the loop of `sum` as the compiler generates it ran within 5% of plain JavaScript's time
taken out of the runtime, and at about 1.1 ns a step against 0.6 in it. It is the same machine code
both ways; what differed is that taken out, it ran inlined into its caller.

## What ran where

- **In the runtime** (built ahead of time, `--prof`): 91% of the ticks in `run`'s own optimized code,
  every one inside its loop. The loop keeps `i` tagged: each step shifts it to a small integer and back,
  tests it is one, subtracts and adds, and checks for an interrupt -- about three cycles of dependent
  instructions, 1.06 ns a step.
- **Taken out**, as task 124 measured it (`align.mjs`): 62% of the ticks in the top-level function that
  calls it. V8 inlined the loop there, with `n` the constant 10,000, inferred the range of `i` from it,
  and so dropped the tests and the slow paths they guard. Where the code lands does not matter: twelve
  placements, 0.27-0.32 s.

## The loop called as the runtime calls it

`opaque.mjs`, `variants.mjs` and `slowpath.mjs` call each form 50,000 times with `n` = 10,000 from a
function V8 does not optimize, from a caller it does not optimize, so the loop is compiled alone with
`n` unknown, as `run` is. Seconds, two runs each (`timings.txt`; the second round ran on a busier
machine):

| form | s |
|---|---|
| plain JavaScript, `for (let i = n; i >= 0; i--) s += i` | 0.286, 0.297 |
| the generated loop | 0.527, 0.569 |
| the generated loop without its `typeof` tests (unsound) | 0.506, 0.513 |
| no tests at all (unsound) | 0.257, 0.262 |
| a test `i > 1e9` whose exit calls a procedure | 0.470, 0.470 |
| the same test, its exit calling nothing | 0.334, 0.335 |
| every test the generated loop makes, a failure leaving the loop by a call | 0.531, 0.575 |
| every test the generated loop makes, a failure leaving it calling nothing | 0.256, 0.257 |
| the slow path a constant, a property, a `let`, an array element, a dictionary's | 0.526-0.708 |

The tests cost nothing; a call in the loop does, though never made. TurboFan keeps a loop with a call
in it -- in a branch never taken, or on the way out -- as it is: its variables tagged, rechecked at each
step, not unrolled. With no call in it, it checks `n` once on entry, holds `i` and `sum` as 32-bit
integers and unrolls the loop four times. Every inline arithmetic expansion's slow path is a call
(`$add`, `$sub`, `$lt`), and no way of reaching it tried -- through a value V8 can see is constant or
not -- made V8 drop the branch, which has no feedback but is not removed for it.

## And task 135's `sum`

Built ahead of time after task 135, `sum` took 0.62 s where it had taken 0.53, its loop unchanged. The
thunk the benchmark times, `(lambda () (run (hide count input1)))`, had 459 bytes of bytecode, one
under V8's limit for inlining a function, 460; its frame saved by a constructor, it has 461, so V8
compiles it alone and inlines `run` into it, where the loop runs at 1.24 ns a step against 1.07 as
`run`'s own code (`--trace-turbo-inlining`). With the limit raised (`--max-inlined-bytecode-size`), the
build after takes 0.57 s at 470 and 0.54 at 500, as the build before does. A threshold, not a cost of
the change.
