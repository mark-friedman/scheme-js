# The compiled-code stack budget, 2026-11-25 and -26

Task 146. Compiled code takes JavaScript stack from a budget, `compiledStack.limit` in
`src/core/interpreter/unwind.js`, before its frames move to the heap: 65,536 slots, half of V8's
default stack in the emitter's estimate of frame sizes. On SpiderMonkey's shell `cpstak` under the
tier and `maze` built ahead of time stopped with "too much recursion", though Firefox runs both
(`browsers-2026-11-25.md`); and on V8 `cpstak`, whose every call is a tail call, ran 1.2 times
faster at 2,000 slots (`hoot-wins-2026-11-25/`). So the budget was swept over the canonical suite
on V8 at four sizes, and timed on SpiderMonkey's shell, which Firefox follows, at the same sizes.

**It stays at 65,536 on every engine.** Every smaller size is slower on V8, and on SpiderMonkey a
quarter of it trades `cpstak` for `compiler` and `primes`. `maze`'s failure on SpiderMonkey was not
the budget at all but a long quoted list the shell could not parse (R172), now fixed; and the sweep
found a procedure that needed more than the whole budget looping forever (R170), also fixed.

## On V8: the budget stays

`run.sh` ran the 52 programs under the tier and built ahead of time at 65,536, 16,384, 4,096 and
1,024 slots, in two passes, the second in the reverse order, from a copy of commit `4ac24d5` with
`budget.patch`, which reads the size from `SJS_STACK_BUDGET`. Node 24.11.1, an Apple M1 Pro.
`compare.mjs --exclude b4096-2` makes the tables below.

Three of the eight runs are not here, or not counted:

- The machine ran on battery and died during the seventh, the second pass at 1,024 slots, and that
  pass went on under a load of 15 when it woke; it was stopped and set aside, and the eighth, the
  second at 65,536, never ran. So 65,536 and 1,024 have one pass each.
- The sixth, the second pass at 4,096, ran on the battery's last 9% and was 5-7% slower than the
  first throughout, allocation-heavy programs most, where the two passes at 16,384, on 15% to 9%,
  agree to 0.2%. It is excluded.

The load averaged 1.6-1.9 through every run counted, quiet for this machine.

Each class's figure is the geometric mean of its programs' speed at that size, the current budget's
time over that size's, so below 1 is slower.

| class | under the tier: 16,384 | 4,096 | 1,024 | built ahead of time: 16,384 | 4,096 | 1,024 |
|---|---|---|---|---|---|---|
| bignum (2) | 1.00 | 1.00 | 0.98 | 1.00 | 1.00 | 0.99 |
| call (8) | 1.00 | 0.64 | 0.60 | 1.00 | 0.76 | 0.79 |
| continuation (3) | 0.97 | 0.69 | 0.49 | 0.98 | 0.69 | 0.51 |
| fixnum (4) | 0.93 | 0.85 | 0.61 | 0.97 | 0.93 | 0.76 |
| flonum (9) | 0.99 | 0.98 | 0.99 | 0.99 | 0.98 | 0.99 |
| list (18) | 0.99 | 0.95 | 0.69 | 0.99 | 0.97 | 0.85 (17) |
| string (4) | 1.00 | 1.00 | 0.88 | 0.99 | 1.00 | 0.90 |
| vector (4) | 0.99 | 0.99 | 0.99 | 0.97 | 1.00 | 0.98 |
| all (52) | 0.99 | 0.88 | 0.74 | 0.99 | 0.92 | 0.85 (51) |

No class is faster with less. A quarter of the budget is level but for `primes` (0.73 under the
tier, 0.87 built ahead of time, in both passes) and `dynamic` (0.92); below that, programs that
recurse move their frames more often and finish them in the slower resumable forms: at 4,096 under
the tier `ack` 0.15, `divrec` 0.15, `dynamic` 0.35, `primes` 0.52, `compiler` 0.71 and `sjscompiler`
0.83; at 1,024, `compiler` 0.08.
`cpstak` alone is faster, 1.05 at 16,384 and 1.18-1.33 below: a tail call made directly is a
JavaScript call while room lasts, so a smaller budget bounces it off the trampoline sooner, on a
shallower stack. That is a reason to make `cpstak`'s tail calls cheaper, not to shrink every
program's stack.

The note that kept the budget at half the stack, that at a quarter `earley` moved its outer loop
and ran a fifth slower, no longer holds: `earley` is level at a quarter (1.03 under the tier, 0.98
built ahead of time) and at a sixteenth (1.03, 1.00). The budget stays where it is for the programs above.

## On SpiderMonkey: the budget stays, and `maze` was never it

`run_sm.sh` times the ten programs that failed there or moved on V8, under the tier and built ahead
of time, on SpiderMonkey's shell (jsvu's, the one 145 and 147 used). It ran twice:

- once at each of the four sizes (`sm-65536` ... `sm-1024`), from the copy with the fix below
  (commit `f0ce252`), right after `before-after-2026-11-26/`. A load spike from elsewhere on the
  machine, 12:13-12:15, fell on the end of `sm-65536` and the start of `sm-4096`, and the shells'
  records carry no load, so those cells are not used;
- then at 65,536 and 16,384 only, two passes each in the order 65,536, 16,384, 16,384, 65,536
  (`sm-65536-2` ... `sm-65536-3`), quiet throughout (load under 2.8), from a copy of commit
  `54ebae2` with the fix of R172, below.

The second run, each program's time the mean of its two passes, ms:

| program | tier: 65,536 | 16,384 | ratio | ahead: 65,536 | 16,384 | ratio |
|---|---|---|---|---|---|---|
| `cpstak` | too much recursion | 5.92 | | 15.67 | 7.07 | **2.22** |
| `compiler` | 79.2 | 131.3 | **0.60** | 15.8 | 18.4 | 0.86 |
| `primes` | 0.520 | 0.653 | **0.80** | 0.510 | 0.561 | 0.91 |
| `dynamic` | 100.7 | 105.1 | 0.96 | 79.1 | 81.7 | 0.97 |
| `maze` | 0.618 | 0.623 | 0.99 | 0.592 | 0.593 | 1.00 |
| `ack`, `divrec`, `peval`, `earley`, `sjscompiler` | | | 0.99-1.04 | | | 0.99-1.00 |

(`compiler` built ahead of time at 65,536 took 13.7 ms in one pass and 17.8 in the other.)

A quarter of the budget on SpiderMonkey alone would make `cpstak` built ahead of time 2.2 times
faster, and let it run under the tier on the shell (Firefox runs it at the full budget, 147), at the
cost of `compiler` under the tier, 1.67 times slower, and `primes`, 1.25. That is the trade V8's
sweep showed, with a larger prize on one program. The budget stays one size on every engine.

What makes `cpstak` slow on a deep stack on SpiderMonkey is not found here. Its every call is a tail
call, made directly, a JavaScript call while room lasts, so it runs some thousands of frames deep
before each bounce off the trampoline. Without generational garbage collection (`--no-ggc`) the shell
overflows at the full budget and is slower at a quarter (0.278 s for twenty iterations, against 0.149
with it). The remedy it points to is a shorter chain for direct tail calls than for recursion, which
would leave `compiler`'s and `primes`' depth alone; that is for task 150, which has `cpstak` in
Firefox at 9.6 times Chrome's time.

**`maze` failed at every size, down to 1,024 slots: not the budget.** The error came from building
the program's constant pool, before its code ran. The build wrote a quoted list as a constructor call
for each pair, nested as deep as the list is long, and the shell will not parse an expression nested
between 500 and 1,000 deep; `maze`'s input, a list the harness puts into the program, nests 673 deep.
Node parses past 2,000 and JavaScriptCore past 3,000, but the build met the limit first: a
program holding a quoted list of 3,000 elements could not be built ahead of time, and one of 5,000
crashed Node (R172). A list of more than sixteen elements is now an array folded into the list
(`list-expression` in `scripts/lib/table_writer.scm`), and `maze` runs on the shell at every size.

## A frame larger than the budget never ran

At 1,024 slots the `compiler` program built ahead of time ran past its 180 s on one iteration (8.4
ms at 65,536), and under the tier took 253 ms to 19.8. Built ahead of time it has a procedure whose
frame the emitter sizes at 1,498 slots. A fast form entered without room for its frame moves the
frames beneath it to the heap and is called again by the interpreter with the whole room; a frame
larger than the whole room never fits, and it moved and was called again forever. The same holds at
the current budget for a procedure with a rest parameter, whose arguments count as its frame's:
`(apply f (make-list 70000 0))`, `f` calling anything, never returned when compiled. A fast form
entered with the whole room now runs whatever it needs (`depth-entry` in `src/compiler/emit.scm`).
