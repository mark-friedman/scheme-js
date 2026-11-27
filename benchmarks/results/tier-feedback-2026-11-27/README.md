# `quicksort` under the tier after 137, 2026-11-27

Task 154. After task 137 shared the shipped libraries, `quicksort` under the tier read 0.81 of its
time before (`../shared-libraries-2026-11-27/`), and the plan guessed the compiler, running inside
the timed loop and now calling the program's library procedures' very closures, was making V8
optimize or deoptimize them against the program's use. It is not that.

## The runs

Three copies:

- **A**, commit a5f3869, before 137;
- **C**, commit a94d0cd, the compiler's private registry sharing the process's libraries;
- **D**, the same with the compiler's registry not sharing (`share: false` in
  `withCompilerLibrary`, `src/compiler/lowering.js`), as before 137, the program still sharing.

`run.sh` ran C D D C on nine programs under the tier (`C-1`, `C-2`, `D-1`, `D-2`), while tests ran
beside it for part of the time; `run2.sh`, on a quiet machine, ran A C D D C A A C D on
`quicksort`, `lattice` and `destruc` (`A-3` to `A-5`, `C-3` to `C-5`, `D-3` to `D-5`). Each sample
of a cell is a process of its own. ms an iteration, the samples of every pass:

| | `quicksort` | `lattice` | `destruc` |
|---|---|---|---|
| A | 3.1-3.5 | 0.061-0.062 | 2.4-2.7 |
| C | 3.0-3.2, or 4.0-4.2 in 8 samples of 20 | 0.044-0.047, or 0.051-0.060 in 7 of 20 | 2.0-2.2 |
| D | 3.1-3.6 | 0.056-0.063, or 0.045-0.047 in 4 of 20 | 2.4-2.7 |

The compiler not sharing, D, is A again: no slow `quicksort`, and none of 137's gain (`equal`
2,226 ms against C's 1,833, `destruc` 2.59 against 2.03, in `run.sh`'s runs). With 137 each of
`quicksort` and `lattice` is in one of two states by the process: `quicksort` in its fast state
faster than before 137, in its slow state 1.3 times slower, `lattice` mostly in a fast state it
never reached before. A cell is the median of its samples, so 137 reads 0.81 or level by how its
samples fell.

## The slow state

Run alone under the tier with `--trace-deopt`, 300 iterations, `quicksort` took 0.92-0.93 s in 18
runs of 20 and 1.22 s in two. The two slow runs each deoptimized `helper` -- the program's own
recursive procedure inside `quick-1` -- exactly once, eagerly, for a "wrong call target"; no fast
run did so once (one did twice, and was fast). Before 137 (12 runs) and with the compiler not
sharing (12 runs) no run was slow, and only one, at D, deoptimized `helper`, twice. The tier
compiles a procedure by replacing its raw entry, which compiled code calls, with the compiled
code's; a caller V8 has already optimized against the interpreted entry then calls a different
function. In a few processes V8 optimizes `helper` before the tier has compiled what it calls,
deoptimizes it once when the target changes, and the code it makes again is slower for the rest of
the process. 137 changes when V8 and the tier each get there, which is why it shows only with it.

Not remedied: a raw entry that did not change when the tier compiled its procedure would cost an
indirection on every call, for one program's occasional slow process.

## Files

- `run.sh`, `run2.sh`: the runs.
- `C-*.jsonl`, `D-*.jsonl`, `A-*.jsonl` and their `.log`s: the records.
