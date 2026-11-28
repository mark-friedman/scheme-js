# Firefox's allocating programs, profiled, 2026-11-27

Task 150's last gap: programs that make many closures and pairs, built ahead of time, take 2.0-4.0
times Chrome's time in Firefox (`graphs` 3.08, `lattice` 2.52, `deriv` 2.43, `maze` 1.96, `cpstak`
4.03, in `../engine-gaps-2026-11-27/`), where Gambit's are 1.0-1.6. SpiderMonkey's shell has no
profiler of its own, so Firefox was profiled with its own, the Gecko profiler, started from the
environment and written as Firefox quits (`MOZ_PROFILER_STARTUP`, `MOZ_PROFILER_SHUTDOWN`), and
Chrome with the DevTools protocol's sampling profiler, each program built ahead of time and run in
a plain page. Both profiles give lines within a function, so the two engines' costs could be set
side by side line by line. Commit e2082c1, Firefox 160.0.1, Chrome 158, an Apple M1 Pro.

## Where Firefox's time goes

Not garbage collection: in `deriv`, 92% of the samples are in JavaScript, nearly all in Ion,
SpiderMonkey's optimizing tier, and 1.5% in the collector -- 3,985 minor collections, 55 ms of
4.2 s; in `cpstak`, 91% and 2.3%. Line by line, Firefox's excess over Chrome falls where closures
and pairs are made:

| `deriv`, 2,000,000 iterations | Firefox | Chrome | excess |
|---|---|---|---|
| all of it | 4.18 s | 1.35 s | 2.83 s |
| the first lines of the procedures that make a closure (`$mk$fn16`, `map`'s loop; `$mk$fn25`, `deriv`'s lambda; three more) | 0.79 s | 0.01 s | 0.73 s |
| `Cons` and `list` making pairs | 0.58 s | 0.05 s | 0.53 s |
| the two marks on each new closure (`$fn[$RAW] = $fn; $fn[$PRIM] = ...`) | 0.29 s | 0.03 s | 0.26 s |
| call sites, the rest | | | |

| `cpstak`, 600 iterations | Firefox | Chrome | excess |
|---|---|---|---|
| all of it | 3.04 s | 0.78 s | 2.26 s |
| the first lines of its three procedures that make a continuation, each capturing four to six of its parameters | 1.40 s | 0.04 s | 1.37 s |
| the marks on each | 0.30 s | 0.05 s | 0.25 s |

A function's first line stands for its prologue, where SpiderMonkey makes the environment the
closure inside captures.

## What was tried

Each made by hand in the program built ahead of time, timed in both browsers (`profile_page.mjs`
with `-` for no profile):

| `deriv`, Firefox / Chrome | Firefox | Chrome |
|---|---|---|
| as generated | 3.73 s | 1.32 s |
| each closure a plain function expression, not named by an object literal | 3.66 | 1.32 |
| no `$RAW` mark on a closure, which call sites then call through `$PRIM` | 3.58 | 1.29 |
| both | 3.54 | 1.28 |
| `Cons`'s constructor without its default parameter | 3.68 | 1.31 |
| `list` without its rest parameter | 3.68 | 1.31 |

| `cpstak` | Firefox | Chrome |
|---|---|---|
| as generated | 3.04-3.06 s | 0.78-0.79 s |
| a direct tail call charged four times its frame, so chains of them get a quarter of the depth | 3.01-3.02 | 0.75-0.76 |

None is worth its change. The charge on tail calls is the candidate 146 left, from SpiderMonkey's
shell, where a quarter of the budget made `cpstak` 2.22 times faster; there `cpstak` as generated
overflows the shell's stack outright, and the charge lets it run, but Firefox, with its larger stack,
gains nothing (R183). Made in plain JavaScript (`envs.js`), a procedure making a closure over six of
its parameters costs SpiderMonkey's shell twice V8's time, 19 ns against 10, not the forty times the
profile gives those prologues in `cpstak`: the cost depends on how the program allocates -- what
survives, how much is live -- and not only on the code's form.

## Next

Firefox's native frames in these profiles are addresses, unsymbolicated. With them named, the
profile would say whether the prologue's time is the environment's allocation taking a slow path --
pretenured because closures survive, say -- or something else. That needs Firefox's symbols, from
Mozilla's symbol server, or a SpiderMonkey shell built with its JIT's own spew.

## Files

- `build.mjs`: builds a program of the suite ahead of time, `node build.mjs <program> <dir>`.
- `profile_page.mjs`: runs one in a page in Firefox or Chrome under the browser's profiler,
  `node profile_page.mjs <firefox|chrome> <program.js> <count> <profile|-> [interval ms]`.
- `read_profile.mjs`: a Gecko profile's busiest thread by category, function and tier, and its GC markers.
- `read_cpuprofile.mjs`: a Chrome profile's functions.
- `compare_lines.mjs`: the two, line by line.
- `closures.js`, `envs.js`: ways of making a closure, in plain JavaScript, for any engine's shell.
