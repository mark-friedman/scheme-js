# Task 150's gaps, with the build strict, 2026-11-28

The eight programs of task 150's gaps, built ahead of time, on V8 (Node), SpiderMonkey's and
JavaScriptCore's shells and in Chrome and Firefox, at commit `80b5291`, which makes the build strict
however it is loaded (`../firefox-symbols-2026-11-28/`, R184); `run.sh`, as
`../engine-gaps-2026-11-27/run.sh`, of commit `ffe3953`. Node 24.11.1, Chrome 158, Firefox 160.0.1,
SpiderMonkey's shell 162.0b1, an Apple M1 Pro, on mains power.

Safari did not run with the rest: the screen was locked, and the harness refuses a run whose page
was hidden, since Safari lowers a hidden page's timers and priority. It was measured once the
screen could not lock, at `ec9eba3`, whose code is `80b5291`'s, into the same records
(`--resume --again`), and its section is below.

Between the two runs are this commit and twenty others, the libraries shared by the process (137),
the copy of a loop in variables of its own (150) and 156 among them, so the columns move for
reasons besides the directive: the Node column, which ran a module and so strict code in both, is
1.02-1.16 times faster. What the directive alone does is measured by hand in
`../firefox-symbols-2026-11-28/`: the same build with and without it, Chrome 1.03-1.10 and Firefox
1.01-1.36 times faster on the five allocating programs. Here, the gap is the ratio of two columns
of one run:

| program | Firefox over Chrome, 2026-11-27 | 2026-11-28 | Firefox, ms an iteration | Chrome |
|---|---|---|---|---|
| `graphs` | 3.08 | 2.79 | 6.543 | 2.344 |
| `lattice` | 2.52 | 2.21 | 0.086 | 0.039 |
| `deriv` | 2.43 | 2.43 | 0.0015 | 0.00063 |
| `maze` | 1.96 | 2.01 | 0.570 | 0.283 |
| `cpstak` | 4.03 | 3.07 | 3.959 | 1.288 |
| `sum` | 2.02 | 1.87 | 0.0098 | 0.0052 |
| `fibfp` | 1.68 | 1.69 | 1.242 | 0.736 |
| `sumfp` | 4.31 | 4.32 | 4.073 | 0.942 |

On SpiderMonkey's shell `graphs` and `lattice` are 1.23 times faster than on 2026-11-27, against
1.16 and 1.08 on Node; `cpstak` still overflows the shell's stack, as it did. On JavaScriptCore's
shell `sum` is 6.54 times faster, the copy of its loop in variables of its own (R182), and
`cpstak` 1.89.

## Safari

The 2026-11-27 run, at `ffe3953`, came before task 150's two changes for JavaScriptCore: raw doubles
unboxed under a unary plus (`2d6137d`) and the copy of a loop in variables of its own (`e2082c1`,
R182). Here they are in Safari, with the build strict:

| program | Safari over plain JavaScript in Safari, 2026-11-27 | 2026-11-28 | Safari over Chrome, 2026-11-27 | 2026-11-28 | Safari, ms an iteration |
|---|---|---|---|---|---|
| `sumfp` | 6.78 | 1.67 | 6.89 | 1.71 | 1.608 |
| `sum` | 4.63 | 0.86 | 3.52 | 0.66 | 0.0034 |
| `fibfp` | 1.42 | 1.28 | 0.96 | 0.87 | 0.639 |
| `cpstak` | | | 1.71 | 0.80 | 1.031 |
| `maze` | | | 1.60 | 1.54 | 0.436 |
| `graphs` | | | 0.95 | 0.88 | 2.061 |
| `lattice` | | | 0.81 | 0.84 | 0.033 |
| `deriv` | | | 0.90 | 0.97 | 0.00064 |

Safari's three gaps are closed: `sum` runs faster than plain JavaScript's loop there, and `sumfp`
and `fibfp` take 1.28-1.67 times its time, where Chrome's are 0.69-1.00. `cpstak` is 2.21 times
faster in Safari than on 2026-11-27. Of these eight, only `maze`, 1.54,
is much slower there than in Chrome.

## What is left

What is left of the allocating programs' gap is the arity test, which reads `arguments` even
strict, and making their closures and pairs; `sumfp` in Firefox is the engine's own, plain
JavaScript's time there (4.073 ms against 4.061).

## Files

- `run.sh`: the measurement, `zsh run.sh <out dir>`, from the repository's root.
- `gaps.jsonl`, `gaps.md`: its records and report, Safari's included.
