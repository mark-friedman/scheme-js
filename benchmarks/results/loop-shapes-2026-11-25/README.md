# The shapes of loops, 2026-11-25

How common the shapes of tasks 149 and 141 are, counted from source text by `count_loops.scm`,
whose header says what it counts and how it estimates. Three sets of files:

- **suite**: the canonical programs, `benchmarks/r7rs/src/*.scm`;
- **system**: the system's own Scheme, the compiler's and the libraries', under `src/`;
- **corpus**: the downloaded corpus, `benchmarks/corpus/downloads/` (`benchmarks/corpus/README.md`),
  one file of which, an R6RS test, it could not read.

| set | files | loops | simple | placed inside today | of them calling nothing | not in tail position (149) | of them in another loop | of them calling nothing |
|---|---|---|---|---|---|---|---|---|
| suite | 62 | 449 | 411 | 270 | 33 | 141 | 47 | 19 |
| system | 40 | 203 | 182 | 166 | 13 | 16 | 1 | 0 |
| corpus | 451 | 1,011 | 767 | 608 | 43 | 159 | 14 | 22 |

- **149's shape**, a simple loop entered once but not in tail position, so made as a closure each
  time it is entered: 31% of the suite's loops and 16% of the corpus's, a third of the suite's inside
  another loop, where it was made at every turn. Built 2026-11-26 (`before-after-2026-11-26/`).
- **141's shape**, a loop whose only calls are the inline expansions' slow paths: 52 of the suite's
  449 (12%) and 65 of the corpus's 1,011 (6%), the placed ones and those of 149's shape together.

Each `counts-*.txt` file lists the loops of 149's shape by file, so that they can be found again.
