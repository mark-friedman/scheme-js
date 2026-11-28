# The libraries' resumable forms, measured for a page, 2026-11-27

Task 41's large lever, measured for the user's judgement of page size. Every compiled procedure has
two forms: its fast form, and its resumable form, which runs only when one of its frames is resumed --
a continuation captured beneath it taken again, or its frames moved to the heap in a recursion deeper
than the JavaScript stack. Since task 143 the tier makes a procedure's resumable form the first time
one of its frames is resumed; the shipped libraries' prebuilt tables, and so every page's bundle,
still carry every one.

`measure.mjs` counts the resumable forms in the libraries' table and in the page's bundle, cuts each to
a stub of the same shape -- what a table whose resumable forms were made when first needed would hold
in their place -- and imports the table as it is and cut, in turn, each in fifteen fresh processes.
Commit 816431a, the bundle built from it (`npm run build`), Node 24.11.1, an Apple M1 Pro; the
five-minute load 3.7 as it ran, the two forms timed in turn so that it fell on both (`measure.txt`).

| | as it is | without resumable forms | |
|---|---|---|---|
| `src/packaging/compiled_libraries.js` | 6,565 KB | 3,816 KB | 911 resumable forms, 43% |
| gzipped | 576 KB | 400 KB | |
| importing it, median of 15 | 59.9 ms | 40.3 ms | 20 ms less |
| `dist/scheme.js`, a page's bundle | 7,854 KB | 5,117 KB | 36% |
| gzipped | 890 KB | 715 KB | 20% |

R132 (2026-10-06) found the resumable forms 47% of the libraries' generated code; 43% now.

## What making them when first needed would take

The tier's mechanism makes a resumable form from the procedure's IR, which it keeps, with the compiler
it runs beside. A library procedure restored from a table has neither: its IR was never made in the
page, and a page fetches the compiler, `dist/scheme_compiler.js`, only after it starts. So a library's
resumable form made when first needed would need its procedure's lowered form carried in the table, or
its source read and lowered again, and the compiler there. A frame of a library procedure resumed
before the compiler has arrived -- a continuation through `map` taken again, or a deep recursion
through a library procedure in a page's first moments -- would have to wait for it or fail.

## For the user

Whether 175 KB less to download (gzipped) and 20 ms less to start, of a page's 890 KB and its first
script about 200 ms after navigation, are worth that: the lowered forms carried and the compiler waited
for on a library frame's first resume. 41 was set aside on 2026-10-07 as not urgent, page size judged
acceptable then.

## Files

- `measure.mjs`: the measurement, `node measure.mjs <copy of the repository> [runs]`.
- `measure.txt`: its output.
