# The primitive guards left out of the tier's code for closed units, 2026-10-15

Task 123. The tier compiles a closed program's code, and a library's it compiles from source, taking
what the unit imports for its primitives, with every procedure of such code given a way back to an
interpreted closure should one of those imports change (`fixed-primitives` in
`src/compiler/driver.scm`). Measured in a copy at `2866269` and in the working tree.

**The fifteen programs of the closed world's ceiling, run as the CLI runs a program** (`cli.sh`,
`cli.log`): closed, their imports first and the harness's definitions inside them, as for an ahead
build, by `node repl.js` with the tier on, three runs each at the tier's calibrated counts, the two
copies alternating. Seconds a run, medians:

| program | before | after | |
|---|---:|---:|---:|
| sum | 0.950 | 0.494 | 1.92x |
| nqueens | 0.959 | 0.633 | 1.52x |
| array1 | 0.912 | 0.630 | 1.45x |
| puzzle | 1.017 | 0.785 | 1.30x |
| fib | 0.985 | 0.799 | 1.23x |
| nboyer | 0.999 | 0.841 | 1.19x |
| tak | 0.982 | 0.840 | 1.17x |
| ack | 0.984 | 0.863 | 1.14x |
| fibfp | 0.990 | 0.922 | 1.07x |
| earley | 0.929 | 0.880 | 1.06x |
| maze | 0.739 | 0.697 | 1.06x |
| deriv | 1.043 | 1.015 | 1.03x |
| sjscompiler | 0.611 | 0.593 | 1.03x |
| ray | 0.885 | 0.866 | 1.02x |
| sumfp | 0.991 | 0.998 | 0.99x |
| geometric mean | | | 1.20x |

The harness's own tier and up-front modes (`compare_r7rs.js`) measured no change, 1.00x and 0.99x: they
strip a program's import declarations and give the bindings in a prelude, so every program runs open,
which keeps its tests.

**`run_tier.js`'s other sets** (`sets.sh`, `sets.log`), where most of what runs is short and every
procedure's way back is paid for, each copy in turn, two rounds: level. The second round, ms: the
repository's test files 1,566 before and 1,553 after, the corpus 2,163 and 2,222, the page programs 179
and 180. In the first, the copy before ran its test files under load, its time without the tier twice
the second round's.
