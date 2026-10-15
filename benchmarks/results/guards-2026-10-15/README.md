# The primitive guards left out of closed units, 2026-10-15

Task 126. Generating a library's prebuilt table or a program built ahead of time, the compiler leaves
out the test that an inlined primitive's global still holds the primitive where the global is an
import of a closed unit, which nothing can assign there (`fixed-primitives` in
`src/compiler/driver.scm`). The fifteen programs of the closed world's ceiling
(`../ceiling-2026-10-15/`), in a copy at the commit before, `7d4cac2`, and in the working tree, run in
turn, two runs each (`run.sh`; `node table.mjs .` prints the comparison).

| configuration | geometric mean | most |
|---|---:|---|
| built ahead of time | 1.21x | `array1` 1.96x, `nqueens` 1.63x, `sjscompiler` 1.54x, `puzzle` 1.27x |
| compiled up front | 1.02x | `sjscompiler` 1.16x |

Built ahead of time, both the program's code and its libraries' lose their guards; compiled up front,
only the libraries' tables do, the program's own code being compiled by the tier, which keeps them.
The ceiling measured leaving every guard out at 1.16x; this is above it, and within the spread of the
before side's runs (`sjscompiler`'s two were 77.6 and 67.3 ms).
