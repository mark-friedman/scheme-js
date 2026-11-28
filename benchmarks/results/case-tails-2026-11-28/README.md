# A tail call's test, an integer field's read, and `case` on integers, 2026-11-28

Tasks 157 and 159 timed on V8 (Node), each against the tree just before it, in one run of three
copies:

| copy | what |
|---|---|
| A | commit `ec9eba3`, before both |
| B | commit `6e836fc`, 157: a direct tail call tests its entry's mark against undefined, not for its truth; `storedToScheme` decides an integer first |
| C | commit `1c739e7`, 159: `eqv?` against an exact integer constant in the safe range is `===`, so `case` on exact integers is |

Each copy has its own prebuilt tables and its own `sjscompiler`. `run.sh` measured each of three
things in turns, A B C C B A, so that drift falls on each copy alike: every program
`benchmarks/run_tier.js` has, run once as a page runs it, 11:51-12:20; every group of
`benchmarks/run_codegen.js`, 12:20-12:52; and the canonical suite under the tier and built ahead of
time, profile full, an iteration once warm, 12:52-14:30. The copies are clones, the corpus's and the
references' downloads linked in. On mains power; the machine did not sleep (`pmset -g log`). The
five-minute load was 1.2-2.9 at the start of each pass but 3.7 at the start of the tier's C-1 and
5.7 at the start of the code generation's C-1, from elsewhere on the machine. Node 24.11.1, an
Apple M1 Pro. A figure is the earlier copy's time over the later's, so above 1 is faster, and a
class's figure is the geometric mean of its programs'.

## The constructs, compiled

Every row of `run_codegen.js` compiled that differs by more than 8% between both of the earlier
copy's passes and both of the later's, and the accessor below that line:

| construct | A ns | B ns | C ns | A over B | B over C |
|---|---|---|---|---|---|
| a chain of three tail calls | 8.7-8.9 | 7.7-7.9 | | 1.13 | |
| ten mutually recursive tail calls | 100.7-102.2 | 87.2-88.6 | | 1.15 | |
| one tail call to a compiled procedure | 2.8 | 2.5 | | 1.12 | |
| an accessor of a field holding an integer | 8.7 | 8.1 | | 1.07 | |
| `case` on exact integers, 8 clauses, the last matching | | 46.7-46.8 | 1.5-1.9 | | 27.5 |

Run alone at the commits around each, as task 157 was found, the chain of three took 7.9 ns before
142 and 8.9 after, ten mutual 95.5 and 101.5, and the accessor 8.2 before 59 and 9.0 after: the
chain is back, mutual recursion faster than before 142, and the accessor within a tenth of a
nanosecond of where it was. `case` on symbols and characters is as it was, 2.9-3.1 ns, but for characters in C-1, 3.7, the pass
the load of 5.7 began.

## The suite, warm

| class | 157 under the tier | built ahead of time | 159 under the tier | built ahead of time |
|---|---|---|---|---|
| call (8) | 1.003 | 1.001 | 0.999 | 1.003 |
| fixnum (4) | 1.000 | 1.001 | 0.997 | 0.997 |
| bignum (2) | 1.002 | 0.999 | 0.993 | 1.000 |
| flonum (9) | 0.998 | 1.000 | 1.002 | 1.001 |
| list (18) | 1.008 | 1.005 | 1.011 | 0.997 |
| vector (4) | 1.004 | 1.006 | 1.016 | 1.019 |
| string (4) | 1.007 | 1.006 | 0.995 | 1.002 |
| continuation (3) | 1.009 | 1.011 | 1.017 | 1.024 |

Level in every class, both changes, both columns. Under 159, two programs that dispatch with `case`
on exact integers are faster in both pairs and both columns: `matrix` 1.065 under the tier and
1.072 built ahead of time, `dynamic`, its syntax tree's tags, 1.078 and 1.090. `lattice` under the
tier, 1.257, is not 159's: it is in one of two states by the process (R180), and built ahead of time
it is level. No program is slower by more than 2% in both pairs.

## Run once

| set | 157: with the tier | interpreted | compiling | 159: with the tier | interpreted | compiling |
|---|---|---|---|---|---|---|
| canonical (46) | 1.001 | 1.000 | 0.997 | 1.003 | 0.998 | 0.995 |
| the corpus (23) | 1.005 | 1.004 | 0.993 | 1.000 | 1.004 | 1.015 |
| the page scripts (3) | 1.013 | 1.012 | 0.959 | 1.006 | 0.997 | 1.018 |
| the test files (93) | 0.998 | 1.001 | 0.993 | 1.021 | 1.013 | 1.026 |

Level. `case_integer_tests`, in C only, is not compared.

## Files

- `run.sh`: the measurement, `zsh run.sh <A copy> <B copy> <C copy> <out dir> [measure ...]`.
- `codegen-*.json`: `run_codegen.js`'s table and its records, each pass.
- `tier-*.json`: `run_tier.js`'s records, each pass.
- `A-*.jsonl`, `B-*.jsonl`, `C-*.jsonl`: the suite's records.

The console logs `run.sh` writes beside them are not kept: the repository ignores `*.log`.
