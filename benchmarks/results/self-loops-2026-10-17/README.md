# Self tail calls through a global, under the tier, 2026-10-17

Task 133. A tail call from a top-level procedure to its own global loops back to the procedure's head
only while the global holds the procedure. The test compared the global's value with the compiled
procedure, which a global holds only in a build ahead of time; the tier's procedures, and the
libraries' restored from their prebuilt tables, are closures run compiled, which the global holds, so
the test never held and every such call was a call. The test now takes the global holding the
procedure or a closure whose raw entry is its code (`self-loop-test` in `src/compiler/emit.scm`).

The canonical suite, in a copy of the repository at the commit before, `9645659` (`base-*`), and in
the working tree (`new-*`), run in turn: under the tier and built ahead of time, two rounds before and
three after; interpreted, one each (`run.sh`, `rerun.sh`, `rerun2.sh`; `node table.mjs .` prints the
comparison, `AFTER=new-3,new-i` choosing the rounds after). `new-1` and `new-2` are of the first form
of the test, the raw entry alone; `new-3` is of the form shipped, the procedure's identity first. The
first run's interpreted rounds and half of `new-2` ran while the machine slept with its lid closed,
and were measured again; those records are not kept.

| configuration | call | fixnum | bignum | flonum | list | vector | string | continuation |
|---|---|---|---|---|---|---|---|---|
| tier (`new-3`) | 1.15x | 0.99x | 1.02x | 1.01x | 1.04x | 1.02x | 0.99x | 1.04x |
| built ahead of time (`new-3`) | 1.02x | 1.00x | 1.00x | 1.02x | 1.01x | 1.02x | 0.99x | 1.02x |
| interpreted (`new-i`) | 1.00x | 1.00x | 1.00x | 0.99x | 1.00x | 1.00x | 0.99x | 1.00x |

Under the tier, `takl` 1.70x, `ack` 1.36x, `mazefun` 1.29x, `compiler` 1.26x, `tak` 1.22x. Against the
same program built ahead of time, the tier's time went from 2.00 to 1.20 times on `takl`, 1.43 to 1.09
on `ack`, 1.24 to 1.03 on `tak`, 1.48 to 1.17 on `mazefun`, 2.80 to 2.31 on `compiler`; and stayed on
`fibc` (1.51, 1.46), `ctak` (1.47, 1.43) and `puzzle` (1.27, 1.35), whose difference is something
else. `sjscompiler`'s time an iteration falls with the count, which each configuration calibrates for
itself -- built ahead of time 74 ms at seven iterations in the stocktake, 51 at thirteen here -- so its
ratios, 1.33 and 1.36, compare unlike counts; under the tier, at nine and ten, it is unmoved.
`puzzle`, 0.93x under the tier in `new-3`, which began at a load of 8.6, measured alone twice each
side: 7.03 and 7.07 ms before, 7.24 and 7.02 after.

`run_codegen.js`'s `self-loops` group (`codegen-*.txt`, then twice more with `--runs 9`), nanoseconds a
call: ten steps bound as a build binds the procedure 31.5 before and 31.4 after, 34.4 with the raw
entry tested alone; bound as the tier binds it 71.3 before and 34.7 after; a hundred steps 1,075 and
323. The other groups level.

`run_tier.js --set all` (`sets-*.json`), two rounds each side, totals in ms: canonical 4,410 and 4,412
before, 4,399 and 4,472 after; the test files 1,255 and 1,245, 1,275 and 1,229; the corpus 2,686 and
2,700, 2,713 and 2,702; the page programs 153 and 149, 151 and 151. Of the programs that read slower in
one round, `srfi_151_tests` and `read1`, measured alone with nine runs: 20.9 and 21.5 ms before, 20.8
and 20.2 after; 19.0 and 18.9, 19.4 and 18.6.
