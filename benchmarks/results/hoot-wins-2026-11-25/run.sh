#!/bin/sh
# Builds each program ahead of time, patches the builds, and times every form
# three times. Run from the repository's root:
#   sh benchmarks/results/hoot-wins-2026-11-25/run.sh > timings.txt
set -e
HERE=benchmarks/results/hoot-wins-2026-11-25
OUT=$(mktemp -d)
for p in cpstak mbrotZ fft simplex; do node repl.js --build $HERE/$p.scm -o $OUT/$p.js; done
node $HERE/patch.mjs $OUT/cpstak.js nowrap $OUT/cpstak-nowrap.js
node $HERE/patch.mjs $OUT/cpstak.js budget=2000 $OUT/cpstak-budget2000.js
node $HERE/patch.mjs $OUT/mbrotZ.js complex $OUT/mbrotZ-complex.js
for f in cpstak cpstak-nowrap cpstak-budget2000 mbrotZ mbrotZ-complex fft simplex; do
  for i in 1 2 3; do printf '%-18s ' $f; node $OUT/$f.js; done
done
for b in 10 100 1000 3000; do node $HERE/cpstak_hand.mjs $b; done
for i in 1 2 3; do printf '%-18s ' mbrotZ-hand; node $HERE/mbrotZ_hand.mjs; done
echo "builds: $OUT"
