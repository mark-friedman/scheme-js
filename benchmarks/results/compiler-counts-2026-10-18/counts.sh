#!/bin/zsh
# A canonical program at equal counts, built ahead of time, compiled up front
# and under the tier, at the manifest's sizes: seconds a run at each count in
# COUNTS, three runs each, the configurations taking turns. Run from the
# repository's root: COUNTS="28 200" benchmarks/results/compiler-counts-2026-10-18/counts.sh compiler
HERE=${0:A:h}
ROOT=${HERE:h:h:h}
P=$1
WORK=$(mktemp -d)
PARAMS=$(node $HERE/params.mjs $P)
node $HERE/assemble-env.mjs $P $WORK/$P.scm
(cd $ROOT && node repl.js --build $WORK/$P.scm -o $WORK/$P.mjs > /dev/null 2>&1) || { echo build failed; exit 1; }
worker() { (cd $ROOT && node benchmarks/lib/r7rs_worker.js "{\"name\":\"$P\",\"params\":$PARAMS,\"count\":$1,\"mode\":\"$2\"}" | node -e 'console.log(JSON.parse(require("fs").readFileSync(0,"utf8")).seconds)'); }
for count in ${=COUNTS}; do for run in 1 2 3; do
  a=$(cd $ROOT/benchmarks/r7rs && R7RS_COUNT=$count node $WORK/$P.mjs | grep -o "Elapsed time: [0-9.]*" | cut -d' ' -f3)
  echo "$count $run ahead $a upfront $(worker $count upfront) tier $(worker $count tier)"
done; done
