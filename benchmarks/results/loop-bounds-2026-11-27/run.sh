#!/bin/zsh
# Task 88's first lever: a loop on raw doubles holding a double of a bound it
# is given, timed against the tree before it, side by side, on V8 (Node):
#
#   A  commit a94d0cd, before it;
#   B  commit 8188afd, with it.
#
# Each copy has its own prebuilt tables and `sjscompiler`. In turns, A B B A:
# `run_codegen.js`'s group `loops on small integers`, which holds the loop
# comparing its double with a flonum bound given to it, in both tiers
# (`codegen-*.txt`); and the suite's flonum class with `sjscompiler`, under the
# tier and built ahead of time, profile full (`*.jsonl`).
#
#   zsh run.sh <A copy> <B copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(A $A B $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
codegen() {
  echo "=== codegen $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_codegen.js --only 'loops on small integers' > $OUT/codegen-$1-$2.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --only fibfp,sumfp,mbrot,mbrotZ,fft,simplex,pnpoly,sjscompiler --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
codegen A 1; codegen B 1; codegen B 2; codegen A 2
suite A 1; suite B 1; suite B 2; suite A 2
echo "=== done $(state)"
