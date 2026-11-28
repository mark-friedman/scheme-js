#!/bin/zsh
# Task 88's second lever: procedures on raw doubles, timed against the tree
# before it, side by side, on V8 (Node):
#
#   A  commit 8188afd, with the first lever only, its run_codegen.js given
#      the group `procedures on raw doubles` of B's;
#   B  commit 136e9e2, with procedures on raw doubles, under the tier too and
#      only with an inexact constant (`first-form/` timed 3ddf8e5, without).
#
# Each copy has its own prebuilt tables and `sjscompiler`. In turns, A B B A:
# the group in both tiers (`codegen-*.txt`); `run_tier.js --set all`, whose
# compiling the emitter's added work could slow (`tier-*.json`); and the
# suite's call and flonum classes with `sjscompiler`, under the tier and
# built ahead of time, profile full (`*.jsonl`).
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
  (cd ${COPY[$1]} && node benchmarks/run_codegen.js --only 'procedures on raw doubles' > $OUT/codegen-$1-$2.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --no-plain --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --only fib,tak,takl,ack,cpstak,deriv,divrec,diviter,fibfp,sumfp,mbrot,mbrotZ,fft,simplex,pnpoly,sjscompiler \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
codegen A 1; codegen B 1; codegen B 2; codegen A 2
tier A 1; tier B 1; tier B 2; tier A 2
suite A 1; suite B 1; suite B 2; suite A 2
echo "=== done $(state)"
