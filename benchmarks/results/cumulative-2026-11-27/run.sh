#!/bin/zsh
# The compiler work of 2026-11-25 to 2026-11-27, timed as a whole on V8
# (Node): the tree before it against the tree after it, side by side.
#
#   A  commit 4ac24d5, before it;
#   B  the tree after it.
#
# Each copy has its prebuilt tables and its `sjscompiler` program made from its
# own compiler. Each measurement in turns, A B B A, so that drift falls on each
# copy alike:
#
#   - programs run once as a page runs them, the tier attached, compiling
#     counted, and interpreted (`benchmarks/run_tier.js --set all`, best of
#     three);
#   - every code-generation group, in both tiers (`benchmarks/run_codegen.js`);
#   - the canonical suite under the tier, built ahead of time and
#     interpreted, profile full.
#
#   zsh run.sh <A copy> <B copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(A $A B $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
codegen() {
  echo "=== codegen $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_codegen.js --json > $OUT/codegen-$1-$2.json 2> $OUT/codegen-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead,sjs-interp --profile full \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
tier A 1; tier B 1; tier B 2; tier A 2
codegen A 1; codegen B 1; codegen B 2; codegen A 2
suite A 1; suite B 1; suite B 2; suite A 2
echo "=== done $(state)"
