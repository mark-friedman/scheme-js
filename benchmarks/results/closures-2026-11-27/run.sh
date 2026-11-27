#!/bin/zsh
# Task 142, a closure as one function, timed against the tree before it, side
# by side, on V8 (Node):
#
#   A  commit a3b45dd, before it (143 corrected);
#   B  commit f5530c3, its first step: a nested procedure's resumable form made
#      once for its lambda, its frames saving its free variables;
#   C  commit 33f8432, its second: a nested procedure made as its fast form alone;
#   D  commit 1273088, C corrected: the procedure its own raw entry.
#
# Each copy has its prebuilt tables and its `sjscompiler` program made from its
# own compiler. Three measurements, each in turns, A B B A, so that drift
# falls on each copy alike:
#
#   - programs run once as a page runs them, the tier attached, compiling
#     counted (`benchmarks/run_tier.js --set all --no-plain`, best of three;
#     the runs without the tier, which compare nothing here, left out): what
#     the task is for;
#   - the code-generation groups that resume frames, `captures` and
#     `deep-recursion`, and two that make closures and call;
#   - the canonical suite under the tier and built ahead of time, profile
#     full, for what a long run pays.
#
#   zsh run.sh <first copy> <second copy> <out dir> [<first name> <second name> <first pass>]
#
# The copies are named A and B unless named, and their records numbered from
# 1 unless the pass to start at is given: `zsh run.sh <A> <C> <out> A C 3`
# writes A-3, C-1, C-2 and A-4.
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?} NA=${4:-A} NB=${5:-B} PA=${6:-1}
typeset -A COPY
COPY=($NA $A $NB $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --no-plain --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
codegen() {
  echo "=== codegen $1-$2 $(state)"
  for g in captures deep-recursion closures calls; do
    (cd ${COPY[$1]} && node benchmarks/run_codegen.js --only "$g")
  done > $OUT/codegen-$1-$2.txt 2>&1
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
tier $NA $PA; tier $NB 1; tier $NB 2; tier $NA $((PA + 1))
codegen $NA $PA; codegen $NB 1; codegen $NB 2; codegen $NA $((PA + 1))
suite $NA $PA; suite $NB 1; suite $NB 2; suite $NA $((PA + 1))
echo "=== done $(state)"
