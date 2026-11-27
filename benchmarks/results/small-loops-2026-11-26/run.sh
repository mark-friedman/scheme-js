#!/bin/zsh
# Task 141, loops on small integers, timed against the tree before it, side by
# side, on V8 (Node):
#
#   A  commit 3ff7cb0, before it;
#   B  commit 984d7ab, A with the change: the copy of a loop on raw doubles that also holds
#      its small integers, made for a loop with no inexact constant too;
#   C  B corrected: an outer local tested only when an operation on small integers uses
#      it, no copy on small integers alone for a loop doing other arithmetic, and the
#      loop's small variables made 32-bit integers as the copy is entered.
#
# Each copy has its prebuilt tables and its `sjscompiler` program made from its
# own compiler, and the same `benchmarks/run_codegen.js`, which has the
# change's group. The suite, under the tier and built ahead of time, runs in two
# passes, the second in reverse order so that drift falls on each copy alike;
# the code-generation groups run between them, in both orders too.
#
#   zsh run.sh <first copy> <second copy> <out dir> [<names> <passes>]
#
# The records are named by copy and pass: `A-1`, `B-1`, then `B-2`, `A-2`, by
# default. The first measurement ran as `zsh run.sh <A> <B> <out dir>`, the
# second as `zsh run.sh <A> <C> <out dir> A C 3 1`: `A-3`, `C-1`, `C-2`, `A-4`.
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?} NA=${4:-A} NB=${5:-B} PA=${6:-1} PB=${7:-1}
typeset -A COPY
COPY=($NA $A $NB $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
codegen() {
  echo "=== codegen $1-$2 $(state)"
  for g in 'loops on small integers' 'loops for their value' 'nested loops' arithmetic; do
    (cd ${COPY[$1]} && node benchmarks/run_codegen.js --only "$g")
  done > $OUT/codegen-$1-$2.txt 2>&1
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
suite $NA $PA; suite $NB $PB
codegen $NA $PA; codegen $NB $PB
codegen $NB $((PB + 1)); codegen $NA $((PA + 1))
suite $NB $((PB + 1)); suite $NA $((PA + 1))
echo "=== done $(state)"
