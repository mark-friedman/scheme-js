#!/bin/zsh
# Three changes to the compiler, each timed against the tree before it, side by
# side, on V8 (Node), with the stack budget timed on SpiderMonkey's shell after:
#
#   B  commit 4ac24d5, before them (with stack-budget-2026-11-25/budget.patch,
#      which reads an unset variable and so keeps the budget of 65,536 slots);
#   F  B with task 146's fix, commit f0ce252: a procedure entered with the whole
#      stack room runs;
#   L  F with task 149, loops placed inside their procedure where their value
#      is wanted, and the fix to loops on raw doubles' temporaries;
#   X  L with task 148, inexact complex arithmetic ahead of the tower.
#
# Each copy has its prebuilt tables and its `sjscompiler` program made from its
# own compiler, and the same `benchmarks/run_codegen.js`, which has every
# change's group. The suite, under the tier and built ahead of time, runs in two
# passes, the second in reverse order so that drift falls on each copy alike;
# the code-generation groups run between them, in both orders too.
#
#   zsh run.sh <B> <F> <L> <X> <out dir> <stack-budget dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
B=${1:?} F=${2:?} L=${3:?} X=${4:?} OUT=${5:?} SM=${6:?}
typeset -A COPY
COPY=(B $B F $F L $L X $X)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
codegen() {
  echo "=== codegen $1-$2 $(state)"
  for g in recursion deep-recursion 'loops for their value' 'nested loops' complex arithmetic; do
    (cd ${COPY[$1]} && node benchmarks/run_codegen.js --only "$g")
  done > $OUT/codegen-$1-$2.txt 2>&1
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for c in B F L X; do suite $c 1; done
for c in B F L X; do codegen $c 1; done
for c in X L F B; do codegen $c 2; done
for c in X L F B; do suite $c 2; done
echo "=== SpiderMonkey's budgets $(state)"
zsh $SM/run_sm.sh $F $SM
echo "=== done $(state)"
