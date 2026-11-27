#!/bin/zsh
# The fix the runs of `run.sh` led to -- a shared procedure the program calls
# runs on the program's interpreter (R178) -- timed against the tree before
# 137, to show it leaves 137's figures as they were:
#
#   A  commit a5f3869, before 137;
#   C  commit 2b132e0, 137 with the fix.
#
# In turns, A C C A: the runs with the tier attached, as in `run.sh`, and the
# suite's programs that moved in `run.sh`'s runs with two that did not, `fib`
# and `tak`, in the three columns.
#
#   zsh run_fix.sh <A copy> <C copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} C=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(A $A C $C)
PROGRAMS=equal,destruc,quicksort,sjscompiler,peval,conform,lattice,fib,tak
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --no-plain --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-upfront,sjs-ahead --profile full \
    --only $PROGRAMS --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
mkdir -p $OUT
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
tier A 1; tier C 1; tier C 2; tier A 2
suite A 1; suite C 1; suite C 2; suite A 2
echo "=== done $(state)"
