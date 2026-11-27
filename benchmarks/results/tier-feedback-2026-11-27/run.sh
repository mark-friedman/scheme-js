#!/bin/zsh
# Task 154: is `quicksort`'s slowdown under the tier since 137 the compiler's
# sharing the program's library procedures? Two copies of commit a94d0cd:
#
#   C  as committed, the compiler's private registry sharing the process's
#      libraries;
#   D  the same with the compiler's registry not sharing (`share: false` in
#      `withCompilerLibrary`, src/compiler/lowering.js), so the compiler makes
#      its own instances, as before 137, while the program shares the seed's.
#
# In turns, C D D C, the suite's programs that moved under the tier in 137's
# runs and two that did not, under the tier, profile full.
#
#   zsh run.sh <C copy> <D copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
C=${1:?} D=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(C $C D $D)
PROGRAMS=quicksort,lattice,equal,destruc,peval,conform,sjscompiler,fib,tak
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier --profile full \
    --only $PROGRAMS --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
suite C 1; suite D 1; suite D 2; suite C 2
echo "=== done $(state)"
