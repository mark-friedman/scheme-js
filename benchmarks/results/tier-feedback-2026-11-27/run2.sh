#!/bin/zsh
# Task 154, again with the tree before 137 beside them and more passes, since
# `quicksort` and `lattice` under the tier take one of two times by the pass:
#
#   A  commit a5f3869, before 137;
#   C  commit a94d0cd, the compiler sharing the process's libraries;
#   D  the same, the compiler not sharing.
#
# Three passes of each, in the turns A C D D C A A C D, under the tier, profile
# full, of the two programs and `destruc`, which moved by 137 and is one time.
#
#   zsh run2.sh <A copy> <C copy> <D copy> <out dir>
A=${1:?} C=${2:?} D=${3:?} OUT=${4:?}
typeset -A COPY
COPY=(A $A C $C D $D)
typeset -A PASS
PASS=(A 0 C 0 D 0)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
suite() {
  PASS[$1]=$(( PASS[$1] + 1 ))
  local name=$1-$(( PASS[$1] + 2 ))
  echo "=== suite $name $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier --profile full \
    --only quicksort,lattice,destruc --out $OUT/$name.jsonl > $OUT/$name.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for turn in A C D D C A A C D; do suite $turn; done
echo "=== done $(state)"
