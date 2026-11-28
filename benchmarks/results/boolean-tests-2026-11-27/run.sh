#!/bin/zsh
# Task 150's second change: an if in the copy of a loop testing an inlined
# comparison's value as it is, rather than against `false`, which
# JavaScriptCore did not fuse with the comparison --
# timed against the tree before it, side by side:
#
#   A  commit 2d6137d, before it;
#   B  commit 269e2bb, with it.
#
# In turns, A B B A, the suite's fixnum and flonum classes, built ahead of time on
# V8 (Node), JavaScriptCore's shell and Safari, and under the tier on V8,
# profile full (`*.jsonl`).
#
#   zsh run.sh <A copy> <B copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(A $A B $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead,sjs-ahead-jsc,sjs-ahead-safari --profile full \
    --only sum,primes,nqueens,puzzle,fibfp,sumfp,mbrot,mbrotZ,fft,simplex,pnpoly --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
suite A 1; suite B 1; suite B 2; suite A 2
echo "=== done $(state)"
