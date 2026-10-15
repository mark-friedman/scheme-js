#!/bin/zsh
# Task 126: the fifteen programs of the closed world's ceiling, before (a copy at the commit before,
# its tables rebuilt) and after (the working tree), built ahead of time and compiled up front, the
# two interleaved.
#
#   run.sh <copy-before> <working-tree> <out-dir>
BEFORE=${1:?a copy at the commit before}
AFTER=${2:?the working tree}
OUT=${3:?output directory}
PROGRAMS=fib,tak,ack,sum,nqueens,puzzle,fibfp,sumfp,ray,deriv,earley,nboyer,maze,array1,sjscompiler
run() {
  local name=$1 dir=$2
  echo "=== $name $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $dir && node benchmarks/compare_r7rs.js --columns sjs-ahead,sjs-upfront --profile full --only $PROGRAMS \
    --out $OUT/$name.jsonl > $OUT/$name.log 2>&1)
  echo "    exit $?"
}
run base-1 $BEFORE
run new-1 $AFTER
run base-2 $BEFORE
run new-2 $AFTER
