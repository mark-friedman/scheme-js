#!/bin/zsh
# Task 146 on SpiderMonkey's shell, which Firefox follows (0.94-1.08 of its
# time for compiled code, `browsers-2026-11-25.md`): the programs that fail
# there at the current budget, `cpstak` and `maze`, and those whose time moved
# on V8 when the budget shrank, under the tier and built ahead of time at each
# size.
#
#   zsh run_sm.sh <copy of the tree> <out dir> [run ...]
#
# A run is a size, or a size and a pass, `16384-2`, written to `sm-<run>`; by
# default 65536, 4096, 16384 and 1024, once each.
#
# The shells have no environment, so each size is written into the copy's
# `compiledStack` in `unwind.js`, and put back to 65,536 at the end; the build
# made ahead of time is made afresh by each comparison, from that source.
set -e
COPY=$1
OUT=$2
UNWIND=$COPY/src/core/interpreter/unwind.js
PROGRAMS=cpstak,maze,ack,divrec,dynamic,primes,compiler,sjscompiler,peval,earley
budget() {
  sed -i '' -E "s/^export const compiledStack = \{ room: [A-Z0-9]+, limit: [A-Z0-9]+,/export const compiledStack = { room: $1, limit: $1,/" $UNWIND
  grep -q "^export const compiledStack = { room: $1, limit: $1," $UNWIND
}
RUNS=(${@:3})
(( ${#RUNS} )) || RUNS=(65536 4096 16384 1024)
for run in $RUNS; do
  size=${run%%-*}
  budget $size
  echo "=== sm-$run $(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"
  (cd $COPY && node benchmarks/compare_r7rs.js --columns sjs-tier-sm,sjs-ahead-sm --only $PROGRAMS \
    --profile full --out $OUT/sm-$run.jsonl > $OUT/sm-$run.log 2>&1) || echo "    exit $?"
  echo "    done $(date +%H:%M:%S)"
done
budget 65536
