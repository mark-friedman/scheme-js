#!/bin/zsh
# Task 170 timed against the tree before it:
#
#   A  the tree before 170 (`4082cdf`): compiled frames given 65,536 slots of
#      the JavaScript stack on every engine;
#   B  170: given three quarters of what the engine's stack holds, measured as
#      the runtime loads, and at most 65,536.
#
# Only a program whose compiled frames go deeper than B's budget can move, so
# only the programs that recurse deepest are timed, and those 146 found moving
# with the budget (`benchmarks/results/stack-budget-2026-11-25/`):
#
#   v8       under the tier, compiled up front in the process and built ahead
#            of time, on V8 (Node), where B's budget is 64,422;
#   sm       under the tier and built ahead of time on SpiderMonkey's shell,
#            where it is 42,017.
#
# JavaScriptCore's shell is not timed: its stack holds more than enough, so
# B's budget there is 65,536, as A's.
#
# Each in turns, the copies in order and then in reverse -- A B B A.
#
#   zsh run.sh <out dir> A=<copy> B=<copy> [measure ...]
#
# Each copy is a clone at its commit, the corpus's and the references'
# downloads and node_modules linked into it from the checkout. It waits for
# the machine to be quiet (a five-minute load under 2.5) first.
OUT=${1:?}
shift
mkdir -p $OUT; OUT=${OUT:A}
typeset -A COPY
NAMES=()
MEASURES=()
for arg in "$@"; do
  if [[ $arg == *=* ]]; then
    NAMES+=(${arg%%=*}); COPY[${arg%%=*}]=${arg#*=}
  else
    MEASURES+=($arg)
  fi
done
(( $#NAMES >= 2 )) || { echo "two copies at least" >&2; exit 2; }
(( $#MEASURES )) || MEASURES=(v8 sm)
# PROGRAMS, if set, names others: the programs measured again, quiet, in run-again/.
PROGRAMS=${PROGRAMS:-cpstak,equal,dynamic,ack,divrec,primes,compiler,sjscompiler,earley,peval,maze}
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
v8() {
  echo "=== v8 $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-upfront,sjs-ahead --profile full \
    --only $PROGRAMS --out $OUT/v8-$1-$2.jsonl > $OUT/v8-$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
sm() {
  echo "=== sm $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier-sm,sjs-ahead-sm --profile full \
    --only $PROGRAMS --out $OUT/sm-$1-$2.jsonl > $OUT/sm-$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for m in $MEASURES; do
  for n in $NAMES; do $m $n 1; done
  for n in ${(Oa)NAMES}; do $m $n 2; done
done
echo "=== done $(state)"
