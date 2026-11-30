#!/bin/zsh
# Task 169 timed against the tree before it:
#
#   A  the tree before 169 (`674285e`);
#   B  a unit's cells and assigners declared before its resolvers (169, `e44232c`).
#
# Each measurement in turns, the copies in order and then in reverse -- A B B A:
#
#   codegen  every code-generation group, in both tiers, on V8
#            (`benchmarks/run_codegen.js`);
#   suite    the canonical suite under the tier, compiled up front in the
#            process and built ahead of time, profile full, on V8 (Node);
#   engines  the suite under the tier and built ahead of time on SpiderMonkey
#            and JavaScriptCore, their shells as jsvu installs them.
#
#   zsh run.sh <out dir> A=<copy> B=<copy> [measure ...]
#
# The measures are all three by default. Each copy is a clone at its commit, the
# corpus's and the references' downloads and node_modules linked into it from
# the checkout; both have the same `run_codegen.js`, 169's. It waits for the
# machine to be quiet (a five-minute load under 2.5) first.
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
(( $#MEASURES )) || MEASURES=(codegen suite engines)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
codegen() {
  echo "=== codegen $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_codegen.js --json > $OUT/codegen-$1-$2.json 2> $OUT/codegen-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-upfront,sjs-ahead --profile full \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
engines() {
  echo "=== engines $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier-sm,sjs-ahead-sm,sjs-tier-jsc,sjs-ahead-jsc \
    --profile full --out $OUT/engines-$1-$2.jsonl > $OUT/engines-$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for m in $MEASURES; do
  for n in $NAMES; do $m $n 1; done
  for n in ${(Oa)NAMES}; do $m $n 2; done
done
echo "=== done $(state)"
