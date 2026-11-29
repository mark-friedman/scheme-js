#!/bin/zsh
# Task 160's second and third changes timed on V8 (Node), each against the
# tree just before it, in one run of three copies:
#
#   A  the tree after the fallback entry, before both;
#   B  `vector-ref` inline, each site reading the array itself, rather than
#      a runtime helper every site shares;
#   C  `+`, `-` and `*` of more than two operands folded inline two at a
#      time, rather than the variadic primitive called.
#
# A runs the same `benchmarks/run_codegen.js` as B and C, copied into it, so
# that the groups compare row for row.
#
# Each copy has its own prebuilt tables and its own `sjscompiler`. Each
# measurement in turns, A B C C B A, so that drift falls on each copy alike:
#
#   - programs run once as a page runs them, the tier attached, compiling
#     counted, and interpreted (`benchmarks/run_tier.js --set all`, best of
#     three);
#   - every code-generation group, in both tiers (`benchmarks/run_codegen.js`);
#   - the canonical suite under the tier, compiled up front in the process --
#     the configuration the task is about -- and built ahead of time, profile
#     full.
#
#   zsh run.sh <A copy> <B copy> <C copy> <out dir> [measure ...]
#
# The measures are `tier`, `codegen` and `suite`, all three by default. Each
# copy is a clone at its commit, the corpus's and the references' downloads
# linked into it from the checkout: `run_tier.js` reads the corpus, and the
# suite's records name the copy's commit. It waits for the machine to be quiet
# (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} C=${3:?} OUT=${4:?}
# Absolute, since each measure runs from inside its copy.
OUT=${OUT:A}
shift 4
MEASURES=("$@")
(( $#MEASURES )) || MEASURES=(tier codegen suite)
typeset -A COPY
COPY=(A $A B $B C $C)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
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
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for m in $MEASURES; do $m A 1; $m B 1; $m C 1; $m C 2; $m B 2; $m A 2; done
echo "=== done $(state)"
