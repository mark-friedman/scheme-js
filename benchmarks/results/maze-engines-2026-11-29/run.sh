#!/bin/zsh
# Task 161's change timed on V8 (Node) against the tree before it, in one run
# of two copies:
#
#   A  the tree after task 160;
#   B  `exact-integer?` inline, and a quotient the division truncated rather
#      than computed with `%`, inline and in the primitive;
#   C  B, with a quotient of two 32-bit integers truncated by `| 0` inline.
#
# Each measurement in turns, A B B A:
#
#   - every code-generation group, in both tiers (`benchmarks/run_codegen.js`);
#   - the canonical suite under the tier, compiled up front in the process and
#     built ahead of time, profile full.
#
#   [NAMES="B C"] zsh run.sh <first copy> <second copy> <out dir> [measure ...]
#
# The copies are named A and B in the records' files, or as NAMES says.
# The measures are `codegen` and `suite`, both by default. Each copy is a
# clone at its commit, the corpus's and the references' downloads linked into
# it from the checkout. It waits for the machine to be quiet (a five-minute
# load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?}
mkdir -p $OUT; OUT=${OUT:A}
shift 3
MEASURES=("$@")
(( $#MEASURES )) || MEASURES=(codegen suite)
NAMES=(${=NAMES:-A B})
typeset -A COPY
COPY=($NAMES[1] $A $NAMES[2] $B)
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
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
X=$NAMES[1] Y=$NAMES[2]
for m in $MEASURES; do $m $X 1; $m $Y 1; $m $Y 2; $m $X 2; done
echo "=== done $(state)"
