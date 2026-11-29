#!/bin/zsh
# The fold's test widened to inexact integers' boxes, timed on V8 (Node)
# against the tree before it, in one run of two copies:
#
#   C  `+`, `-` and `*` of more than two operands folded while every operand
#      is a JavaScript number, the primitive called otherwise;
#   D  folded while every operand is a JavaScript number or a box.
#
# The change can move only a program that meets a box among such operands,
# so the suite runs the programs that sum or multiply inexact reals, and those
# with the most sums of three or more in their source, rather than all of
# them. Each measurement in turns, C D D C:
#
#   - every code-generation group, in both tiers (`benchmarks/run_codegen.js`);
#   - those programs under the tier, compiled up front in the process and
#     built ahead of time, profile full.
#
#   zsh run_boxes.sh <C copy> <D copy> <out dir> [measure ...]
#
# The measures are `codegen` and `suite`, both by default. Each copy is a
# clone at its commit, as for `run.sh`. It waits for the machine to be quiet
# (a five-minute load under 2.5) first.
C=${1:?} D=${2:?} OUT=${3:?}
mkdir -p $OUT; OUT=${OUT:A}
shift 3
MEASURES=("$@")
(( $#MEASURES )) || MEASURES=(codegen suite)
typeset -A COPY
COPY=(C $C D $D)
PROGRAMS=fibfp,sumfp,mbrot,mbrotZ,fft,simplex,pnpoly,ray,nucleic,chudnovsky,pi,compiler,maze,peval,slatex,earley,quicksort,puzzle
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
codegen() {
  echo "=== codegen $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_codegen.js --json > $OUT/codegen-$1-$2.json 2> $OUT/codegen-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-upfront,sjs-ahead --profile full \
    --only $PROGRAMS --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for m in $MEASURES; do $m C 1; $m D 1; $m D 2; $m C 2; done
echo "=== done $(state)"
