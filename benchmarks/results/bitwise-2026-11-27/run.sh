#!/bin/zsh
# Task 152, SRFI 151 on exact integers held as numbers without `BigInt`, timed
# against the tree before it, side by side, on V8 (Node):
#
#   A  commit 1273088, before it;
#   B  commit 554d9c6, with it (its first form, commit 30f3491, timed in
#      first-form/).
#
# Each copy has its prebuilt tables and its `sjscompiler` program made from its
# own compiler, and the same `benchmarks/run_codegen.js`, whose group
# `bitwise` is new with the task. Four measurements, each in turns, A B B A,
# so that drift falls on each copy alike:
#
#   - programs run once as a page runs them, the tier attached, compiling
#     counted (`benchmarks/run_tier.js --set all --no-plain`, best of three):
#     the compiler's liveness keeps its sets of locals as integers operated on
#     by SRFI 151, so the tier's compiling is where the task shows;
#   - the code-generation group `bitwise`, the operations themselves;
#   - the build steps that compile every shipped library and the compiler
#     (`scripts/generate_compiled_libraries.scm`, `generate_compiled_compiler.scm`),
#     each run once and timed, rewriting the copy's tables as they were;
#   - `sjscompiler`, the one canonical program that imports SRFI 151, under
#     the tier and built ahead of time.
#
#   zsh run.sh <A copy> <B copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(A $A B $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --no-plain --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
codegen() {
  echo "=== codegen $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_codegen.js --only bitwise) > $OUT/codegen-$1-$2.txt 2>&1
}
builds() {
  echo "=== builds $1-$2 $(state)"
  for step in generate_compiled_libraries generate_compiled_compiler; do
    local start=$(perl -MTime::HiRes=time -e 'printf "%.3f", time')
    (cd ${COPY[$1]} && node repl.js -I scripts/lib scripts/$step.scm > /dev/null 2>&1)
    local code=$?
    local end=$(perl -MTime::HiRes=time -e 'printf "%.3f", time')
    echo "$step $code $(echo "$end - $start" | bc)" >> $OUT/builds-$1-$2.txt
  done
}
program() {
  echo "=== sjscompiler $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --only sjscompiler --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
tier A 1; tier B 1; tier B 2; tier A 2
codegen A 1; codegen B 1; codegen B 2; codegen A 2
builds A 1; builds B 1; builds B 2; builds A 2
program A 1; program B 1; program B 2; program A 2
echo "=== done $(state)"
