#!/bin/zsh
# Tasks 163 to 167 timed on V8 (Node), each against the tree before it, in
# two runs:
#
#   A  the tree after task 162;
#   B  a global assigned through an assigner made on its first assignment (163);
#   C  B, with `zero?`, `positive?`, `negative?`, `odd?` and `even?`
#      primitives, inline (164);
#   D  C, with an internal definition only placed loops refer to unboxed (165);
#   E  D, with the signs and parities inline for an inexact integer's box as
#      well (166);
#   F  E, with 163's assigner made by a function of the unit's (167).
#
# The first run timed A, B, C and D; the second, D, E and F. Each measurement in
# turns, the copies in order and then in reverse -- A B C D D C B A -- so that
# each copy is beside the one before it in both passes:
#
#   - every code-generation group, in both tiers (`benchmarks/run_codegen.js`);
#   - the canonical suite under the tier, compiled up front in the process and
#     built ahead of time, profile full.
#
#   zsh run.sh <out dir> <name>=<copy> ... [measure ...]
#
#   zsh run.sh run-1 A=<after 162> B=<163> C=<164> D=<165>
#   zsh run.sh run-2 D=<165> E=<166> F=<167>
#
# The measures are `codegen` and `suite`, both by default. Each copy is a
# clone at its commit, the corpus's and the references' downloads linked into
# it from the checkout, and `benchmarks/run_codegen.js` copied into it, as of
# `9b29b2a` for the first run and of task 166 (`3427dcb`) for the second, so
# that every copy in a run runs the same workloads, the groups for these tasks
# among them. It waits for the machine to be quiet (a five-minute load under
# 2.5) first.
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
(( $#MEASURES )) || MEASURES=(codegen suite)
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
for m in $MEASURES; do
  for n in $NAMES; do $m $n 1; done
  for n in ${(Oa)NAMES}; do $m $n 2; done
done
echo "=== done $(state)"
