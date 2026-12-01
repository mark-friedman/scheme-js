#!/bin/zsh
# A range of a changed string, timed against the tree before:
#
#   A  the tree before (`b5acf31`): `substring`, `string-copy` and the other
#      procedures taking a range of a string joined the whole of a changed
#      string to take it;
#   B  a range shorter than half the string joins its own characters alone
#      (`SchemeString.prototype.slice`, `src/core/primitives/string_class.js`).
#
# Only a program that changes a string can move. Of the suite, four do --
# `parsing`, `slatex`, `scheme` and `compiler` -- and they are timed in every
# configuration of ours on V8 (Node): nothing compiled, the program
# interpreted, under the tier, compiled up front and built ahead of time. The
# primitives are the same JavaScript on every engine.
#
# Each copy in turn, then in reverse -- A B B A.
#
#   zsh run.sh <out dir> A=<copy> B=<copy>
#
# Each copy is a clone at its commit, the corpus's and the references'
# downloads and node_modules linked into it from the checkout. It waits for
# the machine to be quiet (a five-minute load under 2.5) first.
OUT=${1:?}
shift
mkdir -p $OUT; OUT=${OUT:A}
typeset -A COPY
NAMES=()
for arg in "$@"; do NAMES+=(${arg%%=*}); COPY[${arg%%=*}]=${arg#*=}; done
(( $#NAMES >= 2 )) || { echo "two copies at least" >&2; exit 2; }
PROGRAMS=${PROGRAMS:-parsing,slatex,scheme,compiler}
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
v8() {
  echo "=== v8 $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-pure,sjs-interp,sjs-tier,sjs-upfront,sjs-ahead \
    --profile full --only $PROGRAMS --out $OUT/v8-$1-$2.jsonl > $OUT/v8-$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for n in $NAMES; do v8 $n 1; done
for n in ${(Oa)NAMES}; do v8 $n 2; done
echo "=== done $(state)"
