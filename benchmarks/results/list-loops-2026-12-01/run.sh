#!/bin/zsh
# Lists built in loops, timed against the tree before:
#
#   A  the tree before (`031e20f`): `map`, `for-each` over several lists,
#      `list-copy` and `make-list` (src/core/scheme/list.scm) built and walked
#      their lists by recursions that are not tail calls, and so did the
#      expander's `expand-each`, `quasi` and `list-items`, `syntax-rules`'
#      `pair-count`, and the lowering's `lower-each` and `lower-sequence`;
#   B  each a loop that gathers its results reversed and reverses them once.
#
# Timed, in every configuration of ours but compiled up front on V8 (Node) --
# nothing compiled, the program interpreted, under the tier and built ahead
# of time -- on the programs of the suite that call `map` and `for-each` most,
# that expand and compile the most code, and `fib` and `tak`, which call
# none of them. `sjscompiler` is the compiler's own passes, regenerated from
# them, so its program and input differ between the two.
#
# Each copy in turn, then in reverse -- A B B A -- and then `micro.scm`, built
# ahead of time by each copy, and `expand.scm`, run by each copy's command
# line, A B B A.
#
#   zsh run.sh <out dir> A=<copy> B=<copy>
#
# Each copy is a clone at its commit, B with the change committed in it
# alone, the corpus's and the references' downloads and node_modules linked
# into it from the checkout. It waits for the machine to be quiet (a
# five-minute load under 2.5) first.
OUT=${1:?}
shift
mkdir -p $OUT; OUT=${OUT:A}
HERE=${0:A:h}
typeset -A COPY
NAMES=()
for arg in "$@"; do NAMES+=(${arg%%=*}); COPY[${arg%%=*}]=${arg#*=}; done
(( $#NAMES >= 2 )) || { echo "two copies at least" >&2; exit 2; }
PROGRAMS=${PROGRAMS:-deriv,peval,lattice,matrix,dynamic,sjscompiler,compiler,conform,mazefun,nboyer,sboyer,earley,browse,scheme,slatex,graphs,fib,tak}
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
v8() {
  echo "=== v8 $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-pure,sjs-interp,sjs-tier,sjs-ahead \
    --profile full --only $PROGRAMS --out $OUT/v8-$1-$2.jsonl > $OUT/v8-$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
micro() {
  echo "=== micro $1-$2 $(state)"
  (cd ${COPY[$1]} && node repl.js --build $HERE/micro.scm -o $OUT/micro-$1.mjs > /dev/null 2>&1 \
    && node $OUT/micro-$1.mjs > $OUT/micro-$1-$2.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
expand() {
  echo "=== expand $1-$2 $(state)"
  (cd ${COPY[$1]} && node repl.js $HERE/expand.scm > $OUT/expand-$1-$2.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
for n in $NAMES; do v8 $n 1; done
for n in ${(Oa)NAMES}; do v8 $n 2; done
for n in $NAMES; do micro $n 1; done
for n in ${(Oa)NAMES}; do micro $n 2; done
for n in $NAMES; do expand $n 1; done
for n in ${(Oa)NAMES}; do expand $n 2; done
echo "=== done $(state)"
