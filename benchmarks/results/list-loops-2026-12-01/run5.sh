#!/bin/zsh
# Task 176: `reverse` a JavaScript primitive, which `map` and its helpers for
# three or more lists call, in copy D (this tree: 173, 175 and that change,
# `list-copy` with its own loop); C is 175 as run4.sh timed it, A the tree
# before 173.
#
#  - `micro.scm`, built ahead of time by each copy, A C D D C A;
#  - `equal.mjs` under all three copies, every column of ours but compiled
#    up front, on the programs whose time `map` moved and `sjscompiler`, with
#    `fib` the control, three rounds;
#  - `benchmarks/run_tier.js --set all` under C and D, C D D C, since the
#    expander and the compiler call `reverse` throughout.
#
#   zsh run5.sh <out dir> <copy A> <copy C> <copy D>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
OUT=${1:?}; A=${2:?}; C=${3:?}; D=${4:?}
mkdir -p $OUT; OUT=${OUT:A}
HERE=${0:A:h}
typeset -A COPY; COPY=(A $A C $C D $D)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
n=0
for c in A C D D C A; do
  n=$((n + 1))
  echo "=== micro $c-$n $(state)"
  (cd ${COPY[$c]} && node repl.js --build $HERE/micro.scm -o $OUT/micro-$c.mjs > /dev/null 2>&1 \
    && node $OUT/micro-$c.mjs > $OUT/micro-$c-$n.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
done
rm -f $OUT/micro-?.mjs $OUT/micro-?.mjs.map
echo "=== equal $(state)"
EQUAL_COLUMNS=sjs-pure,sjs-interp,sjs-tier,sjs-ahead PROGRAMS=deriv,peval,lattice,matrix,dynamic,sjscompiler,fib \
  node $HERE/equal.mjs $OUT/equal.jsonl A=$A C=$C D=$D 3 2
echo "    exit $? $(date +%H:%M:%S)"
rm -rf $OUT/built-A $OUT/built-C $OUT/built-D
n=0
for c in C D D C; do
  n=$((n + 1))
  echo "=== tier $c-$n $(state)"
  (cd ${COPY[$c]} && node benchmarks/run_tier.js --set all --json > $OUT/tier-$c-$n.json 2> $OUT/tier-$c-$n.log)
  echo "    exit $? $(date +%H:%M:%S)"
done
echo "=== done $(state)"
