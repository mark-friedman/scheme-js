#!/bin/zsh
# Task 175: `map`'s results reversed by an unchecked `reverse-onto` of
# list.scm's own, rather than by `reverse`, in copy C (B and that change).
#
#  - `micro.scm`, built ahead of time by each copy, A B C C B A;
#  - `equal.mjs` under all three copies, every column of ours but compiled
#    up front, on the programs whose time `map` moved and `sjscompiler`, with
#    `fib` the control, three rounds.
#
#   zsh run4.sh <out dir> <copy A> <copy B> <copy C>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
OUT=${1:?}; A=${2:?}; B=${3:?}; C=${4:?}
mkdir -p $OUT; OUT=${OUT:A}
HERE=${0:A:h}
typeset -A COPY; COPY=(A $A B $B C $C)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
n=0
for c in A B C C B A; do
  n=$((n + 1))
  echo "=== micro $c-$n $(state)"
  (cd ${COPY[$c]} && node repl.js --build $HERE/micro.scm -o $OUT/micro-$c.mjs > /dev/null 2>&1 \
    && node $OUT/micro-$c.mjs > $OUT/micro-$c-$n.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
done
rm -f $OUT/micro-?.mjs $OUT/micro-?.mjs.map
echo "=== equal $(state)"
EQUAL_COLUMNS=sjs-pure,sjs-interp,sjs-tier,sjs-ahead PROGRAMS=deriv,peval,lattice,matrix,dynamic,sjscompiler,fib \
  node $HERE/equal.mjs $OUT/equal.jsonl A=$A B=$B C=$C 3 2
echo "    exit $? $(date +%H:%M:%S)"
rm -rf $OUT/built-A $OUT/built-B $OUT/built-C
echo "=== done $(state)"
