#!/bin/zsh
# The second pass, after `run.sh`'s comparison ran under a load of up to 10
# and gave each copy a count of its own:
#
#  - `equal.mjs`: the tier and built ahead of time, every program at the
#    same count in both copies, three rounds;
#  - `benchmarks/run_tier.js --set all` -- the canonical programs, the test
#    files, the corpus's tests and the page-shaped programs, each run as a page
#    runs it, expanding and compiling counted -- under each copy, A B B A,
#    since the expander and the lowering changed as well as `map`, which both
#    call throughout.
#
#   zsh run2.sh <out dir> <copy A> <copy B>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
OUT=${1:?}; A=${2:?}; B=${3:?}
mkdir -p $OUT; OUT=${OUT:A}
HERE=${0:A:h}
typeset -A COPY; COPY=(A $A B $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
echo "=== equal $(state)"
node $HERE/equal.mjs $OUT/equal.jsonl A=$A B=$B 3 2
echo "    exit $? $(date +%H:%M:%S)"
n=0
for c in A B B A; do
  n=$((n + 1))
  echo "=== tier $c-$n $(state)"
  (cd ${COPY[$c]} && node benchmarks/run_tier.js --set all --json > $OUT/tier-$c-$n.json 2> $OUT/tier-$c-$n.log)
  echo "    exit $? $(date +%H:%M:%S)"
done
echo "=== done $(state)"
