#!/bin/zsh
# Task 124, with a safe exact integer constant asked nothing in the general
# test: run_tier.js's sets, three rounds each, then the float and
# small-integer programs, two rounds each, before and after alternating.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
typeset -A DIRS
DIRS=(base $SP/t124/base new /Users/mark/code/scheme-js-4)
ONLY=fib,ack,sum,primes,nqueens,puzzle,fibfp,sumfp,mbrot,mbrotZ,fft,simplex,pnpoly,ray,nucleic,array1,triangl,parsing
for round in 1 2 3; do for v in base new; do
  echo "=== sets-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $DIRS[$v] && node benchmarks/run_tier.js --set all --json > $SP/t124/fold/sets-$v-$round.json 2>/dev/null); echo "    exit $?"
done; done
for round in 1 2; do for v in base new; do
  echo "=== $v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $DIRS[$v] && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full --only $ONLY \
    --out $SP/t124/fold/$v-$round.jsonl > $SP/t124/fold/$v-$round.log 2>&1); echo "    exit $?"
done; done
echo "=== done $(date +%H:%M:%S)"
