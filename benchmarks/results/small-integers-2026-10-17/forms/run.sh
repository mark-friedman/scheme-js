#!/bin/zsh
# Task 124: three versions -- before (`base`), the 32-bit test then the
# general one (`v1`), the 32-bit test then the runtime's operation (`v2`, the
# working tree) -- in turn, two rounds each: the float and small-integer
# programs and two that read slower, under the tier and built ahead of time;
# then run_tier.js's sets; then run_codegen.js's arithmetic group.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
typeset -A DIRS
DIRS=(base $SP/t124/base v1 $SP/t124/v1 v2 /Users/mark/code/scheme-js-4)
ONLY=fib,ack,sum,primes,nqueens,puzzle,fibfp,sumfp,mbrot,mbrotZ,fft,simplex,pnpoly,ray,nucleic,array1,triangl,parsing
for round in 1 2; do
  for v in base v1 v2; do
    echo "=== $v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
    (cd $DIRS[$v] && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full --only $ONLY \
      --out $SP/t124/three/$v-$round.jsonl > $SP/t124/three/$v-$round.log 2>&1); echo "    exit $?"
  done
done
for round in 1 2; do
  for v in base v1 v2; do
    echo "=== sets-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
    (cd $DIRS[$v] && node benchmarks/run_tier.js --set all --json > $SP/t124/three/sets-$v-$round.json 2>/dev/null); echo "    exit $?"
  done
done
for v in base v1 v2; do
  echo "=== codegen-$v $(date +%H:%M:%S)"
  (cd $DIRS[$v] && node benchmarks/run_codegen.js --only arithmetic --runs 9 > $SP/t124/three/codegen-$v.txt 2>&1); echo "    exit $?"
done
echo "=== done $(date +%H:%M:%S)"
