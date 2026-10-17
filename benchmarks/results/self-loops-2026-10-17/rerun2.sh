#!/bin/zsh
# Task 133, the check as it ships (the identity first, then the raw entry):
# one round of the suite after, under the tier and built ahead of time, beside
# the two before; then run_tier.js's four sets, before and after, alternating.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
NEW=/Users/mark/code/scheme-js-4
BASE=$SP/t133/base
echo "=== new-3 $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
(cd $NEW && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
  --out $SP/t133/new-3.jsonl > $SP/t133/new-3.log 2>&1); echo "    exit $?"
for round in 1 2; do
  for side in base new; do
    dir=$([ $side = base ] && echo $BASE || echo $NEW)
    echo "=== tier-$side-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
    (cd $dir && node benchmarks/run_tier.js --set all --json > $SP/t133/tier-$side-$round.json 2> $SP/t133/tier-$side-$round.err)
    echo "    exit $?"
  done
done
echo "=== done $(date +%H:%M:%S)"
