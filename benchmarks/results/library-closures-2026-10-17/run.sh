#!/bin/zsh
# Task 137: the program's libraries restored from the shared table module
# (`shared`) and from a module instance of their own (`own`, the harness's
# page libraries imported with a query), in turn: the canonical suite under
# the tier, two rounds each, then run_tier.js's four sets, two rounds each.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
for round in 1 2; do for v in shared own; do
  echo "=== $v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $SP/t116/$v && node benchmarks/compare_r7rs.js --columns sjs-tier --profile full \
    --out $SP/t116/$v-$round.jsonl > $SP/t116/$v-$round.log 2>&1); echo "    exit $?"
done; done
for round in 1 2; do for v in shared own; do
  echo "=== sets-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $SP/t116/$v && node benchmarks/run_tier.js --set all --json > $SP/t116/sets-$v-$round.json 2>/dev/null); echo "    exit $?"
done; done
echo "=== done $(date +%H:%M:%S)"
