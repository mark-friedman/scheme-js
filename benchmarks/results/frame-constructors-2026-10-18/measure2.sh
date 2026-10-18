#!/bin/zsh
# Task 135, continued: run_tier.js's sets, two rounds, the trees taking turns
# (the corpus linked in); then run_codegen.js's captures and deep-recursion
# groups, three rounds.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
R=$SP/t135r
for round in 1 2; do for v in head new; do
  echo "=== sets-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $R/$v && node benchmarks/run_tier.js --set all --json > $R/sets-$v-$round.json 2>$R/sets-$v-$round.err); echo "    exit $?"
done; done
for round in 1 2 3; do for v in head new; do
  echo "=== codegen-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  for g in captures deep-recursion; do
    (cd $R/$v && node benchmarks/run_codegen.js --only $g >> $R/codegen-$v-$round.txt 2>&1); echo "    $g exit $?"
  done
done; done
echo "=== done $(date +%H:%M:%S)"
