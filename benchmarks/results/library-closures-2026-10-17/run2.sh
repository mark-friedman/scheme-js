#!/bin/zsh
# Task 137: the program's libraries from a module instance of their own
# (`own`), and the compiler's too (`all`), in turn: run_tier.js's four sets,
# two rounds each, and fib's start-up through the worker.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
for round in 1 2; do for v in shared own all; do
  echo "=== sets-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $SP/t116/$v && node benchmarks/run_tier.js --set all --json > $SP/t116/sets2-$v-$round.json 2>/dev/null); echo "    exit $?"
done; done
echo "=== done $(date +%H:%M:%S)"
