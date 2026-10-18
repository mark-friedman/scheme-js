#!/bin/zsh
# Task 135, before (head, f52e80f) and after (new: SavedFrame and FrameLink
# classes, frames made by the units' constructors, resumed without a copy):
# the suite under the tier and up front, two rounds, the trees taking turns;
# the continuation class and puzzle built ahead of time, two rounds; then
# run_tier.js's sets, two rounds.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
R=$SP/t135r
for round in 1 2; do for v in head new; do
  echo "=== suite-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $R/$v && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-upfront --profile full \
    --out $R/suite-$v-$round.jsonl > $R/suite-$v-$round.log 2>&1); echo "    exit $?"
done; done
for round in 1 2; do for v in head new; do
  echo "=== ahead-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $R/$v && node benchmarks/compare_r7rs.js --columns sjs-ahead --profile full --only ctak,fibc,dynamic,puzzle \
    --out $R/ahead-$v-$round.jsonl > $R/ahead-$v-$round.log 2>&1); echo "    exit $?"
done; done
for round in 1 2; do for v in head new; do
  echo "=== sets-$v-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $R/$v && node benchmarks/run_tier.js --set all --json > $R/sets-$v-$round.json 2>$R/sets-$v-$round.err); echo "    exit $?"
done; done
echo "=== done $(date +%H:%M:%S)"
