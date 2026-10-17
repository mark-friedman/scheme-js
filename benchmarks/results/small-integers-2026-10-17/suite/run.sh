#!/bin/zsh
# Task 124: the canonical suite before (a copy at the last commit) and after
# (the working tree), under the tier and built ahead of time, alternating, two
# rounds each; interpreted, one round each; then run_tier.js's four sets, two
# rounds each, alternating. Run under `caffeinate -dis`, on mains power.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
NEW=/Users/mark/code/scheme-js-4
BASE=$SP/t124/base
run() {
  local name=$1 dir=$2 columns=$3
  echo "=== $name $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $dir && node benchmarks/compare_r7rs.js --columns $columns --profile full \
    --out $SP/t124/final/$name.jsonl > $SP/t124/$name.log 2>&1)
  echo "    exit $?"
}
run base-1 $BASE sjs-tier,sjs-ahead
run new-1 $NEW sjs-tier,sjs-ahead
run base-2 $BASE sjs-tier,sjs-ahead
run new-2 $NEW sjs-tier,sjs-ahead
run base-i $BASE sjs-interp
run new-i $NEW sjs-interp
for round in 1 2; do
  for side in base new; do
    dir=$([ $side = base ] && echo $BASE || echo $NEW)
    echo "=== sets-$side-$round $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
    (cd $dir && node benchmarks/run_tier.js --set all --json > $SP/t124/final/sets-$side-$round.json 2> $SP/t124/final/sets-$side-$round.err)
    echo "    exit $?"
  done
done
echo "=== done $(date +%H:%M:%S)"
