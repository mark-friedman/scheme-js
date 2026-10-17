#!/bin/zsh
# Task 133: the canonical suite before (a copy at the last commit) and after
# (the working tree), under the tier and built ahead of time, alternating, two
# rounds each; then interpreted, one round each.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
run() {
  local name=$1 dir=$2 columns=$3
  echo "=== $name $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $dir && node benchmarks/compare_r7rs.js --columns $columns --profile full \
    --out $SP/t133/$name.jsonl > $SP/t133/$name.log 2>&1)
  echo "    exit $?"
}
run base-1 $SP/t133/base sjs-tier,sjs-ahead
run new-1 /Users/mark/code/scheme-js-4 sjs-tier,sjs-ahead
run base-2 $SP/t133/base sjs-tier,sjs-ahead
run new-2 /Users/mark/code/scheme-js-4 sjs-tier,sjs-ahead
run base-i $SP/t133/base sjs-interp
run new-i /Users/mark/code/scheme-js-4 sjs-interp
echo "=== done $(date +%H:%M:%S)"
