#!/bin/zsh
# Task 133, after the machine slept through the first run's last rounds: the
# second round after the change again, whole, then interpreted, before and
# after, one round each.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
run() {
  local name=$1 dir=$2 columns=$3
  echo "=== $name $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  (cd $dir && node benchmarks/compare_r7rs.js --columns $columns --profile full \
    --out $SP/t133/$name.jsonl > $SP/t133/$name.log 2>&1)
  echo "    exit $?"
}
run new-2 /Users/mark/code/scheme-js-4 sjs-tier,sjs-ahead
run base-i $SP/t133/base sjs-interp
run new-i /Users/mark/code/scheme-js-4 sjs-interp
echo "=== done $(date +%H:%M:%S)"
