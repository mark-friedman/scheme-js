#!/bin/zsh
# triangl timed in one mode, in turns, in order and then in reverse, by the
# harness's worker in each copy named: name=dir, or name=dir:rewrites.json to
# rewrite the generated code before V8 compiles it (the copy's host.js patched
# to apply XFORM, README.md). Prints each run's seconds and the load.
#
#   zsh turns.sh <mode> <rounds> <count> name=dir[:rewrites.json] ...
MODE=$1; ROUNDS=$2; COUNT=$3; shift 3
typeset -A DIR XF; NAMES=()
for a in "$@"; do n=${a%%=*}; rest=${a#*=}; NAMES+=($n); DIR[$n]=${rest%%:*}; [[ $rest == *:* ]] && XF[$n]=${rest#*:} || XF[$n]=""; done
REQ="{\"name\":\"triangl\",\"params\":null,\"count\":$COUNT,\"mode\":\"$MODE\"}"
for r in $(seq $ROUNDS); do
  for n in $NAMES ${(Oa)NAMES}; do
    if [[ -n ${XF[$n]} ]]; then out=$(cd ${DIR[$n]} && XFORM="$(cat ${XF[$n]})" node benchmarks/lib/r7rs_worker.js "$REQ" 2>&1 | tail -1)
    else out=$(cd ${DIR[$n]} && node benchmarks/lib/r7rs_worker.js "$REQ" 2>&1 | tail -1); fi
    echo "$r $n $(echo $out | grep -o '"seconds":[0-9.]*\|"error":"[^"]*' | head -1 | cut -c1-80) $(sysctl -n vm.loadavg)"
  done
done
