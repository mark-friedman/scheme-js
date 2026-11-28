#!/bin/zsh
# Task 150's gaps measured again: since task 147 measured them (2026-11-25),
# 141, 142, 148, 149 and 88 changed the code each is in. The eight programs of
# the three gaps -- floats (`sumfp`, `fibfp`) and the loop with slow paths
# (`sum`) in Safari, the allocating programs (`graphs`, `lattice`, `deriv`,
# `maze`, `cpstak`) in Firefox -- built ahead of time and as plain JavaScript,
# on V8 (Node), SpiderMonkey and JavaScriptCore's shells, and in Chrome,
# Firefox and Safari, profile full, at commit ffe3953.
#
#   zsh run.sh <out dir>
#
# Run from the repository's root. It waits for the machine to be quiet (a
# five-minute load under 2.5) first.
OUT=${1:?}
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
node benchmarks/compare_r7rs.js \
  --columns sjs-ahead-node,sjs-ahead-sm,sjs-ahead-jsc,sjs-ahead-chrome,sjs-ahead-firefox,sjs-ahead-safari,plain-js-node,plain-js-sm,plain-js-jsc,plain-js-chrome,plain-js-firefox,plain-js-safari \
  --only sumfp,fibfp,sum,graphs,lattice,deriv,maze,cpstak --profile full \
  --out $OUT/gaps.jsonl --markdown $OUT/gaps.md
echo "=== exit $? $(state)"
