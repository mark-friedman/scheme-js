#!/bin/zsh
# Task 123: the fifteen programs run as the CLI runs a program -- closed, its imports first, the
# harness's definitions inside it, as for an ahead build -- by `node repl.js`, the tier on, in a copy
# at 2866269 and in the working tree, alternately, three runs each at the tier's calibrated counts.
SP=${1:?a scratch directory holding base/, a copy at the commit before, its tables rebuilt}
AFTER=${2:?the working tree}
typeset -A COUNT
COUNT=(fib 579 tak 2233 ack 589 deriv 1050510 sum 35918 nqueens 401 puzzle 105 fibfp 361 sumfp 1030 ray 4 maze 1495 earley 102 nboyer 5 sjscompiler 8 array1 586)
cd $AFTER
for p in ${(k)COUNT}; do
  node --input-type=module -e "
import { assembleAhead } from './benchmarks/lib/r7rs_protocol.js';
import { selectBenchmarks } from './benchmarks/r7rs/manifest.js';
import fs from 'fs';
const b = selectBenchmarks('full').find(x => x.name === '$p');
fs.writeFileSync('$SP/cli/$p.scm', assembleAhead('$p', b.params ?? null, 1, 'scheme-js', undefined, { countFromEnvironment: true }));"
done
cd $AFTER/benchmarks/r7rs
for p in ${(k)COUNT}; do
  before=(); after=()
  for i in 1 2 3; do
    before+=$(R7RS_COUNT=$COUNT[$p] node $SP/base/repl.js $SP/cli/$p.scm 2>&1 | grep CSVLINE | cut -d, -f3)
    after+=$(R7RS_COUNT=$COUNT[$p] node $AFTER/repl.js $SP/cli/$p.scm 2>&1 | grep CSVLINE | cut -d, -f3)
  done
  echo "$p count $COUNT[$p] before ${before[*]} after ${after[*]}"
done
