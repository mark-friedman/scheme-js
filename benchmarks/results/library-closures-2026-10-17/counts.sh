#!/bin/zsh
# Task 116: sjscompiler at equal counts, built ahead of time, compiled up
# front and under the tier, in the working tree: seconds a run at each count,
# three runs each, the configurations taking turns.
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
ROOT=/Users/mark/code/scheme-js-4
P=${1:-sjscompiler}
node $SP/t116/assemble-env.mjs $P $SP/t116/$P.scm
(cd $ROOT && node repl.js --build $SP/t116/$P.scm -o $SP/t116/$P.mjs > /dev/null 2>&1) || { echo build failed; exit 1; }
for count in 1 20 40 80; do for run in 1 2 3; do
  a=$(cd $ROOT/benchmarks/r7rs && R7RS_COUNT=$count node $SP/t116/$P.mjs | grep -o "Elapsed time: [0-9.]*" | cut -d' ' -f3)
  u=$(cd $ROOT && node benchmarks/lib/r7rs_worker.js "{\"name\":\"$P\",\"params\":null,\"count\":$count,\"mode\":\"upfront\"}" | node -e 'console.log(JSON.parse(require("fs").readFileSync(0,"utf8")).seconds)')
  t=$(cd $ROOT && node benchmarks/lib/r7rs_worker.js "{\"name\":\"$P\",\"params\":null,\"count\":$count,\"mode\":\"tier\"}" | node -e 'console.log(JSON.parse(require("fs").readFileSync(0,"utf8")).seconds)')
  echo "$count $run ahead $a upfront $u tier $t"
done; done
