#!/bin/zsh
SP=/private/tmp/claude-501/-Users-mark-code-scheme-js-4/b7ef4476-c006-43e7-9b29-19b5d6c73867/scratchpad
typeset -A DIRS COUNTS
DIRS=(base $SP/t124/base v1 $SP/t124/v1 v3 /Users/mark/code/scheme-js-4)
COUNTS=(triangl 8 sum 80000 nqueens 700 array1 1200 fib 750 fft 110 ray 5)
for p in ${(k)COUNTS}; do node $SP/t133/assemble.mjs $p $COUNTS[$p] $SP/t124/v3test/$p.scm; done
for v in base v1 v3; do for p in ${(k)COUNTS}; do
  (cd $DIRS[$v] && node repl.js --build $SP/t124/v3test/$p.scm -o $SP/t124/v3test/$p-$v.mjs > /dev/null 2>&1) || echo "build failed $p $v"
done; done
for round in 1 2 3; do for p in ${(k)COUNTS}; do for v in base v1 v3; do
  t=$(node $SP/t124/v3test/$p-$v.mjs | grep -o "Elapsed time: [0-9.]*" | cut -d' ' -f3)
  echo "$p $v $t"
done; done; done
