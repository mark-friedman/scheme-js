#!/bin/zsh
# The largest stack budget, in slots, at which a build of a program runs on an
# engine: a binary search between 1,024 and 262,144, to within 256, on copies
# of the build with its budget set. A program that runs at 262,144 never fills
# the engine's stack, whatever its budget.
#
#   zsh limit.sh <build.js> <program> [sm|jsc|node] [count]
HERE=${0:A:h}
build=${1:?}; prog=${2:?}; engine=${3:-sm}; count=${4:-1}
copy=${build%.js}.limit-$engine.js
at() {
  # A build before task 170 holds the budget as a literal; one after measures it.
  sed -e "s/room: 65536, limit: 65536/room: $1, limit: $1/" \
      -e "s/^compiledStack.room = compiledStack.limit = stackBudget();/compiledStack.room = compiledStack.limit = $1;/" \
      $build > $copy
  [[ "$(node $HERE/ahead.mjs run $copy $prog $count $engine 2>&1)" == *"Elapsed time"* ]]
}
lo=1024; hi=262144
if at $hi; then echo "$prog $engine: never fills the stack (runs at $hi)"; exit 0; fi
while (( hi - lo > 256 )); do
  mid=$(( (lo + hi) / 2 ))
  if at $mid; then lo=$mid; else hi=$mid; fi
done
echo "$prog $engine: runs at $lo, fails at $hi"
