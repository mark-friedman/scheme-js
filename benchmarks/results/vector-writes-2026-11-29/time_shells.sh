#!/bin/zsh
# Times shell builds of a program on JavaScriptCore's and SpiderMonkey's shells,
# alternately.
#   zsh time_shells.sh <program> <count> <rounds> <dir>...
P=$1; COUNT=$2; ROUNDS=$3; shift 3
HOST=/Users/mark/code/scheme-js-4/benchmarks/lib/js_shell_host.js
J=$HOME/.jsvu/engines/javascriptcore
PRE=${TMPDIR:-/tmp}/pre-$$.js
print "globalThis.R7RS_COUNT = $COUNT;" > $PRE
for r in $(seq $ROUNDS); do
  for d in "$@"; do
    t=$(DYLD_FRAMEWORK_PATH=$J DYLD_LIBRARY_PATH=$J $J/javascriptcore $PRE $HOST $d/$P.js 2>&1 | grep -o "Elapsed time: [0-9.]*" | awk '{print $3}')
    printf "jsc %-10s %s\n" ${d:t} $t
  done
  for d in "$@"; do
    t=$($HOME/.jsvu/bin/sm -f $PRE -f $HOST -f $d/$P.js 2>&1 | grep -o "Elapsed time: [0-9.]*" | awk '{print $3}')
    printf "sm  %-10s %s\n" ${d:t} $t
  done
done
