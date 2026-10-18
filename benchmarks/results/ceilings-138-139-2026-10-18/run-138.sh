#!/bin/zsh
# Task 138's ceiling: programs built ahead of time with calls to locals bound
# to a lambda and never assigned made directly (SJS_CEILING=localknown),
# against the same copy's baseline, interleaved.
#
#   run-138.sh <copy-dir> <out-dir>
#
# The copy is commit f019dd8 with localknown.patch applied, its prebuilt tables rebuilt:
#   git archive f019dd8 | tar -x -C <copy-dir>
#   ln -s "$PWD/node_modules" <copy-dir>/node_modules
#   (cd <copy-dir> && git apply <this-dir>/localknown.patch && npm run prebuild)
# The switch is read from SJS_CEILING when the compiler loads; a build compiles
# the program and every library it uses from source, so it applies to both.
C=${1:?copy directory}
OUT=${2:?output directory}
PROGRAMS=earley,peval,nboyer,sjscompiler,compiler,scheme,deriv
cd $C
run() {
  echo "=== $1 ($2) $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  SJS_CEILING=$2 node benchmarks/compare_r7rs.js --columns sjs-ahead --profile full --only $PROGRAMS \
    --out $OUT/$1.jsonl > $OUT/$1.log 2>&1
  echo "    exit $? $(date +%H:%M:%S)"
}
run base-1 ""
run known-1 localknown
run base-2 ""
run known-2 localknown
run base-3 ""
echo "=== done $(date +%H:%M:%S)"
