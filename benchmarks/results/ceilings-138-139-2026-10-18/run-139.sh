#!/bin/zsh
# Task 139's ceiling: a nested procedure made as its raw function alone (SJS_CEILING=onefn),
# its code marked callable directly, rather than a function facing JavaScript made over it,
# against the same copy's baseline, interleaved.
#
#   run-139.sh <copy-dir> <out-dir>
#
# The copy is commit f019dd8 with onefn.patch applied (its `notwin` switch is the variant timed by hand in the README), its prebuilt tables rebuilt:
#   git archive f019dd8 | tar -x -C <copy-dir>
#   ln -s "$PWD/node_modules" <copy-dir>/node_modules
#   (cd <copy-dir> && git apply <this-dir>/onefn.patch && npm run prebuild)
# The switch is read from SJS_CEILING when the compiler loads; a build compiles
# the program and every library it uses from source, so it applies to both.
C=${1:?copy directory}
OUT=${2:?output directory}
PROGRAMS=deriv,peval,earley,nboyer,maze,mazefun,destruc,conform,graphs,lattice,paraffins,scheme,sjscompiler,compiler,browse,primes,quicksort,triangl
cd $C
run() {
  echo "=== $1 ($2) $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  SJS_CEILING=$2 node benchmarks/compare_r7rs.js --columns sjs-ahead --profile full --only $PROGRAMS \
    --out $OUT/$1.jsonl > $OUT/$1.log 2>&1
  echo "    exit $? $(date +%H:%M:%S)"
}
run base-1 ""
run onefn-1 onefn
run base-2 ""
run onefn-2 onefn
run base-3 ""
echo "=== done $(date +%H:%M:%S)"
