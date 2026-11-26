#!/bin/zsh
# Task 146: the compiled-code stack budget swept over the canonical suite on V8,
# under the tier and built ahead of time, at four sizes, in two passes, the
# second in the reverse order of the first so that drift in the machine falls
# on every size alike.
#
#   run.sh <copy-dir> <out-dir>
#
# The copy is commit 4ac24d5 with budget.patch applied, which reads the budget
# from SJS_STACK_BUDGET when the runtime loads; the harness wants a repository:
#   git archive 4ac24d5 | tar -x -C <copy-dir>
#   ln -s "$PWD/node_modules" <copy-dir>/node_modules
#   ln -s "$PWD/benchmarks/r7rs/downloads" <copy-dir>/benchmarks/r7rs/downloads
#   (cd <copy-dir> && patch -p0 < <this-dir>/budget.patch && git init -q && git add -A && git commit -qm copy)
# A build ahead of time bundles the runtime, which reads the variable when the
# built program starts; the tier's worker reads it as it loads the runtime.
C=${1:?copy directory}
OUT=${2:?output directory}
cd $C
run() {
  echo "=== $1 (budget $2) $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  SJS_STACK_BUDGET=$2 node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-ahead --profile full \
    --out $OUT/$1.jsonl > $OUT/$1.log 2>&1
  echo "    exit $? $(date +%H:%M:%S)"
}
run b65536-1 65536
run b1024-1 1024
run b4096-1 4096
run b16384-1 16384
run b16384-2 16384
run b4096-2 4096
run b1024-2 1024
run b65536-2 65536
echo "=== done $(date +%H:%M:%S)"
