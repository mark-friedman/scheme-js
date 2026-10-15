#!/bin/zsh
# The closed world's ceiling: the programs built ahead of time by a compiler with unsound switches,
# each switch set against the same copy's baseline (switches off).
#
#   run.sh <copy-dir> <out-dir>
#
# The copy is commit ad4c8bf with switches.patch applied, its prebuilt tables rebuilt:
#   git archive ad4c8bf | tar -x -C <copy-dir>
#   ln -s "$PWD/node_modules" <copy-dir>/node_modules
#   (cd <copy-dir> && git apply <this-dir>/switches.patch && npm run prebuild)
# The switches are read from SJS_CEILING when the compiler loads; an ahead build compiles the
# program and every library it uses from source, so they apply to the libraries as well.
C=${1:?copy directory}
OUT=${2:?output directory}
PROGRAMS=fib,tak,ack,sum,nqueens,puzzle,fibfp,sumfp,ray,deriv,earley,nboyer,maze,array1,sjscompiler
cd $C
run() {
  local name=$1 flags=$2 columns=$3
  echo "=== $name ($flags) $(date +%H:%M:%S) load $(sysctl -n vm.loadavg)"
  SJS_CEILING=$flags node benchmarks/compare_r7rs.js --columns $columns --profile full --only $PROGRAMS \
    --out $OUT/$name.jsonl > $OUT/$name.log 2>&1
  echo "    exit $? $(date +%H:%M:%S)"
}
# The baselines are interleaved with the switch sets, so that drift in the machine shows as a
# spread between them.
run base "" sjs-ahead,plain-js,chez
run noroom noroom sjs-ahead
run nocapture nocapture sjs-ahead
run noguard noguard sjs-ahead
run noarity noarity sjs-ahead
run base-again "" sjs-ahead
run all known,noarity,noguard,nocapture,noroom sjs-ahead
run known known sjs-ahead
run known-noarity known,noarity sjs-ahead
run base-third "" sjs-ahead
run unchecked unchecked sjs-ahead
run all-unchecked known,noarity,noguard,nocapture,noroom,unchecked sjs-ahead
run base-fourth "" sjs-ahead
