#!/bin/zsh
# Task 137, the shipped libraries made once for the process and shared by the
# program's registry, the compiler's and the library system's seed, timed
# against the tree before it, side by side, on V8 (Node):
#
#   A  commit a5f3869, before it;
#   B  the commit with it, named on the command line.
#
# Each copy has its prebuilt tables and its `sjscompiler` program made from its
# own compiler. Four measurements, each in turns, A B B A, so that drift falls
# on each copy alike:
#
#   - programs run once as a page runs them, the tier attached, compiling
#     counted (`benchmarks/run_tier.js --set all --no-plain`, best of three):
#     each run is a registry of its own, which in B shares the process's
#     libraries as a page's registry does;
#   - the canonical suite, `sjscompiler` among it, under the tier, compiled up
#     front and built ahead of time, profile full: R163 measured the distance
#     between the first two and the third, which the task is for; built ahead
#     of time, a program has one registry and no seed, and should be level;
#   - start-up, phase by phase (`benchmarks/run_startup.js`): the compiler's
#     start no longer restores `(scheme base)`, SRFI 1, 151 and 152 again.
#
#   zsh run.sh <A copy> <B copy> <out dir>
#
# It waits for the machine to be quiet (a five-minute load under 2.5) first.
A=${1:?} B=${2:?} OUT=${3:?}
typeset -A COPY
COPY=(A $A B $B)
state() { echo "$(date +%H:%M:%S) load $(sysctl -n vm.loadavg) $(pmset -g batt | grep -o '[0-9]*%;[^;]*')"; }
tier() {
  echo "=== tier $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_tier.js --set all --runs 3 --no-plain --json > $OUT/tier-$1-$2.json 2> $OUT/tier-$1-$2.log)
  echo "    exit $? $(date +%H:%M:%S)"
}
suite() {
  echo "=== suite $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/compare_r7rs.js --columns sjs-tier,sjs-upfront,sjs-ahead --profile full \
    --out $OUT/$1-$2.jsonl > $OUT/$1-$2.log 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
startup() {
  echo "=== startup $1-$2 $(state)"
  (cd ${COPY[$1]} && node benchmarks/run_startup.js --runs 20 --no-browser > $OUT/startup-$1-$2.txt 2>&1)
  echo "    exit $? $(date +%H:%M:%S)"
}
until [ "$(sysctl -n vm.loadavg | awk '{print ($3 < 2.5)}')" = 1 ]; do sleep 30; done
echo "quiet $(state)"
startup A 1; startup B 1; startup B 2; startup A 2
tier A 1; tier B 1; tier B 2; tier A 2
suite A 1; suite B 1; suite B 2; suite A 2
echo "=== done $(state)"
