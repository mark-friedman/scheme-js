#!/bin/zsh
# `triangl`'s definitions, with a loop that times 20 iterations five times,
# built ahead of time by the tree before task 163 (A) and after it (B), with
# B's build edited by hand two ways (`triangl_variants.py`), then timed in
# turns, the median of the five for each run.
#
#   zsh time_triangl.sh <work dir> <copy A> <copy B> [build ...]
#
# The builds timed are A, B, Bx and Ba by default; the first session timed
# `A B Bx`, the second `B Ba Bx`.
WORK=${1:?}; A=${2:?}; B=${3:?}
shift 3
BUILDS=("$@")
(( $#BUILDS )) || BUILDS=(A B Bx Ba)
HERE=${0:A:h}
ROOT=${HERE:h:h:h}
mkdir -p $WORK; WORK=${WORK:A}
SOURCE=$ROOT/benchmarks/r7rs/src/triangl.scm
head -n $(( $(grep -n "define (run-benchmark)" $SOURCE | cut -d: -f1) - 1 )) $SOURCE > $WORK/timed.scm
cat >> $WORK/timed.scm <<'EOF'
(define (go n) (if (> n 0) (begin (test 22 1) (go (- n 1)))))
(go 10)
(let loop ((k 0))
  (if (< k 5)
      (let ((t0 (current-jiffy)))
        (go 20)
        (display (/ (- (current-jiffy) t0) (/ (jiffies-per-second) 1000.) 20))
        (newline)
        (loop (+ k 1)))))
EOF
(cd $A && node repl.js --build $WORK/timed.scm -o $WORK/timed-A.mjs)
(cd $B && node repl.js --build $WORK/timed.scm -o $WORK/timed-B.mjs)
python3 $HERE/triangl_variants.py $WORK
for round in 1 2 3 4; do
  for v in $BUILDS ${(Oa)BUILDS}; do
    echo "$round $v $(node $WORK/timed-$v.mjs | sort -n | sed -n 3p) load $(sysctl -n vm.loadavg)"
  done
done
