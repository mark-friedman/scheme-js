#!/bin/zsh
# Times builds of one program alternately.
#   zsh time_variants.sh <count> <rounds> <file>...
COUNT=$1; ROUNDS=$2; shift 2
for r in $(seq $ROUNDS); do
  for f in "$@"; do
    t=$(R7RS_COUNT=$COUNT node $f 2>&1 | grep -o "Elapsed time: [0-9.]*" | awk '{print $3}')
    printf "%-40s %s\n" ${f:t:r}/${f:h:t} $t
  done
done
