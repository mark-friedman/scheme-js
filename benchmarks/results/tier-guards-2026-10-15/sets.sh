#!/bin/zsh
SP=${1:?a scratch directory holding base/, a copy at the commit before}
for round in 1 2; do
  for side in base new; do
    dir=$SP/base; [ $side = new ] && dir=${2:?the working tree}
    for set in tests corpus page; do
      (cd $dir && node --expose-gc benchmarks/run_tier.js --set $set --runs 3 > $SP/sets-$side-$set-$round.log 2>&1)
      echo "$side $set $round: $(grep '^total' $SP/sets-$side-$set-$round.log)"
    done
  done
done
