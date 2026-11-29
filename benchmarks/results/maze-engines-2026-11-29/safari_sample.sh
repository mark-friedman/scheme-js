#!/bin/zsh
# Samples Safari's web content process, with macOS's `sample`, while a page
# runs in it: opens the page over WebDriver (`safari_time.mjs`), waits for the
# run to settle, takes the busiest WebContent process -- each page gets a new
# one -- and samples it. JavaScriptCore's own functions are named in the
# output, the JIT's code is not.
#   zsh safari_sample.sh <root> <port> <page under root> <seconds> <out.txt>
ROOT=${1:?} PORT=${2:?} PAGE=${3:?} SECONDS_=${4:?} OUT=${5:?}
node ${0:A:h}/safari_time.mjs $ROOT $PORT 1 $PAGE &
NODE=$!
sleep 2.5
PID=$(ps -axo pid,%cpu,comm | grep -i "WebContent" | grep -v grep | sort -k2 -nr | head -1 | awk '{print $1}')
echo "sampling $PID"
sample $PID $SECONDS_ -mayDie -file $OUT > /dev/null 2>&1
wait $NODE
