#!/bin/zsh
# Builds suite programs ahead of time from a clone, as the harness's column does.
#   build_ahead.sh <clone> <outdir> name...
CLONE=$1; OUT=$2; shift 2
mkdir -p $OUT
cd $CLONE
for name in "$@"; do
  node --input-type=module -e "
import fs from 'node:fs';
const { assembleAhead } = await import(process.cwd() + '/benchmarks/lib/r7rs_protocol.js');
const { R7RS_BENCHMARKS } = await import(process.cwd() + '/benchmarks/r7rs/manifest.js');
const b = R7RS_BENCHMARKS.find((x) => x.name === '$name');
fs.writeFileSync('$OUT/$name.scm', assembleAhead('$name', b.params, 1, 'scheme-js-4-ahead', process.cwd() + '/benchmarks/r7rs', { countFromEnvironment: true }));
" && node repl.js --build $OUT/$name.scm -o $OUT/$name.mjs > /dev/null || echo "build failed: $name"
done
