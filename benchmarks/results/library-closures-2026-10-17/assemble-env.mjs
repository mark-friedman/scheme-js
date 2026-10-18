// Writes a canonical program, closed as a build assembles it, reading its
// count from R7RS_COUNT, so one build serves every count.
import fs from 'node:fs';
import { assembleAhead } from '/Users/mark/code/scheme-js-4/benchmarks/lib/r7rs_harness.js';
import { selectBenchmarks } from '/Users/mark/code/scheme-js-4/benchmarks/r7rs/manifest.js';
const [name, out] = process.argv.slice(2);
const bench = selectBenchmarks('full').find((b) => b.name === name);
fs.writeFileSync(out, assembleAhead(name, bench.params, 1, 'scheme-js-4', undefined, { countFromEnvironment: true }));
