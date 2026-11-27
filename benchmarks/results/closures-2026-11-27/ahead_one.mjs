// Builds one canonical program ahead of time in a tree, as the suite's
// sjs-ahead column does, and prints where the built program is.
//   node ahead_one.mjs <tree> <program> <out dir>
import fs from 'node:fs';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
import { pathToFileURL } from 'node:url';
const [tree, name, out] = process.argv.slice(2);
const { R7RS_DIR, assembleAhead } = await import(pathToFileURL(path.join(tree, 'benchmarks/lib/r7rs_protocol.js')).href);
const { R7RS_BENCHMARKS } = await import(pathToFileURL(path.join(tree, 'benchmarks/r7rs/manifest.js')).href);
const bench = R7RS_BENCHMARKS.find((b) => b.name === name);
fs.mkdirSync(out, { recursive: true });
const program = path.join(out, `ahead-${name}.scm`);
const output = path.join(out, `ahead-${name}.mjs`);
fs.writeFileSync(program, assembleAhead(name, bench.params, 1, 'scheme-js-4-ahead', R7RS_DIR, { countFromEnvironment: true }));
const built = spawnSync(process.execPath, ['repl.js', '--build', program, '-o', output], { cwd: tree, encoding: 'utf8' });
if (built.status !== 0) { console.error(built.stderr); process.exit(1); }
console.log(output);
console.log(R7RS_DIR);
