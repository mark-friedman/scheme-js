// Builds a suite program ahead of time in a copy, as the sjs-ahead column does.
//   node build_ahead.mjs <copy root> <program> <out dir>
import fs from 'node:fs';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
const [root, name, out] = process.argv.slice(2);
const { assembleAhead, R7RS_DIR } = await import(path.join(root, 'benchmarks/lib/r7rs_harness.js'));
const { R7RS_BENCHMARKS } = await import(path.join(root, 'benchmarks/r7rs/manifest.js'));
const bench = R7RS_BENCHMARKS.find((b) => b.name === name);
fs.mkdirSync(out, { recursive: true });
const program = path.join(path.resolve(out), `${name}.scm`);
fs.writeFileSync(program, assembleAhead(bench.name, bench.params, 1, 'scheme-js-4-ahead', R7RS_DIR, { countFromEnvironment: true }));
const built = spawnSync(process.execPath, ['repl.js', '--build', program, '-o', path.join(path.resolve(out), `${name}.mjs`)], { cwd: root, encoding: 'utf8' });
if (built.status !== 0) throw new Error(built.stderr);
console.log('built', path.join(out, `${name}.mjs`));
