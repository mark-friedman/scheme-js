// Builds an R7RS program of the suite ahead of time from a tree, as the
// sjs-ahead columns of the comparison on three engines do
// (`benchmarks/lib/r7rs_shell_columns.js`), and runs a build on a shell or
// on Node.
//
//   node ahead.mjs build <tree> <program> <out.js>
//   node ahead.mjs run <out.js> <program> <count> [sm|jsc|node]
//
// A build of a tree before task 170 holds its budget as a literal, `room:
// 65536, limit: 65536`; one of 170 or after measures it as it loads,
// `compiledStack.room = compiledStack.limit = stackBudget();`. `limit.sh`
// edits either.
import fs from 'fs';
import os from 'os';
import path from 'path';
import { spawnSync } from 'child_process';
import { fileURLToPath } from 'url';

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..', '..');
const { assembleAhead, workingDirectory } = await import(path.join(ROOT, 'benchmarks/lib/r7rs_protocol.js'));
const { R7RS_BENCHMARKS } = await import(path.join(ROOT, 'benchmarks/r7rs/manifest.js'));
const HOST = path.join(ROOT, 'benchmarks/lib/js_shell_host.js');

const [command, ...rest] = process.argv.slice(2);
if (command === 'build') {
  const [tree, name, out] = rest;
  const bench = R7RS_BENCHMARKS.find((b) => b.name === name);
  if (!bench) throw new Error(`no program ${name}`);
  const program = out.replace(/\.js$/, '.scm');
  fs.writeFileSync(program, assembleAhead(bench.name, bench.params, 1, 'scheme-js-4-ahead', undefined,
    { countFromGlobal: true }));
  const built = spawnSync(process.execPath, ['repl.js', '--build', program, '-o', out], { cwd: tree, encoding: 'utf8' });
  if (built.status !== 0) {
    process.stderr.write(built.stderr);
    process.exit(1);
  }
  console.log(`built ${out}`);
} else if (command === 'run') {
  const [out, name, count, engine = 'sm'] = rest;
  const prefix = out.replace(/\.js$/, `.prefix-${count}.js`);
  fs.writeFileSync(prefix, `globalThis.R7RS_COUNT = ${Number(count)};\nglobalThis.shellNodeSurface?.();\n`);
  const cwd = workingDirectory(name);
  const shell = path.join(os.homedir(), '.jsvu', 'bin', engine);
  const ran = engine === 'node'
    ? spawnSync(process.execPath, ['--import', `file://${prefix}`, out], { encoding: 'utf8', cwd })
    : spawnSync(shell, engine === 'sm' ? ['-f', HOST, '-f', prefix, '-f', out] : [HOST, prefix, out],
      { encoding: 'utf8', cwd });
  process.stdout.write(ran.stdout ?? '');
  process.stderr.write(ran.stderr ?? '');
  process.exit(ran.status ?? 1);
} else {
  console.error('node ahead.mjs build <tree> <program> <out.js> | run <out.js> <program> <count> [sm|jsc|node]');
  process.exit(2);
}
