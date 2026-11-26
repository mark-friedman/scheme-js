/**
 * Task 141's ceiling: each program built ahead of time, and two copies of the
 * build whose named loops call nothing (`ceiling.mjs`), timed in turn on Node.
 *
 * Usage: node run.mjs WORK_DIR ROUNDS NAME:COUNT:PROCEDURE@LABEL[,PROCEDURE@LABEL]...
 *
 * From the repository's root. Each program is built as the harness's
 * `sjs-ahead` column builds it, with its count read from `R7RS_COUNT` as it
 * starts, into WORK_DIR, and copied twice: `exits`, each test as the expansion
 * makes it, leaving the loop when it fails; and `int32`, an arithmetic test
 * kept to its first half, the operands' being small integers. Each round runs
 * the three once each, the order turning from round to round. A run counts
 * only if the program printed its result line, which the benchmark prints
 * only when its answer is the one it checks against, and a slow path that was
 * needed throws. Prints each run, then each program's medians, in seconds.
 */
import fs from 'node:fs';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
import { assembleAhead } from '../../lib/r7rs_protocol.js';
import { R7RS_BENCHMARKS } from '../../r7rs/manifest.js';

const [work, roundsText, ...specs] = process.argv.slice(2);
const rounds = Number(roundsText);
const ROOT = process.cwd();
const R7RS_DIR = path.join(ROOT, 'benchmarks', 'r7rs');
const CEILING = path.join(path.dirname(new URL(import.meta.url).pathname), 'ceiling.mjs');
const COPIES = ['plain', 'exits', 'int32'];
fs.mkdirSync(work, { recursive: true });

/**
 * Builds a program ahead of time, and its two copies.
 * @param {string} name - The program.
 * @param {string[]} loops - `PROCEDURE:LABEL` of each loop to rewrite.
 * @returns {Object<string, string>} Each copy's module.
 */
function build(name, loops) {
  const params = R7RS_BENCHMARKS.find((b) => b.name === name).params;
  const program = path.join(work, `${name}.scm`);
  fs.writeFileSync(program, assembleAhead(name, params, 1, 'scheme-js-4-ahead', R7RS_DIR, { countFromEnvironment: true }));
  const files = { plain: path.join(work, `${name}.mjs`) };
  const built = spawnSync(process.execPath, ['repl.js', '--build', program, '-o', files.plain], { cwd: ROOT, encoding: 'utf8' });
  if (built.status !== 0) throw new Error(`${name}: ${built.stderr}`);
  for (const copy of ['exits', 'int32']) {
    files[copy] = path.join(work, `${name}-${copy}.mjs`);
    const flags = copy === 'int32' ? ['--int32'] : [];
    const ran = spawnSync(process.execPath, [CEILING, ...flags, files.plain, files[copy], ...loops], { encoding: 'utf8' });
    if (ran.status !== 0) throw new Error(`${name}: ${ran.stderr}`);
    console.log(`  ${copy}: ${ran.stdout.trim().split('\n').join('; ')}`);
  }
  return files;
}

/**
 * Runs a build once.
 * @param {string} file - The module.
 * @param {number} count - Its count.
 * @returns {number|string} Seconds, or why the run does not count.
 */
function run(file, count) {
  const ran = spawnSync(process.execPath, [file], {
    cwd: R7RS_DIR, encoding: 'utf8', env: { ...process.env, R7RS_COUNT: String(count) }
  });
  const line = ran.stdout.split('\n').find((l) => l.startsWith('+!CSVLINE!+'));
  if (!line) return `no result: ${(ran.stdout + ran.stderr).trim().split('\n').slice(-2).join(' | ')}`;
  return Number(line.split(',').pop());
}

const median = (xs) => {
  const s = [...xs].sort((a, b) => a - b);
  return s.length % 2 ? s[(s.length - 1) / 2] : (s[s.length / 2 - 1] + s[s.length / 2]) / 2;
};

const results = [];
for (const spec of specs) {
  const [name, countText, loopText] = spec.split(':');
  const count = Number(countText);
  console.log(`${name}, count ${count}`);
  const files = build(name, loopText.split(',').map((l) => l.replace('@', ':')));
  const times = Object.fromEntries(COPIES.map((c) => [c, []]));
  for (let r = 0; r < rounds; r++) {
    const order = COPIES.map((_, k) => COPIES[(k + r) % COPIES.length]);
    for (const copy of order) {
      const t = run(files[copy], count);
      console.log(`  round ${r + 1} ${copy}: ${t}`);
      if (typeof t === 'number') times[copy].push(t);
    }
  }
  results.push([name, count, times]);
}
console.log('\nprogram   count    plain    exits    int32  plain/exits  plain/int32');
for (const [name, count, times] of results) {
  const m = Object.fromEntries(COPIES.map((c) => [c, times[c].length ? median(times[c]) : NaN]));
  console.log(`${name.padEnd(9)} ${String(count).padStart(6)} ${COPIES.map((c) => m[c].toFixed(3).padStart(8)).join(' ')}`
    + ` ${(m.plain / m.exits).toFixed(2).padStart(12)} ${(m.plain / m.int32).toFixed(2).padStart(12)}`);
}
