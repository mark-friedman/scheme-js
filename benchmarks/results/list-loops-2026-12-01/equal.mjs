/**
 * The tree before against lists built in loops, each program at the same
 * count in both copies, so that each holds the same share of its first,
 * unoptimized iterations (R155) -- which `run.sh`'s comparison did not, since
 * `compare_r7rs.js` calibrates a count of its own for each run, and a copy
 * calibrated under load takes a smaller one.
 *
 * Two of the stocktake's columns by default: `sjs-tier`, `r7rs_worker.js` in
 * mode `tier` as the comparison runs it, and `sjs-ahead`, the program built
 * once by each copy's `node repl.js --build` and run as `node PROGRAM.mjs`
 * with R7RS_COUNT set. EQUAL_COLUMNS names others the worker runs, `sjs-interp`
 * and `sjs-pure`. Each copy's own harness assembles and runs its programs, since
 * `sjscompiler`'s program and input are regenerated from the compiler and
 * differ between them. Round by round, each program in each column under one
 * copy and then the other, the order swapped each round.
 *
 *   node equal.mjs <out.jsonl> A=<copy> B=<copy> [rounds] [seconds]
 *
 * A program's count is its per-iteration time in the stocktake
 * (benchmarks/results/stock-2026-11-29.jsonl) scaled to `seconds`, 2 by
 * default; each run's time is the harness's own.
 */
import fs from 'fs';
import os from 'os';
import path from 'path';
import { spawnSync } from 'child_process';
import { fileURLToPath } from 'url';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.resolve(HERE, '..', '..', '..');
const [OUT, ...rest] = process.argv.slice(2);
const copies = Object.fromEntries(rest.filter((a) => a.includes('=')).map((a) => a.split('=')));
const [ROUNDS = '3', SECONDS = '2'] = rest.filter((a) => !a.includes('='));
const NAMES = Object.keys(copies);
const PROGRAMS = (process.env.PROGRAMS ?? 'deriv,peval,lattice,matrix,dynamic,sjscompiler,compiler,conform,mazefun,'
  + 'nboyer,sboyer,earley,browse,scheme,slatex,graphs,fib,tak').split(',');
const COLUMNS = (process.env.EQUAL_COLUMNS ?? 'sjs-tier,sjs-ahead').split(',');
// The harness's mode for each column `r7rs_worker.js` runs.
const MODES = { 'sjs-tier': 'tier', 'sjs-interp': 'interp', 'sjs-pure': 'interp-pure' };

const stock = fs.readFileSync(path.join(ROOT, 'benchmarks/results/stock-2026-11-29.jsonl'), 'utf8').split('\n')
  .filter(Boolean).map((l) => JSON.parse(l)).filter((r) => r.type === 'cell');
fs.mkdirSync(path.dirname(path.resolve(OUT)), { recursive: true });
const log = (record) => fs.appendFileSync(OUT, JSON.stringify(record) + '\n');
log({ type: 'session', started: new Date().toISOString(), node: process.version, load: os.loadavg(), copies,
  rounds: Number(ROUNDS), seconds: Number(SECONDS) });

/** The count that takes a program about `SECONDS` in a column, from the stocktake. */
const countOf = (program, column) => {
  const cell = stock.find((r) => r.program === program && r.column === column);
  return Math.max(1, Math.round(Number(SECONDS) / cell.seconds));
};

// Each copy's harness, and each program built ahead of time by each copy.
const harness = {};
const built = {};
for (const name of NAMES) {
  const C = copies[name];
  const { assembleAhead } = await import(path.join(C, 'benchmarks/lib/r7rs_protocol.js'));
  const { selectBenchmarks } = await import(path.join(C, 'benchmarks/r7rs/manifest.js'));
  harness[name] = { benchmarks: selectBenchmarks('full') };
  const dir = path.join(path.dirname(path.resolve(OUT)), `built-${name}`);
  fs.mkdirSync(dir, { recursive: true });
  for (const program of COLUMNS.includes('sjs-ahead') ? PROGRAMS : []) {
    const bench = harness[name].benchmarks.find((b) => b.name === program);
    const src = path.join(dir, `${program}.scm`), mjs = path.join(dir, `${program}.mjs`);
    fs.writeFileSync(src, assembleAhead(bench.name, bench.params, 1, 'scheme-js-4-ahead', undefined,
      { countFromEnvironment: true }));
    const b = spawnSync(process.execPath, ['repl.js', '--build', src, '-o', mjs], { cwd: C, encoding: 'utf8' });
    if (b.status !== 0) throw new Error(`${name} ${program}: ${b.stderr}`);
    built[`${name} ${program}`] = mjs;
    log({ type: 'build', copy: name, program, bytes: fs.statSync(mjs).size });
  }
}

/** One run of a program in a column under a copy, at its count: seconds, or the error. */
function runOnce(name, program, column, count) {
  const C = copies[name];
  if (column === 'sjs-ahead') {
    const r = spawnSync(process.execPath, [built[`${name} ${program}`]],
      { cwd: path.join(C, 'benchmarks/r7rs'), encoding: 'utf8', env: { ...process.env, R7RS_COUNT: String(count) } });
    const line = /\+!CSVLINE!\+[^,]*,[^,]*,([0-9.]+)/.exec(r.stdout);
    return line ? { seconds: Number(line[1]) }
      : { error: (r.stdout + r.stderr).split('\n').filter(Boolean).slice(-2).join(' | ') };
  }
  const bench = harness[name].benchmarks.find((b) => b.name === program);
  const r = spawnSync(process.execPath,
    [path.join(C, 'benchmarks/lib/r7rs_worker.js'),
      JSON.stringify({ name: program, params: bench.params, count, mode: MODES[column] })],
    { cwd: C, encoding: 'utf8', maxBuffer: 1 << 26 });
  try {
    const result = JSON.parse(r.stdout);
    return result.seconds && !result.incorrect ? { seconds: result.seconds } : { error: result.error ?? 'incorrect' };
  } catch {
    return { error: String(r.stderr).split('\n').filter(Boolean).slice(-2).join(' | ') };
  }
}

for (let round = 0; round < Number(ROUNDS); round++) {
  const order = round % 2 === 0 ? NAMES : [...NAMES].reverse();
  for (const program of PROGRAMS) {
    for (const column of COLUMNS) {
      const count = countOf(program, column);
      for (const name of order) {
        log({ type: 'run', copy: name, program, column, round, count, ...runOnce(name, program, column, count),
          load: os.loadavg()[0] });
      }
    }
  }
}
log({ type: 'done', finished: new Date().toISOString() });
