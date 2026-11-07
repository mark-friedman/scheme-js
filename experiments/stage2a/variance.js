/**
 * Stage 2a bake-off, measured again with its variance.
 *
 * `summary.js` takes the median of seven runs in one process. Process to
 * process, V8 can compile the same program differently, so seven runs in one
 * process can agree with each other and still not agree with the next
 * process's. This runs the same measurement -- both conventions and the
 * interpreter, each benchmark at its `quick` size, the median of seven runs
 * -- in several fresh processes, and reports, for each benchmark and each
 * configuration, the smallest, median and largest of the processes' medians,
 * and for the geometric mean speedup over the interpreter, its value in each
 * process and a 95% interval from resampling the processes.
 *
 * Usage: node experiments/stage2a/variance.js [--processes N] [--out FILE]
 * (`--worker` is the mode each process runs in; it prints one line of JSON.)
 */

import { spawnSync } from 'child_process';
import { writeFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { BENCHMARKS } from '../../benchmarks/programs/manifest.js';
import { compile } from './compile.js';
import { runBenchmark } from '../../benchmarks/lib/harness.js';
import * as RT from './runtime.js';
import * as STK from './stack_machine.js';

const RUNS = 7;
const args = process.argv.slice(2);
const valueOf = (flag, fallback) => (args.includes(flag) ? args[args.indexOf(flag) + 1] : fallback);

/**
 * Times a compiled entry point.
 * @param {function(): *} entry - The compiled program.
 * @returns {{samples: Array<number>, median: number, value: *}} Every run's
 *   milliseconds, their median, and the result.
 */
function time(entry) {
  const samples = [];
  let value;
  for (let i = 0; i < RUNS; i++) {
    STK.reset();
    const start = performance.now();
    value = entry();
    samples.push(performance.now() - start);
  }
  return { samples, median: median(samples), value };
}

/**
 * The median of some numbers.
 * @param {Array<number>} xs - The numbers.
 * @returns {number}
 */
function median(xs) {
  const s = [...xs].sort((a, b) => a - b);
  return s.length % 2 ? s[(s.length - 1) / 2] : (s[s.length / 2 - 1] + s[s.length / 2]) / 2;
}

/**
 * The geometric mean of some numbers.
 * @param {Array<number>} xs - The numbers.
 * @returns {number}
 */
function geomean(xs) {
  return Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
}

/**
 * One process's measurement of every benchmark.
 * @returns {Object} By benchmark: each convention's samples, median, code
 *   size and correctness, and the interpreter's median.
 */
function measure() {
  const rows = {};
  for (const bench of BENCHMARKS) {
    const row = {};
    for (const convention of ['A', 'B']) {
      const { run, source } = compile(bench.file, bench.quick, convention);
      const { samples, median: ms, value } = time(run);
      row[convention] = { ms, samples, bytes: source.length, ok: RT.render(value) === bench.expected };
    }
    row.interpreter = runBenchmark(bench, bench.quick, 3).median;
    rows[bench.name] = row;
  }
  return rows;
}

/**
 * A 95% interval for a statistic of the processes, by resampling them with
 * replacement (a percentile bootstrap), with a fixed seed so a report can be
 * made again from the same records.
 * @param {Array<*>} items - One item a process.
 * @param {function(Array<*>): number} statistic - What to estimate.
 * @returns {[number, number]}
 */
function bootstrap(items, statistic) {
  let seed = 12345;
  const random = () => ((seed = (seed * 1103515245 + 12345) % 2147483648) / 2147483648);
  const estimates = [];
  for (let i = 0; i < 2000; i++) {
    estimates.push(statistic(items.map(() => items[Math.floor(random() * items.length)])));
  }
  estimates.sort((a, b) => a - b);
  return [estimates[49], estimates[1949]];
}

if (args.includes('--worker')) {
  console.log(JSON.stringify(measure()));
} else {
  const processes = parseInt(valueOf('--processes', '10'), 10);
  const runs = [];
  for (let p = 0; p < processes; p++) {
    const child = spawnSync(process.execPath, [fileURLToPath(import.meta.url), '--worker'],
      { encoding: 'utf8', maxBuffer: 64 * 1024 * 1024 });
    if (child.status !== 0) throw new Error(`process ${p} failed: ${child.stderr}`);
    runs.push(JSON.parse(child.stdout.trim().split('\n').pop()));
    process.stderr.write(`process ${p + 1} of ${processes}\n`);
  }
  const names = Object.keys(runs[0]);
  const spread = (xs) => [Math.min(...xs), median(xs), Math.max(...xs)];
  const fmt = ([lo, mid, hi]) => `${mid.toFixed(2)} (${lo.toFixed(2)}-${hi.toFixed(2)})`;
  const speedups = (run, c) => names.map((n) => run[n].interpreter / run[n][c].ms);

  console.log(`Stage 2a bake-off, ${processes} processes, each the median of ${RUNS} runs a benchmark`);
  console.log('');
  console.log('| Benchmark | A ms | B ms | B/A | interpreter ms | correct |');
  console.log('|---|---|---|---|---|---|');
  for (const n of names) {
    const a = runs.map((r) => r[n].A.ms);
    const b = runs.map((r) => r[n].B.ms);
    const ok = runs.every((r) => r[n].A.ok && r[n].B.ok);
    console.log(`| ${n} | ${fmt(spread(a))} | ${fmt(spread(b))} | ${fmt(spread(runs.map((r) => r[n].B.ms / r[n].A.ms)))} `
      + `| ${fmt(spread(runs.map((r) => r[n].interpreter)))} | ${ok ? 'yes' : 'NO'} |`);
  }
  console.log('');
  for (const c of ['A', 'B']) {
    const per = runs.map((r) => geomean(speedups(r, c)));
    const [lo, hi] = bootstrap(runs, (sample) => median(sample.map((r) => geomean(speedups(r, c)))));
    console.log(`Geometric mean over the interpreter, ${c}: median ${median(per).toFixed(1)}x, `
      + `processes ${Math.min(...per).toFixed(1)}-${Math.max(...per).toFixed(1)}x, 95% interval of the median `
      + `${lo.toFixed(1)}-${hi.toFixed(1)}x`);
  }
  const ratio = runs.map((r) => geomean(speedups(r, 'B')) / geomean(speedups(r, 'A')));
  console.log(`B over A: median ${median(ratio).toFixed(2)}x, processes ${Math.min(...ratio).toFixed(2)}-`
    + `${Math.max(...ratio).toFixed(2)}x`);
  const bytes = (c) => names.reduce((s, n) => s + runs[0][n][c].bytes, 0);
  console.log(`Generated code: A ${bytes('A')} bytes, B ${bytes('B')} bytes (B/A ${(bytes('B') / bytes('A')).toFixed(2)})`);
  const out = valueOf('--out', null);
  if (out) {
    writeFileSync(out, JSON.stringify({
      date: new Date().toISOString(), node: process.version, runs: RUNS, processes, records: runs
    }) + '\n');
  }
}
