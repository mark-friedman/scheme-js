// Two sets of runs side by side: two of this folder's copies (`run.sh`), or
// two of SpiderMonkey's budgets (`stack-budget-2026-11-25/run_sm.sh`).
//
//   node compare_runs.mjs [--dir DIR] BASE OTHER
//
// BASE and OTHER are comma-separated names of the records in DIR, this folder
// by default, without `.jsonl`: `B-1,B-2` and `F-1,F-2`, or `sm-65536` and
// `sm-4096`. A program's time in a set is the mean of its cells
// there, each the median of its samples; its ratio is BASE's time over
// OTHER's, so above 1 is faster. A class's ratio is the geometric mean of its
// programs'. Cells that failed are listed with their error, and programs that
// move by more than 5% are listed with both times.
import fs from 'node:fs';
import path from 'node:path';

const args = process.argv.slice(2);
const at = args.indexOf('--dir');
const dir = at >= 0 ? path.resolve(args.splice(at, 2)[1]) : path.dirname(new URL(import.meta.url).pathname);
const [baseNames, otherNames] = args.map((a) => a.split(','));

/**
 * Reads a set of runs.
 * @param {string[]} names - Record files, without `.jsonl`.
 * @returns {{times: Object, failures: Object, classes: Object}} Times in
 *   seconds by column and program, failures by column and program.
 */
function read(names) {
  const times = {};
  const failures = {};
  const classes = {};
  for (const name of names) {
    for (const line of fs.readFileSync(path.join(dir, `${name}.jsonl`), 'utf8').trim().split('\n')) {
      const r = JSON.parse(line);
      if (r.type !== 'cell') continue;
      classes[r.program] = r.workload;
      if (r.error || r.incorrect || !(r.seconds > 0)) {
        (failures[r.column] ??= {})[r.program] = r.error ?? 'incorrect';
      } else {
        ((times[r.column] ??= {})[r.program] ??= []).push(r.seconds);
      }
    }
  }
  return { times, failures, classes };
}

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;
const geomean = (xs) => Math.exp(mean(xs.map(Math.log)));
const base = read(baseNames);
const other = read(otherNames);
const classes = { ...base.classes, ...other.classes };
const columns = [...new Set([...Object.keys(base.times), ...Object.keys(other.times),
  ...Object.keys(base.failures), ...Object.keys(other.failures)])].sort();

for (const column of columns) {
  const b = base.times[column] ?? {};
  const o = other.times[column] ?? {};
  const both = Object.keys(b).filter((p) => o[p]).sort();
  console.log(`\n## ${column}: ${baseNames.join('+')} over ${otherNames.join('+')}\n`);
  const byClass = {};
  for (const p of both) (byClass[classes[p]] ??= []).push(p);
  for (const cls of [...Object.keys(byClass).sort(), 'all']) {
    const ps = cls === 'all' ? both : byClass[cls];
    console.log(`  ${cls.padEnd(13)} ${geomean(ps.map((p) => mean(b[p]) / mean(o[p]))).toFixed(3)} (${ps.length})`);
  }
  for (const [label, set] of [[baseNames.join('+'), base], [otherNames.join('+'), other]]) {
    for (const [p, error] of Object.entries(set.failures[column] ?? {})) {
      console.log(`  failed in ${label}: ${p}: ${String(error).slice(0, 120)}`);
    }
  }
  const moved = both.filter((p) => Math.abs(mean(b[p]) / mean(o[p]) - 1) > 0.05);
  if (moved.length) console.log('  moving more than 5% (ms, base then other):');
  for (const p of moved) {
    console.log(`    ${p.padEnd(12)} ${(mean(b[p]) * 1000).toFixed(3).padStart(10)} ${(mean(o[p]) * 1000).toFixed(3).padStart(10)}  ${(mean(b[p]) / mean(o[p])).toFixed(2)}`);
  }
}
