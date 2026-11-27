// How far each copy's in-process columns are from its build ahead of time,
// the distance task 137 is for: for each class, the geometric mean over its
// programs of a column's time over `sjs-ahead`'s, in each set of records.
//
//   node gap.mjs A-1,A-2 B-1,B-2 [--leave-out name,name]
//
// A program's time in a set is the mean of its cells' medians. `sjscompiler`
// is left out by default: its iterations are few and long, so its time an
// iteration depends on the count the harness happened to calibrate, which
// built ahead of time was 17 in A and 9 in B (README.md takes it apart).
import fs from 'node:fs';
import path from 'node:path';

const dir = path.dirname(new URL(import.meta.url).pathname);
const args = process.argv.slice(2);
const at = args.indexOf('--leave-out');
const leftOut = at >= 0 ? args.splice(at, 2)[1].split(',') : ['sjscompiler'];
const sets = args.map((a) => a.split(','));

/**
 * Reads a set of records.
 * @param {string[]} names - The records, without `.jsonl`.
 * @returns {{cells: Object, classes: Object}} Each cell's medians, by
 *   column and program, and each program's class.
 */
function read(names) {
  const cells = {};
  const classes = {};
  for (const name of names) {
    for (const line of fs.readFileSync(path.join(dir, `${name}.jsonl`), 'utf8').trim().split('\n')) {
      const r = JSON.parse(line);
      if (r.type !== 'cell' || r.error || r.incorrect || !(r.seconds > 0)) continue;
      classes[r.program] = r.workload;
      ((cells[r.column] ??= {})[r.program] ??= []).push(r.seconds);
    }
  }
  return { cells, classes };
}

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;
const geomean = (xs) => Math.exp(mean(xs.map(Math.log)));
const read_ = sets.map(read);
for (const column of ['sjs-tier', 'sjs-upfront']) {
  const programs = Object.keys(read_[0].cells[column]).filter((p) => !leftOut.includes(p)
    && read_.every((s) => s.cells[column]?.[p] && s.cells['sjs-ahead']?.[p]));
  const byClass = {};
  for (const p of programs) (byClass[read_[0].classes[p]] ??= []).push(p);
  console.log(`\n${column} over sjs-ahead, in ${sets.map((s) => s.join('+')).join(' and ')}`);
  for (const cls of [...Object.keys(byClass).sort(), 'all']) {
    const ps = cls === 'all' ? programs : byClass[cls];
    console.log(`  ${cls.padEnd(13)} ${read_.map((s) => geomean(ps.map((p) => mean(s.cells[column][p]) / mean(s.cells['sjs-ahead'][p]))).toFixed(3)).join('  ')}  (${ps.length})`);
  }
}
