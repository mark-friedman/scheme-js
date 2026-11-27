// The suite's records of this folder's two copies side by side (`run.sh`),
// leaving out the cells whose iteration counts differ much between them.
//
//   node compare_matched.mjs BASE OTHER [MAX]
//
// BASE and OTHER are comma-separated names of the records, without `.jsonl`:
// `A-1,A-2` and `B-1,B-2`. The harness calibrates each cell's count afresh in
// every run, and a program whose first iterations cost much more than the
// rest -- the compiler compiling, V8 optimizing -- comes out slower an
// iteration at a smaller count. So a cell is compared only where the largest
// count it was sampled at in either set is at most MAX, 1.3 by default, times
// the smallest. A program's time in a set is the mean of its cells' medians;
// its ratio BASE's over OTHER's, above 1 faster; a class's the geometric mean
// of its programs'. The cells left out are listed with their counts.
import fs from 'node:fs';
import path from 'node:path';

const dir = path.dirname(new URL(import.meta.url).pathname);
const [baseNames, otherNames] = process.argv.slice(2, 4).map((a) => a.split(','));
const MAX = Number(process.argv[4] ?? 1.3);

/**
 * Reads a set of records.
 * @param {string[]} names - The records, without `.jsonl`.
 * @returns {{cells: Object, counts: Object, classes: Object}} Each cell's
 *   medians and the counts it was sampled at, by column and program.
 */
function read(names) {
  const cells = {};
  const counts = {};
  const classes = {};
  for (const name of names) {
    for (const line of fs.readFileSync(path.join(dir, `${name}.jsonl`), 'utf8').trim().split('\n')) {
      const r = JSON.parse(line);
      if (r.type === 'run' && r.phase === 'sample') ((counts[r.column] ??= {})[r.program] ??= []).push(r.count);
      if (r.type !== 'cell' || r.error || r.incorrect || !(r.seconds > 0)) continue;
      classes[r.program] = r.workload;
      ((cells[r.column] ??= {})[r.program] ??= []).push(r.seconds);
    }
  }
  return { cells, counts, classes };
}

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;
const geomean = (xs) => Math.exp(mean(xs.map(Math.log)));
const base = read(baseNames);
const other = read(otherNames);
const classes = { ...base.classes, ...other.classes };
for (const column of Object.keys(base.cells).sort()) {
  const b = base.cells[column];
  const o = other.cells[column] ?? {};
  const all = Object.keys(b).filter((p) => o[p]).sort();
  const spread = (p) => {
    const cs = [...base.counts[column][p], ...other.counts[column][p]];
    return Math.max(...cs) / Math.min(...cs);
  };
  const kept = all.filter((p) => spread(p) <= MAX);
  console.log(`\n## ${column}: ${baseNames.join('+')} over ${otherNames.join('+')}, counts within ${MAX}x\n`);
  const byClass = {};
  for (const p of kept) (byClass[classes[p]] ??= []).push(p);
  for (const cls of [...Object.keys(byClass).sort(), 'all']) {
    const ps = cls === 'all' ? kept : byClass[cls];
    console.log(`  ${cls.padEnd(13)} ${geomean(ps.map((p) => mean(b[p]) / mean(o[p]))).toFixed(3)} (${ps.length})`);
  }
  const left = all.filter((p) => spread(p) > MAX);
  if (left.length) {
    console.log('  left out (counts, base then other; ratio):');
    for (const p of left) {
      console.log(`    ${p.padEnd(12)} ${base.counts[column][p].join('/').padEnd(24)} ${other.counts[column][p].join('/').padEnd(24)} ${(mean(b[p]) / mean(o[p])).toFixed(2)}`);
    }
  }
}
