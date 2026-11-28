// The runs of `benchmarks/run_tier.js` of this folder's two copies, side by
// side (`run.sh`).
//
//   node compare_tier.mjs BASE OTHER
//
// BASE and OTHER are comma-separated names of the records here, without
// `tier-` and `.json`: `A-1,A-2` and `B-1,B-2`. A program's time in a set of
// records is the mean of its times in them, each the best of three runs; a
// set's total is the sum over the programs that ran right in every record,
// both ways. Reported for each set: how many programs, the totals of the whole
// run and of compiling, and BASE's over OTHER's, above 1 faster.
import fs from 'node:fs';
import path from 'node:path';

const dir = path.dirname(new URL(import.meta.url).pathname);
const [baseNames, otherNames] = process.argv.slice(2).map((a) => a.split(','));

/**
 * Reads a set of records.
 * @param {string[]} names - The records, without `tier-` and `.json`.
 * @returns {Map<string, {set: string, ms: number[], compilingMs: number[], right: boolean}>}
 *   Each program's figures, by set and name.
 */
function read(names) {
  const programs = new Map();
  for (const name of names) {
    for (const r of JSON.parse(fs.readFileSync(path.join(dir, `tier-${name}.json`), 'utf8'))) {
      const key = `${r.set}/${r.name}`;
      const p = programs.get(key) ?? { set: r.set, ms: [], compilingMs: [], right: true };
      p.ms.push(r.ms);
      p.compilingMs.push(r.compilingMs);
      if (r.wrong || r.broken) p.right = false;
      programs.set(key, p);
    }
  }
  return programs;
}

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;
const base = read(baseNames);
const other = read(otherNames);
const sets = [...new Set([...base.values()].map((p) => p.set))];
console.log(`set          programs   total ms, ${baseNames.join('+')} / ${otherNames.join('+')}   ratio   compiling ms   ratio`);
for (const set of sets) {
  const keys = [...base.keys()].filter((k) => base.get(k).set === set && other.has(k)
    && base.get(k).right && other.get(k).right
    && base.get(k).ms.length === baseNames.length && other.get(k).ms.length === otherNames.length);
  const total = (m, field) => keys.reduce((sum, k) => sum + mean(m.get(k)[field]), 0);
  const [bt, ot, bc, oc] = [total(base, 'ms'), total(other, 'ms'), total(base, 'compilingMs'), total(other, 'compilingMs')];
  console.log(`${set.padEnd(12)} ${String(keys.length).padStart(8)}   ${bt.toFixed(0).padStart(8)} / ${ot.toFixed(0).padEnd(8)}  ${(bt / ot).toFixed(2)}x   ${bc.toFixed(0).padStart(6)} / ${oc.toFixed(0).padEnd(6)} ${(bc / oc).toFixed(2)}x`);
  const wrong = [...base.keys(), ...other.keys()].filter((k) => (base.get(k)?.set ?? other.get(k)?.set) === set
    && (!(base.get(k)?.right ?? true) || !(other.get(k)?.right ?? true)));
  if (wrong.length) console.log(`  not right in some record: ${[...new Set(wrong)].join(', ')}`);
}
