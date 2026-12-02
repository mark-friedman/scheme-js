// Prints, from `run_tier.js --json`'s records under two copies X and Y, run
// X Y Y X (run2.sh's tier-A-1, tier-B-2, tier-B-3 and tier-A-4; run5.sh's
// tier-C-1, tier-D-2, tier-D-3 and tier-C-4): for each set, the geometric
// mean over its programs of X's time over Y's (above 1, Y faster) -- the
// whole run with the tier, the part of it spent compiling, and the run
// without the tier -- each program's time the lesser of its copy's two runs;
// how many programs either copy ran wrongly or not at all; and the programs
// that moved most in the whole run.
//   node tier_summary.mjs <dir> [X Y]     (X and Y A and B unless given)
import fs from 'fs';
import path from 'path';

const dir = process.argv[2] ?? 'run2';
const read = (name) => JSON.parse(fs.readFileSync(path.join(dir, `tier-${name}.json`), 'utf8'));
const [X, Y] = [process.argv[3] ?? 'A', process.argv[4] ?? 'B'];
const copies = { A: [read(`${X}-1`), read(`${X}-4`)], B: [read(`${Y}-2`), read(`${Y}-3`)] };
const key = (r) => `${r.set} ${r.name}`;

/** Each program's least time in a field over a copy's runs, or null if a run was wrong or broken. */
function least(copy, field) {
  const out = new Map();
  for (const run of copies[copy]) {
    for (const r of run) {
      const bad = r.wrong || r.broken || typeof r[field] !== 'number';
      const prev = out.get(key(r));
      if (bad) out.set(key(r), null);
      else if (prev !== null) out.set(key(r), prev === undefined ? r[field] : Math.min(prev, r[field]));
    }
  }
  return out;
}

const geomean = (xs) => Math.exp(xs.reduce((s, x) => s + Math.log(x), 0) / xs.length);
const sets = [...new Set(copies.A[0].map((r) => r.set))];
console.log(`| set | programs | whole run ${X}/${Y} | compiling ${X}/${Y} | without the tier ${X}/${Y} | wrong or broken |`);
console.log('|---|---|---|---|---|---|');
const fields = ['ms', 'compilingMs', 'noTierMs'];
const tables = Object.fromEntries(fields.map((f) => [f, { A: least('A', f), B: least('B', f) }]));
for (const set of [...sets, 'all']) {
  const keys = [...tables.ms.A.keys()].filter((k) => set === 'all' || k.startsWith(`${set} `));
  const bad = keys.filter((k) => tables.ms.A.get(k) === null || tables.ms.B.get(k) === null).length;
  const cells = fields.map((f) => {
    const ratios = keys.map((k) => [tables[f].A.get(k), tables[f].B.get(k)]).filter(([a, b]) => a > 0 && b > 0)
      .map(([a, b]) => a / b);
    return ratios.length ? geomean(ratios).toFixed(3) : '--';
  });
  console.log(`| ${set} | ${keys.length} | ${cells.join(' | ')} | ${bad} |`);
}

console.log(`\nMoved most in the whole run (${X}/${Y}):\n`);
const moved = [...tables.ms.A.keys()].map((k) => [k, tables.ms.A.get(k), tables.ms.B.get(k)])
  .filter(([, a, b]) => a > 0 && b > 0).map(([k, a, b]) => [k, a, b, a / b]).sort((x, y) => y[3] - x[3]);
for (const [k, a, b, r] of [...moved.slice(0, 8), ...moved.slice(-8)]) {
  console.log(`  ${k}: ${a.toFixed(1)} ms against ${b.toFixed(1)} ms, ${r.toFixed(3)}`);
}
