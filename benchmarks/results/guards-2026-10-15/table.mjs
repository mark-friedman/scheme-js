/**
 * @fileoverview Task 126, before and after: for each program and column, each side's geometric mean over
 * its two runs, and the speed-up.
 *
 *   node table.mjs <records-dir>
 */
import fs from 'fs';
const dir = process.argv[2];
const sides = { before: ['base-1', 'base-2'], after: ['new-1', 'new-2'] };
const cells = (name) => {
  const out = {};
  if (!fs.existsSync(`${dir}/${name}.jsonl`)) return out;
  for (const l of fs.readFileSync(`${dir}/${name}.jsonl`, 'utf8').trim().split('\n')) {
    const r = JSON.parse(l);
    if (r.type === 'cell' && r.seconds !== null) out[`${r.program}/${r.column}`] = r.seconds * 1000;
  }
  return out;
};
const geo = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
const runs = Object.fromEntries([...sides.before, ...sides.after].map((n) => [n, cells(n)]));
const keys = [...new Set(Object.values(runs).flatMap((c) => Object.keys(c)))].sort();
const ratios = {};
for (const column of ['sjs-ahead', 'sjs-upfront']) {
  console.log(`--- ${column}`);
  for (const k of keys.filter((k) => k.endsWith('/' + column))) {
    const b = sides.before.map((n) => runs[n][k]).filter(Boolean), a = sides.after.map((n) => runs[n][k]).filter(Boolean);
    if (!b.length || !a.length) { console.log(k.padEnd(28), 'missing'); continue; }
    const r = geo(b) / geo(a);
    (ratios[column] ??= []).push(r);
    console.log(k.split('/')[0].padEnd(14), b.map((x) => x.toPrecision(4)).join(' ').padStart(20), a.map((x) => x.toPrecision(4)).join(' ').padStart(20), `${r.toFixed(2)}x`.padStart(8));
  }
  if (ratios[column]) console.log('geomean'.padEnd(55), `${geo(ratios[column]).toFixed(2)}x`);
}
