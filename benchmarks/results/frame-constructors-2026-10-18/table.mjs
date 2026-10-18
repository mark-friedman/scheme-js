// Before and after, per program and column: each side's geometric mean over
// its runs, the speed-up, and per workload class the geometric mean of the
// speed-ups. Classes are never pooled.
import fs from 'fs';
const dir = process.argv[2];
const sides = { before: (process.env.BEFORE ?? 'suite-head-1,suite-head-2').split(','), after: (process.env.AFTER ?? 'suite-new-1,suite-new-2').split(',') };
const classOf = {};
const cells = (name) => {
  const out = {};
  if (!fs.existsSync(`${dir}/${name}.jsonl`)) return out;
  for (const l of fs.readFileSync(`${dir}/${name}.jsonl`, 'utf8').trim().split('\n')) {
    const r = JSON.parse(l);
    if (r.type === 'cell' && typeof r.seconds === 'number' && !r.error && !r.incorrect) {
      out[`${r.program}/${r.column}`] = r.seconds * 1000;
      classOf[r.program] = r.workload;
    }
  }
  return out;
};
const geo = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
const runs = Object.fromEntries([...sides.before, ...sides.after].map((n) => [n, cells(n)]));
const keys = [...new Set(Object.values(runs).flatMap((c) => Object.keys(c)))];
const verbose = process.argv.includes('--programs');
for (const column of ['sjs-tier', 'sjs-upfront', 'sjs-ahead']) {
  const byClass = {};
  const rows = [];
  for (const k of keys.filter((k) => k.endsWith('/' + column))) {
    const b = sides.before.map((n) => runs[n][k]).filter(Boolean), a = sides.after.map((n) => runs[n][k]).filter(Boolean);
    if (!b.length || !a.length) continue;
    const program = k.split('/')[0];
    const r = geo(b) / geo(a);
    (byClass[classOf[program]] ??= []).push(r);
    rows.push([program, b, a, r]);
  }
  if (!rows.length) continue;
  console.log(`--- ${column}`);
  console.log(Object.entries(byClass).map(([c, xs]) => `${c} ${geo(xs).toFixed(2)}x (${xs.length})`).join(', '));
  rows.sort((p, q) => q[3] - p[3]);
  const show = verbose ? rows : [...rows.slice(0, 8), ...rows.slice(-4)];
  for (const [p, b, a, r] of show)
    console.log('  ' + p.padEnd(13), b.map((x) => x.toPrecision(4)).join(' ').padStart(18), a.map((x) => x.toPrecision(4)).join(' ').padStart(18), `${r.toFixed(2)}x`.padStart(7));
}
