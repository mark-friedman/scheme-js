// Three versions, two rounds each: per column, each program's time in each
// version (geometric mean of its rounds), and each version over the first,
// with per-class geometric means. Classes are never pooled.
import fs from 'fs';
const dir = process.argv[2];
const versions = ['base', 'v1', 'v2'];
const classOf = {};
const cells = (name) => {
  const out = {};
  if (!fs.existsSync(`${dir}/${name}.jsonl`)) return out;
  for (const l of fs.readFileSync(`${dir}/${name}.jsonl`, 'utf8').trim().split('\n')) {
    const r = JSON.parse(l);
    if (r.type === 'cell' && typeof r.seconds === 'number' && !r.error && !r.incorrect) {
      out[`${r.program}/${r.column}`] = r.seconds * 1000; classOf[r.program] = r.workload;
    }
  }
  return out;
};
const geo = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
const runs = Object.fromEntries(versions.map((v) => [v, [cells(`${v}-1`), cells(`${v}-2`)]]));
for (const column of ['sjs-tier', 'sjs-ahead']) {
  console.log(`--- ${column}         ` + versions.map((v) => v.padStart(9)).join('') + '   v1/base  v2/base');
  const byClass = {};
  const keys = Object.keys(runs.base[0]).filter((k) => k.endsWith('/' + column)).sort();
  for (const k of keys) {
    const t = versions.map((v) => geo(runs[v].map((c) => c[k]).filter(Boolean)));
    const p = k.split('/')[0];
    const s1 = t[0] / t[1], s2 = t[0] / t[2];
    (byClass[classOf[p]] ??= [[], []]);
    byClass[classOf[p]][0].push(s1); byClass[classOf[p]][1].push(s2);
    console.log('  ' + p.padEnd(10) + `(${classOf[p]})`.padEnd(10) + t.map((x) => x.toPrecision(4).padStart(9)).join('') + `${s1.toFixed(2)}x`.padStart(9) + `${s2.toFixed(2)}x`.padStart(9));
  }
  for (const [c, [a, b]] of Object.entries(byClass)) console.log(`  ${c.padEnd(12)} v1 ${geo(a).toFixed(2)}x  v2 ${geo(b).toFixed(2)}x  (${a.length})`);
}
const sets = {};
for (const v of versions) for (const r of [1, 2]) {
  const f = `${dir}/sets-${v}-${r}.json`;
  if (!fs.existsSync(f)) continue;
  for (const row of JSON.parse(fs.readFileSync(f, 'utf8'))) {
    const s = ((sets[row.set] ??= {})[v] ??= { ms: [], comp: [] });
    if (s.ms.length < r) { s.ms.push(0); s.comp.push(0); }
    s.ms[r - 1] += row.ms; s.comp[r - 1] += row.compilingMs;
  }
}
for (const [set, s] of Object.entries(sets))
  console.log(set.padEnd(10) + versions.map((v) => s[v] ? `${v} ${s[v].ms.map((x) => x.toFixed(0)).join('/')} (compiling ${s[v].comp.map((x) => x.toFixed(0)).join('/')})` : '').join('  '));
