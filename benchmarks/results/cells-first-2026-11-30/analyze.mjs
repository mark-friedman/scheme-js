// A B B A for task 169, `node analyze.mjs run`: the earlier tree's time over the later's (above 1, B faster), by class per
// column for each pass, the programs that moved more than 3% the same way in both, and the codegen
// groups' baseline-subtracted nanoseconds.
import fs from 'node:fs';
const dir = process.argv[2];
const CLASSES = ['call', 'fixnum', 'bignum', 'flonum', 'list', 'vector', 'string', 'continuation'];
function cells(file) {
  const m = new Map();
  for (const l of fs.readFileSync(`${dir}/${file}`, 'utf8').trim().split('\n')) {
    const r = JSON.parse(l);
    if (r.type === 'cell') m.set(`${r.program}|${r.column}`, r);
  }
  return m;
}
const ok = (c) => c && !c.error && !c.incorrect && c.seconds > 0;
const gm = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
function compare(prefix) {
  const p1 = [cells(`${prefix}A-1.jsonl`), cells(`${prefix}B-1.jsonl`)];
  const p2 = [cells(`${prefix}A-2.jsonl`), cells(`${prefix}B-2.jsonl`)];
  const columns = [...new Set([...p1[0].values()].map((c) => c.column))];
  for (const col of columns) {
    const by = [{}, {}]; const per = new Map();
    for (const [i, [a, b]] of [p1, p2].entries()) {
      for (const [k, ca] of a) {
        const [prog, c] = k.split('|'); if (c !== col) continue;
        const cb = b.get(k); if (!ok(ca) || !ok(cb)) continue;
        const r = ca.seconds / cb.seconds;
        (by[i][ca.workload] ??= []).push(r);
        per.set(prog, [...(per.get(prog) ?? []), r]);
      }
    }
    console.log(`\n${col}`);
    for (const k of CLASSES) if (by[0][k]) console.log(`  ${k.padEnd(13)} ${gm(by[0][k]).toFixed(3)} ${gm(by[1][k] ?? [1]).toFixed(3)} (${by[0][k].length})`);
    const moved = [...per.entries()].filter(([, v]) => v.length === 2 && ((v[0] > 1.03 && v[1] > 1.03) || (v[0] < 0.97 && v[1] < 0.97)));
    console.log(`  moved: ${moved.map(([p, v]) => `${p} ${Math.sqrt(v[0] * v[1]).toFixed(2)} [${v[0].toFixed(2)}, ${v[1].toFixed(2)}]`).join(', ') || 'none'}`);
    const tri = per.get('triangl'); if (tri) console.log(`  triangl ${tri.map((x) => x.toFixed(3)).join(' ')}`);
  }
}
compare('');
if (fs.existsSync(`${dir}/engines-A-1.jsonl`)) compare('engines-');
const json = (f) => { const t = fs.readFileSync(`${dir}/${f}`, 'utf8'); return JSON.parse(t.slice(t.indexOf('\n{') + 1)); };
const cg = { A1: json('codegen-A-1.json'), B1: json('codegen-B-1.json'), B2: json('codegen-B-2.json'), A2: json('codegen-A-2.json') };
console.log('\ncodegen, compiled ns per call less the baseline: A-1 B-1 B-2 A-2');
for (const group of Object.keys(cg.A1)) {
  console.log(`  ${group}`);
  const base = (run) => cg[run][group].find((w) => w.label === 'baseline').compiled;
  for (const w of cg.A1[group]) {
    if (w.label === 'baseline') continue;
    const v = ['A1', 'B1', 'B2', 'A2'].map((run) => (cg[run][group].find((x) => x.label === w.label).compiled - base(run)).toFixed(1));
    console.log(`    ${w.label.slice(0, 60).padEnd(60)} ${v.join(' ')}`);
  }
}
