// Self time by function name (and, with -p, its caller), two profiles side by side.
//   node prof_by.mjs <dirA> <dirB> [N] [-p regex]
import fs from 'node:fs';
import path from 'node:path';
const args = process.argv.slice(2);
const pi = args.indexOf('-p');
const pat = pi >= 0 ? new RegExp(args[pi + 1]) : null;
const [da, db, n = '30'] = pi >= 0 ? args.slice(0, pi) : args;
function self(d) {
  const p = JSON.parse(fs.readFileSync(path.join(d, fs.readdirSync(d)[0]), 'utf8'));
  const byId = new Map(p.nodes.map((x) => [x.id, x]));
  const parent = new Map();
  for (const x of p.nodes) for (const c of x.children ?? []) parent.set(c, x.id);
  const c = new Map();
  for (const s of p.samples) c.set(s, (c.get(s) ?? 0) + 1);
  const dt = (p.endTime - p.startTime) / 1000 / p.samples.length;
  const o = new Map();
  for (const [id, k] of c) {
    const cf = byId.get(id).callFrame;
    let key = (cf.functionName || '(anon)').replace(/\$r\d*$/, '');
    if (pat) {
      if (!pat.test(key)) continue;
      const par = byId.get(parent.get(id))?.callFrame;
      key += ` <- ${(par?.functionName || '(anon)')}`;
    }
    o.set(key, (o.get(key) ?? 0) + k * dt);
  }
  return o;
}
const a = self(da), b = self(db);
const rows = [...new Set([...a.keys(), ...b.keys()])].map((k) => ({ k, a: a.get(k) ?? 0, b: b.get(k) ?? 0 }))
  .sort((x, y) => Math.max(y.a, y.b) - Math.max(x.a, x.b)).slice(0, Number(n));
for (const r of rows) console.log(r.a.toFixed(0).padStart(7), r.b.toFixed(0).padStart(7), (r.a / (r.b || 1)).toFixed(2).padStart(7), ' ', r.k);
