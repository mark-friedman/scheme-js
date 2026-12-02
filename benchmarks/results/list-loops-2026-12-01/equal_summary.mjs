// Prints, from equal.mjs's records: for each program and column, each copy's
// median time an iteration over the rounds, in milliseconds, and the first
// copy's time over each other's (above 1, the other faster), with each
// copy's spread, the slowest round over the fastest.
//   node equal_summary.mjs <records.jsonl>
import fs from 'fs';

const records = fs.readFileSync(process.argv[2], 'utf8').split('\n').filter(Boolean).map((l) => JSON.parse(l));
const names = Object.keys(records.find((r) => r.type === 'session').copies);
const runs = records.filter((r) => r.type === 'run');
const median = (xs) => { const s = [...xs].sort((a, b) => a - b); return s[Math.floor(s.length / 2)]; };
const keys = [...new Set(runs.map((r) => `${r.program} ${r.column}`))];
const [first, ...others] = names;

console.log(`| program | column | count | ${names.map((n) => `${n} ms`).join(' | ')} | `
  + `${others.map((n) => `${first}/${n}`).join(' | ')} | ${names.map((n) => `${n} spread`).join(' | ')} |`);
console.log(`|${'---|'.repeat(3 + names.length * 2 + others.length)}`);
for (const key of keys) {
  const [program, column] = key.split(' ');
  const each = names.map((copy) => {
    const rs = runs.filter((r) => r.program === program && r.column === column && r.copy === copy);
    const ok = rs.filter((r) => r.seconds).map((r) => (r.seconds / r.count) * 1000);
    return { ms: ok.length ? median(ok) : null, spread: ok.length ? Math.max(...ok) / Math.min(...ok) : null,
      count: rs[0]?.count };
  });
  const fmt = (x) => (x === null ? 'failed' : x < 0.01 ? x.toFixed(5) : x.toFixed(3));
  const ratios = each.slice(1).map((o) => (each[0].ms && o.ms ? (each[0].ms / o.ms).toFixed(3) : '--'));
  console.log(`| ${program} | ${column} | ${each[0].count} | ${each.map((e) => fmt(e.ms)).join(' | ')} | `
    + `${ratios.join(' | ')} | ${each.map((e) => e.spread?.toFixed(3) ?? '--').join(' | ')} |`);
}
