/**
 * Task 172's ceiling, summarized: for each program and variant, the median of
 * its runs, and the speed-up over no switch (no switch's median over the
 * variant's), with the spread of each (largest run over smallest).
 *
 *   node summarize.mjs <out.jsonl>
 */
import fs from 'fs';
const rows = fs.readFileSync(process.argv[2], 'utf8').split('\n').filter(Boolean).map((l) => JSON.parse(l));
const runs = rows.filter((r) => r.type === 'run');
const errors = runs.filter((r) => r.seconds === null);
const median = (xs) => { const s = [...xs].sort((a, b) => a - b); const m = s.length >> 1; return s.length % 2 ? s[m] : (s[m - 1] + s[m]) / 2; };
const programs = [...new Set(runs.map((r) => r.program))];
const variants = [...new Set(runs.map((r) => r.variant))].filter((v) => v !== 'base');
const geo = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
const cells = {};
for (const p of programs) {
  cells[p] = {};
  for (const v of ['base', ...variants]) {
    const xs = runs.filter((r) => r.program === p && r.variant === v && r.seconds !== null).map((r) => r.seconds);
    if (xs.length) cells[p][v] = { median: median(xs), spread: Math.max(...xs) / Math.min(...xs), n: xs.length };
  }
}
const builds = rows.filter((r) => r.type === 'build');
const count = (p) => builds.find((b) => b.program === p)?.count;
console.log(`| program | count | ms an iteration, no switch | ${variants.join(' | ')} | spread, no switch |`);
console.log(`|---|---|---|${variants.map(() => '---|').join('')}---|`);
const speedups = Object.fromEntries(variants.map((v) => [v, []]));
for (const p of programs) {
  const b = cells[p].base;
  const f = (v) => { const c = cells[p][v]; if (!c || !b) return '--'; const s = b.median / c.median; if (p !== 'fib') speedups[v].push(s); return `${s.toFixed(2)}x`; };
  console.log(`| ${p} | ${count(p)} | ${(1000 * b.median / count(p)).toPrecision(3)} | ${variants.map(f).join(' | ')} | ${b.spread.toFixed(2)} |`);
}
console.log(`\nGeometric mean over the programs but fib: ${variants.map((v) => `${v} ${geo(speedups[v]).toFixed(3)}x (${speedups[v].length})`).join(', ')}`);
if (errors.length) console.log(`\n${errors.length} runs failed:`, errors.map((e) => `${e.program}/${e.variant}: ${e.error}`).join('; '));
const loads = runs.map((r) => r.load);
console.log(`load ${Math.min(...loads).toFixed(1)}-${Math.max(...loads).toFixed(1)}, median ${median(loads).toFixed(1)}`);
