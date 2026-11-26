// Task 146: each budget's time beside the current budget's, by program and by
// class, under the tier and built ahead of time, from run.sh's records.
//
//   node compare.mjs [DIR] [--exclude b4096-2,...]
//
// A program's time at a budget is the mean of its two passes' cells, each the
// median of its samples; its ratio is the current budget's time over that
// time, so above 1 is faster. A class's ratio is the geometric mean of its
// programs'. Programs whose two passes at the current budget differ by more
// than 5% are marked unsteady, and those that move by more than that at any
// budget are listed. `--exclude` leaves out the named runs: the second pass
// at 4,096 slots ran on the battery's last 9% and was 5-7% slower than its
// first throughout, where the two passes at 16,384 agree to 0.2%.
import fs from 'node:fs';
import path from 'node:path';

const args = process.argv.slice(2);
const at = args.indexOf('--exclude');
const excluded = new Set(at >= 0 ? args.splice(at, 2)[1].split(',') : []);
const dir = args[0] ?? path.dirname(new URL(import.meta.url).pathname);
const BUDGETS = [65536, 16384, 4096, 1024];
const BASE = 65536;
const COLUMNS = ['sjs-tier', 'sjs-ahead'];

/** cells[budget][column][program] = [seconds per pass...]; classes[program] = workload. */
const cells = {};
const classes = {};
for (const budget of BUDGETS) {
  cells[budget] = {};
  for (const pass of [1, 2]) {
    const file = path.join(dir, `b${budget}-${pass}.jsonl`);
    if (excluded.has(`b${budget}-${pass}`) || !fs.existsSync(file)) continue;
    for (const line of fs.readFileSync(file, 'utf8').trim().split('\n')) {
      const r = JSON.parse(line);
      if (r.type !== 'cell' || r.error || r.incorrect || !(r.seconds > 0)) continue;
      classes[r.program] = r.workload;
      ((cells[budget][r.column] ??= {})[r.program] ??= []).push(r.seconds);
    }
  }
}

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;
const geomean = (xs) => Math.exp(mean(xs.map(Math.log)));
const pct = (x) => `${x.toFixed(2)}`;

for (const column of COLUMNS) {
  const base = cells[BASE][column] ?? {};
  const programs = Object.keys(base).sort();
  console.log(`\n## ${column}\n`);
  console.log(`| class | ${BUDGETS.filter((b) => b !== BASE).join(' | ')} |`);
  console.log(`|---|${BUDGETS.filter((b) => b !== BASE).map(() => '---').join('|')}|`);
  const byClass = {};
  for (const p of programs) (byClass[classes[p]] ??= []).push(p);
  const rows = Object.keys(byClass).sort();
  for (const cls of [...rows, 'all']) {
    const ps = cls === 'all' ? programs : byClass[cls];
    const ratios = BUDGETS.filter((b) => b !== BASE).map((b) => {
      const rs = ps.filter((p) => cells[b][column]?.[p]).map((p) => mean(base[p]) / mean(cells[b][column][p]));
      return rs.length ? `${pct(geomean(rs))} (${rs.length})` : '-';
    });
    console.log(`| ${cls} | ${ratios.join(' | ')} |`);
  }
  console.log('\nPrograms moving more than 5% at some budget (base ms; ratio at each smaller budget):\n');
  for (const p of programs) {
    const b0 = mean(base[p]);
    const unsteady = base[p].length > 1 && Math.max(...base[p]) / Math.min(...base[p]) > 1.05;
    const ratios = BUDGETS.filter((b) => b !== BASE).map((b) => (cells[b][column]?.[p] ? b0 / mean(cells[b][column][p]) : NaN));
    if (ratios.some((r) => Math.abs(r - 1) > 0.05)) {
      console.log(`  ${p.padEnd(12)} ${classes[p].padEnd(8)} ${(b0 * 1000).toFixed(3).padStart(9)} ms  `
        + ratios.map((r) => (Number.isNaN(r) ? '  -  ' : pct(r))).join('  ') + (unsteady ? '  (unsteady at the base)' : ''));
    }
  }
}
