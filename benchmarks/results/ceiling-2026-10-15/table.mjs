/**
 * @fileoverview The closed world's ceiling as a table: for each program, the
 * baselines' median ms per iteration, and each switch set's speed-up over the
 * baselines' geometric mean (WRONG where the program's own check failed, which
 * an unsound switch may cause), then plain JavaScript's and Chez's, and each
 * switch set's geometric mean over the programs it ran correctly.
 *
 *   node table.mjs <records-dir> <switch-set>...
 */
import fs from 'fs';

const dir = process.argv[2];
const configs = process.argv.slice(3);
const baselines = ['base', 'base-again', 'base-third', 'base-fourth'];

/**
 * A record file's cells, by program and column.
 * @param {string} name - The record file's name, less `.jsonl`.
 * @returns {Object<string, Object>}
 */
function cells(name) {
  const out = {};
  if (!fs.existsSync(`${dir}/${name}.jsonl`)) return out;
  for (const line of fs.readFileSync(`${dir}/${name}.jsonl`, 'utf8').trim().split('\n')) {
    const r = JSON.parse(line);
    if (r.type === 'cell') out[`${r.program}/${r.column}`] = r;
  }
  return out;
}

/**
 * The geometric mean of some positive numbers.
 * @param {number[]} xs
 * @returns {number}
 */
const geomean = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);

/**
 * A cell's ms per iteration, or null where it has no time.
 * @param {Object} [r]
 * @returns {number|null}
 */
const ms = (r) => (r && r.seconds !== null ? r.seconds * 1000 : null);

/**
 * A time, to three significant figures or so.
 * @param {number|null} x
 * @returns {string}
 */
const f = (x) => (x === null ? '—' : x >= 100 ? x.toFixed(0) : x >= 1 ? x.toFixed(2) : x.toPrecision(3));

const all = Object.fromEntries([...baselines, ...configs].map((c) => [c, cells(c)]));
const programs = [...new Set(Object.keys(all.base).map((k) => k.split('/')[0]))];
const geo = {};
console.log(['program', 'class', ...baselines, ...configs, 'plain-js', 'chez'].map((s) => s.padStart(14)).join(''));
for (const p of programs) {
  const base = geomean(baselines.map((c) => ms(all[c][`${p}/sjs-ahead`])).filter((x) => x !== null));
  const row = [p, all.base[`${p}/sjs-ahead`]?.workload ?? '', ...baselines.map((c) => f(ms(all[c][`${p}/sjs-ahead`])))];
  for (const c of configs) {
    const r = all[c][`${p}/sjs-ahead`];
    const v = ms(r);
    row.push(v === null ? (r?.refused ? 'refused' : r?.incorrect ? 'WRONG' : r ? 'failed' : '—') : `${(base / v).toFixed(2)}x`);
    if (v !== null) (geo[c] ??= []).push(base / v);
  }
  for (const other of ['plain-js', 'chez']) {
    const v = ms(all.base[`${p}/${other}`]);
    row.push(v === null ? '—' : `${(base / v).toFixed(2)}x`);
  }
  console.log(row.map((s) => String(s).padStart(14)).join(''));
}
console.log('geomean'.padStart(14) + ' '.repeat(14 * (1 + baselines.length))
  + configs.map((c) => (geo[c] ? `${geomean(geo[c]).toFixed(2)}x` : '—').padStart(14)).join(''));
