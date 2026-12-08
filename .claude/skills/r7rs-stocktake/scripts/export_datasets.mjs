#!/usr/bin/env node
/**
 * Turns a stocktake's records -- the JSON lines `benchmarks/compare_r7rs.js --out` writes -- into
 * the four files the charts are drawn from: `times.csv` (each program's median milliseconds per
 * iteration under each column, blank where it did not run), `outcomes.csv` (what each cell came
 * to, and why), `columns.csv` (each column's name and kind) and `setup.json` (how it was
 * measured). The stocktake dashboard attaches these as its datasets, and `build_page.mjs` embeds
 * them in the standalone page. With `--history`, a fifth, `history.csv`: how each configuration of
 * ours has moved against Chez from one stocktake to the next, over every stocktake the index names
 * (`benchmarks/results/stocktakes.json`), worked out by `historyByClass` in
 * `benchmarks/lib/r7rs_compare.js`, as the comparison's report works it out.
 *
 * Each cell is the latest record for its program and column, as the comparison's own report takes
 * it, so cells measured again with `--again` replace the first measurement. Several files of records
 * are read as one, in the order given: a program measured on its own later -- `sjscompiler`, on
 * 2026-10-14 -- joins a stocktake without its records being copied into the stocktake's file. A
 * failure's reason has local file paths reduced to their file names: the files are published with
 * the charts.
 *
 * Usage:
 *   node export_datasets.mjs RECORDS.jsonl [MORE.jsonl ...] OUT_DIR [--machine "Apple M1 Pro, 10 cores, 16 GB, macOS"]
 *     [--history benchmarks/results/stocktakes.json]
 */

import fs from 'fs';
import path from 'path';

import { R7RS_BENCHMARKS } from '../../../../benchmarks/r7rs/manifest.js';
import { PROGRESSION } from '../../../../benchmarks/lib/r7rs_columns.js';
import { HISTORY_BASE, historyByClass, stocktakesFromIndex } from '../../../../benchmarks/lib/r7rs_compare.js';

const args = process.argv.slice(2);
const flag = (name) => {
  const i = args.indexOf(name);
  return i >= 0 ? args[i + 1] : null;
};
const positional = args.filter((a, i) => !a.startsWith('--') && !(i > 0 && ['--machine', '--history'].includes(args[i - 1])));
const recordsFiles = positional.slice(0, -1);
const outDir = positional[positional.length - 1];
if (recordsFiles.length === 0 || !outDir) {
  console.error('usage: node export_datasets.mjs RECORDS.jsonl [MORE.jsonl ...] OUT_DIR [--machine TEXT] [--history INDEX]');
  process.exit(2);
}

/**
 * Every column the charts know, in the order they show them: its label, whether it is ours, and
 * its kind -- interpreting, compiling as it runs, or compiling first -- and where it runs. A column
 * the comparison gains goes here too (and in `assets/page.html`'s short names); one that is not
 * here is shown under its own name, its kind unknown.
 * @type {Array<[string, string, string, string, string]>}
 */
const COLUMN_META = [
  ['sjs-main', "Scheme-JS: main's interpreter", 'ours', 'interpreter', 'V8'],
  ['sjs-pure', 'Scheme-JS: nothing compiled', 'ours', 'interpreter', 'V8'],
  ['sjs-libsrc', 'Scheme-JS: libraries from source', 'ours', 'interpreter', 'V8'],
  ['sjs-interp', 'Scheme-JS: program interpreted', 'ours', 'interpreter', 'V8'],
  ['sjs-tier', 'Scheme-JS: compiler tier', 'ours', 'adaptive', 'V8'],
  ['sjs-upfront', 'Scheme-JS: compiled up front', 'ours', 'compiled', 'V8'],
  ['sjs-ahead', 'Scheme-JS: built ahead of time', 'ours', 'compiled', 'V8'],
  ['gambit-gsi', 'Gambit: interpreter (gsi)', 'other', 'interpreter', 'native'],
  ['gambit-js', 'Gambit: compiled to JavaScript', 'other', 'compiled', 'V8'],
  ['gambit-c', 'Gambit: compiled to C', 'other', 'compiled', 'native'],
  ['racket', 'Racket CS: machine code', 'other', 'compiled', 'native'],
  ['racket-jit', 'Racket CS: JIT mode', 'other', 'adaptive', 'native'],
  ['racket-interp', 'Racket CS: interpreter mode', 'other', 'interpreter', 'native'],
  ['chez', 'Chez Scheme: compiled', 'other', 'compiled', 'native'],
  ['petite', 'Petite Chez: interpreter', 'other', 'interpreter', 'native'],
  ['chibi', 'Chibi: interpreter', 'other', 'interpreter', 'native'],
  ['guile', 'Guile: compiled (-O3)', 'other', 'adaptive', 'native'],
  ['guile-interp', 'Guile: interpreter', 'other', 'interpreter', 'native'],
  ['kawa', 'Kawa: compiled to JVM bytecode', 'other', 'adaptive', 'JVM'],
  ['hoot', 'Hoot: compiled to WebAssembly', 'other', 'compiled', 'V8'],
  ['biwascheme', 'BiwaScheme: interpreter', 'other', 'interpreter', 'V8'],
  ['lips', 'LIPS: interpreter', 'other', 'interpreter', 'V8'],
  ['plain-js', 'Plain JavaScript', 'other', 'compiled', 'V8'],
  // Each Scheme on JavaScript on each engine (`benchmarks/lib/r7rs_shell_columns.js`).
  ...[['node', 'V8'], ['sm', 'SpiderMonkey'], ['jsc', 'JavaScriptCore']].flatMap(([engine, host]) => [
    ['sjs-interp', 'Scheme-JS: program interpreted', 'ours', 'interpreter'],
    ['sjs-tier', 'Scheme-JS: compiler tier', 'ours', 'adaptive'],
    ['sjs-ahead', 'Scheme-JS: built ahead of time', 'ours', 'compiled'],
    ['gambit-js', 'Gambit: compiled to JavaScript', 'other', 'compiled'],
    ['hoot', 'Hoot: compiled to WebAssembly', 'other', 'compiled'],
    ['biwascheme', 'BiwaScheme: interpreter', 'other', 'interpreter'],
    ['lips', 'LIPS: interpreter', 'other', 'interpreter'],
    ['plain-js', 'Plain JavaScript', 'other', 'compiled']
  ].map(([family, label, who, kind]) => [`${family}-${engine}`, `${label}, on ${host}`, who, kind, host]))
];

/**
 * The suite's programs that are this project's rather than upstream's: `sjscompiler`, the compiler
 * itself (`benchmarks/r7rs/sjscompiler/make.scm`).
 * @type {string[]}
 */
const OUR_PROGRAMS = ['sjscompiler'];

/**
 * Which suite a program is of, as the manifest says: `modern` for the programs written for
 * Scheme-JS in the idioms R7RS and its SRFIs added, `canonical` for the rest.
 * @param {string} program - The program.
 * @returns {string}
 */
const suiteOf = (program) => R7RS_BENCHMARKS.find((b) => b.name === program)?.suite ?? 'canonical';

const records = recordsFiles.flatMap((file) => fs.readFileSync(file, 'utf8').split('\n').filter((l) => l.trim())
  .map((l) => JSON.parse(l)));
const sessions = records.filter((r) => r.type === 'session');
const cells = new Map();
const programs = [];
const workload = new Map();
for (const r of records) {
  if (r.type !== 'cell') continue;
  if (!workload.has(r.program)) { programs.push(r.program); workload.set(r.program, r.workload); }
  cells.set(`${r.program}/${r.column}`, r);
}
const present = new Set([...cells.values()].map((c) => c.column));
const known = COLUMN_META.filter(([id]) => present.has(id));
const unknown = [...present].filter((id) => !COLUMN_META.some(([m]) => m === id))
  .map((id) => [id, id, id.startsWith('sjs-') ? 'ours' : 'other', 'unknown', 'unknown']);
const columns = [...known, ...unknown];
const ids = columns.map(([id]) => id);

/** A CSV field, quoted when it must be. */
const field = (v) => {
  const s = v === null || v === undefined ? '' : String(v);
  return /[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s;
};
const csv = (rows) => rows.map((r) => r.map(field).join(',')).join('\n') + '\n';
/**
 * Milliseconds to four significant figures, as text without trailing zeros. A value exactly halfway
 * goes to the even digit, as Python's formatting rounds it, where `toPrecision` would round it up:
 * the datasets come out the same whichever made them. A tie keeps its four digits by taking off the
 * half unit of the fourth, not by cutting the fifth digit's character, which for 37025 would leave
 * 3702.
 */
const ms = (seconds) => {
  const x = seconds * 1000;
  const digits = x.toPrecision(100).replace(/e.*$/, '').replace(/\D/g, '').replace(/^0+/, '');
  const tie = /^\d{4}50*$/.test(digits) && Number(digits[3]) % 2 === 0;
  const halfUnit = 5 * 10 ** (Math.floor(Math.log10(Math.abs(x))) - 4);
  return String(Number(tie ? (x - halfUnit).toPrecision(4) : x.toPrecision(4)));
};
/** A reason with local paths reduced to file names, and BiwaScheme's call stacks dropped. */
const clean = (reason) => (reason ?? '')
  .replace(/(?:\/[^\s"']+)+\/([^/\s"']+)/g, '$1')
  .replace(/\s*\[(?:run-benchmark|run-r7rs-benchmark|\(anon\)|[\w.>-]+)(?:, [^\]]*)?\]/g, '')
  .trim().slice(0, 140);

const timeRows = [['program', 'class', 'suite', ...ids]];
for (const p of programs) {
  timeRows.push([p, workload.get(p), suiteOf(p), ...ids.map((c) => {
    const cell = cells.get(`${p}/${c}`);
    return cell && cell.seconds !== null && cell.seconds !== undefined ? ms(cell.seconds) : '';
  })]);
}

const outcomeRows = [['program', 'class', 'suite', 'column', 'status', 'reason', 'samples', 'spread']];
const tally = {};
for (const p of programs) {
  for (const c of ids) {
    const r = cells.get(`${p}/${c}`);
    if (!r) continue;
    let status;
    let why;
    if (r.refused) {
      status = 'no build';
      why = /ETIMEDOUT/.test(r.refused) ? 'the build did not finish within its time limit' : r.refused;
    } else if (r.incorrect) { status = 'wrong answer'; why = 'the program rejected its result'; }
    else if (r.seconds === null && /budget/.test(r.error ?? '')) { status = 'over budget'; why = r.error; }
    else if (r.seconds === null) { status = 'failed'; why = r.error; }
    else { status = 'ran'; why = ''; }
    tally[status] = (tally[status] ?? 0) + 1;
    outcomeRows.push([p, workload.get(p), suiteOf(p), c, status, clean(why), (r.samples ?? []).length,
      r.spread ? r.spread.toFixed(3) : '']);
  }
}

const columnRows = [['column', 'label', 'family', 'kind', 'host', 'order'], ...columns.map((c, i) => [...c, i])];

// How it was measured, from the sessions that wrote the records.
const days = [...new Set(sessions.map((s) => s.started.slice(0, 10)))].sort();
const last = sessions[sessions.length - 1] ?? {};
const machine = flag('--machine')
  ?? [last.machine, last.cores && `${last.cores} cores`, last.memoryGB && `${last.memoryGB} GB`, last.system]
    .filter(Boolean).join(', ');
const commits = [...new Set(sessions.map((s) => s.commit).filter(Boolean))];
const targets = [...new Set(sessions.map((s) => s.target).filter((t) => t > 0))].sort((a, b) => a - b);
const runLength = targets.length === 0 ? 'a second'
  : targets.length === 1 ? (targets[0] === 1 ? 'a second' : `${targets[0]} s`)
    : `${targets[0]} to ${targets[targets.length - 1]} s`;
// The load each run finished under, and the programs some cell of which was measured more than once.
const loads = records.filter((r) => r.type === 'run' && typeof r.load === 'number').map((r) => r.load)
  .sort((a, b) => a - b);
const quantile = (q) => loads[Math.floor(q * (loads.length - 1))].toFixed(1);
const cellCount = new Map();
for (const r of records) {
  if (r.type === 'cell') cellCount.set(`${r.program}/${r.column}`, (cellCount.get(`${r.program}/${r.column}`) ?? 0) + 1);
}
const again = new Set([...cellCount].filter(([, n]) => n > 1).map(([key]) => key.split('/')[0]));
const conditions = [
  loads.length ? `One machine, at a one-minute load average of ${quantile(0.5)} as the median run finished, `
    + `${quantile(0.9)} or less for nine runs in ten` : 'One machine',
  again.size ? `${again.size} program${again.size === 1 ? ' was' : 's were'} measured again, `
    + 'the later cells replacing the earlier' : ''
].filter(Boolean).join('; ');
const mains = [...new Set(sessions.map((s) => s.mainCommit).filter(Boolean))].map((c) => c.slice(0, 7));
const profile = last.profile ?? 'full';
const modern = programs.filter((p) => suiteOf(p) === 'modern').length;
const upstream = programs.filter((p) => !OUR_PROGRAMS.includes(p) && suiteOf(p) !== 'modern').length;
const withOurs = programs.some((p) => OUR_PROGRAMS.includes(p));
const modernText = modern > 0 ? `${modern} modern program${modern === 1 ? '' : 's'}, written for Scheme-JS in R7RS's newer idioms` : '';
const canonicalText = upstream === 0 ? (withOurs ? "Scheme-JS's compiler, sjscompiler" : '')
  : `ecraven/r7rs-benchmarks, ${upstream} programs${withOurs ? ", Scheme-JS's compiler as one more" : ''}`;
const suite = [canonicalText, modernText].filter(Boolean).join(', and ')
  + (upstream === 0 && modern === 0 && withOurs ? ' alone' : '');
const setup = [
  { key: 'measured', value: days.length <= 1 ? (days[0] ?? '') : `${days[0]} to ${days[days.length - 1]}` },
  { key: 'machine', value: machine },
  { key: 'host', value: `Node ${last.versions?.node ?? process.version}` },
  { key: 'suite', value: `${suite} (${profile} profile), the manifest's sizes` },
  { key: 'runs', value: String(records.filter((r) => r.type === 'run').length) },
  { key: 'method', value: `Each cell is the median of up to five runs, each calibrated to take about ${runLength}, the columns taking turns` },
  { key: 'conditions', value: conditions },
  { key: 'commits', value: `scheme-js ${commits.join(', ')}${mains.length ? `; main ${mains.join(', ')}` : ''}` }
];

// Ours from one stocktake to the next, when asked for: each point's ratio to four significant figures.
const historyIndex = flag('--history');
let historyRows = null;
if (historyIndex) {
  const readJsonl = (file) => fs.readFileSync(path.join(path.dirname(historyIndex), file), 'utf8').split('\n')
    .filter((l) => l.trim()).map((l) => JSON.parse(l));
  const stocktakes = stocktakesFromIndex(JSON.parse(fs.readFileSync(historyIndex, 'utf8')), readJsonl);
  historyRows = [['date', 'commit', 'suite', 'class', 'column', 'ratio', 'programs'],
    ...historyByClass(stocktakes, PROGRESSION, HISTORY_BASE).map((h) =>
      [h.date, h.commit, h.suite, h.class, h.column, String(Number(h.ratio.toPrecision(4))), h.programs])];
}

fs.mkdirSync(outDir, { recursive: true });
fs.writeFileSync(path.join(outDir, 'times.csv'), csv(timeRows));
fs.writeFileSync(path.join(outDir, 'outcomes.csv'), csv(outcomeRows));
fs.writeFileSync(path.join(outDir, 'columns.csv'), csv(columnRows));
fs.writeFileSync(path.join(outDir, 'setup.json'), `${JSON.stringify(setup, null, 2)}\n`);
if (historyRows) fs.writeFileSync(path.join(outDir, 'history.csv'), csv(historyRows));
console.log(`${programs.length} programs, ${columns.length} columns, ${outcomeRows.length - 1} cells:`
  + ` ${Object.entries(tally).map(([k, v]) => `${v} ${k}`).join(', ')}; written to ${outDir}`);
if (historyRows) console.log(`history.csv: ${historyRows.length - 1} points from ${historyIndex}`);
if (unknown.length) console.log(`columns with no entry in COLUMN_META, shown under their own names: ${unknown.map((c) => c[0]).join(', ')}`);
