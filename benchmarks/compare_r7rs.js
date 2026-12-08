/**
 * Runs the canonical R7RS suite, and the modern programs beside it, under
 * configurations of this implementation and under other Scheme
 * implementations, and compares them.
 *
 * ## Why this exists
 *
 * Two reasons, and the second is the more valuable one.
 *
 * The obvious reason is standing: how far behind Gambit and Racket are we, on
 * programs nobody here chose. The less obvious reason is that cross-
 * implementation agreement is a **validity check on the benchmark itself**. If
 * a program is relatively expensive for us *and* relatively expensive for
 * Gambit and Racket, it is measuring something intrinsic to the program. If it
 * is expensive only for us, it is measuring our implementation -- also useful,
 * but a different claim, and one a single implementation's numbers cannot tell
 * apart. That distinction is exactly what the eight microbenchmarks in
 * `benchmarks/programs/` got wrong: they were accurate about our standing and
 * inaccurate about which optimizations help.
 *
 * These programs make the check sharper than the project's own Scheme could,
 * because `ecraven/r7rs-benchmarks` publishes results for more than twenty
 * implementations. A Gambit or Racket number that disagrees with the published
 * one is evidence about *this harness*, before it is evidence about anything
 * else.
 *
 * ## Columns
 *
 * Each configuration or implementation is a column, described in
 * `lib/r7rs_columns.js`: ours, from `main`'s interpreter to a program compiled
 * ahead of time, and the others -- Gambit, Racket in its three modes, Chez,
 * Petite Chez, Chibi, Guile, Kawa, BiwaScheme, LIPS and plain JavaScript.
 * `--columns` chooses them: `default`, the two of ours this script has always
 * measured beside Gambit, Racket and plain JavaScript; `stock`, every
 * configuration of ours a user can run beside every other Scheme; `engines`,
 * every Scheme on JavaScript on each of V8, SpiderMonkey and JavaScriptCore
 * (`lib/r7rs_shell_columns.js`); `browsers`, the same Schemes but BiwaScheme
 * and LIPS in Chrome, Firefox and Safari (`lib/r7rs_browser_columns.js`);
 * `browser-calibration`, the browsers' columns and the same Schemes on the
 * shells, to set each browser beside its engine's shell; `all`; or names.
 * `--only browsers` names the programs the browsers run.
 *
 * ## Measurement
 *
 * Every implementation is timed inside the Scheme program by
 * `run-r7rs-benchmark`, using R7RS `current-jiffy`, on the same source at the
 * same size, and reported per iteration. Repetition counts are **calibrated per
 * column** -- Racket's clock ticks a thousand times a second, so a count giving
 * an interpreter a second of work gives Racket one or two ticks, and a two-tick
 * measurement is not a measurement -- starting from the count a column of about
 * the same speed needed, where there is one (`HINTS`). Each column's clock is
 * asked, and a time it cannot resolve is labelled rather than assumed away.
 *
 * Every cell is measured more than once: the calibrating run, then more at the
 * same count, five in all when a run takes under ten seconds, three under a
 * minute, one beyond, the columns taking turns round by round so that a
 * machine's drift falls on all of them alike. A cell is its median, and its
 * spread -- the largest sample over the smallest -- is reported; above 1.15 the
 * cell is marked unsteady. A build -- Gambit's, Guile's, ours ahead of time --
 * is made once per program, before that program is timed.
 *
 * Everything is written to the `--out` file as it happens, a line of JSON
 * each, so that the figures can be analyzed again later in ways this script
 * does not: a `session` record of the machine, the versions, the commits and
 * each column's clock; a `build` record of each build, with its time and size
 * or why it was refused; a `run` record of **every run**, the calibrating ones
 * too -- its count, the total time the program printed, the time per
 * iteration, how long the process took, the load average, the lines the
 * program printed its result with, and what failed; and a `cell` record of
 * each finished cell, its samples and their median. `--resume` measures only
 * the cells the file lacks, so a run of hours survives being stopped, and with
 * `--again` measures the programs chosen again, whose new cells replace the old;
 * `--report-only FILE[,FILE...]` reports from such files, read as one, and `--markdown FILE` writes
 * the report as Markdown too. `--history INDEX` adds how each configuration of ours has moved against
 * Chez from one stocktake to the next, from every stocktake the index names
 * (`benchmarks/results/stocktakes.json`).
 *
 * Usage: node benchmarks/compare_r7rs.js [--profile default|full] [--target SECONDS]
 *          [--only name,name|browsers] [--columns default|stock|engines|browsers|browser-calibration|all|name,name]
 *          [--budget SECONDS]
 *          [--out FILE.jsonl] [--resume [--again]] [--report-only FILE.jsonl[,FILE.jsonl...]] [--markdown FILE.md]
 *          [--history stocktakes.json]
 *          [--main-src DIR] [--lips PATH] [--max-load N] [--probe]
 *          [--tiers interpreter,compiled] [--ours RUN_R7RS_OUTPUT]
 *
 * `--tiers` and `--ours` are as before the columns: with the default columns,
 * `--tiers` narrows ours to the interpreter (`sjs-libsrc`) or the compiled tier
 * (`sjs-upfront`), and `--ours` takes their figures from a saved `run_r7rs.js`
 * run instead of measuring them. `--lips` names LIPS's `bin/lips.js`, or the
 * environment variable `R7RS_LIPS` does, or else the `lips` on `PATH` is used. `--max-load N` is the one-minute
 * load average above which a program's figures are flagged as possibly slow
 * before it is measured; by default, half the cores.
 */

import { execFileSync, spawnSync } from 'child_process';
import fs from 'fs';
import os from 'os';
import path from 'path';
import { fileURLToPath } from 'url';

import { selectBenchmarks } from './r7rs/manifest.js';
import { calibrate, checkResolution } from './lib/r7rs_protocol.js';
import {
  COLUMNS as STOCK_COLUMNS, GROUPS as STOCK_GROUPS, PROGRESSION, hootInstall, makeProbeSuite, realPathOf
} from './lib/r7rs_columns.js';
import { ENGINE_GROUPS, ENGINE_HINTS, SHELL_COLUMNS, engineVersions } from './lib/r7rs_shell_columns.js';
import {
  BROWSERS, BROWSER_COLUMNS, BROWSER_GROUPS, BROWSER_HINTS, BROWSER_PROGRAMS, HEADED_BROWSERS, HEADED_COLUMNS, HEADED_HINTS,
  browserVersions, closeBrowsers
} from './lib/r7rs_browser_columns.js';

/**
 * Every column: the stock ones, then each JavaScript-based Scheme on each
 * engine, then in each browser, then in Chrome and Firefox with their windows.
 * @type {Array<Object>}
 */
const COLUMNS = [...STOCK_COLUMNS, ...SHELL_COLUMNS, ...BROWSER_COLUMNS, ...HEADED_COLUMNS];

/** Every group the report sets ours beside others in. @type {Array<Object>} */
const GROUPS = [...STOCK_GROUPS, ...ENGINE_GROUPS, ...BROWSER_GROUPS];
import { ensureSnapshot } from './lib/main_snapshot.js';
import {
  HISTORY_BASE, extractJsonResults, historyByClass, intervalsByClass, median, oursFromR7rsResults, rowsBySuite,
  rowsFromRecords, spread, stocktakesFromIndex, summarizeColumns
} from './lib/r7rs_compare.js';

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), '..');

const args = process.argv.slice(2);
const valueOf = (flag, fallback) => {
  const i = args.indexOf(flag);
  return i >= 0 ? args[i + 1] : fallback;
};

const PROFILE = valueOf('--profile', 'default');
const TARGET = parseFloat(valueOf('--target', '1.0'));
const ONLY = valueOf('--only', null);
const BUDGET = parseFloat(valueOf('--budget', '180'));
const OUT = valueOf('--out', null);
const RESUME = args.includes('--resume');
const REPORT_ONLY = valueOf('--report-only', null);
const MARKDOWN = valueOf('--markdown', null);
const HISTORY = valueOf('--history', null);
// One program runs at a time, on one core: until about half the cores are
// busy, it has a core to itself, and its compiler and collector threads more.
const MAX_LOAD = parseFloat(valueOf('--max-load', String(os.cpus().length / 2)));
const PROBE = args.includes('--probe');
const TIERS = valueOf('--tiers', null);
const AGAIN = args.includes('--again');
const OURS_FROM = valueOf('--ours', null);

/** Above this, a cell's samples disagree too much for its median to be trusted. */
const UNSTEADY = 1.15;

/** The columns each `--columns` set names. @type {Object<string, string[]>} */
const COLUMN_SETS = {
  default: ['sjs-libsrc', 'sjs-upfront', 'gambit-gsi', 'racket', 'gambit-js', 'gambit-c', 'plain-js'],
  stock: ['sjs-main', 'sjs-pure', 'sjs-interp', 'sjs-tier', 'sjs-upfront', 'sjs-ahead',
    'gambit-gsi', 'gambit-js', 'gambit-c', 'racket', 'racket-jit', 'racket-interp', 'chez', 'petite',
    'chibi', 'guile', 'guile-interp', 'kawa', 'hoot', 'biwascheme', 'lips', 'plain-js'],
  engines: SHELL_COLUMNS.map((c) => c.name),
  browsers: [...BROWSER_COLUMNS, ...HEADED_COLUMNS].map((c) => c.name),
  // Each browser's column beside its Scheme on the engine's shell, run
  // together, program by program, so that each pair sees the same machine;
  // and Chrome and Firefox with their windows beside them headless, on the
  // programs the headed columns run.
  'browser-calibration': [...SHELL_COLUMNS.filter((c) => BROWSER_COLUMNS.some((b) => b.family === c.family))
    .map((c) => c.name), ...BROWSER_COLUMNS.map((c) => c.name), ...HEADED_COLUMNS.map((c) => c.name)],
  all: COLUMNS.map((c) => c.name)
};

/** `--tiers`' names for the two columns of ours it has always measured. */
const TIER_COLUMNS = { interpreter: 'sjs-libsrc', compiled: 'sjs-upfront' };

/**
 * Where a column's calibration starts: from a column of about the same speed
 * already calibrated on the same program, its count times a factor chosen to
 * fall short, since a count too small costs a short run and one too large a
 * long one.
 * @type {Object<string, [string, number]>}
 */
const HINTS = {
  'sjs-interp': ['sjs-libsrc', 0.5],
  'sjs-pure': ['sjs-interp', 0.5],
  'sjs-libsrc': ['sjs-interp', 0.5],
  'sjs-main': ['sjs-interp', 0.2],
  'sjs-tier': ['sjs-upfront', 0.3],
  'sjs-ahead': ['sjs-upfront', 0.7],
  'racket-jit': ['racket', 0.3],
  'racket-interp': ['racket', 0.02],
  'petite': ['chez', 0.05],
  'chibi': ['chez', 0.02],
  'guile-interp': ['guile', 0.02],
  'gambit-js': ['gambit-c', 0.05],
  'gambit-gsi': ['gambit-c', 0.01],
  'lips': ['biwascheme', 0.2],
  ...ENGINE_HINTS,
  ...BROWSER_HINTS,
  ...HEADED_HINTS
};

/**
 * The columns to measure.
 * @returns {Array<Object>}
 */
function selectedColumns() {
  let names = valueOf('--columns', 'default');
  names = COLUMN_SETS[names] ?? names.split(',');
  if (TIERS !== null && valueOf('--columns', 'default') === 'default') {
    const ours = TIERS.split(',').map((t) => TIER_COLUMNS[t]);
    names = [...ours, ...names.filter((n) => !Object.values(TIER_COLUMNS).includes(n))];
  }
  const unknown = names.filter((n) => !COLUMNS.some((c) => c.name === n));
  if (unknown.length > 0) throw new Error(`no column ${unknown.join(', ')}: ${COLUMNS.map((c) => c.name).join(', ')}`);
  return COLUMNS.filter((c) => names.includes(c.name));
}

/**
 * How many samples a cell takes, from how long one run of it took: five for a
 * short run, fewer for a long one, whose own length smooths what one sample of
 * a short run cannot.
 * @param {number} seconds - The run's total time.
 * @returns {number}
 */
const samplesFor = (seconds) => (seconds < 10 ? 5 : seconds < 60 ? 3 : 1);

/**
 * The columns in the order they are calibrated: each one a hint starts from
 * after the column it starts from.
 * @param {Array<Object>} columns - The columns.
 * @returns {Array<Object>}
 */
function calibrationOrder(columns) {
  const sources = new Set(Object.values(HINTS).map(([source]) => source));
  return [...columns.filter((c) => sources.has(c.name)), ...columns.filter((c) => !sources.has(c.name))];
}

/**
 * Some versions of the implementations, as each reports itself, for the record.
 * @returns {Object<string, string>}
 */
function versions() {
  const ask = (command, commandArgs, pick = (lines) => lines[0]) => {
    const ran = spawnSync(command, commandArgs, { encoding: 'utf8', timeout: 30000 });
    return pick(`${ran.stdout ?? ''}${ran.stderr ?? ''}`.trim().split('\n')) ?? '';
  };
  const { lips, biwas } = ctxTemplate();
  return {
    node: process.version,
    gambit: ask('gsi', ['-v']),
    racket: ask('racket', ['--version']),
    // Racket's R7RS is a package of its own, which names no version: its checksum identifies it.
    racketR7rs: ask('raco', ['pkg', 'show', '--full-checksum', 'r7rs'],
      (lines) => lines.find((l) => /^\s*r7rs\s/.test(l))?.trim().replace(/\s+/g, ' ')),
    chez: ask('chez', ['--version']),
    chibi: ask('chibi-scheme', ['-V']),
    guile: ask('guile', ['--version']),
    kawa: ask('kawa', ['--version']),
    // Kawa's speed is the JVM's as much as its own, and its launcher chooses the JVM.
    kawaJvm: ask('kawa', ['-e', '(display (string-append "Java " (java.lang.System:getProperty "java.version") ", "'
      + ' (java.lang.System:getProperty "java.vm.name")))']),
    biwascheme: ask(process.execPath, [biwas ?? '', '--version']),
    // LIPS reports itself as a list of features, its release one line of it.
    lips: lips ? ask(process.execPath, [lips, '--version'], (lines) => lines.find((l) => l.startsWith('(release'))) : '',
    // Hoot names its version in its tree; its runtime's speed is the engine's.
    hoot: (() => { const hoot = hootInstall(); return hoot ? `${hoot.version} (${hoot.tree})` : ''; })(),
    ...engineVersions(),
    ...(selectedColumns().some((c) => [...BROWSERS, ...HEADED_BROWSERS].some((b) => b.key === c.engine)) ? browserVersions() : {})
  };
}

/**
 * The context every column is given: a scratch directory, the budget, and
 * where `main`'s tree, LIPS and BiwaScheme are.
 * @returns {Object}
 */
function ctxTemplate() {
  return {
    budget: BUDGET,
    lips: valueOf('--lips', process.env.R7RS_LIPS ?? realPathOf('lips')),
    biwas: (() => {
      try {
        return fs.realpathSync(execFileSync('which', ['biwas'], { encoding: 'utf8', stdio: 'pipe' }).trim());
      } catch {
        return null;
      }
    })()
  };
}

/**
 * The records an earlier run wrote, if any.
 * @param {string} file - The file.
 * @returns {Array<Object>}
 */
function readRecords(file) {
  if (!fs.existsSync(file)) return [];
  return fs.readFileSync(file, 'utf8').split('\n').filter((l) => l.trim()).map((l) => JSON.parse(l));
}

/**
 * Measures one program under every column, writing each cell's record.
 * @param {Object} bench - Manifest entry.
 * @param {Array<Object>} columns - The usable columns.
 * @param {Object} ctx - The columns' context.
 * @param {Set<string>} done - The cells already measured, as `program/column`.
 * @param {function(Object): void} write - Writes a record.
 * @returns {Array<Object>} The records of the cells measured now.
 */
function measureProgram(bench, columns, ctx, done, write) {
  const cells = new Map();
  const base = (column) => ({
    type: 'cell', program: bench.name, workload: bench.workload, column: column.name, params: bench.params,
    ...(bench.inMeans === false ? { inMeans: false } : {})
  });
  for (const column of columns) {
    if (done.has(`${bench.name}/${column.name}`)) continue;
    if (column.supports && !column.supports(bench)) continue;
    const start = performance.now();
    const state = column.prepare(bench, ctx);
    const prepareMs = performance.now() - start;
    if (state.refused || state.buildMs !== undefined || prepareMs > 1000) {
      write({
        type: 'build', program: bench.name, column: column.name, at: new Date().toISOString(), wallMs: prepareMs,
        refused: state.refused ?? null, buildMs: state.buildMs ?? null, bytes: state.bytes ?? null
      });
    }
    if (state.refused) {
      write({ ...base(column), seconds: null, refused: state.refused });
      continue;
    }
    cells.set(column.name, { column, state, samples: [], count: 0, wanted: 0, error: null, incorrect: false, extra: {} });
  }
  // Every run, the calibrating ones too, is written as it is made, raw: its
  // count, its total time as the program printed it, how long the process
  // took, and the lines that printed it. A cell's figure is made from these.
  // A run that reports an error alongside its time -- a configuration that
  // was not the one named, a procedure the compiler failed on -- is written
  // with its time, and is not a measurement.
  const runOnce = (cell, count, phase) => {
    const result = cell.column.run(cell.state, bench, count, ctx);
    const measured = result.error ? { ...result, seconds: null } : result;
    write({
      type: 'run', program: bench.name, workload: bench.workload, column: cell.column.name, phase, count,
      at: new Date().toISOString(), load: os.loadavg()[0],
      seconds: result.seconds ?? null, perIteration: result.seconds > 0 ? result.seconds / count : null,
      incorrect: Boolean(result.incorrect), error: result.error ?? null, wallMs: result.wallMs ?? null,
      status: result.status ?? null, lines: result.lines ?? [], stderr: result.stderr ?? null, ...extraOf(result)
    });
    return measured;
  };
  // Calibration, each column from a hint where it has one.
  for (const column of calibrationOrder(columns)) {
    const cell = cells.get(column.name);
    if (!cell) continue;
    const hint = HINTS[column.name];
    const source = hint && cells.get(hint[0]);
    const start = source && source.count > 0 && source.samples.length > 0 ? Math.floor(source.count * hint[1]) : 1;
    // A program that ignores its count is run at one, the count it does.
    const c = bench.ignoresCount
      ? calibrate((count) => runOnce(cell, count, 'calibrate'), TARGET, null, 0, 1)
      : calibrate((count) => runOnce(cell, count, 'calibrate'), TARGET, null, 4, start);
    cell.count = c.count;
    cell.incorrect = Boolean(c.result.incorrect);
    cell.error = c.unmeasurable ? 'below clock resolution' : (c.result.error ?? null);
    cell.extra = extraOf(c.result);
    if (c.seconds !== null && c.seconds > 0) {
      cell.samples.push(c.seconds);
      cell.wanted = samplesFor(c.seconds * c.count);
    }
  }
  // More samples, the columns taking turns.
  const order = [...cells.values()];
  for (let round = 1; round < 5; round++) {
    for (let i = 0; i < order.length; i++) {
      const cell = order[(i + round) % order.length];
      if (cell.samples.length === 0 || cell.samples.length >= cell.wanted || cell.error) continue;
      const result = runOnce(cell, cell.count, 'sample');
      if (result.seconds !== null && result.seconds > 0) cell.samples.push(result.seconds / cell.count);
      else cell.error = result.error ?? (result.incorrect ? 'a later run answered wrongly' : 'a later run gave no time');
    }
  }
  const records = [];
  for (const cell of cells.values()) {
    const seconds = cell.samples.length > 0 ? median(cell.samples) : null;
    const resolution = cell.column.resolution ?? ctx.clocks[cell.column.name] ?? null;
    const check = seconds !== null && resolution !== null ? checkResolution(seconds * cell.count, resolution) : null;
    const record = {
      ...base(cell.column), seconds, samples: cell.samples, count: cell.count,
      spread: spread(cell.samples), incorrect: cell.incorrect, error: cell.error,
      lowResolution: check !== null && !check.ok ? check.message : null,
      ...(cell.state.buildMs !== undefined ? { buildMs: cell.state.buildMs, bytes: cell.state.bytes } : {}),
      ...cell.extra
    };
    write(record);
    records.push(record);
  }
  return records;
}

/**
 * What of a run's result is worth keeping beside its time: what the tier
 * compiled and how long it took, and what the configuration checks found.
 * @param {Object} result - A column's result.
 * @returns {Object}
 */
function extraOf(result) {
  const extra = {};
  if (typeof result.compilingMs === 'number' && result.compilingMs > 0) extra.compilingMs = result.compilingMs;
  if (typeof result.compiled === 'number') extra.compiled = result.compiled;
  if (typeof result.definitions === 'number') extra.definitions = result.definitions;
  if (result.checks) extra.checks = result.checks;
  return extra;
}

/**
 * Our cells from a saved `run_r7rs.js` run, as `--ours` takes them.
 * @param {Array<Object>} benchmarks - The programs.
 * @param {Array<Object>} columns - The columns measured.
 * @param {function(Object): void} write - Writes a record.
 * @returns {Set<string>} The cells written, as `program/column`.
 */
function oursFromFile(benchmarks, columns, write) {
  const results = extractJsonResults(fs.readFileSync(OURS_FROM, 'utf8'));
  const saved = oursFromR7rsResults(results);
  const written = new Set();
  for (const bench of benchmarks) {
    const row = saved.get(bench.name) ?? {};
    for (const [tier, name] of Object.entries(TIER_COLUMNS)) {
      if (!columns.some((c) => c.name === name)) continue;
      const seconds = row[tier] ?? null;
      write({
        type: 'cell', program: bench.name, workload: bench.workload, column: name, seconds,
        samples: seconds === null ? [] : [seconds], count: null, spread: null, incorrect: false,
        error: seconds === null ? `not in ${path.basename(OURS_FROM)}` : null,
        ...(bench.inMeans === false ? { inMeans: false } : {})
      });
      written.add(`${bench.name}/${name}`);
    }
  }
  return written;
}

// =============================================================================
// The report
// =============================================================================

/**
 * A time per iteration, in milliseconds, for a table.
 * @param {number|null} seconds - Seconds.
 * @returns {string}
 */
const ms = (seconds) => (seconds === null || seconds === undefined ? '--'
  : (seconds * 1000).toFixed(seconds < 0.001 ? 4 : seconds < 0.01 ? 3 : seconds < 1 ? 2 : 0));

/**
 * What a cell shows when it has no time, or a mark beside its time.
 * @param {Object|undefined} cell - The cell's record.
 * @returns {string}
 */
function cellText(cell) {
  if (cell === undefined) return '';
  if (cell.refused) return cell.refused.startsWith('refused') ? 'refused' : 'no build';
  if (cell.incorrect) return 'wrong';
  if (cell.seconds === null) return /budget/.test(cell.error ?? '') ? 'over' : 'failed';
  return ms(cell.seconds) + ((cell.spread ?? 1) > UNSTEADY || cell.lowResolution ? '*' : '');
}

/**
 * A ratio for a table: how many times, to two places, to one above ten, and
 * to two significant figures below a tenth.
 * @param {Object|undefined} s - A summary entry.
 * @returns {string}
 */
const times = (x) => (x >= 10 ? x.toFixed(1) : x >= 0.1 ? x.toFixed(2) : x.toPrecision(2));
const ratio = (s, interval) => (s === undefined ? '' : `${times(s.geometricMean)}x`
  + (interval ? ` [${times(interval.low)}-${times(interval.high)}]` : '') + ` (${s.programs})`);

/**
 * Every stocktake an index names, each read as its own comparison, its files
 * named relative to the index.
 * @param {string} index - The index's path (`benchmarks/results/stocktakes.json`).
 * @returns {Array<Object>} As `stocktakesFromIndex` gives them.
 */
function readStocktakes(index) {
  return stocktakesFromIndex(JSON.parse(fs.readFileSync(index, 'utf8')),
    (file) => readRecords(path.join(path.dirname(index), file)));
}

/**
 * The report, as Markdown, from the records.
 * @param {Array<Object>} records - Every record.
 * @param {Array<Object>|null} [stocktakes] - Every stocktake, oldest first, as
 *   `readStocktakes` gives them, to follow ours from one to the next; none
 *   leaves that section out.
 * @returns {string}
 */
function report(records, stocktakes = null) {
  const rows = rowsFromRecords(records);
  const sessions = records.filter((r) => r.type === 'session');
  const columnNames = COLUMNS.map((c) => c.name).filter((name) => rows.some((r) => r.cells[name]));
  const label = (name) => COLUMNS.find((c) => c.name === name)?.label ?? name;
  const classes = [...new Set(rows.map((r) => r.workload))];
  const lines = [];
  const table = (head, body) => {
    lines.push(`| ${head.join(' | ')} |`, `|${head.map(() => '---').join('|')}|`);
    for (const row of body) lines.push(`| ${row.join(' | ')} |`);
    lines.push('');
  };

  lines.push('## Setup', '');
  for (const s of sessions) {
    const memory = s.memoryGB ? `, ${s.memoryGB} GB` : '';
    const system = s.system ? `, ${s.system}` : '';
    lines.push(`- ${s.started}: ${s.machine}, ${s.cores} cores${memory}${system}, load ${s.load.map((l) => l.toFixed(2)).join(' ')}; `
      + `profile ${s.profile}, target ${s.target} s, budget ${s.budget} s; commit ${s.commit}`
      + (s.mainCommit ? `, main ${s.mainCommit}` : '') + (s.gscShim ? `; gcc shim ${s.gscShim}` : ''));
  }
  const last = sessions[sessions.length - 1];
  if (last?.versions) {
    lines.push('', ...Object.entries(last.versions).filter(([, v]) => v).map(([k, v]) => `- ${k}: ${v}`));
  }
  // A session that measured some columns again names only their clocks, so the
  // clocks are every session's, a later one's replacing an earlier's.
  const clocks = Object.assign({}, ...sessions.map((s) => s.clocks ?? {}));
  if (Object.keys(clocks).length > 0) {
    lines.push('', `- clocks (jiffies/s): ${Object.entries(clocks).map(([k, v]) => `${k} ${v ?? '?'}`).join(', ')}`);
  }
  lines.push('');

  lines.push('## Coverage', '', 'Of the programs each column was given: run, answered wrongly, failed, '
    + 'over the budget, refused by a build or not built, and how many runs were unsteady (spread above '
    + `${UNSTEADY}) or below the clock's resolution.`, '');
  table(['column', 'what', 'ran', 'wrong', 'failed', 'over', 'refused', 'unsteady'],
    columnNames.map((name) => {
      const cells = rows.map((r) => r.cells[name]).filter(Boolean);
      const count = (pred) => cells.filter(pred).length;
      return [name, label(name), count((c) => c.seconds !== null && !c.incorrect), count((c) => c.incorrect),
        count((c) => c.seconds === null && !c.incorrect && !c.refused && !/budget/.test(c.error ?? '')),
        count((c) => /budget/.test(c.error ?? '')), count((c) => c.refused),
        count((c) => (c.spread ?? 1) > UNSTEADY || c.lowResolution)];
    }));

  // Ours beside theirs, group by group, and our configurations one after
  // another: over the canonical programs, over the modern ones, and over both,
  // each class apart in each, when the records have both suites.
  const comparisons = (of, depth) => {
    const heading = '#'.repeat(depth);
    const classesOf = [...new Set(of.map((r) => r.workload))];
    for (const group of GROUPS) {
      const ours = group.ours.filter((n) => columnNames.includes(n));
      const theirs = group.theirs.filter((n) => columnNames.includes(n));
      if (ours.length === 0 || theirs.length === 0) continue;
      lines.push(`${heading} ${group.title}`, '', `Ours over theirs, by class: above 1, ours is slower. ${group.about}. `
        + 'Each figure is a geometric mean over the programs both columns ran, how many in parentheses, '
        + 'and in brackets a 95% interval for it from each cell\'s own samples, resampled: the noise between '
        + 'runs, not the choice of programs.', '');
      for (const one of ours) {
        const summary = summarizeColumns(of, [one], theirs);
        const intervals = intervalsByClass(of, [one], theirs);
        const pick = (list, workload, t) => list.find((s) => s.workload === workload && s.reference === t);
        lines.push(`**${one}** (${label(one)})`, '');
        table(['class', ...theirs], classesOf.map((workload) => [workload,
          ...theirs.map((t) => ratio(pick(summary, workload, t), pick(intervals, workload, t)))]));
      }
    }
    const steps = PROGRESSION.filter((n) => columnNames.includes(n));
    if (steps.length > 1) {
      lines.push(`${heading} Our progression`, '', 'How many times faster each configuration is than the one before it, '
        + 'by class: the earlier time over the later, with a 95% interval from the cells\' samples.', '');
      const pairs = steps.slice(1).map((later, i) => [steps[i], later]);
      table(['class', ...pairs.map(([a, b]) => `${a} -> ${b}`), `${steps[0]} -> ${steps[steps.length - 1]}`],
        classesOf.map((workload) => [workload,
          ...[...pairs, [steps[0], steps[steps.length - 1]]].map(([earlier, later]) =>
            ratio(summarizeColumns(of, [earlier], [later]).find((s) => s.workload === workload),
              intervalsByClass(of, [earlier], [later]).find((s) => s.workload === workload)))]));
    }
  };
  const suites = rowsBySuite(rows);
  if (suites.length < 2) {
    comparisons(rows, 2);
  } else {
    const about = {
      canonical: ['The canonical programs', 'The programs of the canonical R7RS suite, written before R7RS, and '
        + 'this implementation\'s compiler as a program.'],
      modern: ['The modern programs', 'The programs written for this implementation in the idioms R7RS and its '
        + 'SRFIs added -- records, case-lambda, multiple values, promises, hash tables, SRFI 152\'s strings, '
        + 'SRFI 241\'s match -- which the canonical programs do not use. What R7RS-small lacks each Scheme\'s '
        + 'glue gives, from its own libraries where it has them.']
    };
    for (const [suite, of] of suites) {
      lines.push(`## ${about[suite][0]}`, '', about[suite][1], '');
      comparisons(of, 3);
    }
    lines.push('## Both suites together', '', 'The same comparisons over every program, canonical and modern, '
      + 'each class still apart.', '');
    comparisons(rows, 3);
  }

  // Ours from one stocktake to the next, against a base that has held still.
  if (stocktakes && stocktakes.length > 0) {
    const history = historyByClass(stocktakes, PROGRESSION, HISTORY_BASE);
    const ours = PROGRESSION.filter((n) => history.some((h) => h.column === n));
    const baseVersions = [...new Set(stocktakes.map((s) => s.versions[HISTORY_BASE]).filter(Boolean))];
    const base = `\`${HISTORY_BASE}\``;
    const versionText = baseVersions.length === 1
      ? `${base} was version ${baseVersions[0]} in every one, so a line moves only when ours does.`
      : `${base} changed version (${stocktakes.map((s) => `${s.date} ${s.versions[HISTORY_BASE] ?? '?'}`)
        .join(', ')}): a step where it changed may be its, not ours.`;
    lines.push('## Scheme-JS over time', '', `Each configuration of ours, its time over ${base}'s `
      + `(${label(HISTORY_BASE)}), class by class, at each of the ${stocktakes.length} stocktakes: a geometric mean `
      + `over the programs, how many in parentheses. ${versionText} Each step from one stocktake to the next is measured over the `
      + 'programs both have, so a program joining, or measured wrongly once, moves no line, and each line ends at '
      + 'the latest stocktake\'s own figure.', '');
    const views = [...new Set(history.map((h) => h.suite))];
    for (const view of views) {
      if (views.length > 1) {
        lines.push(`### ${view === 'both' ? 'Both suites together' : `The ${view} programs`}`, '');
      }
      const of = history.filter((h) => h.suite === view);
      for (const cls of [...new Set(of.map((h) => h.class))]) {
        lines.push(`**${cls}**`, '');
        const dates = stocktakes.filter((s) => of.some((h) => h.class === cls && h.date === s.date));
        table(['stocktake', 'commit', ...ours], dates.map((s) => [s.date, s.commit ?? '', ...ours.map((column) => {
          const h = of.find((p) => p.class === cls && p.column === column && p.date === s.date);
          return h ? `${times(h.ratio)}x (${h.programs})` : '';
        })]));
      }
    }
  }

  // Each Scheme in each browser against itself on the engine's shell, and in
  // Chrome: whether the shells stand for the browsers, and how far Firefox and
  // Safari are from the browser most users run.
  const againstItself = (title, about, pairsOf, browsers = BROWSERS) => {
    const sections = browsers.map((b) => [b, pairsOf(b).filter(([x, y]) => columnNames.includes(x) && columnNames.includes(y))])
      .filter(([, pairs]) => pairs.length > 0);
    if (sections.length === 0) return;
    lines.push(`## ${title}`, '', `${about} Geometric means over the programs both ran, how many in parentheses, `
      + 'with a 95% interval from the cells\' samples.', '');
    for (const [b, pairs] of sections) {
      lines.push(`**${b.label}**`, '');
      table(['Scheme', ...classes], pairs.map(([x, y]) => [x.slice(0, -b.key.length - 1),
        ...classes.map((workload) => ratio(summarizeColumns(rows, [x], [y]).find((s) => s.workload === workload),
          intervalsByClass(rows, [x], [y]).find((s) => s.workload === workload)))]));
    }
  };
  const familiesIn = (b) => [...BROWSER_COLUMNS, ...HEADED_COLUMNS].filter((c) => c.engine === b.key);
  againstItself('Each browser against its engine\'s shell',
    'Each Scheme\'s time in the browser over its time on the shell of the browser\'s engine -- Chrome over '
    + 'V8 under Node, Firefox over SpiderMonkey\'s shell, Safari over JavaScriptCore\'s: above 1, slower in the '
    + 'browser. Steady across classes, the shells stand for the browsers.',
    (b) => familiesIn(b).map((c) => [c.name, `${c.family}-${b.shell}`]));
  againstItself('Each browser against Chrome',
    'Each Scheme\'s time in Firefox or Safari over its time in Chrome: above 1, slower than in Chrome.',
    (b) => (b.key === 'chrome' ? [] : familiesIn(b).map((c) => [c.name, `${c.family}-chrome`])));
  againstItself('Headed against headless',
    'Each Scheme\'s time in Chrome or Firefox with its windows over its time in the same browser headless, on one '
    + 'program of each class: above 1, slower headed. Near 1 everywhere, the headless figures stand for the browsers users see.',
    (b) => familiesIn(b).map((c) => [c.name, `${c.family}-${b.headless}`]), HEADED_BROWSERS);

  lines.push('## Every program', '', 'Milliseconds per iteration, the median of each cell\'s samples; '
    + `\`*\` marks a cell whose samples spread more than ${UNSTEADY} or whose run its clock could not resolve. `
    + 'A program kept out of the means is in italics.', '');
  for (const [suite, of] of suites) {
    if (suites.length > 1) lines.push(`### The ${suite} programs`, '');
    table(['program', 'class', ...columnNames], of.map((row) => [
      row.inMeans === false ? `*${row.name}*` : row.name, row.workload,
      ...columnNames.map((name) => cellText(row.cells[name]))]));
  }

  const problems = rows.flatMap((row) => columnNames.map((name) => [row, name, row.cells[name]])
    .filter(([, , c]) => c && (c.refused || c.incorrect || c.seconds === null)))
    .map(([row, name, c]) => `- ${row.name} under ${name}: ${c.refused ?? (c.incorrect ? 'answered wrongly' : c.error)}`);
  if (problems.length > 0) lines.push('## What did not run', '', ...problems, '');
  return lines.join('\n');
}

// =============================================================================
// Running
// =============================================================================

/**
 * Entry point.
 * @returns {void}
 */
function main() {
  if (REPORT_ONLY) {
    // Several files, separated by commas, are read as one: a column measured
    // afterwards joins a stocktake's report without its records being copied
    // into the stocktake's file.
    const text = report(REPORT_ONLY.split(',').flatMap((file) => readRecords(file)), HISTORY && readStocktakes(HISTORY));
    console.log(text);
    if (MARKDOWN) fs.writeFileSync(MARKDOWN, text);
    return;
  }
  let benchmarks = selectBenchmarks(PROFILE);
  if (ONLY) {
    const wanted = new Set(ONLY === 'browsers' ? BROWSER_PROGRAMS : ONLY.split(','));
    benchmarks = benchmarks.filter((b) => wanted.has(b.name));
  }
  const columns = selectedColumns();
  const ctx = { ...ctxTemplate(), dir: fs.mkdtempSync(path.join(os.tmpdir(), 'scheme-r7rs-compare-')) };
  ctx.probeSuite = makeProbeSuite(ctx.dir);
  let mainCommit = null;
  if (columns.some((c) => c.name === 'sjs-main')) {
    const snapshot = ensureSnapshot('main', valueOf('--main-src', null));
    ctx.mainSrc = snapshot.dir;
    mainCommit = snapshot.commit;
  }

  const usability = new Map(columns.map((c) => [c.name, c.available(ctx)]));
  const usable = columns.filter((c) => usability.get(c.name) === true);
  ctx.clocks = Object.fromEntries(usable.map((c) => [c.name, c.clock(ctx)]));

  const modern = benchmarks.filter((b) => b.suite === 'modern').length;
  console.log(`R7RS suite across implementations -- profile '${PROFILE}', ${benchmarks.length - modern} canonical programs`
    + (modern > 0 ? ` and ${modern} modern` : ''));
  for (const column of columns) {
    const why = usability.get(column.name);
    console.log(`  ${column.name.padEnd(14)} ${column.label}`
      + (why === true ? `: clock ${ctx.clocks[column.name]?.toLocaleString() ?? '?'} jiffies/s`
        + (column.resolution ? `, resolving 1/${column.resolution.toLocaleString()} s` : '') : `: NOT AVAILABLE (${why})`));
  }
  if (ctx.gscShim) console.log(`  gsc builds with ${ctx.gscShim}`);
  if (PROBE) {
    closeBrowsers();
    fs.rmSync(ctx.dir, { recursive: true, force: true });
    return;
  }

  const records = OUT && RESUME ? readRecords(OUT) : [];
  if (OUT && !RESUME && fs.existsSync(OUT)) throw new Error(`${OUT} exists: --resume to go on with it`);
  const write = (record) => {
    records.push(record);
    if (OUT) fs.appendFileSync(OUT, `${JSON.stringify(record)}\n`);
  };
  write({
    type: 'session', started: new Date().toISOString(), profile: PROFILE, target: TARGET, budget: BUDGET,
    machine: os.cpus()[0]?.model ?? os.arch(), cores: os.cpus().length,
    memoryGB: Math.round(os.totalmem() / 2 ** 30), system: `${os.type()} ${os.release()}`, load: os.loadavg(),
    commit: execFileSync('git', ['rev-parse', '--short', 'HEAD'], { cwd: ROOT, encoding: 'utf8' }).trim(),
    mainCommit, gscShim: ctx.gscShim ?? null, versions: versions(), clocks: ctx.clocks,
    columns: usable.map((c) => c.name), unavailable: Object.fromEntries([...usability].filter(([, v]) => v !== true))
  });
  // With `--again`, the programs chosen are measured again even where the file
  // has them, and the new cells replace the old in the report.
  const done = new Set(records.filter((r) => r.type === 'cell' && !(AGAIN && benchmarks.some((b) => b.name === r.program)))
    .map((r) => `${r.program}/${r.column}`));
  if (OURS_FROM) for (const key of oursFromFile(benchmarks, usable, write)) done.add(key);

  console.log('');
  // Each column as wide as its name, and at least fourteen, with a space before it.
  const width = (c) => Math.max(14, c.name.length + 1);
  console.log(`  ${'program'.padEnd(12)} ${'class'.padEnd(13)}${usable.map((c) => c.name.padStart(width(c))).join('')}   (ms per iteration)`);
  try {
    for (const bench of benchmarks) {
      if (os.loadavg()[0] > MAX_LOAD) {
        console.log(`  (load ${os.loadavg()[0].toFixed(2)} is above ${MAX_LOAD}: the next figures may be slow)`);
      }
      measureProgram(bench, usable, ctx, done, write);
      const cells = Object.fromEntries(records.filter((r) => r.type === 'cell' && r.program === bench.name)
        .map((r) => [r.column, r]));
      console.log(`  ${bench.name.padEnd(12)} ${bench.workload.padEnd(13)}`
        + usable.map((c) => cellText(cells[c.name]).padStart(width(c))).join(''));
    }
  } finally {
    closeBrowsers();
    fs.rmSync(ctx.dir, { recursive: true, force: true });
  }

  const text = report(records, HISTORY && readStocktakes(HISTORY));
  console.log('');
  console.log(text);
  if (MARKDOWN) fs.writeFileSync(MARKDOWN, text);
}

main();
