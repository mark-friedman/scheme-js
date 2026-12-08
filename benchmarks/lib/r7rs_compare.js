/**
 * @fileoverview Arithmetic for comparing scheme-js-4 with other Scheme
 * implementations on the canonical R7RS suite.
 *
 * Kept apart from `compare_r7rs.js`, which runs processes, so that it can be
 * unit tested -- in the browser as well as Node, which is why nothing here
 * imports a Node module. A ratio upside down, or a failed run averaged in as
 * if it were a time, would produce a table that looks like a result and is not
 * one.
 */

import { R7RS_BENCHMARKS } from '../r7rs/manifest.js';

/**
 * Which suite each program of the manifest is of: `'modern'` for the programs
 * written in the idioms R7RS and its SRFIs added, `'canonical'` for the rest.
 * Taken from the manifest by name, so that records written before programs
 * had suites say the same.
 * @type {Map<string, string>}
 */
const SUITES = new Map(R7RS_BENCHMARKS.map((b) => [b.name, b.suite ?? 'canonical']));

/**
 * The programs of the manifest that do their work once whatever the repetition
 * count. A cell of one timed at a count above one had its time divided by a
 * count the program never used, as `equal`'s cells were in the first stocktake
 * before the harness ran it at a count of one.
 * @type {Set<string>}
 */
const IGNORES_COUNT = new Set(R7RS_BENCHMARKS.filter((b) => b.ignoresCount).map((b) => b.name));

/**
 * The line `run_r7rs.js` prints before its machine-readable results. Anything
 * before it is the human-readable report.
 * @type {string}
 */
export const RESULTS_MARKER = '--- JSON Results ---';

/**
 * Reads the JSON results out of everything `run_r7rs.js` printed.
 *
 * Lets a comparison reuse a run already made -- scheme-js-4 in both tiers takes
 * far longer than the reference implementations, and nothing about the
 * references changes when our code does.
 *
 * @param {string} text - The complete output of a `run_r7rs.js` run.
 * @returns {Object} The parsed results: `{profile, target, rows, byClass}`.
 * @throws {Error} If the output has no results section.
 */
export function extractJsonResults(text) {
  const at = text.indexOf(RESULTS_MARKER);
  if (at < 0) {
    throw new Error(`no "${RESULTS_MARKER}" section: not the output of run_r7rs.js, `
      + 'or the run did not finish');
  }
  return JSON.parse(text.slice(at + RESULTS_MARKER.length));
}

/**
 * Indexes `run_r7rs.js` results by program.
 *
 * @param {{rows: Array<Object>}} results - Parsed `run_r7rs.js` results.
 * @returns {Map<string, {interpreter: (number|null), compiled: (number|null)}>}
 *   Seconds per iteration in each tier, null where that run failed.
 */
export function oursFromR7rsResults(results) {
  const ours = new Map();
  for (const row of results.rows) {
    ours.set(row.name, {
      interpreter: row.interpretedSeconds ?? null,
      compiled: row.compiledSeconds ?? null
    });
  }
  return ours;
}

/**
 * Geometric mean of a list of ratios.
 *
 * Geometric rather than arithmetic, because an arithmetic mean over ratios is
 * dominated by whichever entry is largest.
 *
 * @param {number[]} values - Positive ratios.
 * @returns {number|null} The geometric mean, or null if the list is empty.
 */
export function geometricMean(values) {
  if (values.length === 0) return null;
  return Math.exp(values.reduce((acc, v) => acc + Math.log(v), 0) / values.length);
}

/**
 * Summarizes, per workload class, how each of our tiers compares with each
 * reference implementation.
 *
 * Each figure is the geometric mean over the class's programs of our time
 * divided by the reference's, so above 1 means slower than the reference.
 * A program is left out of a figure when either side has no time -- a failed
 * or unmeasurable run is not a time, and a class with no program left gets no
 * figure at all rather than a misleading one.
 *
 * @param {Array<{name: string, workload: string,
 *   ours: Object<string, (number|null)>, refs: Object<string, (number|null)>}>} rows
 *   Seconds per iteration, keyed by tier and by reference.
 * @param {string[]} tiers - Which of our tiers to report, e.g. `['compiled']`.
 * @param {string[]} references - Which references to report.
 * @returns {Array<{workload: string, tier: string, reference: string,
 *   geometricMean: number, min: number, max: number, programs: number}>}
 *   One entry per class, tier and reference that has any data, classes in the
 *   order their programs first appear.
 */
export function summarizeByClass(rows, tiers, references) {
  const classes = [...new Set(rows.map((r) => r.workload))];
  const summary = [];
  for (const workload of classes) {
    for (const tier of tiers) {
      for (const reference of references) {
        const ratios = rows
          .filter((r) => r.workload === workload)
          .map((r) => [r.ours[tier], r.refs[reference]])
          .filter(([ours, ref]) => ours > 0 && ref > 0)
          .map(([ours, ref]) => ours / ref);
        if (ratios.length === 0) continue;
        summary.push({
          workload, tier, reference,
          geometricMean: geometricMean(ratios),
          min: Math.min(...ratios),
          max: Math.max(...ratios),
          programs: ratios.length
        });
      }
    }
  }
  return summary;
}

/**
 * The median of a cell's samples.
 * @param {number[]} values - The samples.
 * @returns {number|null} The median, or null if there are none.
 */
export function median(values) {
  if (values.length === 0) return null;
  const sorted = [...values].sort((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return sorted.length % 2 === 1 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2;
}

/**
 * How far apart a cell's samples are: the largest over the smallest. A cell
 * whose samples disagree by more than a few percent is reported as unsteady,
 * since its median may be a machine's mood rather than the program's.
 * @param {number[]} values - The samples.
 * @returns {number|null} The ratio, or null with fewer than two samples.
 */
export function spread(values) {
  if (values.length < 2) return null;
  const least = Math.min(...values);
  return least > 0 ? Math.max(...values) / least : null;
}

/**
 * The comparison's table, from the records it writes as each cell is measured
 * (`compare_r7rs.js --out`): one row per program, in the order met, with each
 * column's latest record -- a run resumed measures a cell again only when it
 * had none, but a cell measured twice keeps the later. A row is kept out of
 * the means when one of its latest cells says so: a program measured again,
 * once it measures something, is back in them. A cell whose first runs were
 * timed and a later one failed keeps its samples and its error in the record,
 * and is failed in the table, its time null: a program that cannot finish its
 * runs on a column has no time there. So has a cell of a program that ignores
 * its repetition count, timed at a count above one.
 * @param {Array<Object>} records - The records; those not of a cell are skipped.
 * @returns {Array<{name: string, workload: string, suite: string, inMeans: boolean,
 *   cells: Object<string, Object>}>}
 */
export function rowsFromRecords(records) {
  const rows = new Map();
  for (const record of records) {
    if (record.type !== 'cell') continue;
    if (!rows.has(record.program)) {
      rows.set(record.program, {
        name: record.program, workload: record.workload, suite: SUITES.get(record.program) ?? 'canonical', cells: {}
      });
    }
    rows.get(record.program).cells[record.column] =
      IGNORES_COUNT.has(record.program) && record.count > 1 && record.seconds != null
        ? { ...record, seconds: null, error: `timed at a repetition count of ${record.count}, which the program ignores` }
        : record.error && record.seconds != null ? { ...record, seconds: null } : record;
  }
  for (const row of rows.values()) row.inMeans = !Object.values(row.cells).some((cell) => cell.inMeans === false);
  return [...rows.values()];
}

/**
 * The rows of each suite: the canonical programs, then the modern ones, a
 * suite with none left out. The two are reported apart and then together,
 * since the modern programs were written for this implementation, in idioms
 * the canonical ones, older than R7RS, do not use.
 * @param {Array<Object>} rows - As `rowsFromRecords` gives them.
 * @returns {Array<[string, Array<Object>]>} Each suite's name and rows.
 */
export function rowsBySuite(rows) {
  return ['canonical', 'modern'].map((suite) => [suite, rows.filter((row) => row.suite === suite)])
    .filter(([, of]) => of.length > 0);
}

/**
 * Per workload class, how columns of ours compare with columns of theirs:
 * `summarizeByClass` over the rows' cells, each cell's time its median, and a
 * program whose row says it is kept out of the means left out.
 * @param {Array<{workload: string, inMeans: boolean, cells: Object<string, {seconds: (number|null)}>}>} rows -
 *   As `rowsFromRecords` gives them.
 * @param {string[]} ours - Columns whose times are the numerators.
 * @param {string[]} theirs - Columns whose times are the denominators.
 * @returns {Array<Object>} As `summarizeByClass` gives it, `tier` naming our
 *   column and `reference` theirs.
 */
export function summarizeColumns(rows, ours, theirs) {
  const seconds = (row) => Object.fromEntries(Object.entries(row.cells).map(([k, v]) => [k, v.seconds ?? null]));
  const kept = rows.filter((row) => row.inMeans !== false)
    .map((row) => ({ name: row.name, workload: row.workload, ours: seconds(row), refs: seconds(row) }));
  return summarizeByClass(kept, ours, theirs);
}

/**
 * Per workload class, a 95% interval for each ratio `summarizeColumns` gives,
 * from the cells' own samples: each replicate takes each cell's time as the
 * median of its samples drawn again with replacement, and the interval is the
 * middle 95% of the replicates' geometric means (a percentile bootstrap). It
 * says how much of a ratio is the noise between one run of a program and the
 * next, not how a ratio would change over other programs. A cell of one
 * sample, as a run over a minute is, counts as its one time. The draws are
 * seeded, so the same records give the same intervals.
 * @param {Array<Object>} rows - As `rowsFromRecords` gives them.
 * @param {string[]} ours - Columns whose times are the numerators.
 * @param {string[]} theirs - Columns whose times are the denominators.
 * @param {number} [replicates=1000] - How many times to draw.
 * @returns {Array<{workload: string, tier: string, reference: string, low: number, high: number}>}
 */
export function intervalsByClass(rows, ours, theirs, replicates = 1000) {
  let seed = 20261107;
  const random = () => ((seed = (Math.imul(seed, 1103515245) + 12345) >>> 0) / 4294967296);
  const draw = (cell) => {
    const samples = cell.samples ?? [];
    if (cell.seconds === null || cell.seconds === undefined || samples.length < 2) return cell;
    return { ...cell, seconds: median(samples.map(() => samples[Math.floor(random() * samples.length)])) };
  };
  const estimates = new Map();
  for (let i = 0; i < replicates; i++) {
    const drawn = rows.map((row) => ({
      ...row, cells: Object.fromEntries(Object.entries(row.cells).map(([k, cell]) => [k, draw(cell)]))
    }));
    for (const s of summarizeColumns(drawn, ours, theirs)) {
      const key = `${s.workload}\u0000${s.tier}\u0000${s.reference}`;
      if (!estimates.has(key)) estimates.set(key, { workload: s.workload, tier: s.tier, reference: s.reference, values: [] });
      estimates.get(key).values.push(s.geometricMean);
    }
  }
  return [...estimates.values()].map(({ workload, tier, reference, values }) => {
    values.sort((a, b) => a - b);
    return {
      workload, tier, reference,
      low: values[Math.floor(0.025 * (values.length - 1))], high: values[Math.ceil(0.975 * (values.length - 1))]
    };
  });
}

// =============================================================================
// Ours over time
// =============================================================================

/**
 * The column every stocktake's figures for ours are set against when they are
 * followed from one stocktake to the next: Chez, compiled. It has been the same
 * version, 10.4.1, in every stocktake, and has timed every program in each, so
 * a line of ours over it moves only when ours does. The fastest Scheme on each
 * program would say more about where ours stands, but it moves too: Gambit's
 * upgrade from 4.9.5 to 4.9.8 between the stocktakes of 2026-11-07 and
 * 2026-11-24 made `main`'s interpreter, unchanged, look up to a tenth slower
 * against it.
 * @type {string}
 */
export const HISTORY_BASE = 'chez';

/**
 * The stocktakes an index names, each read as its own comparison. The index is
 * `{stocktakes: [{date, records: [file, ...]}, ...]}`, oldest first; a
 * stocktake's files are read as one, so that a program measured on its own
 * afterwards joins the stocktake it was measured for.
 * @param {{stocktakes: Array<{date: string, records: string[]}>}} index - The index.
 * @param {function(string): Array<Object>} read - The records of a file the index names.
 * @returns {Array<{date: string, commit: (string|null), versions: Object<string, string>,
 *   rows: Array<Object>}>} Each stocktake's date, its first session's commit and
 *   versions, and its rows as `rowsFromRecords` gives them.
 */
export function stocktakesFromIndex(index, read) {
  return index.stocktakes.map(({ date, records }) => {
    const all = records.flatMap((file) => read(file));
    const session = all.find((r) => r.type === 'session') ?? {};
    return { date, commit: session.commit ?? null, versions: session.versions ?? {}, rows: rowsFromRecords(all) };
  });
}

/**
 * Per workload class, how each column of ours has moved against a base column
 * from one stocktake to the next: a line for each suite's programs, the
 * modern ones' and both together when the stocktakes have both suites (all of
 * them, as `'both'`, when they have one), each class apart, each column apart.
 *
 * Each point is a geometric mean of ours over the base, but the programs behind
 * it may differ from its neighbours': a program joins the suite, stops failing,
 * or was mis-measured once. Averaged over whatever each stocktake had, a line
 * would step when the programs change rather than when ours does. So each step
 * between two stocktakes is measured over the programs both have, and the line
 * is placed so that it ends at the latest stocktake's own geometric mean, over
 * every program measured there. Where the programs do not change, a point is
 * the plain geometric mean of its own programs; where two neighbours share no
 * program, the earlier is its own mean too, the line starting again.
 * @param {Array<{date: string, commit: (string|null), rows: Array<Object>}>} stocktakes -
 *   Oldest first, as `stocktakesFromIndex` gives them.
 * @param {string[]} ours - The columns of ours, in the order to report them.
 * @param {string} base - The column they are divided by.
 * @returns {Array<{date: string, commit: (string|null), suite: string, class: string,
 *   column: string, ratio: number, programs: number}>} By suite, class (in the
 *   order the programs first appear) and column, oldest first; `programs` is how
 *   many were measured at that point.
 */
export function historyByClass(stocktakes, ours, base) {
  const all = stocktakes.flatMap((s) => s.rows);
  const views = new Set(all.map((r) => r.suite)).size > 1 ? ['canonical', 'modern', 'both'] : ['both'];
  const inView = (row, view) => view === 'both' || row.suite === view;
  // Each stocktake's ratios for one view, class and column, by program.
  const ratiosAt = (stocktake, view, cls, column) => new Map(stocktake.rows
    .filter((row) => inView(row, view) && row.workload === cls && row.inMeans !== false)
    .map((row) => [row.name, row.cells[column]?.seconds, row.cells[base]?.seconds])
    .filter(([, mine, theirs]) => mine > 0 && theirs > 0)
    .map(([name, mine, theirs]) => [name, mine / theirs]));
  const history = [];
  for (const view of views) {
    const classes = [...new Set(all.filter((row) => inView(row, view)).map((row) => row.workload))];
    for (const cls of classes) {
      for (const column of ours) {
        const points = stocktakes.map((s) => ({ s, ratios: ratiosAt(s, view, cls, column) }))
          .filter((p) => p.ratios.size > 0);
        // From the latest back: each earlier point is the later one moved by how
        // the programs both have moved.
        for (let i = points.length - 1; i >= 0; i--) {
          const p = points[i];
          const later = points[i + 1];
          const shared = later ? [...p.ratios.keys()].filter((name) => later.ratios.has(name)) : [];
          p.ratio = shared.length > 0
            ? later.ratio * geometricMean(shared.map((name) => p.ratios.get(name) / later.ratios.get(name)))
            : geometricMean([...p.ratios.values()]);
        }
        for (const p of points) {
          history.push({ date: p.s.date, commit: p.s.commit, suite: view, class: cls, column,
            ratio: p.ratio, programs: p.ratios.size });
        }
      }
    }
  }
  return history;
}
