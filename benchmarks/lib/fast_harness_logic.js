/**
 * @fileoverview Pure decision logic for the 3-tier fast differential benchmark
 * harness (`benchmarks/run_fast.js`).
 *
 * Kept free of Node.js built-ins so the logic can be unit tested in both Node
 * and the browser (`tests/unit/fast_harness_logic_tests.js`).
 */

import { median, spread, geometricMean } from './r7rs_compare.js';

/**
 * Eight representative sentinel programs covering the canonical workload classes.
 * Always included in `quick` and `task` runs so compiler regressions are caught
 * early even when Zero-Diff hashing skips unchanged benchmarks.
 * @type {string[]}
 */
export const SENTINELS = ['fib', 'sum', 'fibfp', 'deriv', 'array1', 'parsing', 'ctak', 'peval'];

/**
 * Built-in execution presets implementing the 3-tier measurement funnel.
 * @type {Object<string, Object>}
 */
export const PRESETS = {
  quick: {
    name: 'quick',
    target: 0.2,
    minRounds: 2,
    maxRounds: 2,
    skipZeroDiff: true,
    sentinelsOnlyWhenClean: true,
    runTierSet: null,
    runSelfHost: false
  },
  task: {
    name: 'task',
    target: 0.4,
    minRounds: 2,
    maxRounds: 5,
    skipZeroDiff: true,
    sentinelsOnlyWhenClean: false,
    runTierSet: 'page',
    runSelfHost: false
  },
  phase: {
    name: 'phase',
    target: 1.0,
    minRounds: 3,
    maxRounds: 5,
    skipZeroDiff: false,
    sentinelsOnlyWhenClean: false,
    runTierSet: 'page,canonical',
    runSelfHost: true
  }
};

/**
 * File path prefixes whose changes affect the interpreter, reader, or expander
 * and therefore require re-measuring both tiers (`--tier both`).
 * @type {string[]}
 */
const INTERPRETER_SENSITIVE_PREFIXES = [
  'src/core/',
  'src/extras/primitives/'
];

/**
 * Chooses `--tier compiled` vs `--tier both` automatically from the list of
 * modified/untracked files relative to the repository root.
 *
 * When only compiler or pure-Scheme extras files changed, measuring the
 * unchanged tree-walking interpreter repeats identical baseline work.
 *
 * @param {string[]} changedFiles - Repo-relative file paths.
 * @returns {{tier: ('compiled'|'both'), triggers: string[]}}
 */
export function classifyChangedFiles(changedFiles) {
  const normalized = (changedFiles ?? []).map((f) => f.replace(/\\/g, '/'));
  const triggers = normalized.filter((file) =>
    INTERPRETER_SENSITIVE_PREFIXES.some((prefix) => file.startsWith(prefix))
  );
  return {
    tier: triggers.length > 0 ? 'both' : 'compiled',
    triggers
  };
}

/**
 * Decides whether paired A-B-B-A sampling for a single benchmark can stop early.
 *
 * Stops after `minRounds` (default 2) when both A and B have tight spread
 * (`<= maxSpread`, default 1.03) and the speedup `medianA / medianB` is either
 * clearly decisive (`|ratio - 1| >= decisiveDelta`) or clearly neutral
 * (`|ratio - 1| <= neutralDelta`). Noisy or borderline pairs continue up to
 * `maxRounds` (default 5).
 *
 * @param {number[]} samplesA - Per-iteration seconds for baseline A.
 * @param {number[]} samplesB - Per-iteration seconds for candidate B.
 * @param {Object} [options] - Stopping thresholds.
 * @param {number} [options.minRounds=2]
 * @param {number} [options.maxRounds=5]
 * @param {number} [options.maxSpread=1.03]
 * @param {number} [options.decisiveDelta=0.04]
 * @param {number} [options.neutralDelta=0.015]
 * @returns {{stop: boolean, reason: (string|null), ratio: (number|null),
 *   spreadA: (number|null), spreadB: (number|null)}}
 */
export function shouldStopEarly(samplesA, samplesB, options = {}) {
  const {
    minRounds = 2,
    maxRounds = 5,
    maxSpread = 1.03,
    decisiveDelta = 0.04,
    neutralDelta = 0.015
  } = options;

  const rounds = Math.min(samplesA.length, samplesB.length);
  const medA = median(samplesA);
  const medB = median(samplesB);
  const spA = spread(samplesA);
  const spB = spread(samplesB);
  const ratio = medA > 0 && medB > 0 ? medA / medB : null;

  if (rounds < minRounds) {
    return { stop: false, reason: null, ratio, spreadA: spA, spreadB: spB };
  }
  if (rounds >= maxRounds) {
    return { stop: true, reason: 'max-rounds', ratio, spreadA: spA, spreadB: spB };
  }

  const tight = spA !== null && spB !== null && spA <= maxSpread && spB <= maxSpread;
  if (tight && ratio !== null) {
    const delta = Math.abs(ratio - 1);
    if (delta >= decisiveDelta) {
      return { stop: true, reason: 'decisive', ratio, spreadA: spA, spreadB: spB };
    }
    if (delta <= neutralDelta) {
      return { stop: true, reason: 'neutral', ratio, spreadA: spA, spreadB: spB };
    }
  }

  return { stop: false, reason: null, ratio, spreadA: spA, spreadB: spB };
}

/**
 * Filters benchmarks using precomputed SHA-256 codegen digests for A and B.
 *
 * Keeps every benchmark whose digest changed, whose digest is missing on either
 * side, or whose name is listed in `alwaysInclude`.
 *
 * @param {Array<{name: string}>} benchmarks - Candidate manifest entries.
 * @param {Object<string, string>} hashesA - Baseline digests by benchmark name.
 * @param {Object<string, string>} hashesB - Candidate digests by benchmark name.
 * @param {Set<string>} [alwaysInclude] - Benchmark names always retained.
 * @returns {{run: Array<Object>, skipped: Array<Object>}}
 */
export function selectNonZeroDiff(benchmarks, hashesA = {}, hashesB = {}, alwaysInclude = new Set()) {
  const run = [];
  const skipped = [];
  for (const bench of benchmarks) {
    if (alwaysInclude.has(bench.name)) {
      run.push(bench);
      continue;
    }
    const ha = hashesA[bench.name];
    const hb = hashesB[bench.name];
    if (typeof ha === 'string' && typeof hb === 'string' && ha.length > 0 && ha === hb) {
      skipped.push(bench);
    } else {
      run.push(bench);
    }
  }
  return { run, skipped };
}

/**
 * Chooses worker pool size: `floor(cpuCount / 2)` by default (minimum 1),
 * leaving headroom against thermal and OS scheduler interference; or clamps an
 * explicit request to `[1, cpuCount]`.
 *
 * @param {number} cpuCount - Logical core count reported by the OS.
 * @param {number|null|undefined} [requested] - Optional user `--jobs` override.
 * @returns {number}
 */
export function computeWorkerConcurrency(cpuCount, requested = null) {
  const maxCores = Math.max(1, Math.floor(Number(cpuCount) || 1));
  if (requested !== null && requested !== undefined && !Number.isNaN(Number(requested))) {
    return Math.min(maxCores, Math.max(1, Math.floor(Number(requested))));
  }
  return Math.max(1, Math.floor(maxCores / 2));
}

/**
 * Builds a stable key identifying hardware and Node.js engine version for
 * caching calibrated repetition counts (`benchmarks/cache/counts.json`).
 *
 * @param {{platform: string, arch: string, cpuModel: string, nodeVersion: string}} info
 * @returns {string}
 */
export function hardwareProfileKey(info) {
  const sanitize = (s) => String(s ?? 'unknown').trim().replace(/\s+/g, '_').replace(/[^A-Za-z0-9._-]/g, '_');
  return `${sanitize(info.platform)}-${sanitize(info.arch)}-${sanitize(info.cpuModel)}-${sanitize(info.nodeVersion)}`;
}

/**
 * Summarizes paired A vs B benchmark rows per workload class without blending
 * distinct workload classes into a single composite number.
 *
 * Each class entry reports `geometricMean` of `medianA / medianB` (`> 1` means
 * candidate B is faster than baseline A), plus `worst` and `best` benchmarks.
 *
 * @param {Array<{name: string, workload: string, inMeans?: boolean,
 *   samplesA?: number[], samplesB?: number[]}>} rows
 * @returns {Array<{workload: string, geometricMean: number, count: number,
 *   worst: {name: string, speedup: number}, best: {name: string, speedup: number}}>}
 */
export function summarizeComparison(rows) {
  const byClass = new Map();
  for (const row of rows) {
    if (row.inMeans === false) continue;
    const medA = median(row.samplesA ?? []);
    const medB = median(row.samplesB ?? []);
    if (!(medA > 0 && medB > 0)) continue;
    const speedup = medA / medB;
    if (!byClass.has(row.workload)) byClass.set(row.workload, []);
    byClass.get(row.workload).push({ name: row.name, speedup });
  }

  const summary = [];
  for (const [workload, entries] of byClass) {
    const gm = geometricMean(entries.map((e) => e.speedup));
    const sorted = [...entries].sort((a, b) => a.speedup - b.speedup);
    summary.push({
      workload,
      geometricMean: gm,
      count: entries.length,
      worst: sorted[0],
      best: sorted[sorted.length - 1]
    });
  }
  return summary;
}
