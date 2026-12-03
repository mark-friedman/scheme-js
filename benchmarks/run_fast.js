/**
 * @fileoverview Three-tier fast differential benchmark runner (`P0.1`).
 *
 * Eliminates the bottlenecks in serial full-suite runs via:
 *   1. Zero-Diff SHA-256 codegen hashing across both variants in one warm process.
 *   2. Persistent repetition-count caching (`benchmarks/cache/counts.json`).
 *   3. Multi-core paired worker pool (`floor(cpus / 2)` workers, A-B-B-A on same slot).
 *   4. Automatic tier scoping (`--tier compiled` unless core/interpreter changed).
 *   5. Three-tier funnel (`quick`, `task`, `phase`) + adaptive early stopping.
 *
 * Usage:
 *   node benchmarks/run_fast.js [--preset quick|task|phase] [--base-dir DIR]
 *                               [--tier auto|compiled|both|interpreter]
 *                               [--mode upfront|tier] [--profile default|full]
 *                               [--target SEC] [--min-rounds N] [--max-rounds N]
 *                               [--jobs N] [--budget SEC] [--only a,b]
 *                               [--codegen group] [--no-skip-zero-diff]
 *                               [--recalibrate] [--json]
 */

import { execFile, execFileSync } from 'child_process';
import os from 'os';
import path from 'path';
import { fileURLToPath } from 'url';

import { selectBenchmarks } from './r7rs/manifest.js';
import { calibrateCount } from './lib/r7rs_protocol.js';
import { median, spread } from './lib/r7rs_compare.js';
import {
  PRESETS,
  SENTINELS,
  classifyChangedFiles,
  computeWorkerConcurrency,
  selectNonZeroDiff,
  shouldStopEarly,
  summarizeComparison
} from './lib/fast_harness_logic.js';
import {
  currentHardwareProfile,
  getCachedCount,
  loadCountsCache,
  saveCountsCache,
  setCachedCount
} from './lib/counts_cache.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..');
const WORKER_REL = path.join('benchmarks', 'lib', 'fast_worker.js');
const HASHER_REL = path.join('benchmarks', 'lib', 'r7rs_hasher.js');
const CACHE_PATH = path.join(HERE, 'cache', 'counts.json');

const args = process.argv.slice(2);
const valueOf = (flag, fallback = null) => {
  const i = args.indexOf(flag);
  return i >= 0 && i + 1 < args.length ? args[i + 1] : fallback;
};

const PRESET_NAME = valueOf('--preset', 'quick');
const PRESET = PRESETS[PRESET_NAME];
if (!PRESET) {
  console.error(`Unknown preset "${PRESET_NAME}" (expected quick, task, or phase)`);
  process.exit(1);
}

const BASE_DIR = valueOf('--base-dir', null) ? path.resolve(valueOf('--base-dir')) : null;
const TIER_ARG = valueOf('--tier', 'auto');
const MODE_ARG = valueOf('--mode', 'upfront');
const PROFILE = valueOf('--profile', 'default');
const TARGET = parseFloat(valueOf('--target', String(PRESET.target)));
const MIN_ROUNDS = parseInt(valueOf('--min-rounds', String(PRESET.minRounds)), 10);
const MAX_ROUNDS = parseInt(valueOf('--max-rounds', String(PRESET.maxRounds)), 10);
const JOBS = valueOf('--jobs', null) ? parseInt(valueOf('--jobs'), 10) : null;
const BUDGET = parseFloat(valueOf('--budget', '120'));
const ONLY = valueOf('--only', null);
const CODEGEN_GROUP = valueOf('--codegen', null);
const NO_SKIP_ZERO_DIFF = args.includes('--no-skip-zero-diff');
const RECALIBRATE = args.includes('--recalibrate');
const SKIP_EXTRA_SUITES = args.includes('--skip-extra-suites');
const JSON_OUTPUT = args.includes('--json');

/** Minimum acceptable total measurement time (seconds) before triggering recalibration. */
const MIN_TRUSTED_TOTAL_SECONDS = 0.05;

/**
 * Executes a Node child process asynchronously under `cwd` and returns stdout.
 * @param {string} cwd - Repository root (`A` or `B`).
 * @param {string[]} nodeArgs - Arguments passed to Node.
 * @param {number} timeoutMs - Hard timeout in milliseconds.
 * @returns {Promise<{stdout: string, stderr: string, code: number, error: (string|null)}>}
 */
function execNodeAsync(cwd, nodeArgs, timeoutMs) {
  return new Promise((resolve) => {
    execFile(
      process.execPath,
      nodeArgs,
      { cwd, encoding: 'utf8', timeout: timeoutMs, maxBuffer: 1 << 25 },
      (err, stdout, stderr) => {
        if (!err) {
          resolve({ stdout, stderr, code: 0, error: null });
          return;
        }
        const killed = err.killed || err.signal === 'SIGTERM';
        resolve({
          stdout: stdout ?? '',
          stderr: stderr ?? '',
          code: typeof err.code === 'number' ? err.code : 1,
          error: killed ? `exceeded ${Math.round(timeoutMs / 1000)}s budget` : (err.message || 'failed')
        });
      }
    );
  });
}

/**
 * Runs an async function across items with bounded concurrency.
 * @template T, R
 * @param {T[]} items
 * @param {number} concurrency
 * @param {function(T, number): Promise<R>} fn
 * @returns {Promise<R[]>}
 */
async function asyncPool(items, concurrency, fn) {
  const results = new Array(items.length);
  let nextIndex = 0;

  async function worker() {
    while (true) {
      const idx = nextIndex++;
      if (idx >= items.length) return;
      results[idx] = await fn(items[idx], idx);
    }
  }

  const workers = Array.from({ length: Math.min(concurrency, items.length) }, () => worker());
  await Promise.all(workers);
  return results;
}

/**
 * Determines `--tier compiled` vs `--tier both` using git workspace status
 * relative to HEAD when `--tier auto` is active.
 * @returns {{tier: ('compiled'|'both'), triggers: string[]}}
 */
function resolveTier() {
  if (TIER_ARG !== 'auto') {
    return { tier: TIER_ARG, triggers: [] };
  }
  try {
    const tracked = execFileSync('git', ['diff', '--name-only', 'HEAD'], { cwd: ROOT, encoding: 'utf8' });
    const untracked = execFileSync('git', ['ls-files', '--others', '--exclude-standard'], { cwd: ROOT, encoding: 'utf8' });
    const files = `${tracked}\n${untracked}`.split('\n').map((s) => s.trim()).filter(Boolean);
    return classifyChangedFiles(files);
  } catch (e) {
    return { tier: 'compiled', triggers: [] };
  }
}

/**
 * Runs `r7rs_hasher.js` in a single warm process inside `repoDir`.
 * @param {string} repoDir - Repository root directory.
 * @param {string[]} names - Benchmark names.
 * @returns {Promise<{hashes: Object<string, string>, elapsedMs: number}>}
 */
async function computeRepoHashes(repoDir, names) {
  const payload = JSON.stringify({ profile: PROFILE, names });
  const res = await execNodeAsync(repoDir, [HASHER_REL, payload], BUDGET * 1000);
  if (res.code !== 0) {
    throw new Error(`hasher failed in ${repoDir}: ${(res.stderr || res.error).slice(0, 200)}`);
  }
  return JSON.parse(res.stdout);
}

/**
 * Invokes `fast_worker.js` inside `repoDir` for one benchmark sample.
 * @param {string} repoDir - Repository root directory.
 * @param {Object} bench - Manifest benchmark entry.
 * @param {number} count - Exact repetition count.
 * @param {string} mode - Execution mode (`upfront`, `tier`, `interp`, etc.).
 * @param {boolean} warmup - Whether to run a 1-iteration warm-up first.
 * @param {string} apart - Directory isolation suffix for file-writing programs.
 * @returns {Promise<Object>}
 */
async function runSample(repoDir, bench, count, mode, warmup, apart) {
  const payload = JSON.stringify({
    name: bench.name,
    params: bench.params,
    count,
    mode,
    warmup: warmup && !bench.ignoresCount,
    apart
  });
  const res = await execNodeAsync(repoDir, [WORKER_REL, payload], BUDGET * 1000);
  if (res.error && !res.stdout) {
    return { seconds: null, totalSeconds: null, count, incorrect: false, error: res.error, compiled: 0, definitions: 0 };
  }
  try {
    return JSON.parse(res.stdout);
  } catch (e) {
    return {
      seconds: null,
      totalSeconds: null,
      count,
      incorrect: false,
      error: (res.stderr || res.error || e.message).slice(0, 120),
      compiled: 0,
      definitions: 0
    };
  }
}

/**
 * Calibrates a repetition count asynchronously in a dedicated worker until total
 * runtime reaches `TARGET / 2` (or `bench.ignoresCount` fixes `count = 1`).
 * @param {string} repoDir
 * @param {Object} bench
 * @param {string} mode
 * @param {number} targetSeconds
 * @returns {Promise<{count: number, secondsPerIter: (number|null), error: (string|null)}>}
 */
async function calibrateBenchmarkAsync(repoDir, bench, mode, targetSeconds) {
  if (bench.ignoresCount) {
    return { count: 1, secondsPerIter: null, error: null };
  }
  const minimum = Math.min(targetSeconds / 2, Math.max(0.05, targetSeconds * 0.5));
  let count = 1;
  let last = null;
  for (let round = 0; round < 5; round++) {
    last = await runSample(repoDir, bench, count, mode, false, `cal-${process.pid}`);
    if (last.error || last.incorrect || last.totalSeconds === null) {
      return { count, secondsPerIter: null, error: last.error || (last.incorrect ? 'WRONG ANSWER' : 'failed') };
    }
    if (last.totalSeconds >= minimum) {
      return { count, secondsPerIter: last.seconds, error: null };
    }
    const next = Math.max(count * 2, calibrateCount(last.seconds ?? 0, targetSeconds));
    if (next === count) break;
    count = next;
  }
  return { count, secondsPerIter: last?.seconds ?? null, error: null };
}

/**
 * Formats seconds for aligned table output.
 * @param {number|null} seconds
 * @returns {string}
 */
function formatDuration(seconds) {
  if (seconds === null || seconds === undefined || Number.isNaN(seconds)) return '--';
  if (seconds >= 1) return `${seconds.toFixed(2)} s`;
  if (seconds >= 0.001) return `${(seconds * 1000).toFixed(2)} ms`;
  return `${(seconds * 1e6).toFixed(1)} us`;
}

/**
 * Formats an optional speedup ratio (`> 1x` means B is faster than A).
 * @param {number|null} ratio
 * @returns {string}
 */
function formatRatio(ratio) {
  if (ratio === null || ratio === undefined || !Number.isFinite(ratio)) return '--';
  return `${ratio.toFixed(2)}x`;
}

/**
 * Runs secondary preset steps (`run_codegen.js`, `run_tier.js`, `benchmark:self-host`)
 * synchronously after whole-program benchmarks complete.
 * @param {boolean} quiet
 */
function runSecondaryChecks(quiet) {
  if (CODEGEN_GROUP) {
    if (!quiet) console.log(`\n=== Targeted Codegen Group: ${CODEGEN_GROUP} ===`);
    execFileSync(process.execPath, ['benchmarks/run_codegen.js', '--only', CODEGEN_GROUP], {
      cwd: ROOT,
      stdio: quiet ? 'ignore' : 'inherit'
    });
  }
  if (!ONLY && PRESET.runTierSet) {
    if (!quiet) console.log(`\n=== Tier Suite (--set ${PRESET.runTierSet}) ===`);
    execFileSync(process.execPath, ['benchmarks/run_tier.js', '--set', PRESET.runTierSet], {
      cwd: ROOT,
      stdio: quiet ? 'ignore' : 'inherit'
    });
    if (!SKIP_EXTRA_SUITES) {
      if (!quiet) console.log('\n=== modern-scheme Suite ===');
      execFileSync(process.execPath, ['benchmarks/run_modern.js', '--runs', '2'], {
        cwd: ROOT,
        stdio: quiet ? 'ignore' : 'inherit'
      });
      if (!quiet) console.log('\n=== host-js Suite ===');
      execFileSync(process.execPath, ['benchmarks/run_host_js.js', '--runs', '2'], {
        cwd: ROOT,
        stdio: quiet ? 'ignore' : 'inherit'
      });
    }
  }
  if (!ONLY && PRESET.runSelfHost) {
    if (!quiet) console.log('\n=== Self-Host Benchmark ===');
    execFileSync('npm', ['run', 'benchmark:self-host'], {
      cwd: ROOT,
      stdio: quiet ? 'ignore' : 'inherit'
    });
  }
}

/**
 * Entry point.
 */
async function main() {
  const suiteStart = performance.now();
  const { tier, triggers } = resolveTier();
  const concurrency = computeWorkerConcurrency(os.cpus().length, JOBS);
  const profileKey = currentHardwareProfile();
  const cache = loadCountsCache(CACHE_PATH);
  let cacheDirty = false;

  const allBenchmarks = selectBenchmarks(PROFILE);
  const sentinelSet = new Set(SENTINELS);
  let candidates = allBenchmarks;
  if (ONLY) {
    const wanted = new Set(ONLY.split(',').map((s) => s.trim()).filter(Boolean));
    candidates = allBenchmarks.filter((b) => wanted.has(b.name));
  }

  let scheduled = candidates;
  let skippedZeroDiff = [];
  let hashMs = null;

  if (BASE_DIR && PRESET.skipZeroDiff && !NO_SKIP_ZERO_DIFF && !ONLY) {
    const names = candidates.map((b) => b.name);
    const [resA, resB] = await Promise.all([
      computeRepoHashes(BASE_DIR, names),
      computeRepoHashes(ROOT, names)
    ]);
    hashMs = Math.max(resA.elapsedMs ?? 0, resB.elapsedMs ?? 0);
    const filtered = selectNonZeroDiff(candidates, resA.hashes, resB.hashes, sentinelSet);
    scheduled = filtered.run;
    skippedZeroDiff = filtered.skipped;
  } else if (!BASE_DIR && PRESET.sentinelsOnlyWhenClean && !ONLY) {
    // In single-tree `quick` runs without a comparison baseline, default to the 8 sentinels.
    scheduled = candidates.filter((b) => sentinelSet.has(b.name));
    skippedZeroDiff = candidates.filter((b) => !sentinelSet.has(b.name));
  }

  const measureMode = tier === 'interpreter' ? 'interp' : MODE_ARG;
  const runBothTiers = tier === 'both';

  if (!JSON_OUTPUT) {
    const scopeNote = triggers.length > 0
      ? `${tier} (core touched: ${triggers.slice(0, 3).join(', ')})`
      : `${tier} (auto)`;
    console.log(
      `Fast R7RS Runner -- preset '${PRESET_NAME}' | tier: ${scopeNote} | mode: ${measureMode}`
      + ` | workers: ${concurrency} | target: ${TARGET}s | rounds: ${MIN_ROUNDS}..${MAX_ROUNDS}`
    );
    if (BASE_DIR) {
      console.log(`Comparing A=${BASE_DIR} vs B=${ROOT}`);
    }
    if (hashMs !== null) {
      console.log(`Codegen SHA-256 hash in ${hashMs} ms: running ${scheduled.length}, skipped ${skippedZeroDiff.length} zero-diff`);
    } else if (skippedZeroDiff.length > 0 && PRESET.sentinelsOnlyWhenClean) {
      console.log(`Sentinel mode (${scheduled.length} representative programs; pass --base-dir or --preset task for full diff)`);
    }
    console.log('');
  }

  // Ensure repetition counts exist for every scheduled benchmark (calibrating missing ones in parallel).
  const calibrationQueue = [];
  const countsMap = new Map();
  const interpCountsMap = new Map();

  for (const bench of scheduled) {
    const cached = !RECALIBRATE && getCachedCount(cache, profileKey, measureMode, TARGET, bench.name);
    if (cached) {
      countsMap.set(bench.name, cached.count);
    } else {
      calibrationQueue.push({ bench, mode: measureMode, map: countsMap });
    }
    if (runBothTiers) {
      const cachedInterp = !RECALIBRATE && getCachedCount(cache, profileKey, 'interp', TARGET, bench.name);
      if (cachedInterp) {
        interpCountsMap.set(bench.name, cachedInterp.count);
      } else {
        calibrationQueue.push({ bench, mode: 'interp', map: interpCountsMap });
      }
    }
  }

  if (calibrationQueue.length > 0 && !JSON_OUTPUT) {
    console.log(`Calibrating ${calibrationQueue.length} uncached benchmark counts in parallel...`);
  }

  if (calibrationQueue.length > 0) {
    await asyncPool(calibrationQueue, concurrency, async (item) => {
      const cal = await calibrateBenchmarkAsync(ROOT, item.bench, item.mode, TARGET);
      item.map.set(item.bench.name, cal.count);
      if (!cal.error) {
        setCachedCount(cache, profileKey, item.mode, TARGET, item.bench.name, {
          count: cal.count,
          secondsPerIter: cal.secondsPerIter
        });
        cacheDirty = true;
      }
    });
  }

  // Run primary timed measurements concurrently across paired worker slots.
  const rows = await asyncPool(scheduled, concurrency, async (bench, slotIdx) => {
    let count = countsMap.get(bench.name) ?? 1;
    const samplesB = [];
    const samplesA = BASE_DIR ? [] : null;
    const samplesInterp = runBothTiers ? [] : null;
    let error = null;
    let compiled = 0;
    let definitions = 0;
    let stopReason = null;

    if (BASE_DIR) {
      for (let r = 0; r < MAX_ROUNDS; r++) {
        const order = r % 2 === 0 ? ['A', 'B'] : ['B', 'A'];
        for (const side of order) {
          const dir = side === 'A' ? BASE_DIR : ROOT;
          const res = await runSample(dir, bench, count, measureMode, true, `${side}-s${slotIdx}`);
          if (res.error || res.incorrect || res.seconds === null) {
            error = `${side}: ${res.error || 'WRONG ANSWER'}`;
            break;
          }
          if (side === 'A') {
            samplesA.push(res.seconds);
          } else {
            samplesB.push(res.seconds);
            compiled = res.compiled;
            definitions = res.definitions;
          }
        }
        if (error) break;

        const decision = shouldStopEarly(samplesA, samplesB, {
          minRounds: MIN_ROUNDS,
          maxRounds: MAX_ROUNDS
        });
        if (decision.stop) {
          stopReason = decision.reason;
          break;
        }
      }
    } else {
      for (let r = 0; r < MIN_ROUNDS; r++) {
        const res = await runSample(ROOT, bench, count, measureMode, true, `s${slotIdx}`);
        if (res.error || res.incorrect || res.seconds === null) {
          error = res.error || 'WRONG ANSWER';
          break;
        }
        // Auto-recalibrate if measured total time fell below 50 ms on a cached count.
        if (r === 0 && !bench.ignoresCount && res.totalSeconds !== null && res.totalSeconds < MIN_TRUSTED_TOTAL_SECONDS) {
          const raised = Math.max(count * 2, calibrateCount(res.seconds, TARGET));
          if (raised > count) {
            count = raised;
            const retry = await runSample(ROOT, bench, count, measureMode, true, `s${slotIdx}`);
            if (!retry.error && !retry.incorrect && retry.seconds !== null) {
              samplesB.push(retry.seconds);
              compiled = retry.compiled;
              definitions = retry.definitions;
              setCachedCount(cache, profileKey, measureMode, TARGET, bench.name, {
                count,
                secondsPerIter: retry.seconds
              });
              cacheDirty = true;
              continue;
            }
          }
        }
        samplesB.push(res.seconds);
        compiled = res.compiled;
        definitions = res.definitions;
      }

      if (runBothTiers && !error) {
        const icount = interpCountsMap.get(bench.name) ?? 1;
        for (let r = 0; r < MIN_ROUNDS; r++) {
          const resI = await runSample(ROOT, bench, icount, 'interp', true, `i-s${slotIdx}`);
          if (resI.error || resI.incorrect || resI.seconds === null) {
            error = `interp: ${resI.error || 'WRONG ANSWER'}`;
            break;
          }
          samplesInterp.push(resI.seconds);
        }
      }
    }

    const row = {
      name: bench.name,
      workload: bench.workload,
      inMeans: bench.inMeans !== false,
      count,
      samplesA,
      samplesB,
      samplesInterp,
      medianA: samplesA ? median(samplesA) : null,
      medianB: median(samplesB),
      medianInterp: samplesInterp ? median(samplesInterp) : null,
      spreadA: samplesA ? spread(samplesA) : null,
      spreadB: spread(samplesB),
      rounds: samplesB.length,
      stopReason,
      compiled,
      definitions,
      error
    };

    if (!JSON_OUTPUT) {
      if (BASE_DIR) {
        const ratio = row.medianA && row.medianB ? row.medianA / row.medianB : null;
        console.log(
          `  ${row.name.padEnd(12)} ${row.workload.padEnd(12)}`
          + ` A:${formatDuration(row.medianA).padStart(9)}`
          + ` B:${formatDuration(row.medianB).padStart(9)}`
          + ` ${formatRatio(ratio).padStart(7)}`
          + `  (${row.rounds}r${row.stopReason ? ' ' + row.stopReason : ''})`
          + (error ? `  ERR: ${error}` : '')
        );
      } else if (runBothTiers) {
        const tierRatio = row.medianInterp && row.medianB ? row.medianInterp / row.medianB : null;
        console.log(
          `  ${row.name.padEnd(12)} ${row.workload.padEnd(12)}`
          + ` interp:${formatDuration(row.medianInterp).padStart(9)}`
          + ` ${measureMode}:${formatDuration(row.medianB).padStart(9)}`
          + ` ${formatRatio(tierRatio).padStart(7)}`
          + `  (x${row.count}, ${row.rounds}r)`
          + (error ? `  ERR: ${error}` : '')
        );
      } else {
        const sp = row.spreadB ? `sp ${row.spreadB.toFixed(2)}` : '';
        console.log(
          `  ${row.name.padEnd(12)} ${row.workload.padEnd(12)}`
          + ` ${formatDuration(row.medianB).padStart(9)}`
          + `  ${sp.padEnd(8)} x${String(row.count).padEnd(6)} ${row.compiled}/${row.definitions} compiled`
          + (error ? `  ERR: ${error}` : '')
        );
      }
    }

    return row;
  });

  if (cacheDirty) {
    saveCountsCache(CACHE_PATH, cache);
  }

  let classSummary = null;
  if (BASE_DIR) {
    classSummary = summarizeComparison(rows);
    if (!JSON_OUTPUT && classSummary.length > 0) {
      console.log('\n=== Differential Summary (B vs A, per class, never blended) ===');
      for (const s of classSummary) {
        console.log(
          `  ${s.workload.padEnd(13)} ${s.geometricMean.toFixed(3)}x`
          + `  (${s.count} progs, worst ${s.worst.name} ${s.worst.speedup.toFixed(3)}x,`
          + ` best ${s.best.name} ${s.best.speedup.toFixed(3)}x)`
        );
      }
    }
  } else if (runBothTiers) {
    const tierRows = rows.map((r) => ({ ...r, samplesA: r.samplesInterp }));
    classSummary = summarizeComparison(tierRows);
    if (!JSON_OUTPUT && classSummary.length > 0) {
      console.log(`\n=== ${measureMode} vs interp (per class, never blended) ===`);
      for (const s of classSummary) {
        console.log(
          `  ${s.workload.padEnd(13)} ${s.geometricMean.toFixed(2)}x`
          + `  (${s.count} progs, worst ${s.worst.name} ${s.worst.speedup.toFixed(2)}x,`
          + ` best ${s.best.name} ${s.best.speedup.toFixed(2)}x)`
        );
      }
    }
  }

  runSecondaryChecks(JSON_OUTPUT);

  const elapsedSeconds = (performance.now() - suiteStart) / 1000;
  const failures = rows.filter((r) => r.error !== null);

  if (JSON_OUTPUT) {
    console.log(JSON.stringify({
      preset: PRESET_NAME,
      tier,
      mode: measureMode,
      baseDir: BASE_DIR,
      profileKey,
      elapsedSeconds,
      skippedZeroDiff: skippedZeroDiff.map((b) => b.name),
      rows,
      classSummary
    }, null, 2));
  } else {
    console.log(`\nCompleted in ${elapsedSeconds.toFixed(2)}s (${rows.length} timed, ${skippedZeroDiff.length} skipped)`);
  }

  if (failures.length > 0) {
    process.exitCode = 1;
  }
}

main().catch((e) => {
  console.error(e);
  process.exit(1);
});
