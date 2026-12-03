/**
 * Unit tests for the pure decision logic behind the 3-tier fast benchmark
 * harness (`benchmarks/run_fast.js` -> `benchmarks/lib/fast_harness_logic.js`).
 */

import {
  SENTINELS,
  PRESETS,
  classifyChangedFiles,
  shouldStopEarly,
  selectNonZeroDiff,
  computeWorkerConcurrency,
  hardwareProfileKey,
  summarizeComparison
} from '../../benchmarks/lib/fast_harness_logic.js';
import { assert } from '../harness/helpers.js';

/**
 * Runs the fast-harness logic unit tests.
 * @param {Object} logger - Test logger.
 */
export function runFastHarnessLogicTests(logger) {
  logger.title('Running fast benchmark harness logic tests...');

  // === Presets & Sentinels ===

  assert(logger, 'SENTINELS contains 8 representative benchmarks', SENTINELS.length, 8);
  assert(logger, 'quick preset targets 0.2s with 2 rounds and skips zero-diff',
    `${PRESETS.quick.target}/${PRESETS.quick.maxRounds}/${PRESETS.quick.skipZeroDiff}`,
    '0.2/2/true');
  assert(logger, 'task preset allows up to 5 rounds with page tier set',
    `${PRESETS.task.maxRounds}/${PRESETS.task.runTierSet}`,
    '5/page');
  assert(logger, 'phase preset disables zero-diff skipping',
    PRESETS.phase.skipZeroDiff, false);

  // === Automatic Tier Scoping ===

  assert(logger, 'no changed files defaults to compiled tier',
    classifyChangedFiles([]).tier, 'compiled');
  assert(logger, 'compiler-only changes scope to compiled tier',
    classifyChangedFiles(['src/compiler/emit.scm', 'src/compiler/inline.scm']).tier,
    'compiled');
  assert(logger, 'extras library changes scope to compiled tier',
    classifyChangedFiles(['src/extras/scheme/list_lib.scm']).tier,
    'compiled');
  assert(logger, 'interpreter changes require both tiers',
    classifyChangedFiles(['src/compiler/emit.scm', 'src/core/interpreter/interpreter.js']).tier,
    'both');
  assert(logger, 'reader changes require both tiers',
    classifyChangedFiles(['src/core/scheme/reader.scm']).tier,
    'both');
  assert(logger, 'expander changes require both tiers',
    classifyChangedFiles(['src/core/scheme/syntax_rules.scm']).tier,
    'both');
  assert(logger, 'core primitive changes require both tiers',
    classifyChangedFiles(['src/core/primitives/vector.js']).tier,
    'both');

  // === Adaptive Early Stopping ===

  assert(logger, 'never stops before minRounds',
    shouldStopEarly([1.0], [0.5], { minRounds: 2, maxRounds: 5 }).stop,
    false);

  {
    const res = shouldStopEarly([1.00, 1.01], [0.90, 0.91], { minRounds: 2, maxRounds: 5 });
    assert(logger, 'stops early when spread <= 1.03 and decisive (>= 4% change)',
      `${res.stop}:${res.reason}`, 'true:decisive');
  }

  {
    const res = shouldStopEarly([1.00, 1.01], [0.995, 1.005], { minRounds: 2, maxRounds: 5 });
    assert(logger, 'stops early when spread <= 1.03 and neutral (<= 1.5% change)',
      `${res.stop}:${res.reason}`, 'true:neutral');
  }

  {
    const res = shouldStopEarly([1.00, 1.01], [0.975, 0.976], { minRounds: 2, maxRounds: 5 });
    assert(logger, 'continues when delta is borderline (1.5%..4%)',
      res.stop, false);
  }

  {
    const res = shouldStopEarly([1.00, 1.08], [0.80, 0.81], { minRounds: 2, maxRounds: 5 });
    assert(logger, 'continues when spread exceeds 1.03 even for large delta',
      res.stop, false);
  }

  {
    const res = shouldStopEarly(
      [1.00, 1.08, 1.02, 1.04, 1.03],
      [0.98, 0.99, 1.00, 1.01, 0.99],
      { minRounds: 2, maxRounds: 5 }
    );
    assert(logger, 'stops at maxRounds regardless of spread',
      `${res.stop}:${res.reason}`, 'true:max-rounds');
  }

  // === Zero-Diff Filtering ===

  {
    const list = [
      { name: 'fib' },
      { name: 'primes' },
      { name: 'deriv' },
      { name: 'ack' }
    ];
    const hashesA = { fib: 'aaa', primes: 'bbb', deriv: 'ccc', ack: 'ddd' };
    const hashesB = { fib: 'aaa', primes: 'bbb2', deriv: 'ccc', ack: 'ddd' };
    const { run, skipped } = selectNonZeroDiff(list, hashesA, hashesB, new Set(['fib']));
    assert(logger, 'selectNonZeroDiff keeps changed hashes and sentinels',
      run.map((b) => b.name).join(','), 'fib,primes');
    assert(logger, 'selectNonZeroDiff skips unchanged non-sentinels',
      skipped.map((b) => b.name).join(','), 'deriv,ack');
  }

  {
    const list = [{ name: 'newbench' }];
    const { run } = selectNonZeroDiff(list, {}, { newbench: 'abc' }, new Set());
    assert(logger, 'missing hash on either side is never skipped', run.length, 1);
  }

  // === Worker Concurrency & Hardware Key ===

  assert(logger, 'worker concurrency uses floor(cpus / 2) with min 1',
    `${computeWorkerConcurrency(1)},${computeWorkerConcurrency(4)},${computeWorkerConcurrency(10)}`,
    '1,2,5');
  assert(logger, 'explicit concurrency is clamped between 1 and cpuCount',
    `${computeWorkerConcurrency(8, 0)},${computeWorkerConcurrency(8, 3)},${computeWorkerConcurrency(8, 32)}`,
    '1,3,8');

  assert(logger, 'hardwareProfileKey normalizes whitespace cleanly',
    hardwareProfileKey({ platform: 'darwin', arch: 'arm64', cpuModel: 'Apple M2 Max', nodeVersion: 'v24.11.1' }),
    'darwin-arm64-Apple_M2_Max-v24.11.1');

  // === Per-Class Summary (Never Blended) ===

  {
    const rows = [
      { name: 'fib', workload: 'call', inMeans: true, samplesA: [0.010, 0.010], samplesB: [0.005, 0.005] },
      { name: 'tak', workload: 'call', inMeans: true, samplesA: [0.020, 0.020], samplesB: [0.020, 0.020] },
      { name: 'sum', workload: 'fixnum', inMeans: true, samplesA: [0.010, 0.010], samplesB: [0.010, 0.010] },
      { name: 'equal', workload: 'list', inMeans: false, samplesA: [1.0], samplesB: [0.5] }
    ];
    const classes = summarizeComparison(rows);
    assert(logger, 'summarizeComparison groups by class and excludes inMeans=false',
      classes.map((c) => c.workload).join(','), 'call,fixnum');
    const call = classes.find((c) => c.workload === 'call');
    assert(logger, 'geomean of 2.0x and 1.0x speedups is sqrt(2)',
      Math.abs(call.geometricMean - Math.sqrt(2)) < 1e-12, true);
    assert(logger, 'worst and best entries are tracked accurately',
      `${call.worst.name}:${call.best.name}`, 'tak:fib');
  }
}
