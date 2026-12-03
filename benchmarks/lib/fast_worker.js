/**
 * @fileoverview Worker process for `benchmarks/run_fast.js`.
 *
 * Runs inside the target repository directory (`A` or `B`) so module imports
 * resolve against that tree's `src/`, executes an optional short warm-up run in
 * the same V8 isolate before measuring the requested repetition count, and
 * emits a single JSON line to stdout.
 *
 * Usage:
 *   node benchmarks/lib/fast_worker.js '<json request>'
 */

import { runR7rsBenchmark, workingDirectory } from './r7rs_harness.js';

const request = JSON.parse(process.argv[2]);

// Isolate working directories (`outputs/<name>-<apart>`) for programs that write files.
process.chdir(workingDirectory(request.name, undefined, request.apart));

const chunks = [];
const realLog = console.log;
console.log = (...args) => chunks.push(args.join(' '));

let result;
try {
  // Discarded single-iteration warm-up inside this worker warms up V8 module parsing
  // and library ICs without altering the per-benchmark isolation of `runR7rsBenchmark`.
  if (request.warmup && request.count > 1 && request.mode !== 'interp-pure') {
    runR7rsBenchmark(request.name, request.params, 1, {
      mode: request.mode,
      declineCaptures: request.declineCaptures
    });
  }

  const run = runR7rsBenchmark(request.name, request.params, request.count, {
    mode: request.mode,
    declineCaptures: request.declineCaptures
  });

  const rawTotal = run.seconds;
  const totalSeconds = typeof rawTotal === 'number' && !Number.isNaN(rawTotal) ? rawTotal : null;
  const seconds = totalSeconds !== null && request.count > 0 ? totalSeconds / request.count : null;

  result = {
    seconds,
    totalSeconds,
    count: request.count,
    incorrect: Boolean(run.incorrect),
    error: run.error ? String(run.error).slice(0, 400) : null,
    compiled: run.compiled ?? 0,
    definitions: run.definitions ?? 0
  };
} catch (e) {
  result = {
    seconds: null,
    totalSeconds: null,
    count: request.count,
    incorrect: false,
    error: (e.message || String(e)).slice(0, 400),
    compiled: 0,
    definitions: 0
  };
}

console.log = realLog;
process.stdout.write(JSON.stringify(result));
