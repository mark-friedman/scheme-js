/**
 * Runs a single R7RS benchmark measurement in its own process.
 *
 * Exists because a benchmark can hang or exhaust the stack, and neither should
 * take the suite with it. On the first run of this suite, `takl` did not finish
 * one iteration in two minutes and `equal` did not finish at any size -- both
 * cases where a wrong answer would have been more convenient than none, and
 * both worth reporting as results rather than as a stalled harness. A process
 * of its own is also what `interp-pure` needs, since it empties the shipped
 * tables for the rest of the process (`r7rs_harness.js`).
 *
 * Reads a JSON request on argv and writes a JSON result to stdout, so the
 * parent can impose a wall-clock budget with `execFileSync`'s timeout and treat
 * a killed child as a timing-out benchmark. The request names the program, its
 * parameters, the count, and either a `mode` (`MODES` in `r7rs_harness.js`) or
 * the older `useCompiler`.
 *
 * Usage (not intended to be run by hand):
 *   node benchmarks/lib/r7rs_worker.js '<json request>'
 */

import { runR7rsBenchmark, workingDirectory } from './r7rs_harness.js';

/**
 * The lines of a run's output that say what it measured, as
 * `resultLines` in `r7rs_columns.js` keeps them for the other Schemes.
 * @param {string} output - What the run printed.
 * @returns {string[]}
 */
const resultLines = (output) => output.split('\n')
  .filter((l) => /^(Elapsed time|\+!CSVLINE!\+|ERROR)/.test(l.trim())).map((l) => l.trim());

const request = JSON.parse(process.argv[2]);

// Where upstream runs the program: the suite's root, whose data files several
// programs open by relative paths, or a directory of its own for one that
// writes files (`workingDirectory`), apart from a run of the same program
// beside it if the request names one.
process.chdir(workingDirectory(request.name, undefined, request.apart));

// The workload's own output would otherwise be interleaved with the result.
const chunks = [];
const realLog = console.log;
console.log = (...args) => chunks.push(args.join(' '));

let result;
try {
  const run = runR7rsBenchmark(request.name, request.params, request.count, {
    mode: request.mode,
    useCompiler: request.useCompiler,
    declineCaptures: request.declineCaptures
  });
  result = {
    seconds: run.seconds,
    incorrect: run.incorrect,
    error: run.error ? run.error.slice(0, 400) : null,
    compiled: run.compiled,
    definitions: run.definitions,
    compilingMs: run.compilingMs,
    checks: run.checks,
    lines: resultLines(run.output ?? '')
  };
} catch (e) {
  result = {
    seconds: null, incorrect: false, error: (e.message || String(e)).slice(0, 400),
    compiled: 0, definitions: 0
  };
}

console.log = realLog;
process.stdout.write(JSON.stringify(result));
