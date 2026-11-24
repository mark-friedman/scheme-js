/**
 * Shared benchmark harness for scheme-js-4.
 *
 * Runs a benchmark program as the REPL runs one, with the standard libraries
 * imported at the top level, and times `(bench-run)` from the JS side so that
 * timing does not itself go through the interpreter.
 *
 * The libraries are imported, not their files read into the program's
 * environment, so that a macro of theirs means what it means in a user's
 * program: the names its expansion introduces are its library's bindings, not
 * names looked up where it is used (R136 in `docs/compiler_findings.md`). Each
 * run loads them into a registry of its own, as `benchmarks/run_tier.js` runs
 * each program as a page of its own: interpreted from their source for the
 * interpreted tier, and for the compiled tier restored from the tables the
 * bundle ships, so that the library a benchmark calls is the one a user's
 * program calls.
 */

import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

import { withBenchmarkInterpreter } from './benchmark_interpreter.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
export const PROJECT_ROOT = path.join(__dirname, '..', '..');
export const PROGRAM_DIR = path.join(PROJECT_ROOT, 'benchmarks', 'programs');

export {
  STANDARD_IMPORTS, bundledSource, isPrebuilt, shippedLibraries, asOwnPage, withBenchmarkInterpreter, RUN_OPTIONS
} from './benchmark_interpreter.js';

/**
 * Renders a Scheme value as a comparable string. Used for correctness checks,
 * because results span BigInt, boolean and pair values.
 * @param {*} value - A Scheme value.
 * @returns {string} A stable textual representation.
 */
export function renderResult(value) {
  if (value === null) return '()';
  if (value === true) return '#t';
  if (value === false) return '#f';
  if (typeof value === 'bigint') return value.toString();
  if (value && typeof value === 'object' && 'car' in value && 'cdr' in value) {
    return `(${renderResult(value.car)} . ${renderResult(value.cdr)})`;
  }
  return String(value);
}

/**
 * Loads a benchmark program into a fresh interpreter and times `(bench-run)`.
 *
 * A fresh interpreter is used per benchmark so that global state from one
 * program (notably btsearch's `fail` and threads' ready queue) cannot leak into
 * another, and so that allocation from earlier runs does not distort GC timing.
 *
 * @param {Object} bench - A manifest entry.
 * @param {number} size - The size to bind to `bench-size`.
 * @param {number} runs - How many timed repetitions to perform.
 * @returns {{times: number[], median: number, result: string, error: (string|null)}}
 *   Timings in milliseconds, the median, the rendered result, and any error.
 */
export function runBenchmark(bench, size, runs) {
  const source = fs.readFileSync(path.join(PROGRAM_DIR, bench.file), 'utf8');
  const times = [];
  let result = null;
  let error = null;

  try {
    withBenchmarkInterpreter({}, ({ run }) => {
      run(`(define bench-size ${size})`);
      run(source);

      for (let i = 0; i < runs; i++) {
        const start = performance.now();
        const value = run('(bench-run)');
        times.push(performance.now() - start);
        result = renderResult(value);
      }
    });
  } catch (e) {
    error = e.message;
  }

  times.sort((a, b) => a - b);
  const median = times.length > 0 ? times[Math.floor(times.length / 2)] : null;
  return { times, median, result, error };
}
