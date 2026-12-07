/**
 * Plain JavaScript versions of the suite's programs, for `compare_r7rs.js`.
 *
 * The founding question was how far this implementation is from plain
 * JavaScript -- 650x on `fib(30)`, interpreted. These answer it for the
 * compiled configurations: each program is translated faithfully, the same
 * algorithm on the same data -- a list of pairs, a vector an array, a symbol
 * one object for each name -- as a JavaScript programmer would write it, with
 * none of the checks and none of the numeric tower Scheme's semantics ask for.
 * So the gap to them is what this implementation's compiling and those
 * semantics cost on the same engine, separate from what the engine itself
 * costs, which the native compilers' columns include. `plain_js/README.md`
 * gives the rules a translation follows.
 *
 * Each program is a file of `plain_js/`, a script that adds its setup to
 * `PLAIN_JS_KERNELS`, over the data and procedures `plain_js/scheme.js` shares.
 * A setup reads its input as the Scheme program's `run-benchmark` does, with
 * `read` (and is given the reader, to read integers too big for a number as
 * `BigInt`s), and gives back what that passes to `run-r7rs-benchmark`: the run's
 * name, the count, the thunk and the check of its result. This module times
 * the thunk as `run-r7rs-benchmark` does and prints the same result line.
 *
 * Run as `node plain_js_kernels.js <program>`, from the suite's directory, with
 * the program's input on standard input, as `r7rs_harness.js` builds it.
 *
 * In the shell of another JavaScript engine, which has neither standard input
 * as a stream nor `process`, `scheme.js` and the program's file are loaded as
 * scripts first, then this as a module after a script that names the program
 * and gives its input as text (`r7rs_shell_columns.js`):
 *
 *     globalThis.R7RS_PLAIN_PROGRAM = 'fib';
 *     globalThis.R7RS_INPUT = '1000\n30\n832040\n';
 *
 * So it imports nothing there; under Node it imports the scripts itself.
 */

/**
 * The programs with a plain version: each a file `plain_js/<name>.js`.
 * @type {Array<string>}
 */
export const PLAIN_JS_PROGRAMS = [
  'fib', 'tak', 'takl', 'ack', 'deriv', 'divrec', 'diviter', 'sum', 'primes', 'nqueens', 'puzzle', 'pi',
  'chudnovsky', 'fibfp', 'sumfp', 'mbrot', 'mbrotZ', 'fft', 'simplex', 'pnpoly', 'ray', 'browse',
  'destruc', 'peval', 'maze', 'mazefun', 'quicksort', 'earley', 'graphs', 'lattice', 'nboyer', 'sboyer',
  'paraffins', 'array1', 'bv2string', 'matrix', 'string', 'read1', 'parsing',
  'modular-adt', 'values-pipeline', 'lazy-streams', 'hash-text', 'symbolic-rewriter'
];

/**
 * Runs one program as `run-r7rs-benchmark` runs the Scheme program: its setup
 * reads the input, then the thunk runs the count of times, and the last result
 * is checked.
 * @param {string} name - The program.
 * @param {string} input - Its input, as `buildInput` in `r7rs_protocol.js`
 *   makes it.
 * @returns {string} The result line.
 */
export function runKernel(name, input) {
  const setup = globalThis.PLAIN_JS_KERNELS?.[name];
  if (!setup) throw new Error(`no plain JavaScript version of ${name}`);
  const reader = new globalThis.PlainScheme.Reader(input);
  const run = setup(() => reader.read(), reader);
  const start = performance.now();
  let result = false;
  for (let i = 0; i < run.count; i++) result = run.thunk();
  // The check before the clock is read, as `run-r7rs-benchmark` checks it.
  const right = run.ok(result);
  const seconds = (performance.now() - start) / 1000;
  return `+!CSVLINE!+plain-javascript,${run.name},${right ? seconds : 'INCORRECT'}`;
}

// Under Node, the scripts a shell would have loaded first, unless something has.
const node = typeof process !== 'undefined' && process.getBuiltinModule;
if (node && !globalThis.PlainScheme) {
  await import('./plain_js/scheme.js');
  for (const program of PLAIN_JS_PROGRAMS) await import(`./plain_js/${program}.js`);
}

// The globals first: under Node too, a script run before this module may give them.
if (typeof globalThis.R7RS_PLAIN_PROGRAM === 'string') {
  console.log(runKernel(globalThis.R7RS_PLAIN_PROGRAM, globalThis.R7RS_INPUT));
} else if (node && process.argv?.[1]?.endsWith('plain_js_kernels.js')) {
  console.log(runKernel(process.argv[2], process.getBuiltinModule('fs').readFileSync(0, 'utf8')));
}
