/**
 * The canonical R7RS suite's protocol, apart from any interpreter: assembling a
 * run, building its input, reading its result line, and choosing a repetition
 * count.
 *
 * Kept apart from `r7rs_harness.js`, which runs a program under this branch's
 * interpreter and imports it to do so, because some of what runs a benchmark
 * must not load that interpreter at all: the worker that measures the `main`
 * branch's interpreter loads that one instead (`r7rs_main_worker.js`), and the
 * comparison across implementations (`compare_r7rs.js`) assembles programs for
 * a dozen Schemes and runs none of them itself. `r7rs_harness.js` re-exports
 * everything here, so what imported these from it still does.
 *
 * ## The protocol
 *
 * Upstream assembles each run by concatenating
 *
 *     <implementation prelude> <program>.scm common.scm <postlude> common-postlude.scm
 *
 * and piping `inputs/<program>.input` to standard input. The program reads a
 * repetition `count`, its own parameters and the expected result from that
 * stream and hands them to `run-r7rs-benchmark` in `common.scm`, which runs the
 * thunk `count` times, checks the result, and prints the elapsed time measured
 * with R7RS `current-jiffy`.
 *
 * ## Glue
 *
 * Upstream's programs need nothing R7RS-small lacks. One of ours does:
 * `sjscompiler`, this implementation's compiler, calls procedures of SRFIs 1,
 * 151 and 152. For such a program, each Scheme has glue --
 * `glue/<program>/<scheme>.scm`, made with the program -- that gives them,
 * from the Scheme's own libraries where it has them, inserted after the
 * program's import declaration (`programGlue`); and, where a column's prelude
 * cannot take the program at all, a prelude of the program's own for that
 * Scheme, `glue/<program>/<scheme>-prelude.scm`, in its place. Each assembler
 * is told which Scheme it assembles for, as the columns name them.
 */

import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

import { R7RS_BENCHMARKS } from '../r7rs/manifest.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));

/** Default location of the vendored suite. */
export const R7RS_DIR = path.join(__dirname, '..', 'r7rs');

/**
 * Where a program's `(import ...)` declaration is, however many lines it
 * spans: from the line it starts to its closing parenthesis, and the line's end.
 * @param {string} source - The program's source.
 * @returns {{start: number, end: number}|null} Its extent, or null if none.
 */
function importExtent(source) {
  const found = /^\(import\b/m.exec(source);
  if (found === null) return null;
  let depth = 0;
  for (let i = found.index; i < source.length; i++) {
    if (source[i] === '(') depth++;
    else if (source[i] === ')' && --depth === 0) {
      const lineEnd = /^[ \t]*\r?\n?/.exec(source.slice(i + 1))[0].length;
      return { start: found.index, end: i + 1 + lineEnd };
    }
  }
  return null;
}

/**
 * The directory a program runs in. Upstream runs every program from the
 * suite's root, and several open their data by a path relative to it --
 * `dynamic` reads "inputs/dynamic.data", `read1` "inputs/parsing.data" -- so
 * that is where one runs, rather than rewriting paths inside sources meant to
 * stay verbatim. A program that writes many files (`writesFiles` in the
 * manifest) -- `slatex` writes auxiliary files into `outputs/` under where it
 * runs, under new names each iteration, thousands in a long run -- runs in a
 * directory of its own under the suite's `outputs/`, which git ignores, with
 * the suite's `inputs/` linked into it and an `outputs/` of its own, so that
 * its paths mean what they mean from the root and its files are kept together
 * apart from the others'. A run that may go on beside another of the same
 * program -- the correctness pass runs each interpreted and compiled at once
 * -- names itself, and has a directory apart, or one would delete a file the
 * other had just found.
 * @param {string} name - Program name.
 * @param {string} [dir] - Suite directory.
 * @param {string} [apart] - The run's name, for a directory of its own.
 * @returns {string} The directory.
 */
export function workingDirectory(name, dir = R7RS_DIR, apart = null) {
  const bench = R7RS_BENCHMARKS.find((b) => b.name === name);
  if (!bench?.writesFiles) return dir;
  const own = path.join(dir, 'outputs', apart ? `${name}-${apart}` : name);
  fs.mkdirSync(path.join(own, 'outputs'), { recursive: true });
  try {
    fs.symlinkSync(path.join('..', '..', 'inputs'), path.join(own, 'inputs'));
  } catch (e) {
    if (e.code !== 'EEXIST') throw e;
  }
  return own;
}

/**
 * Escapes a string for inclusion as a Scheme string literal.
 * @param {string} text - Arbitrary text.
 * @returns {string} A Scheme string literal denoting that text.
 */
export function schemeStringLiteral(text) {
  return '"' + text.replace(/\\/g, '\\\\').replace(/"/g, '\\"') + '"';
}

/**
 * Builds the prelude that stands in for upstream's per-implementation prelude.
 *
 * Upstream preludes exist to name the implementation and to import whatever
 * that Scheme calls its R7RS libraries. Ours additionally redirects `read`,
 * since the input arrives as text rather than on standard input.
 *
 * @param {string} inputText - The contents of the program's `.input` file.
 * @param {string} implName - Name reported by `this-scheme-implementation-name`.
 * @returns {string} Scheme source.
 */
export function buildPrelude(inputText, implName) {
  return `(define %bench-input-port (open-input-string ${schemeStringLiteral(inputText)}))
(define %bench-read read)
(define (read . port)
  (if (null? port)
      (%bench-read %bench-input-port)
      (%bench-read (car port))))
(define (this-scheme-implementation-name) ${schemeStringLiteral(implName)})
`;
}

/**
 * A benchmark program's source, as vendored.
 * @param {string} name - Program name, without extension.
 * @param {string} [dir] - Suite directory.
 * @returns {string} Scheme source.
 */
export function programSource(name, dir = R7RS_DIR) {
  return fs.readFileSync(path.join(dir, 'src', `${name}.scm`), 'utf8');
}

/**
 * A program's `(import ...)` declaration.
 * @param {string} source - The program's source.
 * @returns {string} The declaration.
 */
export function importsOf(source) {
  const extent = importExtent(source);
  if (extent === null) throw new Error('the program has no import declaration');
  return source.slice(extent.start, extent.end);
}

/**
 * A program's source with its `(import ...)` declaration removed.
 * @param {string} source - The program's source.
 * @returns {string} Scheme source.
 */
export function withoutImports(source) {
  const extent = importExtent(source);
  return extent === null ? source : source.slice(0, extent.start) + source.slice(extent.end);
}

/**
 * Reads a benchmark program with its `(import ...)` form removed.
 * @param {string} name - Program name, without extension.
 * @param {string} [dir] - Suite directory.
 * @returns {string} Scheme source.
 */
export function readProgram(name, dir = R7RS_DIR) {
  return withoutImports(programSource(name, dir));
}

/**
 * What a program needs, for one Scheme, that R7RS-small lacks: the program's
 * glue for that Scheme, or nothing if it has none. A glue file names lines of
 * a reference implementation, which is not kept in this repository, with
 *
 *     ;;@reference <source> <file> <first>-<last> ...
 *
 * and they are copied in from where `r7rs/fetch_references.js` fetched them.
 * @param {string} name - Program name.
 * @param {string|null|undefined} scheme - The Scheme, as the columns name
 *   them (`scheme-js`, `main`, `gambit`, `chez` ...), or none.
 * @param {string} [dir] - Suite directory.
 * @returns {string} Scheme source, or "".
 */
export function programGlue(name, scheme, dir = R7RS_DIR) {
  if (!scheme) return '';
  const file = path.join(dir, 'glue', name, `${scheme}.scm`);
  if (!fs.existsSync(file)) return '';
  return fs.readFileSync(file, 'utf8').replace(/^;;@reference (\S+) (\S+) (.*)$/gm, (line, source, within, ranges) => {
    const copy = path.join(dir, 'downloads', source, within);
    if (!fs.existsSync(copy)) {
      throw new Error(`${name} needs ${source} for ${scheme}: fetch it with node benchmarks/r7rs/fetch_references.js`);
    }
    const lines = fs.readFileSync(copy, 'utf8').split('\n');
    return [`;; From ${source}, ${within}:`, ...ranges.trim().split(/\s+/).flatMap((range) => {
      const [first, last] = range.split('-').map(Number);
      return lines.slice(first - 1, last);
    })].join('\n');
  });
}

/**
 * A program's own prelude for one Scheme, used in place of the column's, or
 * null if it has none.
 * @param {string} name - Program name.
 * @param {string|null|undefined} scheme - The Scheme, or none.
 * @param {string} [dir] - Suite directory.
 * @returns {string|null} Scheme source.
 */
export function programPrelude(name, scheme, dir = R7RS_DIR) {
  if (!scheme) return null;
  const file = path.join(dir, 'glue', name, `${scheme}-prelude.scm`);
  return fs.existsSync(file) ? fs.readFileSync(file, 'utf8') : null;
}

/**
 * A program with some glue after its import declaration, or before everything
 * if it has none, as when its imports were removed.
 * @param {string} source - The program.
 * @param {string} glue - The glue, or "".
 * @returns {string} Scheme source.
 */
export function withGlue(source, glue) {
  if (glue === '') return source;
  const extent = importExtent(source);
  const at = extent === null ? 0 : extent.end;
  return `${source.slice(0, at)}${glue}\n${source.slice(at)}`;
}

/**
 * A program and its glue given one import declaration between them: the
 * library specifications of the glue's `(import ...)`, if it has one, added to
 * the program's, for a Scheme, Hoot, that takes a program only if it begins
 * with its one import declaration.
 * @param {string} source - The program.
 * @param {string} glue - The glue, or "".
 * @returns {{source: string, glue: string}} The program, its declaration
 *   grown, and the glue without its own.
 */
export function mergeGlueImports(source, glue) {
  const own = importExtent(source);
  const theirs = importExtent(glue);
  if (own === null || theirs === null) return { source, glue };
  const declaration = glue.slice(theirs.start, theirs.end).trimEnd();
  const specifications = declaration.slice('(import'.length, -1);
  const close = source.slice(0, own.end).lastIndexOf(')');
  return {
    source: `${source.slice(0, close)}\n       ${specifications.trim()}${source.slice(close)}`,
    glue: glue.slice(0, theirs.start) + glue.slice(theirs.end)
  };
}

/**
 * Reads one of the suite's own files: `common.scm`, `common-postlude.scm`, or
 * an implementation's prelude or postlude.
 * @param {string} file - File name, under the suite's `src/`.
 * @param {string} [dir] - Suite directory.
 * @returns {string} Its text.
 */
export function suiteFile(file, dir = R7RS_DIR) {
  return fs.readFileSync(path.join(dir, 'src', file), 'utf8');
}

/**
 * Builds the input text for one run.
 *
 * Every program's input begins with a repetition count, followed by that
 * program's own parameters and the expected result. The count is always
 * supplied by the caller, because the right number of repetitions depends on
 * the implementation being measured: at a count that gives this interpreter a
 * second of work, Racket finishes in one tick of its millisecond clock and the
 * measurement means nothing. Each implementation is calibrated separately and
 * results are reported per iteration.
 *
 * Canonical sizes are far beyond what this implementation can run in a sitting
 * -- upstream's `fib` input asks for five repetitions of `fib(40)`, which takes
 * Gambit's interpreter 143 seconds. A program that needs a smaller size carries
 * replacement parameters in the manifest, written out in full so that reading
 * the manifest tells you exactly what was run. The canonical file stays in the
 * tree verbatim, and is used as-is whenever the manifest supplies no override.
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement text for everything after the
 *   count, or null to keep the canonical parameters.
 * @param {number} count - Repetitions.
 * @param {string} [dir] - Suite directory.
 * @returns {string} Input text.
 */
export function buildInput(name, params, count, dir = R7RS_DIR) {
  if (params !== null && params !== undefined) return `${count}\n${params}\n`;
  const canonical = fs.readFileSync(path.join(dir, 'inputs', `${name}.input`), 'utf8');
  // Replace the first datum -- the count -- leaving any leading comment block
  // in place. Several input files open with a paragraph explaining the sizes.
  return canonical.replace(/^((?:\s*;[^\n]*\n)*\s*)(\S+)/, `$1${count}`);
}

/**
 * Assembles the full source for one benchmark run.
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {string} implName - Implementation name for the CSV line.
 * @param {string} [dir] - Suite directory.
 * @param {string|null} [scheme] - Whose glue to take (`assembleParts`).
 * @returns {string} Complete Scheme source, ready to evaluate.
 */
export function assemble(name, params, count, implName, dir = R7RS_DIR, scheme = 'scheme-js') {
  const { prelude, body } = assembleParts(name, params, count, implName, dir, scheme);
  return `${prelude}\n${body}`;
}

/**
 * Assembles a run as two parts: the harness prelude and the benchmark itself.
 *
 * They are kept apart because the compiler tier must not be pointed at the
 * prelude. The prelude is scaffolding this harness wrote -- a `read` shim and
 * an implementation-name stub -- and compiling it would mean reporting a
 * measurement of our own test rig as if it were the workload. It also produced
 * a wrong answer: with the shim compiled, `sum` and `tak` returned inexact
 * results, which is a compiler-tier defect worth chasing separately but not one
 * this benchmark should be provoking.
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * The program's glue, if it has any, ends the prelude: it runs before the
 * program, in the environment the program runs in, as the imports it stands
 * for would, so that what it imports counts as imported rather than as the
 * program's own (`configurationChecks` in r7rs_harness.js).
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {string} implName - Implementation name for the CSV line.
 * @param {string} [dir] - Suite directory.
 * @param {string|null} [scheme] - Whose glue to take: this implementation's,
 *   unless told otherwise -- `main`'s for the tree before the compiler, or
 *   none.
 * @returns {{prelude: string, body: string}} The two parts.
 */
export function assembleParts(name, params, count, implName, dir = R7RS_DIR, scheme = 'scheme-js') {
  const common = suiteFile('common.scm', dir);
  // The programs are R7RS, where a dot is a character of an identifier --
  // `gcbench` names a record's accessor `node.left` -- so this implementation
  // reads them with its dot notation off, by the directive its reader takes.
  // Another implementation is given the program as it is.
  const directive = implName === 'scheme-js-4' ? ['#!no-dot-notation'] : [];
  const glue = programGlue(name, scheme, dir);
  return {
    prelude: [buildPrelude(buildInput(name, params, count, dir), implName), ...(glue ? [glue] : [])].join('\n'),
    body: [...directive, readProgram(name, dir), common, '(run-benchmark)'].join('\n')
  };
}

/**
 * Assembles a run as a program: the benchmark's own import declarations and
 * its glue, then the run as `assemble` makes it, so that it sees what it
 * imports and nothing else, as a page's script that begins with them does
 * (`benchmarks/run_bundle.js`).
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {string} implName - Implementation name for the CSV line.
 * @param {string} [dir] - Suite directory.
 * @returns {string} Complete Scheme source, a program with import declarations.
 */
export function assembleProgram(name, params, count, implName, dir = R7RS_DIR) {
  return withGlue(`${importsOf(programSource(name, dir))}\n${assemble(name, params, count, implName, dir, null)}`,
    programGlue(name, 'scheme-js', dir));
}

/**
 * A `read` that takes the next datum of `%bench-input` when given no port, and
 * reads the port it is given otherwise: `dynamic` and `read1` read data files.
 * @type {string}
 */
const EMBEDDED_READ = `(define %bench-read read)
(define (read . port)
  (if (pair? port)
      (%bench-read (car port))
      (let ((datum (car %bench-input)))
        (set! %bench-input (cdr %bench-input))
        datum)))`;

/**
 * Assembles a benchmark to be compiled ahead of time (`node repl.js --build`):
 * the program's own import declarations, its input as data, the program and
 * the shared postlude, as one program.
 *
 * Its input is written into the program as a quoted list, and `read` with no
 * port takes the next datum of it, as the canonical harness's `read` takes it
 * from a string port; `read` from a port -- `dynamic` and `read1` read data
 * files -- is the reader's, compiled with the program. The program is read with
 * dot notation off, as the interpreter's harness reads it (`assembleParts`).
 *
 * Built so, a program runs at one count. With `countFromEnvironment` the count
 * is instead read, as it starts, from the environment variable `R7RS_COUNT`,
 * so that one build serves every count calibration asks for. With
 * `countFromGlobal` it is read from the JavaScript global `R7RS_COUNT`, which
 * a free name of a program's is looked up in: the shells of other JavaScript
 * engines have no environment variables to read (`r7rs_shell_columns.js`).
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions, unless `countFromEnvironment`.
 * @param {string} implName - Implementation name for the CSV line.
 * @param {string} [dir] - Suite directory.
 * @param {{countFromEnvironment: (boolean|undefined), countFromGlobal: (boolean|undefined),
 *   scheme: (string|null|undefined)}} [options] -
 *   Options; `scheme` is whose glue to take, this implementation's unless
 *   told otherwise.
 * @returns {string} Complete Scheme source, a program with import declarations.
 */
export function assembleAhead(name, params, count, implName, dir = R7RS_DIR, options = {}) {
  const imports = importsOf(programSource(name, dir));
  const input = buildInput(name, params, options.countFromEnvironment || options.countFromGlobal ? 1 : count, dir);
  const data = options.countFromEnvironment
    ? `(define %bench-input (cons (string->number (%bench-getenv "R7RS_COUNT")) (cdr '(${input}\n))))`
    : options.countFromGlobal
      ? `(define %bench-input (cons R7RS_COUNT (cdr '(${input}\n))))`
      : `(define %bench-input '(${input}\n))`;
  return [
    imports,
    ...(options.countFromEnvironment
      ? ['(import (rename (only (scheme process-context) get-environment-variable) (get-environment-variable %bench-getenv)))']
      : []),
    ...[programGlue(name, options.scheme === undefined ? 'scheme-js' : options.scheme, dir)].filter(Boolean),
    '#!no-dot-notation',
    data,
    EMBEDDED_READ,
    `(define (this-scheme-implementation-name) ${schemeStringLiteral(implName)})`,
    readProgram(name, dir), suiteFile('common.scm', dir), '(run-benchmark)'
  ].join('\n');
}

/**
 * Assembles a benchmark for a Scheme that cannot take its input from standard
 * input the way the protocol does, with a prelude of the harness's own: the
 * prelude, the program's glue for it, the input as data with the `read` that
 * takes from it, the program without its imports, and the shared postlude.
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {string} prelude - The implementation's prelude.
 * @param {string} [dir] - Suite directory.
 * @param {string|null} [scheme] - Whose glue to take, or none.
 * @returns {string} Complete Scheme source.
 */
export function assembleEmbedded(name, params, count, prelude, dir = R7RS_DIR, scheme = null) {
  return [
    prelude,
    ...[programGlue(name, scheme, dir)].filter(Boolean),
    `(define %bench-input '(${buildInput(name, params, count, dir)}\n))`,
    EMBEDDED_READ,
    readProgram(name, dir), suiteFile('common.scm', dir), '(run-benchmark)'
  ].join('\n');
}

/**
 * Assembles a benchmark as upstream does for another implementation: its
 * prelude, the program, `common.scm`, its postlude if it has one, and the
 * shared postlude. Its input is given on standard input.
 * @param {string} name - Program name.
 * @param {{prelude: (string|null|undefined), ownPrelude: (string|undefined), postlude: (string|null|undefined),
 *   stripImports: (boolean|undefined), preludeAfterImports: (boolean|undefined)}} wrapper -
 *   The implementation's prelude and postlude files under the suite's `src/`,
 *   or, for a Scheme whose upstream prelude is not vendored, a prelude of this
 *   project's under the suite's `preludes/`; whether its programs are
 *   given without their `(import ...)`, as upstream's runner gives them to the
 *   Schemes that do not take R7RS libraries; and whether the prelude goes
 *   after the program's import declaration rather than before it, for a
 *   Scheme, Hoot, that takes a program only if it begins with its one import
 *   declaration -- the glue's imports, then, joining the program's
 *   (`mergeGlueImports`).
 * @param {string} [dir] - Suite directory.
 * @param {string|null} [scheme] - Whose glue to take, or none: the program's
 *   glue goes after its import declaration, or where it was, and the
 *   program's own prelude for the Scheme, if it has one, replaces the
 *   column's.
 * @returns {string} Complete Scheme source.
 */
export function assembleUpstream(name, wrapper, dir = R7RS_DIR, scheme = null) {
  const source = programSource(name, dir);
  const prelude = programPrelude(name, scheme, dir)
    ?? (wrapper.prelude ? suiteFile(wrapper.prelude, dir)
      : wrapper.ownPrelude ? fs.readFileSync(path.join(dir, 'preludes', wrapper.ownPrelude), 'utf8')
        : '');
  let glue = programGlue(name, scheme, dir);
  let program = wrapper.stripImports ? withoutImports(source) : source;
  if (wrapper.preludeAfterImports) ({ source: program, glue } = mergeGlueImports(program, glue));
  return [
    wrapper.preludeAfterImports ? '' : prelude,
    withGlue(program, wrapper.preludeAfterImports ? [glue, prelude].filter(Boolean).join('\n') : glue),
    suiteFile('common.scm', dir),
    wrapper.postlude ? suiteFile(wrapper.postlude, dir) : '',
    suiteFile('common-postlude.scm', dir)
  ].join('\n');
}

/**
 * Parses the elapsed time out of `run-r7rs-benchmark`'s output.
 *
 * The program prints a line beginning `+!CSVLINE!+` carrying
 * `<implementation>,<name>:<params>,<seconds>`, or the word `INCORRECT` in
 * place of the seconds when the result did not match the expected value. A
 * wrong answer is reported rather than thrown, because on this suite a wrong
 * answer is a finding about the implementation and not a broken benchmark.
 *
 * @param {string} output - Everything the program printed.
 * @returns {{seconds: (number|null), label: string, incorrect: boolean}} The
 *   parsed timing, the benchmark's self-reported label, and whether the result
 *   was rejected.
 */
export function parseCsvLine(output) {
  const line = output.split('\n').find((l) => l.includes('+!CSVLINE!+'));
  if (!line) return { seconds: null, label: '', incorrect: false };
  const fields = line.slice(line.indexOf('+!CSVLINE!+') + 11).split(',');
  const value = (fields[2] || '').trim();
  return {
    seconds: value === 'INCORRECT' ? null : parseFloat(value),
    label: (fields[1] || '').trim(),
    incorrect: value === 'INCORRECT'
  };
}

/**
 * Chooses a repetition count that puts a run well clear of the clock.
 *
 * Calibrating per implementation is the point: a count that gives this
 * interpreter a second of work gives Racket one tick of its millisecond clock,
 * and a single tick is not a measurement. Results are reported per iteration,
 * so the counts differing between implementations costs nothing.
 *
 * A zero reading means the probe finished inside one tick, which says nothing
 * about how long it took. Scaling from it would be dividing by a number we did
 * not measure, so it returns a large count and the caller measures again --
 * `calibrate` below does that loop.
 *
 * @param {number} secondsForOne - Time for a single iteration.
 * @param {number} target - Desired total seconds.
 * @returns {number} A repetition count of at least 1.
 */
export function calibrateCount(secondsForOne, target) {
  if (!(secondsForOne > 0)) return Math.max(1, Math.round(target * 1000));
  return Math.max(1, Math.round(target / secondsForOne));
}

/**
 * Measures one benchmark, raising the repetition count until the total is
 * long enough to mean something.
 *
 * A single calibrate-then-measure pass is not enough at the fast end. Racket
 * runs `deriv` a thousand times inside one tick of its millisecond clock, and
 * the resulting zero produced a per-iteration time of zero and a ratio of
 * `Infinity` -- a number that looks like a result and is not one. Each round
 * scales the count from what was actually observed, and a run that still reads
 * zero after the last round is reported as unmeasurable rather than as fast.
 *
 * The run that satisfies it is a measurement like any other, and is returned
 * as one.
 *
 * @param {function(number): {seconds: (number|null)}} runAt - Runs the
 *   benchmark at a given repetition count.
 * @param {number} target - Desired total seconds.
 * @param {number} [floor] - Total seconds below which a reading is rejected.
 *   Defaults to half the target, which is the point at which `checkResolution`
 *   is satisfied on this implementation's millisecond clock.
 * @param {number} [rounds] - How many times to raise the count.
 * @param {number} [start] - The count to try first: one that an implementation
 *   of about the same speed needed, which saves the short runs that would
 *   otherwise find it. Too large a start costs one long run, so a caller
 *   errs low.
 * @returns {{seconds: (number|null), count: number, unmeasurable: boolean,
 *   result: Object}} Per-iteration seconds, the count used, and the last raw result.
 */
export function calibrate(runAt, target, floor = null, rounds = 4, start = 1) {
  const minimum = floor === null ? target / 2 : floor;
  let count = Math.max(1, Math.floor(start));
  let result = runAt(count);
  for (let round = 0; round < rounds; round++) {
    if (result.seconds === null) break;
    if (result.seconds >= minimum) {
      return { seconds: result.seconds / count, count, unmeasurable: false, result };
    }
    // A zero says only that the run took less than a tick, however far less:
    // doubling from it, Racket's `deriv` ran out of rounds at three ticks.
    const grown = result.seconds > 0 ? count * 2 : count * 10;
    const next = Math.max(grown, calibrateCount(result.seconds / count, target));
    if (next === count) break;
    count = next;
    result = runAt(count);
  }
  if (result.seconds === null) {
    return { seconds: null, count, unmeasurable: false, result };
  }
  if (result.seconds <= 0) {
    return { seconds: null, count, unmeasurable: true, result };
  }
  return { seconds: result.seconds / count, count, unmeasurable: false, result };
}

/**
 * Reports whether a measured time is long enough for the clock behind it.
 *
 * Two of the three measurement bugs found in this project were a clock that
 * could not resolve the thing being timed, so this is stated with every result
 * rather than assumed.
 *
 * @param {number} seconds - The measured time.
 * @param {number} jiffiesPerSecond - The implementation's clock resolution.
 * @returns {{ok: boolean, message: (string|null)}} Whether the measurement is
 *   trustworthy, and if not, why not.
 */
export function checkResolution(seconds, jiffiesPerSecond) {
  const ticks = seconds * jiffiesPerSecond;
  if (ticks >= 500) return { ok: true, message: null };
  return {
    ok: false,
    message: `measured over ${Math.round(ticks)} clock ticks `
      + `(${jiffiesPerSecond} jiffies/s); raise the repetition count`
  };
}
