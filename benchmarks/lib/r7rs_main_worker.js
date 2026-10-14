/**
 * Runs a single R7RS benchmark measurement under another branch's interpreter
 * -- by default `main`'s, the interpreter as it was before the compiler effort
 * -- in its own process, as `r7rs_worker.js` runs one under this branch's.
 *
 * That interpreter is loaded from a copy of the branch's tree
 * (`main_snapshot.js`), by URL, so this process never loads this branch's
 * interpreter beside it: it imports only the protocol (`r7rs_protocol.js`),
 * which imports no interpreter. It is set up as `main`'s own CLI sets it up --
 * a file resolver over its libraries, then the standard libraries imported at
 * the top level -- except that no debugger is attached: the CLI attaches one
 * whose every call costs a frame of its own, which is a cost of the CLI, not
 * of the interpreter. Each form is analyzed and run as `main`'s own benchmark
 * runner runs one.
 *
 * Reads a JSON request on argv -- `{name, params, count, mainSrc}`, `mainSrc`
 * the copy's root -- and writes a JSON result to stdout.
 *
 * Usage (not intended to be run by hand):
 *   node benchmarks/lib/r7rs_main_worker.js '<json request>'
 */

import fs from 'fs';
import path from 'path';
import { pathToFileURL } from 'url';

import { R7RS_DIR, assembleParts, parseCsvLine, workingDirectory } from './r7rs_protocol.js';

/**
 * The standard libraries `main`'s CLI imports at its top level, but for those
 * of its own extensions a benchmark does not use. `main` has no
 * `(scheme inexact)`: its `sin`, `exp` and the rest are global primitives.
 * @type {string}
 */
const MAIN_IMPORTS = `(import (scheme base) (scheme write) (scheme read) (scheme char) (scheme cxr)
  (scheme time) (scheme complex) (scheme file) (scheme process-context) (scheme case-lambda)
  (scheme lazy))`;

/**
 * A resolver of library files over a tree's libraries, as `main`'s CLI
 * resolves them, without the current directory, which here is the suite's.
 * @param {string} root - The tree's root.
 * @returns {function(string[]): string} From a library name to its source.
 */
function resolverOver(root) {
  const dirs = [path.join(root, 'src/core/scheme'), path.join(root, 'src/extras/scheme')];
  return (libraryName) => {
    const relative = libraryName.join('/');
    const last = libraryName[libraryName.length - 1];
    for (const dir of dirs) {
      for (const candidate of [relative, `${relative}.sld`, `${relative}.scm`, `${last}.sld`, last]) {
        const file = path.join(dir, candidate);
        if (fs.existsSync(file) && fs.statSync(file).isFile()) return fs.readFileSync(file, 'utf8');
      }
    }
    throw new Error(`Library not found: ${libraryName.join(' ')}`);
  };
}

/**
 * Runs one benchmark under the tree's interpreter.
 * @param {{name: string, params: (string|null), count: number, mainSrc: string}} request -
 *   What to run, and the tree's root.
 * @returns {Promise<{seconds: (number|null), incorrect: boolean, error: (string|null), lines: string[]}>}
 *   The time, whether the answer was wrong, why it failed, and the lines of
 *   its output that say what it measured.
 */
async function run(request) {
  const load = (file) => import(pathToFileURL(path.join(request.mainSrc, file)).href);
  const { createInterpreter } = await load('src/core/interpreter/index.js');
  const { analyze } = await load('src/core/interpreter/analyzer.js');
  const { parse } = await load('src/core/interpreter/reader.js');
  const { setFileResolver } = await load('src/core/interpreter/library_loader.js');

  // The tree's interpreter does not take the directive this branch's reader
  // reads its programs with, so it is not named for it (`assembleParts`); and
  // it has none of the SRFIs a program may need, so takes its own glue.
  const { prelude, body } = assembleParts(request.name, request.params, request.count, 'scheme-js-main', R7RS_DIR,
    'main');
  const chunks = [];
  const realLog = console.log;
  console.log = (...args) => chunks.push(args.join(' '));
  let error = null;
  try {
    const { interpreter, env } = createInterpreter();
    setFileResolver(resolverOver(request.mainSrc));
    for (const source of [MAIN_IMPORTS, prelude, body]) {
      for (const form of parse(source)) {
        interpreter.run(analyze(form), env, [], undefined, { jsAutoConvert: 'raw' });
      }
    }
  } catch (e) {
    error = (e.message || String(e)).slice(0, 400);
  } finally {
    console.log = realLog;
  }
  const output = chunks.join('\n');
  const parsed = parseCsvLine(output);
  const lines = output.split('\n').filter((l) => /^(Elapsed time|\+!CSVLINE!\+|ERROR)/.test(l.trim())).map((l) => l.trim());
  return { seconds: parsed.seconds, incorrect: parsed.incorrect, error, lines };
}

// Programs open their data by a path relative to the suite, as upstream runs
// them (`workingDirectory`).
const request = JSON.parse(process.argv[2]);
process.chdir(workingDirectory(request.name));
const result = await run(request);
process.stdout.write(JSON.stringify(result));
