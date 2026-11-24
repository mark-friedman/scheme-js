/**
 * Runs one canonical program in this implementation's `interp` or `tier`
 * configuration inside a JavaScript engine's shell -- SpiderMonkey's or
 * JavaScriptCore's -- or under Node, for the columns of
 * `r7rs_shell_columns.js`.
 *
 * The harness, under Node, assembles the program as `runR7rsBenchmark` does
 * (`assembleAhead` in `r7rs_protocol.js`) and writes it to a file. A script
 * run before this module names the file and the configuration:
 *
 *     globalThis.R7RS_PROGRAM_FILE = '/path/to/program.scm';
 *     globalThis.R7RS_MODE = 'tier';
 *
 * and `js_shell_host.js`, run before it in a shell, supplies what the shell
 * lacks of Node -- with the prefix's call of `shellNodeSurface`, a `process`
 * that names Node, so that our file ports open files through the host file's
 * `fs`. The program is then run by `runProgramBody`, the same code that runs
 * it under Node, from the source tree, not a bundle.
 *
 * The program's output is held until it has run: it is printed only if the
 * run was the configuration named, and otherwise what went wrong is printed
 * to standard error, so that the harness never takes the time of a run that
 * was not the configuration it names.
 */

import { runProgramBody } from './r7rs_program_run.js';

/**
 * A file's text: by the shell's own function, or Node's `fs`.
 * @param {string} file - Its path.
 * @returns {string}
 */
function readText(file) {
  if (typeof globalThis.shellReadFile === 'function') return globalThis.shellReadFile(file);
  return globalThis.process.getBuiltinModule('fs').readFileSync(file, 'utf8');
}

const mode = globalThis.R7RS_MODE;
if (mode !== 'interp' && mode !== 'tier') throw new Error(`R7RS_MODE must be interp or tier, not ${mode}`);
const body = readText(globalThis.R7RS_PROGRAM_FILE);

const realLog = console.log;
const lines = [];
console.log = (...args) => lines.push(args.join(' '));
let run;
try {
  run = runProgramBody(body, mode);
} finally {
  console.log = realLog;
}
if (run.error !== null) {
  console.error(`error: ${run.error}`);
} else {
  for (const line of lines) console.log(line);
  console.log(`compiled ${run.compiled} of ${run.definitions}; compiling ${run.compilingMs.toFixed(1)} ms`);
}
globalThis.shellFs?.flushOutput();
