/**
 * Runs one canonical program under BiwaScheme or LIPS, two Schemes written in
 * JavaScript, inside a JavaScript engine's shell -- SpiderMonkey's or
 * JavaScriptCore's -- or under Node, for the columns of
 * `r7rs_shell_columns.js`.
 *
 * Under Node each has a command-line program (`biwas`, LIPS's `bin/lips.js`)
 * that reads a file with `fs` and writes with `process.stdout`; neither can
 * run in a shell. So this module loads each one's ES module build and does
 * what its command-line program does: BiwaScheme's `run`, an interpreter
 * evaluating the file's text; LIPS's, its standard library bootstrapped from
 * `dist/std.xcb`, its files given, and then the file executed. The program, assembled by the
 * harness with a prelude of this project's (`assembleEmbedded` in
 * `r7rs_protocol.js`), has its input in it as data, as both columns under Node
 * do.
 *
 * A script run before this module names what to run:
 *
 *     globalThis.R7RS_SCHEME = 'biwascheme';          // or 'lips'
 *     globalThis.R7RS_SCHEME_MODULE = '/path/to/biwascheme.mjs';  // or lips.esm.js
 *     globalThis.R7RS_LIPS_STD = '/path/to/std.xcb';  // LIPS only
 *     globalThis.R7RS_PROGRAM_FILE = '/path/to/program.scm';
 *
 * Neither build loads outside a browser or Node without a little of a
 * browser's surface, which the harness gives in the same script
 * (`BROWSER_SURFACE` in `r7rs_shell_columns.js`).
 */

/**
 * A file's text, or its bytes: by the shell's own function, or Node's `fs`.
 * @param {string} file - Its path.
 * @param {boolean} [binary] - Bytes, as a `Uint8Array`, rather than text.
 * @returns {string|Uint8Array}
 */
function readFileAs(file, binary = false) {
  const g = globalThis;
  if (typeof g.process === 'object' && g.process.versions?.node) {
    const fs = g.process.getBuiltinModule('fs');
    return binary ? new Uint8Array(fs.readFileSync(file)) : fs.readFileSync(file, 'utf8');
  }
  if (typeof g.os === 'object' && g.os.file) return binary ? g.os.file.readFile(file, 'binary') : g.os.file.readFile(file);
  return binary ? new Uint8Array(g.readFile(file, 'binary')) : g.readFile(file);
}

/**
 * Output as the Scheme writes it, a piece at a time, printed a line at a time,
 * since the shells print only whole lines.
 */
const out = {
  pending: '',
  write(text) {
    this.pending += text;
    let end;
    while ((end = this.pending.indexOf('\n')) >= 0) {
      console.log(this.pending.slice(0, end));
      this.pending = this.pending.slice(end + 1);
    }
  },
  flush() {
    if (this.pending !== '') console.log(this.pending);
    this.pending = '';
  }
};

/**
 * Runs the program under BiwaScheme, as `biwas` runs a file: an interpreter
 * whose error handler reports the error and stops.
 * @param {Object} BiwaScheme - BiwaScheme's module.
 * @param {string} source - The program.
 */
function runBiwaScheme(BiwaScheme, source) {
  BiwaScheme.Port.current_output = new BiwaScheme.Port.CustomOutput((text) => out.write(text));
  const intp = new BiwaScheme.Interpreter((e) => {
    out.flush();
    console.error(`error: ${e.message ?? e}`);
    throw e;
  });
  intp.evaluate(source);
}

/**
 * Runs the program under LIPS, as `bin/lips.js` runs a file: an interpreter
 * whose standard output writes as the command-line program's does, its
 * standard library bootstrapped, then the file executed.
 * @param {Object} lips - LIPS's module.
 * @param {string} source - The program.
 * @returns {Promise<void>}
 */
async function runLips(lips, source) {
  // Files, for the programs that open them: LIPS reaches them through an
  // `fs` with Node's callbacks, which its command-line program gives it, and
  // which here is Node's or, in a shell, the host file's.
  lips.set_fs(globalThis.shellFs ?? globalThis.process.getBuiltinModule('fs'));
  const interpreter = lips.Interpreter('repl', {
    stdout: lips.OutputPort(function (x) {
      out.write(typeof x === 'string' ? x : this.get('repr')(x));
    })
  });
  const std = lips.unserialize_bin(readFileAs(globalThis.R7RS_LIPS_STD, true));
  await interpreter.exec(std, { use_dynamic: false, env: lips.env.__parent__ });
  await interpreter.exec(source, { use_dynamic: false });
}

const scheme = globalThis.R7RS_SCHEME;
const source = readFileAs(globalThis.R7RS_PROGRAM_FILE);
const module = await import(globalThis.R7RS_SCHEME_MODULE);
try {
  if (scheme === 'biwascheme') runBiwaScheme(module.default, source);
  else if (scheme === 'lips') await runLips(module, source);
  else throw new Error(`R7RS_SCHEME must be biwascheme or lips, not ${scheme}`);
} catch (e) {
  out.flush();
  console.error(`error: ${e?.message ?? e}`);
}
out.flush();
globalThis.shellFs?.flushOutput();
