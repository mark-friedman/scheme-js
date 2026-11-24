/**
 * Runs one canonical program compiled by Hoot, the Scheme-to-WebAssembly
 * compiler, under Node or in a JavaScript engine's shell -- SpiderMonkey's or
 * JavaScriptCore's -- for the `hoot` column of `r7rs_columns.js` and the
 * columns of `r7rs_shell_columns.js`.
 *
 * A program Hoot compiles is a WebAssembly module, run by Hoot's JavaScript
 * runtime, `reflect.js`, with its own modules `reflect.wasm` and `wtf8.wasm`.
 * Hoot's own runner, `js-runner/load.js`, does what this does, and prints the
 * program's result after it; this prints nothing of its own, so that the
 * program's output is all there is, as for every other column.
 *
 * What to run comes from globals a script run before this one sets:
 *
 *     globalThis.R7RS_PROGRAM_FILE = '/path/to/program.wasm';
 *     globalThis.R7RS_HOOT_REFLECT_JS = '/path/to/reflect-js';     // holds reflect.js
 *     globalThis.R7RS_HOOT_REFLECT_WASM = '/path/to/reflect-wasm'; // reflect.wasm, wtf8.wasm
 *
 * or, when there is none, from the command line, in that order.
 *
 * Under Node the runtime takes its Node path: files and standard input by
 * `fs`, output by `process.stdout`, the program's input given on standard
 * input as upstream's runner gives it. In a shell, the runtime would take
 * the shell for a console with no files; so the shell is made to look like
 * Node (`shellNodeSurface` in `js_shell_host.js`), and the same path reads the
 * program's input from `R7RS_INPUT` and its files by the shell.
 */

const g = globalThis;
const underNode = typeof g.process === 'object' && g.process.versions?.node != null && g.process.versions.node !== 'shell';
const [program, reflectJs, reflectWasm] = g.R7RS_PROGRAM_FILE
  ? [g.R7RS_PROGRAM_FILE, g.R7RS_HOOT_REFLECT_JS, g.R7RS_HOOT_REFLECT_WASM]
  : g.process.argv.slice(2);

// `reflect.js` is a script: Node loads it as a CommonJS module, a shell runs
// it in the global, where its classes are global bindings.
let hoot;
if (underNode) {
  const { createRequire } = await import('node:module');
  hoot = createRequire(import.meta.url)(`${reflectJs}/reflect.js`);
} else {
  g.load(`${reflectJs}/reflect.js`);
  hoot = { Scheme: (0, g.eval)('Scheme'), SchemeQuitError: (0, g.eval)('SchemeQuitError') };
}

try {
  await hoot.Scheme.load_main(program, { reflect_wasm_dir: reflectWasm, user_imports: {} });
} catch (e) {
  if (!(e instanceof hoot.SchemeQuitError)) {
    console.error(`error: ${e?.message ?? e}`);
    if (underNode) g.process.exitCode = 1;
  }
} finally {
  g.shellFs?.flushOutput();
}
