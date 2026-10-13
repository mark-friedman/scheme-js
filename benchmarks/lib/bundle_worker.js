/**
 * Runs one canonical benchmark through a page's entry in its own process, the
 * tier attached as a page attaches it, and reports the time it measured
 * itself (`benchmarks/run_bundle.js`).
 *
 * The entry is the page's, `src/packaging/scheme_entry.js`: as the source
 * modules, or as rollup bundled it, `dist/scheme.js`. Both are run the same
 * way -- the compiler loaded, the program's own code compiled, the program
 * evaluated as a page runs a script that begins with its imports -- so that
 * what differs between them is the bundling alone.
 *
 * Usage (not intended to be run by hand):
 *   node benchmarks/lib/bundle_worker.js '<json request>'
 * where the request is `{entry, source, name}`: the entry's path, the program,
 * and its name in the suite.
 */

import { pathToFileURL } from 'url';
import { workingDirectory } from './r7rs_harness.js';

const { entry, source, name } = JSON.parse(process.argv[2]);

// Several programs open their data by a path relative to the suite's root,
// and one writes files where it runs (`workingDirectory`).
process.chdir(workingDirectory(name));
const page = await import(pathToFileURL(entry).href);
await page.loadCompiler();
page.setUserCodeCompilation(true);

const lines = [];
const log = console.log;
console.log = (...args) => lines.push(args.join(' '));
let error = null;
try {
  page.schemeEval(source, { filename: 'benchmark.scm', program: true });
} catch (e) {
  error = String(e?.message ?? e).slice(0, 120);
}
console.log = log;
process.stdout.write(JSON.stringify({ output: lines.join('\n'), error }));
