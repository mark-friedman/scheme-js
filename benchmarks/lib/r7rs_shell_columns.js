/**
 * The JavaScript-based Schemes of the canonical R7RS comparison, each on three
 * JavaScript engines: V8 under Node, SpiderMonkey, and JavaScriptCore -- the
 * engines of Chrome, Firefox and Safari. A column of this module is a Scheme
 * and an engine, named `<scheme>-<engine>`: `sjs-tier-sm`, `lips-jsc`,
 * `gambit-js-node`.
 *
 * ## Why
 *
 * Every other figure of the comparison is V8's, and much of this compiler's
 * work has been shaped by what V8 does: its inlining budget, how it allocates,
 * what its optimizing tiers reward. Run on engines whose tiers, inlining and
 * allocation differ, the same programs say which of those gains are V8's
 * alone, and how this implementation stands among the other Schemes on
 * JavaScript where V8's choices do not apply.
 *
 * ## The engines
 *
 * SpiderMonkey and JavaScriptCore are run by their shells, as installed by
 * jsvu (`npx jsvu --engines=spidermonkey,javascriptcore`) under `~/.jsvu/bin`
 * as `sm` and `jsc`, or wherever `R7RS_SPIDERMONKEY` and `R7RS_JSC` name.
 * A shell has no Node: no `process`, no `fs`, no standard input as a stream.
 * So each run is a list of scripts the shell runs in turn:
 *
 *  1. `js_shell_host.js`, what the shells lack of the host the programs
 *     expect: `console` where missing, UTF-8 `TextEncoder` and `TextDecoder`,
 *     `performance.timeOrigin`, and files, after Node's `fs` (`shellFs`);
 *  2. a script the harness writes for the run, which gives the program what
 *     it would otherwise read -- its count, its input, the file to run -- as
 *     JavaScript globals, and the host each Scheme looks for: for this
 *     implementation and Hoot, which check for Node and then ask it for `fs`,
 *     a `process` that answers (`NODE_SURFACE`); for the Schemes that know
 *     only Node and the browser, a little of a browser's surface
 *     (`BROWSER_SURFACE`), with the files of the first;
 *  3. the program, or the module that runs it.
 *
 * The `node` engine runs the same scripts under Node -- the second by
 * `--import`, the first not at all, since Node has all of it -- so that each
 * Scheme's figures on the three engines come from one way of running it. They
 * are not the stock columns' figures: `sjs-ahead` reads its count from a
 * global, `gambit-js` runs as a page, not as Node, and `biwascheme` and
 * `lips` run their ES module builds, not their command-line programs.
 *
 * ## The Schemes
 *
 *  - `sjs-interp`, `sjs-tier`: this implementation's interpreter, and its
 *    compiler tier, as `r7rs_harness.js` describes them, run from the source
 *    tree by `r7rs_shell_driver.mjs` through `runProgramBody`, the code that
 *    runs them under Node.
 *  - `sjs-ahead`: the program compiled ahead of time with
 *    `node repl.js --build`, once for all three engines, its count read from
 *    the global `R7RS_COUNT`.
 *  - `gambit-js`: Gambit's upstream program, compiled with
 *    `gsc -target js -exe`, once for all three. Gambit's JavaScript runtime
 *    knows two hosts, Node and the browser, so it is run as a page: with a
 *    `window`, and `prompt`, by which its console reads standard input in a
 *    browser, giving the program's input a line at a time.
 *  - `hoot`: Hoot's build of upstream's program to WebAssembly, once for all
 *    three, run by `r7rs_hoot_driver.mjs` through Hoot's runtime, its input
 *    on standard input: Node's, or in a shell `R7RS_INPUT` read as standard
 *    input through `shellFs`.
 *  - `biwascheme`, `lips`: each one's ES module build, run by
 *    `r7rs_shell_embedded.mjs` as its command-line program runs a file, the
 *    program given its input as data after this project's prelude, as their
 *    stock columns are. Under Node, LIPS takes its Node path whatever it is
 *    given; in a shell, its browser path.
 *  - `plain-js`: `r7rs/plain_js_kernels.js`, for its seven programs.
 *
 * The programs that open files -- `read1`, `parsing`, `dynamic`, `ray`,
 * `slatex`, `sjscompiler`, `compiler` -- open them on every engine: through
 * Node's `fs` under Node, through `shellFs` in a shell. So each engine column
 * runs what its stock column runs; BiwaScheme, which has no file ports at
 * all, fails them on every engine, as it does in the stocktake.
 */

import { execFileSync, spawnSync } from 'child_process';
import fs from 'fs';
import os from 'os';
import path from 'path';
import { fileURLToPath, pathToFileURL } from 'url';

import {
  R7RS_DIR, assembleAhead, assembleEmbedded, assembleUpstream, buildInput, workingDirectory
} from './r7rs_protocol.js';
import {
  BUILD_MS, HOOT_DRIVER, HOOT_NODE_FLAGS, HOOT_WRAPPER, buildHoot, hootInstall, onPath, realPathOf, runCommand
} from './r7rs_columns.js';
import { PLAIN_JS_PROGRAMS } from '../r7rs/plain_js_kernels.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..', '..');
const HOST = path.join(HERE, 'js_shell_host.js');
const DRIVER = path.join(HERE, 'r7rs_shell_driver.mjs');
const EMBEDDED = path.join(HERE, 'r7rs_shell_embedded.mjs');
const KERNELS = path.join(R7RS_DIR, 'plain_js_kernels.js');

/**
 * A script given to a shell: its file, and whether it is a module.
 * @typedef {{file: string, module: boolean}} Script
 */

/**
 * The engines, each with the command that runs a list of scripts in turn in
 * one global, and where its command is. Node may be given flags of its own
 * for a Scheme -- Hoot's, for WebAssembly that V8 runs only when asked.
 * @type {Array<{key: string, label: string, command: function(): (string|null),
 *   args: function(Array<Script>, string[]=): string[]}>}
 */
export const ENGINES = [
  {
    key: 'node', label: 'V8 (Node)',
    command: () => process.execPath,
    // The program's own scripts by `--import`, the host file not at all.
    args: (scripts, nodeFlags = []) => {
      const own = scripts.filter((s) => s.file !== HOST);
      return [...nodeFlags, ...own.slice(0, -1).flatMap((s) => ['--import', pathToFileURL(s.file).href]),
        own[own.length - 1].file];
    }
  },
  {
    key: 'sm', label: 'SpiderMonkey',
    command: () => shellCommand('R7RS_SPIDERMONKEY', 'sm'),
    // A file not marked `-f` or `-m` would be taken as the script and every
    // file after it as its arguments.
    args: (scripts) => scripts.flatMap((s) => [s.module ? '-m' : '-f', s.file])
  },
  {
    key: 'jsc', label: 'JavaScriptCore',
    command: () => shellCommand('R7RS_JSC', 'jsc'),
    args: (scripts) => scripts.flatMap((s) => (s.module ? ['-m', s.file] : [s.file]))
  }
];

/**
 * A shell's command: the one an environment variable names, or jsvu's.
 * @param {string} variable - The environment variable.
 * @param {string} name - jsvu's name for it.
 * @returns {string|null} The command, or null when there is none.
 */
function shellCommand(variable, name) {
  const named = process.env[variable];
  if (named) return fs.existsSync(named) ? named : null;
  const jsvu = path.join(os.homedir(), '.jsvu', 'bin', name);
  return fs.existsSync(jsvu) ? jsvu : null;
}

/**
 * What a shell reports of its own version, for the record.
 * @returns {Object<string, string>}
 */
export function engineVersions() {
  const versions = {};
  for (const engine of ENGINES.filter((e) => e.key !== 'node')) {
    const command = engine.command();
    if (!command) continue;
    // SpiderMonkey's shell names its version; JavaScriptCore's names none, and
    // jsvu's record, below, gives its WebKit revision.
    const ran = engine.key === 'sm' ? spawnSync(command, ['--version'], { encoding: 'utf8', timeout: 30000 }) : null;
    versions[engine.key] = `${ran ? `${(ran.stdout ?? '').trim()} ` : ''}(${fs.realpathSync(command)})`;
  }
  // jsvu records what it installed, with the build of each.
  const status = path.join(os.homedir(), '.jsvu', 'status.json');
  if (fs.existsSync(status)) versions.jsvu = fs.readFileSync(status, 'utf8').replace(/\s+/g, ' ').trim();
  return versions;
}

/**
 * The browser a Scheme that knows only Node and the browser needs to see in
 * order to load, as JavaScript text: what each reads as it starts, and no
 * more. BiwaScheme's module reads `window.jQuery`, looks in `document` for
 * scripts to run, and listens for the page to load; LIPS's looks for its own
 * script tag, and its standard library reads `location` for its current
 * directory; Gambit's runtime takes `window` for a browser, and its console
 * reads standard input with `prompt`.
 * @type {Object<string, string>}
 */
export const BROWSER_SURFACE = {
  biwascheme: [
    'globalThis.window = globalThis;',
    'globalThis.document = { querySelector: () => null, querySelectorAll: () => [] };',
    'globalThis.addEventListener = () => {};'
  ].join('\n'),
  lips: [
    'globalThis.window = globalThis;',
    'globalThis.self = globalThis;',
    "globalThis.location = { origin: 'file://', pathname: '/', href: 'file:///' };",
    "globalThis.document = { readyState: 'complete', documentElement: {}, addEventListener: () => {},",
    '  querySelector: () => null, querySelectorAll: () => [] };',
    'globalThis.addEventListener = () => {};'
  ].join('\n'),
  gambit: [
    'globalThis.window = globalThis;',
    // The page's address is the run's directory, as a path: Gambit resolves a
    // file's name against it, and opens a path through its `fs`, where a URL
    // it would ask the user, by `confirm`, to trust.
    'globalThis.location = { href: `${globalThis.R7RS_CWD}/` };',
    // Files: a page's Gambit uses an `fs` it finds already given, as it would
    // BrowserFS's -- Node's, or in a shell the host file's -- with a `Buffer`
    // whose `from` views the bytes it reads into.
    'globalThis._os_fs = globalThis.shellFs ?? process.getBuiltinModule("fs");',
    'globalThis._os_buffer = globalThis.shellFs',
    '  ? { Buffer: { from: (bytes) => new Uint8Array(bytes) } } : process.getBuiltinModule("buffer");',
    // Input: a line per `prompt`. A page's Gambit reports an error only in the
    // text it asks `prompt` to show, its REPL's, once the input is used up and
    // just before it exits; that text goes to stderr, or the error is lost.
    '{',
    '  const lines = globalThis.R7RS_INPUT.split("\\n");',
    '  if (lines[lines.length - 1] === "") lines.pop();',
    '  globalThis.prompt = (shown) => {',
    '    if (lines.length > 0) return lines.shift();',
    '    const said = String(shown ?? "").replace(/\\u258b\\s*$/, "").trim();',
    '    if (said) console.error(said);',
    '    return null;',
    '  };',
    '}'
  ].join('\n')
};

/**
 * The host this implementation and Hoot look for, in a shell: a `process`
 * that names Node and gives the host file's `fs` (`shellNodeSurface` in
 * `js_shell_host.js`). Under Node, which has its own, it does nothing.
 * @type {string}
 */
export const NODE_SURFACE = 'globalThis.shellNodeSurface?.();';

/**
 * A JavaScript string literal.
 * @param {string} text - The text.
 * @returns {string}
 */
const literal = (text) => JSON.stringify(text);

/**
 * Writes the script that comes first in a run: the given globals, then any
 * browser surface.
 * @param {string} file - Where.
 * @param {Object<string, (string|number)>} globals - The globals.
 * @param {string} [surface] - A browser surface's text.
 * @returns {Script}
 */
function writePrefix(file, globals, surface = '') {
  const lines = Object.entries(globals).map(([key, value]) => `globalThis.${key} = ${literal(value)};`);
  fs.writeFileSync(file, `${lines.join('\n')}\n${surface}\n`);
  return { file, module: false };
}

/**
 * Runs a run's scripts on an engine, and reads its result line, as every
 * column does (`runCommand` in `r7rs_columns.js`).
 * @param {Object} engine - The engine.
 * @param {Array<Script>} scripts - What to run, in turn.
 * @param {Object} bench - The program.
 * @param {number} budget - Seconds.
 * @param {{input: (string|undefined), nodeFlags: (string[]|undefined)}} [options] -
 *   Standard input, which only Node's runs read, and Node's flags.
 * @returns {Object} As `runCommand` returns.
 */
function runOnEngine(engine, scripts, bench, budget, { input, nodeFlags } = {}) {
  const command = engine.command();
  if (!command) return { seconds: null, incorrect: false, error: `no ${engine.label} shell` };
  return runCommand(command, engine.args(scripts, nodeFlags), { budget, cwd: workingDirectory(bench.name), input });
}

/**
 * Reads a jiffies-per-second a run printed as its last line.
 * @param {Object} engine - The engine.
 * @param {Array<Script>} scripts - What to run.
 * @param {string[]} [nodeFlags] - Node's flags.
 * @returns {number|null}
 */
function clockOf(engine, scripts, nodeFlags = []) {
  const command = engine.command();
  if (!command) return null;
  const ran = spawnSync(command, engine.args(scripts, nodeFlags), { cwd: R7RS_DIR, encoding: 'utf8', input: '', timeout: 120000 });
  const value = parseInt(String(ran.stdout ?? '').trim().split('\n').pop(), 10);
  return Number.isFinite(value) ? value : null;
}

/**
 * A build made once for every engine: the first column to ask builds it, the
 * rest find it, keyed by what was built and for which program.
 * @param {Object} ctx - The run's context, which keeps the builds.
 * @param {string} key - What, and for which program.
 * @param {function(): Object} build - Makes it: as a column's `prepare` returns.
 * @returns {Object}
 */
function sharedBuild(ctx, key, build) {
  ctx.shellBuilds ??= new Map();
  if (!ctx.shellBuilds.has(key)) ctx.shellBuilds.set(key, build());
  return ctx.shellBuilds.get(key);
}

/**
 * Whether a column can run on an engine: the engine's command, and what the
 * Scheme needs.
 * @param {Object} engine - The engine.
 * @param {function(Object): (true|string)} [scheme] - The Scheme's own check.
 * @returns {function(Object): (true|string)}
 */
const availableOn = (engine, scheme = () => true) => (ctx) => {
  if (!engine.command()) {
    return `no ${engine.label} shell: install it with npx jsvu, or name it with ${engine.key === 'sm' ? 'R7RS_SPIDERMONKEY' : 'R7RS_JSC'}`;
  }
  return scheme(ctx);
};

/**
 * Where BiwaScheme's ES module build is: beside the `biwas` on `PATH`.
 * @param {Object} ctx - The run's context.
 * @returns {string|null}
 */
function biwaschemeModule(ctx) {
  const biwas = ctx.biwas ?? realPathOf('biwas');
  if (!biwas) return null;
  const module = path.join(path.dirname(biwas), '..', 'release', 'biwascheme.mjs');
  return fs.existsSync(module) ? module : null;
}

/**
 * Where LIPS's ES module build and its bootstrapped standard library are:
 * beside the `bin/lips.js` the run is given.
 * @param {Object} ctx - The run's context.
 * @returns {{module: string, std: string}|null}
 */
function lipsFiles(ctx) {
  if (!ctx.lips) return null;
  const dist = path.join(path.dirname(ctx.lips), '..', 'dist');
  const files = { module: path.join(dist, 'lips.esm.js'), std: path.join(dist, 'std.xcb') };
  return fs.existsSync(files.module) && fs.existsSync(files.std) ? files : null;
}

/**
 * The columns of one Scheme, one on each engine.
 * @param {Object} spec - `name`, `label`, `scheme` (whose glue it takes),
 *   `ours`, `available(ctx)`, `prepare(bench, ctx)` (as a column's, shared by
 *   every engine), `scripts(state, bench, count, ctx, dir)` (the scripts of
 *   one run), `clock(ctx, engine)`, and optionally `supports(bench)`,
 *   `input(bench, count)` (standard input, for Node's runs) and `nodeFlags`.
 * @returns {Array<Object>}
 */
function onEveryEngine(spec) {
  return ENGINES.map((engine) => ({
    name: `${spec.name}-${engine.key}`, label: `${spec.label}, on ${engine.label}`, scheme: spec.scheme,
    ours: spec.ours, engine: engine.key, family: spec.name,
    ...(spec.supports ? { supports: spec.supports } : {}),
    available: availableOn(engine, spec.available),
    prepare: (bench, ctx) => (spec.prepare ? spec.prepare(bench, ctx) : {}),
    run: (state, bench, count, ctx) => {
      const dir = path.join(ctx.dir, `${spec.name}-${engine.key}`);
      fs.mkdirSync(dir, { recursive: true });
      return runOnEngine(engine, spec.scripts(state, bench, count, ctx, dir), bench, ctx.budget,
        { input: spec.input ? spec.input(bench, count) : undefined, nodeFlags: spec.nodeFlags });
    },
    clock: (ctx) => spec.clock(ctx, engine)
  }));
}

/**
 * Our interpreter or tier on every engine.
 * @param {string} mode - `interp` or `tier`.
 * @param {string} label - What it is.
 * @returns {Array<Object>}
 */
function ourMode(mode, label) {
  return onEveryEngine({
    name: `sjs-${mode}`, label, scheme: 'scheme-js', ours: true,
    scripts: (state, bench, count, ctx, dir) => {
      const program = path.join(dir, `${bench.name}.scm`);
      fs.writeFileSync(program, assembleAhead(bench.name, bench.params, count, 'scheme-js-4'));
      return [
        { file: HOST, module: false },
        writePrefix(path.join(dir, 'prefix.js'), { R7RS_PROGRAM_FILE: program, R7RS_MODE: mode }, NODE_SURFACE),
        { file: DRIVER, module: true }
      ];
    },
    clock: () => 1000
  });
}

/**
 * Every column of this module, in the order the comparison lists them.
 * @type {Array<Object>}
 */
export const SHELL_COLUMNS = [
  ...ourMode('interp', 'scheme-js, system compiled, program interpreted'),
  ...ourMode('tier', 'scheme-js, compiler tier'),
  ...onEveryEngine({
    name: 'sjs-ahead', label: 'scheme-js, compiled ahead of time', scheme: 'scheme-js', ours: true,
    prepare: (bench, ctx) => sharedBuild(ctx, `sjs-ahead/${bench.name}`, () => {
      const program = path.join(ctx.dir, `shell-ahead-${bench.name}.scm`);
      // `.js`, not `.mjs`: a shell runs it as a script, after the scripts
      // before it, in their global.
      const output = path.join(ctx.dir, `shell-ahead-${bench.name}.js`);
      fs.writeFileSync(program, assembleAhead(bench.name, bench.params, 1, 'scheme-js-4-ahead', R7RS_DIR,
        { countFromGlobal: true }));
      const start = performance.now();
      const built = spawnSync(process.execPath, ['repl.js', '--build', program, '-o', output],
        { cwd: ROOT, encoding: 'utf8', timeout: BUILD_MS });
      if (built.status !== 0) {
        return { refused: `refused: ${(built.stderr || String(built.error)).trim().split('\n').join('; ').slice(0, 300)}` };
      }
      return { target: output, buildMs: performance.now() - start, bytes: fs.statSync(output).size };
    }),
    scripts: (state, bench, count, ctx, dir) => [
      { file: HOST, module: false },
      writePrefix(path.join(dir, 'prefix.js'), { R7RS_COUNT: count }, NODE_SURFACE),
      { file: state.target, module: false }
    ],
    clock: () => 1000
  }),
  ...onEveryEngine({
    name: 'gambit-js', label: 'Gambit, compiled to JavaScript', scheme: 'gambit', ours: false,
    available: () => (onPath('gsc') ? true : 'gsc not on PATH'),
    prepare: (bench, ctx) => sharedBuild(ctx, `gambit-js/${bench.name}`, () => buildGambit(bench.name, ctx.dir, R7RS_DIR)),
    scripts: (state, bench, count, ctx, dir) => [
      { file: HOST, module: false },
      writePrefix(path.join(dir, 'prefix.js'),
        { R7RS_INPUT: buildInput(bench.name, bench.params, count), R7RS_CWD: workingDirectory(bench.name) },
        BROWSER_SURFACE.gambit),
      { file: state.target, module: false }
    ],
    clock: (ctx, engine) => {
      const state = sharedBuild(ctx, 'gambit-js/clock-probe', () => buildGambit('clock-probe', ctx.dir, ctx.probeSuite));
      if (state.refused) return null;
      const prefix = writePrefix(path.join(ctx.dir, `gambit-clock-${engine.key}.js`), { R7RS_INPUT: '', R7RS_CWD: R7RS_DIR },
        BROWSER_SURFACE.gambit);
      return clockOf(engine, [{ file: HOST, module: false }, prefix, { file: state.target, module: false }]);
    }
  }),
  ...onEveryEngine({
    name: 'hoot', label: 'Hoot, compiled to WebAssembly', scheme: 'hoot', ours: false,
    available: () => (hootInstall() ? true : 'no Hoot: build it under ~/.cache/guile-hoot/, or name its tree with R7RS_HOOT'),
    prepare: (bench, ctx) => sharedBuild(ctx, `hoot/${bench.name}`, () => buildHootProgram(bench.name, ctx.dir, R7RS_DIR)),
    input: (bench, count) => buildInput(bench.name, bench.params, count),
    nodeFlags: HOOT_NODE_FLAGS,
    scripts: (state, bench, count, ctx, dir) => hootScripts(path.join(dir, 'prefix.js'), state.target,
      buildInput(bench.name, bench.params, count)),
    clock: (ctx, engine) => {
      const state = sharedBuild(ctx, 'hoot/clock-probe', () => buildHootProgram('clock-probe', ctx.dir, ctx.probeSuite));
      if (state.refused) return null;
      return clockOf(engine, hootScripts(path.join(ctx.dir, `hoot-clock-${engine.key}.js`), state.target, ''),
        HOOT_NODE_FLAGS);
    }
  }),
  ...embeddedScheme('biwascheme', 'BiwaScheme, interpreter (JavaScript)', 'BiwaScheme-prelude.scm',
    (ctx) => (biwaschemeModule(ctx) ? true : 'no BiwaScheme ES module beside the biwas on PATH'),
    (ctx) => ({ R7RS_SCHEME: 'biwascheme', R7RS_SCHEME_MODULE: biwaschemeModule(ctx) })),
  ...embeddedScheme('lips', 'LIPS, interpreter (JavaScript)', 'LIPS-prelude.scm',
    (ctx) => (lipsFiles(ctx) ? true : 'no LIPS: give --lips PATH-TO-lips.js, or R7RS_LIPS'),
    (ctx) => ({ R7RS_SCHEME: 'lips', R7RS_SCHEME_MODULE: lipsFiles(ctx).module, R7RS_LIPS_STD: lipsFiles(ctx).std })),
  ...onEveryEngine({
    name: 'plain-js', label: 'plain JavaScript', ours: false,
    supports: (bench) => PLAIN_JS_PROGRAMS.includes(bench.name),
    scripts: (state, bench, count, ctx, dir) => [
      { file: HOST, module: false },
      writePrefix(path.join(dir, 'prefix.js'),
        { R7RS_PLAIN_PROGRAM: bench.name, R7RS_INPUT: buildInput(bench.name, bench.params, count) }),
      { file: KERNELS, module: true }
    ],
    clock: () => 1000
  })
];

/**
 * Builds a Gambit program, assembled as upstream assembles it, to JavaScript.
 * @param {string} name - The program.
 * @param {string} dir - Where.
 * @param {string} suiteDir - The suite: the canonical one, or the clock probe's.
 * @returns {Object} As a column's `prepare` returns.
 */
function buildGambit(name, dir, suiteDir) {
  const file = path.join(dir, `shell-gambit-${name}.scm`);
  const source = assembleUpstream(name, { prelude: 'GambitC-prelude.scm' }, suiteDir, 'gambit');
  fs.writeFileSync(file, source);
  const target = file.replace(/\.scm$/, '.js');
  try {
    const start = performance.now();
    execFileSync('gsc', ['-target', 'js', '-exe', '-o', target, ...gambitLibraries(source), file],
      { stdio: 'pipe', timeout: BUILD_MS });
    return { target, buildMs: performance.now() - start, bytes: fs.statSync(target).size };
  } catch (e) {
    const detail = `${e.stderr ?? ''}${e.stdout ?? ''}`.split('\n').map((l) => l.trim()).find(Boolean);
    return { refused: `the build failed: ${(detail ?? e.message ?? 'failed').slice(0, 200)}` };
  }
}

/**
 * The SRFI libraries of Gambit's that a program imports, with those they need,
 * each before the ones that need it, as `.sld` files to link into the program.
 * Under Node, Gambit loads a library when it is first imported, from its
 * installation's `~~lib`; as a page, which it is in a shell, `~~lib` is the
 * page's own directory, where there is none, and the program stops at the
 * import -- silently, since a page's Gambit reports an error by exiting. A
 * library linked in is never looked for. A library names those it needs by
 * an import in its `.sld`, or by `##demand-module` in its `.scm`.
 * @param {string} source - The program, as assembled.
 * @param {string} [lib] - Gambit's `~~lib`; asked of `gsc` if not given.
 * @returns {string[]} The `.sld` files, or none if the program imports no SRFI.
 */
export function gambitLibraries(source, lib) {
  const needed = (text) => [...text.matchAll(/\(srfi\s+(\d+)\)|##demand-module\s+srfi\/(\d+)/g)]
    .map((m) => m[1] ?? m[2]);
  const roots = needed(source);
  if (roots.length === 0) return [];
  const home = lib ?? execFileSync('gsc', ['-e', '(display (path-expand "~~lib"))'], { encoding: 'utf8' });
  const ordered = [];
  const seen = new Set();
  const visit = (n) => {
    const sld = path.join(home, 'srfi', n, `${n}.sld`);
    if (seen.has(n) || !fs.existsSync(sld)) return;
    seen.add(n);
    const scm = path.join(home, 'srfi', n, `${n}.scm`);
    const own = fs.readFileSync(sld, 'utf8') + (fs.existsSync(scm) ? fs.readFileSync(scm, 'utf8') : '');
    needed(own).filter((m) => m !== n).forEach(visit);
    ordered.push(sld);
  };
  roots.forEach(visit);
  return ordered;
}

/**
 * Builds a program with Hoot, assembled as upstream assembles a program, with
 * Hoot's prelude after its imports.
 * @param {string} name - The program.
 * @param {string} dir - Where.
 * @param {string} suiteDir - The suite: the canonical one, or the clock probe's.
 * @returns {Object} As a column's `prepare` returns.
 */
function buildHootProgram(name, dir, suiteDir) {
  const file = path.join(dir, `shell-hoot-${name}.scm`);
  fs.writeFileSync(file, assembleUpstream(name, HOOT_WRAPPER, suiteDir, 'hoot'));
  try {
    const start = performance.now();
    const target = buildHoot(file);
    return { target, buildMs: performance.now() - start, bytes: fs.statSync(target).size };
  } catch (e) {
    const detail = `${e.stderr ?? ''}${e.stdout ?? ''}`.split('\n').map((l) => l.trim())
      .filter((l) => /error|unbound|syntax|wrong|unknown/i.test(l)).pop();
    return { refused: `the build failed: ${(detail ?? e.message ?? 'failed').slice(0, 200)}` };
  }
}

/**
 * The scripts of one run of a program Hoot built.
 * @param {string} prefix - Where to write the run's prefix.
 * @param {string} target - The WebAssembly module.
 * @param {string} input - The program's input, which a shell reads as
 *   standard input.
 * @returns {Array<Script>}
 */
function hootScripts(prefix, target, input) {
  const hoot = hootInstall();
  return [
    { file: HOST, module: false },
    writePrefix(prefix, {
      R7RS_PROGRAM_FILE: target, R7RS_HOOT_REFLECT_JS: hoot.reflectJs, R7RS_HOOT_REFLECT_WASM: hoot.reflectWasm,
      R7RS_INPUT: input
    }, NODE_SURFACE),
    { file: HOOT_DRIVER, module: true }
  ];
}

/**
 * A Scheme written in JavaScript on every engine, run by
 * `r7rs_shell_embedded.mjs`, its input given as data after a prelude of this
 * project's.
 * @param {string} name - The Scheme, as its stock column is named.
 * @param {string} label - What it is.
 * @param {string} prelude - Its prelude, in `r7rs/preludes/`.
 * @param {function(Object): (true|string)} available - Whether it is there.
 * @param {function(Object): Object<string, string>} globals - What the driver
 *   is told of it.
 * @returns {Array<Object>}
 */
function embeddedScheme(name, label, prelude, available, globals) {
  const preludeText = () => fs.readFileSync(path.join(R7RS_DIR, 'preludes', prelude), 'utf8');
  const scripts = (dir, file, ctx) => [
    { file: HOST, module: false },
    writePrefix(path.join(dir, 'prefix.js'), { ...globals(ctx), R7RS_PROGRAM_FILE: file }, BROWSER_SURFACE[name]),
    { file: EMBEDDED, module: true }
  ];
  return onEveryEngine({
    name, label, scheme: name, ours: false, available,
    scripts: (state, bench, count, ctx, dir) => {
      const file = path.join(dir, `${bench.name}.scm`);
      fs.writeFileSync(file, assembleEmbedded(bench.name, bench.params, count, preludeText(), R7RS_DIR, name));
      return scripts(dir, file, ctx);
    },
    clock: (ctx, engine) => {
      const dir = path.join(ctx.dir, `${name}-${engine.key}`);
      fs.mkdirSync(dir, { recursive: true });
      const file = path.join(dir, 'clock.scm');
      fs.writeFileSync(file, `${preludeText()}\n(write (jiffies-per-second))\n(newline)\n`);
      return clockOf(engine, scripts(dir, file, ctx));
    }
  });
}

/**
 * The engines' columns compared, by group, as the comparison reports them:
 * on each engine, ours beside the other Schemes on JavaScript.
 * @type {Array<{title: string, ours: string[], theirs: string[], about: string}>}
 */
export const ENGINE_GROUPS = ENGINES.map((engine) => ({
  title: `On ${engine.label}`,
  ours: ['sjs-ahead', 'sjs-tier', 'sjs-interp'].map((n) => `${n}-${engine.key}`),
  theirs: ['gambit-js', 'hoot', 'biwascheme', 'lips', 'plain-js'].map((n) => `${n}-${engine.key}`),
  about: `Every Scheme on JavaScript, run the same way on ${engine.label}`
    + (engine.key === 'node' ? ': the baseline the other two engines are set beside' : '')
}));

/**
 * Where each engine column's calibration starts: from the same Scheme on
 * Node, already calibrated, at half its count.
 * @type {Object<string, [string, number]>}
 */
export const ENGINE_HINTS = Object.fromEntries(SHELL_COLUMNS
  .filter((c) => c.engine !== 'node')
  .map((c) => [c.name, [`${c.family}-node`, 0.5]]));
