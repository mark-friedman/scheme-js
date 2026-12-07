/**
 * Every configuration of this implementation, and every other Scheme, that the
 * canonical R7RS comparison (`benchmarks/compare_r7rs.js`) can run a program
 * under: a column of its table.
 *
 * ## Ours
 *
 * Each of ours runs a program in a process of its own, under a wall-clock
 * budget, as `r7rs_worker.js` does:
 *
 *  - `sjs-main`: `main`'s interpreter, before the compiler effort
 *    (`r7rs_main_worker.js`, over a copy of `main`'s tree, `main_snapshot.js`);
 *  - `sjs-pure`, `sjs-interp`, `sjs-tier`, `sjs-upfront`, `sjs-libsrc`: this
 *    branch in each of the modes `r7rs_harness.js` describes -- nothing
 *    compiled; the system compiled and the program interpreted; the compiler
 *    tier as `node repl.js` runs it; every definition compiled before the clock
 *    starts; the libraries interpreted from source and the seed compiled;
 *  - `sjs-ahead`: the program compiled ahead of time with `node repl.js --build`,
 *    built once, its count read from the environment as it starts
 *    (`assembleAhead`), and run as a user runs it, `node PROGRAM.mjs`.
 *
 * ## Others
 *
 * Each is given the program as upstream's runner gives it -- its prelude, the
 * program, `common.scm`, its postlude, the shared postlude, and the input on
 * standard input -- with upstream's prelude and postlude, vendored unmodified
 * in `r7rs/src/`, and run by upstream's command, but where noted:
 *
 *  - Racket in its three modes, chosen by environment variable, each compiling
 *    the program in its process: machine code (the default), `PLT_CS_JIT` (each
 *    function compiled when first called), and `PLT_CS_INTERP` (interpreted).
 *    Racket's own libraries are machine code in every mode.
 *  - Chez Scheme 10 has no R7RS libraries, and upstream ran it against
 *    libraries of its author's that were never published; so `chez` takes
 *    upstream's wrapper for Petite Chez -- R6RS with an R7RS `define-record-type`
 *    and the few R7RS names the programs use -- and runs it compiled, at
 *    upstream's `--optimize-level 2`, and `petite`, Chez's interpreter, runs it
 *    as upstream does.
 *  - Guile, compiled with `guild compile -O3` and the result loaded, as upstream
 *    compiles it, and `guile-interp`, Guile's evaluator on the source, never
 *    compiled.
 *  - Kawa, which compiles the program to JVM bytecode as it loads it and leaves
 *    the rest to the JVM's JIT. Its upstream prelude is not vendored, so it
 *    gets one of this project's (`r7rs/preludes/`), which only names it; the
 *    program keeps its imports and reads its input from standard input, as
 *    upstream gives it. It runs with `--full-tailcalls`, R7RS's proper tail
 *    calls: by default Kawa turns only a procedure's calls to itself into
 *    jumps, and any other call in tail position grows the Java stack, so that
 *    `cpstak`, whose continuations call each other, ends in a
 *    `StackOverflowError`, and `ray` gives a wrong answer.
 *  - Gambit compiled to C needs the C compiler Gambit was configured with,
 *    which Homebrew names by version (`gcc-13`): when that one is not installed,
 *    a link under its name to the newest `gcc-NN` there is, on the `PATH` of
 *    `gsc` only, with the Command Line Tools as the developer directory. Passing
 *    `gsc -cc` instead would drop every C flag Gambit was configured with.
 *  - Gambit compiled to JavaScript links in each SRFI library a program imports,
 *    as the installation built it (`gambitLibraries`), rather than load it when
 *    the program runs from the `~~lib` compiled into Gambit's runtime, which is
 *    `/usr/local/Gambit` and may hold another version of Gambit, or none.
 *  - BiwaScheme and LIPS, two Schemes written in JavaScript, which upstream does
 *    not run: each gets a prelude of this project's (`r7rs/preludes/`), the
 *    program without its imports, and its input as data, since neither can read
 *    it from standard input as the protocol does (`assembleEmbedded`).
 *  - Plain JavaScript: faithful translations of the programs that have one,
 *    the same algorithm on the same data (`r7rs/plain_js/`, run by
 *    `r7rs/plain_js_kernels.js`).
 *
 * Each column names its `scheme`, whose glue a program that needs what
 * R7RS-small lacks takes (`programGlue` in `r7rs_protocol.js`): `scheme-js`
 * for ours, `main` for `main`'s interpreter, and the Scheme's family for the
 * rest -- every Gambit column shares `gambit` but `gambit-c`, whose
 * executables cannot load Gambit's libraries.
 */

import { execFileSync, spawnSync } from 'child_process';
import fs from 'fs';
import os from 'os';
import path from 'path';
import { fileURLToPath } from 'url';

import {
  R7RS_DIR, assembleAhead, assembleEmbedded, assembleUpstream, buildInput, parseCsvLine, workingDirectory
} from './r7rs_protocol.js';
import { PLAIN_JS_PROGRAMS } from '../r7rs/plain_js_kernels.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..', '..');
const WORKER = path.join(HERE, 'r7rs_worker.js');
const MAIN_WORKER = path.join(HERE, 'r7rs_main_worker.js');

/**
 * Options for every build with `gsc` to C.
 *
 * Gambit refuses to load compiled code whose layout of the runtime's own
 * structures differs from the runtime's, and a C compiler newer than the one
 * that built the runtime can produce such code: one that supports
 * `__attribute__((musttail))` (GCC 15 and later) switches how compiled code
 * returns to the runtime, and the result is "Module is incompatible", or a
 * standalone executable that exits with status 71 and prints nothing. This
 * define is Gambit's own switch for code built by a different compiler than the
 * runtime; it keeps the return path the runtime expects and changes nothing
 * when the two compilers are the same.
 * @type {string[]}
 */
const GSC_C_OPTIONS = ['-cc-options', '-D___SUPPORT_MULTIPLE_C_COMPILERS'];

/**
 * The resolution of the clock upstream's Petite Chez postlude gives: its
 * `jiffies-per-second` is 1 and its `current-jiffy` an exact count of seconds
 * made from the system clock's nanoseconds, so what it can resolve is a
 * nanosecond, whatever its jiffies say.
 * @type {number}
 */
const PETITE_RESOLUTION = 1e9;

/** How long building one program may take, in milliseconds. */
export const BUILD_MS = 600000;

/**
 * How long Gambit's build of one program to C may take, in milliseconds:
 * `compiler`, 459 KB of Scheme, becomes C that GCC takes more than ten minutes
 * over.
 */
const C_BUILD_MS = 2400000;

/**
 * Stops whatever a build left running when it was stopped: stopping `gsc`
 * leaves the C compiler it started at work on its file, which, compiling
 * `compiler`, kept a core busy for many minutes of the measurements after it.
 * Everything a build starts names its program's file, in a scratch directory
 * of the comparison's own, so that is what is looked for.
 * @param {string} file - The program's file.
 */
function stopWhatBuilds(file) {
  spawnSync('pkill', ['-KILL', '-f', file.replace(/\.scm$/, '')], { stdio: 'ignore' });
}

/**
 * A program that only reports its implementation's clock, in place of a
 * benchmark: `common-postlude.scm` calls `run-benchmark`. It flushes what it
 * wrote, since Hoot does not flush the output port when a program ends, and
 * its clock would be lost.
 * @type {string}
 */
const CLOCK_PROGRAM = `(import (scheme base) (scheme write) (scheme time))
(define (run-benchmark) (write (jiffies-per-second)) (newline) (flush-output-port))
`;

// === Hoot ===

/** The driver that runs a program Hoot compiled. */
export const HOOT_DRIVER = path.join(HERE, 'r7rs_hoot_driver.mjs');

/**
 * How Hoot's programs are assembled: upstream's runner has no Hoot, so the
 * prelude is this project's, and goes after the program's import declaration,
 * since Hoot takes a program only if it begins with one.
 */
export const HOOT_WRAPPER = { ownPrelude: 'Hoot-prelude.scm', preludeAfterImports: true };

/**
 * Node's flags for Hoot's code: Hoot emits WebAssembly's exception handling
 * with exception references, which the V8 of Node 24 runs only when asked.
 * SpiderMonkey and JavaScriptCore run it as they are.
 * @type {string[]}
 */
export const HOOT_NODE_FLAGS = ['--experimental-wasm-exnref'];

/**
 * Where Hoot is: the built source tree `R7RS_HOOT` names, or else the newest
 * under `~/.cache/guile-hoot/` (`references/installing.md` of the stocktake's
 * skill says how it was built there). A built tree has `pre-inst-env`, which
 * runs `guild compile-wasm` with the tree's modules, and the runtime the
 * compiled programs need, `reflect-js/` and `reflect-wasm/`.
 * @returns {{tree: string, version: string, reflectJs: string, reflectWasm: string}|null}
 */
export function hootInstall() {
  const cache = path.join(os.homedir(), '.cache', 'guile-hoot');
  const candidates = process.env.R7RS_HOOT ? [process.env.R7RS_HOOT]
    : fs.existsSync(cache) ? fs.readdirSync(cache).filter((d) => d.startsWith('guile-hoot-'))
      .sort((a, b) => a.localeCompare(b, undefined, { numeric: true })).reverse().map((d) => path.join(cache, d)) : [];
  for (const tree of candidates) {
    const reflectWasm = path.join(tree, 'reflect-wasm');
    if (!fs.existsSync(path.join(tree, 'pre-inst-env')) || !fs.existsSync(path.join(reflectWasm, 'reflect.wasm'))) continue;
    const config = path.join(tree, 'lib', 'hoot', 'config.scm');
    const version = (fs.existsSync(config) && /%version "([^"]+)"/.exec(fs.readFileSync(config, 'utf8'))?.[1]) || 'unknown';
    return { tree, version, reflectJs: path.join(tree, 'reflect-js'), reflectWasm };
  }
  return null;
}

/**
 * Compiles an assembled program with Hoot, to a WebAssembly module beside it,
 * at Hoot's default optimization, as `guild compile-wasm` gives it.
 * @param {string} file - The program.
 * @returns {string} The module.
 * @throws {Error} If there is no Hoot, or the build fails.
 */
export function buildHoot(file) {
  const hoot = hootInstall();
  if (!hoot) throw new Error('no Hoot: build it under ~/.cache/guile-hoot/, or name its tree with R7RS_HOOT');
  const out = file.replace(/\.scm$/, '.wasm');
  execFileSync(path.join(hoot.tree, 'pre-inst-env'), ['guild', 'compile-wasm', '-o', out, file],
    { stdio: 'pipe', timeout: BUILD_MS });
  return out;
}

/**
 * Whether a command is on `PATH`.
 * @param {string} command - The command.
 * @returns {boolean}
 */
export function onPath(command) {
  try { execFileSync('which', [command], { stdio: 'pipe' }); return true; } catch { return false; }
}

/**
 * The real path of a command on `PATH`, or null.
 * @param {string} command - The command.
 * @returns {string|null}
 */
export function realPathOf(command) {
  try {
    return fs.realpathSync(execFileSync('which', [command], { encoding: 'utf8', stdio: 'pipe' }).trim());
  } catch {
    return null;
  }
}

/**
 * The environment a process is given, without anything that would change how
 * Racket compiles, and with the variables given.
 * @param {Object<string, string>} [extra] - Variables to set.
 * @returns {Object<string, string>}
 */
function cleanEnvironment(extra = {}) {
  const env = { ...process.env };
  for (const key of Object.keys(env)) {
    if (/^(PLT_CS_|PLT_ZO|PLT_LINKLET_|PLTCOMPILEDROOTS)/.test(key)) delete env[key];
  }
  return { ...env, ...extra };
}

/**
 * What starts a run in a process group of its own, then becomes the run's
 * command: `perl`, on every Unix the harness runs on, since Node's
 * `spawnSync` cannot start one.
 * @type {string[]}
 */
const OWN_GROUP = ['/usr/bin/perl', '-e', 'setpgrp(0, 0); exec { $ARGV[0] } @ARGV or die "cannot run $ARGV[0]: $!\\n"'];

/**
 * Runs a command and reads the result line it prints, under a budget.
 *
 * The run is a process group of its own, and when it ends the whole group is
 * killed. A run over its budget is killed by `spawnSync`, which kills only the
 * process it started; where that is a launcher script -- jsvu's `jsc`, which
 * runs JavaScriptCore as its child, or Kawa's, which runs Java -- the engine
 * under it would run on, a core busy beside every later run.
 * @param {string} command - The command.
 * @param {string[]} commandArgs - Its arguments.
 * @param {{input: (string|undefined), env: (Object|undefined), budget: number, cwd: (string|undefined)}} options -
 *   Its standard input, its environment, its budget in seconds, and where it
 *   runs, the suite's directory unless given.
 * @returns {{seconds: (number|null), incorrect: boolean, error: (string|null)}}
 */
export function runCommand(command, commandArgs, options) {
  const start = performance.now();
  const grouped = process.platform !== 'win32' && fs.existsSync(OWN_GROUP[0]);
  const ran = spawnSync(grouped ? OWN_GROUP[0] : command,
    grouped ? [...OWN_GROUP.slice(1), command, ...commandArgs] : commandArgs, {
      cwd: options.cwd ?? R7RS_DIR, encoding: 'utf8', input: options.input ?? '', env: options.env ?? process.env,
      timeout: options.budget * 1000, maxBuffer: 1 << 26, killSignal: 'SIGKILL'
    });
  if (grouped && ran.pid) {
    try { process.kill(-ran.pid, 'SIGKILL'); } catch { /* the group has already gone */ }
  }
  return outputResult({
    stdout: ran.stdout ?? '', stderr: ran.stderr ?? '', status: ran.status, wallMs: performance.now() - start,
    overBudget: ran.error?.code === 'ETIMEDOUT' || ran.signal === 'SIGKILL', failure: ran.error?.message ?? null
  }, options.budget);
}

/**
 * A run's result from what it printed, however it was run: a command, or a
 * page in a browser (`r7rs_browser_columns.js`).
 * @param {{stdout: string, stderr: string, status: (number|null), wallMs: number, overBudget: boolean,
 *   failure: (string|null)}} ran - What it printed, its exit status where it
 *   has one, how long it took, whether it was stopped at its budget, and what
 *   failed to run it, if anything.
 * @param {number} budget - Its budget, in seconds.
 * @returns {{seconds: (number|null), incorrect: boolean, error: (string|null)}}
 */
export function outputResult(ran, budget) {
  const raw = { wallMs: ran.wallMs, lines: resultLines(ran.stdout), status: ran.status };
  const parsed = parseCsvLine(ran.stdout);
  if (ran.overBudget) {
    return {
      seconds: null, incorrect: false, error: `exceeded the ${budget}s budget`,
      ...(ran.stderr ? { stderr: String(ran.stderr).slice(-2000) } : {}), ...raw
    };
  }
  if (parsed.seconds !== null || parsed.incorrect) return { ...parsed, error: null, ...raw };
  const reason = `${ran.stderr}\n${ran.stdout}`.split('\n').map((l) => l.trim()).filter(Boolean);
  return {
    seconds: null, incorrect: false,
    error: (reason.find((l) => /error|exception|unbound|not found|undefined|unknown|cannot|failed/i.test(l))
      ?? reason[reason.length - 1] ?? ran.failure ?? `exited with status ${ran.status}`).slice(0, 300),
    stderr: String(ran.stderr).slice(-2000),
    ...raw
  };
}

/**
 * The lines of a run's output that say what it measured: `run-r7rs-benchmark`'s
 * elapsed time by both its clocks, its result line, and a wrong result's report.
 * Kept with every run, so that a figure can be traced to what printed it.
 * @param {string} output - What the run printed.
 * @returns {string[]}
 */
export function resultLines(output) {
  return output.split('\n').filter((l) => /^(Elapsed time|\+!CSVLINE!\+|ERROR)/.test(l.trim())).map((l) => l.trim());
}

/**
 * Runs one of our workers, which writes a JSON result.
 * @param {string} worker - The worker's file.
 * @param {Object} request - Its request.
 * @param {number} budget - Seconds.
 * @returns {Object} Its result, with `seconds`, `incorrect` and `error`.
 */
function runWorker(worker, request, budget) {
  const start = performance.now();
  const ran = spawnSync(process.execPath, [worker, JSON.stringify(request)], {
    encoding: 'utf8', timeout: budget * 1000, maxBuffer: 1 << 26, killSignal: 'SIGKILL'
  });
  const wallMs = performance.now() - start;
  if (ran.error?.code === 'ETIMEDOUT' || ran.signal === 'SIGKILL') {
    return { seconds: null, incorrect: false, error: `exceeded the ${budget}s budget`, wallMs };
  }
  try {
    return { ...JSON.parse(ran.stdout), wallMs };
  } catch {
    const reason = `${ran.stderr ?? ''}`.split('\n').map((l) => l.trim()).filter(Boolean);
    return {
      seconds: null, incorrect: false, error: (reason.find((l) => /Error/.test(l)) ?? reason[0] ?? 'no result').slice(0, 300),
      stderr: String(ran.stderr ?? '').slice(-2000), wallMs
    };
  }
}

/**
 * A column of ours that runs a program through `r7rs_worker.js` in a mode.
 * @param {string} name - The column's name.
 * @param {string} label - What it is.
 * @param {string} mode - The harness mode.
 * @returns {Object} The column.
 */
function workerColumn(name, label, mode) {
  return {
    name, label, scheme: 'scheme-js', ours: true, clock: () => 1000,
    available: () => true,
    prepare: () => ({}),
    run: (state, bench, count, ctx) => runWorker(WORKER, { name: bench.name, params: bench.params, count, mode }, ctx.budget)
  };
}

/**
 * A column of another Scheme's that writes the program as upstream assembles
 * it and runs it with its input on standard input.
 * @param {Object} spec - `name`, `label`, `scheme` (whose glue a program
 *   that needs some takes, `assembleUpstream`'s), `command` (on `PATH`),
 *   `wrapper` (`assembleUpstream`'s: upstream's prelude and postlude, or a
 *   prelude of ours), `extension`, and `run(file, ctx)` giving the
 *   command and arguments, with optional `env` and `build(file, ctx)`, which
 *   builds the program and gives what `run` takes in place of the file.
 * @returns {Object} The column.
 */
function upstreamColumn(spec) {
  const write = (dir, bench, suiteDir) => {
    const file = path.join(dir, `${spec.name}-${bench.name}${spec.extension}`);
    fs.writeFileSync(file, assembleUpstream(bench.name, spec.wrapper, suiteDir, spec.scheme));
    return file;
  };
  const prepare = (bench, ctx, suiteDir = R7RS_DIR) => {
    const file = write(ctx.dir, bench, suiteDir);
    if (!spec.build) return { target: file };
    try {
      const start = performance.now();
      const target = spec.build(file, ctx);
      return { target, buildMs: performance.now() - start, bytes: fs.statSync(target).size };
    } catch (e) {
      const detail = `${e.stderr ?? ''}${e.stdout ?? ''}`.split('\n').map((l) => l.trim()).find(Boolean);
      return { refused: `the build failed: ${(detail ?? e.message ?? 'failed').slice(0, 200)}` };
    }
  };
  const run = (state, bench, count, ctx) => {
    let command, commandArgs;
    try {
      [command, commandArgs] = spec.run(state.target, ctx);
    } catch (e) {
      return { seconds: null, incorrect: false, error: e.message };
    }
    return runCommand(command, commandArgs, {
      input: buildInput(bench.name, bench.params, count), budget: ctx.budget,
      env: spec.env ? spec.env(ctx) : process.env, cwd: workingDirectory(bench.name)
    });
  };
  return {
    name: spec.name, label: spec.label, scheme: spec.scheme, ours: false, resolution: spec.resolution,
    available: (ctx) => (onPath(spec.command) ? (spec.usable ? spec.usable(ctx) : true) : `${spec.command} not on PATH`),
    prepare: (bench, ctx) => prepare(bench, ctx),
    run,
    clock: (ctx) => {
      const state = prepare({ name: 'clock-probe', params: null }, ctx, ctx.probeSuite);
      if (state.refused) return null;
      const [command, commandArgs] = spec.run(state.target, ctx);
      const ran = spawnSync(command, commandArgs, {
        cwd: R7RS_DIR, encoding: 'utf8', input: '', timeout: 120000,
        env: spec.env ? spec.env(ctx) : process.env
      });
      const value = parseInt(String(ran.stdout ?? '').trim().split('\n').pop(), 10);
      return Number.isFinite(value) ? value : null;
    }
  };
}

/**
 * A column of a Scheme written in JavaScript, given its input as data after a
 * prelude of this project's.
 * @param {Object} spec - `name`, `label`, `scheme` (whose glue a program
 *   that needs some takes), `prelude` (a file in `r7rs/preludes/`), and
 *   `script(ctx)`, the script Node runs, or null.
 * @returns {Object} The column.
 */
function embeddedColumn(spec) {
  const prelude = () => fs.readFileSync(path.join(R7RS_DIR, 'preludes', spec.prelude), 'utf8');
  return {
    name: spec.name, label: spec.label, scheme: spec.scheme, ours: false,
    available: (ctx) => (spec.script(ctx) ? true : spec.missing),
    prepare: () => ({}),
    run: (state, bench, count, ctx) => {
      const file = path.join(ctx.dir, `${spec.name}-${bench.name}.scm`);
      fs.writeFileSync(file, assembleEmbedded(bench.name, bench.params, count, prelude(), R7RS_DIR, spec.scheme));
      return runCommand(process.execPath, [spec.script(ctx), file], { budget: ctx.budget, cwd: workingDirectory(bench.name) });
    },
    clock: (ctx) => {
      const file = path.join(ctx.dir, `${spec.name}-clock.scm`);
      fs.writeFileSync(file, `${prelude()}\n(write (jiffies-per-second))\n(newline)\n`);
      const ran = spawnSync(process.execPath, [spec.script(ctx), file], { encoding: 'utf8', timeout: 120000 });
      const value = parseInt(String(ran.stdout ?? '').trim().split('\n').pop(), 10);
      return Number.isFinite(value) ? value : null;
    }
  };
}

/**
 * The environment `gsc` builds to C with: a link named for the C compiler
 * Gambit was configured with, when that one is not installed, to the newest
 * `gcc-NN` there is, first on `PATH`; and on macOS the Command Line Tools as
 * the developer directory, since the selected Xcode may lack its compiler.
 * @param {Object} ctx - The run's context, whose `dir` holds the link.
 * @returns {Object<string, string>|string} The environment, or why there is none.
 */
export function gscEnvironment(ctx) {
  if (ctx.gscEnv !== undefined) return ctx.gscEnv;
  let env = { ...process.env };
  try {
    const configured = /'CC=([^']+)'/.exec(execFileSync('gsc', ['-v'], { encoding: 'utf8', stdio: 'pipe' }))?.[1];
    if (configured && !onPath(configured)) {
      const found = (process.env.PATH ?? '').split(':').filter((dir) => dir && fs.existsSync(dir))
        .flatMap((dir) => fs.readdirSync(dir).filter((c) => /^gcc-\d+$/.test(c)).map((c) => path.join(dir, c)))
        .sort((a, b) => Number(path.basename(b).slice(4)) - Number(path.basename(a).slice(4)));
      if (found.length === 0) return (ctx.gscEnv = `${configured}, which Gambit was configured with, is not installed, nor any gcc-NN`);
      const shim = path.join(ctx.dir, 'gcc-shim');
      fs.mkdirSync(shim, { recursive: true });
      const link = path.join(shim, configured);
      if (!fs.existsSync(link)) fs.symlinkSync(fs.realpathSync(found[0]), link);
      env = { ...env, PATH: `${shim}:${env.PATH}` };
      ctx.gscShim = `${configured} -> ${fs.realpathSync(found[0])}`;
    }
  } catch (e) {
    return (ctx.gscEnv = `gsc -v failed: ${e.message}`);
  }
  if (process.platform === 'darwin' && fs.existsSync('/Library/Developer/CommandLineTools/usr/bin/clang')) {
    env.DEVELOPER_DIR = '/Library/Developer/CommandLineTools';
  }
  return (ctx.gscEnv = env);
}

/**
 * The SRFI libraries of Gambit's that a program imports, with those they need,
 * each before the ones that need it, as files to link into the program.
 * Gambit loads a library a program does not contain when it is first
 * imported, from the `~~lib` compiled into its runtime: `/usr/local/Gambit`,
 * which may be another Gambit or none, and in a shell only through a fake
 * `statSync` and `readdirSync` on real paths. A library linked in is never
 * looked for, and is the version of Gambit that compiled the program. A
 * library names those it needs by an import in its `.sld`, or by
 * `##demand-module` in its `.scm`.
 *
 * Each library is linked as Gambit's installation compiled it to JavaScript,
 * `<n>@gambit<version>@js/<n>.js`, not compiled again from its `.sld`: SRFI
 * 13 compiled from its `.sld` by `gsc` 4.9.5 and 4.9.8 takes the `receive`
 * in its `let-string-start+end` for a call, so every procedure with optional
 * start and end arguments fails ("Operator is not a PROCEDURE"), where the
 * installation's own build of it is right. A library with no build for this
 * version of Gambit is linked as its `.sld`.
 * @param {string} source - The program, as assembled.
 * @param {{lib: string, version: string}} [gambit] - Gambit's `~~lib` and its
 *   version as its builds are named (`409008` for 4.9.8); asked of `gsc` if
 *   not given.
 * @returns {string[]} The files, or none if the program imports no SRFI.
 */
export function gambitLibraries(source, gambit) {
  const needed = (text) => [...text.matchAll(/\(srfi\s+(\d+)\)|##demand-module\s+srfi\/(\d+)/g)]
    .map((m) => m[1] ?? m[2]);
  const roots = needed(source);
  if (roots.length === 0) return [];
  const { lib, version } = gambit ?? (() => {
    const [home, v] = execFileSync('gsc', ['-e', '(display (path-expand "~~lib"))(display " ")(display (##system-version))'],
      { encoding: 'utf8' }).trim().split(' ');
    return { lib: home, version: v };
  })();
  const ordered = [];
  const seen = new Set();
  const visit = (n) => {
    const sld = path.join(lib, 'srfi', n, `${n}.sld`);
    if (seen.has(n) || !fs.existsSync(sld)) return;
    seen.add(n);
    const scm = path.join(lib, 'srfi', n, `${n}.scm`);
    const own = fs.readFileSync(sld, 'utf8') + (fs.existsSync(scm) ? fs.readFileSync(scm, 'utf8') : '');
    needed(own).filter((m) => m !== n).forEach(visit);
    const built = path.join(lib, 'srfi', n, `${n}@gambit${version}@js`, `${n}.js`);
    ordered.push(fs.existsSync(built) ? built : sld);
  };
  roots.forEach(visit);
  return ordered;
}

/**
 * Every column, in the order the comparison lists them.
 * @type {Array<Object>}
 */
export const COLUMNS = [
  {
    name: 'sjs-main', label: "scheme-js, main's interpreter", scheme: 'main', ours: true, clock: () => 1000,
    available: (ctx) => (ctx.mainSrc ? true : 'no copy of main'),
    prepare: () => ({}),
    run: (state, bench, count, ctx) => runWorker(MAIN_WORKER,
      { name: bench.name, params: bench.params, count, mainSrc: ctx.mainSrc }, ctx.budget)
  },
  workerColumn('sjs-pure', 'scheme-js, nothing compiled', 'interp-pure'),
  workerColumn('sjs-libsrc', 'scheme-js, libraries interpreted from source', 'interp-libsrc'),
  workerColumn('sjs-interp', 'scheme-js, system compiled, program interpreted', 'interp'),
  workerColumn('sjs-tier', 'scheme-js, compiler tier', 'tier'),
  workerColumn('sjs-upfront', 'scheme-js, compiled before the clock', 'upfront'),
  {
    name: 'sjs-ahead', label: 'scheme-js, compiled ahead of time', scheme: 'scheme-js', ours: true, clock: () => 1000,
    available: () => true,
    prepare: (bench, ctx) => {
      const program = path.join(ctx.dir, `ahead-${bench.name}.scm`);
      const output = path.join(ctx.dir, `ahead-${bench.name}.mjs`);
      fs.writeFileSync(program, assembleAhead(bench.name, bench.params, 1, 'scheme-js-4-ahead', R7RS_DIR,
        { countFromEnvironment: true }));
      const start = performance.now();
      const built = spawnSync(process.execPath, ['repl.js', '--build', program, '-o', output],
        { cwd: ROOT, encoding: 'utf8', timeout: BUILD_MS });
      if (built.status !== 0) {
        return { refused: `refused: ${(built.stderr || String(built.error)).trim().split('\n').join('; ').slice(0, 300)}` };
      }
      return { target: output, buildMs: performance.now() - start, bytes: fs.statSync(output).size };
    },
    run: (state, bench, count, ctx) => runCommand(process.execPath, [state.target],
      { budget: ctx.budget, env: { ...process.env, R7RS_COUNT: String(count) }, cwd: workingDirectory(bench.name) })
  },
  upstreamColumn({
    name: 'gambit-gsi', scheme: 'gambit', label: 'Gambit, interpreter (gsi)', command: 'gsi', extension: '.scm',
    wrapper: { prelude: 'GambitC-prelude.scm' },
    run: (file) => ['gsi', [file]]
  }),
  upstreamColumn({
    name: 'gambit-js', scheme: 'gambit', label: 'Gambit, compiled to JavaScript', command: 'gsc', extension: '.scm',
    wrapper: { prelude: 'GambitC-prelude.scm' },
    build: (file) => {
      const out = file.replace(/\.scm$/, '.js');
      const libraries = gambitLibraries(fs.readFileSync(file, 'utf8'));
      execFileSync('gsc', ['-target', 'js', '-exe', '-o', out, ...libraries, file], { stdio: 'pipe', timeout: BUILD_MS });
      return out;
    },
    run: (target) => [process.execPath, [target]]
  }),
  upstreamColumn({
    name: 'gambit-c', scheme: 'gambit-c', label: 'Gambit, compiled to C', command: 'gsc', extension: '.scm',
    wrapper: { prelude: 'GambitC-prelude.scm' },
    usable: (ctx) => {
      const env = gscEnvironment(ctx);
      return typeof env === 'string' ? env : true;
    },
    build: (file, ctx) => {
      const out = file.replace(/\.scm$/, '');
      try {
        execFileSync('gsc', [...GSC_C_OPTIONS, '-exe', '-o', out, file], { stdio: 'pipe', timeout: C_BUILD_MS, env: gscEnvironment(ctx) });
      } catch (e) {
        stopWhatBuilds(file);
        throw e;
      }
      return out;
    },
    run: (target) => [target, []]
  }),
  ...[['racket', 'Racket CS, machine code', {}],
    ['racket-jit', 'Racket CS, JIT mode', { PLT_CS_JIT: '1' }],
    ['racket-interp', 'Racket CS, interpreter mode', { PLT_CS_INTERP: '1' }]].map(([name, label, vars]) => upstreamColumn({
    name, scheme: 'racket', label, command: 'racket', extension: '.rkt',
    wrapper: { prelude: 'Racket-prelude.scm' },
    env: () => cleanEnvironment(vars),
    // Compiled in the process from source, so the mode applies to the
    // program: a `compiled/` directory beside it would be loaded instead.
    run: (file) => {
      if (fs.existsSync(path.join(path.dirname(file), 'compiled'))) {
        throw new Error(`${path.dirname(file)}/compiled exists, and Racket would load it`);
      }
      return ['racket', [file]];
    }
  })),
  upstreamColumn({
    name: 'chez', scheme: 'chez', label: 'Chez Scheme, compiled', command: 'chez', extension: '.scm',
    wrapper: { prelude: 'Petite-Chez-prelude.scm', postlude: 'Petite-Chez-postlude.scm', stripImports: true },
    run: (file) => ['chez', ['--optimize-level', '2', '--program', file]],
    resolution: PETITE_RESOLUTION
  }),
  upstreamColumn({
    name: 'petite', scheme: 'chez', label: 'Petite Chez Scheme, interpreter', command: 'petite', extension: '.scm',
    wrapper: { prelude: 'Petite-Chez-prelude.scm', postlude: 'Petite-Chez-postlude.scm', stripImports: true },
    run: (file) => ['petite', ['--program', file]],
    resolution: PETITE_RESOLUTION
  }),
  upstreamColumn({
    name: 'chibi', scheme: 'chibi', label: 'Chibi Scheme, interpreter', command: 'chibi-scheme', extension: '.scm',
    wrapper: { prelude: 'Chibi-prelude.scm', postlude: 'Chibi-postlude.scm' },
    run: (file) => ['chibi-scheme', ['-m', 'scheme.load', '-e', `(load "${file}")`]]
  }),
  upstreamColumn({
    name: 'guile', scheme: 'guile', label: 'Guile, compiled (-O3)', command: 'guild', extension: '.scm',
    wrapper: { prelude: 'Guile-prelude.scm' },
    env: () => ({ ...process.env, GC_INITIAL_HEAP_SIZE: '100000000', GUILE_AUTO_COMPILE: '0' }),
    build: (file) => {
      const out = file.replace(/\.scm$/, '.go');
      execFileSync('guild', ['compile', '-O3', '-o', out, file], { stdio: 'pipe', timeout: BUILD_MS });
      return out;
    },
    run: (target) => ['guile', ['--no-auto-compile', '-c', `(load-compiled "${target}")`]]
  }),
  upstreamColumn({
    name: 'guile-interp', scheme: 'guile', label: 'Guile, interpreter', command: 'guile', extension: '.scm',
    wrapper: { prelude: 'Guile-prelude.scm' },
    env: () => ({ ...process.env, GC_INITIAL_HEAP_SIZE: '100000000', GUILE_AUTO_COMPILE: '0' }),
    run: (file) => ['guile', ['--no-auto-compile', file]]
  }),
  upstreamColumn({
    name: 'kawa', scheme: 'kawa', label: 'Kawa, compiled to JVM bytecode', command: 'kawa', extension: '.scm',
    wrapper: { ownPrelude: 'Kawa-prelude.scm' },
    run: (file) => ['kawa', ['--full-tailcalls', file]]
  }),
  upstreamColumn({
    name: 'hoot', scheme: 'hoot', label: 'Hoot, compiled to WebAssembly', command: 'guild', extension: '.scm',
    wrapper: HOOT_WRAPPER,
    usable: () => (hootInstall() ? true : 'no Hoot: build it under ~/.cache/guile-hoot/, or name its tree with R7RS_HOOT'),
    build: (file) => buildHoot(file),
    run: (target) => {
      const hoot = hootInstall();
      return [process.execPath, [...HOOT_NODE_FLAGS, HOOT_DRIVER, target, hoot.reflectJs, hoot.reflectWasm]];
    }
  }),
  embeddedColumn({
    name: 'biwascheme', scheme: 'biwascheme', label: 'BiwaScheme, interpreter (JavaScript)', prelude: 'BiwaScheme-prelude.scm',
    script: (ctx) => ctx.biwas ?? (ctx.biwas = realPathOf('biwas')),
    missing: 'biwas not on PATH'
  }),
  embeddedColumn({
    name: 'lips', scheme: 'lips', label: 'LIPS, interpreter (JavaScript)', prelude: 'LIPS-prelude.scm',
    script: (ctx) => ctx.lips,
    missing: 'no LIPS: install it (npm install -g lips), or give --lips PATH-TO-lips.js, or R7RS_LIPS'
  }),
  {
    name: 'plain-js', label: 'plain JavaScript', ours: false, clock: () => 1000,
    available: () => true,
    supports: (bench) => PLAIN_JS_PROGRAMS.includes(bench.name),
    prepare: () => ({}),
    run: (state, bench, count, ctx) => runCommand(process.execPath,
      [path.join(R7RS_DIR, 'plain_js_kernels.js'), bench.name],
      { input: buildInput(bench.name, bench.params, count), budget: ctx.budget })
  }
];

/**
 * Makes a copy of the suite's `src/` in which the program `clock-probe` reports
 * its implementation's clock, for asking each column's clock the way it runs a
 * program, with the suite's `preludes/` beside it.
 * @param {string} dir - Where to make it.
 * @returns {string} The copy's root, a suite directory.
 */
export function makeProbeSuite(dir) {
  const root = path.join(dir, 'probe-suite');
  fs.mkdirSync(path.join(root, 'src'), { recursive: true });
  for (const file of fs.readdirSync(path.join(R7RS_DIR, 'src'))) {
    const link = path.join(root, 'src', file);
    if (!fs.existsSync(link)) fs.symlinkSync(path.join(R7RS_DIR, 'src', file), link);
  }
  const preludes = path.join(root, 'preludes');
  if (!fs.existsSync(preludes)) fs.symlinkSync(path.join(R7RS_DIR, 'preludes'), preludes);
  fs.writeFileSync(path.join(root, 'src', 'clock-probe.scm'), CLOCK_PROGRAM);
  return root;
}

/**
 * The columns compared, by group, as the comparison reports them: what each of
 * ours is set beside, and why.
 * @type {Array<{title: string, ours: string[], theirs: string[], about: string}>}
 */
export const GROUPS = [
  {
    title: 'Interpreters, the program interpreted',
    ours: ['sjs-main', 'sjs-pure', 'sjs-interp'],
    theirs: ['biwascheme', 'lips', 'gambit-gsi', 'racket-interp', 'petite', 'chibi', 'guile-interp'],
    about: "BiwaScheme and LIPS are interpreters on the same V8; the rest interpret on a native runtime, their own libraries compiled, as sjs-interp's are"
  },
  {
    title: 'Compiling as the program runs',
    ours: ['sjs-tier'],
    theirs: ['racket-jit', 'guile', 'kawa'],
    about: "Racket's JIT mode compiles each function when it is first called; Guile runs code compiled to bytecode and compiles hot code to machine code; Kawa compiles the program to JVM bytecode as it loads it, and the JVM compiles hot code to machine code"
  },
  {
    title: 'Compiled, on V8',
    ours: ['sjs-ahead', 'sjs-upfront'],
    theirs: ['gambit-js', 'hoot', 'plain-js'],
    about: 'Gambit compiled to JavaScript and Hoot compiled to WebAssembly run on the same Node; plain JavaScript is what V8 does with the same program written by hand, for the programs translated'
  },
  {
    title: 'Compiled to machine code, for scale',
    ours: ['sjs-ahead'],
    theirs: ['racket', 'chez', 'gambit-c'],
    about: 'Native compilers, which no Scheme on V8 is expected to reach'
  }
];

/** The progression of our configurations, oldest and least compiled first. @type {string[]} */
export const PROGRESSION = ['sjs-main', 'sjs-pure', 'sjs-interp', 'sjs-tier', 'sjs-upfront', 'sjs-ahead'];
