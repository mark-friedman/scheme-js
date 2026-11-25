/**
 * The JavaScript-based Schemes of the canonical R7RS comparison in the
 * browsers users run: Chrome, Firefox and Safari. A column of this module is a
 * Scheme and a browser, named `<scheme>-<browser>`: `sjs-tier-firefox`,
 * `hoot-safari`.
 *
 * ## Why
 *
 * The engines' columns (`r7rs_shell_columns.js`) run SpiderMonkey and
 * JavaScriptCore by their shells, which almost no user of this implementation
 * will run; its users run Node, and Chrome, Firefox and Safari. A browser is
 * its engine and more: a newer or older build than its shell, a page's
 * main-thread stack rather than a shell's, heap and collector limits of its
 * own, and a page's way of loading scripts. These columns say how far each
 * browser's figures follow its engine's shell's, run beside them
 * (`--columns browser-calibration` in `compare_r7rs.js`): if each browser's
 * time over its shell's is steady across classes, the shells, which are cheap
 * to run, stand for the browsers; if not, the browsers have to be measured.
 *
 * ## How a run runs
 *
 * As on a shell, a run is the list of scripts the engine columns give a
 * shell, unchanged: `js_shell_host.js`, the run's prefix, the program or its
 * driver. The browser runs them in a page of their own, in turn, after
 * `r7rs_browser_page.js`, which gives the page what a shell has --
 * `print`, `readFile`, `writeFile`, `quit`, `load` -- and posts what the run
 * printed when it ends. The page is served by `r7rs_browser_server.js`, and
 * opened, waited for and closed by `r7rs_browser_service.js`, on a thread of
 * its own; a run here posts its request to that thread and blocks until the
 * reply, so that a column's `run` returns its result as every other column's
 * does. What the run printed is read as a shell's is (`outputResult` in
 * `r7rs_columns.js`).
 *
 * ## The Schemes
 *
 * Ours interpreted, our compiler tier and ours built ahead of time; Gambit's
 * JavaScript; Hoot's WebAssembly; plain JavaScript: each as its engine column
 * runs it. Gambit and Hoot each take the page for a browser's program, and are
 * told it is a shell's, as they are served. BiwaScheme and LIPS are left out:
 * in a shell each is given a little of a browser (`BROWSER_SURFACE`), which in
 * a real browser would hide the browser's own, and both are far behind on
 * every engine.
 *
 * ## The programs
 *
 * `BROWSER_PROGRAMS`: two or more of each workload class, and the programs the
 * engines' run singled out -- the float loops JavaScriptCore runs slowly, the
 * loop with slow paths, the deep recursions SpiderMonkey's stack ended, the
 * programs that allocate most, continuations, and the compiler. A subset, so
 * that the browsers and the shells can be run together in an evening.
 *
 * ## Headed and headless
 *
 * Chrome and Firefox run headless: the same browser and engine, drawing to no
 * window, so that no run's page is hidden behind another window, where macOS
 * would slow it. Whether headless times as users' windowed browsers do is
 * measured, not assumed: `chrome-headed` and `firefox-headed` run each
 * Scheme with its windows on one program of each class (`HEADED_PROGRAMS`),
 * and the report sets each beside the same browser headless. A run whose page
 * was hidden at any moment -- a window in front of it, a locked screen -- is
 * refused (`pageVerdict` in `r7rs_browser_server.js`).
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import { spawnSync } from 'child_process';
import { fileURLToPath } from 'url';
import { MessageChannel, Worker, receiveMessageOnPort } from 'worker_threads';

import { SHELL_SPECS, onEveryEngine } from './r7rs_shell_columns.js';
import { hootInstall, outputResult } from './r7rs_columns.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..', '..');
const SERVICE = path.join(HERE, 'r7rs_browser_service.js');

/**
 * The programs run in the browsers, and beside them on the shells.
 * @type {string[]}
 */
export const BROWSER_PROGRAMS = [
  'cpstak', 'deriv', 'diviter',
  'sum', 'nqueens',
  'pi', 'chudnovsky',
  'fibfp', 'sumfp',
  'maze', 'graphs', 'lattice', 'compiler',
  'gcbench', 'array1',
  'string', 'read1',
  'ctak', 'fibc'
];

/**
 * The programs Chrome and Firefox also run with their windows: one of each
 * class.
 * @type {string[]}
 */
export const HEADED_PROGRAMS = ['deriv', 'sum', 'pi', 'sumfp', 'lattice', 'gcbench', 'string', 'ctak'];

// === The thread the browsers run on ===

let service = null;

/**
 * Asks the browsers' thread something and waits for its answer.
 * @param {Object} request - The request.
 * @param {number} ms - How long to wait.
 * @returns {Object} The answer.
 * @throws {Error} If none came in time.
 */
function ask(request, ms) {
  if (service === null) {
    const { port1, port2 } = new MessageChannel();
    const flag = new SharedArrayBuffer(4);
    const roots = [ROOT, os.tmpdir(), '/tmp', hootInstall()?.tree].filter(Boolean);
    const worker = new Worker(SERVICE, { workerData: { port: port2, flag, roots }, transferList: [port2] });
    worker.unref();
    port1.unref();
    service = { worker, port: port1, flags: new Int32Array(flag) };
  }
  Atomics.store(service.flags, 0, 0);
  service.port.postMessage(request);
  const deadline = performance.now() + ms;
  for (;;) {
    const remaining = deadline - performance.now();
    if (remaining <= 0) throw new Error(`the browsers' thread did not answer ${request.type} in ${ms / 1000}s`);
    Atomics.wait(service.flags, 0, 0, remaining);
    const got = receiveMessageOnPort(service.port);
    if (got) {
      if (got.message.error) throw new Error(got.message.error);
      return got.message;
    }
    // The flag is set just after the reply is posted: wait for it to arrive.
    if (Atomics.load(service.flags, 0) === 1) Atomics.wait(service.flags, 0, 1, 5);
  }
}

/**
 * Closes every browser this process started, and the server. The comparison
 * calls it when it is done; a process that ends without it leaves browsers
 * running.
 */
export function closeBrowsers() {
  if (service === null) return;
  try {
    ask({ type: 'stop' }, 60000);
  } finally {
    service.worker.terminate();
    service = null;
  }
}

const checked = new Map();

/**
 * Whether a browser can run, found by starting it, once.
 * @param {string} key - The browser.
 * @returns {{unavailable: (string|null), version: (string|null)}}
 */
function check(key) {
  if (!checked.has(key)) checked.set(key, ask({ type: 'check', browser: key }, 120000));
  return checked.get(key);
}

/**
 * A browser, as an engine of `onEveryEngine` in `r7rs_shell_columns.js`.
 * @param {string} key - Its key.
 * @param {string} label - Its name.
 * @param {string} shell - The key of its engine's shell column.
 * @param {string} [headless] - For a browser run with its windows, the key of
 *   the same browser headless.
 * @returns {Object}
 */
const browser = (key, label, shell, headless) => ({
  key, label, shell, ...(headless ? { headless } : {}),
  unavailable: () => check(key).unavailable,
  run: (scripts, { budget, cwd }) => {
    // Given longer than the run's budget, which the browsers' thread keeps.
    const raw = ask({ type: 'run', browser: key, scripts, cwd, budget }, (budget + 120) * 1000);
    return { ...outputResult(raw, budget), stdout: raw.stdout };
  }
});

/**
 * The browsers, each with its engine's shell column.
 * @type {Array<Object>}
 */
export const BROWSERS = [
  browser('chrome', 'Chrome', 'node'),
  browser('firefox', 'Firefox', 'sm'),
  browser('safari', 'Safari', 'jsc')
];

/** The Schemes of the engine columns run in the browsers. */
const FAMILIES = ['sjs-interp', 'sjs-tier', 'sjs-ahead', 'gambit-js', 'hoot', 'plain-js'];

/**
 * Every column of this module: each Scheme in each browser.
 * @type {Array<Object>}
 */
export const BROWSER_COLUMNS = SHELL_SPECS.filter((spec) => FAMILIES.includes(spec.name))
  .flatMap((spec) => onEveryEngine(spec, BROWSERS));

/**
 * Chrome and Firefox with their windows, each with the same browser headless.
 * @type {Array<Object>}
 */
export const HEADED_BROWSERS = [
  browser('chrome-headed', 'Chrome, headed', 'node', 'chrome'),
  browser('firefox-headed', 'Firefox, headed', 'sm', 'firefox')
];

/**
 * Each Scheme in Chrome and Firefox with their windows, on the headed
 * programs only.
 * @type {Array<Object>}
 */
export const HEADED_COLUMNS = SHELL_SPECS.filter((spec) => FAMILIES.includes(spec.name))
  .map((spec) => ({ ...spec, supports: (bench) => HEADED_PROGRAMS.includes(bench.name) && (spec.supports?.(bench) ?? true) }))
  .flatMap((spec) => onEveryEngine(spec, HEADED_BROWSERS));

/**
 * Where each headed column's calibration starts: from the same Scheme in the
 * same browser headless, at its count.
 * @type {Object<string, [string, number]>}
 */
export const HEADED_HINTS = Object.fromEntries(HEADED_COLUMNS.map((c) => [c.name, [c.name.replace(/-headed$/, ''), 1]]));

/**
 * The browsers' columns compared, by group: in each browser, ours beside the
 * other Schemes on JavaScript.
 * @type {Array<{title: string, ours: string[], theirs: string[], about: string}>}
 */
export const BROWSER_GROUPS = BROWSERS.map((b) => ({
  title: `In ${b.label}`,
  ours: ['sjs-ahead', 'sjs-tier', 'sjs-interp'].map((n) => `${n}-${b.key}`),
  theirs: ['gambit-js', 'hoot', 'plain-js'].map((n) => `${n}-${b.key}`),
  about: `Every Scheme on JavaScript, run the same way in ${b.label}, as on its engine's shell`
}));

/**
 * Where each browser column's calibration starts: from the same Scheme on its
 * engine's shell, at most of its count.
 * @type {Object<string, [string, number]>}
 */
export const BROWSER_HINTS = Object.fromEntries(BROWSER_COLUMNS.map((c) => {
  const shell = BROWSERS.find((b) => b.key === c.engine).shell;
  return [c.name, [`${c.family}-${shell}`, 0.7]];
}));

/**
 * What each browser reports of its own version, for the record, read from
 * its application without starting it.
 * @returns {Object<string, string>}
 */
export function browserVersions() {
  const ask1 = (command, args) => {
    if (!fs.existsSync(command)) return '';
    const ran = spawnSync(command, args, { encoding: 'utf8', timeout: 30000 });
    return `${ran.stdout ?? ''}`.trim();
  };
  const chrome = process.env.R7RS_CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
  const firefox = process.env.R7RS_FIREFOX || '/Applications/Firefox.app/Contents/MacOS/firefox';
  const plist = '/Applications/Safari.app/Contents/Info';
  const safari = ['CFBundleShortVersionString', 'CFBundleVersion'].map((k) => ask1('/usr/bin/defaults', ['read', plist, k]));
  return {
    chrome: ask1(chrome, ['--version']),
    firefox: ask1(firefox, ['--version']),
    safari: safari[0] ? `Safari ${safari[0]} (${safari[1]})` : '',
    browsersHeadless: 'Chrome and Firefox headless, and headed as chrome-headed and firefox-headed; Safari has no headless mode'
  };
}
