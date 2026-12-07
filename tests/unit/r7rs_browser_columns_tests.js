/**
 * Unit tests for running the canonical R7RS suite's JavaScript-based Schemes
 * in browsers (`benchmarks/lib/r7rs_browser_columns.js`): the columns, groups,
 * hints and programs; the page that runs a run's scripts as a shell would
 * (`benchmarks/lib/r7rs_browser_page.js`) -- what it gives in place of a
 * shell's `print`, `readFile`, `writeFile`, `quit` and `load`, with the shell
 * host after it, and how it decides a run has ended; and the server that
 * serves runs to the browsers (`benchmarks/lib/r7rs_browser_server.js`) --
 * which files it serves, the headers that isolate a page, the two runtimes it
 * tells they are not in a browser, and the runs it refuses: a page that was
 * not cross-origin isolated, or was hidden while the run ran; and how Chrome
 * is started (`benchmarks/lib/r7rs_chrome.js`), as a user's Chrome is.
 *
 * No browser is started here: the page runs in a context made to look like
 * one, and the server is asked over HTTP. Running in the browsers is the
 * comparison's, not the tests'.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import vm from 'vm';
import { fileURLToPath } from 'url';

import {
  BROWSERS, BROWSER_COLUMNS, BROWSER_GROUPS, BROWSER_HINTS, BROWSER_PROGRAMS, HEADED_BROWSERS, HEADED_COLUMNS,
  HEADED_HINTS, HEADED_PROGRAMS
} from '../../benchmarks/lib/r7rs_browser_columns.js';
import { pageVerdict, patchServed, runPage, servedFile, startServer } from '../../benchmarks/lib/r7rs_browser_server.js';
import { chromeArguments } from '../../benchmarks/lib/r7rs_chrome.js';
import { SHELL_COLUMNS } from '../../benchmarks/lib/r7rs_shell_columns.js';
import { COLUMNS } from '../../benchmarks/lib/r7rs_columns.js';
import { R7RS_BENCHMARKS } from '../../benchmarks/r7rs/manifest.js';
import { PLAIN_JS_PROGRAMS } from '../../benchmarks/r7rs/plain_js_kernels.js';
import { assert } from '../harness/helpers.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const LIB = path.join(HERE, '..', '..', 'benchmarks', 'lib');
const PAGE = path.join(LIB, 'r7rs_browser_page.js');
const HOST = path.join(LIB, 'js_shell_host.js');

/**
 * A context that looks enough like a browser's page for the page script: a
 * document whose scripts are recorded, not run, unless inline, and a
 * synchronous XMLHttpRequest over the given files.
 * @param {Object} options - `files`, a map from path to text; `cwd`, the
 *   run's directory; `scripts`, the run's scripts.
 * @returns {{context: Object, posted: Array<Object>, added: Array<Object>, requested: string[]}}
 */
function inPage({ files = new Map(), cwd = '/run', scripts = [], visibilityState = 'visible' } = {}) {
  const posted = [];
  const added = [];
  const requested = [];
  const listeners = {};
  const documentListeners = {};
  /** A synchronous request, as the page makes one, answered from `files`. */
  class FakeRequest {
    open(method, url, isAsync) {
      this.url = decodeURI(url);
      this.sync = isAsync === false;
    }
    overrideMimeType(type) { this.mime = type; }
    send() {
      requested.push(this.url);
      const text = files.get(this.url);
      this.status = text === undefined ? 404 : 200;
      // As a browser gives bytes under `charset=x-user-defined`: one
      // character a byte, its low eight bits the byte.
      this.responseText = text === undefined ? '' : Array.from(new TextEncoder().encode(text), (b) => String.fromCharCode(0xf700 + b)).join('');
    }
  }
  const context = vm.createContext({
    console: { log: () => {}, error: () => {} },
    performance, setTimeout, clearTimeout, TextEncoder, TextDecoder, Uint8Array,
    XMLHttpRequest: FakeRequest,
    fetch: (url, init) => { posted.push({ url, body: JSON.parse(init.body) }); return Promise.resolve({ ok: true }); },
    addEventListener: (type, f) => { (listeners[type] ??= []).push(f); },
    navigator: { userAgent: 'test' },
    crossOriginIsolated: true,
    document: {
      head: {
        appendChild: (el) => {
          added.push(el);
          // An inline classic script runs as it is added, in the global.
          if (el.text) vm.runInContext(el.text, context);
        }
      },
      createElement: () => ({}),
      visibilityState,
      addEventListener: (type, f) => { (documentListeners[type] ??= []).push(f); }
    },
    R7RS_RUN: { id: 7, cwd, scripts, resultUrl: '/__r7rs/result/7' }
  });
  context.window = context;
  vm.runInContext(fs.readFileSync(PAGE, 'utf8'), context);
  context.listeners = listeners;
  context.documentListeners = documentListeners;
  return { context, posted, added, requested };
}

/**
 * Waits until a condition holds, or a second has passed.
 * @param {function(): boolean} condition - The condition.
 * @returns {Promise<boolean>} Whether it held.
 */
async function until(condition) {
  for (let i = 0; i < 100; i++) {
    if (condition()) return true;
    await new Promise((resolve) => setTimeout(resolve, 10));
  }
  return condition();
}

/**
 * Runs the browser tests.
 * @param {Object} logger - Test logger.
 */
export async function runR7rsBrowserColumnsTests(logger) {
  logger.title('Running tests of the R7RS comparison in browsers...');

  // === The columns, groups, hints and programs ===

  {
    const names = BROWSER_COLUMNS.map((c) => c.name);
    assert(logger, 'six Schemes in three browsers are eighteen columns', names.length, 18);
    assert(logger, 'the browsers are Chrome, Firefox and Safari', BROWSERS.map((b) => b.key), ['chrome', 'firefox', 'safari']);
    assert(logger, 'every browser column is named for its Scheme and browser',
      BROWSER_COLUMNS.every((c) => c.name === `${c.family}-${c.engine}`), true);
    assert(logger, 'no browser column takes a stock or shell column\'s name',
      names.filter((n) => [...COLUMNS, ...SHELL_COLUMNS].some((c) => c.name === n)), []);
    assert(logger, 'every browser column\'s Scheme runs on the shells too',
      BROWSER_COLUMNS.every((c) => SHELL_COLUMNS.some((s) => s.family === c.family)), true);
    assert(logger, 'BiwaScheme and LIPS stay out of the browsers',
      names.filter((n) => /biwascheme|lips/.test(n)), []);
    const grouped = BROWSER_GROUPS.flatMap((g) => [...g.ours, ...g.theirs]);
    assert(logger, 'every column a browser group names exists', grouped.filter((n) => !names.includes(n)), []);
    assert(logger, 'each browser column calibrates from its Scheme on its engine\'s shell',
      Object.entries(BROWSER_HINTS).map(([name, [source]]) => [name.split('-').pop(), source.split('-').pop()])
        .every(([browser, engine]) => ({ chrome: 'node', firefox: 'sm', safari: 'jsc' })[browser] === engine), true);
    assert(logger, 'every browser column has a hint', Object.keys(BROWSER_HINTS).sort(), [...names].sort());
  }

  {
    const known = new Map(R7RS_BENCHMARKS.map((b) => [b.name, b.workload]));
    assert(logger, 'every program of the browsers\' subset is in the suite', BROWSER_PROGRAMS.filter((p) => !known.has(p)), []);
    const perClass = {};
    for (const p of BROWSER_PROGRAMS) perClass[known.get(p)] = (perClass[known.get(p)] ?? 0) + 1;
    const classes = [...new Set(R7RS_BENCHMARKS.map((b) => b.workload))];
    assert(logger, 'the subset has at least two programs of every class',
      classes.filter((c) => (perClass[c] ?? 0) < 2), []);
    assert(logger, 'the subset has the programs the engines run singled out',
      ['sumfp', 'fibfp', 'sum', 'cpstak', 'maze', 'gcbench', 'graphs', 'lattice', 'deriv', 'ctak', 'compiler']
        .filter((p) => !BROWSER_PROGRAMS.includes(p)), []);
  }

  {
    const names = HEADED_COLUMNS.map((c) => c.name);
    assert(logger, 'Chrome and Firefox also run headed, as users see them',
      HEADED_BROWSERS.map((b) => [b.key, b.headless]), [['chrome-headed', 'chrome'], ['firefox-headed', 'firefox']]);
    assert(logger, 'six Schemes in two headed browsers are twelve columns', names.length, 12);
    assert(logger, 'every headed column is named for its Scheme and headed browser',
      HEADED_COLUMNS.every((c) => c.name === `${c.family}-${c.engine}`), true);
    assert(logger, 'no headed column takes another column\'s name',
      names.filter((n) => [...COLUMNS, ...SHELL_COLUMNS, ...BROWSER_COLUMNS].some((c) => c.name === n)), []);
    const known = new Map(R7RS_BENCHMARKS.map((b) => [b.name, b]));
    assert(logger, 'the headed programs are among the browsers\' programs', HEADED_PROGRAMS.filter((p) => !BROWSER_PROGRAMS.includes(p)), []);
    assert(logger, 'the headed programs are one of each class',
      HEADED_PROGRAMS.map((p) => known.get(p).workload).sort(), [...new Set(R7RS_BENCHMARKS.map((b) => b.workload))].sort());
    const supported = (c) => R7RS_BENCHMARKS.filter((b) => c.supports(b)).map((b) => b.name);
    assert(logger, 'a headed column runs only the headed programs, and plain JavaScript only those it has',
      [supported(HEADED_COLUMNS.find((c) => c.family === 'sjs-tier')).sort(), supported(HEADED_COLUMNS.find((c) => c.family === 'plain-js')).sort()],
      [[...HEADED_PROGRAMS].sort(), HEADED_PROGRAMS.filter((p) => PLAIN_JS_PROGRAMS.includes(p)).sort()]);
    assert(logger, 'and plain JavaScript has some of them, not none',
      supported(HEADED_COLUMNS.find((c) => c.family === 'plain-js')).length > 0, true);
    assert(logger, 'each headed column calibrates from its Scheme in the same browser headless',
      Object.entries(HEADED_HINTS).every(([name, [source]]) => source === name.replace(/-headed$/, '')), true);
    assert(logger, 'every headed column has a hint', Object.keys(HEADED_HINTS).sort(), [...names].sort());
  }

  // === The page: what it gives in place of a shell ===

  {
    const files = new Map([['/run/in.txt', 'héllo\n'], ['/data/abs.txt', 'abs']]);
    const { context, requested } = inPage({ files });
    vm.runInContext('print("a", 1); console.log("b"); printErr("e"); console.error("f"); console.warn("g");', context);
    assert(logger, 'print and console.log are the run\'s standard output', context.r7rsPage.stdout, ['a 1', 'b']);
    assert(logger, 'printErr, console.error and console.warn its standard error', context.r7rsPage.stderr, ['e', 'f', 'g']);
    assert(logger, 'readFile reads a file\'s text, a relative name from the run\'s directory',
      vm.runInContext('readFile("in.txt")', context), 'héllo\n');
    assert(logger, 'readFile reads bytes when asked for binary',
      Array.from(vm.runInContext('readFile("/data/abs.txt", "binary")', context)), [97, 98, 115]);
    assert(logger, 'a path\'s . and .. are resolved before it is asked for',
      vm.runInContext('readFile("./x/../in.txt")', context), 'héllo\n');
    const before = requested.length;
    vm.runInContext('readFile("in.txt")', context);
    assert(logger, 'a file read once is not asked for again', requested.length, before);
    assert(logger, 'a missing file throws', vm.runInContext('try { readFile("nope"); "read" } catch (e) { "threw" }', context), 'threw');
    vm.runInContext('writeFile("out/o.txt", new TextEncoder().encode("written"))', context);
    assert(logger, 'a file written is read back without the server',
      [vm.runInContext('readFile("/run/out/o.txt")', context), requested.includes('/run/out/o.txt')], ['written', false]);
  }

  {
    const { context, posted } = inPage();
    const quit = vm.runInContext('try { quit(3); "returned" } catch (e) { e.name }', context);
    assert(logger, 'quit does not return', quit, 'R7rsQuit');
    assert(logger, 'quit ends the run, with its status', await until(() => posted.length === 1), true);
    assert(logger, 'the run\'s result is posted to its own address, with its status and the page\'s isolation',
      [posted[0].url, posted[0].body.status, posted[0].body.crossOriginIsolated, posted[0].body.userAgent],
      ['/__r7rs/result/7', 3, true, 'test']);
    vm.runInContext('try { quit(4) } catch (e) {}', context);
    await new Promise((resolve) => setTimeout(resolve, 30));
    assert(logger, 'a run ends once', posted.length, 1);
  }

  {
    const { context, posted } = inPage();
    vm.runInContext('try { quit(0) } catch (e) {}', context);
    await until(() => posted.length === 1);
    assert(logger, 'a page that stayed visible says so', [posted[0]?.body.visibility, posted[0]?.body.hiddenDuringRun], ['visible', false]);
  }

  {
    const { context, posted } = inPage();
    context.document.visibilityState = 'hidden';
    context.documentListeners.visibilitychange[0]();
    context.document.visibilityState = 'visible';
    context.documentListeners.visibilitychange[0]();
    vm.runInContext('try { quit(0) } catch (e) {}', context);
    await until(() => posted.length === 1);
    assert(logger, 'a page hidden for a while as its run ran says so, though visible again by its end',
      [posted[0]?.body.visibility, posted[0]?.body.hiddenDuringRun], ['visible', true]);
  }

  {
    const { context, posted } = inPage({ visibilityState: 'hidden' });
    vm.runInContext('try { quit(0) } catch (e) {}', context);
    await until(() => posted.length === 1);
    assert(logger, 'so does a page hidden from the start', posted[0]?.body.hiddenDuringRun, true);
  }

  {
    const { context, added } = inPage({ files: new Map([['/lib/r.js', 'class Loaded { static x = 5; }']]) });
    vm.runInContext('load("/lib/r.js")', context);
    assert(logger, 'load runs a script in the global, its classes global bindings, as a shell\'s load does',
      [vm.runInContext('Loaded.x', context), added.length], [5, 1]);
  }

  // === The page with the shell host after it ===

  {
    const files = new Map([['/run/in.txt', 'line one\nline two\n']]);
    const { context, posted } = inPage({ files });
    vm.runInContext(fs.readFileSync(HOST, 'utf8'), context);
    vm.runInContext('shellNodeSurface();', context);
    assert(logger, 'the host\'s fs reads through the page',
      vm.runInContext('require("fs").readFileSync("in.txt", "utf8")', context), 'line one\nline two\n');
    vm.runInContext('const fd = require("fs").openSync("o.txt", "w"); require("fs").writeSync(fd, "kept"); require("fs").closeSync(fd);', context);
    assert(logger, 'a file the host writes is kept in the page', vm.runInContext('readFile("o.txt")', context), 'kept');
    vm.runInContext('process.stdout.write("whole line\\npart")', context);
    assert(logger, 'standard output through the host is the run\'s, a line at a time', context.r7rsPage.stdout, ['whole line']);
    context.r7rsPage.watchHost();
    vm.runInContext('shellFs.flushOutput()', context);
    assert(logger, 'flushing the host\'s output, which every driver does last, ends the run',
      await until(() => posted.length === 1), true);
    assert(logger, 'what was held of a line is printed before the run ends', posted[0]?.body.stdout, 'whole line\npart\n');
  }

  // === The page: how it decides a run has ended without being told ===

  {
    const { context, posted } = inPage();
    context.r7rsPage.loaded();
    vm.runInContext('print("+!CSVLINE!+scheme-js,fib:30:1,0.5")', context);
    assert(logger, 'a run whose scripts have loaded ends soon after its result line, with no status',
      [await until(() => posted.length === 1), posted[0]?.body.status], [true, null]);
  }

  {
    const { context, posted } = inPage();
    context.r7rsPage.loaded();
    context.listeners.error[0]({ message: 'boom', error: new Error('boom') });
    assert(logger, 'a run whose scripts have loaded ends soon after an error, the error on standard error',
      [await until(() => posted.length === 1), posted[0]?.body.stderr], [true, 'error: boom\n']);
  }

  {
    const { context, posted } = inPage();
    context.r7rsPage.loaded();
    vm.runInContext('print("1000000")', context);
    await new Promise((resolve) => setTimeout(resolve, 600));
    assert(logger, 'a run that printed something other than a result line has not ended half a second later', posted.length, 0);
    assert(logger, 'but has a second after, as a shell\'s process with nothing left to run exits',
      [await until(() => posted.length === 1), posted[0]?.body.stdout], [true, '1000000\n']);
  }

  {
    const { context, posted } = inPage();
    context.listeners.error[0]({ message: 'quit', error: { name: 'R7rsQuit' } });
    assert(logger, 'quit\'s own throw is not an error', context.r7rsPage.stderr, []);
    assert(logger, 'nor does it end the run', posted.length, 0);
  }

  // === The server ===

  {
    const root = fs.mkdtempSync(path.join(os.tmpdir(), 'r7rs-browser-test-'));
    const real = fs.realpathSync(root);
    fs.writeFileSync(path.join(real, 'a.js'), 'var a = 1;');
    fs.writeFileSync(path.join(real, 'm.wasm'), Buffer.from([0, 97, 115, 109]));
    assert(logger, 'a file under a root is served', servedFile(path.join(real, 'a.js'), [real]), path.join(real, 'a.js'));
    assert(logger, 'a file outside every root is not', servedFile('/etc/hosts', [real]), null);
    assert(logger, 'nor one reached by ..', servedFile(`${real}/../../etc/hosts`, [real]), null);
    assert(logger, 'nor a missing one', servedFile(path.join(real, 'gone.js'), [real]), null);

    const gambit = 'x;\n_os_web = (function () { return this === this.window; })();\ny;';
    assert(logger, 'Gambit\'s runtime is told it is not in a browser, so it takes the Node path a shell is given',
      patchServed('/b/shell-gambit-fib.js', gambit), 'x;\n_os_web = false;\ny;');
    const reflect = 'a } else if (typeof window !== \'undefined\') { // web browser\n b';
    assert(logger, 'so is Hoot\'s, where it chooses how to read and write',
      patchServed('/h/reflect-js/reflect.js', reflect).includes('} else if (false) { // web browser'), true);
    let threw = false;
    try { patchServed('/h/reflect-js/reflect.js', 'no such check'); } catch { threw = true; }
    assert(logger, 'a Hoot runtime without the check it is told about is refused, not served as it is', threw, true);
    assert(logger, 'any other file is served as it is', patchServed('/x/y.js', 'var _os_web;'), 'var _os_web;');
    const good = { stdout: '+!CSVLINE!+x,y,1\n', stderr: '', crossOriginIsolated: true, hiddenDuringRun: false };
    assert(logger, 'a run on an isolated page that stayed visible keeps what it printed',
      [pageVerdict(good).stdout, pageVerdict(good).stderr], [good.stdout, '']);
    const coarse = pageVerdict({ ...good, crossOriginIsolated: false });
    assert(logger, 'a run on a page that was not isolated keeps no time, and says why',
      [coarse.stdout, /not cross-origin isolated/.test(coarse.stderr)], ['', true]);
    const hidden = pageVerdict({ ...good, hiddenDuringRun: true, stderr: 'before\n' });
    assert(logger, 'nor does a run whose page was hidden as it ran, whose timers and priority the system may have lowered',
      [hidden.stdout, hidden.stderr.startsWith('before\n'), /hidden/.test(hidden.stderr)], ['', true, true]);

    const html = runPage({ id: 3, cwd: '/w', scripts: [{ file: '/a b.js', module: false }] }, '/lib/page.js');
    assert(logger, 'a run\'s page names its run and the page script',
      [html.includes('"id":3'), html.includes('src="/lib/page.js"'), html.includes('"cwd":"/w"')], [true, true, true]);
    assert(logger, 'a run\'s page cannot be ended early by what its run names', runPage(
      { id: 1, cwd: '</script>', scripts: [] }, '/p.js').includes('</script>","'), false);

    const server = await startServer({ roots: [real] });
    try {
      const got = await fetch(`${server.origin}${path.join(real, 'a.js')}`);
      assert(logger, 'the server serves a file under its roots, with the headers that isolate a page',
        [got.status, got.headers.get('cross-origin-opener-policy'), got.headers.get('cross-origin-embedder-policy'),
          got.headers.get('cache-control'), (await got.text())],
        [200, 'same-origin', 'require-corp', 'no-store', 'var a = 1;']);
      const wasm = await fetch(`${server.origin}${path.join(real, 'm.wasm')}`);
      assert(logger, 'WebAssembly is served as such, so a browser compiles it as it arrives',
        wasm.headers.get('content-type'), 'application/wasm');
      assert(logger, 'the server refuses a file outside its roots', (await fetch(`${server.origin}/etc/hosts`)).status, 404);
      const result = server.expect(5, { cwd: real, scripts: [] });
      const page = await fetch(`${server.origin}/__r7rs/run/5`);
      assert(logger, 'a run expected has its page', [page.status, (await page.text()).includes('"id":5')], [200, true]);
      await fetch(`${server.origin}/__r7rs/result/5`, { method: 'POST', body: JSON.stringify({ stdout: 'out\n', status: 0 }) });
      assert(logger, 'what a run\'s page posts is its result', JSON.stringify(await result), '{"stdout":"out\\n","status":0}');
      assert(logger, 'a run not expected has no page', (await fetch(`${server.origin}/__r7rs/run/99`)).status, 404);
    } finally {
      await server.close();
      fs.rmSync(real, { recursive: true, force: true });
    }
  }

  {
    // Chrome is started as a user's is: nothing that changes how it
    // schedules a page, nothing that attaches to a page.
    const headless = chromeArguments('/p', false);
    const headed = chromeArguments('/p', true);
    assert(logger, 'Chrome gets a profile of its own and a protocol port Chrome chooses',
      [headless.includes('--user-data-dir=/p'), headless.includes('--remote-debugging-port=0')], [true, true]);
    assert(logger, 'Chrome runs headless unless it is to show its windows',
      [headless.includes('--headless=new'), headed.some((a) => a.startsWith('--headless'))], [true, false]);
    assert(logger, 'Chrome is not given the flags that change how a page is scheduled or let automation in',
      [...headless, ...headed].filter((a) => /throttl|backgrounding|enable-automation|disable-renderer/.test(a)), []);
  }
}
