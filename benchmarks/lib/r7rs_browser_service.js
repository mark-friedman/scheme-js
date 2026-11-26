/**
 * The thread that runs the R7RS comparison's runs in browsers
 * (`r7rs_browser_columns.js`): it serves the runs (`r7rs_browser_server.js`),
 * opens each in a browser, and waits for what the run's page posts.
 *
 * The comparison runs a cell's runs one after another and waits for each, as
 * a shell's run is a process it waits for (`measureProgram` in
 * `compare_r7rs.js`). A browser's run cannot be waited for so on the thread
 * that serves it, so the server and the browsers are here, on a thread of
 * their own: the comparison posts a request on the port it was given, and
 * blocks (`Atomics.wait`) until this thread has posted the reply and set the
 * flag it was given.
 *
 * Each run gets a fresh page: in Chrome and Firefox, a page in a browser
 * context of its own, which shares nothing with the run before it -- no
 * cache, no process -- as a shell's run is a process of its own; in Safari,
 * a window of its own in the session `safaridriver` drives. A page that
 * outlives its budget is closed; a browser that cannot close it is closed and
 * started again for the next run.
 *
 * The browsers:
 *  - Chrome is started as a user's Chrome is and told over its DevTools
 *    protocol to open each page, with nothing attached to the page
 *    (`r7rs_chrome.js`, which says why: Puppeteer's attaching made every
 *    throw cost more). Firefox is driven by Puppeteer (the project's
 *    dependency), over WebDriver BiDi. Each is the browser installed in
 *    `/Applications`, or the one `R7RS_CHROME` or `R7RS_FIREFOX` names:
 *    what users run, not a build for testing. Each runs headless -- a
 *    headless page is never hidden behind another window, where macOS would
 *    slow it -- and, as `chrome-headed` and `firefox-headed`, with its
 *    windows, as users see it, so that the two can be set beside each other.
 *  - Safari has no headless mode and no Puppeteer; it is driven over
 *    WebDriver by `safaridriver`, which Safari ships. Its remote automation
 *    must be enabled once, by its user: `safaridriver --enable`, which asks
 *    for an administrator's password. Its window must stay in front.
 */

import { spawn } from 'child_process';
import fs from 'fs';
import { workerData } from 'worker_threads';

import { pageVerdict, startServer } from './r7rs_browser_server.js';
import { chromeDriver } from './r7rs_chrome.js';

const { port, flag, roots } = workerData;
const flags = new Int32Array(flag);

/** Where each browser is, unless named. */
const APPLICATIONS = {
  chrome: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
  firefox: '/Applications/Firefox.app/Contents/MacOS/firefox',
  safaridriver: '/usr/bin/safaridriver'
};

/**
 * A browser's executable: the one its environment variable names, or the
 * installed one.
 * @param {string} key - `chrome` or `firefox`.
 * @returns {string}
 */
const executableOf = (key) => process.env[`R7RS_${key.toUpperCase()}`] || APPLICATIONS[key];

/**
 * Settles within a time, or rejects.
 * @param {Promise} promise - What to wait for.
 * @param {number} ms - How long.
 * @param {string} what - What it is, for the error.
 * @returns {Promise}
 */
const within = (promise, ms, what) => Promise.race([
  promise,
  new Promise((_, reject) => setTimeout(() => reject(new Error(`${what} took more than ${ms / 1000}s`)), ms).unref())
]);

/**
 * A browser Puppeteer drives: Firefox. (It drives Chrome too, but enables
 * there what makes a throw cost more: Chrome has its own driver.)
 * @param {string} key - `firefox`.
 * @param {boolean} headed - Whether it shows its windows.
 * @returns {Object} A driver: `start()`, `version()`, `open(url)`,
 *   `partial(handle)` (what a run has printed so far, if its page can still
 *   be asked), `close(handle)`, `stop()`.
 */
function puppeteerDriver(key, headed) {
  let browser = null;
  return {
    async start() {
      if (browser) return;
      const executablePath = executableOf(key);
      if (!fs.existsSync(executablePath)) throw new Error(`no ${key} at ${executablePath}`);
      const { default: puppeteer } = await import('puppeteer');
      browser = await puppeteer.launch({
        browser: key, executablePath, headless: !headed,
        // A run's budget is the comparison's; the protocol's own limit would
        // end a long one first.
        protocolTimeout: 0
      });
    },
    async version() { return browser.version(); },
    async open(url) {
      const context = await browser.createBrowserContext();
      const page = await context.newPage();
      // Not waited for: the run begins once the page has loaded, and may keep
      // the page busy past its budget.
      page.goto(url).catch(() => {});
      return { context, page };
    },
    async partial({ page }) {
      return page.evaluate(() => ({ stdout: globalThis.r7rsPage?.stdout ?? [], stderr: globalThis.r7rsPage?.stderr ?? [] }));
    },
    async close({ context }) { await context.close(); },
    async stop() {
      const closing = browser;
      browser = null;
      if (closing) await within(closing.close(), 20000, `closing ${key}`).catch(() => closing.process()?.kill('SIGKILL'));
    }
  };
}

/**
 * Safari, driven over WebDriver by `safaridriver`.
 * @returns {Object} A driver, as `puppeteerDriver` returns.
 */
function safariDriver() {
  let child = null;
  let base = null;
  let session = null;
  let home = null;
  /** A WebDriver command, its value or its error. */
  const command = async (method, route, body) => {
    const response = await fetch(`${base}${route}`, {
      method, headers: { 'Content-Type': 'application/json' }, body: body === undefined ? undefined : JSON.stringify(body)
    });
    const json = await response.json().catch(() => ({}));
    if (!response.ok) throw new Error(`safaridriver: ${json.value?.message ?? response.status}`);
    return json.value;
  };
  const stop = async () => {
    if (session) await within(command('DELETE', `/session/${session.id}`), 20000, 'ending the Safari session').catch(() => {});
    session = null;
    child?.kill('SIGKILL');
    child = null;
  };
  return {
    async start() {
      if (session) return;
      if (!fs.existsSync(APPLICATIONS.safaridriver)) throw new Error('no safaridriver: it comes with Safari');
      const driverPort = 4400 + Math.floor(Math.random() * 500);
      base = `http://127.0.0.1:${driverPort}`;
      child = spawn(APPLICATIONS.safaridriver, ['-p', String(driverPort)], { stdio: 'ignore' });
      for (let i = 0; i < 50; i++) {
        try {
          await command('GET', '/status');
          break;
        } catch {
          await new Promise((r) => setTimeout(r, 100));
        }
      }
      try {
        const value = await command('POST', '/session', { capabilities: { alwaysMatch: { browserName: 'safari' } } });
        session = { id: value.sessionId, version: value.capabilities?.browserVersion ?? '' };
      } catch (e) {
        await stop();
        throw new Error(`${e.message} -- enable Safari's remote automation once with: safaridriver --enable`);
      }
      home = await command('GET', `/session/${session.id}/window`);
    },
    async version() { return `Safari ${session.version}`; },
    async open(url) {
      const { handle } = await command('POST', `/session/${session.id}/window/new`, { type: 'window' });
      await command('POST', `/session/${session.id}/window`, { handle });
      await command('POST', `/session/${session.id}/url`, { url });
      return handle;
    },
    async partial() { return null; },
    async close(handle) {
      await command('POST', `/session/${session.id}/window`, { handle });
      await command('DELETE', `/session/${session.id}/window`);
      await command('POST', `/session/${session.id}/window`, { handle: home });
    },
    stop
  };
}

const drivers = {
  chrome: chromeDriver(executableOf('chrome'), false), firefox: puppeteerDriver('firefox', false), safari: safariDriver(),
  'chrome-headed': chromeDriver(executableOf('chrome'), true), 'firefox-headed': puppeteerDriver('firefox', true)
};
const server = await startServer({ roots });
let nextId = 1;

/**
 * Runs one run in a browser.
 * @param {{browser: string, scripts: Array<Object>, cwd: string, budget: number}} request - The run.
 * @returns {Promise<Object>} What `outputResult` in `r7rs_columns.js` takes,
 *   and the page's isolation and user agent.
 */
async function runOne({ browser, scripts, cwd, budget }) {
  const driver = drivers[browser];
  const id = nextId++;
  const started = performance.now();
  const posted = server.expect(id, { cwd, scripts });
  let handle = null;
  let outcome = null;
  let failure = null;
  try {
    await driver.start();
    handle = await within(driver.open(`${server.origin}/__r7rs/run/${id}`), 60000, `opening a page in ${browser}`);
    outcome = await Promise.race([posted, new Promise((r) => setTimeout(() => r(null), budget * 1000).unref())]);
  } catch (e) {
    failure = e.message;
  } finally {
    server.cancel(id);
  }
  // What a run over its budget printed, where its page can still say, for the record.
  let partial = null;
  if (outcome === null && handle !== null) {
    partial = await within(driver.partial(handle), 3000, 'asking the page').catch(() => null);
  }
  if (handle !== null) {
    try {
      await within(driver.close(handle), 20000, `closing a page in ${browser}`);
    } catch {
      // A page busy past its budget may not close: the browser is started again.
      await driver.stop();
    }
  }
  const wallMs = performance.now() - started;
  if (outcome === null) {
    const printed = partial ? [...partial.stdout, ...partial.stderr].map((l) => `${l}\n`).join('') : '';
    return {
      stdout: '', stderr: `${printed}${failure ? `error: ${failure}\n` : ''}`, status: null, wallMs,
      overBudget: failure === null, failure
    };
  }
  const { stdout, stderr } = pageVerdict(outcome);
  return {
    stdout, stderr, status: outcome.status ?? null,
    wallMs, overBudget: false, failure: null, userAgent: outcome.userAgent ?? null
  };
}

/**
 * Answers one request.
 * @param {Object} request - `{type: 'run', ...}`, `{type: 'check', browser}`
 *   (starts the browser: why it cannot run, or null, and its version), or
 *   `{type: 'stop'}` (closes every browser and the server).
 * @returns {Promise<Object>}
 */
async function answer(request) {
  if (request.type === 'run') return runOne(request);
  if (request.type === 'check') {
    try {
      await drivers[request.browser].start();
      return { unavailable: null, version: await drivers[request.browser].version() };
    } catch (e) {
      return { unavailable: e.message, version: null };
    }
  }
  if (request.type === 'stop') {
    await Promise.all(Object.values(drivers).map((d) => d.stop().catch(() => {})));
    await server.close();
    return { stopped: true };
  }
  return { error: `no request ${request.type}` };
}

port.on('message', async (request) => {
  let reply;
  try {
    reply = await answer(request);
  } catch (e) {
    reply = { error: e.message };
  }
  port.postMessage(reply);
  Atomics.store(flags, 0, 1);
  Atomics.notify(flags, 0);
  if (request.type === 'stop') port.close();
});
