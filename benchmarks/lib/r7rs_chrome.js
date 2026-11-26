/**
 * Chrome, as the R7RS comparison's browser runs drive it
 * (`r7rs_browser_service.js`): started as a user's Chrome is, with a profile
 * of its own and a DevTools protocol port, and told over that port to open
 * each run's page, without attaching to the page.
 *
 * ## Why not Puppeteer
 *
 * Puppeteer attaches to every page it opens and enables the protocol's
 * `Runtime` domain there, and with `Runtime` enabled Chrome makes every
 * JavaScript throw of anything but an `Error` cost more -- from 200 frames
 * deep, 27.5 us against 11.8, where an `Error`, which carries its stack trace
 * already, costs no more. Compiled code built ahead of time invokes a continuation by
 * throwing a plain object to its driver, so under Puppeteer `ctak` and `fibc`
 * built ahead of time took 3.3 times their Node time, and 0.76 and 0.90 of it
 * in a Chrome that nothing attached to (`docs/r7rs_benchmark_results.md`,
 * *In the browsers, 2026-11-25*). A user's Chrome has no protocol attached, so
 * here the browser is told over its own connection to open a page in a fresh
 * browser context, and nothing attaches to the page while it runs. Only a run
 * past its budget is attached to, to ask what it printed, once its time no
 * longer counts.
 *
 * Nor does it take Puppeteer's flags, several of which change how Chrome
 * schedules a page (`--disable-background-timer-throttling`,
 * `--disable-backgrounding-occluded-windows`, `--disable-renderer-backgrounding`
 * and more): a page hidden as it runs is slowed as a user's would be, and the
 * page reports it, so that the run is refused (`pageVerdict` in
 * `r7rs_browser_server.js`).
 */

import { spawn, spawnSync } from 'child_process';
import fs from 'fs';
import os from 'os';
import path from 'path';

/**
 * The arguments Chrome is started with: a profile of its own, which a
 * protocol port requires, the questions of a first start skipped, and the
 * port, chosen by Chrome and written to the profile's `DevToolsActivePort`;
 * headless unless it is to show its windows. Nothing else, so that it runs as
 * a user's Chrome does.
 * @param {string} profile - The profile's directory.
 * @param {boolean} headed - Whether it shows its windows.
 * @returns {string[]}
 */
export function chromeArguments(profile, headed) {
  return [
    `--user-data-dir=${profile}`, '--no-first-run', '--no-default-browser-check', '--remote-debugging-port=0',
    ...(headed ? [] : ['--headless=new']),
    'about:blank'
  ];
}

/**
 * A connection to Chrome's DevTools protocol, by its browser endpoint.
 * @param {string} url - The endpoint's WebSocket address.
 * @returns {Promise<{send: function(string, Object=, string=): Promise<Object>, close: function(): void}>}
 *   `send(method, params, sessionId)`, which resolves to the command's
 *   result or rejects with its error.
 */
async function connect(url) {
  const socket = new WebSocket(url);
  await new Promise((resolve, reject) => {
    socket.addEventListener('open', resolve, { once: true });
    socket.addEventListener('error', () => reject(new Error(`cannot reach Chrome's DevTools protocol at ${url}`)), { once: true });
  });
  let next = 0;
  const waiting = new Map();
  socket.addEventListener('message', (event) => {
    const message = JSON.parse(event.data);
    const waiter = message.id === undefined ? undefined : waiting.get(message.id);
    if (!waiter) return;
    waiting.delete(message.id);
    if (message.error) waiter.reject(new Error(`Chrome: ${message.error.message}`));
    else waiter.resolve(message.result);
  });
  socket.addEventListener('close', () => {
    for (const waiter of waiting.values()) waiter.reject(new Error('Chrome closed its DevTools protocol connection'));
    waiting.clear();
  });
  return {
    send: (method, params = {}, sessionId = undefined) => new Promise((resolve, reject) => {
      const id = ++next;
      waiting.set(id, { resolve, reject });
      socket.send(JSON.stringify({ id, method, params, ...(sessionId ? { sessionId } : {}) }));
    }),
    close: () => socket.close()
  };
}

/**
 * Chrome as a driver of `r7rs_browser_service.js`.
 * @param {string} executable - Chrome's executable.
 * @param {boolean} headed - Whether it shows its windows.
 * @returns {Object} A driver: `start()`, `version()`, `open(url)` (a page in
 *   a browser context of its own), `partial(handle)` (what a run has printed
 *   so far), `close(handle)`, `stop()`.
 */
export function chromeDriver(executable, headed) {
  let child = null;
  let profile = null;
  let cdp = null;
  const stop = async () => {
    if (cdp) {
      await Promise.race([cdp.send('Browser.close').catch(() => {}), new Promise((r) => setTimeout(r, 5000).unref())]);
      cdp.close();
    }
    cdp = null;
    child?.kill('SIGKILL');
    child = null;
    // Started through LaunchServices, Chrome is no child of this process: it
    // is found by its profile, which no other Chrome has.
    if (profile) {
      spawnSync('/usr/bin/pkill', ['-KILL', '-f', `--user-data-dir=${profile}`]);
      // Chrome's last writes to its profile may land as it dies: tried again,
      // and a profile left behind in the temporary directory is no failure.
      try {
        fs.rmSync(profile, { recursive: true, force: true, maxRetries: 10, retryDelay: 200 });
      } catch {
        // Left for the system to clear.
      }
    }
    profile = null;
  };
  return {
    async start() {
      if (cdp) return;
      if (!fs.existsSync(executable)) throw new Error(`no chrome at ${executable}`);
      profile = fs.mkdtempSync(path.join(os.tmpdir(), 'r7rs-chrome-'));
      // Headed, it is started as a user starts it, through LaunchServices
      // (`open`), which makes it the application in front: started any other
      // way, its windows open behind the application in front, and macOS
      // reports their pages hidden. `-n`: a Chrome of its own, beside any
      // other running.
      const app = executable.includes('.app/') ? executable.slice(0, executable.indexOf('.app/') + 4) : null;
      child = headed && app
        ? spawn('/usr/bin/open', ['-n', '-a', app, '--args', ...chromeArguments(profile, headed)], { stdio: 'ignore' })
        : spawn(executable, chromeArguments(profile, headed), { stdio: 'ignore' });
      const portFile = path.join(profile, 'DevToolsActivePort');
      let lines = null;
      for (let i = 0; i < 300 && lines === null; i++) {
        await new Promise((r) => setTimeout(r, 100));
        try {
          const text = fs.readFileSync(portFile, 'utf8').split('\n');
          if (text.length >= 2 && text[1]) lines = text;
        } catch {
          // Not written yet.
        }
      }
      if (lines === null) {
        await stop();
        throw new Error('Chrome did not open its DevTools protocol port in 30s');
      }
      cdp = await connect(`ws://127.0.0.1:${lines[0].trim()}${lines[1].trim()}`);
    },
    async version() { return (await cdp.send('Browser.getVersion')).product; },
    async open(url) {
      const { browserContextId } = await cdp.send('Target.createBrowserContext');
      const { targetId } = await cdp.send('Target.createTarget', { url, browserContextId });
      return { browserContextId, targetId };
    },
    async partial({ targetId }) {
      const { sessionId } = await cdp.send('Target.attachToTarget', { targetId, flatten: true });
      const { result } = await cdp.send('Runtime.evaluate', {
        expression: '({stdout: globalThis.r7rsPage?.stdout ?? [], stderr: globalThis.r7rsPage?.stderr ?? []})',
        returnByValue: true
      }, sessionId);
      return result.value;
    },
    async close({ browserContextId }) { await cdp.send('Target.disposeBrowserContext', { browserContextId }); },
    stop
  };
}
