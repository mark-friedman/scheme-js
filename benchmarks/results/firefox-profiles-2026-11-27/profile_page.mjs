// Runs a program built ahead of time in a page, in Firefox or Chrome, under
// each browser's own profiler, and saves the profile.
//   node profile_page.mjs <firefox|chrome> <program.js> <count> <out profile> [interval ms]
// Firefox: the Gecko profiler, started from the environment and written as
// Firefox quits (MOZ_PROFILER_STARTUP, MOZ_PROFILER_SHUTDOWN). Chrome: the
// DevTools protocol's sampling profiler, a .cpuprofile.
import fs from 'node:fs';
import path from 'node:path';
import { createRequire } from 'node:module';
const [browserName, program, count, out, intervalArg] = process.argv.slice(2);
const interval = Number(intervalArg ?? 1);
const require = createRequire(new URL('../../../package.json', import.meta.url));
const puppeteer = require('puppeteer');
const dir = path.dirname(path.resolve(program));
const page = path.join(dir, `${path.basename(program, '.js')}.html`);
fs.writeFileSync(page, `<!doctype html><meta charset="utf-8"><script>
globalThis.R7RS_COUNT = ${Number(count)};
globalThis.lines = [];
console.log = (...a) => { globalThis.lines.push(a.join(' ')); };
</script><script src="${path.basename(program)}"></script>`);
const env = { ...process.env };
if (browserName === 'firefox' && out !== '-') {
  Object.assign(env, {
    MOZ_PROFILER_STARTUP: '1',
    MOZ_PROFILER_STARTUP_INTERVAL: String(interval),
    MOZ_PROFILER_STARTUP_ENTRIES: '50000000',
    MOZ_PROFILER_STARTUP_FEATURES: 'js,stackwalk,cpu',
    MOZ_PROFILER_STARTUP_FILTERS: 'GeckoMain',
    MOZ_PROFILER_SHUTDOWN: path.resolve(out)
  });
}
const browser = await puppeteer.launch(browserName === 'firefox'
  ? { browser: 'firefox', executablePath: '/Applications/Firefox.app/Contents/MacOS/firefox', headless: true, env, protocolTimeout: 0 }
  : { executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: true, protocolTimeout: 0,
      args: ['--allow-file-access-from-files'] });
try {
  const tab = await browser.newPage();
  let cdp = null;
  if (browserName === 'chrome' && out !== '-') {
    cdp = await tab.createCDPSession();
    await cdp.send('Profiler.enable');
    await cdp.send('Profiler.setSamplingInterval', { interval: Math.round(interval * 1000) });
    await cdp.send('Profiler.start');
  }
  await tab.goto(`file://${page}`);
  await tab.waitForFunction(() => globalThis.lines.some((l) => /Elapsed|Error|error/.test(l)), { timeout: 600000, polling: 500 });
  const lines = await tab.evaluate(() => globalThis.lines);
  console.log(lines.filter((l) => /Elapsed|rror/.test(l)).join('\n'));
  if (cdp) {
    const { profile } = await cdp.send('Profiler.stop');
    fs.writeFileSync(out, JSON.stringify(profile));
  }
} finally {
  await browser.close();
}
