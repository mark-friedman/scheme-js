// The stack in Chrome's and Firefox's Web Workers, headless, from a server of
// its own that it stops afterwards.
//
//   node workers.mjs measure <chrome|firefox>
//     the measure of `src/core/interpreter/stack_capacity.js`, its rings,
//     beside one function of each shape, on a page and in five fresh Workers;
//   node workers.mjs run <chrome|firefox> <build.js> <budget,...>
//     a build of `ahead.mjs`, one iteration, in a fresh Worker for each
//     budget given, `measured` for the build's own.
//
// JS_FLAGS, if set, is given to Chrome as `--js-flags`: `--no-maglev
// --no-turbofan` turns V8's optimizing tiers off.
import fs from 'fs';
import http from 'http';
import path from 'path';
import { fileURLToPath } from 'url';

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..', '..');
const { default: puppeteer } = await import(path.join(ROOT, 'node_modules/puppeteer/lib/esm/puppeteer/puppeteer.js'));
const BROWSERS = {
  chrome: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
  firefox: '/Applications/Firefox.app/Contents/MacOS/firefox'
};

// One function of each shape, as the rings' first version measured.
const ONE_FUNCTION = `function oneFunction(enough) {
  let depth = 0;
  const narrow = function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow(t0); return t1 + t0; };
  const wide = function (n, b, c, d) { let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
    t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide(t0, t1, t2, t3); t5 = t4 + t0; return t5; };
  let least = Infinity;
  for (const [probe, slots] of [[narrow, 11], [wide, 18]]) {
    depth = 0; try { probe(0, 0, 0, 0); } catch (e) {} least = Math.min(least, (depth + 1) * slots);
  }
  return least;
}`;
const measure = `${fs.readFileSync(path.join(ROOT, 'src/core/interpreter/stack_capacity.js'), 'utf8')
  .replace('export function stackCapacity', 'function stackCapacity')}
${ONE_FUNCTION}
var enough = 65536 * 4 / 3;
var rings = stackCapacity(enough);
var one = oneFunction(enough);
var report = 'rings: ' + rings + ' slots, budget ' + Math.min(65536, Math.floor(rings * 3 / 4))
  + '; one function: ' + one + ' slots';`;

const [mode, key, build, budgets] = process.argv.slice(2);
if (!BROWSERS[key] || (mode !== 'measure' && mode !== 'run')) {
  console.error('node workers.mjs measure <chrome|firefox> | run <chrome|firefox> <build.js> <budget,...>');
  process.exit(2);
}
const shim = `var lines = []; var print = function () { lines.push(Array.prototype.join.call(arguments, ' ')); };
  var printErr = print; console.log = print; console.error = print; console.info = print; console.warn = print;`;
const routes = {};
let jobs;
if (mode === 'measure') {
  routes['/measure.js'] = measure;
  routes['/w.js'] = `${shim} importScripts('/measure.js'); postMessage(report);`;
  jobs = ['/w.js', '/w.js', '/w.js', '/w.js', '/w.js'];
} else {
  routes['/host.js'] = fs.readFileSync(path.join(ROOT, 'benchmarks/lib/js_shell_host.js'), 'utf8');
  // The build's budget, measured as it loads, or the one given.
  routes['/build.js'] = fs.readFileSync(build, 'utf8')
    .replace(/^compiledStack\.room = compiledStack\.limit = stackBudget\(\);/m,
      'compiledStack.room = compiledStack.limit = globalThis.BUDGET ?? stackBudget();')
    .replace('room: 65536, limit: 65536', 'room: globalThis.BUDGET ?? 65536, limit: globalThis.BUDGET ?? 65536');
  jobs = budgets.split(',').map((budget, i) => {
    routes[`/w${i}.js`] = `${shim} globalThis.R7RS_COUNT = 1; ${budget === 'measured' ? '' : `globalThis.BUDGET = ${Number(budget)};`}
      try { importScripts('/host.js', '/build.js'); } catch (e) { lines.push('ERROR ' + e); }
      postMessage(${JSON.stringify(budget)} + ': ' + lines.filter((l) => !/^Running/.test(l)).join(' | ').slice(0, 160));`;
    return `/w${i}.js`;
  });
}
routes['/'] = `<!doctype html><meta charset=utf-8><script>${shim}</script>
${mode === 'measure' ? '<script src="/measure.js"></script><script>window.page = report;</script>' : '<script>window.page = null;</script>'}
<script>
  function run(url) {
    return new Promise(function (resolve) {
      var w = new Worker(url);
      w.onmessage = function (e) { resolve(e.data); w.terminate(); };
      w.onerror = function (e) { resolve('worker error: ' + e.message); w.terminate(); };
    });
  }
  window.results = (async function () {
    var out = window.page ? ['page: ' + window.page] : [];
    for (var url of ${JSON.stringify(jobs)}) out.push((window.page ? 'Worker: ' : '') + await run(url));
    return out;
  })();
</script>`;

const server = http.createServer((req, res) => {
  const body = routes[req.url];
  if (body === undefined) { res.writeHead(404); res.end(); return; }
  res.writeHead(200, { 'content-type': req.url === '/' ? 'text/html' : 'text/javascript' });
  res.end(body);
});
await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
const browser = await puppeteer.launch({
  browser: key, executablePath: BROWSERS[key], headless: true, protocolTimeout: 0,
  args: key === 'chrome' && process.env.JS_FLAGS ? [`--js-flags=${process.env.JS_FLAGS}`] : []
});
try {
  const page = await browser.newPage();
  await page.goto(`http://127.0.0.1:${server.address().port}/`);
  console.log(`${key} ${await browser.version()}`);
  for (const line of await page.evaluate(() => window.results)) console.log(line);
} finally {
  await browser.close();
  server.close();
}
