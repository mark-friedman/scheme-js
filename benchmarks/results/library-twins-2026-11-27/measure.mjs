// Task 41's large lever, measured: what the shipped libraries' resumable
// forms are of their prebuilt table and of the page's bundle, and what a
// table without them would save of size and of the time to load it.
//
//   node measure.mjs <copy of the repository> [runs]
//
// A resumable form is a function `const $X$r = { "name": function ($pc, $f,
// $r) { ... } }["name"];` (`twin-form` in src/compiler/emit.scm); each is cut
// to a stub of the same shape, which is what a table whose resumable forms
// were made when first needed would hold in their place (`late-stub`), save
// what it would need to make them. The cut table is written beside the real
// one in the copy, so that its imports resolve, and removed afterwards. Load
// time is the median, over `runs` fresh processes taken in turn, of importing the module.
import fs from 'node:fs';
import path from 'node:path';
import zlib from 'node:zlib';
import { spawnSync } from 'node:child_process';

const [root, runsArg] = process.argv.slice(2);
const RUNS = Number(runsArg ?? 15);

/**
 * The resumable forms of a generated text, as [start, end) offsets.
 * @param {string} text - The text.
 * @returns {Array<[number, number]>}
 */
function twins(text) {
  const spans = [];
  const start = /const \$[A-Za-z0-9_$]*\$r = \{ ("(?:[^"\\]|\\.)*"): function \(\$pc, \$f, \$r\) \{/g;
  let m;
  while ((m = start.exec(text)) !== null) {
    const close = `} }[${m[1]}];`;
    const end = text.indexOf(close, m.index);
    if (end < 0) continue;
    spans.push([m.index, end + close.length]);
    start.lastIndex = end + close.length;
  }
  return spans;
}

/**
 * The text with each resumable form cut to a stub.
 * @param {string} text - The text.
 * @param {Array<[number, number]>} spans - Its resumable forms.
 * @returns {string}
 */
function cut(text, spans) {
  let out = '';
  let at = 0;
  for (const [s, e] of spans) {
    const head = text.slice(s, text.indexOf('{', text.indexOf('function', s)) + 1);
    const name = text.slice(text.indexOf('{ "', s) + 2, text.indexOf('": function', s) + 1);
    out += text.slice(at, s) + head + ' return R.lateTwin(); } }[' + name + '];';
    at = e;
  }
  return out + text.slice(at);
}

const gz = (s) => zlib.gzipSync(s, { level: 9 }).length;
const kb = (n) => `${(n / 1024).toFixed(0)} KB`;

/**
 * Milliseconds to import a module in a fresh process.
 * @param {string} file - The module.
 * @returns {number}
 */
function importOnce(file) {
  const r = spawnSync(process.execPath, ['--input-type=module', '-e',
    `const t = performance.now(); await import(${JSON.stringify(file)}); console.log(performance.now() - t);`],
  { encoding: 'utf8', env: { ...process.env, NODE_COMPILE_CACHE: '' } });
  return Number(r.stdout.trim());
}

/**
 * The median milliseconds to import each of two modules, imported in turn
 * in fresh processes, so that whatever else the machine does falls on both.
 * @param {string} a - The first module.
 * @param {string} b - The second.
 * @returns {Array<number>}
 */
function importMsInTurn(a, b) {
  const times = [[], []];
  for (let i = 0; i < RUNS; i++) {
    times[0].push(importOnce(a));
    times[1].push(importOnce(b));
  }
  return times.map((t) => t.sort((x, y) => x - y)[Math.floor(t.length / 2)]);
}

for (const rel of ['src/packaging/compiled_libraries.js', 'dist/scheme.js']) {
  const file = path.join(root, rel);
  if (!fs.existsSync(file)) { console.log(`${rel}: absent`); continue; }
  const text = fs.readFileSync(file, 'utf8');
  const spans = twins(text);
  const twinBytes = spans.reduce((n, [s, e]) => n + (e - s), 0);
  const stripped = cut(text, spans);
  console.log(`\n${rel}`);
  console.log(`  resumable forms: ${spans.length}, ${kb(twinBytes)} of ${kb(text.length)} (${(100 * twinBytes / text.length).toFixed(1)}%)`);
  console.log(`  as is:   ${kb(text.length)}, gzipped ${kb(gz(text))}`);
  console.log(`  without: ${kb(stripped.length)}, gzipped ${kb(gz(stripped))}`);
  if (rel.startsWith('src/')) {
    const variant = file.replace(/\.js$/, '.nolate.js');
    fs.writeFileSync(variant, stripped);
    try {
      const [asIs, without] = importMsInTurn(file, variant);
      console.log(`  import, median of ${RUNS} fresh processes: as is ${asIs.toFixed(1)} ms, without ${without.toFixed(1)} ms`);
    } finally {
      fs.unlinkSync(variant);
    }
  }
}
