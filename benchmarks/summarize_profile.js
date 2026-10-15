/**
 * @fileoverview Self time in a profile `node --cpu-prof` wrote, over the
 * window a timed run takes: from the first sample whose stack holds a frame of
 * the given name to the last. Every sample in the window counts, not only
 * those under that frame, since compiled Scheme that suspends resumes from the
 * top of the stack, outside the frame it was called in.
 *
 * Self time is given by function and by origin: the garbage collector, each
 * file of the runtime, and, for a program built ahead of time (`repl.js
 * --build`), each library unit of the bundle and the program's own, found from
 * the `library:` lines of its table.
 *
 * Usage: node benchmarks/summarize_profile.js <file.cpuprofile> [--within name] [--top N]
 *   [--bundle program.mjs]
 *
 * For example, the canonical suite's `sjscompiler` built ahead of time:
 *   R7RS_COUNT=120 node --cpu-prof --cpu-prof-dir=prof sjscompiler.mjs
 *   node benchmarks/summarize_profile.js prof/*.cpuprofile --bundle sjscompiler.mjs
 */

import fs from 'fs';
import path from 'path';

/**
 * The line ranges of a bundle's units: each library's, by name, and the
 * program's, which follows them, up to the runtime the bundle carries after
 * its table.
 * @param {string} file - The bundle.
 * @returns {Array<{from: number, to: number, name: string}>}
 */
export function bundleUnits(file) {
  const lines = fs.readFileSync(file, 'utf8').split('\n');
  const starts = [];
  lines.forEach((line, i) => {
    const library = /^ {6}library: (\[.*\]),$/.exec(line);
    if (library) starts.push({ line: i + 1, name: `(${JSON.parse(library[1]).join(' ')})` });
    else if (/^ {6}imports: /.test(line) && starts.length > 0 && !/^ {6}library: /.test(lines[i - 1])) {
      starts.push({ line: i + 1, name: 'the program' });
    }
  });
  const runtime = lines.findIndex((line, i) => i > (starts.at(-1)?.line ?? 0) && /^\/\/ ={10,}/.test(line)) + 1;
  return starts.map((s, i) => ({
    from: s.line, to: (starts[i + 1]?.line ?? (runtime || lines.length + 1)) - 1, name: s.name
  }));
}

/**
 * A profile's self time over a timed run's window.
 * @param {Object} profile - The profile.
 * @param {RegExp} within - The name of the frame that marks the window.
 * @param {Array<{from: number, to: number, name: string}>} units - A bundle's units, if any.
 * @returns {{all: number, counted: number, byFunction: Map<string, number>, byOrigin: Map<string, number>}}
 *   Microseconds.
 */
export function summarize(profile, within, units = []) {
  const byId = new Map(profile.nodes.map((n) => [n.id, n]));
  const parent = new Map();
  for (const n of profile.nodes) for (const c of n.children ?? []) parent.set(c, n.id);
  const inside = new Map();
  const isInside = (id) => {
    if (!inside.has(id)) {
      inside.set(id, within.test(byId.get(id).callFrame.functionName) || (parent.has(id) && isInside(parent.get(id))));
    }
    return inside.get(id);
  };
  let first = -1;
  let last = -1;
  profile.samples.forEach((id, i) => {
    if (isInside(id)) {
      if (first < 0) first = i;
      last = i;
    }
  });
  const byFunction = new Map();
  const byOrigin = new Map();
  const add = (map, key, d) => map.set(key, (map.get(key) ?? 0) + d);
  let all = 0;
  let counted = 0;
  profile.samples.forEach((id, i) => {
    const d = profile.timeDeltas[i + 1] ?? 0;
    all += d;
    if (i < first || i > last) return;
    counted += d;
    const frame = byId.get(id).callFrame;
    const name = frame.functionName || '(anonymous)';
    const line = frame.lineNumber + 1;
    const file = frame.url.split('/').slice(-2).join('/');
    add(byFunction, `${name}  ${file}:${line}`, d);
    const unit = frame.url.endsWith('.mjs') ? units.find((u) => line >= u.from && line <= u.to) : null;
    const runtime = !unit && units.length > 0 && frame.url.endsWith('.mjs') && line > units.at(-1).to;
    add(byOrigin, name.startsWith('(') ? name : unit ? unit.name : runtime ? 'the runtime' : file || '(generated)', d);
  });
  return { all, counted, byFunction, byOrigin };
}

/**
 * Prints a map's largest entries, in milliseconds and as a share.
 * @param {Map<string, number>} map - Microseconds by key.
 * @param {number} total - The share's whole.
 * @param {number} top - How many.
 */
function print(map, total, top) {
  for (const [key, us] of [...map].sort((a, b) => b[1] - a[1]).slice(0, top)) {
    console.log(`${(us / 1000).toFixed(1).padStart(9)} ms ${(100 * us / total).toFixed(1).padStart(5)}%  ${key}`);
  }
}

if (process.argv[1] && path.resolve(process.argv[1]) === new URL(import.meta.url).pathname) {
  const args = process.argv.slice(2);
  const option = (name, fallback) => {
    const i = args.indexOf(name);
    return i < 0 ? fallback : args.splice(i, 2)[1];
  };
  const within = new RegExp(option('--within', 'run-r7rs-benchmark'));
  const top = Number(option('--top', '40'));
  const bundle = option('--bundle', null);
  const profile = JSON.parse(fs.readFileSync(args[0], 'utf8'));
  const { all, counted, byFunction, byOrigin } = summarize(profile, within, bundle ? bundleUnits(bundle) : []);
  console.log(`profile ${(all / 1000).toFixed(1)} ms, the window ${(counted / 1000).toFixed(1)} ms`);
  console.log('--- by origin');
  print(byOrigin, counted, 30);
  console.log('--- by function');
  print(byFunction, counted, top);
}
