// Sets a Firefox (Gecko) profile and a Chrome .cpuprofile of the same program
// side by side, line by line: each line's estimated seconds in each, from its
// share of the run's samples where it is the innermost line of the program's
// file, times the run's time; sorted by Firefox's excess, with the text of the
// line.
//   node compare_lines.mjs <program.js> <ff profile> <ff seconds> <chrome profile> <chrome seconds> [top]
import fs from 'node:fs';
import path from 'node:path';
const [program, ffFile, ffSecs, crFile, crSecs, topArg] = process.argv.slice(2);
const top = Number(topArg ?? 40);
const base = path.basename(program);
const source = fs.readFileSync(program, 'utf8').split('\n');

function rows(table) {
  const keys = Object.entries(table.schema);
  return table.data.map((row) => Object.fromEntries(keys.map(([k, i]) => [k, row[i]])));
}

// Firefox: the thread with the most samples in the program's file.
const ff = JSON.parse(fs.readFileSync(ffFile, 'utf8'));
const threads = [];
(function walk(p) { for (const t of p.threads ?? []) threads.push(t); for (const c of p.processes ?? []) walk(c); })(ff);
let best = null;
for (const t of threads) {
  const S = t.stringTable, frames = rows(t.frameTable), stacks = rows(t.stackTable), samples = rows(t.samples);
  const lineOf = (st) => {
    for (; st !== null && st !== undefined; st = stacks[st].prefix) {
      const f = frames[stacks[st].frame];
      if ((S[f.location] ?? '').includes(base) && f.line !== null) return f.line;
    }
    return null;
  };
  const counts = new Map();
  let total = 0;
  for (const s of samples) {
    if (s.stack === null || s.stack === undefined) continue;
    total++;
    const line = lineOf(s.stack);
    if (line !== null) counts.set(line, (counts.get(line) ?? 0) + 1);
  }
  const inFile = [...counts.values()].reduce((a, b) => a + b, 0);
  if (!best || inFile > best.inFile) best = { counts, total: inFile, inFile };
}
const ffLine = new Map([...best.counts].map(([l, n]) => [l, n / best.total * Number(ffSecs)]));

// Chrome: positionTicks of the nodes in the program's file.
const cr = JSON.parse(fs.readFileSync(crFile, 'utf8'));
const crCounts = new Map();
let crTotal = 0;
for (const n of cr.nodes) {
  if (!(n.callFrame.url ?? '').includes(base)) continue;
  for (const { line, ticks } of n.positionTicks ?? []) {
    crCounts.set(line, (crCounts.get(line) ?? 0) + ticks);
    crTotal += ticks;
  }
}
const crLine = new Map([...crCounts].map(([l, n]) => [l, n / crTotal * Number(crSecs)]));

const lines = new Set([...ffLine.keys(), ...crLine.keys()]);
const table = [...lines].map((l) => ({ l, f: ffLine.get(l) ?? 0, c: crLine.get(l) ?? 0 }))
  .sort((a, b) => (b.f - b.c) - (a.f - a.c));
console.log(`line    firefox  chrome  excess  text`);
for (const { l, f, c } of table.slice(0, top)) {
  console.log(`${String(l).padStart(6)}  ${f.toFixed(3)}  ${c.toFixed(3)}  ${(f - c).toFixed(3)}  ${(source[l - 1] ?? '').trim().slice(0, 110)}`);
}
const sum = (m) => [...m.values()].reduce((a, b) => a + b, 0);
console.log(`in the file: firefox ${sum(ffLine).toFixed(2)} s, chrome ${sum(crLine).toFixed(2)} s`);
