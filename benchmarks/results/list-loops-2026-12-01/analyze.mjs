// Prints, from run.sh's records: for each program and column, each run's
// median time an iteration and A's time over B's in each pass (above 1, B
// faster), and the cells that failed; then micro.scm's and expand.scm's
// lines, each run's, with A over B.
//   node analyze.mjs <run dir>
import fs from 'fs';
import path from 'path';

const dir = process.argv[2] ?? 'run';
const runs = ['A-1', 'B-1', 'B-2', 'A-2'];

/** Each cell of a records file: `program column` to its median seconds or its error. */
function cells(file) {
  const out = new Map();
  if (!fs.existsSync(file)) return out;
  for (const line of fs.readFileSync(file, 'utf8').split('\n')) {
    if (!line.startsWith('{"type":"cell"')) continue;
    const c = JSON.parse(line);
    const samples = [...c.samples].sort((a, b) => a - b);
    const median = samples.length ? samples[Math.floor(samples.length / 2)] : null;
    out.set(`${c.program} ${c.column}`, c.error ? { error: c.error } : { median });
  }
  return out;
}

const fmt = (s) => (s === null || s === undefined ? '--' : s < 0.01 ? (s * 1000).toFixed(4) : (s * 1000).toFixed(2));
const byRun = Object.fromEntries(runs.map((r) => [r, cells(path.join(dir, `v8-${r}.jsonl`))]));
const keys = [...new Set(runs.flatMap((r) => [...byRun[r].keys()]))].sort();
console.log('| program | column | A-1 | B-1 | B-2 | A-2 | A/B first | A/B second |');
console.log('|---|---|---|---|---|---|---|---|');
for (const key of keys) {
  const [program, column] = key.split(' ');
  const v = runs.map((r) => byRun[r].get(key));
  const shown = v.map((c) => (c === undefined ? '' : c.error ? 'failed' : fmt(c.median)));
  const ratio = (a, b) => (a?.median && b?.median ? (a.median / b.median).toFixed(3) : '--');
  console.log(`| ${program} | ${column} | ${shown.join(' | ')} | ${ratio(v[0], v[1])} | ${ratio(v[3], v[2])} |`);
}

// micro.scm and expand.scm: `name: value unit` lines.
for (const kind of ['micro', 'expand']) {
  const lines = Object.fromEntries(runs.map((r) => {
    const file = path.join(dir, `${kind}-${r}.txt`);
    const values = new Map();
    if (fs.existsSync(file)) {
      for (const line of fs.readFileSync(file, 'utf8').split('\n')) {
        const m = /^(.*): ([0-9.]+) (ns an element|ms)$/.exec(line);
        if (m) values.set(m[1], Number(m[2]));
      }
    }
    return [r, values];
  }));
  const names = [...new Set(runs.flatMap((r) => [...lines[r].keys()]))];
  if (names.length === 0) continue;
  console.log(`\n${kind}.scm\n`);
  console.log('| what | A-1 | B-1 | B-2 | A-2 | A/B first | A/B second |');
  console.log('|---|---|---|---|---|---|---|');
  for (const name of names) {
    const v = runs.map((r) => lines[r].get(name));
    const ratio = (a, b) => (a && b ? (a / b).toFixed(2) : '--');
    console.log(`| ${name} | ${v.map((x) => x ?? '').join(' | ')} | ${ratio(v[0], v[1])} | ${ratio(v[3], v[2])} |`);
  }
}
