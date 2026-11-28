// Reads a Gecko profile Firefox wrote at shutdown (MOZ_PROFILER_SHUTDOWN) and
// prints, for the busiest thread, where its samples' leaf frames fall by
// category (JavaScript, GC/CC, ...), the JavaScript functions with the most
// samples where they are the innermost JavaScript frame, by tier, and the
// garbage collections its markers record.
//   node read_profile.mjs <profile.json> [top N]
import fs from 'node:fs';

const [file, topArg] = process.argv.slice(2);
const top = Number(topArg ?? 25);
const profile = JSON.parse(fs.readFileSync(file, 'utf8'));

/** Every thread of the profile, child processes' included. */
function threadsOf(p, out = []) {
  for (const t of p.threads ?? []) out.push({ thread: t, meta: p.meta });
  for (const child of p.processes ?? []) threadsOf(child, out);
  return out;
}

/** A table's rows as objects keyed by its schema. */
function rows(table) {
  if (!table) return [];
  const { schema, data } = table;
  const keys = Object.entries(schema);
  return data.map((row) => Object.fromEntries(keys.map(([k, i]) => [k, row[i]])));
}

// The thread that ran the program: the one with the most samples whose
// leaf is not idle.
function busySamples(t, meta) {
  const cats = (meta?.categories ?? profile.meta.categories).map((c) => c.name);
  const frames = rows(t.frameTable), stacks = rows(t.stackTable);
  const cat = new Array(stacks.length);
  for (let i = 0; i < stacks.length; i++) {
    const own = frames[stacks[i].frame]?.category;
    cat[i] = own !== null && own !== undefined ? own : (stacks[i].prefix !== null ? cat[stacks[i].prefix] : null);
  }
  return rows(t.samples).filter((s) => s.stack !== null && s.stack !== undefined && cats[cat[s.stack]] !== 'Idle').length;
}
const all = threadsOf(profile).map(({ thread, meta }) => ({ thread, meta, n: busySamples(thread, meta) }));
all.sort((a, b) => b.n - a.n);
console.log('threads by busy samples:', all.slice(0, 4).map((t) => `${t.thread.name}(${t.thread.processType ?? ''}) ${t.n}`).join(', '));
const { thread, meta } = all[0];
const categories = (meta.categories ?? profile.meta.categories).map((c) => c.name);
const strings = thread.stringTable;
const frames = rows(thread.frameTable);
const stacks = rows(thread.stackTable);
const samples = rows(thread.samples);

// The category of a stack: its frame's, or else its prefix's.
const stackCategory = new Array(stacks.length);
for (let i = 0; i < stacks.length; i++) {
  const f = frames[stacks[i].frame];
  const own = f?.category;
  stackCategory[i] = own !== null && own !== undefined ? own : (stacks[i].prefix !== null ? stackCategory[stacks[i].prefix] : null);
}
const isJs = (f) => f && (f.relevantForJS || f.implementation !== null && f.implementation !== undefined || /\(.*:\d+(:\d+)?\)$/.test(strings[f.location] ?? ''));

const byCategory = new Map();
const byJs = new Map();
const byLeaf = new Map();
let counted = 0;
for (const s of samples) {
  if (s.stack === null || s.stack === undefined) continue;
  counted++;
  const cat = categories[stackCategory[s.stack]] ?? 'none';
  byCategory.set(cat, (byCategory.get(cat) ?? 0) + 1);
  const leaf = strings[frames[stacks[s.stack].frame].location];
  byLeaf.set(`${cat}: ${leaf}`, (byLeaf.get(`${cat}: ${leaf}`) ?? 0) + 1);
  // The innermost JavaScript frame, and the tier it ran in.
  for (let st = s.stack; st !== null && st !== undefined; st = stacks[st].prefix) {
    const f = frames[stacks[st].frame];
    const loc = strings[f.location] ?? '';
    if (f.implementation !== null && f.implementation !== undefined || /^\S.*\(.+:\d+:\d+\)$/.test(loc)) {
      const impl = f.implementation !== null && f.implementation !== undefined ? strings[f.implementation] ?? f.implementation : 'interp';
      const key = `${loc.replace(/\(.*\/([^/]+)\)$/, '($1)')} [${impl}]`;
      byJs.set(key, (byJs.get(key) ?? 0) + 1);
      break;
    }
  }
}
const pct = (n) => `${(100 * n / counted).toFixed(1)}%`;
console.log(`thread ${thread.name} (${thread.processType}), ${counted} samples`);
console.log('\nleaf category:');
for (const [k, v] of [...byCategory].sort((a, b) => b[1] - a[1])) console.log(`  ${pct(v).padStart(6)}  ${k}`);
console.log('\ninnermost JavaScript frame:');
for (const [k, v] of [...byJs].sort((a, b) => b[1] - a[1]).slice(0, top)) console.log(`  ${pct(v).padStart(6)}  ${k}`);
console.log('\nleaf frames:');
for (const [k, v] of [...byLeaf].sort((a, b) => b[1] - a[1]).slice(0, top)) console.log(`  ${pct(v).padStart(6)}  ${k.slice(0, 140)}`);

// Garbage collections, from the markers.
const markers = rows(thread.markers);
const gc = new Map();
for (const m of markers) {
  const name = strings[m.name];
  if (!/GC|CC/.test(name)) continue;
  const d = m.endTime !== null && m.startTime !== null ? m.endTime - m.startTime : 0;
  const e = gc.get(name) ?? { n: 0, ms: 0 };
  e.n++; e.ms += d;
  gc.set(name, e);
}
console.log('\ngc markers:');
for (const [k, v] of [...gc].sort((a, b) => b[1].ms - a[1].ms)) console.log(`  ${k}: ${v.n}, ${v.ms.toFixed(1)} ms`);
const first = samples.find((s) => s.stack !== null)?.time, last = samples.at(-1)?.time;
console.log(`\nsampled span ${((last - first) / 1000).toFixed(2)} s`);
