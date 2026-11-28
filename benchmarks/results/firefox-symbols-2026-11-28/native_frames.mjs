// Names the native frames of a Gecko profile Firefox wrote at shutdown
// (MOZ_PROFILER_SHUTDOWN), from Mozilla's Breakpad symbol file for its XUL, and
// prints, for the profile's busiest thread:
//   - its samples by leaf, native frames named, JavaScript frames by tier;
//   - native functions by the samples they are anywhere on the stack of;
//   - for the JavaScript functions with the most samples as innermost
//     JavaScript frame, what native code, if any, is running above them.
// The symbol file is the one for the very build profiled, fetched from
// symbols.mozilla.org by the debug ID the profile's `libs` give XUL.
//   node native_frames.mjs <profile.json> <XUL.sym.gz> [top N]
import fs from 'node:fs';
import zlib from 'node:zlib';
import readline from 'node:readline';

const [profileFile, symFile, topArg] = process.argv.slice(2);
const top = Number(topArg ?? 25);
const profile = JSON.parse(fs.readFileSync(profileFile, 'utf8'));

/** A table's rows as objects keyed by its schema. */
function rows(table) {
  const keys = Object.entries(table.schema);
  return table.data.map((row) => Object.fromEntries(keys.map(([k, i]) => [k, row[i]])));
}

// Every thread, with the libraries of its process.
const threads = [];
(function walk(p) {
  for (const t of p.threads ?? []) threads.push({ thread: t, libs: p.libs ?? [], meta: p.meta });
  for (const c of p.processes ?? []) walk(c);
})(profile);

/** A thread's samples whose stack's category, its frame's or else its prefix's, is not Idle. */
function busy(t, meta) {
  const cats = (meta?.categories ?? profile.meta.categories).map((c) => c.name);
  const fr = rows(t.frameTable), st = rows(t.stackTable);
  const cat = new Array(st.length);
  for (let i = 0; i < st.length; i++) {
    const own = fr[st[i].frame]?.category;
    cat[i] = own !== null && own !== undefined ? own : (st[i].prefix !== null ? cat[st[i].prefix] : null);
  }
  return rows(t.samples).filter((s) => s.stack !== null && s.stack !== undefined && cats[cat[s.stack]] !== 'Idle');
}
// The thread that ran the program: the one with the most samples not idle,
// and of its samples, those.
for (const t of threads) t.busy = busy(t.thread, t.meta);
threads.sort((a, b) => b.busy.length - a.busy.length);
const { thread, libs, meta } = threads[0];
const strings = thread.stringTable;
const frames = rows(thread.frameTable);
const stacks = rows(thread.stackTable);
const samples = threads[0].busy;
const xul = libs.find((l) => l.debugName === 'XUL');

// A frame's address, its library and its offset in it, if it is native.
const native = frames.map((f) => {
  const loc = strings[f.location] ?? '';
  if (!/^0x[0-9a-f]+$/i.test(loc)) return null;
  const address = parseInt(loc, 16);
  const lib = libs.find((l) => address >= l.start && address < l.end);
  return lib ? { lib: lib.debugName, rva: address - lib.start + (lib.offset ?? 0) } : { lib: '?', rva: address };
});

// The offsets in XUL to name, sorted, so that a function's range finds those
// inside it by binary search.
const wanted = [...new Set(native.filter((n) => n && n.lib === 'XUL').map((n) => n.rva))].sort((a, b) => a - b);
const named = new Map();

/** The index of the first wanted offset at or above `a`. */
function lowerBound(a) {
  let lo = 0, hi = wanted.length;
  while (lo < hi) { const mid = (lo + hi) >> 1; if (wanted[mid] < a) lo = mid + 1; else hi = mid; }
  return lo;
}

// Read the symbol file once: FUNC records name the offsets inside them,
// their INLINE records the function inlined at each, deepest first; PUBLIC
// records name what no FUNC covers.
const origins = new Map();
const publics = [];
let current = null;
const lines = readline.createInterface({ input: fs.createReadStream(symFile).pipe(zlib.createGunzip()), crlfDelay: Infinity });
for await (const line of lines) {
  if (line.startsWith('FUNC ')) {
    const parts = line.split(' ');
    const m = parts[1] === 'm' ? 1 : 0;
    const address = parseInt(parts[1 + m], 16), size = parseInt(parts[2 + m], 16);
    const name = parts.slice(4 + m).join(' ');
    const inside = [];
    for (let i = lowerBound(address); i < wanted.length && wanted[i] < address + size; i++) inside.push(wanted[i]);
    current = inside.length ? { name, inside, inlined: new Map() } : null;
    for (const a of inside) named.set(a, { name, inlined: [] });
  } else if (line.startsWith('INLINE_ORIGIN ')) {
    const sp = line.indexOf(' ', 14);
    origins.set(line.slice(14, sp), line.slice(sp + 1));
  } else if (line.startsWith('INLINE ')) {
    if (!current) continue;
    const parts = line.split(' ');
    const depth = Number(parts[1]), origin = parts[4];
    for (let i = 5; i + 1 < parts.length; i += 2) {
      const a = parseInt(parts[i], 16), size = parseInt(parts[i + 1], 16);
      for (const w of current.inside) if (w >= a && w < a + size) named.get(w).inlined[depth] = origin;
    }
  } else if (line.startsWith('PUBLIC ')) {
    const parts = line.split(' ');
    const m = parts[1] === 'm' ? 1 : 0;
    publics.push([parseInt(parts[1 + m], 16), parts.slice(3 + m).join(' ')]);
  } else if (line.startsWith('FILE ') || line.startsWith('STACK ')) {
    current = null;
  }
}
publics.sort((a, b) => a[0] - b[0]);

/** The name of an offset in XUL: its function, and what is inlined there, outermost first. */
function xulName(rva) {
  const n = named.get(rva);
  if (n) {
    const inl = n.inlined.filter((o) => o !== undefined).map((o) => origins.get(o) ?? o);
    return inl.length ? `${n.name} > ${inl.join(' > ')}` : n.name;
  }
  let lo = 0, hi = publics.length;
  while (lo < hi) { const mid = (lo + hi) >> 1; if (publics[mid][0] <= rva) lo = mid + 1; else hi = mid; }
  return lo ? `${publics[lo - 1][1]} (public)` : `XUL+0x${rva.toString(16)}`;
}

/** A short name for a frame. */
function frameName(i, inline = true) {
  const f = frames[i], n = native[i];
  if (n) {
    if (n.lib !== 'XUL') return `${n.lib}+0x${n.rva.toString(16)}`;
    const full = xulName(n.rva);
    return inline ? full : full.split(' > ')[0];
  }
  const loc = (strings[f.location] ?? '').replace(/\(.*\/([^/]+)\)$/, '($1)');
  const impl = f.implementation !== null && f.implementation !== undefined ? strings[f.implementation] ?? f.implementation : null;
  return impl ? `${loc} [${impl}]` : loc;
}
const isJs = (i) => {
  const f = frames[i];
  return f.implementation !== null && f.implementation !== undefined || /^\S.*\(.+:\d+:\d+\)$/.test(strings[f.location] ?? '');
};

const count = (map, key) => map.set(key, (map.get(key) ?? 0) + 1);
const show = (title, map, total) => {
  console.log(`\n${title}`);
  for (const [k, v] of [...map].sort((a, b) => b[1] - a[1]).slice(0, top)) {
    console.log(`  ${String(v).padStart(6)} ${(100 * v / total).toFixed(1).padStart(5)}%  ${k}`);
  }
};

const byLeaf = new Map(), byNativeAnywhere = new Map(), byJs = new Map(), aboveJs = new Map();
for (const s of samples) {
  const leafFrame = stacks[s.stack].frame;
  count(byLeaf, `${native[leafFrame] ? 'native' : isJs(leafFrame) ? 'js' : 'label'}: ${frameName(leafFrame)}`);
  const seen = new Set();
  let js = null, nativeLeaf = native[leafFrame] ? frameName(leafFrame) : null;
  for (let st = s.stack; st !== null && st !== undefined; st = stacks[st].prefix) {
    const fi = stacks[st].frame;
    if (native[fi]) {
      const name = frameName(fi, false);
      if (!seen.has(name)) { seen.add(name); count(byNativeAnywhere, name); }
    } else if (js === null && isJs(fi)) {
      js = frameName(fi);
    }
  }
  if (js !== null) {
    count(byJs, js);
    if (!aboveJs.has(js)) aboveJs.set(js, new Map());
    count(aboveJs.get(js), nativeLeaf ?? '(the JavaScript itself)');
  }
}

console.log(`thread ${thread.name} (${thread.processType ?? ''}), ${samples.length} samples; XUL ${xul ? xul.breakpadId : 'not loaded'}, ${wanted.length} offsets in it, ${named.size} in a function`);
show('leaf frames', byLeaf, samples.length);
show('native functions, by samples anywhere on the stack', byNativeAnywhere, samples.length);
const jsTop = [...byJs].sort((a, b) => b[1] - a[1]).slice(0, Math.min(top, 12));
for (const [js, n] of jsTop) show(`innermost JavaScript ${js}: ${n} samples; running above it`, aboveJs.get(js), n);
