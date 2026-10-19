// Of the time a profile of `run_tier.js --no-plain` spent in the tier's hooks
// while programs ran, the share under each of the compiler's phases: a sample
// counts for each phase on its stack.
//
//   node phases.mjs <file.cpuprofile>...
import fs from 'fs';

const PHASES = ['lower-lambda', 'plan-lifting', 'generate-unit', 'twin-form', 'fast-form', 'live-in',
  'render-items', 'instantiate-generated', 'analyze'];
const inclusive = new Map(PHASES.map((p) => [p, 0]));
let total = 0;
for (const file of process.argv.slice(2)) {
  const profile = JSON.parse(fs.readFileSync(file, 'utf8'));
  const byId = new Map(profile.nodes.map((n) => [n.id, n]));
  const parent = new Map();
  for (const n of profile.nodes) for (const c of n.children ?? []) parent.set(c, n.id);
  profile.samples.forEach((id, i) => {
    const frames = [];
    for (let at = id; at !== undefined; at = parent.get(at)) frames.unshift(byId.get(at).callFrame);
    if (!frames.some((f) => f.functionName === 'runProgram')) return;
    const hook = frames.findIndex((f) => f.functionName === 'wrapper' && f.url.endsWith('run_tier.js'));
    if (hook < 0) return;
    const dt = profile.timeDeltas[i + 1] ?? 0;
    total += dt;
    const names = new Set(frames.slice(hook + 1).map((f) => f.functionName));
    for (const p of PHASES) if (names.has(p)) inclusive.set(p, inclusive.get(p) + dt);
  });
}
console.log(`in the tier's hooks ${(total / 1000).toFixed(0)} ms`);
for (const p of PHASES) console.log(`  ${p.padEnd(24)} ${(100 * inclusive.get(p) / total).toFixed(1).padStart(5)}%`);
