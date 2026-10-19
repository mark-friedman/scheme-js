// Where a run's time goes, from a profile of `run_tier.js --no-plain`: of the
// samples taken while a program ran (a frame named `runProgram` on the stack),
// the share in the evaluator, in compiled code, in the tier's own work, and so
// on, by the innermost frame, but for two kinds of work told by the stack:
// what the tier's hooks do (`wrapper`, in run_tier.js) is the tier's, and the
// expander's work on a form (under `analyze`) is expanding.
//
//   node classify.mjs <file.cpuprofile>...
import fs from 'fs';

const EVALUATOR = /src\/core\/interpreter\/(interpreter|ast_nodes|frames|environment|stepables|stepables_base|winders|frame_registry|context)\.js$/;
const category = (frames) => {
  if (frames.some((f) => f.functionName === 'wrapper' && f.url.endsWith('run_tier.js'))) return 'the tier: deciding and compiling';
  if (frames.some((f) => f.functionName === 'analyze' && f.url.endsWith('expand.js'))) return 'expanding forms';
  const leaf = frames[frames.length - 1];
  if (leaf.functionName === '(garbage collector)') return 'garbage collection';
  if (EVALUATOR.test(leaf.url)) return 'the evaluator';
  // The tier's code is named by the program's source (`scheme:///program/...`);
  // code a top-level form or a closure compiled over itself made has none.
  if (leaf.url.startsWith('scheme:') || (leaf.url === '' && !leaf.functionName.startsWith('(')))
    return 'compiled code: the program\'s';
  if (leaf.url.endsWith('compiled_libraries.js')) return 'compiled code: the libraries\'';
  if (/src\/(core|extras)\/primitives\//.test(leaf.url)) return 'primitives';
  if (/src\/compiler\/runtime\.js$|src\/core\/interpreter\/(unwind|values)\.js$/.test(leaf.url)) return 'the runtime';
  if (/src\/core\/interpreter\//.test(leaf.url)) return 'the interpreter\'s other modules';
  return 'other';
};

const totals = new Map();
let all = 0;
for (const file of process.argv.slice(2)) {
  const profile = JSON.parse(fs.readFileSync(file, 'utf8'));
  const byId = new Map(profile.nodes.map((n) => [n.id, n]));
  const parent = new Map();
  for (const n of profile.nodes) for (const c of n.children ?? []) parent.set(c, n.id);
  const stackOf = new Map();
  const stack = (id) => {
    if (stackOf.has(id)) return stackOf.get(id);
    const frames = [];
    for (let at = id; at !== undefined; at = parent.get(at)) frames.unshift(byId.get(at).callFrame);
    stackOf.set(id, frames);
    return frames;
  };
  profile.samples.forEach((id, i) => {
    const frames = stack(id);
    if (!frames.some((f) => f.functionName === 'runProgram')) return;
    const dt = profile.timeDeltas[i + 1] ?? 0;
    const c = category(frames);
    totals.set(c, (totals.get(c) ?? 0) + dt);
    all += dt;
  });
}
for (const [c, us] of [...totals].sort((a, b) => b[1] - a[1])) {
  console.log(`${c.padEnd(36)} ${(us / 1000).toFixed(0).padStart(7)} ms  ${(100 * us / all).toFixed(1).padStart(5)}%`);
}
console.log(`${'in all'.padEnd(36)} ${(all / 1000).toFixed(0).padStart(7)} ms`);
