// Reads a Chrome .cpuprofile and prints the functions with the most samples
// where they are the leaf, as shares of all samples, with the garbage
// collector's and the idle time's.
//   node read_cpuprofile.mjs <profile.cpuprofile> [top N]
import fs from 'node:fs';
const [file, topArg] = process.argv.slice(2);
const top = Number(topArg ?? 25);
const { nodes, samples } = JSON.parse(fs.readFileSync(file, 'utf8'));
const byId = new Map(nodes.map((n) => [n.id, n]));
const self = new Map();
for (const id of samples) {
  const f = byId.get(id).callFrame;
  const key = `${f.functionName || '(anonymous)'} (${(f.url || '').split('/').pop()}:${f.lineNumber + 1})`;
  self.set(key, (self.get(key) ?? 0) + 1);
}
const busy = samples.filter((id) => byId.get(id).callFrame.functionName !== '(idle)' && byId.get(id).callFrame.functionName !== '(program)').length;
console.log(`${samples.length} samples, ${busy} neither idle nor (program)`);
for (const [k, v] of [...self].sort((a, b) => b[1] - a[1]).slice(0, top)) {
  console.log(`  ${(100 * v / samples.length).toFixed(1).padStart(5)}%  ${k}`);
}
