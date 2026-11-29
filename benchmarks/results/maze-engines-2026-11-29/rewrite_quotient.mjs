// Rewrites every inline quotient of a program built ahead of time,
// `((a - a % b) / b + 0)`, as the division truncated,
// `(Math.trunc(a / b) + 0)`: the trial that preceded the change.
//   node rewrite_quotient.mjs <in.js> <out.js>
import fs from 'node:fs';
const [inp, out] = process.argv.slice(2);
let n = 0;
const text = fs.readFileSync(inp, 'utf8').replace(/\(\(([\w$.]+) - \1 % ([\w$.]+)\) \/ \2 \+ 0\)/g,
  (m, a, b) => { n++; return `(Math.trunc(${a} / ${b}) + 0)`; });
fs.writeFileSync(out, text);
console.log(`${n} quotients rewritten`);
