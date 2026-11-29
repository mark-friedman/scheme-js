// Rewrites a build's inline quotients, `(Math.trunc(a / b) + 0)`, to divide
// 32-bit integers with `(a / b) | 0` and others as before.
//   node rewrite_int32.mjs <in> <out>
import fs from 'node:fs';
const [input, output] = process.argv.slice(2);
let n = 0;
const text = fs.readFileSync(input, 'utf8').replace(/\(Math\.trunc\((\S+?) \/ (\S+?)\) \+ 0\)/g, (m, a, b) => {
  n++;
  return `((${a} | 0) === ${a} && (${b} | 0) === ${b} && ${a} !== -2147483648 ? (${a} / ${b}) | 0 : Math.trunc(${a} / ${b}) + 0)`;
});
fs.writeFileSync(output, text);
console.log(`${n} rewritten`);
