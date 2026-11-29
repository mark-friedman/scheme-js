// Rewrites (+ a b c ...), (* ...) and (- ...) of more than two operands as
// nested two-operand calls folded from the left, in Scheme source text.
//   node nest_arith.mjs <in.scm> <out.scm>
import fs from 'node:fs';
const [inp, out] = process.argv.slice(2);
const src = fs.readFileSync(inp, 'utf8');
let i = 0;
// Reads one datum's text from i, returning [start, end].
function skipAtmosphere() {
  for (;;) {
    if (/\s/.test(src[i])) { i++; continue; }
    if (src[i] === ';') { while (i < src.length && src[i] !== '\n') i++; continue; }
    if (src.startsWith('#|', i)) { i = src.indexOf('|#', i) + 2; continue; }
    break;
  }
}
function datumEnd(j) {
  const c = src[j];
  if (c === '(' || c === '[') { let k = j + 1; for (;;) { i = k; skipAtmosphere(); k = i; if (src[k] === ')' || src[k] === ']') return k + 1; k = datumEnd(k); } }
  if (c === '"') { let k = j + 1; while (src[k] !== '"') { if (src[k] === '\\') k++; k++; } return k + 1; }
  if (c === "'" || c === '`' || c === ',') return datumEnd(src[j + 1] === '@' ? j + 2 : j + 1);
  if (c === '#' && src[j + 1] === '(') return datumEnd(j + 1);
  if (c === '#' && src[j + 1] === '\\') { let k = j + 3; while (k < src.length && !/[\s()]/.test(src[k])) k++; return k; }
  let k = j; while (k < src.length && !/[\s()\[\]";]/.test(src[k])) k++; return k;
}
// Transforms the datum text from j to end.
function transform(j, end) {
  if (src[j] !== '(') return src.slice(j, end);
  const parts = []; let k = j + 1;
  for (;;) { i = k; skipAtmosphere(); k = i; if (src[k] === ')') break; const e = datumEnd(k); parts.push([k, e]); k = e; }
  if (src[j + 1] === "'" ) return src.slice(j, end);
  const head = parts.length ? src.slice(parts[0][0], parts[0][1]) : '';
  if (head === 'quote') return src.slice(j, end);
  const texts = parts.map(([a, b]) => transform(a, b));
  if (['+', '*', '-'].includes(head) && texts.length > 3) {
    let acc = `(${head} ${texts[1]} ${texts[2]})`;
    for (const t of texts.slice(3)) acc = `(${head} ${acc} ${t})`;
    count++;
    return acc;
  }
  return '(' + texts.join(' ') + ')';
}
let count = 0, result = '', pos = 0;
for (;;) {
  i = pos; skipAtmosphere();
  result += src.slice(pos, i);
  if (i >= src.length) break;
  const start = i;
  const e = datumEnd(start);
  result += src[start] === "'" ? src.slice(start, e) : transform(start, e);
  pos = e;
}
fs.writeFileSync(out, result);
console.error(`rewrote ${count}`);
