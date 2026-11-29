// Makes the hand-edited variants of `array1` built ahead of time that task
// 162 timed, from a build with `vector-set!` inline and one with it the
// runtime's helper:
//
//   xinline    the inline build with `create-y`'s writes the helper's again;
//   yinline    the inline build with `create-x`'s writes the helper's again;
//   stmt       the inline build with the two loops' writes as `if` statements;
//   Hunboxed,  each build with `create-x`'s vector a plain variable rather
//   Wunboxed   than held in a box;
//   Hobj,      each build with `create-x`'s box an object, `{v: ...}`, rather
//   Wobj       than an array.
//
//   node variants.mjs <helper build> <inline build> <out dir>
//
// The lines it edits are found by their text, in `create-x`'s and
// `create-y`'s code: the writes in both forms of each procedure; the
// statements in the loops on small integers alone, which are what runs; the
// box in the fast form.
import fs from 'node:fs';
import path from 'node:path';

const [helperBuild, inlineBuild, out] = process.argv.slice(2);
fs.mkdirSync(out, { recursive: true });
const I = '[\\w$]+';
const store = new RegExp(`Array\\.isArray\\((${I})\\) && Number\\.isInteger\\((${I})\\) && \\2 >= 0 && \\2 < \\1\\.length \\? \\(\\(\\1\\[\\2\\] = (${I}), null\\)\\) : (R\\.callBinding\\([^;]*\\]\\))`);

/**
 * The line numbers of a procedure's code, from its fast form's first line to
 * the start of its resumable form, or with `whole` to the next procedure.
 * @param {string[]} lines - The build's lines.
 * @param {string} name - The procedure.
 * @param {boolean} whole - Whether to take its resumable form too.
 * @returns {number[]} Zero-based line numbers.
 */
function procedureLines(lines, name, whole) {
  const start = lines.findIndex((l) => l.includes(`const $proc = { "${name}": function`));
  const end = lines.findIndex((l, i) => i > start
    && (whole ? l.includes('{procedure: "') : l.includes(`const $proc$r = { "${name}": function`)));
  return Array.from({ length: end - start }, (_, i) => start + i);
}

/**
 * Writes a variant of a build, each line of the procedures named rewritten.
 * @param {string} build - The build's file.
 * @param {string} name - The variant's name.
 * @param {string[]} procedures - The procedures whose lines to rewrite.
 * @param {function(string): string} rewrite - The rewriting of a line.
 * @param {boolean} [whole] - Whether to rewrite its resumable form too.
 */
function variant(build, name, procedures, rewrite, whole = false) {
  const lines = fs.readFileSync(build, 'utf8').split('\n');
  let changed = 0;
  for (const p of procedures) {
    for (const i of procedureLines(lines, p, whole)) {
      const line = rewrite(lines[i]);
      if (line !== lines[i]) { lines[i] = line; changed++; }
    }
  }
  fs.writeFileSync(path.join(out, `${name}.mjs`), lines.join('\n'));
  console.log(name, changed, 'lines');
}

const helperize = (l) => l.replace(store, (m, v, i, x) => `R.vectorSet(${v}, ${i}, ${x})`);
const statement = (l) => {
  if (!l.includes('i_small')) return l;
  const ws = l.match(/^\s*/)[0];
  const m = l.trim().match(new RegExp(`^${store.source};$`));
  if (!m) return l;
  const [, v, i, x, call] = m;
  return `${ws}if (Array.isArray(${v}) && Number.isInteger(${i}) && ${i} >= 0 && ${i} < ${v}.length) { ${v}[${i}] = ${x}; } else { ${call}; }`;
};
const unboxed = (l) => l.includes('({ result') || l.includes('$proc$r') ? l
  : l.replace('result = [undefined];', 'result = undefined;').replace('result[0] = $t2;', 'result = $t2;').replace(/result\[0\]/g, 'result');
const objectBox = (l) => l.includes('({ result') ? l
  : l.replace('result = [undefined];', 'result = {v: undefined};').replace(/result\[0\]/g, 'result.v');

// The helper's variants need `R.vectorSet`, which the inline build's runtime
// no longer has after task 162, so these are made from builds of the tree
// before it, where the helper exists and the inline build was a scratch copy.
variant(inlineBuild, 'xinline', ['create-y'], helperize, true);
variant(inlineBuild, 'yinline', ['create-x'], helperize, true);
variant(inlineBuild, 'stmt', ['create-x', 'create-y'], statement);
variant(helperBuild, 'Hunboxed', ['create-x'], unboxed);
variant(inlineBuild, 'Wunboxed', ['create-x'], unboxed);
variant(helperBuild, 'Hobj', ['create-x'], objectBox);
variant(inlineBuild, 'Wobj', ['create-x'], objectBox);
