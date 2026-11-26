/**
 * Task 141's ceiling: a program built ahead of time with the named loops of
 * its procedures' fast forms rewritten so that no call is left in them, each
 * test of an inline expansion leaving the loop when it fails rather than
 * calling the slow path, as `sum-loop-2026-10-18/` found makes TurboFan keep
 * the loop's variables untagged. A constant in the slow path's place does not
 * (0.53-0.71 s there against 0.26).
 *
 * Usage: node ceiling.mjs [--int32] [--vector-calls] BUILT.mjs OUT.mjs PROCEDURE:LABEL...
 *
 * With `--vector-calls`, the calls of the vector helpers are left as they are.
 *
 * With `--int32`, a test that is two tests joined by `||` -- an arithmetic
 * expansion's, the operands' being small integers or their being numbers whose
 * result is exact where it should be -- keeps only the first, so that V8 can
 * hold the loop's integers untagged; a loop leaving on the second would go on
 * in today's general form.
 *
 * For each procedure, in its fast form, the loop whose label is LABEL
 * (`$loop1`, `$doubles1`): a statement `X = (TEST ? FAST : SLOW(...));`,
 * SLOW being the unit's alias of a runtime operation (`$add = R.add` and the
 * rest) or `R.callBinding`, becomes `if (TEST) { X = FAST; } else break
 * $fail;`, a chain `A ? x : B ? y : SLOW(...)` likewise; and a call of the
 * vector helpers, `$vectorRef`/`$vectorSet`, becomes their test and the access.
 * Leaving by `break $fail` reaches a `throw`: unsound, so a ceiling only for a
 * program that never takes a slow path, which the benchmark's check of its
 * answer says. Prints, for each loop, how many statements it rewrote and how
 * many calls of the slow paths are left in it.
 */
import fs from 'node:fs';

const args = process.argv.slice(2);
const int32 = args.includes('--int32');
const vectorCalls = args.includes('--vector-calls');
const [built, out, ...targets] = args.filter((a) => !a.startsWith('--'));
const lines = fs.readFileSync(built, 'utf8').split('\n');
const OPERATIONS = ['add', 'sub', 'mul', 'lt', 'gt', 'le', 'ge', 'numEq', 'div', 'quotient', 'remainder', 'modulo'];

/**
 * The index of the top-level occurrence of `ch` in `text` at or after
 * `from`, skipping brackets and quoted strings, or -1.
 * @param {string} text - The expression.
 * @param {string} ch - `?` or `:`.
 * @param {number} [from] - Where to start.
 * @returns {number}
 */
function topLevel(text, ch, from = 0) {
  let depth = 0;
  let ternaries = 0;
  for (let i = from; i < text.length; i++) {
    const c = text[i];
    if (c === "'" || c === '"' || c === '`') {
      for (i++; text[i] !== c; i++) if (text[i] === '\\') i++;
    } else if ('([{'.includes(c)) depth++;
    else if (')]}'.includes(c)) depth--;
    else if (depth === 0 && c === '?' && text[i + 1] !== '?' && text[i - 1] !== '?' && text[i + 1] !== '.') {
      if (ch === '?') return i;
      ternaries++;
    } else if (depth === 0 && c === ':') {
      if (ch === ':' && ternaries === 0) return i;
      ternaries--;
    }
  }
  return -1;
}

/**
 * The first of the tests a test joins by a top-level `||`, or the test.
 * @param {string} test - The test.
 * @returns {string}
 */
function firstDisjunct(test) {
  const t = unwrap(test);
  let depth = 0;
  for (let i = 0; i < t.length - 1; i++) {
    const c = t[i];
    if (c === "'" || c === '"' || c === '`') {
      for (i++; t[i] !== c; i++) if (t[i] === '\\') i++;
    } else if ('([{'.includes(c)) depth++;
    else if (')]}'.includes(c)) depth--;
    else if (depth === 0 && c === '|' && t[i + 1] === '|') return t.slice(0, i).trim();
  }
  return t;
}

/**
 * `text` without the parentheses around the whole of it, if it has them.
 * @param {string} text - An expression.
 * @returns {string}
 */
function unwrap(text) {
  let t = text.trim();
  for (;;) {
    if (!t.startsWith('(') || !t.endsWith(')')) return t;
    let depth = 0;
    let whole = true;
    for (let i = 0; i < t.length; i++) {
      if (t[i] === '(') depth++;
      else if (t[i] === ')' && --depth === 0 && i < t.length - 1) { whole = false; break; }
    }
    if (!whole) return t;
    t = t.slice(1, -1).trim();
  }
}

/**
 * Statements that set `target` as the expression `expr` does, leaving by
 * `break $fail` where it would call a slow path, or null if `expr` is not a
 * chain of tests ending in one.
 * @param {string} target - What is set.
 * @param {string} expr - The expression.
 * @param {Set<string>} slow - The slow paths' callees.
 * @returns {string|null}
 */
function lower(target, expr, slow) {
  const e = unwrap(expr);
  const callee = e.match(/^([\w$.]+)\(/);
  if (callee && slow.has(callee[1])) return 'break $fail;';
  const q = topLevel(e, '?');
  if (q < 0) return null;
  const c = topLevel(e, ':', q + 1);
  if (c < 0) return null;
  const test = int32 ? firstDisjunct(e.slice(0, q)) : e.slice(0, q).trim();
  const fast = e.slice(q + 1, c).trim();
  const rest = lower(target, e.slice(c + 1), slow);
  if (rest === null) return null;
  return `if (${test}) { ${target} = ${fast}; } else { ${rest} }`;
}

/**
 * Splits a call's arguments at their top-level commas.
 * @param {string} args - The text between the call's parentheses.
 * @returns {string[]}
 */
function splitArguments(args) {
  const parts = [];
  let depth = 0;
  let start = 0;
  for (let i = 0; i < args.length; i++) {
    const c = args[i];
    if ('([{'.includes(c)) depth++;
    else if (')]}'.includes(c)) depth--;
    else if (c === ',' && depth === 0) { parts.push(args.slice(start, i).trim()); start = i + 1; }
  }
  parts.push(args.slice(start).trim());
  return parts;
}

/**
 * The line holding the brace that closes the one ending line `open`, skipping
 * quoted strings.
 * @param {number} open - The line whose last character opens the block.
 * @returns {number}
 */
function closingLine(open) {
  let depth = 0;
  for (let n = open; n < lines.length; n++) {
    const text = lines[n];
    for (let i = n === open ? text.lastIndexOf('{') : 0; i < text.length; i++) {
      const c = text[i];
      if (c === "'" || c === '"' || c === '`') {
        for (i++; text[i] !== c; i++) if (text[i] === '\\') i++;
      } else if (c === '{') depth++;
      else if (c === '}' && --depth === 0) return n;
    }
  }
  throw new Error(`unclosed at line ${open}`);
}

const VECTOR_TEST = (v, i) => `Array.isArray(${v}) && Number.isInteger(${i}) && ${i} >= 0 && ${i} < ${v}.length`;

for (const target of targets) {
  const [procedure, label] = target.split(':');
  const start = lines.findIndex((l) => l.trimStart().startsWith(`{procedure: "${procedure}",`));
  if (start < 0) throw new Error(`no procedure ${procedure}`);
  const aliasLine = lines.slice(start, start + 6).find((l) => l.includes(' = R.'));
  const slow = new Set(['R.callBinding']);
  for (const m of aliasLine.matchAll(/(\$\w+) = R\.(\w+)\b/g)) if (OPERATIONS.includes(m[2])) slow.add(m[1]);
  const vectorRef = new Set(['R.vectorRef', ...[...aliasLine.matchAll(/(\$\w+) = R\.vectorRef\b/g)].map((m) => m[1])]);
  const vectorSet = new Set(['R.vectorSet', ...[...aliasLine.matchAll(/(\$\w+) = R\.vectorSet\b/g)].map((m) => m[1])]);
  const fast = lines.findIndex((l, i) => i > start && l.includes('const $proc = {'));
  const open = lines.findIndex((l, i) => i > fast && l.trim() === `${label}: for (;;) {`);
  if (open < 0) throw new Error(`no loop ${label} in ${procedure}`);
  const indent = lines[open].match(/^\s*/)[0];
  const close = closingLine(open);
  if (lines[close].trim() !== '}') throw new Error(`${procedure} ${label}: the loop ends inside line ${close}`);
  let rewritten = 0;
  for (let i = open + 1; i < close; i++) {
    const line = lines[i];
    const lead = line.match(/^\s*/)[0];
    const assign = line.match(/^\s*([\w$.[\]]+) = (.*);$/);
    const statement = line.match(/^\s*(.*);$/);
    const setCall = !assign && statement && unwrap(statement[1]).match(/^([\w$.]+)\((.*)\)$/);
    if (assign) {
      const value = unwrap(assign[2]);
      const ref = value.match(/^([\w$.]+)\((.*)\)$/);
      if (ref && vectorRef.has(ref[1]) && !vectorCalls) {
        const [v, k] = splitArguments(ref[2]);
        lines[i] = `${lead}if (!(${VECTOR_TEST(v, k)})) break $fail; ${assign[1]} = ${v}[${k}];`;
        rewritten++;
        continue;
      }
      const lowered = lower(assign[1], assign[2], slow);
      if (lowered !== null) { lines[i] = `${lead}${lowered}`; rewritten++; }
    } else if (setCall && vectorSet.has(setCall[1]) && !vectorCalls) {
      const [v, k, x] = splitArguments(setCall[2]);
      lines[i] = `${lead}if (!(${VECTOR_TEST(v, k)})) break $fail; ${v}[${k}] = ${x};`;
      rewritten++;
    }
  }
  const left = lines.slice(open + 1, close).join('\n')
    .match(new RegExp(`(^|[^\\w$.])(${[...slow, ...(vectorCalls ? [] : [...vectorRef, ...vectorSet])].map((s) => s.replace(/[$.]/g, '\\$&')).join('|')})\\(`, 'g'));
  lines[open] = `${indent}$ok: { $fail: { ${label}: for (;;) {`;
  lines[close] = `${indent}} break $ok; } throw new Error("a slow path the ceiling took out was needed"); }`;
  console.log(`${procedure} ${label}: ${rewritten} rewritten, ${left ? left.length : 0} slow calls left`);
}
fs.writeFileSync(out, lines.join('\n'));
