/**
 * Patches of a program built ahead of time, each removing one cost to
 * measure what it is worth. Not fixes: `nowrap` breaks every procedure that
 * crosses into JavaScript, and `complex` is checked on these programs alone.
 *
 * Usage: node patch.mjs BUILT.js VARIANT OUT.js
 *   nowrap     -- a nested procedure is its fast function alone, with no
 *                 function facing JavaScript over it (breaks interop).
 *   budget=N   -- nowrap, and a compiled-code stack budget of N slots.
 *   complex    -- `mul` and `add` take two inexact complex numbers directly,
 *                 before their path through the tower.
 */
import fs from 'node:fs';

const [built, variant, out] = process.argv.slice(2);
let src = fs.readFileSync(built, 'utf8');

/** Replaces `from` once, or fails if it is not there exactly once. */
function once(from, to) {
  if (src.split(from).length !== 2) throw new Error(`not found exactly once: ${from}`);
  src = src.replace(from, to);
}

if (variant === 'nowrap' || variant.startsWith('budget=')) {
  once('function markProcedure(code, name, env, rest = false) {',
    "function markProcedure(code, name, env, rest = false) { if (name === 'anonymous') { code[SCHEME_PRIMITIVE] = true; return code; }");
  if (variant.startsWith('budget=')) {
    const n = Number(variant.slice('budget='.length));
    once('const compiledStack = { room: 65536, limit: 65536,', `const compiledStack = { room: ${n}, limit: ${n},`);
  }
} else if (variant === 'complex') {
  once('function mul(a, b) {', 'function mul(a, b) {\n  if (a instanceof Complex && b instanceof Complex && a.exact === false && b.exact === false) return new Complex(a.real * b.real - a.imag * b.imag, a.real * b.imag + a.imag * b.real, false);');
  once('function add(a, b) {', 'function add(a, b) {\n  if (a instanceof Complex && b instanceof Complex && a.exact === false && b.exact === false) return new Complex(a.real + b.real, a.imag + b.imag, false);');
} else {
  throw new Error(`unknown variant ${variant}`);
}
fs.writeFileSync(out, src);
