// The arity check compiled procedures begin with, timed in the shape where
// SpiderMonkey's profile showed it making an arguments object: `map`'s loop,
// a closure over the procedure that calls itself, made afresh for each list,
// as `benchmarks/r7rs/src/deriv.scm` does. Each form checks the count of
// arguments its own way, or not at all; runs in any engine's shell or a page.
// Each form runs in a process of its own, named as the script's argument, so
// that no form's type feedback reaches another's; with none, every form.
//   sm arity.js <form> | jsc arity.js -- <form> | node arity.js <form>
const out = typeof print === 'function' ? print : console.log;
const now = typeof performance !== 'undefined' ? () => performance.now() : () => Date.now();
class Cons { constructor(car, cdr) { this.car = car; this.cdr = cdr; } }
let wrongs = 0;
function wrong(name, n, rest, got) { wrongs++; throw new Error(`${name}: ${n} arguments wanted, ${got} given`); }
// The count a caller passed, set by the caller before each call, as Gambit's
// JavaScript passes it.
let $nargs = 0;

const forms = {
  // As compiled now: `arguments.length` tested, the function sloppy.
  argumentsLength(proc) {
    let loop;
    const f = { "anonymous": function (l) {
      if (arguments.length !== 1) wrong("anonymous", 1, false, arguments.length);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // The same, strict.
  argumentsLengthStrict(proc) {
    'use strict';
    let loop;
    const f = { "anonymous": function (l) {
      if (arguments.length !== 1) wrong("anonymous", 1, false, arguments.length);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // A rest parameter caught for the arguments past the last; too few not
  // tested, which would need more.
  restParameter(proc) {
    let loop;
    const f = { "anonymous": function (l, ...more) {
      if (more.length !== 0) wrong("anonymous", 1, false, 1 + more.length);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // `arguments.length` read once, into a constant.
  lengthOnce(proc) {
    let loop;
    const f = { "anonymous": function (l) {
      const n = arguments.length;
      if (n !== 1) wrong("anonymous", 1, false, n);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // `arguments.length` tested, not passed on.
  lengthNotPassed(proc) {
    let loop;
    const f = { "anonymous": function (l) {
      if (arguments.length !== 1) wrong("anonymous", 1, false, -1);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // Too many caught by a rest parameter; too few asked of `arguments` only
  // when the last parameter is undefined, as it is when not passed.
  restThenLength(proc) {
    let loop;
    const f = { "anonymous": function (l, ...more) {
      if (more.length !== 0 || l === undefined && arguments.length < 1) wrong("anonymous", 1, false, arguments.length);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // As compiled now, but the loop calling a second closure, not itself.
  notItself(proc) {
    let loop;
    const g = function (l) {
      if (arguments.length !== 1) wrong("anonymous", 1, false, arguments.length);
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    };
    const f = { "anonymous": function (l) {
      if (arguments.length !== 1) wrong("anonymous", 1, false, arguments.length);
      if (l === null) return null;
      const a = proc(l.car);
      const d = g(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // Every argument in a rest parameter, its length tested, the parameter
  // read from it: too many and too few both caught without `arguments`.
  restAll(proc) {
    let loop;
    const f = { "anonymous": function (...args) {
      if (args.length !== 1) wrong("anonymous", 1, false, args.length);
      const l = args[0];
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // The last parameter in a rest parameter with whatever follows it.
  restLast(proc) {
    let loop;
    const f = { "anonymous": function (...last) {
      if (last.length !== 1) wrong("anonymous", 1, false, last.length);
      const l = last[0];
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // The count passed in a variable every caller sets.
  countRegister(proc) {
    let loop;
    const f = { "anonymous": function (l) {
      if ($nargs !== 1) wrong("anonymous", 1, false, $nargs);
      if (l === null) return null;
      $nargs = 1;
      const a = proc(l.car);
      $nargs = 1;
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
  // No test.
  none(proc) {
    let loop;
    const f = { "anonymous": function (l) {
      if (l === null) return null;
      const a = proc(l.car);
      const d = loop(l.cdr);
      return new Cons(a, d);
    } }["anonymous"];
    loop = f;
    return f;
  },
};

let list = null;
for (let i = 0; i < 8; i++) list = new Cons(i, list);
const inc = function (x) { if ($nargs !== 1 && $nargs !== 0) wrong(); return x + 1; };
const only = typeof scriptArgs !== 'undefined' ? scriptArgs[0]
  : typeof process !== 'undefined' ? process.argv[2]
  : typeof arguments !== 'undefined' ? arguments[0] : undefined;
const results = [];
for (const [name, mk] of Object.entries(forms)) {
  if (only !== undefined && name !== only) continue;
  let s = 0;
  const run = (n) => {
    for (let i = 0; i < n; i++) { $nargs = 1; const r = mk(inc)(list); s += r.car; }
  };
  run(2e5);
  const t0 = now();
  run(5e6);
  results.push(`${name.padEnd(22)} ${((now() - t0) / 5).toFixed(1).padStart(6)} ns a list  ${s}`);
}
out(results.join('\n'));
if (typeof globalThis.lines !== 'undefined') globalThis.lines.push('Elapsed time: done');
