// Closure representations for task 142, on V8: making a closure, and calling
// closures through compiled code's generic call path.
'use strict';
const $RAW = Symbol('raw'), $PRIM = Symbol('prim'), $INFO = Symbol('info');
const INFO = { name: 'anonymous', env: {}, rest: false };
function facing(raw, env) { const p = function (...a) { return raw(...a); }; p[$RAW] = raw; p.$environment = env; return p; }
function text() { return 'x'; }
function mark(code, name, env, rest = false) {
  code[$PRIM] = true; const p = facing(code, env); p.$compiled = true; p.$rest = rest; p.schemeName = name; p.toString = text; return p;
}
const ENV = {};
const makers = {
  cur(y) { const f = { a: function (z) { return z + y; } }['a']; const js = mark(f, 'a', ENV); const r = { a: function ($pc, $f) { return y; } }['a']; js.$resume = r; return js; },
  stub(y) { const f = { a: function (z) { return z + y; } }['a']; const js = mark(f, 'a', ENV); const r = { a: function ($pc, $f) { return js.$resume; } }['a']; js.$resume = r; return js; },
  ceil(y) { const f = { a: function (z) { return z + y; } }['a']; f[$PRIM] = true; return f; },
  info1(y) { const f = { a: function (z) { return z + y; } }['a']; f[$PRIM] = INFO; return f; },
  info2(y) { const f = { a: function (z) { return z + y; } }['a']; f[$RAW] = f; f[$PRIM] = INFO; return f; },
  info3(y) { const f = { a: function (z) { return z + y; } }['a']; f[$RAW] = f; f[$PRIM] = true; f[$INFO] = INFO; return f; },
};
function foreign(c, a) { return c(a); }
function call(c, x) { const raw = c[$RAW]; return raw === undefined ? (c[$PRIM] ? c(x) : foreign(c, x)) : raw(x); }
// A primitive and a top-level compiled procedure the same call site also sees.
const prim = function (z) { return z; }; prim[$RAW] = prim; prim[$PRIM] = true;
const top = mark(function (z) { return z - 1; }, 'top', ENV);
function run(make, n, calls) {
  let s = 0; const keep = new Array(64);
  for (let i = 0; i < n; i++) {
    const c = make(i);
    keep[i & 63] = c;
    for (let k = 0; k < calls; k++) s += call(c, k);
    s += call(prim, 1) + call(top, 1);
  }
  return s;
}
const n = 200000;
const which = process.argv[2] ? process.argv[2].split(',') : Object.keys(makers);
for (const calls of [0, 1, 4]) {
  for (const name of which) {
    const make = makers[name];
    for (let w = 0; w < 30; w++) run(make, 2000, calls);
    let best = Infinity;
    for (let r = 0; r < 15; r++) { const t = process.hrtime.bigint(); run(make, n, calls); best = Math.min(best, Number(process.hrtime.bigint() - t)); }
    console.log(`calls ${calls}  ${name.padEnd(6)} ${(best / n).toFixed(1)} ns`);
  }
}
