// cpstak by hand, no rest parameters: each tail call direct while a stack
// budget lasts, else a trampoline object, as our generated code does.
const PRIM = Symbol('prim'), RAW = Symbol('raw');
class TC { constructor(f, a) { this.f = f; this.a = a; } }
const BUDGET = +(process.argv[2] ?? 2000);
const S = { room: BUDGET };
function run(f, a) { S.room = BUDGET; let r = f(...a); while (r instanceof TC) { S.room = BUDGET; r = r.f(...r.a); } return r; }

function tak(x, y, z, k) {
  if (!(y < x)) return --S.room > 0 ? k(z) : new TC(k, [z]);
  const k1 = (v1) => {
    const k2 = (v2) => {
      const k3 = (v3) => (--S.room > 0 ? tak(v1, v2, v3, k) : new TC(tak, [v1, v2, v3, k]));
      return --S.room > 0 ? tak(z - 1, x, y, k3) : new TC(tak, [z - 1, x, y, k3]);
    };
    return --S.room > 0 ? tak(y - 1, z, x, k2) : new TC(tak, [y - 1, z, x, k2]);
  };
  return --S.room > 0 ? tak(x - 1, y, z, k1) : new TC(tak, [x - 1, y, z, k1]);
}
// Closures each a plain object {code, free vars}: Hoot's representation.
function takS(x, y, z, k) {
  if (!(y < x)) return --S.room > 0 ? k.code(k, z) : new TC((v) => k.code(k, v), [z]);
  const k1 = { code: c1, x, y, z, k };
  return --S.room > 0 ? takS(x - 1, y, z, k1) : new TC(takS, [x - 1, y, z, k1]);
}
function c1(s, v1) { const k2 = { code: c2, x: s.x, y: s.y, z: s.z, v1, k: s.k };
  return --S.room > 0 ? takS(s.y - 1, s.z, s.x, k2) : new TC(takS, [s.y - 1, s.z, s.x, k2]); }
function c2(s, v2) { const k3 = { code: c3, v1: s.v1, v2, k: s.k };
  return --S.room > 0 ? takS(s.z - 1, s.x, s.y, k3) : new TC(takS, [s.z - 1, s.x, s.y, k3]); }
function c3(s, v3) { return --S.room > 0 ? takS(s.v1, s.v2, v3, s.k) : new TC(takS, [s.v1, s.v2, v3, s.k]); }
const id = { code: (s, a) => a };

const cases = [['JS closures', () => run(tak, [18, 12, 6, (a) => a])],
               ['struct closures', () => run(takS, [18, 12, 6, id])]];
for (const [name, f] of cases) {
  for (let i = 0; i < 30; i++) f();
  const n = 300, t0 = performance.now();
  let r; for (let i = 0; i < n; i++) r = f();
  console.log(`budget ${BUDGET}`.padEnd(13), name.padEnd(16), ((performance.now() - t0) / n).toFixed(3), 'ms/iter', r);
}
