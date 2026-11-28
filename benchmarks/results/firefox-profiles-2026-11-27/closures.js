// Ways of making a closure as compiled code does, timed: each makes a closure
// over `proc`, marks it, and calls it once, many times over.
const out = typeof print === 'function' ? print : console.log;
const now = typeof performance !== 'undefined' ? () => performance.now() : () => Date.now();
const RAW = Symbol('raw'), PRIM = Symbol('prim');
const desc = { name: 'anonymous' };
const forms = {
  // As generated now: named by an object literal, two symbol properties.
  literalWithMarks(proc) {
    const f = { "anonymous": function (l) { return proc(l) + 1; } }["anonymous"];
    f[RAW] = f; f[PRIM] = desc;
    return f;
  },
  // Named by an object literal, unmarked.
  literalOnly(proc) {
    return { "anonymous": function (l) { return proc(l) + 1; } }["anonymous"];
  },
  // A plain function expression, two symbol properties.
  plainWithMarks(proc) {
    const f = function anonymous(l) { return proc(l) + 1; };
    f[RAW] = f; f[PRIM] = desc;
    return f;
  },
  // A plain function expression, unmarked.
  plainOnly(proc) {
    return function anonymous(l) { return proc(l) + 1; };
  },
};
const id = (x) => x;
for (const [name, mk] of Object.entries(forms)) {
  let s = 0;
  for (let i = 0; i < 2e5; i++) s += mk(id)(i);
  const t0 = now();
  for (let i = 0; i < 1e7; i++) s += mk(id)(i);
  out(`${name.padEnd(18)} ${((now() - t0) / 10).toFixed(2)} ns  ${s}`);
}
