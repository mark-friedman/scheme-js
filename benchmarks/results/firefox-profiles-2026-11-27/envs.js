// A procedure that makes a closure over six of its parameters, as cpstak's
// do, timed with the closure made in four ways.
const out = typeof print === 'function' ? print : console.log;
const now = typeof performance !== 'undefined' ? () => performance.now() : () => Date.now();
const RAW = Symbol('raw'), PRIM = Symbol('prim');
const desc = { name: 'anonymous' };
const forms = {
  asNow(a, b, c, d, e, f) {
    const g = { "anonymous": function (v) { return a + b + c + d + e + f + v; } }["anonymous"];
    g[RAW] = g; g[PRIM] = desc;
    return g;
  },
  unmarked(a, b, c, d, e, f) {
    return { "anonymous": function (v) { return a + b + c + d + e + f + v; } }["anonymous"];
  },
  letCopies(a, b, c, d, e, f) {
    const a1 = a, b1 = b, c1 = c, d1 = d, e1 = e, f1 = f;
    const g = { "anonymous": function (v) { return a1 + b1 + c1 + d1 + e1 + f1 + v; } }["anonymous"];
    g[RAW] = g; g[PRIM] = desc;
    return g;
  },
  arrayEnv(a, b, c, d, e, f) {
    const env = [a, b, c, d, e, f];
    const g = { "anonymous": function (v) { return env[0] + env[1] + env[2] + env[3] + env[4] + env[5] + v; } }["anonymous"];
    g[RAW] = g; g[PRIM] = desc;
    return g;
  },
};
for (const [name, mk] of Object.entries(forms)) {
  let s = 0;
  for (let i = 0; i < 2e5; i++) s += mk(i, 1, 2, 3, 4, 5)(i);
  const t0 = now();
  for (let i = 0; i < 1e7; i++) s += mk(i, 1, 2, 3, 4, 5)(i);
  out(`${name.padEnd(10)} ${((now() - t0) / 10).toFixed(2)} ns  ${s}`);
}
