// mbrotZ by hand: complex numbers as a class of two doubles, a generic
// multiply and add that test for it, as a Scheme with one type test would.
class C { constructor(re, im) { this.re = re; this.im = im; } }
const mul = (a, b) => (a instanceof C && b instanceof C) ? new C(a.re * b.re - a.im * b.im, a.re * b.im + a.im * b.re) : slow(a, b);
const add = (a, b) => (a instanceof C && b instanceof C) ? new C(a.re + b.re, a.im + b.im) : slow(a, b);
function slow(a, b) { throw new Error('not here'); }
const re = (z) => z instanceof C ? z.re : z, im = (z) => z instanceof C ? z.im : 0;
function count(z0, step, z) {
  const zz0 = add(z0, new C(z.re * step, z.im * step));
  let w = zz0, c = 0;
  for (;;) {
    if (c === 64) return c;
    const zr = re(w), zi = im(w);
    if (zr * zr + zi * zi > 16.0) return c;
    w = add(mul(w, w), zz0); c++;
  }
}
function test(n) {
  const m = Array.from({ length: n }, () => new Array(n));
  for (let y = n - 1; y >= 0; y--) for (let x = n - 1; x >= 0; x--) m[x][y] = count(new C(-1.0, -0.5), 0.005, new C(x, y));
  return m[0][0];
}
for (let i = 0; i < 10; i++) test(75);
const t0 = performance.now(); for (let i = 0; i < 100; i++) test(75);
console.log(((performance.now() - t0) / 100).toFixed(3), 'ms/iter', test(75));
