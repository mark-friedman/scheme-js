/** `mbrotZ` (`src/mbrotZ.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).mbrotZ = (read) => {
  const { hide } = PlainScheme;

  // JavaScript has no complex numbers: a complex is an immutable pair of flonums, and the program's
  // three operations on complexes are functions making a new one, as Scheme's `+` and `*` do.

  /** A complex number, `make-rectangular`; `real-part` and `imag-part` are its fields. */
  class Complex {
    constructor(re, im) {
      this.re = re;
      this.im = im;
    }
  }

  /** `+` of two complexes. */
  const add = (a, b) => new Complex(a.re + b.re, a.im + b.im);

  /** `*` of two complexes. */
  const mul = (a, b) => new Complex(a.re * b.re - a.im * b.im, a.re * b.im + a.im * b.re);

  /** `*` of a complex and a real. */
  const scale = (a, r) => new Complex(a.re * r, a.im * r);

  // The literal -1.0-0.5i, built once as the program loads; `datum` reads no complex numbers.
  const Z0 = new Complex(-1.0, -0.5);

  function count(z0, step, z) {
    const maxCount = 64;
    const radius = 4.0;
    const radius2 = radius * radius;
    // The `let` rebinding z0, an assignment.
    z0 = add(z0, scale(z, step));
    // The named `let`, a loop.
    let c = 0;
    z = z0;
    for (;;) {
      if (c === maxCount) return c;
      const zr = z.re;
      const zi = z.im;
      const zr2 = zr * zr;
      const zi2 = zi * zi;
      if (zr2 + zi2 > radius2) return c;
      z = add(mul(z, z), z0);
      c = c + 1;
    }
  }

  function mbrot(matrix, z0, step, n) {
    // The named `let`s, nested loops: loop2 ends by continuing loop1.
    for (let y = n - 1; y >= 0; y = y - 1) {
      for (let x = n - 1; x >= 0; x = x - 1) {
        matrix[x][y] = count(z0, step, new Complex(x, y));
      }
    }
  }

  function test(n) {
    // `(make-vector n)`, its elements unspecified.
    const matrix = new Array(n).fill(undefined);
    for (let i = n - 1; i >= 0; i = i - 1) matrix[i] = new Array(n).fill(undefined);
    mbrot(matrix, Z0, 0.005, n);
    return matrix[0][0];
  }

  // `run-benchmark`'s `count`, which shadows the procedure `count` there as its `let*` does.
  {
    const count = read();
    const input1 = read();
    const output = read();
    return {
      name: `mbrotZ:${input1}:${count}`,
      count,
      thunk: () => test(hide(count, input1)),
      ok: (result) => result === output
    };
  }
};
