/** `mbrot` (`src/mbrot.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).mbrot = (read) => {
  const { hide } = PlainScheme;

  function count(r, i, step, x, y) {
    const maxCount = 64;
    const radius2 = 16.0;
    // `(inexact x)` and `(inexact y)`: exactness is dropped, x and y are numbers already.
    const cr = r + x * step;
    const ci = i + y * step;
    // The named `let`, a loop: each new z from the old one.
    let zr = cr;
    let zi = ci;
    let c = 0;
    for (;;) {
      if (c === maxCount) return c;
      const zr2 = zr * zr;
      const zi2 = zi * zi;
      if (zr2 + zi2 > radius2) return c;
      const newZr = (zr2 - zi2) + cr;
      const newZi = 2.0 * (zr * zi) + ci;
      zr = newZr;
      zi = newZi;
      c = c + 1;
    }
  }

  function mbrot(matrix, r, i, step, n) {
    // The named `let`s, nested loops: loop2 ends by continuing loop1.
    for (let y = n - 1; y >= 0; y = y - 1) {
      for (let x = n - 1; x >= 0; x = x - 1) {
        matrix[x][y] = count(r, i, step, x, y);
      }
    }
  }

  function test(n) {
    // `(make-vector n)`, its elements unspecified; each row set from the last down.
    const matrix = new Array(n).fill(undefined);
    for (let i = n - 1; i >= 0; i = i - 1) matrix[i] = new Array(n).fill(undefined);
    mbrot(matrix, -1.0, -0.5, 0.005, n);
    return matrix[0][0];
  }

  // `run-benchmark`'s `count`, which shadows the procedure `count` there as its `let*` does.
  {
    const count = read();
    const input1 = read();
    const output = read();
    return {
      name: `mbrot:${input1}:${count}`,
      count,
      thunk: () => test(hide(count, input1)),
      ok: (result) => result === output
    };
  }
};
