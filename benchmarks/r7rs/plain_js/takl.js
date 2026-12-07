/** `takl` (`src/takl.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).takl = (read) => {
  const { hide, cons, length, equal } = PlainScheme;

  function listn(n) {
    return n === 0 ? null : cons(n, listn(n - 1));
  }

  // The program's globals, made as it loads; the run passes `mas` lists of its own.
  const l18 = listn(18);
  const l12 = listn(12);
  const l6 = listn(6);

  // Its tail call of itself is a jump; its other calls of itself stay calls. The three new
  // arguments are computed from the old before any is assigned.
  function mas(x, y, z) {
    for (;;) {
      if (!shorterp(y, x)) return z;
      const a = mas(x.cdr, y, z), b = mas(y.cdr, z, x), c = mas(z.cdr, x, y);
      x = a;
      y = b;
      z = c;
    }
  }

  // Its one call of itself is a tail call: a loop.
  function shorterp(x, y) {
    for (;;) {
      if (y === null) return false;
      if (x === null) return true;
      x = x.cdr;
      y = y.cdr;
    }
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const input3 = read();
  const output = read();
  return {
    name: `takl:${length(input1)}:${length(input2)}:${length(input3)}:${count}`,
    count,
    thunk: () => mas(hide(count, input1), hide(count, input2), hide(count, input3)),
    ok: (result) => equal(length(result), output)
  };
};
