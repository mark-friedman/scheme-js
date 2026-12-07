/** `tak` (`src/tak.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).tak = (read) => {
  const { hide, equal } = PlainScheme;

  // Its tail call of itself is a jump; its other calls of itself stay calls. The three new
  // arguments are computed from the old before any is assigned.
  function tak(x, y, z) {
    for (;;) {
      if (!(y < x)) return z;
      const a = tak(x - 1, y, z), b = tak(y - 1, z, x), c = tak(z - 1, x, y);
      x = a;
      y = b;
      z = c;
    }
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const input3 = read();
  const output = read();
  return {
    name: `tak:${input1}:${input2}:${input3}:${count}`,
    count,
    thunk: () => tak(hide(count, input1), hide(count, input2), hide(count, input3)),
    ok: (result) => equal(result, output)
  };
};
