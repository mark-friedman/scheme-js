/** `sumfp` (`src/sumfp.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).sumfp = (read) => {
  const { hide, equal } = PlainScheme;

  // The named `let`, a loop.
  function run(n) {
    let i = n;
    let sum = 0.0;
    while (!(i < 0.0)) {
      sum = i + sum;
      i = i - 1.0;
    }
    return sum;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    // The input is a flonum: named as the Scheme writes it, `1000000.0`.
    name: `sumfp:${input1.toFixed(1)}:${count}`,
    count,
    thunk: () => run(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
