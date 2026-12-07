/** `sum` (`src/sum.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).sum = (read) => {
  const { hide, equal } = PlainScheme;

  // The named `let`, a loop.
  function run(n) {
    let i = n;
    let sum = 0;
    while (!(i < 0)) {
      sum = i + sum;
      i = i - 1;
    }
    return sum;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `sum:${input1}:${count}`,
    count,
    thunk: () => run(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
