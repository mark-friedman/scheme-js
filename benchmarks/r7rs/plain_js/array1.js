/** `array1` (`src/array1.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).array1 = (read) => {
  const { hide, equal } = PlainScheme;

  function createX(n) {
    // `(make-vector n)`, its elements unspecified. Every one is set below, in order from 0, before
    // any is read; it is still filled first, as `make-vector` fills a new vector, and so that the
    // array has no holes.
    const result = new Array(n).fill(undefined);
    // The `do`, a loop.
    for (let i = 0; !(i >= n); i = i + 1) result[i] = i;
    return result;
  }

  function createY(x) {
    const n = x.length;
    // `(make-vector n)`, its elements unspecified; set below from the last down.
    const result = new Array(n).fill(undefined);
    // The `do`, a loop.
    for (let i = n - 1; !(i < 0); i = i - 1) result[i] = x[i];
    return result;
  }

  function myTry(n) {
    return createY(createX(n)).length;
  }

  function go(m, n) {
    // The named `let`, a loop.
    let repeat = m;
    let result = null;
    while (repeat > 0) {
      result = myTry(n);
      repeat = repeat - 1;
    }
    return result;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `array1:${input1}:${count}`,
    count: 1,
    thunk: () => go(hide(count, count), hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
