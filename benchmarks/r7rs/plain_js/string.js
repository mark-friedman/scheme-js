/** `string` (`src/string.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).string = (read) => {
  const { hide, equal } = PlainScheme;

  // The program's global `s`. It is only ever replaced by a new string, never changed in place, so
  // it is a JavaScript string: `string-append` is `+`, `substring` is `slice`.
  let s = 'abcdef';

  function grow() {
    s = '123' + s + '456' + s + '789';
    s = s.slice(Math.trunc(s.length / 2), s.length) + s.slice(0, 1 + Math.trunc(s.length / 2));
    return s;
  }

  function trial(n) {
    // The `do`, a loop; its `i` is counted and never read, as in the Scheme.
    for (let i = 0; !(s.length > n); i = i + 1) grow();
    return s.length;
  }

  function myTry(n) {
    // The `do`, a loop.
    for (let i = 0; !(i >= 10); i = i + 1) {
      s = 'abcdef';
      trial(n);
    }
    return s.length;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `string:${input1}:${count}`,
    count,
    thunk: () => myTry(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
