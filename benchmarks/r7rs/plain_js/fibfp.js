/** `fibfp` (`src/fibfp.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).fibfp = (read) => {
  const { hide } = PlainScheme;

  function fibfp(n) {
    return n < 2.0 ? n : fibfp(n - 1.0) + fibfp(n - 2.0);
  }

  const count = read();
  const input = read();
  const output = read();
  return {
    // The input is a flonum: named as the Scheme writes it, `25.0`.
    name: `fibfp:${input.toFixed(1)}:${count}`,
    count,
    thunk: () => fibfp(hide(count, input)),
    ok: (result) => result === output
  };
};
