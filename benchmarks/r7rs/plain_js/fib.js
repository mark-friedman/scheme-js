/** `fib` (`src/fib.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).fib = (read) => {
  const { hide } = PlainScheme;

  function fib(n) {
    return n < 2 ? n : fib(n - 1) + fib(n - 2);
  }

  const count = read();
  const input = read();
  const output = read();
  return {
    name: `fib:${input}:${count}`,
    count,
    thunk: () => fib(hide(count, input)),
    ok: (result) => result === output
  };
};
