/** `ack` (`src/ack.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).ack = (read) => {
  const { hide } = PlainScheme;

  // Its tail calls of itself are jumps; its other call of itself stays a call. In the last, the
  // new n reads the old m, so n is stepped before m.
  function ack(m, n) {
    for (;;) {
      if (m === 0) return n + 1;
      if (n === 0) {
        m = m - 1;
        n = 1;
        continue;
      }
      n = ack(m, n - 1);
      m = m - 1;
    }
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `ack:${input1}:${input2}:${count}`,
    count,
    thunk: () => ack(hide(count, input1), hide(count, input2)),
    ok: (result) => result === output
  };
};
