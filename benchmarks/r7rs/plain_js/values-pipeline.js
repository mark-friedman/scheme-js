/** `values-pipeline` (`src/values-pipeline.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {})['values-pipeline'] = (read) => {
  const { hide } = PlainScheme;

  const modulo = (a, b) => ((a % b) + b) % b;

  // Multiple values are an object of named fields, returned and taken apart.

  // R7RS's `floor/`: the quotient rounded toward negative infinity, and the
  // remainder, which then has the divisor's sign.
  function floorDiv(n, d) {
    const q = Math.floor(n / d);
    return { q, r: n - q * d };
  }

  // R7RS's `truncate/`: the quotient rounded toward zero, and the remainder,
  // which then has the dividend's sign, as JavaScript's `%` gives it.
  function truncateDiv(n, d) {
    return { q: Math.trunc(n / d), r: n % d };
  }

  function stageSplit(x, seed) {
    const { q: q1, r: r1 } = floorDiv(x + seed + 13, 17);
    const { q: q2, r: r2 } = truncateDiv(q1 * 3 + r1 + 7, 11);
    return { a: q1 + q2, b: modulo(r1 + r2 * 5, 997), c: Math.max(q2, r1) };
  }

  function stageStats(lo, hi, total, v) {
    return { lo: Math.min(lo, v), hi: Math.max(hi, v), sum: modulo(total + v, 1000000007) };
  }

  function pipeline(n) {
    // The `define-values`.
    const { initLo, initHi, initSum } = { initLo: 1000000, initHi: -1000000, initSum: 0 };
    // The `letrec*`.
    const stepMask = 131071;
    const mix = (a, b, c) => modulo(a * 7 + b * 13 + c, stepMask);
    // Its one call of itself is in tail position: a loop.
    function loop(i, lo, hi, sum, acc) {
      for (;;) {
        if (i === n) return modulo(hi - lo + sum + acc, 1000000007);
        const { a, b, c } = stageSplit(i, acc);
        const { lo: lo2, hi: hi2, sum: sum2 } = stageStats(lo, hi, sum, mix(a, b, c));
        acc = modulo(acc + a + b + c, stepMask);
        i = i + 1;
        lo = lo2;
        hi = hi2;
        sum = sum2;
      }
    }
    return loop(0, initLo, initHi, initSum, 1);
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `values-pipeline:${input1}:${count}`,
    count,
    thunk: () => pipeline(hide(count, input1)),
    ok: (result) => result === output
  };
};
