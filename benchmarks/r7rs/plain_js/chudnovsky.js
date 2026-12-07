/** `chudnovsky` (`src/chudnovsky.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).chudnovsky = (read, reader) => {
  const { hide, equal, cons } = PlainScheme;

  // The program's integers run to a thousand digits: they are BigInts, as `README.md` has it.
  // The values that stay small are numbers, as every Scheme holds them as fixnums, each made a
  // BigInt where it enters arithmetic with a big one: the constants other than `ch-C^3`, which is
  // past 2^53 itself; the split's bounds; a digit count, where it becomes the exponent of
  // `(expt 100 digits)`; and, at a leaf of the split, where `b` is at most 37 at the suite's
  // sizes, `g` (at most 3.5e6), `(expt b 3)`, `(expt -1 b)` and `(+ (* b ch-B) ch-A)` (at most
  // 2.1e10). The leaf's two products past those, `(* ch-C^3 (expt b 3))` and the q term's last
  // (up to 7.1e16), are BigInts.
  const chA = 13591409;
  const chB = 545140134;
  const chC = 640320;
  const chC3 = 640320n ** 3n; // ch-C^3
  const chD = 12;

  function chSplit(a, b) {
    if (1 === b - a) {
      const g = (6 * b - 5) * (2 * b - 1) * (6 * b - 1);
      return cons(BigInt(g), cons((chC3 * BigInt(b ** 3)) / 24n,
        cons(BigInt((-1) ** b * g) * BigInt(b * chB + chA), null)));
    }
    const mid = Math.trunc((a + b) / 2);
    const gpq1 = chSplit(a, mid);
    const gpq2 = chSplit(mid, b);
    const g1 = gpq1.car;
    const p1 = gpq1.cdr.car;
    const q1 = gpq1.cdr.cdr.car;
    const g2 = gpq2.car;
    const p2 = gpq2.cdr.car;
    const q2 = gpq2.cdr.cdr.car;
    return cons(g1 * g2, cons(p1 * p2, cons(q1 * p2 + q2 * g1, null)));
  }

  /**
   * The number of bits of a positive BigInt, from its hexadecimal digits.
   * @param {bigint} n - The integer.
   * @returns {number} Its bit length.
   */
  const bitLength = (n) => {
    const hex = n.toString(16);
    return 4 * (hex.length - 1) + (32 - Math.clz32(parseInt(hex[0], 16)));
  };

  /**
   * `exact-integer-sqrt` of a BigInt: its root s and the remainder k - s^2, its two values.
   *
   * The root by Mark Dickinson's algorithm (Python's `math.isqrt`), the one this implementation's
   * own `exact-integer-sqrt` uses: the root of k's top bits, its precision doubled at each step by
   * one division, so that the comparison measures the language and not a slower algorithm.
   * @param {bigint} k - A non-negative integer.
   * @returns {{s: bigint, r: bigint}} The root and the remainder.
   */
  function exactIntegerSqrt(k) {
    let s = k;
    if (k >= 2n) {
      const c = (bitLength(k) - 1) >> 1;
      let a = 1n;
      let d = 0;
      for (let i = 31 - Math.clz32(c); i >= 0; i--) {
        const e = d;
        d = c >> i;
        a = (a << BigInt(d - e - 1)) + (k >> BigInt(2 * c - e - d + 1)) / a;
      }
      s = a * a > k ? a - 1n : a;
    }
    return { s, r: k - s * s };
  }

  function integerSqrt(x) {
    const { s: q, r } = exactIntegerSqrt(x);
    return q;
  }

  function pi(digits) {
    // `(exact (floor ...))` of a flonum: a number.
    const numTerms = Math.floor(2 + digits / 14.181647462);
    const sqrtC = integerSqrt(BigInt(chC) * 100n ** BigInt(digits));
    const gpq = chSplit(0, numTerms);
    const g = gpq.car;
    const p = gpq.cdr.car;
    const q = gpq.cdr.cdr.car;
    return (p * BigInt(chC) * sqrtC) / (BigInt(chD) * (q + p * BigInt(chA)));
  }

  function pies(n, m, s) {
    if (m < n) return null;
    return cons(pi(n), pies(n + s, m, s));
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const input3 = read();
  // The expected result's integers run to 500 digits, past what a number holds exactly: read as
  // the Scheme reads it, with `read`, its integers as BigInts.
  reader.bigIntegers = true;
  const output = read();
  reader.bigIntegers = false;
  return {
    name: `chudnovsky:${input1}:${input2}:${input3}:${count}`,
    count,
    thunk: () => pies(hide(count, input1), hide(count, input2), hide(count, input3)),
    ok: (result) => equal(result, output)
  };
};
