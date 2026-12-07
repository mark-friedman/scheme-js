/** `pi` (`src/pi.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).pi = (read, reader) => {
  const { hide, equal, cons } = PlainScheme;

  // The program's integers run to a thousand digits: they are BigInts, as `README.md` has it. The
  // values that stay small are numbers, as every Scheme holds them as fixnums: the digit counts,
  // each made a BigInt where it becomes the exponent of `(expt 10 n)`, and the loops' factors `x`
  // (1, 2, 4, ... and 8, 32, 128, ..., under ten thousand), each made a BigInt where it
  // multiplies one. The small literals beside the BigInts are BigInt literals.

  /** `square`, of a BigInt. */
  const square = (x) => x * x;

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

  function squareRoot(x) {
    const { s: q, r } = exactIntegerSqrt(x);
    return q;
  }

  function quarticRoot(x) {
    return squareRoot(squareRoot(x));
  }

  // Compute pi using the 'brent-salamin' method.

  function piBrentSalamin(nbDigits) {
    const one = 10n ** BigInt(nbDigits);
    // The named `let`, a loop.
    let a = one;
    let b = squareRoot(square(one) / 2n);
    let t = one / 4n;
    let x = 1;
    for (;;) {
      if (a === b) return square(a + b) / (4n * t);
      const newA = (a + b) / 2n;
      // The loop's new b and t, each from the old a.
      const nextB = squareRoot(a * b);
      const nextT = t - (BigInt(x) * square(newA - a)) / one;
      a = newA;
      b = nextB;
      t = nextT;
      x = 2 * x;
    }
  }

  // Compute pi using the quadratically converging 'borwein' method.

  function piBorwein2(nbDigits) {
    const one = 10n ** BigInt(nbDigits);
    const one2 = square(one); // one^2
    const one4 = square(one2); // one^4
    const sqrt2 = squareRoot(one2 * 2n);
    const qurt2 = quarticRoot(one4 * 2n);
    // The named `let`, a loop.
    let x = (one * (sqrt2 + one)) / (2n * qurt2);
    let y = qurt2;
    let p = 2n * one + sqrt2;
    for (;;) {
      const newP = (p * (x + one)) / (y + one);
      if (x === one) return newP;
      const sqrtX = squareRoot(one * x);
      // The loop's new x and y, each from the old two.
      const nextX = (one * (x + one)) / (2n * sqrtX);
      const nextY = (one * (x * y + one2)) / ((y + one) * sqrtX);
      x = nextX;
      y = nextY;
      p = newP;
    }
  }

  // Compute pi using the quartically converging 'borwein' method.

  function piBorwein4(nbDigits) {
    const one = 10n ** BigInt(nbDigits);
    const one2 = square(one); // one^2
    const one4 = square(one2); // one^4
    const sqrt2 = squareRoot(one2 * 2n);
    // The named `let`, a loop.
    let y = sqrt2 - one;
    let a = 6n * one - 4n * sqrt2;
    let x = 8;
    for (;;) {
      if (y === 0n) return one2 / a;
      const t1 = quarticRoot(one4 - square(square(y)));
      const t2 = (one * (one - t1)) / (one + t1);
      const t3 = square(square(one + t2) / one) / one;
      const t4 = one + (t2 + square(t2) / one);
      // The loop's new a, from the old a and x.
      const nextA = (t3 * a - BigInt(x) * (t2 * t4)) / one;
      y = t2;
      a = nextA;
      x = 4 * x;
    }
  }

  // Try it.

  function pies(n, m, s) {
    if (m < n) return null;
    const bs = piBrentSalamin(n);
    const b2 = piBorwein2(n);
    const b4 = piBorwein4(n);
    return cons(cons(b2, cons(bs - b2, cons(b4 - b2, null))), pies(n + s, m, s));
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
    name: `pi:${input1}:${input2}:${input3}:${count}`,
    count,
    thunk: () => pies(hide(count, input1), hide(count, input2), hide(count, input3)),
    ok: (result) => equal(result, output)
  };
};
