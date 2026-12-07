/** `primes` (`src/primes.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).primes = (read) => {
  const { hide, cons, equal } = PlainScheme;

  function intervalList(m, n) {
    return m > n ? null : cons(m, intervalList(1 + m, n));
  }

  function sieve(l) {
    // The `letrec`'s lambda. Its tail call of itself is a jump; its other call of itself stays a
    // call.
    const removeMultiples = (n, l) => {
      for (;;) {
        if (l === null) return null;
        if (l.car % n === 0) {
          l = l.cdr;
          continue;
        }
        return cons(l.car, removeMultiples(n, l.cdr));
      }
    };
    return l === null ? null : cons(l.car, sieve(removeMultiples(l.car, l.cdr)));
  }

  function primesLessOrEqual(n) {
    return sieve(intervalList(2, n));
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `primes:${input1}:${count}`,
    count,
    thunk: () => primesLessOrEqual(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
