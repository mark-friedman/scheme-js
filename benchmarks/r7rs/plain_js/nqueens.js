/** `nqueens` (`src/nqueens.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).nqueens = (read) => {
  const { hide, cons, append } = PlainScheme;

  const trace = false;

  function nqueens(n) {
    // The named `let`, a loop.
    function iota1(n) {
      let i = n;
      let l = null;
      while (i !== 0) {
        l = cons(i, l);
        i = i - 1;
      }
      return l;
    }
    function myTry(x, y, z) {
      if (x === null) {
        if (y === null) {
          if (trace) console.log(z);
          return 1;
        }
        return 0;
      }
      return (ok(x.car, 1, z) ? myTry(append(x.cdr, y), null, cons(x.car, z)) : 0)
        + myTry(x.cdr, cons(x.car, y), z);
    }
    // Its one recursive call is in tail position: a loop.
    function ok(row, dist, placed) {
      for (;;) {
        if (placed === null) return true;
        if (placed.car === row + dist || placed.car === row - dist) return false;
        dist = dist + 1;
        placed = placed.cdr;
      }
    }
    return myTry(iota1(n), null, null);
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `nqueens:${input1}:${count}`,
    count,
    thunk: () => nqueens(hide(count, input1)),
    ok: (result) => result === output
  };
};
