/** `diviter` (`src/diviter.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).diviter = (read) => {
  const { hide, cons, length, equal } = PlainScheme;

  function createN(n) {
    // The `do`, a loop: a list of n empty lists.
    let a = null;
    while (n !== 0) {
      a = cons(null, a);
      n = n - 1;
    }
    return a;
  }

  function iterativeDiv2(l) {
    // The `do`, a loop. Both its steps read the old l, so a is stepped before l.
    let a = null;
    while (l !== null) {
      a = cons(l.car, a);
      l = l.cdr.cdr;
    }
    return a;
  }

  const count = read();
  const input1 = read();
  const output = read();
  const ll = createN(hide(count, input1));
  return {
    name: `diviter:${input1}:${count}`,
    count,
    thunk: () => iterativeDiv2(ll),
    ok: (result) => equal(length(result), output)
  };
};
