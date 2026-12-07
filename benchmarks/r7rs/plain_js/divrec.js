/** `divrec` (`src/divrec.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).divrec = (read) => {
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

  function recursiveDiv2(l) {
    return l === null ? null : cons(l.car, recursiveDiv2(l.cdr.cdr));
  }

  const count = read();
  const input1 = read();
  const output = read();
  const ll = createN(hide(count, input1));
  return {
    name: `divrec:${input1}:${count}`,
    count,
    thunk: () => recursiveDiv2(ll),
    ok: (result) => equal(length(result), output)
  };
};
