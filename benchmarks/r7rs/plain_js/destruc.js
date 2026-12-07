/** `destruc` (`src/destruc.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).destruc = (read) => {
  const { hide, cons, length, equal } = PlainScheme;

  function appendToTail(x, y) {
    if (x === null) return y;
    // The named `let`, a loop.
    let a = x;
    let b = x.cdr;
    while (b !== null) {
      a = b;
      b = b.cdr;
    }
    a.cdr = y;
    return x;
  }

  function destructive(n, m) {
    // The `do`s, loops.
    let a = null;
    for (let i = 10; i !== 0; i = i - 1) a = cons(null, a);
    const l = a;
    for (let i = n; i !== 0; i = i - 1) {
      if (l.car === null) {
        // The `do`'s own `l`, which shadows the outer one in the Scheme.
        for (let ll = l; ll !== null; ll = ll.cdr) {
          if (ll.car === null) ll.car = cons(null, null);
          let a = null;
          for (let j = m; j !== 0; j = j - 1) a = cons(null, a);
          appendToTail(ll.car, a);
        }
      } else {
        for (let l1 = l, l2 = l.cdr; l2 !== null; l1 = l1.cdr, l2 = l2.cdr) {
          // `set-cdr!`'s first argument: the pair halfway along (car l2), the cars before it set to i.
          let a = l2.car;
          for (let j = Math.trunc(length(l2.car) / 2); j !== 0; j = j - 1) {
            a.car = i;
            a = a.cdr;
          }
          // Its second: (car l1) cut halfway, the cars of its first half set to i, and its second
          // half. The `do` here names its pair `a` too; `b` keeps the first one in scope.
          let rest;
          const n = Math.trunc(length(l1.car) / 2);
          if (n === 0) {
            l1.car = null;
            rest = l1.car;
          } else {
            let b = l1.car;
            for (let j = n; j !== 1; j = j - 1) {
              b.car = i;
              b = b.cdr;
            }
            const x = b.cdr;
            b.cdr = null;
            rest = x;
          }
          a.cdr = rest;
        }
      }
    }
    return l;
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `destruc:${input1}:${input2}:${count}`,
    count,
    thunk: () => destructive(hide(count, input1), hide(count, input2)),
    ok: (result) => equal(result, output)
  };
};
