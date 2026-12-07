/** `deriv` (`src/deriv.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).deriv = (read) => {
  const { Pair, hide, cons, map, equal, datum } = PlainScheme;

  // The quoted symbols, built once as the program loads.
  const PLUS = datum('+');
  const MINUS = datum('-');
  const TIMES = datum('*');
  const DIVIDE = datum('/');
  const X = datum('x');

  function deriv(a) {
    if (!(a instanceof Pair)) return a === X ? 1 : 0;
    if (a.car === PLUS) return cons(PLUS, map(deriv, a.cdr));
    if (a.car === MINUS) return cons(MINUS, map(deriv, a.cdr));
    if (a.car === TIMES) {
      return cons(TIMES,
        cons(a,
          cons(cons(PLUS, map((a) => cons(DIVIDE, cons(deriv(a), cons(a, null))), a.cdr)),
            null)));
    }
    if (a.car === DIVIDE) {
      return cons(MINUS,
        cons(cons(DIVIDE, cons(deriv(a.cdr.car), cons(a.cdr.cdr.car, null))),
          cons(cons(DIVIDE,
            cons(a.cdr.car,
              cons(cons(TIMES, cons(a.cdr.cdr.car, cons(a.cdr.cdr.car, cons(deriv(a.cdr.cdr.car), null)))),
                null))),
          null)));
    }
    throw new Error('No derivation method available');
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `deriv:${count}`,
    count,
    thunk: () => deriv(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
