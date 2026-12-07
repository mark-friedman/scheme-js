/** `paraffins` (`src/paraffins.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).paraffins = (read) => {
  const { hide, length, cons, datum } = PlainScheme;

  // The quoted constants, built once as the program loads.
  const H_LIST = datum('(H)');
  const C = datum('C');
  const BCP = datum('BCP');
  const CCP = datum('CCP');

  // The named `let`s of `gen`'s three generators call themselves only outside tail position --
  // in the binding of the `let` inside them, or as an argument of `cons` -- so each is a
  // recursion: an arrow function made where its `let` is, after the test of the `let` around it,
  // as the Scheme makes the closure there. Each binds `lst` afresh from the call of the one
  // around it, which runs before it starts.
  function gen(n) {
    const nHalf = Math.trunc(n / 2); // `n/2`
    const radicals = new Array(nHalf + 1).fill(H_LIST);

    function radsOfSize(n) {
      const loop1 = (ps, lst) => {
        if (ps === null) return lst;
        const p = ps.car;
        const nc1 = p[0];
        const nc2 = p[1];
        const nc3 = p[2];
        const loop2 = (rads1, lst) => {
          if (rads1 === null) return lst;
          const loop3 = (rads2, lst) => {
            if (rads2 === null) return lst;
            const loop4 = (rads3, lst) => {
              if (rads3 === null) return lst;
              return cons([C, rads1.car, rads2.car, rads3.car], loop4(rads3.cdr, lst));
            };
            return loop4(nc2 === nc3 ? rads2 : radicals[nc3], loop3(rads2.cdr, lst));
          };
          return loop3(nc1 === nc2 ? rads1 : radicals[nc2], loop2(rads1.cdr, lst));
        };
        return loop2(radicals[nc1], loop1(ps.cdr, lst));
      };
      return loop1(threePartitions(n - 1), null);
    }

    function bcpGenerator(j) {
      if (j % 2 !== 0) return null;
      const loop1 = (rads1, lst) => {
        if (rads1 === null) return lst;
        const loop2 = (rads2, lst) => {
          if (rads2 === null) return lst;
          return cons([BCP, rads1.car, rads2.car], loop2(rads2.cdr, lst));
        };
        return loop2(rads1, loop1(rads1.cdr, lst));
      };
      return loop1(radicals[Math.trunc(j / 2)], null);
    }

    function ccpGenerator(j) {
      const loop1 = (ps, lst) => {
        if (ps === null) return lst;
        const p = ps.car;
        const nc1 = p[0];
        const nc2 = p[1];
        const nc3 = p[2];
        const nc4 = p[3];
        const loop2 = (rads1, lst) => {
          if (rads1 === null) return lst;
          const loop3 = (rads2, lst) => {
            if (rads2 === null) return lst;
            const loop4 = (rads3, lst) => {
              if (rads3 === null) return lst;
              const loop5 = (rads4, lst) => {
                if (rads4 === null) return lst;
                return cons([CCP, rads1.car, rads2.car, rads3.car, rads4.car], loop5(rads4.cdr, lst));
              };
              return loop5(nc3 === nc4 ? rads3 : radicals[nc4], loop4(rads3.cdr, lst));
            };
            return loop4(nc2 === nc3 ? rads2 : radicals[nc3], loop3(rads2.cdr, lst));
          };
          return loop3(nc1 === nc2 ? rads1 : radicals[nc2], loop2(rads1.cdr, lst));
        };
        return loop2(radicals[nc1], loop1(ps.cdr, lst));
      };
      return loop1(fourPartitions(j - 1), null);
    }

    // The named `let`, a loop.
    for (let i = 1; ; i = i + 1) {
      if (i > nHalf) return [bcpGenerator(n), ccpGenerator(n)];
      radicals[i] = radsOfSize(i);
    }
  }

  // The named `let`s, nested loops: loop2 binds `lst` afresh from loop1's and ends by continuing
  // loop1 with its own, so one variable serves the two.
  function threePartitions(m) {
    let lst = null;
    for (let nc1 = Math.trunc(m / 3); !(nc1 < 0); nc1 = nc1 - 1) {
      for (let nc2 = Math.trunc((m - nc1) / 2); !(nc2 < nc1); nc2 = nc2 - 1) {
        lst = cons([nc1, nc2, m - (nc1 + nc2)], lst);
      }
    }
    return lst;
  }

  // The named `let`s, nested loops, each inner one ending by continuing the one around it with
  // its own `lst`, so one variable serves the three.
  function fourPartitions(m) {
    let lst = null;
    for (let nc1 = Math.trunc(m / 4); !(nc1 < 0); nc1 = nc1 - 1) {
      for (let nc2 = Math.trunc((m - nc1) / 3); !(nc2 < nc1); nc2 = nc2 - 1) {
        const start = Math.max(nc2, Math.trunc((m + 1) / 2) - (nc1 + nc2));
        for (let nc3 = Math.trunc((m - (nc1 + nc2)) / 2); !(nc3 < start); nc3 = nc3 - 1) {
          lst = cons([nc1, nc2, nc3, m - (nc1 + (nc2 + nc3))], lst);
        }
      }
    }
    return lst;
  }

  function nb(n) {
    const x = gen(n);
    return length(x[0]) + length(x[1]);
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `paraffins:${input1}:${count}`,
    count,
    thunk: () => nb(hide(count, input1)),
    ok: (result) => result === output
  };
};
