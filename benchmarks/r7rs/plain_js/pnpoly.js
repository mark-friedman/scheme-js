/** `pnpoly` (`src/pnpoly.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).pnpoly = (read) => {
  const { hide, fromArray, toArray } = PlainScheme;

  function ptInPoly2(xp, yp, x, y) {
    // The named `let`, a loop. Both continuations give j the old i, so j is stepped before i.
    let c = false;
    let i = xp.length - 1;
    let j = 0;
    while (!(i < 0)) {
      if (((yp[i] > y || y >= yp[j]) && (yp[j] > y || y >= yp[i]))
        || x >= xp[i] + ((xp[j] - xp[i]) * (y - yp[i])) / (yp[j] - yp[i])) {
        j = i;
        i = i - 1;
      } else {
        c = !c;
        j = i;
        i = i - 1;
      }
    }
    return c;
  }

  function run(input1, input2) {
    let count = 0;
    // `(list->vector (vector->list input))`: a copy of each vector by way of a list.
    const xp = toArray(fromArray(input1));
    const yp = toArray(fromArray(input2));
    if (ptInPoly2(xp, yp, 0.5, 0.5)) count = count + 1;
    if (ptInPoly2(xp, yp, 0.5, 1.5)) count = count + 1;
    if (ptInPoly2(xp, yp, -0.5, 1.5)) count = count + 1;
    if (ptInPoly2(xp, yp, 0.75, 2.25)) count = count + 1;
    if (ptInPoly2(xp, yp, 0.0, 2.01)) count = count + 1;
    if (ptInPoly2(xp, yp, -0.5, 2.5)) count = count + 1;
    if (ptInPoly2(xp, yp, -1.0, -0.5)) count = count + 1;
    if (ptInPoly2(xp, yp, -1.5, 0.5)) count = count + 1;
    if (ptInPoly2(xp, yp, -2.25, -1.0)) count = count + 1;
    if (ptInPoly2(xp, yp, 0.5, -0.25)) count = count + 1;
    if (ptInPoly2(xp, yp, 0.5, -1.25)) count = count + 1;
    if (ptInPoly2(xp, yp, -0.5, -2.5)) count = count + 1;
    return count;
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `pnpoly:${count}`,
    count,
    thunk: () => run(hide(count, input1), hide(count, input2)),
    ok: (result) => typeof result === 'number' && result === output
  };
};
