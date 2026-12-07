/** `simplex` (`src/simplex.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).simplex = (read) => {
  const { hide, cons, equal } = PlainScheme;

  // The program's numbers: the matrix's are flonums from the start, and every
  // exact integer is an index or a count that never meets one in arithmetic,
  // so dropping exactness changes no result.

  function matrixRows(a) {
    return a.length;
  }

  function matrixColumns(a) {
    return a[0].length;
  }

  function matrixRef(a, i, j) {
    return a[i][j];
  }

  // `matrix-set!`.
  function matrixSet(a, i, j, x) {
    a[i][j] = x;
  }

  function complain() {
    throw new Error("This shouldn't happen");
  }

  // The Scheme's `?` names drop the `?`: `one?` is `one`, `pass2?` `pass2`,
  // `flag?` `flag`, `abs?` `abs`.
  function simplex(a, m1, m2, m3) {
    const epsilon = 0.000001;
    if (!(m1 >= 0 && m2 >= 0 && m3 >= 0 && matrixRows(a) === m1 + m2 + m3 + 2)) complain();
    const m12 = m1 + m2 + 1;
    const m = matrixRows(a) - 2;
    const n = matrixColumns(a) - 1;
    const l1 = new Array(n).fill(undefined);
    const l2 = new Array(m).fill(undefined);
    const l3 = new Array(m2).fill(undefined);
    let nl1 = n;
    const iposv = new Array(m).fill(undefined);
    const izrov = new Array(n).fill(undefined);
    let ip = 0;
    let kp = 0;
    let bmax = 0.0;
    let one = false;
    let pass2 = true;

    function simp1(mm, abs) {
      kp = l1[0];
      bmax = matrixRef(a, mm, kp);
      for (let k = 1; !(k >= nl1); k = k + 1) {
        if ((abs
          ? Math.abs(matrixRef(a, mm, l1[k])) - Math.abs(bmax)
          : matrixRef(a, mm, l1[k]) - bmax) > 0) {
          kp = l1[k];
          bmax = matrixRef(a, mm, l1[k]);
        }
      }
    }

    function simp2() {
      ip = 0;
      let q1 = 0.0;
      let flag = false;
      for (let i = 0; i !== m; i = i + 1) {
        if (flag) {
          if (matrixRef(a, l2[i], kp) < -epsilon) {
            const q = -matrixRef(a, l2[i], 0) / matrixRef(a, l2[i], kp);
            if (q < q1) {
              ip = l2[i];
              q1 = q;
            } else if (q === q1) {
              let qp = 0.0;
              let q0 = 0.0;
              // The named `let`, a loop.
              let k = 1;
              while (k <= n) {
                qp = -matrixRef(a, ip, k) / matrixRef(a, ip, kp);
                q0 = -matrixRef(a, l2[i], k) / matrixRef(a, l2[i], kp);
                if (!(q0 === qp)) break;
                k = k + 1;
              }
              if (q0 < qp) ip = l2[i];
            }
          }
        } else if (matrixRef(a, l2[i], kp) < -epsilon) {
          q1 = -matrixRef(a, l2[i], 0) / matrixRef(a, l2[i], kp);
          ip = l2[i];
          flag = true;
        }
      }
    }

    function simp3(one) {
      const piv = 1 / matrixRef(a, ip, kp);
      for (let ii = 0; ii !== m + (one ? 2 : 1); ii = ii + 1) {
        if (!(ii === ip)) {
          matrixSet(a, ii, kp, piv * matrixRef(a, ii, kp));
          for (let kk = 0; kk !== n + 1; kk = kk + 1) {
            if (!(kk === kp)) {
              matrixSet(a, ii, kk, matrixRef(a, ii, kk) - matrixRef(a, ip, kk) * matrixRef(a, ii, kp));
            }
          }
        }
      }
      for (let kk = 0; kk !== n + 1; kk = kk + 1) {
        if (!(kk === kp)) matrixSet(a, ip, kk, -piv * matrixRef(a, ip, kk));
      }
      matrixSet(a, ip, kp, piv);
    }

    for (let k = 0; k !== n; k = k + 1) {
      l1[k] = k + 1;
      izrov[k] = k;
    }
    for (let i = 0; i !== m; i = i + 1) {
      if (matrixRef(a, i + 1, 0) < 0) complain();
      l2[i] = i + 1;
      iposv[i] = n + i;
    }
    for (let i = 0; i !== m2; i = i + 1) l3[i] = true;
    if (m2 + m3 > 0) {
      for (let k = 0; k !== n + 1; k = k + 1) {
        // The `do` loop: `sum`'s step reads the old `i`, so `i` is stepped last.
        let i = m1 + 1;
        let sum = 0.0;
        while (!(i > m)) {
          sum = sum + matrixRef(a, i, k);
          i = i + 1;
        }
        matrixSet(a, m + 1, k, -sum);
      }
      // The named `let`, a loop, going round again while `one` is true.
      for (;;) {
        simp1(m + 1, false);
        if (bmax <= epsilon) {
          if (matrixRef(a, m + 1, 0) < -epsilon) {
            pass2 = false;
          } else if (matrixRef(a, m + 1, 0) <= epsilon) {
            // The inner named `let`, a loop.
            let ip1 = m12;
            for (;;) {
              if (ip1 <= m) {
                if (iposv[ip1 - 1] === ip + n - 1) {
                  simp1(ip1, true);
                  if (bmax > 0) {
                    ip = ip1;
                    one = true;
                    break;
                  }
                }
                ip1 = ip1 + 1;
              } else {
                for (let i = m1 + 1; !(i >= m12); i = i + 1) {
                  if (l3[i - (m1 + 1)]) {
                    for (let k = 0; k !== n + 1; k = k + 1) matrixSet(a, i, k, -matrixRef(a, i, k));
                  }
                }
                break;
              }
            }
          } else {
            simp2();
            if (ip === 0) pass2 = false;
            else one = true;
          }
        } else {
          simp2();
          if (ip === 0) pass2 = false;
          else one = true;
        }
        if (!one) break;
        one = false;
        simp3(true);
        if (iposv[ip - 1] >= n + m12 - 1) {
          // The named `let`, a loop.
          let k = 0;
          while (k < nl1 && !(kp === l1[k])) k = k + 1;
          nl1 = nl1 - 1;
          for (let is = k; !(is >= nl1); is = is + 1) l1[is] = l1[is + 1];
          matrixSet(a, m + 1, kp, matrixRef(a, m + 1, kp) + 1.0);
          for (let i = 0; i !== m + 2; i = i + 1) matrixSet(a, i, kp, -matrixRef(a, i, kp));
        } else if (iposv[ip - 1] >= n + m1 && l3[iposv[ip - 1] - (m1 + n)]) {
          l3[iposv[ip - 1] - (m1 + n)] = false;
          matrixSet(a, m + 1, kp, matrixRef(a, m + 1, kp) + 1.0);
          for (let i = 0; i !== m + 2; i = i + 1) matrixSet(a, i, kp, -matrixRef(a, i, kp));
        }
        const t = izrov[kp - 1];
        izrov[kp - 1] = iposv[ip - 1];
        iposv[ip - 1] = t;
      }
    }
    if (!pass2) return false;
    // The named `let`, a loop.
    for (;;) {
      simp1(0, false);
      if (bmax > 0) {
        simp2();
        if (ip === 0) return true;
        simp3(false);
        const t = izrov[kp - 1];
        izrov[kp - 1] = iposv[ip - 1];
        iposv[ip - 1] = t;
      } else {
        return cons(iposv, cons(izrov, null));
      }
    }
  }

  // `input` is not used, as in the Scheme. Each call makes a new matrix. Its rows whose every
  // flonum is integral are written as a JavaScript programmer would write them, `740.0` and `0.0`,
  // which V8 holds as small integers: those rows begin as arrays of small integers and become
  // arrays of doubles as the algorithm writes fractions into them, about 15% of the run (begun as
  // doubles, 0.191 s for 300,000 runs against 0.225).
  function test(input) {
    return simplex([
      [0.0, 1.0, 1.0, 3.0, -0.5],
      [740.0, -1.0, 0.0, -2.0, 0.0],
      [0.0, 0.0, -2.0, 0.0, 7.0],
      [0.5, 0.0, -1.0, 1.0, -2.0],
      [9.0, -1.0, -1.0, -1.0, -1.0],
      [0.0, 0.0, 0.0, 0.0, 0.0]
    ], 2, 1, 1);
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `simplex:${count}`,
    count,
    thunk: () => test(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
