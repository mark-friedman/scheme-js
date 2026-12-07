/** `matrix` (`src/matrix.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).matrix = (read) => {
  const { hide, cons, datum, length, reverse, map, map2, equal } = PlainScheme;

  // Names: a `?` is dropped (`maximal?` is `maximal`), except `coef-zero?`, `isCoefZero` beside
  // the value `coef-zero`; `->` is `To`; the variable `in`, a JavaScript keyword, is `rest`. The
  // program names most of its named `let`s `_-*-` or `_-**-`; one that is a function here is
  // given a name saying what it walks.

  // The quoted constants: the messages a permutation generator answers.
  const NOW = datum('now');
  const BROTHER = datum('brother');
  const CHILD = datum('child');
  const PUKE = datum('puke');

  // The procedure `cdr`, which the program passes to `map`.
  const cdr = (pair) => pair.cdr;

  // ---------------------------------------------------------------------------
  // R6RS div and mod
  // ---------------------------------------------------------------------------

  // `exact-integer?` is `Number.isInteger`: exactness is dropped, and every number here is an
  // integer.
  function div(x, y) {
    if (Number.isInteger(x) && Number.isInteger(y) && x >= 0) return Math.trunc(x / y);
    if (y < 0) {
      // x < 0, y < 0
      const q = Math.trunc(x / y);
      const r = x - q * y;
      return r === 0 ? q : q + 1;
    }
    // x < 0, y > 0
    const q = Math.trunc(x / y);
    const r = x - q * y;
    return r === 0 ? q : q - 1;
  }

  function mod(x, y) {
    if (Number.isInteger(x) && Number.isInteger(y) && x >= 0) return x % y;
    if (y < 0) {
      // x < 0, y < 0
      const q = Math.trunc(x / y);
      const r = x - q * y;
      return r === 0 ? 0 : r - y;
    }
    // x < 0, y > 0
    const q = Math.trunc(x / y);
    const r = x - q * y;
    return r === 0 ? 0 : r + y;
  }

  // Chez-Scheme compatibility stuff: a box is a pair.
  function chezBox(x) {
    return cons(x, null);
  }
  function chezUnbox(x) {
    return x.car;
  }
  function chezSetBox(x, y) {
    x.car = y;
  }

  // ---------------------------------------------------------------------------
  // Maximal matrices
  // ---------------------------------------------------------------------------

  // Whether a matrix with entries in {+1, -1}, its first row all +1's, is maximal among those
  // obtained from it by reordering rows and columns and negating subsets of them (the Scheme's
  // own comment says how they are compared).
  function maximal(mat) {
    // The named let `pick-first-row`, a loop.
    let firstRowPerm = genPerms(mat);
    for (;;) {
      if (firstRowPerm === false) return true;
      if (zunda(firstRowPerm, mat) === false) return false;
      firstRowPerm = firstRowPerm(BROTHER);
    }
  }

  function zunda(firstRowPerm, mat) {
    const firstRow = firstRowPerm(NOW);
    const numberOfCols = length(firstRow);
    const makeRowToFunc = (ifEqual, ifDifferent) => (row) => {
      // `(make-vector number-of-cols)`, its contents unspecified, all set below before they are
      // read; filled first, as `make-vector` fills a new vector, so that the array has no holes.
      const vec = new Array(numberOfCols).fill(undefined);
      for (let i = 0, first = firstRow; i !== numberOfCols; i = i + 1, first = first.cdr, row = row.cdr) {
        vec[i] = first.car === row.car ? ifEqual : ifDifferent;
      }
      return (i) => vec[i];
    };
    mat = mat.cdr;
    return zebra(firstRowPerm(CHILD), makeRowToFunc(1, -1), makeRowToFunc(-1, 1), mat, numberOfCols);
  }

  function zebra(rowPerm, rowToFuncPlus, rowToFuncMinus, mat, numberOfCols) {
    // The named let `_-*-`: called again from the continuations it passes to `zulu`, so a
    // function. Its tail call of itself, to the next brother, is a jump; its calls from the
    // continuations stay calls. A continuation reads `rowPerm` before the jump replaces it:
    // `zulu` calls it, if at all, before returning, and keeps no hold of it.
    function rows(rowPerm, mat, partitions) {
      for (;;) {
        if (rowPerm === false) return true;
        if (zulu(mat.car, rowToFuncPlus(rowPerm(NOW)), partitions,
          (newPartitions) => rows(rowPerm(CHILD), mat.cdr, newPartitions)) === false) return false;
        if (zulu(mat.car, rowToFuncMinus(rowPerm(NOW)), partitions,
          (newPartitions) => rows(rowPerm(CHILD), mat.cdr, newPartitions)) === false) return false;
        const newRowPerm = rowPerm(BROTHER);
        if (newRowPerm === false) return true;
        rowPerm = newRowPerm;
      }
    }
    return rows(rowPerm, mat, cons(miota(numberOfCols), null));
  }

  // The `let` around the `lambda`, so that `cons-if-not-null` is made once.
  const zulu = (() => {
    const consIfNotNull = (lhs, rhs) => (lhs === null ? rhs : cons(lhs, rhs));
    return function zulu(oldRow, newRowFunc, partitions, equalCont) {
      // The named lets `_-*-` (over the partitions), `_-split-` inside it and `_-minus-` inside
      // that are loops, `_-minus-`'s tail call of `_-*-` a `continue` of the outermost. Each
      // binds `old-row` afresh to the value the one around it has reached, so one variable
      // serves the three.
      let pIn = partitions;
      let revPOut = null;
      eachPartition: for (;;) {
        let partition = pIn.car;
        let plus = null;
        let minus = null;
        for (;;) {
          if (partition === null) {
            let m = minus;
            for (;;) {
              if (m === null) {
                revPOut = consIfNotNull(minus, consIfNotNull(plus, revPOut));
                pIn = pIn.cdr;
                if (pIn === null) return equalCont(reverse(revPOut));
                continue eachPartition;
              }
              if (oldRow.car === 1) return true;
              oldRow = oldRow.cdr;
              m = m.cdr;
            }
          }
          const next = partition.car;
          switch (newRowFunc(next)) {
            case 1:
              if (oldRow.car !== 1) return false;
              partition = partition.cdr;
              oldRow = oldRow.cdr;
              plus = cons(next, plus);
              break;
            case -1:
              partition = partition.cdr;
              minus = cons(next, minus);
              break;
            default:
              // A `case` with no `else` and no clause chosen: unspecified.
              return undefined;
          }
        }
      }
    };
  })();

  function all(ok, lst) {
    // The named let `_-*-`, a loop.
    for (;;) {
      if (lst === null) return true;
      if (ok(lst.car) === false) return false;
      lst = lst.cdr;
    }
  }

  // A generator of the permutations of a list: false when there are none, otherwise a procedure
  // answering the messages `now`, `brother`, `child` and `puke`.
  function genPerms(objects) {
    // The named let `_-*-`: called again from the procedure it returns, so a function.
    function perms(zuluFuture, past) {
      if (zuluFuture === null) return false;
      return (msg) => {
        switch (msg) {
          case NOW:
            return zuluFuture.car;
          case BROTHER:
            return perms(zuluFuture.cdr, cons(zuluFuture.car, past));
          case CHILD:
            return genPerms(fold(past, cons, zuluFuture.cdr));
          case PUKE:
            return cons(zuluFuture.car, fold(past, cons, zuluFuture.cdr));
          default:
            throw new Error(`gen-perms: Bad msg: ${msg.name ?? msg}`);
        }
      };
    }
    return perms(objects, null);
  }

  function fold(lst, folder, state) {
    // The named let `_-*-`, a loop.
    for (;;) {
      if (lst === null) return state;
      state = folder(lst.car, state);
      lst = lst.cdr;
    }
  }

  function miota(len) {
    // The named let `_-*-`, whose one call of itself is not a tail call: a recursive function.
    function from(i) {
      return i === len ? null : cons(i, from(i + 1));
    }
    return from(0);
  }

  function procToVector(size, proc) {
    // `(make-vector size)`, its contents unspecified, all set below before they are read; filled
    // first, as `make-vector` fills a new vector, so that the array has no holes.
    const res = new Array(size).fill(undefined);
    for (let i = 0; i !== size; i = i + 1) res[i] = proc(i);
    return res;
  }

  // ---------------------------------------------------------------------------
  // Linear algebra over Z/pZ
  // ---------------------------------------------------------------------------

  // Given a prime number P, a procedure which, given a `maker` procedure, calls it on the
  // operations of the field Z/PZ.
  function makeModular(modulus) {
    const reduce = (x) => mod(x, modulus);
    const isCoefZero = (x) => reduce(x) === 0;
    const coefPlus = (x, y) => reduce(x + y);
    const coefNegate = (x) => reduce(-x);
    // `coef-recip`'s inverses come from `extended-gcd` unreduced, some negative, so `x * y` is -0
    // where the Scheme's exact product is 0; left as JavaScript computes it.
    const coefTimes = (x, y) => reduce(x * y);
    // The `let` binding `inverses` around `coef-recip`'s `lambda`, written as a constant beside it.
    const inverses = procToVector(modulus - 1,
      (i) => extendedGcd(i + 1, modulus, (gcd, inverse, ignore) => inverse));
    const coefRecip = (x) => {
      x = reduce(x);
      return inverses[x - 1];
    };
    return (maker) => maker(0, 1, isCoefZero, coefPlus, coefNegate, coefTimes, coefRecip);
  }

  // The extended Euclidean algorithm: `extendedGcd(a, b, cont)` returns `cont(gcd, aCoef, bCoef)`,
  // where gcd = aCoef * a + bCoef * b. The `let` around the `lambda`, so that `n->sgn/abs` is
  // made once.
  const extendedGcd = (() => {
    // The Scheme's `cons` where `cont` is meant, kept: no argument here is negative.
    const nToSgnAbs = (x, cont) => (x >= 0 ? cont(1, x) : cons(-1, -x));
    return function extendedGcd(a, b, cont) {
      return nToSgnAbs(a, (pA, p) => nToSgnAbs(b, (qB, q) => {
        // The named let `_-*-`, a loop over the variables it rebinds, `p`, `p-a`, `q` and `q-b`
        // starting as the continuations' arguments.
        let pB = 0;
        let qA = 0;
        for (;;) {
          if (q === 0) return cont(p, pA, pB);
          const mult = div(p, q);
          const nextQ = p - mult * q;
          const nextQA = pA - mult * qA;
          const nextQB = pB - mult * qB;
          p = q;
          pA = qA;
          pB = qB;
          q = nextQ;
          qA = nextQA;
          qB = nextQB;
        }
      }));
    };
  })();

  // Given the elements and operations of the base field, a procedure that computes the
  // row-reduced form of a matrix (a list of rows) over that field.
  function makeRowReduce(coefZero, coefOne, isCoefZero, coefPlus, coefNegate, coefTimes, coefRecip) {
    return (mat) => {
      // The named let `_-*-`, whose calls of itself are none of them tail calls: a recursive
      // function.
      function reduceRows(mat) {
        if (mat === null || mat.car === null) return null;
        // The named let `_-**-`, a loop.
        let rest = mat;
        let out = null;
        for (;;) {
          if (rest === null) return map((x) => cons(coefZero, x), reduceRows(out));
          const prow = rest.car;
          const pivot = prow.car;
          const prest = prow.cdr;
          rest = rest.cdr;
          if (isCoefZero(pivot)) {
            out = cons(prest, out);
            continue;
          }
          const mult = coefRecip(pivot);
          const zapRow = map((x) => coefTimes(mult, x), prest);
          return cons(cons(coefOne, zapRow),
            map((x) => cons(coefZero, x),
              reduceRows(fold(rest, (row, mat) => {
                const firstCol = row.car;
                const restRow = row.cdr;
                let reduced;
                if (isCoefZero(firstCol)) {
                  reduced = restRow;
                } else {
                  const mult = coefNegate(firstCol);
                  reduced = map2((f, z) => coefPlus(f, coefTimes(mult, z)), restRow, zapRow);
                }
                return cons(reduced, mat);
              }, out))));
        }
      }
      return reduceRows(mat);
    };
  }

  // Given the elements and operations of the base field, a curried procedure that, given a
  // matrix and then a vector (a list), tests whether the vector is in the matrix's row space.
  function makeInRowSpace(coefZero, coefOne, isCoefZero, coefPlus, coefNegate, coefTimes, coefRecip) {
    const rowReduce = makeRowReduce(coefZero, coefOne, isCoefZero, coefPlus, coefNegate, coefTimes, coefRecip);
    return (mat) => {
      const reducedMat = rowReduce(mat);
      return (row) => {
        // The named let `_-*-`, a loop over `row` and `mat`, `mat` starting as the reduced matrix.
        let mat = reducedMat;
        for (;;) {
          if (row === null) return true;
          const rFirst = row.car;
          const rRest = row.cdr;
          if (isCoefZero(rFirst)) {
            row = rRest;
            mat = map(cdr, mat === null || isCoefZero(mat.car.car) ? mat : mat.cdr);
          } else if (mat === null) {
            return false;
          } else {
            const zapRow = mat.car;
            const zFirst = zapRow.car;
            const zRest = zapRow.cdr;
            mat = mat.cdr;
            if (isCoefZero(zFirst)) return false;
            const mult = coefNegate(rFirst);
            row = map2((r, z) => coefPlus(r, coefTimes(mult, z)), rRest, zRest);
            mat = map(cdr, mat);
          }
        }
      };
    };
  }

  // Given a prime, a procedure that takes integer matrices and returns their row-reduced form
  // modulo the prime.
  function makeModularRowReduce(modulus) {
    return makeModular(modulus)(makeRowReduce);
  }

  function makeModularInRowSpace(modulus) {
    return makeModular(modulus)(makeInRowSpace);
  }

  // ---------------------------------------------------------------------------
  // Usual utilities
  // ---------------------------------------------------------------------------

  // Given a bound, a prime greater than the bound.
  function findPrime(bound) {
    const primes = cons(2, null);
    const last = chezBox(primes);
    const isNextPrime = (trial) => {
      // The named let `_-*-`, a loop over `primes`, starting at the whole list.
      let ps = primes;
      for (;;) {
        if (ps === null) return true;
        const p = ps.car;
        if (trial < p * p) return true;
        if (mod(trial, p) === 0) return false;
        ps = ps.cdr;
      }
    };
    if (2 > bound) return 2;
    // The named let `_-*-`, a loop.
    let trial = 3;
    for (;;) {
      if (isNextPrime(trial)) {
        const entry = cons(trial, null);
        chezUnbox(last).cdr = entry;
        chezSetBox(last, entry);
        if (trial > bound) return trial;
      }
      trial = trial + 2;
    }
  }

  // Given the size of a square matrix of +1's and -1's, an upper bound on its determinant.
  function detUpperBound(size) {
    const mainPart = size ** div(size, 2);
    if (size % 2 === 0) return mainPart;
    let i = 0;
    while (!(i * i >= size)) i = i + 1;
    return mainPart * i;
  }

  // Fold over all maximal matrices.
  function go(numberOfCols, invSize, folder, state) {
    const inRowSpace = makeModularInRowSpace(findPrime(detUpperBound(invSize)));
    const makeTester = (mat) => {
      const oldMat = mat.cdr;
      const newRow = mat.car;
      const tests = foldOverSubsOfSize(oldMat, invSize - 2,
        (sub, tests) => cons(inRowSpace(cons(newRow, sub)), tests), null);
      return (row) => {
        // The named let `_-*-`, a loop.
        let rest = tests;
        for (;;) {
          if (rest === null) return false;
          const found = rest.car(row);
          if (found !== false) return found;
          rest = rest.cdr;
        }
      };
    };
    // All rows starting with +1, in decreasing order.
    const allRows = fold(foldOverRows(numberOfCols - 1, cons, null), (row, rows) => cons(cons(1, row), rows), null);
    // The named let `_-*-`: it calls itself only from inside `_-**-`, never in tail position, so a
    // recursive function.
    function grow(numberOfRows, revMat, possibleFuture, state) {
      let zuluFuture = removeInOrder(numberOfRows < invSize ? inRowSpace(revMat) : makeTester(revMat), possibleFuture);
      if (zuluFuture === null) return folder(reverse(revMat), state);
      // The named let `_-**-`, a loop, rebinding `zulu-future` and `state`.
      for (;;) {
        if (zuluFuture === null) return state;
        const restOfFuture = zuluFuture.cdr;
        const first = zuluFuture.car;
        const newRevMat = cons(first, revMat);
        state = maximal(reverse(newRevMat)) ? grow(numberOfRows + 1, newRevMat, restOfFuture, state) : state;
        zuluFuture = restOfFuture;
      }
    }
    return grow(1, cons(allRows.car, null), allRows.cdr, state);
  }

  function goFolder(mat, bsizeBlenBlist) {
    const bsize = bsizeBlenBlist.car;
    const size = length(mat);
    if (size < bsize) return bsizeBlenBlist;
    const blen = bsizeBlenBlist.cdr.car;
    const blist = bsizeBlenBlist.cdr.cdr;
    if (size === bsize) {
      const newBlen = blen + 1;
      let rest;
      if (newBlen < 3000) rest = cons(mat, blist);
      else if (newBlen === 3000) rest = cons('...', blist);
      else rest = blist;
      return cons(bsize, cons(newBlen, rest));
    }
    return cons(size, cons(1, cons(mat, null)));
  }

  function reallyGo(numberOfCols, invSize) {
    return go(numberOfCols, invSize, goFolder, cons(-1, cons(-1, null))).cdr.cdr;
  }

  function removeInOrder(remove, lst) {
    return reverse(fold(lst, (e, lst) => (remove(e) !== false ? lst : cons(e, lst)), null));
  }

  // Folds over rows in lexical order (large to small). Its tail call of itself is a jump; its
  // other call of itself stays a call.
  function foldOverRows(numberOfCols, folder, state) {
    for (;;) {
      if (numberOfCols === 0) return folder(null, state);
      // The closures made here capture this pass's own `folder`, as each Scheme call binds its
      // own: the jump replaces `folder` with one of them.
      const passFolder = folder;
      const nextFolder = (tail, state) => passFolder(cons(-1, tail), state);
      const nextState = foldOverRows(numberOfCols - 1, (tail, state) => passFolder(cons(1, tail), state), state);
      numberOfCols = numberOfCols - 1;
      folder = nextFolder;
      state = nextState;
    }
  }

  // Fold over subsets of a given size.
  function foldOverSubsOfSize(universe, size, folder, state) {
    const usize = length(universe);
    if (usize < size) return state;
    // The named let `_-*-`: it calls itself other than in tail position, so a function. Its tail
    // call of itself is a jump, passing `size` and `folder` on unchanged; its other call of itself
    // stays a call.
    function subs(size, universe, folder, csize, state) {
      for (;;) {
        if (csize === 0) return folder(universe, state);
        if (size === 0) return folder(null, state);
        const firstU = universe.car;
        const restU = universe.cdr;
        const nextState = subs(size - 1, restU, (tail, state) => folder(cons(firstU, tail), state), csize, state);
        universe = restU;
        csize = csize - 1;
        state = nextState;
      }
    }
    return subs(size, universe, folder, usize - size, state);
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `matrix:${input1}:${input2}:${count}`,
    count,
    thunk: () => reallyGo(hide(count, input1), hide(count, input2)),
    ok: (result) => equal(result, output)
  };
};
