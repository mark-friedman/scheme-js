/** `mazefun` (`src/mazefun.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).mazefun = (read) => {
  const { hide, cons, length, append, map, member, equal, datum } = PlainScheme;

  // The quoted constants, built once as the program loads.
  const UNDERSCORE = datum('_');
  const STAR = datum('*');
  const ERROR = datum('error');

  // The Scheme's `?` names drop the `?`: `duplicates?` is `duplicates`. A value that may be a
  // pair, a list or #f is compared with `false`.

  // `foldr-aux`'s call of itself is not a tail call: a recursion.
  function foldr(f, base, lst) {
    function foldrAux(lst) {
      return lst === null ? base : f(lst.car, foldrAux(lst.cdr));
    }
    return foldrAux(lst);
  }

  // `foldl-aux`'s one call of itself is a tail call: a loop.
  function foldl(f, base, lst) {
    function foldlAux(base, lst) {
      for (;;) {
        if (lst === null) return base;
        base = f(base, lst.car);
        lst = lst.cdr;
      }
    }
    return foldlAux(base, lst);
  }

  // `for`, a reserved word in JavaScript. `for-aux`'s call of itself is not a tail call: a
  // recursion.
  function forRange(lo, hi, f) {
    function forAux(lo) {
      return lo < hi ? cons(f(lo), forAux(lo + 1)) : null;
    }
    return forAux(lo);
  }

  function concat(lists) {
    return foldr(append, null, lists);
  }

  // Its one call of itself is a tail call: a loop.
  function listRead(lst, i) {
    for (;;) {
      if (i === 0) return lst.car;
      lst = lst.cdr;
      i = i - 1;
    }
  }

  function listWrite(lst, i, val) {
    return i === 0 ? cons(val, lst.cdr) : cons(lst.car, listWrite(lst.cdr, i - 1, val));
  }

  function listRemovePos(lst, i) {
    return i === 0 ? lst.cdr : cons(lst.car, listRemovePos(lst.cdr, i - 1));
  }

  // Its one call of itself is a tail call, the last of an `or`: a loop.
  function duplicates(lst) {
    for (;;) {
      if (lst === null) return false;
      const found = member(lst.car, lst.cdr);
      if (found !== false) return found;
      lst = lst.cdr;
    }
  }

  function makeMatrix(n, m, init) {
    return forRange(0, n, (i) => forRange(0, m, (j) => init(i, j)));
  }

  function matrixRead(mat, i, j) {
    return listRead(listRead(mat, i), j);
  }

  function matrixWrite(mat, i, j, val) {
    return listWrite(mat, i, listWrite(listRead(mat, i), j, val));
  }

  function matrixSize(mat) {
    return cons(length(mat), length(mat.car));
  }

  function matrixMap(f, mat) {
    return map((lst) => map(f, lst), mat);
  }

  const initialRandom = 0;

  // Each product stays below 131072 * 3581, far inside 2^53.
  function nextRandomNumber(currentRandom) {
    return (currentRandom * 3581 + 12751) % 131072;
  }

  function shuffle(lst) {
    return shuffleAux(lst, initialRandom);
  }

  function shuffleAux(lst, currentRandom) {
    if (lst === null) return null;
    const newRandom = nextRandomNumber(currentRandom);
    const i = newRandom % length(lst);
    return cons(listRead(lst, i), shuffleAux(listRemovePos(lst, i), newRandom));
  }

  // n and m must be odd
  function makeMaze(n, m) {
    if (!(n % 2 !== 0 && m % 2 !== 0)) return ERROR;
    const cave = makeMatrix(n, m, (i, j) => (i % 2 === 0 && j % 2 === 0 ? cons(i, j) : false));
    const possibleHoles = concat(forRange(0, n, (i) => concat(forRange(0, m, (j) => (
      equal(i % 2 === 0, j % 2 === 0) ? null : cons(cons(i, j), null))))));
    return caveToMaze(pierceRandomly(shuffle(possibleHoles), cave));
  }

  function caveToMaze(cave) {
    return matrixMap((x) => (x !== false ? UNDERSCORE : STAR), cave);
  }

  function pierce(pos, cave) {
    const i = pos.car;
    const j = pos.cdr;
    return matrixWrite(cave, i, j, pos);
  }

  // Its one call of itself is a tail call: a loop. The new `cave` is from the old one and the
  // old `possible-holes`' first hole.
  function pierceRandomly(possibleHoles, cave) {
    for (;;) {
      if (possibleHoles === null) return cave;
      const hole = possibleHoles.car;
      cave = tryToPierce(hole, cave);
      possibleHoles = possibleHoles.cdr;
    }
  }

  // `i` and `j` are bound and unused, as in the Scheme.
  function tryToPierce(pos, cave) {
    const i = pos.car;
    const j = pos.cdr;
    const ncs = neighboringCavities(pos, cave);
    if (duplicates(map((nc) => matrixRead(cave, nc.car, nc.cdr), ncs)) !== false) return cave;
    return pierce(pos, foldl((c, nc) => changeCavity(c, nc, pos), cave, ncs));
  }

  function changeCavity(cave, pos, newCavityId) {
    const i = pos.car;
    const j = pos.cdr;
    return changeCavityAux(cave, pos, newCavityId, matrixRead(cave, i, j));
  }

  // It calls itself from the procedure it passes to `foldl`: a recursion.
  function changeCavityAux(cave, pos, newCavityId, oldCavityId) {
    const i = pos.car;
    const j = pos.cdr;
    const cavityId = matrixRead(cave, i, j);
    if (equal(cavityId, oldCavityId)) {
      return foldl((c, nc) => changeCavityAux(c, nc, newCavityId, oldCavityId),
        matrixWrite(cave, i, j, newCavityId),
        neighboringCavities(pos, cave));
    }
    return cave;
  }

  // `append` of four lists, as the right fold of two-list `append`s it is: each list but the
  // last copied once.
  function neighboringCavities(pos, cave) {
    const size = matrixSize(cave);
    const n = size.car;
    const m = size.cdr;
    const i = pos.car;
    const j = pos.cdr;
    return append(
      i > 0 && matrixRead(cave, i - 1, j) !== false ? cons(cons(i - 1, j), null) : null,
      append(
        i < n - 1 && matrixRead(cave, i + 1, j) !== false ? cons(cons(i + 1, j), null) : null,
        append(
          j > 0 && matrixRead(cave, i, j - 1) !== false ? cons(cons(i, j - 1), null) : null,
          j < m - 1 && matrixRead(cave, i, j + 1) !== false ? cons(cons(i, j + 1), null) : null)));
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `mazefun:${input1}:${input2}:${count}`,
    count,
    thunk: () => makeMaze(hide(count, input1), hide(count, input2)),
    ok: (result) => equal(result, output)
  };
};
