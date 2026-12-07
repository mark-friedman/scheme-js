/** `puzzle` (`src/puzzle.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).puzzle = (read) => {
  const { hide, cons, forEach, equal } = PlainScheme;

  // The `do`, a loop: each new `list` from the old `n`, so `list` is stepped before `n`.
  function myIota(n) {
    let list = null;
    while (n !== 0) {
      list = cons(n - 1, list);
      n = n - 1;
    }
    return list;
  }

  // The program's globals, their `*` dropped: `*size*` is `size`, `*iii*` `iii`, and so on.
  // `*class*` is `klass`, `class` being a reserved word in JavaScript.
  const size = 511;
  const classmax = 3;
  const typemax = 12;

  let iii = 0;
  let kount = 0;
  const d = 8;

  const piececount = new Array(classmax + 1).fill(0);
  const klass = new Array(typemax + 1).fill(0);
  const piecemax = new Array(typemax + 1).fill(0);
  // `(make-vector n)` with no fill, for this one and `*p*` and its rows: `start` sets every slot
  // of `*puzzle*` and of each row before the run reads it, and the `for-each` below every slot
  // of `*p*` as the program loads.
  const puzzle = new Array(size + 1).fill(undefined);
  const p = new Array(typemax + 1).fill(undefined);

  // The slots of `*p*`'s rows and of `*puzzle*` hold only `#t` and `#f` once `start` has set
  // them, so they are tested as JavaScript booleans.

  // The `do`, a loop.
  function fit(i, j) {
    const end = piecemax[i];
    let k = 0;
    while (!(k > end || (p[i][k] && puzzle[j + k]))) k = k + 1;
    return k > end ? true : false;
  }

  // The `do`s, loops. The second scans from `j` for the next free slot, `*size*` the global.
  function place(i, j) {
    const end = piecemax[i];
    for (let k = 0; !(k > end); k = k + 1) {
      if (p[i][k]) {
        puzzle[j + k] = true;
      }
    }
    piececount[klass[i]] = piececount[klass[i]] - 1;
    let k = j;
    while (!(k > size || !puzzle[k])) k = k + 1;
    return k > size ? 0 : k;
  }

  // The `do`, a loop.
  function puzzleRemove(i, j) {
    const end = piecemax[i];
    for (let k = 0; !(k > end); k = k + 1) {
      if (p[i][k]) {
        puzzle[j + k] = false;
      }
    }
    piececount[klass[i]] = piececount[klass[i]] + 1;
  }

  // Its call of itself is not a tail call: a recursion. `return`, the continuation of its
  // `call/cc`, is called only while the `call/cc` runs, so it is an escape: an object of this
  // call's own, thrown and caught here. The `do`, a loop.
  function trial(j) {
    let k = 0;
    const escape = { value: undefined };
    const ret = (value) => {
      escape.value = value;
      throw escape;
    };
    try {
      for (let i = 0; !(i > typemax); i = i + 1) {
        if (piececount[klass[i]] !== 0) {
          if (fit(i, j)) {
            k = place(i, j);
            if (trial(k) || k === 0) {
              kount = kount + 1;
              ret(true);
            } else {
              puzzleRemove(i, j);
            }
          }
        }
      }
      kount = kount + 1;
      return false;
    } catch (e) {
      if (e !== escape) throw e;
      return escape.value;
    }
  }

  // The `do`s, loops.
  function definePiece(iclass, ii, jj, kk) {
    let index = 0;
    for (let i = 0; !(i > ii); i = i + 1) {
      for (let j = 0; !(j > jj); j = j + 1) {
        for (let k = 0; !(k > kk); k = k + 1) {
          index = i + d * (j + d * k);
          p[iii][index] = true;
        }
      }
    }
    klass[iii] = iclass;
    piecemax[iii] = index;
    if (!(iii === typemax)) {
      iii = iii + 1;
    }
  }

  // Its parameter `size`, the run's input, shadows the global `*size*`'s name here; the Scheme's
  // two names are distinct, and `start` uses only its parameter. The `do`s, loops.
  function start(size) {
    kount = 0;
    for (let m = 0; !(m > size); m = m + 1) puzzle[m] = true;
    for (let i = 1; !(i > 5); i = i + 1) {
      for (let j = 1; !(j > 5); j = j + 1) {
        for (let k = 1; !(k > 5); k = k + 1) {
          puzzle[i + d * (j + d * k)] = false;
        }
      }
    }
    for (let i = 0; !(i > typemax); i = i + 1) {
      for (let m = 0; !(m > size); m = m + 1) {
        p[i][m] = false;
      }
    }
    iii = 0;
    definePiece(0, 3, 1, 0);
    definePiece(0, 1, 0, 3);
    definePiece(0, 0, 3, 1);
    definePiece(0, 1, 3, 0);
    definePiece(0, 3, 0, 1);
    definePiece(0, 0, 1, 3);

    definePiece(1, 2, 0, 0);
    definePiece(1, 0, 2, 0);
    definePiece(1, 0, 0, 2);

    definePiece(2, 1, 1, 0);
    definePiece(2, 1, 0, 1);
    definePiece(2, 0, 1, 1);

    definePiece(3, 1, 1, 1);

    piececount[0] = 13;
    piececount[1] = 3;
    piececount[2] = 1;
    piececount[3] = 1;
    const m = d * (d + 1) + 1;
    let n = 0;
    if (fit(0, m)) {
      n = place(0, m);
    } else {
      // `(newline)` and `(display "Error.")`; it never runs.
      console.log('\nError.');
    }
    return trial(n) ? kount : false;
  }

  // The program's last top-level form, run as it loads, before `run-benchmark`.
  forEach((i) => {
    p[i] = new Array(size + 1).fill(undefined);
  }, myIota(typemax + 1));

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `puzzle:${count}`,
    count,
    thunk: () => start(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
