/** `maze` (`src/maze.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).maze = (read) => {
  const { Pair, hide, cons, reverse, toArray, equal, datum } = PlainScheme;

  // ---------------------------------------------------------------------------
  // The R6RS procedures the program defines for itself
  // ---------------------------------------------------------------------------

  function bitwiseNot(x) {
    return -x - 1;
  }

  // Two arguments are enough for this benchmark. Its call of itself is not a tail call: a
  // recursion.
  function bitwiseAnd(x, y) {
    if (x === 0) return 0;
    if (y === 0) return 0;
    if (x === -1) return y;
    if (y === -1) return x;
    const z = bitwiseAnd(div(x, 2), div(y, 2));
    return x % 2 !== 0 && y % 2 !== 0 ? z + z + 1 : z + z;
  }

  // `exact-integer?` is `Number.isInteger`, exactness dropped.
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

  // ---------------------------------------------------------------------------
  // Minimal Standard Random Number Generator (Park & Miller), as the program has it: the seed
  // stays below M = 2^23 - 1 and each product below 2^24, far inside 2^53.
  // ---------------------------------------------------------------------------

  function randomState(n) {
    return cons(n, false);
  }

  function rand(state) {
    const seed = state.car;
    const A = 2813; // 48271
    const M = 8388607; // 2147483647
    const Q = 2787; // 44488
    const R = 2699; // 3399
    const hi = div(seed, Q);
    const lo = mod(seed, Q);
    const test = A * lo - R * hi;
    const val = test > 0 ? test : test + M;
    state.car = val;
    return val;
  }

  function randomInt(n, state) {
    return mod(rand(state), n);
  }

  // ---------------------------------------------------------------------------
  // Tarjan's union-find: a set is a pair, its representative the pair at the end of the cdr
  // chain, whose car is the set's size.
  // ---------------------------------------------------------------------------

  function baseSet(nelts) {
    return cons(nelts, null);
  }

  // Its two named `let`s, loops.
  function getSetRoot(s) {
    let r = s;
    for (;;) {
      const next = r.cdr;
      if (next instanceof Pair) {
        r = next;
        continue;
      }
      if (r !== s) {
        // Now zip down the list again, changing everyone's cdr to r.
        let x = s;
        for (;;) {
          const next = x.cdr;
          if (r === next) break;
          x.cdr = r;
          x = next;
        }
      }
      return r;
    }
  }

  function setEqual(s1, s2) {
    return getSetRoot(s1) === getSetRoot(s2);
  }

  function setSize(s) {
    return getSetRoot(s).car;
  }

  function union(s1, s2) {
    const r1 = getSetRoot(s1);
    const r2 = getSetRoot(s2);
    const n1 = setSize(r1);
    const n2 = setSize(r2);
    const n = n1 + n2;
    if (n1 > n2) {
      r2.cdr = r1;
      r1.car = n;
    } else {
      r1.cdr = r2;
      r2.car = n;
    }
  }

  // ---------------------------------------------------------------------------
  // Walls and cells: the program's records are vectors, a type tag in slot 0, so they are arrays.
  // ---------------------------------------------------------------------------

  const WALL = datum('wall');
  const CELL = datum('cell');
  const HARR = datum('harr');

  function makeWall(owner, neighbor, bit) {
    return [WALL, owner, neighbor, bit];
  }

  function wallOwner(o) { return o[1]; }
  function setWallOwner(o, v) { o[1] = v; }
  function wallNeighbor(o) { return o[2]; }
  function setWallNeighbor(o, v) { o[2] = v; }
  function wallBit(o) { return o[3]; }
  function setWallBit(o, v) { o[3] = v; }

  function makeCell(reachable, id) {
    return [CELL, reachable, id, -1, false, false];
  }

  function cellReachable(o) { return o[1]; }
  function setCellReachable(o, v) { o[1] = v; }
  function cellId(o) { return o[2]; }
  function setCellId(o, v) { o[2] = v; }
  function cellWalls(o) { return o[3]; }
  function setCellWalls(o, v) { o[3] = v; }
  function cellParent(o) { return o[4]; }
  function setCellParent(o, v) { o[4] = v; }
  function cellMark(o) { return o[5]; }
  function setCellMark(o, v) { o[5] = v; }

  // Iterates in reverse order.
  function vectorForEachRev(proc, v) {
    for (let i = v.length - 1; i >= 0; i = i - 1) proc(v[i]);
  }

  // Randomly permute a vector.
  function permuteVec(v, randomState) {
    for (let i = v.length - 1; i > 1; i = i - 1) {
      const eltI = v[i];
      const j = randomInt(i, randomState); // j in [0,i)
      v[i] = v[j];
      v[j] = eltI;
    }
    return v;
  }

  // The core of the algorithm. `quit`, the continuation of its `call/cc`, is called only while
  // the `call/cc` runs, so it is an escape: an object of its own, thrown and caught here.
  function digMaze(walls, ncells) {
    const escape = { value: undefined };
    const quit = (value) => {
      escape.value = value;
      throw escape;
    };
    try {
      return vectorForEachRev((wall) => { // For each wall,
        const c1 = wallOwner(wall); // find the cells on
        const set1 = cellReachable(c1);
        const c2 = wallNeighbor(wall); // each side of the wall
        const set2 = cellReachable(c2);
        // If there is no path from c1 to c2, knock down the wall and union the two sets of
        // reachable cells. If the new set of reachable cells is the whole set of cells, quit.
        if (!setEqual(set1, set2)) {
          const walls = cellWalls(c1);
          const wallMask = bitwiseNot(wallBit(wall));
          union(set1, set2);
          setCellWalls(c1, bitwiseAnd(walls, wallMask));
          if (setSize(set1) === ncells) quit(false);
        }
      }, walls);
    } catch (e) {
      if (e !== escape) throw e;
      return escape.value;
    }
  }

  // Build a DFS tree from ROOT. Its named `let` is called again only from the procedure it passes
  // to `do-children`, so it stays a function.
  function dfsMaze(maze, root, doChildren) {
    function search(node, parent) {
      setCellParent(node, parent);
      doChildren((child) => {
        if (child !== parent) search(child, node);
      }, maze, node);
    }
    search(root, false);
  }

  // Move the root to NEW-ROOT. The named `let`, a loop.
  function rerootMaze(newRoot) {
    let node = newRoot;
    let newParent = false;
    for (;;) {
      const oldParent = cellParent(node);
      setCellParent(node, newParent);
      if (oldParent === false) return;
      newParent = node;
      node = oldParent;
    }
  }

  // How far from CELL to the root? The `do`, a loop.
  function pathLength(cell) {
    let len = 0;
    for (let node = cellParent(cell); node !== false; node = cellParent(node)) len = len + 1;
    return len;
  }

  // Mark the nodes from NODE back to root. The named `let`, a loop.
  function markPath(node) {
    for (;;) {
      setCellMark(node, true);
      const parent = cellParent(node);
      if (parent === false) return;
      node = parent;
    }
  }

  // ---------------------------------------------------------------------------
  // Hex arrays
  // ---------------------------------------------------------------------------

  function makeHarr(nrows, ncols, elts) {
    return [HARR, nrows, ncols, elts];
  }

  function harrNrows(o) { return o[1]; }
  function setHarrNrows(o, v) { o[1] = v; }
  function harrNcols(o) { return o[2]; }
  function setHarrNcols(o, v) { o[2] = v; }
  function harrElts(o) { return o[3]; }
  function setHarrElts(o, v) { o[3] = v; }

  function harr(r, c) {
    return makeHarr(r, c, new Array(r * c).fill(undefined));
  }

  function href(ha, x, y) {
    const r = div(y, 2);
    const c = div(x, 3);
    return harrElts(ha)[harrNcols(ha) * r + c];
  }

  function hset(ha, x, y, val) {
    const r = div(y, 2);
    const c = div(x, 3);
    harrElts(ha)[harrNcols(ha) * r + c] = val;
  }

  // `href/rc`.
  function hrefRc(ha, r, c) {
    return harrElts(ha)[harrNcols(ha) * r + c];
  }

  // Create a nrows x ncols hex array. The elt centered on coord (x, y) is the value returned by
  // (PROC x y). The `do`s, loops.
  function harrTabulate(nrows, ncols, proc) {
    const v = new Array(nrows * ncols).fill(undefined);
    for (let r = nrows - 1; r >= 0; r = r - 1) {
      for (let c = 0, i = r * ncols; c !== ncols; c = c + 1, i = i + 1) {
        v[i] = proc(3 * c, 2 * r + bitwiseAnd(c, 1));
      }
    }
    return makeHarr(nrows, ncols, v);
  }

  function harrForEach(proc, harr) {
    vectorForEachRev(proc, harrElts(harr));
  }

  // ---------------------------------------------------------------------------
  // Hexagonal hackery for maze generation
  // ---------------------------------------------------------------------------

  const southWest = 1;
  const south = 2;
  const southEast = 4;

  function genMazeArray(r, c) {
    return harrTabulate(r, c, (x, y) => makeCell(baseSet(1), cons(x, y)));
  }

  function makeWallVec(harr) {
    const nrows = harrNrows(harr);
    const ncols = harrNcols(harr);
    const xmax = 3 * (ncols - 1);

    // Accumulate walls.
    let walls = null;
    const addWall = (o, n, b) => { // owner neighbor bit
      walls = cons(makeWall(o, n, b), walls);
    };

    // Do everything but the bottom row.
    for (let x = (ncols - 1) * 3; x >= 0; x = x - 3) {
      for (let y = (nrows - 1) * 2 + bitwiseAnd(x, 1); y > 1; y = y - 2) { // Don't do bottom row.
        const hex = href(harr, x, y);
        if (x !== 0) addWall(hex, href(harr, x - 3, y - 1), southWest);
        addWall(hex, href(harr, x, y - 2), south);
        if (x < xmax) addWall(hex, href(harr, x + 3, y - 1), southEast);
      }
    }

    // Do the SE and SW walls of the odd columns on the bottom row. If the rightmost bottom hex
    // lies in an odd column, however, don't add its SE wall -- it's a corner hex, and has no SE
    // neighbor.
    if (ncols > 1) {
      const rmocX = 3 + 6 * div(ncols - 2, 2);
      // Do rightmost odd col.
      const rmocHex = href(harr, rmocX, 1);
      if (rmocX < xmax) addWall(rmocHex, href(harr, xmax, 0), southEast); // Not a corner -- do E wall.
      addWall(rmocHex, href(harr, rmocX - 3, 0), southWest);

      // Do the rest of the bottom row's odd cols.
      for (let x = rmocX - 6; x >= 3; x = x - 6) { // 3 is X coord of leftmost odd column.
        addWall(href(harr, x, 1), href(harr, x - 3, 0), southWest);
        addWall(href(harr, x, 1), href(harr, x + 3, 0), southEast);
      }
    }

    return toArray(walls); // list->vector
  }

  // Find the cell ctop from the top row, and the cell cbot from the bottom row such that cbot is
  // furthest from ctop. Return [ctop-x, ctop-y, cbot-x, cbot-y]. Its named `let`s, loops.
  function pickEntrances(harr) {
    dfsMaze(harr, hrefRc(harr, 0, 0), forEachHexChild);
    const nrows = harrNrows(harr);
    const ncols = harrNcols(harr);
    let maxLen = -1;
    let entrance = false;
    let exit = false;
    for (let tcol = ncols - 1; ; tcol = tcol - 1) {
      if (tcol < 0) return [entrance, exit];
      const topCell = hrefRc(harr, nrows - 1, tcol);
      rerootMaze(topCell);
      // The inner named `let`, `bt-lp`, whose variables shadow the outer loop's, and the vector
      // it returns.
      let btMaxLen = maxLen;
      let btEntrance = entrance;
      let btExit = exit;
      let result;
      for (let bcol = ncols - 1; ; bcol = bcol - 1) {
        if (bcol < 0) {
          result = [btMaxLen, btEntrance, btExit];
          break;
        }
        const thisLen = pathLength(hrefRc(harr, 0, bcol));
        if (thisLen > btMaxLen) {
          btMaxLen = thisLen;
          btEntrance = tcol;
          btExit = bcol;
        }
      }
      maxLen = result[0];
      entrance = result[1];
      exit = result[2];
    }
  }

  // Apply PROC to each node reachable from CELL.
  function forEachHexChild(proc, harr, cell) {
    const walls = cellWalls(cell);
    const id = cellId(cell);
    const x = id.car;
    const y = id.cdr;
    const nr = harrNrows(harr);
    const nc = harrNcols(harr);
    const maxy = 2 * (nr - 1);
    const maxx = 3 * (nc - 1);
    if (!bitTest(walls, southWest)) proc(href(harr, x - 3, y - 1));
    if (!bitTest(walls, south)) proc(href(harr, x, y - 2));
    if (!bitTest(walls, southEast)) proc(href(harr, x + 3, y - 1));

    // NW neighbor, if there is one (we may be in col 1, or top row/odd col)
    if (x > 0 // Not in first column.
        && (y <= maxy // Not on top row or
            || mod(x, 6) === 0)) { // not in an odd column.
      const nw = href(harr, x - 3, y + 1);
      if (!bitTest(cellWalls(nw), southEast)) proc(nw);
    }

    // N neighbor, if there is one (we may be on top row).
    if (y < maxy) { // Not on top row
      const n = href(harr, x, y + 2);
      if (!bitTest(cellWalls(n), south)) proc(n);
    }

    // NE neighbor, if there is one (we may be in last col, or top row/odd col)
    if (x < maxx // Not in last column.
        && (y <= maxy // Not on top row or
            || mod(x, 6) === 0)) { // not in an odd column.
      const ne = href(harr, x + 3, y + 1);
      if (!bitTest(cellWalls(ne), southWest)) proc(ne);
    }
  }

  // The top-level
  function makeMaze(nrows, ncols) {
    const cells = genMazeArray(nrows, ncols);
    const walls = permuteVec(makeWallVec(cells), randomState(20));
    digMaze(walls, nrows * ncols);
    const result = pickEntrances(cells);
    const entrance = result[0];
    const exit = result[1];
    const exitCell = hrefRc(cells, 0, exit);
    {
      // The inner `let*`'s `walls`, the exit cell's, shadowing the vector of walls.
      const walls = cellWalls(exitCell);
      rerootMaze(hrefRc(cells, nrows - 1, entrance));
      markPath(exitCell);
      setCellWalls(exitCell, bitwiseAnd(walls, bitwiseNot(south)));
    }
    return [cells, entrance, exit];
  }

  function pmaze(nrows, ncols) {
    const result = makeMaze(nrows, ncols);
    const cells = result[0];
    const entrance = result[1];
    const exit = result[2];
    return printHexmaze(cells, entrance);
  }

  // ---------------------------------------------------------------------------
  // Print out a hex array with characters
  // ---------------------------------------------------------------------------

  // The list of all characters written out, in reverse order.
  let output = false;

  function writeCh(c) {
    output = cons(c, output);
  }

  // The `do`s, loops.
  function printHexmaze(harr, entrance) {
    const nrows = harrNrows(harr);
    const ncols = harrNcols(harr);
    const ncols2 = 2 * div(ncols, 2);

    // Print out the flat tops for the top row's odd cols.
    for (let c = 1; c < ncols; c = c + 2) {
      writeCh(' ');
      writeCh(' ');
      writeCh(' ');
      writeCh(c === entrance ? ' ' : '_');
    }
    writeCh('\n');

    // Print out the slanted tops for the top row's odd cols and the flat tops for the top row's
    // even cols.
    writeCh(' ');
    for (let c = 0; c < ncols2; c = c + 2) {
      writeCh(c === entrance ? ' ' : '_');
      writeCh('/');
      writeCh(dotSpace(harr, nrows - 1, c + 1));
      writeCh('\\');
    }
    if (ncols % 2 !== 0) writeCh(entrance === ncols - 1 ? ' ' : '_');
    writeCh('\n');

    for (let r = nrows - 1; r >= 0; r = r - 1) {
      // Do the bottoms for row r's odd cols.
      writeCh('/');
      for (let c = 1; c < ncols2; c = c + 2) {
        // The dot/space for the even col just behind c.
        writeCh(dotSpace(harr, r, c - 1));
        displayHexbottom(cellWalls(hrefRc(harr, r, c)));
      }

      if (ncols % 2 !== 0) {
        writeCh(dotSpace(harr, r, ncols - 1));
        writeCh('\\');
      }
      writeCh('\n');

      // Do the bottoms for row r's even cols.
      for (let c = 0; c < ncols2; c = c + 2) {
        displayHexbottom(cellWalls(hrefRc(harr, r, c)));
        // The dot/space is for the odd col just after c, on row below.
        writeCh(dotSpace(harr, r - 1, c + 1));
      }

      if (ncols % 2 !== 0) {
        displayHexbottom(cellWalls(hrefRc(harr, r, ncols - 1)));
      } else if (r !== 0) {
        writeCh('\\');
      }
      writeCh('\n');
    }
  }

  function bitTest(j, bit) {
    return bitwiseAnd(j, bit) !== 0;
  }

  // Return a . if harr[r,c] is marked, otherwise a space. We use the dot to mark the solution
  // path. (`dot/space`.)
  function dotSpace(harr, r, c) {
    return r >= 0 && cellMark(hrefRc(harr, r, c)) !== false ? '.' : ' ';
  }

  // Print a \_/ hex bottom.
  function displayHexbottom(hexwalls) {
    writeCh(bitTest(hexwalls, southWest) ? '\\' : ' ');
    writeCh(bitTest(hexwalls, south) ? '_' : ' ');
    writeCh(bitTest(hexwalls, southEast) ? '/' : ' ');
  }

  // ---------------------------------------------------------------------------

  function run(nrows, ncols) {
    output = null;
    pmaze(nrows, ncols);
    return reverse(output);
  }

  // `run-benchmark`, in a block of its own: its `output`, the expected result, shadows the
  // program's `output` there as in the Scheme.
  {
    const count = read();
    const input1 = read();
    const input2 = read();
    const output = read();
    return {
      name: `maze:${input1}:${input2}:${count}`,
      count,
      thunk: () => run(hide(count, input1), hide(count, input2)),
      ok: (result) => equal(result, output)
    };
  }
};
