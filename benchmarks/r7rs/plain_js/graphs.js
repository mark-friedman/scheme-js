/** `graphs` (`src/graphs.scm`) in plain JavaScript, translated as `README.md` says. */
// The permutation-tree fold is written in continuation-passing style: `b-folder` calls `deeper`
// or `accross`, and those call back into the fold, all in tail position, and nothing returns
// until the whole tree is folded. Here those calls stay calls, so one test of minimality holds
// several frames for each node of the permutation tree it has visited, a tree of the
// permutations of at most `size - 1` vertices. The deepest chain is about 350 frames at the
// stocktake's size, 5, and about 1,700 at 6; at the canonical 7 it is about 10,000, which needs
// some 1.2 to 1.5 MB of stack, more than Node's default (`--stack-size=1500` runs it).
(globalThis.PLAIN_JS_KERNELS ??= {}).graphs = (read) => {
  const { hide, cons, datum, length, forEach } = PlainScheme;

  // Names: a `?` or `!` is dropped (`edge?` is `edge`, `proc!` is `proc`); `->` is `To`; the
  // variable `in`, a JavaScript keyword, is `inList`. The program names most of its named `let`s
  // `_-*-` or `_-**-`; one that is a function here is given a name saying what it walks.

  // The quoted constants: the answers of `cmp-next-vertex`.
  const LESS = datum('less');
  const EQUAL = datum('equal');
  const MORE = datum('more');

  // ---------------------------------------------------------------------------
  // util.ss
  // ---------------------------------------------------------------------------

  // Fold over list elements, associating to the left.
  function fold(lst, folder, state) {
    // The `do`, a loop.
    for (;;) {
      if (lst === null) return state;
      state = folder(lst.car, state);
      lst = lst.cdr;
    }
  }

  // Given the size of a vector and a procedure which sends indices to desired vector elements,
  // create and return the vector.
  function procToVector(size, f) {
    if (size === 0) return [];
    const x = new Array(size).fill(f(0));
    // The named let `loop`, a loop.
    for (let i = 1; i < size; i = i + 1) x[i] = f(i);
    return x;
  }

  // Not called by the program.
  function vectorFold(vec, folder, state) {
    const len = vec.length;
    // The `do`, a loop.
    for (let i = 0; ; i = i + 1) {
      if (i === len) return state;
      state = folder(vec[i], state);
    }
  }

  // Given limit, return the list 0, 1, ..., limit-1.
  function giota(limit) {
    // The named let `_-*-`, a loop.
    let res = null;
    for (;;) {
      if (limit === 0) return res;
      limit = limit - 1;
      res = cons(limit, res);
    }
  }

  // Fold over the integers [0, limit). Not called by the program.
  function gnaturalFold(limit, folder, state) {
    // The `do`, a loop.
    for (let i = 0; ; i = i + 1) {
      if (i === limit) return state;
      state = folder(i, state);
    }
  }

  // Iterate over the integers [0, limit).
  function gnaturalForEach(limit, proc) {
    // The `do`, a loop.
    for (let i = 0; i !== limit; i = i + 1) proc(i);
  }

  function naturalForAll(limit, ok) {
    // The named let `_-*-`, a loop: its call of itself is the last of an `and` in an `or`.
    for (let i = 0; ; i = i + 1) {
      if (i === limit) return true;
      if (ok(i) === false) return false;
    }
  }

  // Not called by the program.
  function naturalThereExists(limit, ok) {
    // The named let `_-*-`, a loop.
    for (let i = 0; ; i = i + 1) {
      if (i === limit) return false;
      const found = ok(i);
      if (found !== false) return found;
    }
  }

  function thereExists(lst, ok) {
    // The named let `_-*-`, a loop.
    for (;;) {
      if (lst === null) return false;
      const found = ok(lst.car);
      if (found !== false) return found;
      lst = lst.cdr;
    }
  }

  // ---------------------------------------------------------------------------
  // ptfold.ss
  // ---------------------------------------------------------------------------

  // Fold over the tree of permutations of a universe. Each branch (from the root) is a
  // permutation of universe; each node at depth d corresponds to all permutations which pick the
  // elements spelled out on the branch from the root to that node as the first d elements. The
  // b-state is a function only of the branch from the root, the t-state of all nodes seen so far.
  // At each node, `bFolder(elem, bState, tState, deeper, accross)` is called, where `elem` is the
  // next element of the universe picked. It returns the result of the whole fold if it can
  // determine it, calls `accross(newTState)` if it can determine the result of folding over the
  // subtree at the resulting node, and otherwise calls `deeper(newBState, newTState)`. At the
  // leaves, `tFolder(bState, tState, accross)` is called, and either returns the result of the
  // whole fold or calls `accross(newTState)`. `bFolder` is called in depth-first order, so that
  // it can keep the current branch by mutation.
  function foldOverPermTree(universe, bFolder, bState, tFolder, tState) {
    // The named let `_-*-`: called again from the procedure `deeper` it passes to `b-folder`, so
    // a function.
    function descend(universe, bState, tState, accross) {
      if (universe === null) {
        return tFolder(bState, tState, accross);
      } else {
        // The named let `_-**-`: called again from the procedure `accross` it makes, so a
        // function. The `let*` rebinds `accross`; the new binding is `nextAccross` here.
        function pick(inList, out, tState) {
          const first = inList.car;
          const rest = inList.cdr;
          const nextAccross = rest === null ? accross : (newTState) => pick(rest, cons(first, out), newTState);
          return bFolder(first, bState, tState,
            (newBState, newTState) => descend(fold(out, cons, rest), newBState, newTState, nextAccross),
            nextAccross);
        }
        return pick(universe, null, tState);
      }
    }
    return descend(universe, bState, tState, (finalTState) => finalTState);
  }

  // ---------------------------------------------------------------------------
  // minimal.ss
  // ---------------------------------------------------------------------------

  // A directed graph is stored as a connection matrix (vector of vectors) where the first index
  // is the `from` vertex and the second the `to` vertex. Each entry is a boolean saying whether
  // the edge exists; the diagonal is never examined. `makeMinimal` returns a procedure which
  // tests whether a labelling of the vertices is such that the matrix is minimal. If it is, the
  // procedure returns the result of folding over the elements of the automorphism group, calling
  // `folder(perm, state, accross)`, which calls `accross(newState)` to continue or returns what
  // the whole test is to return. If not, it returns false. The ordering is lexicographic (with
  // true > false), its entries examined in the order 1->0, 0->1; 2->0, 0->2; 2->1, 1->2; 3->0, ...
  function makeMinimal(maxSize) {
    const iotas = procToVector(maxSize + 1, giota);
    const perm = new Array(maxSize).fill(0);
    return (size, graph, folder, state) => foldOverPermTree(iotas[size],
      (permX, x, state, deeper, accross) => {
        switch (cmpNextVertex(graph, perm, x, permX)) {
          case LESS:
            return false;
          case EQUAL:
            perm[x] = permX;
            return deeper(x + 1, state);
          case MORE:
            return accross(state);
          default:
            throw new Error('???');
        }
      },
      0,
      (leafDepth, state, accross) => folder(perm, state, accross),
      state);
  }

  // Given a graph, a partial permutation vector, the next input and the next output, return
  // `less`, `equal` or `more` depending on the lexicographic comparison between the permuted and
  // un-permuted graph. The graph's entries are booleans, so they are tested directly.
  function cmpNextVertex(graph, perm, x, permX) {
    const fromX = graph[x];
    const fromPermX = graph[permX];
    // The named let `_-*-`, a loop.
    for (let y = 0; ; y = y + 1) {
      if (x === y) return EQUAL;
      const xToY = fromX[y];
      const permY = perm[y];
      if (xToY === fromPermX[permY]) {
        const yToX = graph[y][x];
        if (yToX === graph[permY][permX]) continue;
        if (yToX) return LESS;
        return MORE;
      }
      if (xToY) return LESS;
      return MORE;
    }
  }

  // ---------------------------------------------------------------------------
  // rdg.ss
  // ---------------------------------------------------------------------------

  // Fold over rooted directed graphs with bounded out-degree. Size is the number of vertices
  // (including the root), max-out the maximum out-degree for any vertex. Folder is called as
  // `folder(edges, state)`, where edges is a vector of length size whose ith element is a list
  // of the vertices j for which there is an edge from i to j. The last vertex is the root.
  function foldOverRdg(size, maxOut, folder, state) {
    const root = size - 1;
    const edge = procToVector(size, (from) => new Array(size).fill(false));
    const edges = new Array(size).fill(null);
    const outDegrees = new Array(size).fill(0);
    const minimalFolder = makeMinimal(root);
    // The `let`s around the `lambda`s, so that each `cont` is made once.
    const nonRootMinimal = (() => {
      const cont = (perm, state, accross) => accross(true);
      return (size) => minimalFolder(size, edge, cont, true);
    })();
    const rootMinimal = (() => {
      const cont = (perm, state, accross) => {
        switch (cmpNextVertex(edge, perm, root, root)) {
          case LESS:
            return false;
          case EQUAL:
          case MORE:
            return accross(true);
          default:
            throw new Error('???');
        }
      };
      return () => minimalFolder(root, edge, cont, true);
    })();
    // The named let `_-*-`: called again only from the named let `_-**-` it makes, so a function.
    function addVertex(vertex, state) {
      if (nonRootMinimal(vertex) === false) {
        return state;
      } else if (vertex === root) {
        const reach = makeReach(root, edges);
        const fromRoot = edge[root];
        // The inner named let `_-*-`: a loop around its body, its tail call of itself a jump back
        // to the start and its other call of itself a call. Its `let` rebinds `state`, which
        // nothing captures, so here it assigns it; the jump changes only `v` besides.
        function addRootEdges(v, outs, efr, efrr, state) {
          for (;;) {
            if (!(v === root || outs === maxOut)) {
              fromRoot[v] = true;
              state = addRootEdges(v + 1, outs + 1, cons(v, efr), cons(reach[v], efrr), state);
              fromRoot[v] = false;
              v = v + 1;
              continue;
            } else if (naturalForAll(root, (v) => thereExists(efrr, (r) => r[v])) !== false
              && rootMinimal() !== false) {
              edges[root] = efr;
              return folder(procToVector(size, (i) => edges[i]), state);
            } else {
              return state;
            }
          }
        }
        return addRootEdges(0, 0, null, null, state);
      } else {
        const fromVertex = edge[vertex];
        // The named let `_-**-`: it calls itself only other than in tail position, so a
        // function. Its `let*`s rebind `state`, which nothing captures, so here they assign it.
        function addEdges(sv, outs, state) {
          if (sv === vertex) {
            outDegrees[vertex] = outs;
            return addVertex(vertex + 1, state);
          }
          // no sv->vertex, no vertex->sv
          state = addEdges(sv + 1, outs, state);
          const fromSv = edge[sv];
          const svOut = outDegrees[sv];
          if (svOut !== maxOut) {
            edges[sv] = cons(vertex, edges[sv]);
            fromSv[vertex] = true;
            outDegrees[sv] = svOut + 1;
            // sv->vertex, no vertex->sv
            state = addEdges(sv + 1, outs, state);
            if (outs !== maxOut) {
              fromVertex[sv] = true;
              edges[vertex] = cons(sv, edges[vertex]);
              // sv->vertex, vertex->sv
              state = addEdges(sv + 1, outs + 1, state);
              edges[vertex] = edges[vertex].cdr;
              fromVertex[sv] = false;
            }
            outDegrees[sv] = svOut;
            fromSv[vertex] = false;
            edges[sv] = edges[sv].cdr;
          }
          if (outs === maxOut) return state;
          edges[vertex] = cons(sv, edges[vertex]);
          fromVertex[sv] = true;
          // no sv->vertex, vertex->sv
          state = addEdges(sv + 1, outs + 1, state);
          fromVertex[sv] = false;
          edges[vertex] = edges[vertex].cdr;
          return state;
        }
        return addEdges(0, 0, state);
      }
    }
    return addVertex(0, state);
  }

  // Given a vector which maps vertex to out-going-edge list, return a vector which gives
  // reachability. Its entries are booleans, so they are tested directly.
  function makeReach(size, vertexToOut) {
    const res = procToVector(size, (v) => {
      const fromV = new Array(size).fill(false);
      fromV[v] = true;
      forEach((x) => {
        fromV[x] = true;
      }, vertexToOut[v]);
      return fromV;
    });
    gnaturalForEach(size, (m) => {
      const fromM = res[m];
      gnaturalForEach(size, (f) => {
        const fromF = res[f];
        if (fromF[m]) {
          gnaturalForEach(size, (t) => {
            if (fromM[t]) fromF[t] = true;
          });
        }
      });
    });
    return res;
  }

  // ---------------------------------------------------------------------------
  // The test: all directed graphs with N vertices, a distinguished root, and out-degree bounded
  // by 2, up to isomorphism.
  // ---------------------------------------------------------------------------

  function run(n) {
    return foldOverRdg(n, 2, cons, null);
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `graphs:${input1}:${count}`,
    count,
    thunk: () => length(run(hide(count, input1))),
    ok: (result) => result === output
  };
};
