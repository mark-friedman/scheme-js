/** `lattice` (`src/lattice.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).lattice = (read) => {
  const { hide, intern, datum, cons, Pair, map, memq } = PlainScheme;

  const LESS = intern('less');
  const MORE = intern('more');
  const EQUAL = intern('equal');
  const UNCOMPARABLE = intern('uncomparable');
  const LOW = intern('low');
  const HIGH = intern('high');
  const LESS_OR_EQUAL = datum('(less equal)');
  const MORE_OR_EQUAL = datum('(more equal)');
  const LOW_HIGH = datum('(low high)');

  // `cdr`, passed as a procedure.
  const cdr = (x) => x.cdr;

  // `(apply append lists)`: the lists appended, every one but the last copied.
  function applyAppend(lists) {
    if (lists === null) return null;
    let head = null;
    let tail = null;
    for (; lists.cdr !== null; lists = lists.cdr) {
      for (let l = lists.car; l !== null; l = l.cdr) {
        const p = new Pair(l.car, null);
        if (tail === null) head = p;
        else tail.cdr = p;
        tail = p;
      }
    }
    if (tail === null) return lists.car;
    tail.cdr = lists.car;
    return head;
  }

  // Given a comparison routine that returns one of less, more, equal or
  // uncomparable, returns a new comparison routine that applies to sequences.
  function lexico(base) {
    function lexFixed(fixed, lhs, rhs) {
      // Its one call of itself is a tail call: a loop.
      function check(lhs, rhs) {
        for (;;) {
          if (lhs === null) return fixed;
          const probe = base(lhs.car, rhs.car);
          if (!(probe === EQUAL || probe === fixed)) return UNCOMPARABLE;
          lhs = lhs.cdr;
          rhs = rhs.cdr;
        }
      }
      return check(lhs, rhs);
    }
    // Its one call of itself is a tail call: a loop. Its tail call of
    // `lexFixed` stays a call.
    function lexFirst(lhs, rhs) {
      for (;;) {
        if (lhs === null) return EQUAL;
        const probe = base(lhs.car, rhs.car);
        switch (probe) {
          case LESS:
          case MORE:
            return lexFixed(probe, lhs.cdr, rhs.cdr);
          case EQUAL:
            lhs = lhs.cdr;
            rhs = rhs.cdr;
            continue;
          case UNCOMPARABLE:
            return UNCOMPARABLE;
          default:
            return undefined;
        }
      }
    }
    return lexFirst;
  }

  function makeLattice(elemList, cmpFunc) {
    return cons(elemList, cmpFunc);
  }

  // `(define lattice->elements car)`.
  function latticeToElements(lattice) {
    return lattice.car;
  }

  // `(define lattice->cmp cdr)`.
  function latticeToCmp(lattice) {
    return lattice.cdr;
  }

  // Selects the elements of a list which pass some test.
  function zuluSelect(test, lst) {
    // Its one call of itself is a tail call: a loop.
    function selectA(ac, lst) {
      for (;;) {
        if (lst === null) return xreverse(ac);
        const head = lst.car;
        ac = test(head) !== false ? cons(head, ac) : ac;
        lst = lst.cdr;
      }
    }
    return selectA(null, lst);
  }

  // `xreverse!`: reverses a list in place. `rotate` is made once, in the
  // `letrec` around the procedure.
  const xreverse = (() => {
    // Its one call of itself is a tail call: a loop.
    function rotate(fo, fum) {
      for (;;) {
        const next = fo.cdr;
        fo.cdr = fum;
        if (next === null) return fo;
        fum = fo;
        fo = next;
      }
    }
    return (lst) => (lst === null ? null : rotate(lst, null));
  })();

  // Selects the elements of a list which pass some test and maps a function
  // over the result.
  function selectMap(test, func, lst) {
    // Its one call of itself is a tail call: a loop.
    function selectA(ac, lst) {
      for (;;) {
        if (lst === null) return xreverse(ac);
        const head = lst.car;
        ac = test(head) !== false ? cons(func(head), ac) : ac;
        lst = lst.cdr;
      }
    }
    return selectA(null, lst);
  }

  // Tail-recurses on the last test.
  function mapAnd(proc, lst) {
    if (lst === null) return true;
    // Its one call of itself is a tail call, the last of an `and`: a loop. Made here, after the
    // test, as the Scheme's `letrec` is.
    const drudge = (lst) => {
      for (;;) {
        const rest = lst.cdr;
        if (rest === null) return proc(lst.car);
        if (proc(lst.car) === false) return false;
        lst = rest;
      }
    };
    return drudge(lst);
  }

  // `new` is a reserved word in JavaScript: the parameter is `newElement`.
  function maps1(source, target, pas, newElement) {
    const scmp = latticeToCmp(source);
    const tcmp = latticeToCmp(target);
    const less = selectMap((p) => LESS === scmp(p.car, newElement), cdr, pas);
    const more = selectMap((p) => MORE === scmp(p.car, newElement), cdr, pas);
    return zuluSelect(
      (t) => mapAnd((t2) => memq(tcmp(t2, t), LESS_OR_EQUAL), less) !== false
        && mapAnd((t2) => memq(tcmp(t2, t), MORE_OR_EQUAL), more),
      latticeToElements(target));
  }

  function mapsRest(source, target, pas, rest, to1, toCollect) {
    if (rest === null) return to1(pas);
    const next = rest.car;
    // The `let` binds `rest` again to its cdr.
    rest = rest.cdr;
    return toCollect(
      map((x) => mapsRest(source, target, cons(cons(next, x), pas), rest, to1, toCollect),
        maps1(source, target, pas, next)));
  }

  function maps(source, target) {
    return makeLattice(
      mapsRest(source, target, null, latticeToElements(source),
        (x) => cons(map(cdr, x), null),
        (x) => applyAppend(x)),
      lexico(latticeToCmp(target)));
  }

  function countMaps(source, target) {
    return mapsRest(source, target, null, latticeToElements(source), (x) => 1, sum);
  }

  function sum(lst) {
    return lst === null ? 0 : lst.car + sum(lst.cdr);
  }

  function run(k) {
    const l2 = makeLattice(LOW_HIGH, (lhs, rhs) => {
      switch (lhs) {
        case LOW:
          switch (rhs) {
            case LOW: return EQUAL;
            case HIGH: return LESS;
            default: throw new Error(`make-lattice: base ${rhs}`);
          }
        case HIGH:
          switch (rhs) {
            case LOW: return MORE;
            case HIGH: return EQUAL;
            default: throw new Error(`make-lattice: base ${rhs}`);
          }
        default:
          throw new Error(`make-lattice: base ${lhs}`);
      }
    });
    const l3 = maps(l2, l2);
    const l4 = maps(l3, l3);
    countMaps(l2, l2);
    countMaps(l3, l3);
    countMaps(l2, l3);
    countMaps(l3, l2);
    switch (k) {
      case 33: return countMaps(l3, l3);
      case 44: return countMaps(l4, l4);
      case 45: { const l5 = maps(l4, l4); return countMaps(l4, l5); }
      case 54: { const l5 = maps(l4, l4); return countMaps(l5, l4); }
      case 55: { const l5 = maps(l4, l4); return countMaps(l5, l5); }
      default: throw new Error(`run: unanticipated problem size ${k}`);
    }
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `lattice:${input1}:${count}`,
    count,
    thunk: () => run(hide(count, input1)),
    ok: (result) => result === output
  };
};
