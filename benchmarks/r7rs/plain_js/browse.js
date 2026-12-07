/** `browse` (`src/browse.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).browse = (read) => {
  const { hide, intern, datum, cons, Pair, length, append, map, assq, equal } = PlainScheme;

  const PATTERN = intern('pattern');
  const QUESTION = intern('?');
  const STAR = intern('*');

  // `string->symbol`, `symbol->string` and `string->number`, the last two
  // passed as procedures.
  const stringToSymbol = (s) => intern(s);
  const symbolToString = (s) => s.name;
  const stringToNumber = (s) => Number(s);

  // The named `let`, a loop.
  function lookup(key, table) {
    let x = table;
    for (;;) {
      if (x === null) return false;
      const pair = x.car;
      if (pair.car === key) return pair;
      x = x.cdr;
    }
  }

  let properties = null;

  function get(key1, key2) {
    const x = lookup(key1, properties);
    if (x !== false) {
      const y = lookup(key2, x.cdr);
      return y !== false ? y.cdr : false;
    }
    return false;
  }

  function put(key1, key2, val) {
    const x = lookup(key1, properties);
    if (x !== false) {
      const y = lookup(key2, x.cdr);
      if (y !== false) y.cdr = val;
      else x.cdr = cons(cons(key2, val), x.cdr);
    } else {
      properties = cons(cons(key1, cons(cons(key2, val), null)), properties);
    }
  }

  let currentGensym = 0;

  function generateSymbol() {
    currentGensym = currentGensym + 1;
    return stringToSymbol(String(currentGensym));
  }

  // `append-to-tail!`: appends `y` to `x` in place.
  function appendToTail(x, y) {
    if (x === null) return y;
    // The `do` loop.
    let a = x;
    let b = x.cdr;
    while (b !== null) {
      a = b;
      b = b.cdr;
    }
    a.cdr = y;
    return x;
  }

  function treeCopy(x) {
    return !(x instanceof Pair) ? x : cons(treeCopy(x.car), treeCopy(x.cdr));
  }

  // n is the number of symbols, m the maximum amount of stuff on the plist,
  // npats the number of basic patterns on the unit, ipats the instantiated
  // copies of the patterns.

  let rand = 21;

  function init(n, m, npats, ipats) {
    ipats = treeCopy(ipats);
    // The `do` loop making `ipats` circular.
    let p = ipats;
    while (p.cdr !== null) p = p.cdr;
    p.cdr = ipats;
    // The `do` loop over `n`, `i`, `name` and `a`, its steps taken one after
    // another as they do not depend on each other. `name` takes a new symbol at
    // every step, the last one too.
    let i = m;
    let name = generateSymbol();
    let a = null;
    for (; n !== 0; n = n - 1, i = i === 0 ? m : i - 1, name = generateSymbol()) {
      a = cons(name, a);
      // The inner `do` loops' variables of the same names are `i2`, `ipats2`
      // and `a2`.
      for (let i2 = i; i2 !== 0; i2 = i2 - 1) put(name, generateSymbol(), false);
      let a2 = null;
      for (let i2 = npats, ipats2 = ipats; i2 !== 0; i2 = i2 - 1, ipats2 = ipats2.cdr) a2 = cons(ipats2.car, a2);
      put(name, PATTERN, a2);
      for (let j = m - i; j !== 0; j = j - 1) put(name, generateSymbol(), false);
    }
    return a;
  }

  function browseRandom() {
    rand = (rand * 17) % 251;
    return rand;
  }

  // The `do` loops, loops.
  function randomize(l) {
    let a = null;
    while (l !== null) {
      const n = browseRandom() % length(l);
      if (n === 0) {
        a = cons(l.car, a);
        l = l.cdr;
      } else {
        // The inner `do` loop's `n` is `n2`.
        let n2 = n;
        let x = l;
        while (n2 !== 1) {
          n2 = n2 - 1;
          x = x.cdr;
        }
        a = cons(x.cdr.car, a);
        x.cdr = x.cdr.cdr;
      }
    }
    return a;
  }

  // Its tail calls of itself are jumps -- the last arms of its `or` and its
  // `and` among them; its other calls of itself stay calls. A match is any
  // value but false: `()` among them.
  function myMatch(pat, dat, alist) {
    for (;;) {
      if (pat === null) return dat === null;
      if (dat === null) return null;
      if (pat.car === QUESTION || pat.car === dat.car) {
        pat = pat.cdr;
        dat = dat.cdr;
        continue;
      }
      if (pat.car === STAR) {
        let r = myMatch(pat.cdr, dat, alist);
        if (r !== false) return r;
        r = myMatch(pat.cdr, dat.cdr, alist);
        if (r !== false) return r;
        dat = dat.cdr;
        continue;
      }
      if (!(pat.car instanceof Pair)) {
        if (pat.car.name[0] === '?') {
          const val = assq(pat.car, alist);
          if (val !== false) {
            pat = cons(val.cdr, pat.cdr);
            continue;
          }
          // `alist` first: its new value reads the old `pat` and `dat`.
          alist = cons(cons(pat.car, dat.car), alist);
          pat = pat.cdr;
          dat = dat.cdr;
          continue;
        }
        if (pat.car.name[0] === '*') {
          const val = assq(pat.car, alist);
          if (val !== false) {
            pat = append(val.cdr, pat.cdr);
            continue;
          }
          // The `do` loop. Its steps read the old `d`, so `d` is stepped last.
          let l = null;
          let e = cons(null, dat);
          let d = dat;
          for (;;) {
            if (e === null || myMatch(pat.cdr, d, cons(cons(pat.car, l), alist)) !== false) {
              return e === null ? false : true;
            }
            l = appendToTail(l, cons(d === null ? null : d.car, null));
            e = e.cdr;
            d = d === null ? null : d.cdr;
          }
        }
        return false;
      }
      if (!(dat.car instanceof Pair)) return false;
      if (myMatch(pat.car, dat.car, alist) === false) return false;
      pat = pat.cdr;
      dat = dat.cdr;
    }
  }

  // Made as the program loads, before the run.
  const database = randomize(init(100, 10, 4, datum(`((a a a b b b b a a a a a b b a a a)
                    (a a b b b b a a
                       (a a)(b b))
                    (a a a b (b a) b a b a))`)));

  function browse(pats) {
    investigate(database, pats);
    return map(stringToNumber, map(symbolToString, database));
  }

  // The `do` loops, loops. The inner one's `pats` is `ps`.
  function investigate(units, pats) {
    for (; units !== null; units = units.cdr) {
      for (let ps = pats; ps !== null; ps = ps.cdr) {
        for (let p = get(units.car, PATTERN); p !== null; p = p.cdr) myMatch(ps.car, p.car, null);
      }
    }
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `browse:${count}`,
    count,
    thunk: () => browse(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
