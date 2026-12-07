/** `hash-text` (`src/hash-text.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {})['hash-text'] = (read) => {
  const { hide, Pair, Sym, cons, datum, intern, equal, length, forEach, toArray } = PlainScheme;

  const modulo = (a, b) => ((a % b) + b) % b;

  // ---------------------------------------------------------------------------
  // What R7RS-small lacks, which each Scheme's glue gives
  // ---------------------------------------------------------------------------

  // SRFI 1's `iota` of a count alone: the list 0, 1, ... count - 1.
  function iota(count) {
    let list = null;
    for (let i = count - 1; i >= 0; i--) list = cons(i, list);
    return list;
  }

  // `for-each` over two lists, as far as the shorter.
  function forEach2(f, a, b) {
    for (; a !== null && b !== null; a = a.cdr, b = b.cdr) f(a.car, b.car);
  }

  // SRFI 125's tables under SRFI 128's comparators. The `eq?` table of
  // symbols and the `string=?` table of strings are `Map`s keyed by the keys
  // themselves, so a comparator is the choice of `Map`, and is not made. The
  // `equal?` table of lists is a `Map` keyed by `equalHash` of a key, each
  // entry a bucket of the keys of that hash and their values, searched with
  // `equal`.

  // A hash of a string: its characters' codes, folded.
  function stringHash(s) {
    let h = 0;
    for (let i = 0; i < s.length; i++) h = (Math.imul(h, 31) + s.charCodeAt(i)) | 0;
    return h;
  }

  // A hash that `equal` values share: a list by its elements and its tail, a
  // symbol or a string by its characters, a number by its value, and
  // anything else (`#t`, `#f`, the empty list, a vector) by what it is.
  function equalHash(x) {
    let h = 0;
    for (; x instanceof Pair; x = x.cdr) h = (Math.imul(h, 31) + equalHash(x.car)) | 0;
    let last;
    if (x instanceof Sym) last = stringHash(x.name);
    else if (typeof x === 'string') last = stringHash(x);
    else if (typeof x === 'number') last = x | 0;
    else if (x === true) last = 1;
    else if (x === false) last = 2;
    else if (x === null) last = 3;
    else last = 0;
    return (Math.imul(h, 31) + last) | 0;
  }

  // `hash-table-set!` of an `equal?` table.
  function equalTableSet(table, key, value) {
    const hash = equalHash(key);
    const bucket = table.get(hash);
    if (bucket === undefined) {
      table.set(hash, [{ key, value }]);
      return;
    }
    for (let i = 0; i < bucket.length; i++) {
      if (equal(bucket[i].key, key)) {
        bucket[i].value = value;
        return;
      }
    }
    bucket.push({ key, value });
  }

  // `hash-table-ref/default` of an `equal?` table.
  function equalTableRef(table, key, dflt) {
    const bucket = table.get(equalHash(key));
    if (bucket !== undefined) {
      for (let i = 0; i < bucket.length; i++) if (equal(bucket[i].key, key)) return bucket[i].value;
    }
    return dflt;
  }

  // SRFI 152's `string-split` with its default grammar, infix, and no limit:
  // the pieces of a string between occurrences of a delimiter, in a list built
  // in order, by JavaScript's own search; none for an empty string.
  function stringSplit(s, delimiter) {
    if (s.length === 0) return null;
    let head = null;
    let tail = null;
    let start = 0;
    for (;;) {
      const at = s.indexOf(delimiter, start);
      const piece = cons(s.slice(start, at === -1 ? s.length : at), null);
      if (tail === null) head = piece;
      else tail.cdr = piece;
      tail = piece;
      if (at === -1) return head;
      start = at + delimiter.length;
    }
  }

  // SRFI 152's `string-join` with its default grammar, infix: the strings of a
  // list with the delimiter between each two.
  function stringJoin(strings, delimiter) {
    if (strings === null) return '';
    let acc = strings.car;
    for (let xs = strings.cdr; xs !== null; xs = xs.cdr) acc = acc + delimiter + xs.car;
    return acc;
  }

  // ---------------------------------------------------------------------------
  // The program
  // ---------------------------------------------------------------------------

  const symKeys = datum('(alpha beta gamma delta epsilon zeta eta theta)');
  const strKeys = datum('("user" "item" "price" "qty" "tag" "note" "code" "kind")');
  const NODE = intern('node');

  function buildTables() {
    const tSym = new Map();
    const tStr = new Map();
    const tAst = new Map();
    forEach2((s, i) => tSym.set(s, i + 10), symKeys, iota(length(symKeys)));
    forEach2((k, i) => tStr.set(k, (i + 1) * 7), strKeys, iota(length(strKeys)));
    forEach((i) => equalTableSet(tAst, cons(NODE, cons(i, cons(i % 2 === 0, null))), i * 11), iota(16));
    // `(values t-sym t-str t-ast)`: an object of named fields.
    return { tSym, tStr, tAst };
  }

  function formatRecord(sym, str, val) {
    return '{"k":"' + sym.name + '","f":"' + str + '","v":' + String(val) + '}';
  }

  function hashText(n) {
    const { tSym, tStr, tAst } = buildTables();
    const symVec = toArray(symKeys);
    const strVec = toArray(strKeys);
    const sampleLine = 'alpha:beta:gamma:delta:item:code';
    // The named `let`, a loop.
    let i = 0;
    let acc = 0;
    while (i !== n) {
      const si = modulo(i, 8);
      const sym = symVec[si];
      const str = strVec[modulo(i + 3, 8)];
      // `hash-table-ref/default`: the tables' values are numbers, never undefined.
      const a = tSym.get(sym) ?? 0;
      const b = tStr.get(str) ?? 0;
      const c = equalTableRef(tAst, cons(NODE, cons(modulo(i, 16), cons(i % 2 === 0, null))), 0);
      const json = formatRecord(sym, str, a + b + c);
      const parts = stringSplit(sampleLine, ':');
      const joined = stringJoin(parts, '/');
      // `string-contains` answers where, or #f, and is only tested here.
      const hit = json.indexOf('"f":"') !== -1 && joined.startsWith('alpha');
      acc = modulo(acc + a + b + c + json.length + (hit ? 1 : 0), 1000000007);
      i = i + 1;
    }
    return acc;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `hash-text:${input1}:${count}`,
    count,
    thunk: () => hashText(hide(count, input1)),
    ok: (result) => result === output
  };
};
