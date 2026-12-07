/**
 * What the plain JavaScript versions of the suite's programs share: Scheme's
 * data as a JavaScript programmer would represent it, a reader for the
 * programs' inputs and quoted constants, `equal?`, the suite's `hide`, and the
 * list procedures of `(scheme base)` the programs call, written as the plain
 * loops a JavaScript programmer would write.
 *
 * `README.md` beside this file gives the rules a translation follows.
 *
 * A script with no imports or exports, setting `globalThis.PlainScheme`, so
 * that a JavaScript shell or a page can load it before a program's file
 * (`r7rs_shell_columns.js`) and Node can import it (`plain_js_kernels.js`).
 */
(() => {
  // ---------------------------------------------------------------------------
  // Data
  // ---------------------------------------------------------------------------

  /** A pair. The empty list is `null`. */
  class Pair {
    /**
     * @param {*} car - The first element.
     * @param {*} cdr - The rest.
     */
    constructor(car, cdr) {
      this.car = car;
      this.cdr = cdr;
    }
  }

  /** A symbol: one object for each name, so that `eq?` is `===`. */
  class Sym {
    /** @param {string} name - Its name. */
    constructor(name) {
      this.name = name;
    }
  }

  const symbols = new Map();

  /**
   * The symbol of a name, `string->symbol`.
   * @param {string} name - The name.
   * @returns {Sym} The one symbol of that name.
   */
  const intern = (name) => {
    let s = symbols.get(name);
    if (s === undefined) {
      s = new Sym(name);
      symbols.set(name, s);
    }
    return s;
  };

  /**
   * A new pair.
   * @param {*} car - The first element.
   * @param {*} cdr - The rest.
   * @returns {Pair} The pair.
   */
  const cons = (car, cdr) => new Pair(car, cdr);

  /** The end-of-file object `read` returns at the end of its text. */
  const EOF = Object.freeze({ eof: true });

  // ---------------------------------------------------------------------------
  // Lists: the procedures of (scheme base) the programs call
  // ---------------------------------------------------------------------------

  /**
   * A list of the elements of a JavaScript array, for building data outside
   * the programs' timed work.
   * @param {Array} items - The elements.
   * @param {*} [tail=null] - What the last pair's cdr is.
   * @returns {Pair|null} The list.
   */
  const fromArray = (items, tail = null) => {
    let list = tail;
    for (let i = items.length - 1; i >= 0; i--) list = new Pair(items[i], list);
    return list;
  };

  /**
   * The elements of a list, as an array, `list->vector`.
   * @param {Pair|null} list - The list.
   * @returns {Array} Its elements.
   */
  const toArray = (list) => {
    const items = [];
    for (; list !== null; list = list.cdr) items.push(list.car);
    return items;
  };

  /**
   * `length`.
   * @param {Pair|null} list - A list.
   * @returns {number} How many elements it has.
   */
  const length = (list) => {
    let n = 0;
    for (; list !== null; list = list.cdr) n++;
    return n;
  };

  /**
   * `reverse`.
   * @param {Pair|null} list - A list.
   * @returns {Pair|null} A new list of its elements in reverse order.
   */
  const reverse = (list) => {
    let result = null;
    for (; list !== null; list = list.cdr) result = new Pair(list.car, result);
    return result;
  };

  /**
   * `append` of two lists: a copy of the first ending in the second.
   * @param {Pair|null} a - The first list.
   * @param {*} b - The second.
   * @returns {*} The appended list.
   */
  const append = (a, b) => {
    if (a === null) return b;
    const head = new Pair(a.car, null);
    let tail = head;
    for (a = a.cdr; a !== null; a = a.cdr) tail = tail.cdr = new Pair(a.car, null);
    tail.cdr = b;
    return head;
  };

  /**
   * `map` of a procedure over one list, applied from the first element.
   * @param {Function} f - The procedure.
   * @param {Pair|null} list - The list.
   * @returns {Pair|null} The list of its results.
   */
  const map = (f, list) => {
    if (list === null) return null;
    const head = new Pair(f(list.car), null);
    let tail = head;
    for (list = list.cdr; list !== null; list = list.cdr) tail = tail.cdr = new Pair(f(list.car), null);
    return head;
  };

  /**
   * `map` of a procedure over two lists, as far as the shorter.
   * @param {Function} f - The procedure.
   * @param {Pair|null} a - The first list.
   * @param {Pair|null} b - The second.
   * @returns {Pair|null} The list of its results.
   */
  const map2 = (f, a, b) => {
    if (a === null || b === null) return null;
    const head = new Pair(f(a.car, b.car), null);
    let tail = head;
    for (a = a.cdr, b = b.cdr; a !== null && b !== null; a = a.cdr, b = b.cdr) {
      tail = tail.cdr = new Pair(f(a.car, b.car), null);
    }
    return head;
  };

  /**
   * `for-each` of a procedure over one list.
   * @param {Function} f - The procedure.
   * @param {Pair|null} list - The list.
   */
  const forEach = (f, list) => {
    for (; list !== null; list = list.cdr) f(list.car);
  };

  /**
   * `list-tail`.
   * @param {Pair|null} list - A list.
   * @param {number} k - How many pairs to pass.
   * @returns {*} What is left.
   */
  const listTail = (list, k) => {
    for (; k > 0; k--) list = list.cdr;
    return list;
  };

  /**
   * `list-ref`.
   * @param {Pair} list - A list.
   * @param {number} k - An index.
   * @returns {*} Its element there.
   */
  const listRef = (list, k) => listTail(list, k).car;

  /**
   * `memq`.
   * @param {*} x - What to find.
   * @param {Pair|null} list - Where.
   * @returns {Pair|false} The list from its first `eq?` element, or false.
   */
  const memq = (x, list) => {
    for (; list !== null; list = list.cdr) if (list.car === x) return list;
    return false;
  };

  /**
   * `member`.
   * @param {*} x - What to find.
   * @param {Pair|null} list - Where.
   * @returns {Pair|false} The list from its first `equal?` element, or false.
   */
  const member = (x, list) => {
    for (; list !== null; list = list.cdr) if (equal(list.car, x)) return list;
    return false;
  };

  /**
   * `assq`.
   * @param {*} x - The key.
   * @param {Pair|null} alist - An association list.
   * @returns {Pair|false} Its first pair whose car is `eq?` to the key, or false.
   */
  const assq = (x, alist) => {
    for (; alist !== null; alist = alist.cdr) if (alist.car.car === x) return alist.car;
    return false;
  };

  /**
   * `assoc`.
   * @param {*} x - The key.
   * @param {Pair|null} alist - An association list.
   * @returns {Pair|false} Its first pair whose car is `equal?` to the key, or false.
   */
  const assoc = (x, alist) => {
    for (; alist !== null; alist = alist.cdr) if (equal(alist.car.car, x)) return alist.car;
    return false;
  };

  // ---------------------------------------------------------------------------
  // equal?
  // ---------------------------------------------------------------------------

  /**
   * `equal?`: pairs and vectors element by element, anything else `===` (a
   * number also as `eqv?` compares it, NaN with NaN).
   * @param {*} a - One value.
   * @param {*} b - Another.
   * @returns {boolean} Whether they are equal.
   */
  const equal = (a, b) => {
    for (;;) {
      if (a === b) return true;
      if (a instanceof Pair) {
        if (!(b instanceof Pair) || !equal(a.car, b.car)) return false;
        a = a.cdr;
        b = b.cdr;
        continue;
      }
      if (Array.isArray(a)) {
        if (!Array.isArray(b) || a.length !== b.length) return false;
        for (let i = 0; i < a.length; i++) if (!equal(a[i], b[i])) return false;
        return true;
      }
      return typeof a === 'number' && typeof b === 'number' && Number.isNaN(a) && Number.isNaN(b);
    }
  };

  // ---------------------------------------------------------------------------
  // The suite's hide
  // ---------------------------------------------------------------------------

  /**
   * `values` of one value, a procedure made once, as Scheme's `values` is.
   * @param {*} y - The value.
   * @returns {*} It.
   */
  const values = (y) => y;

  /**
   * The suite's `hide` (`src/common.scm`): returns its second argument through
   * a procedure chosen from a vector by the first, so that a compiler cannot
   * see that it is returned.
   * @param {number} r - Below 100 picks `values`, otherwise the identity.
   * @param {*} x - The value.
   * @returns {*} The value.
   */
  const hide = (r, x) => {
    const v = [values, (y) => y];
    const i = r < 100 ? 0 : 1;
    return v[i](x);
  };

  // ---------------------------------------------------------------------------
  // Reading Scheme data
  // ---------------------------------------------------------------------------

  const QUOTES = { "'": 'quote', '`': 'quasiquote', ',': 'unquote', ',@': 'unquote-splicing' };
  const NAMED_CHARS = {
    space: ' ', newline: '\n', tab: '\t', nul: '\0', null: '\0', return: '\r', linefeed: '\n',
    altmode: '\x1b', escape: '\x1b', backspace: '\b', delete: '\x7f', rubout: '\x7f', alarm: '\x07', page: '\f'
  };
  /**
   * Whether a character ends a token: whitespace, a parenthesis, a string's quote, a comment's
   * semicolon or a quote mark. Compared, not matched by a regular expression, as a reader written
   * by hand compares them.
   * @param {string|undefined} c - The character, or undefined at the end of the text.
   * @returns {boolean}
   */
  const isDelimiter = (c) => c === ' ' || c === '\n' || c === '(' || c === ')' || c === '\t' || c === '\r'
    || c === ';' || c === '"' || c === "'" || c === '\f' || c === '\v';

  /**
   * A reader of Scheme data from a text, `read` over a string port: numbers as
   * JavaScript numbers, symbols as `Sym`s, strings as JavaScript strings,
   * characters as one-character strings, lists as `Pair`s ending in `null`,
   * vectors as arrays, `#t` and `#f` as `true` and `false`. With `bigIntegers` set, integers are
   * read as `BigInt`s instead, for a program whose integers outgrow a number (`pi`, `chudnovsky`).
   */
  class Reader {
    /** @param {string} text - The text to read. */
    constructor(text) {
      this.text = text;
      this.pos = 0;
      this.bigIntegers = false;
    }

    /**
     * Passes whitespace and comments: `;` to the end of a line, `#| |#`
     * nested, and `#;` and the datum after it.
     */
    skip() {
      const t = this.text;
      for (;;) {
        const c = t[this.pos];
        if (c === undefined) return;
        if (c === ' ' || c === '\n' || c === '\t' || c === '\r' || c === '\f') {
          this.pos++;
        } else if (c === ';') {
          while (this.pos < t.length && t[this.pos] !== '\n') this.pos++;
        } else if (c === '#' && t[this.pos + 1] === '|') {
          let depth = 1;
          this.pos += 2;
          while (depth > 0 && this.pos < t.length) {
            if (t[this.pos] === '|' && t[this.pos + 1] === '#') { depth--; this.pos += 2; }
            else if (t[this.pos] === '#' && t[this.pos + 1] === '|') { depth++; this.pos += 2; }
            else this.pos++;
          }
        } else if (c === '#' && t[this.pos + 1] === ';') {
          this.pos += 2;
          this.read();
        } else {
          return;
        }
      }
    }

    /**
     * The next datum, or `EOF` at the end of the text.
     * @returns {*} The datum.
     */
    read() {
      this.skip();
      const t = this.text;
      if (this.pos >= t.length) return EOF;
      const c = t[this.pos];
      if (c === '(' || c === '[') {
        this.pos++;
        return this.readList(c === '(' ? ')' : ']');
      }
      if (c === ')' || c === ']') throw new Error(`unexpected ${c} at ${this.pos}`);
      if (c === "'" || c === '`' || c === ',') {
        const mark = c === ',' && t[this.pos + 1] === '@' ? ',@' : c;
        this.pos += mark.length;
        return new Pair(intern(QUOTES[mark]), new Pair(this.read(), null));
      }
      if (c === '"') return this.readString();
      if (c === '#') {
        const d = t[this.pos + 1];
        if (d === '(') {
          this.pos += 2;
          return toArray(this.readList(')'));
        }
        if (d === '\\') return this.readChar();
        if (d === 'u' && t.startsWith('#u8(', this.pos)) {
          this.pos += 4;
          return Uint8Array.from(toArray(this.readList(')')));
        }
      }
      return this.readAtom();
    }

    /**
     * The rest of a list whose opening parenthesis has been read.
     * @param {string} close - The closing parenthesis.
     * @returns {Pair|null} The list.
     */
    readList(close) {
      const items = [];
      let tail = null;
      for (;;) {
        this.skip();
        const c = this.text[this.pos];
        if (c === undefined) throw new Error('end of text inside a list');
        if (c === close) {
          this.pos++;
          return fromArray(items, tail);
        }
        if (c === '.' && (this.pos + 1 >= this.text.length || isDelimiter(this.text[this.pos + 1]))) {
          this.pos++;
          tail = this.read();
          this.skip();
          if (this.text[this.pos] !== close) throw new Error(`expected ${close} after a dotted tail`);
          this.pos++;
          return fromArray(items, tail);
        }
        items.push(this.read());
      }
    }

    /**
     * A string literal.
     * @returns {string} Its characters.
     */
    readString() {
      const t = this.text;
      let s = '';
      this.pos++;
      for (;;) {
        const c = t[this.pos++];
        if (c === '"') return s;
        if (c === undefined) throw new Error('end of text inside a string');
        if (c !== '\\') {
          s += c;
          continue;
        }
        const e = t[this.pos++];
        if (e === 'n') s += '\n';
        else if (e === 't') s += '\t';
        else if (e === 'r') s += '\r';
        else if (e === 'a') s += '\x07';
        else if (e === 'x') {
          const end = t.indexOf(';', this.pos);
          s += String.fromCodePoint(parseInt(t.slice(this.pos, end), 16));
          this.pos = end + 1;
        } else if (e === '\n' || e === ' ' || e === '\t') {
          // A line continuation: the rest of this line's whitespace, the newline, and the next line's.
          this.pos--;
          while (t[this.pos] === ' ' || t[this.pos] === '\t') this.pos++;
          if (t[this.pos] === '\n') this.pos++;
          while (t[this.pos] === ' ' || t[this.pos] === '\t') this.pos++;
        } else s += e;
      }
    }

    /**
     * A character literal, `#\` and a character, a name or `x` and hex digits.
     * @returns {string} The character.
     */
    readChar() {
      const t = this.text;
      this.pos += 2;
      const start = this.pos;
      this.pos++;
      while (this.pos < t.length && !isDelimiter(t[this.pos])) this.pos++;
      const token = t.slice(start, this.pos);
      if (token.length === 1) return token;
      const named = NAMED_CHARS[token.toLowerCase()];
      if (named !== undefined) return named;
      if (token[0] === 'x' || token[0] === 'U' || token[0] === 'u') return String.fromCodePoint(parseInt(token.slice(1), 16));
      // A character followed directly by something not a delimiter, such as `#\a)`, read as one.
      this.pos = start + 1;
      return t[start];
    }

    /**
     * A number, a boolean, or a symbol.
     * @returns {*} The datum.
     */
    readAtom() {
      const t = this.text;
      const start = this.pos;
      if (t[this.pos] === '|') {
        const end = t.indexOf('|', this.pos + 1);
        this.pos = end + 1;
        return intern(t.slice(start + 1, end));
      }
      while (this.pos < t.length && !isDelimiter(t[this.pos])) this.pos++;
      const token = t.slice(start, this.pos);
      if (token === '#t' || token === '#true') return true;
      if (token === '#f' || token === '#false') return false;
      if (this.bigIntegers && /^[+-]?\d+$/.test(token)) return BigInt(token);
      // Only a token that starts as a number can be one.
      const c = token[0];
      const number = (c >= '0' && c <= '9') || c === '+' || c === '-' || c === '.' || c === '#' ? parseNumber(token) : null;
      return number === null ? intern(token) : number;
    }
  }

  /**
   * A token as a number, or null if it is not one: integers, decimals,
   * exponents, `n/d`, `+inf.0`, `-inf.0`, `+nan.0`, and `#e`/`#i` prefixes.
   * @param {string} token - The token.
   * @returns {number|null} The number.
   */
  const parseNumber = (token) => {
    let s = token;
    if (s.startsWith('#e') || s.startsWith('#i')) s = s.slice(2);
    if (s === '+inf.0') return Infinity;
    if (s === '-inf.0') return -Infinity;
    if (s === '+nan.0' || s === '-nan.0') return NaN;
    if (/^[+-]?(\d+\.?\d*|\.\d+)(e[+-]?\d+)?$/i.test(s)) return Number(s);
    const ratio = /^([+-]?\d+)\/(\d+)$/.exec(s);
    return ratio ? Number(ratio[1]) / Number(ratio[2]) : null;
  };

  /**
   * The datum a text holds, for a program's quoted constants, read once as the
   * program loads.
   * @param {string} text - The text of one datum.
   * @returns {*} The datum.
   */
  const datum = (text) => new Reader(text).read();

  // ---------------------------------------------------------------------------
  // Files
  // ---------------------------------------------------------------------------

  const nodeFs = typeof process !== 'undefined' && process.getBuiltinModule ? process.getBuiltinModule('fs') : null;

  /**
   * Node's `fs`, or in a JavaScript shell or a page the part of it the host file gives
   * (`benchmarks/lib/js_shell_host.js`'s `shellFs`).
   * @returns {Object} The file system.
   */
  const fileSystem = () => nodeFs ?? globalThis.shellFs;

  /**
   * A file's text: Node's `fs`, or a JavaScript shell's `shellReadFile`
   * (`benchmarks/lib/js_shell_host.js`).
   * @param {string} file - Its path, from the suite's directory.
   * @returns {string} Its text.
   */
  const readFile = (file) => (nodeFs ? nodeFs.readFileSync(file, 'utf8') : globalThis.shellReadFile(file));

  /**
   * Writes a file's text, replacing what it held.
   * @param {string} file - Its path, from the suite's directory.
   * @param {string} text - The text.
   */
  const writeFile = (file, text) => fileSystem().writeFileSync(file, text);

  /**
   * `file-exists?`.
   * @param {string} file - Its path, from the suite's directory.
   * @returns {boolean} Whether there is a file there.
   */
  const fileExists = (file) => fileSystem().existsSync(file);

  /**
   * `delete-file`.
   * @param {string} file - Its path, from the suite's directory.
   */
  const deleteFile = (file) => fileSystem().unlinkSync(file);

  globalThis.PlainScheme = {
    Pair, Sym, EOF, Reader, intern, cons, fromArray, toArray, length, reverse, append, map, map2, forEach,
    listTail, listRef, memq, member, assq, assoc, equal, hide, datum, readFile, writeFile, fileExists, deleteFile
  };
  globalThis.PLAIN_JS_KERNELS ??= {};
})();
