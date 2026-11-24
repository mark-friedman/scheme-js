/**
 * What a JavaScript engine's own shell lacks of the host the JavaScript-based
 * columns of `compare_r7rs.js` expect, given before each program a shell runs
 * (`r7rs_shell_columns.js`).
 *
 * SpiderMonkey's shell (`js`, installed by jsvu as `sm`) and JavaScriptCore's
 * (`jsc`) have no Node: no `process`, no `fs`, no standard input as a stream.
 * What each has instead, and what this file makes of it:
 *
 *  - output: both have `print` and `printErr`; SpiderMonkey has `console`,
 *    JavaScriptCore's build from WebKit does not, so `console.log` and
 *    `console.error` are made from them where missing;
 *  - text encoding: neither has `TextEncoder` or `TextDecoder`, which our
 *    runtime constructs as it loads, so minimal UTF-8 ones are given;
 *  - a file's text: SpiderMonkey's `os.file.readFile`, JavaScriptCore's
 *    `readFile`, both as `shellReadFile(path)`;
 *  - the clock: both have `performance.now()`, which every column reads.
 *
 * The program's input reaches it as data the harness writes into a file run
 * before this one (`globalThis.R7RS_COUNT`, `globalThis.R7RS_INPUT`), never
 * through standard input, since neither shell can read standard input to its
 * end without a line-at-a-time loop the programs do not have.
 *
 * Nothing here is used under Node: the file is a classic script, run only by
 * the shells.
 */
(function () {
  const g = globalThis;

  // SpiderMonkey's `console` lacks some of the methods, such as `warn`, that
  // LIPS's standard library calls as it loads.
  // The shell's own printers, held here: Hoot's runtime takes the shell for
  // a browser-less console if it sees `printErr`, so its runs hide it.
  const print = g.print;
  const printErr = g.printErr;
  const join = (args) => Array.prototype.map.call(args, String).join(' ');
  if (typeof g.console === 'undefined') g.console = {};
  if (typeof g.console.log !== 'function') g.console.log = function () { print(join(arguments)); };
  if (typeof g.console.error !== 'function') g.console.error = function () { printErr(join(arguments)); };
  if (typeof g.console.info !== 'function') g.console.info = g.console.log;
  if (typeof g.console.warn !== 'function') g.console.warn = g.console.error;

  // LIPS's standard library reads `performance.timeOrigin` as it loads, to
  // make `current-second` from `performance.now()`.
  if (typeof g.performance.timeOrigin !== 'number') {
    Object.defineProperty(g.performance, 'timeOrigin', { value: Date.now() - g.performance.now() });
  }

  if (typeof g.TextEncoder === 'undefined') {
    /** Encodes a string as UTF-8 bytes. */
    g.TextEncoder = class TextEncoder {
      get encoding() { return 'utf-8'; }
      encode(text = '') {
        const bytes = [];
        for (const ch of String(text)) {
          const c = ch.codePointAt(0);
          if (c < 0x80) bytes.push(c);
          else if (c < 0x800) bytes.push(0xc0 | (c >> 6), 0x80 | (c & 63));
          else if (c < 0x10000) bytes.push(0xe0 | (c >> 12), 0x80 | ((c >> 6) & 63), 0x80 | (c & 63));
          else bytes.push(0xf0 | (c >> 18), 0x80 | ((c >> 12) & 63), 0x80 | ((c >> 6) & 63), 0x80 | (c & 63));
        }
        return new Uint8Array(bytes);
      }
    };
  }

  if (typeof g.TextDecoder === 'undefined') {
    /** Decodes UTF-8 bytes; a malformed sequence becomes U+FFFD. */
    g.TextDecoder = class TextDecoder {
      constructor(label = 'utf-8') {
        if (!/^utf-?8$/i.test(label)) throw new RangeError(`only UTF-8 is supported, not ${label}`);
      }
      get encoding() { return 'utf-8'; }
      decode(input = new Uint8Array(0)) {
        const b = input instanceof Uint8Array ? input
          : ArrayBuffer.isView(input) ? new Uint8Array(input.buffer, input.byteOffset, input.byteLength)
            : new Uint8Array(input);
        let out = '';
        for (let i = 0; i < b.length;) {
          const x = b[i];
          const need = x < 0x80 ? 0 : x >= 0xf0 && x < 0xf8 ? 3 : x >= 0xe0 ? 2 : x >= 0xc0 ? 1 : -1;
          if (need < 0) { out += '�'; i++; continue; }
          let c = need === 0 ? x : x & (0x3f >> need);
          let ok = true;
          for (let k = 1; k <= need; k++) {
            const y = b[i + k];
            if (y === undefined || (y & 0xc0) !== 0x80) { ok = false; break; }
            c = (c << 6) | (y & 63);
          }
          if (!ok) { out += '�'; i++; continue; }
          out += String.fromCodePoint(c);
          i += need + 1;
        }
        return out;
      }
    };
  }

  // SpiderMonkey's file functions, held now: Gambit's runtime, on its Node
  // path, assigns the global `os` its `require('os')`, which hides the shell's.
  const smFile = typeof g.os === 'object' && g.os.file ? g.os.file : null;

  /**
   * A file's text, by whichever function this shell has.
   * @param {string} file - Its path.
   * @returns {string}
   */
  g.shellReadFile = function (file) {
    if (smFile && smFile.readFile) return smFile.readFile(file);
    if (typeof g.readFile === 'function') return g.readFile(file);
    return g.read(file);
  };

  // === Files, after Node's `fs` ===
  //
  // Seven of the suite's programs open files: `read1`, `parsing`, `dynamic`
  // and `sjscompiler` read one, `ray`, `slatex` and `compiler` write them. Each
  // Scheme reaches files through Node's `fs` -- this implementation and Hoot
  // by its synchronous calls, Gambit and LIPS by its callbacks -- so the shells
  // are given the part of `fs` they call, over the shell's own whole-file
  // reads and writes: SpiderMonkey's `os.file.readFile(path, 'binary')` and
  // `os.file.writeTypedArrayToFile`, JavaScriptCore's `readFile(path,
  // 'binary')` and `writeFile`. An open file is held in memory and written
  // whole when closed, which is how these programs use files: each reads one
  // through, or writes one and closes it. Neither shell can delete a file, so
  // a deleted file is only marked gone, for the rest of the run.
  //
  // Descriptors 0, 1 and 2 are the program's input -- `R7RS_INPUT`, since a
  // shell reads standard input only a line at a time -- and the shell's
  // printers, which print whole lines: output is held until a line ends, and
  // the rest printed by `shellFs.flushOutput()`, which every driver calls last.

  /** Bytes with Node's `Buffer.toString`, which LIPS and Hoot call. */
  class ShellBuffer extends Uint8Array {
    toString(encoding = 'utf8', start = 0, end = this.length) {
      return new g.TextDecoder().decode(this.subarray(start, end));
    }
  }

  /**
   * An error as Node's `fs` makes one: Gambit encodes `code`, and the others
   * read only the message.
   */
  const fsError = (code, syscall, file) => {
    const messages = { ENOENT: 'no such file or directory', EBADF: 'bad file descriptor', EIO: 'i/o error' };
    const e = new Error(`${code}: ${messages[code]}, ${syscall}${file === undefined ? '' : ` '${file}'`}`);
    e.code = code;
    e.errno = { ENOENT: -2, EBADF: -9, EIO: -5 }[code];
    e.syscall = syscall;
    if (file !== undefined) e.path = file;
    return e;
  };

  const isSpiderMonkey = smFile !== null && typeof smFile.writeTypedArrayToFile === 'function';
  const encode = (text) => new g.TextEncoder().encode(String(text));
  const deleted = new Set();

  /** A file's bytes, read whole by the shell. */
  const readWhole = (file, syscall) => {
    if (deleted.has(file)) throw fsError('ENOENT', syscall, file);
    try {
      return new ShellBuffer(isSpiderMonkey ? smFile.readFile(file, 'binary') : g.readFile(file, 'binary'));
    } catch (e) {
      throw fsError('ENOENT', syscall, file);
    }
  };

  /** Writes a file whole by the shell. */
  const writeWhole = (file, bytes, syscall) => {
    try {
      if (isSpiderMonkey) smFile.writeTypedArrayToFile(file, bytes);
      else g.writeFile(file, bytes);
    } catch (e) {
      throw fsError('ENOENT', syscall, file);
    }
    deleted.delete(file);
  };

  const bytesOf = (data) => (typeof data === 'string' ? encode(data)
    : data instanceof Uint8Array ? data : new Uint8Array(data.buffer ?? data, data.byteOffset ?? 0, data.byteLength));

  /** A line printer: bytes in, whole lines out. */
  const linePrinter = (printLine) => {
    let held = [];
    return {
      write(bytes) {
        let from = 0;
        for (let i = 0; i < bytes.length; i++) {
          if (bytes[i] !== 10) continue;
          held.push(bytes.subarray(from, i));
          printLine(new g.TextDecoder().decode(concat(held)));
          held = [];
          from = i + 1;
        }
        if (from < bytes.length) held.push(bytes.slice(from));
      },
      flush() {
        if (held.length > 0) printLine(new g.TextDecoder().decode(concat(held)));
        held = [];
      }
    };
  };

  const concat = (parts) => {
    const out = new ShellBuffer(parts.reduce((n, p) => n + p.length, 0));
    let at = 0;
    for (const p of parts) { out.set(p, at); at += p.length; }
    return out;
  };

  const stdout = linePrinter((line) => print(line));
  const stderr = linePrinter((line) => printErr(line));
  let input = null;
  let inputAt = 0;

  /**
   * The open files: each its name, its bytes so far, where it is read or
   * written, and whether it is to be written back when closed.
   */
  const open = new Map();
  let nextFd = 3;

  const descriptor = (fd, syscall) => {
    const file = open.get(fd);
    if (!file) throw fsError('EBADF', syscall);
    return file;
  };

  /**
   * A stat of a file, a directory or a descriptor, as Gambit and LIPS ask it.
   * @param {number} size - Its size.
   * @param {string} kind - `file`, `directory` or `device`.
   */
  const stat = (size, kind = 'file') => ({
    size, isFile: () => kind === 'file', isDirectory: () => kind === 'directory', isSymbolicLink: () => false,
    isCharacterDevice: () => kind === 'device', isBlockDevice: () => false, isFIFO: () => false, isSocket: () => false,
    mtime: new Date(), mtimeMs: Date.now()
  });

  /**
   * Whether a path is a directory, as well as a shell can tell: SpiderMonkey
   * lists one; JavaScriptCore cannot, so a path that ends in a slash is taken
   * for one. Gambit asks it of its current directory as it starts.
   */
  const isDirectory = (file) => {
    if (isSpiderMonkey && typeof smFile.listDir === 'function') {
      try { smFile.listDir(file); return true; } catch (e) { return false; }
    }
    return file.endsWith('/');
  };

  const fs = {
    readFileSync(file, options) {
      const bytes = readWhole(String(file), 'open');
      const encoding = typeof options === 'string' ? options : options && options.encoding;
      return encoding ? bytes.toString() : bytes;
    },
    writeFileSync(file, data) { writeWhole(String(file), bytesOf(data), 'open'); },
    appendFileSync(file, data) {
      let before = new Uint8Array(0);
      try { before = readWhole(String(file), 'open'); } catch (e) { /* a new file */ }
      writeWhole(String(file), concat([before, bytesOf(data)]), 'open');
    },
    existsSync(file) {
      try { readWhole(String(file), 'access'); return true; } catch (e) { return false; }
    },
    statSync(file) {
      if (isDirectory(String(file))) return stat(0, 'directory');
      return stat(readWhole(String(file), 'stat').length);
    },
    lstatSync(file) { return fs.statSync(file); },
    unlinkSync(file) {
      readWhole(String(file), 'unlink');
      deleted.add(String(file));
    },
    rmSync(file, options) {
      try { fs.unlinkSync(file); } catch (e) { if (!(options && options.force)) throw e; }
    },
    openSync(file, flags = 'r') {
      const name = String(file);
      const writing = /[wa+]/.test(flags);
      const bytes = flags.startsWith('w') ? new ShellBuffer(0) : flags.startsWith('a')
        ? (() => { try { return readWhole(name, 'open'); } catch (e) { return new ShellBuffer(0); } })()
        : readWhole(name, 'open');
      const fd = nextFd++;
      open.set(fd, {
        name, bytes, length: bytes.length, at: flags.startsWith('a') ? bytes.length : 0,
        writing, dirty: writing && !flags.startsWith('r')
      });
      return fd;
    },
    closeSync(fd) {
      if (fd <= 2) return;
      const file = descriptor(fd, 'close');
      open.delete(fd);
      if (file.dirty) writeWhole(file.name, file.bytes.subarray(0, file.length), 'close');
    },
    fstatSync(fd) {
      if (fd <= 2) return stat(0, 'device');
      return stat(descriptor(fd, 'fstat').length);
    },
    readSync(fd, buffer, offset = 0, length = buffer.length - offset, position = null) {
      if (typeof offset === 'object' && offset !== null) ({ offset = 0, length = buffer.length - offset, position = null } = offset);
      if (fd === 0) {
        if (input === null) input = encode(g.R7RS_INPUT === undefined ? '' : g.R7RS_INPUT);
        const n = Math.min(length, input.length - inputAt);
        buffer.set(input.subarray(inputAt, inputAt + n), offset);
        inputAt += n;
        return n;
      }
      const file = descriptor(fd, 'read');
      const from = position === null || position === undefined ? file.at : position;
      const n = Math.max(0, Math.min(length, file.length - from));
      buffer.set(file.bytes.subarray(from, from + n), offset);
      if (position === null || position === undefined) file.at = from + n;
      return n;
    },
    writeSync(fd, data, offset, length, position) {
      let bytes;
      if (typeof data === 'string') {
        // `writeSync(fd, string[, position[, encoding]])`.
        bytes = encode(data);
        position = typeof offset === 'number' ? offset : null;
      } else {
        const all = bytesOf(data);
        const from = offset === undefined || offset === null ? 0 : offset;
        bytes = all.subarray(from, length === undefined || length === null ? all.length : from + length);
      }
      if (fd === 1) { stdout.write(bytes); return bytes.length; }
      if (fd === 2) { stderr.write(bytes); return bytes.length; }
      const file = descriptor(fd, 'write');
      const at = position === null || position === undefined ? file.at : position;
      const end = at + bytes.length;
      if (end > file.bytes.length) {
        const grown = new ShellBuffer(Math.max(end, file.bytes.length * 2, 4096));
        grown.set(file.bytes.subarray(0, file.length));
        file.bytes = grown;
      }
      file.bytes.set(bytes, at);
      file.length = Math.max(file.length, end);
      if (position === null || position === undefined) file.at = end;
      file.dirty = true;
      return bytes.length;
    },
    /** Prints what is held of a line on standard output or error. */
    flushOutput() { stdout.flush(); stderr.flush(); }
  };

  // The callback forms: each calls its synchronous form and then its
  // callback, at once -- Gambit's runtime is written for a callback that runs
  // before the call returns, and LIPS's makes a promise of it.
  const callbackForm = (sync) => function () {
    const args = Array.prototype.slice.call(arguments);
    const callback = args.pop();
    let result;
    try {
      result = sync.apply(fs, args);
    } catch (e) {
      callback(e);
      return;
    }
    callback(null, result, args[1]);
  };
  fs.readFile = callbackForm(fs.readFileSync);
  fs.writeFile = callbackForm(fs.writeFileSync);
  fs.appendFile = callbackForm(fs.appendFileSync);
  fs.stat = callbackForm(fs.statSync);
  fs.lstat = callbackForm(fs.lstatSync);
  fs.unlink = callbackForm(fs.unlinkSync);
  fs.close = callbackForm(fs.closeSync);
  fs.read = callbackForm(fs.readSync);
  fs.write = callbackForm(fs.writeSync);
  // `open(path, flags[, mode], callback)`: the mode, which the shells cannot
  // set, is dropped.
  fs.open = function (file, flags, mode, callback) {
    callbackForm(fs.openSync)(file, flags, typeof mode === 'function' ? mode : callback);
  };
  fs.constants = { F_OK: 0, R_OK: 4, W_OK: 2, X_OK: 1 };
  g.shellFs = fs;
  g.ShellBuffer = ShellBuffer;

  /**
   * Makes the shell look like Node to a program that checks for Node and then
   * asks it for what it needs: this implementation's file ports and Hoot's
   * runtime, which ask for `fs`, and Gambit's runtime, which `require`s six of
   * Node's modules as it starts. Only those runs call it, since BiwaScheme and
   * LIPS would take a `process` for Node and look for the rest of it.
   */
  g.shellNodeSurface = function () {
    const process = {
      versions: { node: 'shell' }, platform: 'shell', argv: ['shell'], env: {}, exitCode: undefined,
      stdin: { fd: 0 },
      stdout: { fd: 1, write(text) { stdout.write(bytesOf(text)); return true; } },
      stderr: { fd: 2, write(text) { stderr.write(bytesOf(text)); return true; } },
      // The run's directory, where a run names it: Gambit takes a directory
      // that does not begin with `/` for a Windows one, and joins a backslash to it.
      // A shell cannot ask for its own.
      cwd: () => g.R7RS_CWD ?? '.',
      // Our standard output port asks to be told of the exit, to write what it
      // holds; a shell has no such event, and the drivers flush instead.
      on() { return process; },
      exit(code) {
        fs.flushOutput();
        g.quit(code === undefined ? process.exitCode || 0 : code);
      },
      getBuiltinModule(name) {
        const bare = String(name).replace(/^node:/, '');
        if (bare === 'fs') return fs;
        if (bare === 'process') return process;
        if (bare === 'buffer') return { Buffer: g.Buffer };
        if (bare === 'stream/web') return {};
        // Gambit's runtime asks for these as it starts, on its Node path: the
        // host's name and directories for `host-name` and the like, `vm`
        // for nothing, and `child_process` only for `shell-command`, which
        // fails, as Node's does for a command it cannot find.
        if (bare === 'os') return { hostname: () => 'shell', tmpdir: () => '/tmp', homedir: () => '/' };
        if (bare === 'vm') return {};
        if (bare === 'child_process') {
          return {
            spawnSync: () => ({ status: null, stdout: '', stderr: '', error: fsError('ENOENT', 'spawnSync') })
          };
        }
        throw new Error(`a shell has no Node module ${name}`);
      }
    };
    g.process = process;
    g.require = (name) => process.getBuiltinModule(name);
    g.Buffer = {
      alloc: (n) => new ShellBuffer(n),
      from: (data, offset, length) => (data instanceof ArrayBuffer ? new ShellBuffer(data, offset, length)
        : typeof data === 'string' ? new ShellBuffer(encode(data)) : ShellBuffer.from(data))
    };
    // Hoot takes `printErr` for a shell without files, before it looks for
    // Node; the console above keeps its own hold on it.
    g.printErr = undefined;
  };
})();
