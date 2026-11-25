/**
 * The page a browser runs one run of the R7RS comparison in, as a shell runs
 * it (`r7rs_browser_columns.js`).
 *
 * A run on a JavaScript engine's shell is a list of scripts the shell runs in
 * turn in one global (`r7rs_shell_columns.js`), the first of them
 * `js_shell_host.js`, which builds what the programs need -- Node's `fs`, a
 * `process`, standard output a line at a time -- from what a shell has:
 * `print` and `printErr`, `readFile(path[, 'binary'])` and `writeFile`,
 * `quit`, and `load`. This script gives a page those same functions, so that
 * the same scripts run on it unchanged:
 *
 *  - `print` and `printErr`, and the page's `console`, collect the run's
 *    standard output and error;
 *  - `readFile` reads a file from the server that served the page, by a
 *    synchronous request, as a shell reads one from disk while the program
 *    waits; a relative name is the run's directory's, as a shell's is its
 *    working directory's; each file is asked for once, and kept;
 *  - `writeFile` keeps a file in the page, where `readFile` finds it: the
 *    programs that write files read only what they wrote, and a request per
 *    write would time the server, not the program;
 *  - `quit` ends the run with its status, and does not return;
 *  - `load` runs a script in the global, as an inline script, which a page
 *    runs as it is added: its classes become global bindings, as a shell's
 *    `load` makes them.
 *
 * A shell's run ends when its process does. A page has no such end, so this
 * script decides it: when the run calls `quit`; when it flushes the shell
 * host's output, which every driver does last; or, once its scripts have all
 * loaded, soon after it prints its result line or an error, or a second after
 * it last printed anything, for the programs that do neither -- a program
 * built ahead of time, the plain JavaScript kernels, Gambit's runtime, which
 * returns to the event loop when its program ends, as a shell's process exits
 * then. The suite's programs print only once they have run, so a program
 * that yields to the event loop as it runs, as Gambit's runtime does every
 * few thousand calls, is not taken for one that has ended. Then it posts
 * what the run printed to the address the server gave it, with what the
 * server needs to trust its time: whether the page was cross-origin isolated
 * -- without which Firefox and Safari coarsen `performance.now()` -- and
 * whether it was hidden at any moment of the run -- behind another window, or
 * under a locked screen -- when a browser slows its timers and the system may
 * lower its process's priority.
 *
 * What to run is in `globalThis.R7RS_RUN`, which the run's page sets before
 * this script: `{id, cwd, scripts: [{file, module}], resultUrl}`.
 */
(function () {
  const g = globalThis;
  const run = g.R7RS_RUN;
  const started = performance.now();
  const stdout = [];
  const stderr = [];
  const files = new Map();
  const decoder = new TextDecoder();
  let ended = false;
  let sawResult = false;
  let sawError = false;
  let lastOutput = performance.now();
  let hiddenDuringRun = document.visibilityState === 'hidden';
  document.addEventListener('visibilitychange', () => {
    if (document.visibilityState === 'hidden') hiddenDuringRun = true;
  });

  /** A path's address on the server: the path itself, each part escaped. */
  const urlOf = (file) => file.split('/').map(encodeURIComponent).join('/');

  /**
   * A path made absolute against the run's directory, its `.` and `..` taken out.
   * @param {string} file - The path.
   * @returns {string}
   */
  const resolve = (file) => {
    const text = String(file);
    const parts = [];
    for (const part of (text.startsWith('/') ? text : `${run.cwd}/${text}`).split('/')) {
      if (part === '' || part === '.') continue;
      if (part === '..') parts.pop();
      else parts.push(part);
    }
    return `/${parts.join('/')}`;
  };

  /**
   * A file's bytes, from the page if read or written already, else from the
   * server by a synchronous request. A page cannot ask a synchronous request
   * for bytes, so it asks for text in a character set that gives one
   * character per byte, the byte its low eight bits.
   * @param {string} file - An absolute path.
   * @returns {Uint8Array}
   */
  const bytesOf = (file) => {
    if (files.has(file)) return files.get(file);
    const request = new XMLHttpRequest();
    request.open('GET', urlOf(file), false);
    request.overrideMimeType('text/plain; charset=x-user-defined');
    request.send();
    if (request.status !== 200) throw new Error(`cannot open file ${file}`);
    const text = request.responseText;
    const bytes = new Uint8Array(text.length);
    for (let i = 0; i < text.length; i++) bytes[i] = text.charCodeAt(i) & 0xff;
    files.set(file, bytes);
    return bytes;
  };

  /**
   * Adds a line to standard output or error, noting a result line or an error.
   * @param {string[]} lines - Which.
   * @param {ArrayLike} args - What was printed.
   */
  const note = (lines, args) => {
    const line = Array.prototype.map.call(args, String).join(' ');
    lines.push(line);
    lastOutput = performance.now();
    if (line.includes('+!CSVLINE!+') || /^\s*ERROR/.test(line)) sawResult = true;
  };

  /** Lines as a process prints them: each ended by a newline. */
  const joined = (lines) => (lines.length > 0 ? `${lines.join('\n')}\n` : '');

  /**
   * Ends the run, once, and posts what it printed.
   * @param {number|null} status - Its exit status, if it gave one.
   */
  const end = (status) => {
    if (ended) return;
    ended = true;
    // After what is running now, so that a line it prints as it stops is kept.
    setTimeout(() => {
      fetch(run.resultUrl, {
        method: 'POST',
        body: JSON.stringify({
          stdout: joined(stdout), stderr: joined(stderr), status: status === undefined ? null : status,
          crossOriginIsolated: g.crossOriginIsolated === true, userAgent: navigator.userAgent,
          visibility: document.visibilityState, hiddenDuringRun: hiddenDuringRun || document.visibilityState === 'hidden',
          wallMs: performance.now() - started
        })
      });
    }, 0);
  };

  /** What `quit` throws, so that nothing after it runs. */
  class R7rsQuit extends Error {
    constructor(code) {
      super(`quit(${code})`);
      this.name = 'R7rsQuit';
    }
  }

  // === A shell's functions ===

  g.print = function () { note(stdout, arguments); };
  g.printErr = function () { note(stderr, arguments); };
  console.log = g.print;
  console.info = g.print;
  console.error = g.printErr;
  console.warn = g.printErr;

  g.readFile = (file, mode) => {
    const bytes = bytesOf(resolve(file));
    return mode === 'binary' ? bytes.slice() : decoder.decode(bytes);
  };

  g.writeFile = (file, data) => {
    const bytes = typeof data === 'string' ? new TextEncoder().encode(data) : new Uint8Array(data);
    files.set(resolve(file), bytes.slice());
  };

  g.quit = (code) => {
    end(code === undefined ? 0 : code);
    throw new R7rsQuit(code);
  };

  g.load = (file) => {
    const script = document.createElement('script');
    script.text = `${decoder.decode(bytesOf(resolve(file)))}\n//# sourceURL=${file}`;
    document.head.appendChild(script);
  };

  // === Errors ===

  const isQuit = (error) => error !== null && typeof error === 'object' && error.name === 'R7rsQuit';
  g.addEventListener('error', (event) => {
    if (isQuit(event.error)) return;
    note(stderr, [`error: ${event.message}`]);
    sawError = true;
  });
  g.addEventListener('unhandledrejection', (event) => {
    if (isQuit(event.reason)) return;
    note(stderr, [`error: ${event.reason?.message ?? event.reason}`]);
    sawError = true;
  });

  // === The run ===

  /**
   * Ends the run when the shell host's output is flushed, which every driver
   * does last: after what is running now, so that a `quit` that follows the
   * flush, as Gambit's exit does, gives its status.
   */
  const watchHost = () => {
    const host = g.shellFs;
    if (!host || host.r7rsWatched) return;
    const flush = host.flushOutput;
    host.flushOutput = function () {
      flush.apply(this, arguments);
      setTimeout(() => end(null), 0);
    };
    host.r7rsWatched = true;
  };

  /**
   * Notes that the run's scripts have all loaded: from now, a run that has
   * printed its result line, or an error, or anything at all, and then nothing
   * for a while, has ended.
   */
  const loaded = () => {
    const check = () => {
      if (ended) return;
      const quiet = performance.now() - lastOutput;
      if ((sawResult && quiet > 300) || (sawError && quiet > 500) || (stdout.length > 0 && quiet > 1000)) {
        end(null);
        return;
      }
      setTimeout(check, 50);
    };
    setTimeout(check, 50);
  };

  /** Runs the run's scripts in turn, each once the one before it has loaded. */
  const start = async () => {
    for (const script of run.scripts) {
      if (ended) break;
      await new Promise((done) => {
        const element = document.createElement('script');
        if (script.module) element.type = 'module';
        element.onload = done;
        element.onerror = () => {
          note(stderr, [`error: cannot load ${script.file}`]);
          sawError = true;
          done();
        };
        element.src = urlOf(script.file);
        document.head.appendChild(element);
      });
      watchHost();
    }
    loaded();
  };

  g.addEventListener('load', () => setTimeout(start, 0));

  g.r7rsPage = { stdout, stderr, loaded, watchHost, get ended() { return ended; } };
})();
