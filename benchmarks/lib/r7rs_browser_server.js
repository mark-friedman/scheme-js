/**
 * The server the browsers' runs of the R7RS comparison are served from
 * (`r7rs_browser_columns.js`), on this machine's loopback address only.
 *
 * A run is a list of scripts, each a file of this machine -- in the source
 * tree, or written for the run in the comparison's scratch directory -- that a
 * shell is given by its path (`r7rs_shell_columns.js`). So the server's
 * addresses are those paths: a file is served at its own absolute path, which
 * lets a module's relative imports, a runtime's `fetch` of its WebAssembly and
 * the page's reads of the program's files all name a file as they would in a
 * shell. Only files under the roots the server is given are served.
 *
 * Its own addresses are under `/__r7rs/`: a run's page, `/__r7rs/run/<id>`,
 * which sets the run and loads `r7rs_browser_page.js`; and the address the
 * page posts the run's output to, `/__r7rs/result/<id>`.
 *
 * Every response says the page is to be cross-origin isolated
 * (`Cross-Origin-Opener-Policy` and `Cross-Origin-Embedder-Policy`), since
 * Firefox and Safari coarsen `performance.now()` to a millisecond on a page
 * that is not, and that nothing is to be cached, since each run is to load
 * its scripts as the first did.
 *
 * Two runtimes decide they are in a browser by what a page has, and would
 * then read their input and write their output as a page's program does --
 * from nowhere, to the console -- where a shell's run gives them a Node to
 * read and write through. Each is told otherwise as it is served
 * (`patchServed`): Gambit's, by the global its own JavaScript sets to say it
 * is in a browser; Hoot's, at the one place it chooses a browser's input and
 * output. Neither changes how either runs a program.
 */

import fs from 'fs';
import http from 'http';
import path from 'path';

/**
 * The file an address names, if it is one the server may serve: under one of
 * its roots, once every link and `..` is resolved.
 * @param {string} urlPath - The address's path, unescaped.
 * @param {string[]} roots - The roots, each a real path.
 * @returns {string|null} The file's real path, or null.
 */
export function servedFile(urlPath, roots) {
  let real;
  try {
    real = fs.realpathSync(path.resolve('/', urlPath));
    if (!fs.statSync(real).isFile()) return null;
  } catch {
    return null;
  }
  return roots.some((root) => real === root || real.startsWith(`${root}${path.sep}`)) ? real : null;
}

/**
 * What tells Gambit's runtime it is in a browser: its own test, whether the
 * global object is the `window`.
 */
const GAMBIT_WEB = '_os_web = (function () { return this === this.window; })();';

/** Where Hoot's runtime chooses a browser's input and output. */
const HOOT_WEB = "} else if (typeof window !== 'undefined') { // web browser";

/**
 * A file's text as served: as it is, but for the two runtimes that would take
 * the page for a browser's program rather than a shell's.
 * @param {string} file - Its path.
 * @param {string} text - Its text.
 * @returns {string}
 * @throws {Error} If Hoot's runtime no longer has the check it is told about,
 *   rather than serve one that would read no input.
 */
export function patchServed(file, text) {
  if (text.includes(GAMBIT_WEB)) return text.replace(GAMBIT_WEB, '_os_web = false;');
  if (file.endsWith(`${path.sep}reflect-js${path.sep}reflect.js`)) {
    if (!text.includes(HOOT_WEB)) {
      throw new Error(`Hoot's runtime ${file} no longer chooses a browser's input and output where it is told not to`);
    }
    return text.replace(HOOT_WEB, "} else if (false) { // web browser: a run's page takes Node's path, as a shell's run does");
  }
  return text;
}

/**
 * A run's page: the run, then the page script.
 * @param {{id: number, cwd: string, scripts: Array<{file: string, module: boolean}>}} run - The run.
 * @param {string} pageScript - The page script's path.
 * @returns {string}
 */
export function runPage(run, pageScript) {
  // A `<` in the run's paths would otherwise end the script it is set in.
  const json = JSON.stringify({ id: run.id, cwd: run.cwd, scripts: run.scripts, resultUrl: `/__r7rs/result/${run.id}` })
    .replace(/</g, '\\u003c');
  return '<!doctype html>\n<html><head><meta charset="utf-8"><title>R7RS run</title>\n'
    + `<script>globalThis.R7RS_RUN = ${json};</script>\n`
    + `<script src="${pageScript.split('/').map(encodeURIComponent).join('/')}"></script>\n`
    + '</head><body></body></html>\n';
}

/**
 * What of a run's page's result may be taken as a measurement: what it
 * printed, unless the page was not cross-origin isolated, when its clock was
 * coarsened, or was hidden at some moment of the run, when its browser may have
 * slowed its timers and the system lowered its priority. A run refused keeps
 * no standard output, so no time is read from it, and says why on standard
 * error.
 * @param {{stdout: (string|undefined), stderr: (string|undefined), crossOriginIsolated: (boolean|undefined),
 *   hiddenDuringRun: (boolean|undefined)}} posted - What the page posted.
 * @returns {{stdout: string, stderr: string}}
 */
export function pageVerdict(posted) {
  const stderr = posted.stderr ?? '';
  if (posted.crossOriginIsolated === false) {
    return { stdout: '', stderr: `${stderr}error: the page was not cross-origin isolated, so its clock was coarsened\n` };
  }
  if (posted.hiddenDuringRun === true) {
    return {
      stdout: '',
      stderr: `${stderr}error: the page was hidden as the run ran -- behind a window, or under a locked screen -- `
        + 'so its timers and priority may have been lowered\n'
    };
  }
  return { stdout: posted.stdout ?? '', stderr };
}

/** Content types by extension; anything else is served as bytes. */
const TYPES = {
  '.js': 'text/javascript; charset=utf-8', '.mjs': 'text/javascript; charset=utf-8', '.wasm': 'application/wasm',
  '.html': 'text/html; charset=utf-8', '.json': 'application/json', '.scm': 'text/plain; charset=utf-8',
  '.sld': 'text/plain; charset=utf-8', '.txt': 'text/plain; charset=utf-8'
};

/** The headers every response has. */
const HEADERS = {
  'Cross-Origin-Opener-Policy': 'same-origin',
  'Cross-Origin-Embedder-Policy': 'require-corp',
  'Cross-Origin-Resource-Policy': 'same-origin',
  'Cache-Control': 'no-store'
};

/**
 * Starts the server.
 * @param {{roots: string[], pageScript: (string|undefined)}} options - The
 *   roots of what it serves, and the page script, `r7rs_browser_page.js`
 *   unless given, which must be under one of them.
 * @returns {Promise<{origin: string, expect: function(number, Object): Promise<Object>,
 *   cancel: function(number): void, close: function(): Promise<void>}>} Its
 *   origin; `expect(id, run)`, which gives run `id` its page and resolves to
 *   what the page posts; `cancel(id)`, which forgets a run; and `close()`.
 */
export function startServer({ roots, pageScript = path.join(path.dirname(new URL(import.meta.url).pathname), 'r7rs_browser_page.js') }) {
  const realRoots = roots.filter((r) => fs.existsSync(r)).map((r) => fs.realpathSync(r));
  const runs = new Map();
  const server = http.createServer((request, response) => {
    const reply = (status, body, type = 'text/plain; charset=utf-8') => {
      response.writeHead(status, { ...HEADERS, 'Content-Type': type });
      response.end(body);
    };
    let urlPath;
    try {
      urlPath = decodeURIComponent(new URL(request.url, 'http://localhost').pathname);
    } catch {
      reply(400, 'bad address');
      return;
    }
    const own = /^\/__r7rs\/(run|result)\/(\d+)$/.exec(urlPath);
    if (own) {
      const run = runs.get(Number(own[2]));
      if (!run) {
        reply(404, 'no such run');
        return;
      }
      if (own[1] === 'run' && request.method === 'GET') {
        reply(200, runPage({ id: Number(own[2]), ...run.run }, pageScript), TYPES['.html']);
        return;
      }
      if (own[1] === 'result' && request.method === 'POST') {
        const chunks = [];
        request.on('data', (c) => chunks.push(c));
        request.on('end', () => {
          reply(204, '');
          try {
            run.resolve(JSON.parse(Buffer.concat(chunks).toString('utf8')));
          } catch (e) {
            run.resolve({ stdout: '', stderr: `error: the page's result was not JSON: ${e.message}\n`, status: null });
          }
        });
        return;
      }
      reply(405, 'not allowed');
      return;
    }
    const file = request.method === 'GET' ? servedFile(urlPath, realRoots) : null;
    if (!file) {
      reply(404, 'not found');
      return;
    }
    const type = TYPES[path.extname(file)] ?? 'application/octet-stream';
    try {
      const bytes = fs.readFileSync(file);
      reply(200, type.startsWith('text/javascript') ? patchServed(file, bytes.toString('utf8')) : bytes, type);
    } catch (e) {
      reply(500, e.message);
    }
  });
  return new Promise((resolve, reject) => {
    server.on('error', reject);
    server.listen(0, '127.0.0.1', () => {
      const origin = `http://127.0.0.1:${server.address().port}`;
      resolve({
        origin,
        expect: (id, run) => new Promise((resolveRun) => runs.set(id, { run, resolve: resolveRun })),
        cancel: (id) => runs.delete(id),
        close: () => new Promise((done) => {
          server.closeAllConnections?.();
          server.close(() => done());
        })
      });
    });
  });
}
