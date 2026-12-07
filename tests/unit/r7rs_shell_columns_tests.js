/**
 * Unit tests for running the canonical R7RS suite's JavaScript-based Schemes
 * on other JavaScript engines (`benchmarks/lib/r7rs_shell_columns.js`): the
 * command line each engine is given, the columns and the groups they make,
 * the host a shell is given (`benchmarks/lib/js_shell_host.js`) -- its files
 * after Node's `fs` and the Node it can pretend to be -- the browser surface
 * Gambit's runtime reads its input and files through, the program that reads
 * its count from a global, Hoot's programs as they are assembled, and the
 * plain JavaScript programs, run without Node and each once to a right answer.
 *
 * The shells themselves are run only for what is cheap -- the host file and a
 * line of output -- and only where they are installed: the measurements are
 * the comparison's, not the tests'.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import vm from 'vm';
import { spawnSync } from 'child_process';
import { fileURLToPath, pathToFileURL } from 'url';

import {
  BROWSER_SURFACE, ENGINES, ENGINE_GROUPS, ENGINE_HINTS, SHELL_COLUMNS, gambitLibraries, gambitScripts
} from '../../benchmarks/lib/r7rs_shell_columns.js';
import { COLUMNS, GROUPS, HOOT_WRAPPER, runCommand } from '../../benchmarks/lib/r7rs_columns.js';
import {
  R7RS_DIR, assembleAhead, assembleUpstream, buildInput, mergeGlueImports
} from '../../benchmarks/lib/r7rs_protocol.js';
import { R7RS_BENCHMARKS } from '../../benchmarks/r7rs/manifest.js';
import { PLAIN_JS_PROGRAMS, runKernel } from '../../benchmarks/r7rs/plain_js_kernels.js';
import { assert, skip } from '../harness/helpers.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const HOST = path.join(HERE, '..', '..', 'benchmarks', 'lib', 'js_shell_host.js');

/**
 * Runs the host file in a fresh context that has only what a shell has.
 * @param {Object} shell - The shell's own globals: `print`, `printErr`, and
 *   its way of reading a file.
 * @returns {Object} The context, after the host file ran.
 */
function inShell(shell) {
  // V8 gives every context a `console`; JavaScriptCore's shell has none.
  const context = vm.createContext({ performance: { now: () => 1.5 }, print: () => {}, printErr: () => {}, ...shell });
  vm.runInContext('delete globalThis.console;', context);
  vm.runInContext(fs.readFileSync(HOST, 'utf8'), context);
  return context;
}

/**
 * Runs the engine tests.
 * @param {Object} logger - Test logger.
 */
export function runR7rsShellColumnsTests(logger) {
  logger.title('Running tests of the R7RS comparison on other JavaScript engines...');

  // === The command line ===

  {
    const engine = (key) => ENGINES.find((e) => e.key === key);
    const scripts = [
      { file: '/run/prefix.js', module: false }, { file: HOST, module: false }, { file: '/run/driver.mjs', module: true }
    ];
    assert(logger, 'SpiderMonkey is given every file by -f or -m, so none is taken as an argument',
      engine('sm').args(scripts), ['-f', '/run/prefix.js', '-f', HOST, '-m', '/run/driver.mjs']);
    assert(logger, 'JavaScriptCore is given each file in turn, a module after -m',
      engine('jsc').args(scripts), ['/run/prefix.js', HOST, '-m', '/run/driver.mjs']);
    assert(logger, 'Node imports the scripts before the program and skips the shell host',
      engine('node').args(scripts), ['--import', pathToFileURL('/run/prefix.js').href, '/run/driver.mjs']);
    assert(logger, 'Node is given its flags first, and the shells none',
      [engine('node').args(scripts, ['--experimental-wasm-exnref'])[0], engine('sm').args(scripts, ['--x']).includes('--x')],
      ['--experimental-wasm-exnref', false]);
  }

  // === The columns and groups ===

  {
    const names = SHELL_COLUMNS.map((c) => c.name);
    assert(logger, 'eight Schemes on three engines are twenty-four columns', names.length, 24);
    assert(logger, 'every engine column is named for its Scheme and engine',
      SHELL_COLUMNS.every((c) => c.name === `${c.family}-${c.engine}`), true);
    assert(logger, 'no engine column takes a stock column\'s name',
      names.filter((n) => COLUMNS.some((c) => c.name === n)), []);
    assert(logger, 'the engine columns\' names are distinct', new Set(names).size, names.length);
    const grouped = ENGINE_GROUPS.flatMap((g) => [...g.ours, ...g.theirs]);
    assert(logger, 'every column a group names exists', grouped.filter((n) => !names.includes(n)), []);
    assert(logger, 'one group per engine', ENGINE_GROUPS.length, ENGINES.length);
    assert(logger, 'each shell column calibrates from its Scheme on Node',
      Object.entries(ENGINE_HINTS).every(([name, [source]]) => names.includes(source)
        && source === name.replace(/-(sm|jsc)$/, '-node')), true);
    assert(logger, 'every column on SpiderMonkey and JavaScriptCore has a hint',
      Object.keys(ENGINE_HINTS).length, 16);
    assert(logger, 'Hoot is beside Gambit on every engine, and in the stocktake\'s compiled group',
      [ENGINE_GROUPS.every((g) => g.theirs.includes(`hoot-${g.ours[0].split('-').pop()}`)),
        GROUPS.find((g) => g.title === 'Compiled, on V8').theirs.includes('hoot')], [true, true]);
  }

  // === The host a shell is given ===

  {
    const printed = [];
    const errors = [];
    const shell = inShell({
      print: (line) => printed.push(line), printErr: (line) => errors.push(line),
      os: { file: { readFile: (file) => `text of ${file}` } }
    });
    vm.runInContext('console.log("a", 1); console.warn("w"); console.error("e");', shell);
    assert(logger, 'console.log prints a line by the shell\'s print', printed, ['a 1']);
    assert(logger, 'console.warn and console.error print to standard error', errors, ['w', 'e']);
    const text = 'héllo € 𝄞';
    assert(logger, 'TextEncoder and TextDecoder round-trip one-, two-, three- and four-byte characters',
      vm.runInContext(`new TextDecoder('utf-8').decode(new TextEncoder().encode(${JSON.stringify(text)}))`, shell), text);
    assert(logger, 'TextEncoder encodes as UTF-8',
      Array.from(vm.runInContext('new TextEncoder().encode("€")', shell)), [0xe2, 0x82, 0xac]);
    assert(logger, 'a malformed byte decodes as U+FFFD',
      vm.runInContext('new TextDecoder().decode(new Uint8Array([0x61, 0xff, 0x62]))', shell), 'a�b');
    assert(logger, 'a sequence cut short decodes as U+FFFD',
      vm.runInContext('new TextDecoder().decode(new Uint8Array([0x61, 0xe2, 0x82]))', shell), 'a��');
    assert(logger, 'shellReadFile reads by SpiderMonkey\'s os.file.readFile',
      vm.runInContext('shellReadFile("/x")', shell), 'text of /x');
    assert(logger, 'SpiderMonkey\'s files are still read once Gambit\'s runtime takes the global os for Node\'s',
      vm.runInContext('os = { hostname: () => "shell" }; shellReadFile("/y")', shell), 'text of /y');
    assert(logger, 'performance.timeOrigin is given, for LIPS', vm.runInContext('typeof performance.timeOrigin', shell), 'number');
  }

  {
    const jsc = inShell({ print: () => {}, printErr: () => {}, readFile: (file) => `jsc ${file}` });
    assert(logger, 'shellReadFile reads by JavaScriptCore\'s readFile', vm.runInContext('shellReadFile("/y")', jsc), 'jsc /y');
  }

  // === Files, after Node's fs ===

  {
    // A disk of SpiderMonkey's kind: whole files read and written as bytes.
    const disk = new Map([['in.txt', new TextEncoder().encode('héllo\nworld\n')]]);
    const printed = [];
    const shell = inShell({
      print: (line) => printed.push(line),
      os: {
        file: {
          readFile: (file, mode) => {
            if (!disk.has(file)) throw new Error(`can't open ${file}`);
            return mode === 'binary' ? disk.get(file).slice() : new TextDecoder().decode(disk.get(file));
          },
          writeTypedArrayToFile: (file, bytes) => disk.set(file, bytes.slice())
        }
      },
      R7RS_INPUT: '3\n25\n'
    });
    const run = (code) => vm.runInContext(code, shell);
    assert(logger, 'readFileSync gives text, given an encoding', run('shellFs.readFileSync("in.txt", "utf8")'), 'héllo\nworld\n');
    assert(logger, 'readFileSync gives bytes whose toString is their text, as a Buffer\'s',
      run('const b = shellFs.readFileSync("in.txt"); [b.length, b.toString()]'), [13, 'héllo\nworld\n']);
    assert(logger, 'a missing file is ENOENT, as Node reports it',
      run('try { shellFs.readFileSync("none") } catch (e) { e.code }'), 'ENOENT');
    run('const fd = shellFs.openSync("out.txt", "w"); shellFs.writeSync(fd, "ab"); '
      + 'shellFs.writeSync(fd, new TextEncoder().encode("xcdx"), 1, 2); shellFs.closeSync(fd);');
    assert(logger, 'a file written by descriptor is written whole when closed',
      new TextDecoder().decode(disk.get('out.txt')), 'abcd');
    run('shellFs.appendFileSync("out.txt", "e");');
    assert(logger, 'appendFileSync adds to the file', new TextDecoder().decode(disk.get('out.txt')), 'abcde');
    assert(logger, 'readSync reads by descriptor, from where it was',
      run('const r = shellFs.openSync("in.txt"); const buf = new Uint8Array(4); '
        + 'const n1 = shellFs.readSync(r, buf, 0, 4, null); const n2 = shellFs.readSync(r, buf, 0, 4, null); '
        + 'shellFs.closeSync(r); [n1, n2, buf[0]]'), [4, 4, 'l'.charCodeAt(0)]);
    assert(logger, 'existsSync and unlinkSync: a deleted file is gone for the rest of the run',
      run('const before = shellFs.existsSync("out.txt"); shellFs.unlinkSync("out.txt"); [before, shellFs.existsSync("out.txt")]'),
      [true, false]);
    assert(logger, 'descriptor 0 reads R7RS_INPUT, as standard input',
      run('const i = new Uint8Array(16); const n = shellFs.readSync(0, i, 0, 16); new TextDecoder().decode(i.subarray(0, n))'),
      '3\n25\n');
    run('shellFs.writeSync(1, "one\\ntw"); shellFs.writeSync(1, new TextEncoder().encode("o\\nthr"));');
    assert(logger, 'descriptor 1 prints whole lines, holding the rest', printed, ['one', 'two']);
    run('shellFs.flushOutput();');
    assert(logger, 'flushOutput prints what is held', printed, ['one', 'two', 'thr']);
    assert(logger, 'the callback forms call back at once, with Node\'s arguments',
      run('let got; shellFs.readFile("in.txt", (err, data) => { got = [err, data.toString()]; }); '
        + 'let missing; shellFs.stat("none", (err) => { missing = err.code; }); [got, missing]'),
      [[null, 'héllo\nworld\n'], 'ENOENT']);
    assert(logger, 'with no listing of directories, a path ending in a slash is taken for one',
      run('[shellFs.statSync("in.txt").isDirectory(), shellFs.statSync("/suite/").isDirectory()]'), [false, true]);
    assert(logger, 'open drops the mode it is given, and reads after it',
      run('let fdOf; shellFs.open("in.txt", "r", 0o666, (err, fd) => { fdOf = fd; }); typeof fdOf'), 'number');
  }

  {
    // A disk of JavaScriptCore's kind.
    const disk = new Map();
    const shell = inShell({
      readFile: (file) => { if (!disk.has(file)) throw new Error('Could not open file'); return disk.get(file).buffer; },
      writeFile: (file, bytes) => { disk.set(file, Uint8Array.from(bytes)); return bytes.length; }
    });
    vm.runInContext('shellFs.writeFileSync("j.txt", "jsc")', shell);
    assert(logger, 'files are read and written by JavaScriptCore\'s readFile and writeFile',
      vm.runInContext('shellFs.readFileSync("j.txt", "utf8")', shell), 'jsc');
  }

  // === The Node a shell can pretend to be ===

  {
    const printed = [];
    const errors = [];
    let quit = null;
    const shell = inShell({
      print: (line) => printed.push(line), printErr: (line) => errors.push(line),
      quit: (code) => { quit = code; }, readFile: () => { throw new Error('none'); }
    });
    vm.runInContext('shellNodeSurface();', shell);
    const run = (code) => vm.runInContext(code, shell);
    assert(logger, 'the process names Node, and gives the host file\'s fs',
      run('[process.versions.node, process.getBuiltinModule("node:fs") === shellFs, require("fs") === shellFs]'),
      ['shell', true, true]);
    run('process.stdout.write("out\\n"); console.error("err");');
    assert(logger, 'process.stdout writes lines, and the console still reaches the shell\'s printers',
      [printed, errors], [['out'], ['err']]);
    assert(logger, 'printErr is hidden, so that Hoot takes its Node path', run('typeof printErr'), 'undefined');
    assert(logger, 'Buffer.alloc gives bytes with toString', run('Buffer.alloc(3).toString().length'), 3);
    run('process.exit(4)');
    assert(logger, 'process.exit quits the shell with its status', quit, 4);
  }

  // === Gambit, as Node ===

  {
    const shell = inShell({ readFile: () => { throw new Error('none'); }, quit: () => {} });
    vm.runInContext('shellNodeSurface();', shell);
    const run = (code) => vm.runInContext(code, shell);
    assert(logger, 'Gambit\'s runtime sees no window, so takes its Node path',
      run('(function () { return this === this.window; })()'), false);
    assert(logger, 'require gives what Gambit\'s Node path asks for: os, vm, child_process',
      run('[typeof require("os").hostname(), typeof require("os").tmpdir(), typeof require("os").homedir(),'
        + ' typeof require("vm"), typeof require("child_process").spawnSync]'),
      ['string', 'string', 'string', 'object', 'function']);
    assert(logger, 'a shell runs no command: spawnSync fails as Node\'s does for a missing one',
      run('const r = require("child_process").spawnSync("sh", ["-c", "true"]); [r.status, r.error.code]'),
      [null, 'ENOENT']);
    assert(logger, 'Gambit has no browser surface: it runs as Node on every engine', 'gambit' in BROWSER_SURFACE, false);
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'gambit-run-'));
    const scripts = gambitScripts(path.join(dir, 'prefix.js'), '/built/fib.js', '20\n', '/suite');
    const prefix = vm.createContext({ shellNodeSurface: () => {} });
    vm.runInContext(fs.readFileSync(scripts[1].file, 'utf8'), prefix);
    assert(logger, 'Gambit\'s run names its program in __filename, which a shell lacks and its Node path reads',
      [scripts.map((s) => s.file).slice(-1)[0], vm.runInContext('__filename', prefix), vm.runInContext('typeof R7RS_INPUT', prefix)],
      ['/built/fib.js', '/built/fib.js', 'string']);
    const before = run('process.cwd()');
    run(fs.readFileSync(scripts[1].file, 'utf8').replace('globalThis.shellNodeSurface?.();', ''));
    assert(logger, 'a shell\'s working directory is the run\'s, where its prefix names it, else "."',
      [before, run('process.cwd()')], ['.', '/suite']);
    fs.rmSync(dir, { recursive: true });
  }

  // === Gambit's libraries, linked in ===

  {
    const lib = fs.mkdtempSync(path.join(os.tmpdir(), 'gambit-lib-'));
    const library = (n, sld, scm, built = ['409008']) => {
      fs.mkdirSync(path.join(lib, 'srfi', n), { recursive: true });
      fs.writeFileSync(path.join(lib, 'srfi', n, `${n}.sld`), sld);
      fs.writeFileSync(path.join(lib, 'srfi', n, `${n}.scm`), scm);
      for (const version of built) {
        fs.mkdirSync(path.join(lib, 'srfi', n, `${n}@gambit${version}@js`));
        fs.writeFileSync(path.join(lib, 'srfi', n, `${n}@gambit${version}@js`, `${n}.js`), '');
      }
    };
    const gambit = { lib, version: '409008' };
    library('1', '(define-library (srfi 1) (include "1.scm"))', '(##supply-module srfi/1)', ['409005', '409008']);
    library('14', '(define-library (srfi 14) (import (srfi 1)) (include "14.scm"))', '');
    library('13', '(define-library (srfi 13) (include "13.scm"))',
      '(##supply-module srfi/13)\n(##demand-module srfi/14)');
    library('2', '(define-library (srfi 2) (include "2.scm"))', '', ['409005']);
    const linked = gambitLibraries('(import (scheme base) (only (srfi 13) string-every) (srfi 1) (srfi 999))', gambit)
      .map((file) => path.relative(lib, file));
    assert(logger, 'a program\'s SRFIs are linked in, as Gambit compiled them, with those they need, each before its users',
      linked, ['srfi/1/1@gambit409008@js/1.js', 'srfi/14/14@gambit409008@js/14.js', 'srfi/13/13@gambit409008@js/13.js']);
    assert(logger, 'a SRFI Gambit did not compile for this version is linked as its source',
      gambitLibraries('(import (srfi 2))', gambit).map((file) => path.relative(lib, file)), ['srfi/2/2.sld']);
    assert(logger, 'a program that imports no SRFI links nothing, and does not ask gsc',
      gambitLibraries('(import (scheme base))'), []);
    fs.rmSync(lib, { recursive: true });
  }

  // === Hoot's programs ===

  {
    const merged = mergeGlueImports('(import (scheme base)\n        (scheme write))\n(display 1)\n',
      ';; glue\n(import (only (srfi srfi-60) bit-set?))\n(define x 1)\n');
    assert(logger, 'the glue\'s import joins the program\'s, and leaves the glue',
      [merged.source.startsWith('(import (scheme base)\n        (scheme write)\n       (only (srfi srfi-60) bit-set?))'),
        merged.glue.includes('(import'), merged.glue.includes('(define x 1)')], [true, false, true]);
    assert(logger, 'a glue with no import leaves both as they are',
      Object.values(mergeGlueImports('(import (scheme base))\n', '(define y 2)\n')), ['(import (scheme base))\n', '(define y 2)\n']);
    const fib = assembleUpstream('fib', HOOT_WRAPPER, undefined, 'hoot');
    assert(logger, 'a Hoot program begins with its import declaration, the prelude after it',
      [fib.split('\n').filter((l) => l.trim() !== '' && !l.startsWith(';')).join('\n').startsWith('(import'),
        fib.indexOf('(import') < fib.indexOf('(define (this-scheme-implementation-name)'),
        (fib.match(/^\(import\b/gm) ?? []).length], [true, true, 1]);
    const sjs = assembleUpstream('sjscompiler', HOOT_WRAPPER, undefined, 'hoot');
    assert(logger, 'sjscompiler for Hoot has one import declaration, with its glue\'s libraries in it',
      [(sjs.match(/^\(import\b/gm) ?? []).length, /\(import[^]*?srfi srfi-60[^]*?\)\)/.test(sjs.slice(0, sjs.indexOf('(define')))],
      [1, true]);
  }

  // === A build that reads its count from a global ===

  {
    const program = assembleAhead('fib', '20\n6765', 99, 'scheme-js-4-ahead', undefined, { countFromGlobal: true });
    assert(logger, 'the count is read from the global R7RS_COUNT', program.includes('(cons R7RS_COUNT (cdr \'(1\n'), true);
    assert(logger, 'the count given is not written in', program.includes('99'), false);
    assert(logger, 'nothing is imported to read it', program.includes('process-context'), false);
  }

  // === The plain kernels, without Node ===

  {
    assert(logger, 'runKernel reports the time of a right answer',
      /^\+!CSVLINE!\+plain-javascript,fib:10:2,\d/.test(runKernel('fib', '2\n10\n55\n')), true);
    assert(logger, 'runKernel reports a wrong answer as INCORRECT',
      runKernel('fib', '2\n10\n56\n'), '+!CSVLINE!+plain-javascript,fib:10:2,INCORRECT');
  }

  // === Every plain program, once, to a right answer ===

  // At the sizes the comparison runs, from the suite's directory, where the
  // programs that open files find them.
  {
    const here = process.cwd();
    process.chdir(R7RS_DIR);
    try {
      for (const name of PLAIN_JS_PROGRAMS) {
        const bench = R7RS_BENCHMARKS.find((b) => b.name === name);
        let line;
        try {
          line = runKernel(name, buildInput(name, bench.params, 1));
        } catch (e) {
          line = `threw ${e.message}`;
        }
        assert(logger, `the plain ${name} gives a right answer`, /^\+!CSVLINE!\+plain-javascript,[^,]+,\d/.test(line) ? 'a time' : line, 'a time');
      }
    } finally {
      process.chdir(here);
    }
  }

  // === The shells, where installed ===

  for (const key of ['sm', 'jsc']) {
    const engine = ENGINES.find((e) => e.key === key);
    const command = engine.command();
    if (!command) {
      skip(logger, `${engine.label} runs the host file`, 'not installed: npx jsvu --engines=spidermonkey,javascriptcore');
      continue;
    }
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'r7rs-shell-'));
    try {
      const script = path.join(dir, 'probe.js');
      fs.writeFileSync(script, 'console.log(new TextDecoder().decode(new TextEncoder().encode("\\u20ac")), typeof performance.now());');
      const ran = spawnSync(command, engine.args([{ file: HOST, module: false }, { file: script, module: false }]),
        { encoding: 'utf8', timeout: 30000 });
      assert(logger, `${engine.label} runs the host file and a script after it in one global`,
        (ran.stdout ?? '').trim(), '€ number');
    } finally {
      fs.rmSync(dir, { recursive: true, force: true });
    }
  }

  // === A run over its budget, and what it started ===

  // jsvu's `jsc` is a bash script that runs JavaScriptCore as its child, and
  // Kawa's launcher runs Java the same way: killing the process the harness
  // started left the engine running, a core busy for hours.
  if (process.platform !== 'win32') {
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'r7rs-group-'));
    try {
      const marker = path.join(dir, 'child.pid');
      const script = path.join(dir, 'wrapper.sh');
      fs.writeFileSync(script, `#!/bin/sh\nsleep 60 &\necho $! > ${marker}\nwait\n`);
      fs.chmodSync(script, 0o755);
      const ran = runCommand(script, [], { budget: 1, cwd: dir });
      assert(logger, 'a run over its budget is reported as over it', ran.error, 'exceeded the 1s budget');
      const child = parseInt(fs.readFileSync(marker, 'utf8'), 10);
      // A process killed is gone only once it is reaped, a moment later, and
      // later still under the load of the whole suite: it is given two seconds.
      let alive = true;
      for (let waited = 0; alive && waited < 2000; waited += 50) {
        try { process.kill(child, 0); } catch { alive = false; }
        if (alive) Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 50);
      }
      assert(logger, 'and what it started is stopped with it', alive, false);
      const done = runCommand('/bin/echo', ['+!CSVLINE!+x,y,1.5'], { budget: 5, cwd: dir });
      assert(logger, 'a run within its budget is read as before', done.seconds, 1.5);
      const missing = runCommand(path.join(dir, 'no-such-command'), [], { budget: 5, cwd: dir });
      assert(logger, 'a command that is not there is an error', missing.seconds === null && Boolean(missing.error), true);
    } finally {
      fs.rmSync(dir, { recursive: true, force: true });
    }
  }
}
