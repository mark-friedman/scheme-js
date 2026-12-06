/**
 * A program the CLI runs that begins with `import` declarations sees what
 * they import and nothing else (R7RS 5.1, 5.6.1), and may not assign it; one
 * with none sees everything, as before, and may assign anything. Each test
 * runs `repl.js` in a child process, so these are Node-only.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import { assert } from '../harness/helpers.js';
import { runCli } from '../harness/cli_process.js';
import { LIBRARY_REWRITES, LIBRARY_REWRITES_OUTPUT } from './ahead_program_tests.js';

/**
 * Runs the tests of what a CLI program sees.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>} Resolves when every run has finished.
 */
export async function runCliProgramTests(logger) {
  if (typeof process === 'undefined') {
    logger.skip('CLI program tests (Node.js only)');
    return;
  }

  logger.title('CLI - a program sees what it imports');

  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'scheme-js-cli-program-'));
  const program = (name, source) => {
    const file = path.join(dir, name);
    fs.writeFileSync(file, source);
    return file;
  };

  try {
    const [imported, unimported, none, expression] = await Promise.all([
      runCli([program('imported.scm', "(import (scheme base) (scheme write)) (display (car '(1 2)))")]),
      runCli([program('unimported.scm', "(import (only (scheme base) car quote) (scheme write)) (display (cdr '(1 2)))")]),
      runCli([program('none.scm', "(display (cdr '(1 2)))")]),
      runCli(['-e', "(import (only (scheme base) car quote)) (cdr '(1 2))"])
    ]);
    assert(logger, 'a program sees what it imports', [imported.status, imported.stdout], [0, '1']);
    assert(logger, 'and nothing else',
      [unimported.status, /unbound variable: cdr/.test(unimported.stderr)], [1, true]);
    assert(logger, 'a program with no import declarations sees everything', [none.status, none.stdout], [0, '(2)']);
    assert(logger, 'code given with -e that begins with import declarations sees nothing else either',
      [expression.status, /unbound variable: cdr/.test(expression.stderr)], [1, true]);

    // A program that begins with import declarations is closed: what it
    // imports is the library's binding, which it may not assign, and the
    // assignment is refused as it is expanded, before it could run; what it
    // defines itself it may assign. One with no import declarations is open.
    logger.title('CLI - a program with imports may not assign what it imports');
    const assigns = program('assigns.scm',
      '(import (scheme base) (scheme write)) (display "before") (define (f) (set! car cdr)) (display "after")');
    const built = path.join(dir, 'assigns.mjs');
    const [closed, own, open, build] = await Promise.all([
      runCli([assigns]),
      runCli([program('own.scm', '(import (scheme base) (scheme write)) (define car 0) (set! car 5) (display car)')]),
      runCli([program('open.scm', "(set! car cdr) (display (car '(1 2)))")]),
      runCli(['--build', assigns, '-o', built])
    ]);
    assert(logger, 'assigning an imported procedure is refused, where the procedure assigning it is defined',
      [closed.status, closed.stdout, /cannot assign car: it is imported/.test(closed.stderr)], [1, 'before', true]);
    assert(logger, 'a name the program defined over its import is its own to assign',
      [own.status, own.stdout], [0, '5']);
    assert(logger, 'a program with no import declarations is open, and assigns what it sees',
      [open.status, open.stdout], [0, '(2)']);
    assert(logger, 'and a program that assigns an import is not built ahead of time',
      [build.status !== 0, /cannot assign car: it is imported/.test(`${build.stdout}${build.stderr}`),
        fs.existsSync(built)], [true, true, false]);

    // The tier compiles a closed program's code taking what it imports for
    // the primitives. Should the program define one of the names itself
    // after that code was compiled, the code falls back to interpreted
    // closures: a procedure compiled over its closure, and one that compiled
    // code made, before and after.
    logger.title('CLI - code that took an import for its primitive, after the program defines the name');
    const redefines = await runCli([program('redefines.scm', `(import (scheme base) (scheme write))
(define (first l) (car l))
(define (make) (lambda (l) (car l)))
(define g (make))
(define (use f) (let loop ((i 0) (acc '())) (if (< i 3) (loop (+ i 1) (cons (f '(1 2)) acc)) acc)))
(write (list (use first) (use g)))
(define (car x) 'mine)
(write (list (first '(1 2)) (g '(1 2)) (use first) (use g) ((make) '(1 2))))`)]);
    assert(logger, 'every procedure, compiled before or after, sees the program\'s own definition',
      [redefines.status, redefines.stdout], [0, '((1 1 1) (1 1 1))(mine mine (mine mine mine) (mine mine mine) mine)']);

    // The tier compiles a closed program's calls of library procedures as the
    // procedures' own code (src/compiler/cp0.scm), taking the names for the
    // library's: answering what the procedures do, and, should the program
    // define one of the names itself after that code was compiled, falling
    // back to interpreted closures of the code as the program wrote it.
    logger.title('CLI - calls of library procedures rewritten as their code');
    const [rewrites, rewritesRedefined] = await Promise.all([
      runCli([program('rewrites.scm', LIBRARY_REWRITES)]),
      runCli([program('rewrites-redefined.scm', `(import (scheme base) (scheme write) (srfi 1))
(define (doubled l) (map (lambda (x) (* 2 x)) l))
(define (odds l) (filter (lambda (x) (odd? x)) l))
(define (second l) (cadr l))
(define (make) (lambda (l) (map (lambda (x) (+ x 1)) l)))
(define g (make))
(define (use f) (let loop ((i 0) (acc '())) (if (< i 3) (loop (+ i 1) (cons (f '(1 2)) acc)) acc)))
(write (list (use doubled) (use odds) (use second) (use g)))
(define (map f l) 'mine)
(define (filter f l) 'mine)
(define (cadr l) 'own)
(write (list (doubled '(1 2)) (odds '(1 2)) (second '(1 2)) (g '(1 2))
             (use doubled) (use odds) (use second) (use g) ((make) '(1 2))))`)])
    ]);
    assert(logger, 'each answers what the library procedure does',
      [rewrites.status, rewrites.stdout], [0, LIBRARY_REWRITES_OUTPUT]);
    assert(logger, 'and every procedure, compiled before or after, sees the program\'s own definitions',
      [rewritesRedefined.status, rewritesRedefined.stdout],
      [0, '(((2 4) (2 4) (2 4)) ((1) (1) (1)) (2 2 2) ((2 3) (2 3) (2 3)))'
        + '(mine mine own mine (mine mine mine) (mine mine mine) (own own own) (mine mine mine) mine)']);

    // The tier writes a call of a small procedure the program defines as the
    // procedure's body (src/compiler/cp0.scm), where no code expanded so far
    // assigns its variable: here `first-of` and `third-of`, which `use` is
    // compiled copying once called twice; `second-of` is assigned by `swap!`,
    // expanded before `use` is compiled. Each later definition or `set!` of
    // one is expanded before it runs, and `use` falls back to its
    // interpreted closure: a definition again, a `set!` in compiled code, a
    // `set!` at the top level.
    logger.title('CLI - calls of small procedures written as their bodies, then assigned');
    const small = await runCli([program('small.scm', `(import (scheme base) (scheme write))
(define (first-of l) (car l))
(define (second-of l) (car (cdr l)))
(define (third-of l) (car (cddr l)))
(define (use l) (let loop ((i 0) (acc '())) (if (< i 2) (loop (+ i 1) (cons (list (first-of l) (second-of l) (third-of l)) acc)) acc)))
(define (swap!) (set! second-of (lambda (l) 'assigned)))
(write (list (use '(1 2 3)) (use '(1 2 3))))
(define (first-of l) 'redefined)
(write (use '(1 2 3)))
(swap!)
(write (use '(1 2 3)))
(set! third-of (lambda (l) 'set))
(write (use '(1 2 3)))`)]);
    assert(logger, 'each call sees the procedure the variable holds when it is made',
      [small.status, small.stdout],
      [0, '(((1 2 3) (1 2 3)) ((1 2 3) (1 2 3)))((redefined 2 3) (redefined 2 3))'
        + '((redefined assigned 3) (redefined assigned 3))((redefined assigned set) (redefined assigned set))']);

    // The CLI looks for libraries in the directory it runs in first; a file
    // there named like one a library of the system's includes is not
    // included in its place: what a library includes is found beside it.
    logger.title('CLI - run beside files named like what the system\'s libraries include');
    const beside = path.join(dir, 'beside');
    fs.mkdirSync(beside);
    fs.writeFileSync(path.join(beside, 'list.scm'), '(this is not the list library\n');
    fs.writeFileSync(path.join(beside, 'numbers.scm'), '(this is not the numbers library\n');
    const there = await runCli([program('there.scm', '(import (scheme base) (scheme write)) (write (list 1 2))')],
      { cwd: beside });
    assert(logger, 'a program run there sees the system\'s libraries as they are',
      [there.status, there.stdout, there.stderr], [0, '(1 2)', '']);

    // Debugged in DevTools, a procedure has to be compiled to be stepped
    // into, and the tier compiles one only on its second call; so with Node's
    // inspector on, or asked to, the CLI has every procedure compiled as it
    // is defined.
    logger.title('CLI - compiling every procedure, for DevTools');
    const once = program('once.scm', `(import (scheme base) (scheme write) (scheme-js interop))
      (define (once x) (+ x 1))
      (write (list (once 1) (eq? #t (js-ref once "$compiled"))))`);
    const inspect = ['--inspect=127.0.0.1:0'];
    const [plain, asked, inspected, declined] = await Promise.all([
      runCli([once]),
      runCli(['--devtools', once]),
      runCli([once], { nodeOptions: inspect }),
      runCli(['--no-devtools', once], { nodeOptions: inspect })
    ]);
    assert(logger, 'a procedure called once is not compiled', [plain.status, plain.stdout], [0, '(2 #f)']);
    assert(logger, 'but is with --devtools, as it is defined', [asked.status, asked.stdout], [0, '(2 #t)']);
    assert(logger, "and with Node's inspector on", [inspected.status, inspected.stdout], [0, '(2 #t)']);
    assert(logger, 'unless --no-devtools says not to', [declined.status, declined.stdout], [0, '(2 #f)']);
    // And DevTools draws Scheme's values as Scheme with the formatter
    // registered then (src/extras/scheme/devtools.scm).
    const formatters = program('formatters.scm', `(import (scheme base) (scheme write) (scheme-js interop))
      (write (not (js-undefined? (js-eval "globalThis.devtoolsFormatters"))))`);
    const [withFormatters, withoutFormatters] = await Promise.all([
      runCli(['--devtools', formatters]), runCli([formatters])]);
    assert(logger, "a custom formatter for DevTools is registered then, and only then",
      [withFormatters.stdout, withoutFormatters.stdout], ['#t', '#f']);

    // The CLI turns on Node's compile cache before it loads the system, so a
    // run after the first compiles the prebuilt tables from V8's cache rather
    // than parsing them again. Unless told otherwise, Node keeps the cache in
    // the temporary directory, which TMPDIR names.
    logger.title('CLI - the compile cache');
    const tmp = path.join(dir, 'tmp');
    fs.mkdirSync(tmp);
    const hello = program('hello.scm', '(import (scheme base) (scheme write)) (write (quote hello))');
    const cached = await runCli([hello], { env: { TMPDIR: tmp } });
    const cache = path.join(tmp, 'node-compile-cache');
    assert(logger, "a run writes Node's compile cache",
      [cached.status, cached.stdout, fs.existsSync(cache) && fs.readdirSync(cache).length > 0], [0, 'hello', true]);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
}
