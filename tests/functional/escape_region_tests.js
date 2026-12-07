/**
 * @fileoverview Which way a continuation used only to escape goes.
 *
 * A `call/cc` whose continuation is only ever called is compiled as a region
 * (src/compiler/escape.scm): no capture is made, and an escape returns the
 * unwind sentinel to the region, which takes it (`callWithEscape` in
 * src/compiler/runtime.js). Where the region's frame was saved to the heap --
 * by a capture inside it, or a move of deep frames -- the driver or the run
 * holding it takes the escape; where JavaScript that is not compiled code
 * lies between, the escape is thrown past it. The answers are checked in both
 * tiers by tests/tiers/escape_tests.scm; these check, by the counts the
 * runtime keeps, that each way is the one taken, which only JavaScript can see.
 */

import { assert } from '../harness/helpers.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { writeString } from '../../src/core/primitives/io/printer.js';
import { settle, runAhead } from '../../src/compiler/runtime.js';
import { compileProgram } from '../../src/compiler/index.js';
import { nativeUnwinds } from '../../src/core/interpreter/unwind.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { globalContext } from '../../src/core/interpreter/context.js';
import { createInterpreter } from '../../src/core/interpreter/index.js';
import { withPrivateLibraries } from '../../src/core/interpreter/library_registry.js';
import { BUNDLED_SOURCES } from '../../src/packaging/bundled_libraries.js';
import { pageLibraries } from '../harness/page_libraries.js';

/**
 * What running more of a program changed in the runtime's counts.
 * @param {Object} before - The counts before.
 * @returns {{finished: number, jumps: number, escapesFound: number, escapesThrown: number}}
 */
function changed(before) {
  return {
    finished: nativeUnwinds.finished - before.finished,
    jumps: nativeUnwinds.jumps - before.jumps,
    handedDown: nativeUnwinds.handedDown - before.handedDown,
    escapesFound: nativeUnwinds.escapesFound - before.escapesFound,
    escapesThrown: nativeUnwinds.escapesThrown - before.escapesThrown
  };
}

/**
 * A program's definitions compiled, in the environment of its imports, as a
 * page runs a program that begins with them: closed, so that the procedures
 * the regions rely on -- `with-exception-handler`, the program's own -- are
 * known for good.
 * @param {string} definitions - The program's definitions.
 * @returns {Object} Ways to run more of it.
 */
function program(definitions) {
  const { interpreter, env: base } = createInterpreter();
  const { env, forms } = programEnvironment(
    parse(`(import (scheme base) (scheme-js interop)) ${definitions}`), analyze, interpreter, base);
  // Analyzed as `runProgramForm` analyzes a form, under the program's scope.
  globalContext.pushDefiningScope(env.libraryScope);
  try {
    compileProgram(forms.map((form) => analyze(form, env)), env, interpreter);
  } finally {
    globalContext.popDefiningScope();
  }
  return {
    env,
    /**
     * Runs expressions under the interpreter, as a page does.
     * @param {string} source - The expressions.
     * @returns {Object} The last one's value, written, and the counts.
     */
    run(source) {
      const before = { ...nativeUnwinds };
      let value;
      for (const form of parse(source)) {
        value = settle(runProgramForm(form, analyze, interpreter, env, { jsAutoConvert: 'raw' }));
      }
      return { value: writeString(value), ...changed(before) };
    },
    /**
     * Calls one of the program's procedures with no interpreter beneath, as
     * a program compiled ahead of time runs.
     * @param {string} name - The procedure.
     * @param {Array<*>} args - Its arguments, Scheme values.
     * @returns {Object} Its value, written, and the counts.
     */
    ahead(name, args) {
      const before = { ...nativeUnwinds };
      const value = writeString(runAhead(env.lookup(name), args));
      return { value, ...changed(before) };
    }
  };
}

/**
 * Runs the tests.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>}
 */
export async function runEscapeRegionTests(logger) {
  // The standard library loaded as a page loads it: its procedures restored
  // from their prebuilt tables, and its instances the ones the compiler
  // knows, so that a region may rely on `for-each` being the library's.
  const bundled = (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] ?? BUNDLED_SOURCES[name[name.length - 1]];
  const libraries = pageLibraries({ resolve: bundled, isShipped: (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] !== undefined });
  withPrivateLibraries({ resolver: libraries.resolve, hook: libraries.hook, restorer: libraries.restorer, share: libraries.share },
    () => regions(logger));
}

/**
 * The tests, in a registry of libraries of their own.
 * @param {Object} logger - Test logger.
 */
function regions(logger) {
  logger.title('Continuations used only to escape: regions, not captures');

  const escapes = program(`
    (define (find-first pred items)
      (call/cc (lambda (return)
                 (for-each (lambda (x) (if (pred x) (return x))) items)
                 #f)))
    (define (addc x y k) (if (zero? y) (k x) (addc (+ x 1) (- y 1) k)))
    (define (fibc x c)
      (if (zero? x)
          (c 0)
          (if (zero? (- x 1))
              (c 1)
              (addc (call/cc (lambda (c) (fibc (- x 1) c)))
                    (call/cc (lambda (c) (fibc (- x 2) c)))
                    c))))
    (define (guarded x) (guard (e (#t 'raised)) (if (symbol? x) (raise x) x)))
    (define kept #f)
    (define (keeps) (call/cc (lambda (k) (set! kept k) 1)))`);

  const found = escapes.run("(find-first even? '(1 3 4 5))");
  assert(logger, 'an escape from for-each makes no capture and no jump',
    [found.value, found.finished, found.jumps, found.escapesFound, found.escapesThrown], ['4', 0, 0, 0, 0]);
  const fib = escapes.run('(fibc 15 (lambda (n) n))');
  assert(logger, 'nor do the escapes fibc hands on through its own procedures',
    [fib.value, fib.finished, fib.jumps], ['610', 0, 0]);
  const returned = escapes.run('(guarded 5)');
  const raised = escapes.run("(guarded 'x)");
  assert(logger, 'nor does a guard, whether its body returns or raises',
    [returned.value, returned.finished, raised.value, raised.finished, raised.jumps], ['5', 0, 'raised', 0, 0]);
  const stored = escapes.run('(keeps)');
  assert(logger, 'a continuation stored is a capture still', [stored.value, stored.finished], ['1', 1]);

  const heap = program(`
    (define saved #f)
    (define (reentered-region)
      (let ((count 0) (results '()))
        (let ((r (call/cc
                  (lambda (k)
                    (let ((v (call/cc (lambda (c) (set! saved c) 0))))
                      (if (= v 2) (k 'escaped) (+ v 10)))))))
          (set! results (cons r results))
          (set! count (+ count 1))
          (if (< count 3) (saved count) (reverse results)))))
    (define (walk tree found)
      (cond ((pair? tree) (walk (car tree) found) (walk (cdr tree) found))
            ((eq? tree 'stop) (found 'found))
            (else #f)))
    (define (search tree) (call/cc (lambda (k) (walk tree k) 'none)))
    (define (deep-tree n)
      (let loop ((i 0) (tree (list 'stop)))
        (if (= i n) tree (loop (+ i 1) (cons tree '())))))`);
  const reentered = heap.run('(reentered-region)');
  assert(logger, 'a region saved by a capture inside it, re-entered, has its escape taken where its frame was saved',
    [reentered.value, reentered.escapesFound > 0], ['(10 11 escaped)', true]);
  const deep = heap.run('(search (deep-tree 50000))');
  assert(logger, 'as does one whose frames moved to the heap beneath a deep recursion',
    [deep.value, deep.escapesFound], ['found', 1]);

  const callback = program(`
    (define (from-callback)
      (guard (e (#t (list 'escaped e)))
        (js-invoke (vector 1 2) "forEach" (lambda (x . rest) (raise 'oops)))))`);
  const thrown = callback.run('(from-callback)');
  assert(logger, 'an escape from a JavaScript callback is thrown past the JavaScript',
    [thrown.value, thrown.escapesThrown, thrown.finished], ['(escaped oops)', 1, 0]);

  logger.title('With no interpreter beneath: a program compiled ahead of time');

  const aheadFound = escapes.ahead('find-first', [escapes.env.lookup('even?'), parse('(1 3 4 5)')[0]]);
  assert(logger, 'an escape from for-each makes no capture',
    [aheadFound.value, aheadFound.finished, aheadFound.jumps], ['4', 0, 0]);
  const aheadFib = escapes.ahead('fibc', [15, escapes.env.lookup('values')]);
  assert(logger, 'nor do fibc\'s', [aheadFib.value, aheadFib.finished], ['610', 0]);
  const aheadReentered = heap.ahead('reentered-region', []);
  assert(logger, 'a region re-entered has its escape taken by the driver holding its frame',
    [aheadReentered.value, aheadReentered.escapesFound > 0], ['(10 11 escaped)', true]);
  const aheadDeep = heap.ahead('search', [runAhead(heap.env.lookup('deep-tree'), [50000])]);
  assert(logger, 'and one beneath frames moved to the heap', [aheadDeep.value, aheadDeep.escapesFound], ['found', 1]);
}
