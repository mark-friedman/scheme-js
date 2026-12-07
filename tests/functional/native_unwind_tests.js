/**
 * @fileoverview Which way an unwind that reaches a run is finished.
 *
 * A capture made by compiled code, with only compiled frames between it and
 * the run beneath, is finished by a driver of the runtime's own, which keeps
 * the frames as a list and takes a continuation invoked from compiled code
 * running in it by a jump (`drive` in src/core/interpreter/unwind.js);
 * anything else is handed to the interpreter as before. The answers are
 * checked in both tiers by tests/tiers/continuation_tests.scm; these check,
 * by the counts the driver keeps, that each way is the one taken, which only
 * JavaScript can see.
 */

import { assert } from '../harness/helpers.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { writeString } from '../../src/core/primitives/io/printer.js';
import { settle, runAhead } from '../../src/compiler/runtime.js';
import { compileProgram } from '../../src/compiler/index.js';
import { nativeUnwinds } from '../../src/core/interpreter/unwind.js';
import { interpretedLibrary, installStandardLibrary } from '../harness/standard_library.js';

/**
 * An interpreter with the standard library compiled, a program's definitions
 * compiled into it, and what running more of it changes in the driver's
 * counts.
 * @param {string} definitions - The program's definitions.
 * @returns {{run: function(string): {value: string, finished: number, jumps: number, handedDown: number}}}
 */
function program(definitions) {
  const { interpreter, env } = interpretedLibrary();
  installStandardLibrary(env);
  const asts = parse(definitions).map((form) => analyze(form));
  compileProgram(asts, env, interpreter);
  return {
    env,
    /**
     * Calls one of the program's procedures with no interpreter beneath,
     * as a program compiled ahead of time runs (`runAhead`).
     * @param {string} name - The procedure.
     * @param {Array<*>} args - Its arguments, Scheme values.
     * @returns {{value: string, finished: number, jumps: number}}
     */
    ahead(name, args) {
      const before = { ...nativeUnwinds };
      const value = writeString(runAhead(env.lookup(name), args));
      return { value, finished: nativeUnwinds.finished - before.finished, jumps: nativeUnwinds.jumps - before.jumps };
    },
    run(source) {
      const before = { ...nativeUnwinds };
      let value;
      for (const form of parse(source)) {
        value = settle(interpreter.run(analyze(form), env, [], undefined, { jsAutoConvert: 'raw' }));
      }
      return {
        value: writeString(value),
        finished: nativeUnwinds.finished - before.finished,
        jumps: nativeUnwinds.jumps - before.jumps,
        handedDown: nativeUnwinds.handedDown - before.handedDown
      };
    }
  };
}

/**
 * Runs the tests.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>}
 */
export async function runNativeUnwindTests(logger) {
  logger.title('Unwinds finished by the driver, and handed to the interpreter');

  // The continuation is stored, so that it is captured: one only called is
  // compiled as a region instead (tests/functional/escape_region_tests.js).
  const escapes = program(`
    (define last-return #f)
    (define (find-first pred items)
      (call/cc (lambda (return)
                 (set! last-return return)
                 (for-each (lambda (x) (if (pred x) (return x))) items)
                 #f)))`);
  const escape = escapes.run("(find-first even? '(1 3 4 5))");
  assert(logger, 'a capture made by compiled code is finished by the driver, and its escape is a jump',
    [escape.value, escape.finished, escape.jumps, escape.handedDown], ['4', 1, 1, 0]);
  const none = escapes.run("(find-first even? '(1 3 5))");
  assert(logger, 'one never invoked is finished by the driver too',
    [none.value, none.finished, none.jumps], ['#f', 1, 0]);

  const reentry = program(`
    (define saved #f)
    (define (capture-and-return x) (+ x (call/cc (lambda (k) (set! saved k) 0))))
    (define (re-enter)
      (let ((count 0) (results '()))
        (let ((r (capture-and-return 10)))
          (set! results (cons r results))
          (set! count (+ count 1))
          (if (< count 3) (saved count) (reverse results)))))`);
  const within = reentry.run('(re-enter)');
  assert(logger, 're-entered by compiled code while its driver runs, by jumps',
    [within.value, within.finished, within.jumps], ['(10 11 12)', 1, 2]);
  const after = reentry.run('(saved 5)');
  assert(logger, 'invoked after its driver has returned, the interpreter way, giving the same answer',
    [after.value, after.jumps], ['(10 11 12 15)', 0]);

  // `between` is interpreted: it names `eval`, which the compiler
  // declines, so its frames are the interpreter's.
  const mixed = program(`
    (define (capture-here) (call/cc (lambda (k) (k 7))))
    (define (between f) (if #f (eval #f) (f)))
    (define (outer) (+ 1 (between capture-here)))`);
  const handed = mixed.run('(outer)');
  assert(logger, 'a capture beneath interpreter frames is handed to the interpreter',
    [handed.value, handed.finished], ['8', 0]);

  const deep = program(`
    (define (deep n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))`);
  const moved = deep.run('(deep 100000)');
  assert(logger, 'frames moved to the heap are moved by the interpreter, as before',
    [moved.value, moved.finished, moved.jumps], ['100000', 0, 0]);

  logger.title('With no interpreter beneath: a program compiled ahead of time');

  const tak = program(`
    (define (ctak x y z) (call/cc (lambda (k) (ctak-aux k x y z))))
    (define (ctak-aux k x y z)
      (if (not (< y x))
          (k z)
          (call/cc (lambda (k)
                     (ctak-aux k
                               (call/cc (lambda (k) (ctak-aux k (- x 1) y z)))
                               (call/cc (lambda (k) (ctak-aux k (- y 1) z x)))
                               (call/cc (lambda (k) (ctak-aux k (- z 1) x y))))))))`);
  const ctak = tak.ahead('ctak', [12, 8, 4]);
  assert(logger, 'a continuation taken at every call gives tak\'s answer, every capture finished by the driver',
    [ctak.value, ctak.finished > 0, ctak.jumps > 0], ['5', true, true]);

  assert(logger, 'an escape from for-each', escapes.ahead('find-first', [escapes.env.lookup('even?'), parse("(1 3 4 5)")[0]]).value, '4');
  const again = reentry.ahead('re-enter', []);
  assert(logger, 're-entered twice by jumps, after the procedure that took it returned',
    [again.value, again.jumps], ['(10 11 12)', 2]);
  assert(logger, 'and again after its driver has returned, through a driver of its own',
    writeString(runAhead(reentry.env.lookup('saved'), [5])), '(10 11 12 15)');
  const deepAhead = deep.ahead('deep', [100000]);
  assert(logger, 'a recursion 100,000 deep, its frames moved to the heap by the driver',
    [deepAhead.value, deepAhead.finished > 0], ['100000', true]);

  const values = program(`(define (two) (call/cc (lambda (k) (k 1 2))))
                          (define (sum-two) (call-with-values two +))`);
  assert(logger, 'a continuation given two values', values.ahead('sum-two', []).value, '3');

  // A frame a capture saves, the locals it saves, and the list the driver
  // keeps of them, are made by constructors, not as object literals: V8 keeps
  // statistics by the place a literal is made, and once the system had
  // loaded it took these, made at every capture, for long-lived, and
  // allocated them where only a full collection frees them.
  const kept = program(`(define saved #f)
                        (define (keep) (call/cc (lambda (k) (set! saved k) 1)))
                        (define (outer) (+ 1 (keep)))`);
  const plain = (object) => Object.getPrototypeOf(object) === Object.prototype;
  const nodes = () => {
    const listed = [];
    for (let node = kept.env.lookup('saved').frames; node !== null; node = node.next) listed.push(node);
    return listed;
  };
  kept.run('(outer)');
  const inProcess = nodes();
  kept.ahead('outer', []);
  const built = nodes();
  const literal = (n) => plain(n) || plain(n.frame) || plain(n.frame.slots);
  assert(logger, 'the frames a continuation keeps, their locals, and the list of them, are not object literals',
    [inProcess.length > 0, inProcess.some(literal), built.length > 0, built.some(literal)],
    [true, false, true, false]);

  // A compiled procedure stored as a method, as a `define-class` method is,
  // that raises: `js-invoke` calls it from the driver's compiled code on the
  // boundary JavaScript's calls of compiled code use
  // (`Interpreter.callCompiledEntry`), with no run between, so the handler's
  // escape is a jump that goes back out through that boundary to the driver,
  // as any exception goes through JavaScript. Handed to a run there, it was
  // taken for an error of the JavaScript's, and logged.
  // The handler's continuation is stored, so that it is captured; a guard's
  // is a region's, whose escape is thrown past the JavaScript instead
  // (tests/functional/escape_region_tests.js).
  const methods = program(`(define (fail-it) (raise 'failed))
                           (define last-k #f)
                           (define (catch-it o)
                             (call/cc (lambda (k)
                                        (set! last-k k)
                                        (with-exception-handler (lambda (e) (k e))
                                                                (lambda () (js-invoke o "fail"))))))`);
  methods.env.define('holder', { fail: methods.env.lookup('fail-it') });
  const logged = [];
  const realError = console.error;
  console.error = (...args) => logged.push(args);
  let caught;
  try {
    caught = methods.run('(catch-it holder)');
  } finally {
    console.error = realError;
  }
  assert(logger, 'a raise out of a compiled method, caught by a handler in the driver, by a jump that nothing logs',
    [caught.value, caught.jumps, logged.length], ['failed', 1, 0]);
}

