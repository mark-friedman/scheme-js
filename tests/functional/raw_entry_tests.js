/**
 * @fileoverview Procedures' entries on raw doubles, as JavaScript sees them.
 *
 * A compiled procedure that works on inexact reals may have an entry on raw
 * doubles (src/compiler/raw.scm): `$proc$d`, which its fast form enters, and
 * the keyed entry other procedures' entries call, a property of the procedure
 * named for its arity (`$raw3` for three parameters), taking a mask of which
 * arguments are raw doubles, the arguments and the room left on the stack,
 * and answering a raw double or a Scheme value. The answers are checked in
 * both tiers by tests/tiers/raw_entry_tests.scm; these check what only
 * JavaScript can see: which procedures have the keyed entry, what it takes
 * and how it fails, that another entry's call goes through it -- through the
 * closure a page's program holds, which runs as the compiled procedure
 * (`runCompiled` in src/core/interpreter/values.js) -- and that a closure run
 * interpreted again has none.
 */

import { assert } from '../harness/helpers.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { writeString } from '../../src/core/primitives/io/printer.js';
import { settle, runAhead, rawFail, rawRoom, rawAbsent } from '../../src/compiler/runtime.js';
import { compileProgram } from '../../src/compiler/index.js';
import { runInterpreted } from '../../src/core/interpreter/values.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { globalContext } from '../../src/core/interpreter/context.js';
import { createInterpreter } from '../../src/core/interpreter/index.js';
import { withPrivateLibraries } from '../../src/core/interpreter/library_registry.js';
import { BUNDLED_SOURCES } from '../../src/packaging/bundled_libraries.js';
import { pageLibraries } from '../harness/page_libraries.js';

/**
 * A program's definitions compiled, in the environment of its imports, as a
 * page runs a program that begins with them.
 * @param {string} definitions - The program's definitions.
 * @returns {Object} Its environment, and ways to run more of it.
 */
function program(definitions) {
  const { interpreter, env: base } = createInterpreter();
  const { env, forms } = programEnvironment(
    parse(`(import (scheme base) (scheme inexact)) ${definitions}`), analyze, interpreter, base);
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
     * @returns {string} The last one's value, written.
     */
    run(source) {
      let value;
      for (const form of parse(source)) {
        value = settle(runProgramForm(form, analyze, interpreter, env, { jsAutoConvert: 'raw' }));
      }
      return writeString(value);
    },
    /**
     * Calls one of the program's procedures with no interpreter beneath, as
     * a program compiled ahead of time runs.
     * @param {string} name - The procedure.
     * @param {Array<*>} args - Its arguments, Scheme values.
     * @returns {string} Its value, written.
     */
    ahead(name, args) {
      return writeString(runAhead(env.lookup(name), args));
    }
  };
}

/**
 * What a thunk throws, or what it answers if it throws nothing.
 * @param {Function} thunk - The thunk.
 * @returns {*}
 */
function thrown(thunk) {
  try {
    return thunk();
  } catch (e) {
    return e;
  }
}

/**
 * Runs the tests.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>}
 */
export async function runRawEntryTests(logger) {
  // The standard library loaded as a page loads it: its procedures restored
  // from their prebuilt tables, so that the entries apply its primitives.
  const bundled = (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] ?? BUNDLED_SOURCES[name[name.length - 1]];
  const libraries = pageLibraries({ resolve: bundled, isShipped: (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] !== undefined });
  withPrivateLibraries({ resolver: libraries.resolve, hook: libraries.hook, restorer: libraries.restorer, share: libraries.share },
    () => entries(logger));
}

/**
 * The tests, in a registry of libraries of their own.
 * @param {Object} logger - Test logger.
 */
function entries(logger) {
  logger.title('Entries on raw doubles, from JavaScript');

  const p = program(`
    (define (dot-from a b i)
      (if (= i (vector-length a))
          0.
          (+ (* (vector-ref a i) (vector-ref b i)) (dot-from a b (+ i 1)))))
    (define (root a b c)
      (if (zero? a)
          (/ (- c) b)
          (let ((disc (- (* b b) (* 4. a c))))
            (if (negative? disc)
                #f
                (let ((d (sqrt disc)) (two-a (* 2. a)))
                  (min (/ (- d b) two-a) (/ (- (- b) d) two-a)))))))
    (define (choose v x) (if (> x .5) (vector-ref v 0) (vector-ref v 1)))
    (define (more v x) (+ 1.5 (choose v x)))
    (define (add a b) (+ a b))
    (define (fill! v i x)
      (if (< i (vector-length v)) (begin (vector-set! v i x) (fill! v (+ i 1) x)) x))
    (define (filled v x) (* 2. (fill! v 0 x)))
    (define scratch (vector 0. 0.))
    (define inexact-a (vector 1.5 2.5))
    (define inexact-b (vector 2. 2.))
    (define exact-a (vector 1 2))
    (define long (make-vector 100000 1.5))`);
  const at = (name) => p.env.lookup(name);

  assert(logger, 'each procedure on inexact reals has its keyed entry, named for its arity',
    ['dot-from', 'root', 'choose', 'more'].map((name) => typeof at(name)[`$raw${at(name).length}`]),
    ['function', 'function', 'function', 'function']);
  assert(logger, 'and one on exact integers alone has none', at('add').$raw2, undefined);
  assert(logger, 'nor one that writes a vector', at('fill!').$raw3, undefined);

  const dotFrom = at('dot-from').$raw3;
  assert(logger, 'given Scheme values, it answers a raw double',
    dotFrom(0, at('inexact-a'), at('inexact-b'), 0, 1000), 8);
  assert(logger, 'an exact element where it wanted an inexact one fails it',
    thrown(() => dotFrom(0, at('exact-a'), at('exact-a'), 0, 1000)) === rawFail, true);
  assert(logger, 'and too little room for a call',
    thrown(() => dotFrom(0, at('inexact-a'), at('inexact-b'), 0, 5)) === rawRoom, true);

  assert(logger, 'a call of a procedure with none fails it as a callee with no entry',
    thrown(() => at('filled').$raw2(0, at('scratch'), 1.5, 1000)) === rawAbsent, true);
  assert(logger, 'and its caller runs compiled instead', p.run('(filled scratch 1.5)'), '3.0');

  const root = at('root').$raw3;
  assert(logger, 'arguments the mask marks are raw doubles, integral or not',
    root(0b111, 1, 2, -3, 1000), -3);
  assert(logger, 'unmarked, an integral number is an exact integer, which fails it',
    thrown(() => root(0, 1, 2, -3, 1000)) === rawFail, true);

  // Counts the calls of `choose`'s keyed entry, in place of the closure's own.
  const own = at('choose').$raw2;
  let calls = 0;
  at('choose').$raw2 = (...args) => {
    calls += 1;
    return own(...args);
  };
  assert(logger, "another procedure's entry calls it through the closure the program holds, under the interpreter",
    [p.run('(more inexact-a .7)'), calls], ['3.0', 1]);
  assert(logger, 'and with none beneath',
    [p.ahead('more', [at('inexact-a'), 0.7]), calls], ['3.0', 2]);
  at('choose').$raw2 = undefined;
  assert(logger, 'with no keyed entry there, the caller runs compiled instead',
    [p.run('(more inexact-a .2)'), calls], ['4.0', 2]);
  at('choose').$raw2 = own;

  runInterpreted(at('choose'));
  assert(logger, 'a closure run interpreted again has none', at('choose').$raw2, undefined);
  assert(logger, 'and its callers answer as before', p.run('(more inexact-a .7)'), '3.0');

  assert(logger, 'a recursion deeper than the room, with no interpreter beneath',
    p.ahead('dot-from', [at('long'), at('long'), 0]), '225000.0');
}
