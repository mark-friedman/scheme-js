/**
 * @fileoverview A procedure compiled code makes nested in another, as
 * JavaScript sees it.
 *
 * Such a procedure is its fast form alone, marked with its lambda
 * (`CompiledLambda` in src/core/interpreter/values.js), a function taking and
 * returning Scheme values; what faces JavaScript for it is made the first time
 * it crosses into JavaScript and kept (`facingFunction`). These pin what
 * JavaScript holding one can do: call it through `callSchemeProcedure`, which
 * takes Scheme's own representations, as it is handed one; convert it with
 * `schemeToJs`, and call what it gets as any JavaScript function, getting the
 * same function every time; and hand that back to Scheme, which takes it for
 * the procedure.
 */

import { assert } from '../harness/helpers.js';
import { createInterpreter } from '../../src/core/interpreter/index.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { writeString } from '../../src/core/primitives/io/printer.js';
import {
  runCompiled, callSchemeProcedure, compiledLambdaOf, argumentsFittedTo, SCHEME_RAW_CALL
} from '../../src/core/interpreter/values.js';
import { schemeToJs, schemeToJsDeep, jsToScheme } from '../../src/core/interpreter/js_interop.js';
import { tryCompileClosure } from '../../src/compiler/index.js';

/**
 * Runs the tests.
 * @param {Object} logger - The test logger.
 */
export async function runNestedProcedureTests(logger) {
  logger.title('A procedure compiled code makes nested in another, as JavaScript sees it');
  const { interpreter, env } = createInterpreter();
  const run = (text) => {
    let value;
    for (const form of parse(text)) value = interpreter.run(analyze(form), env, [], undefined, { jsAutoConvert: 'raw' });
    return value;
  };

  run('(define (adder n) (lambda (x) (+ x n)))');
  run('(define (lister) (lambda args args))');
  run('(define (namer) (define (helper x) x) helper)');
  const interpretedText = writeString(run('(adder 2)'));
  for (const name of ['adder', 'lister', 'namer']) {
    const outcome = tryCompileClosure(env.lookup(name), name);
    assert(logger, `setup: ${name} compiles`, outcome.compiled, true);
    runCompiled(env.lookup(name), outcome.procedure);
  }
  const add2 = run('(adder 2)');
  const gather = run('(lister)');

  assert(logger, 'it is its fast form, marked with its lambda, its own raw entry as a primitive is, and nothing more',
    [compiledLambdaOf(add2) !== undefined, add2[SCHEME_RAW_CALL] === add2, add2.$compiled], [true, true, undefined]);
  assert(logger, 'every closure of it carries the one lambda',
    compiledLambdaOf(run('(adder 3)')) === compiledLambdaOf(add2), true);
  assert(logger, 'callSchemeProcedure calls it with Scheme values', callSchemeProcedure(add2, [3]), 5);

  const facing = schemeToJs(add2);
  assert(logger, 'converted for JavaScript, it is a function over it, its raw entry',
    [typeof facing, facing !== add2, facing[SCHEME_RAW_CALL] === add2, facing.$compiled], ['function', true, true, true]);
  assert(logger, 'which JavaScript calls as its own, its arguments fitted', facing(3, 'ignored'), 5);
  assert(logger, 'and the same function each time, converted deeply too',
    [schemeToJs(add2) === facing, schemeToJsDeep(add2) === facing], [true, true]);
  assert(logger, 'handed back to Scheme, it is the procedure', jsToScheme(facing) === add2, true);
  assert(logger, 'and shows itself as a compiled procedure', String(facing), '#<compiled-procedure>');
  assert(logger, 'a rest parameter takes what JavaScript gives beyond the others',
    writeString(callSchemeProcedure(jsToScheme(schemeToJs(gather)), [1, 2, 3])), '(1 2 3)');
  assert(logger, 'arguments are fitted to it as to any procedure',
    [argumentsFittedTo(add2, [1, 2, 3]), argumentsFittedTo(gather, [1, 2, 3])], [[1], [1, 2, 3]]);
  assert(logger, 'it prints as the closure it was compiled from did', writeString(add2), interpretedText);
  assert(logger, 'by its name, where it has one', writeString(run('(namer)')), '#<procedure helper>');
}
