/**
 * @fileoverview A record type's procedures, made from text for each record
 * type where the host allows code generation, and generic where a strict
 * Content-Security-Policy forbids `new Function`: the two must make, read and
 * write records alike and refuse the same misuses with the same messages.
 */

import { recordPrimitives } from '../../src/core/primitives/record.js';
import { intern } from '../../src/core/interpreter/symbol.js';
import { list } from '../../src/core/interpreter/cons.js';
import { Flonum } from '../../src/core/interpreter/number_representation.js';
import { assert } from '../harness/helpers.js';

/**
 * The message a thunk throws, or null.
 * @param {Function} thunk
 * @returns {string|null}
 */
function thrown(thunk) {
  try {
    thunk();
    return null;
  } catch (e) {
    return e.message;
  }
}

/**
 * Makes a record type and its procedures, and uses them, saying what each use
 * gave.
 * @returns {Object}
 */
function exercise() {
  const sym = (s) => intern(s);
  const rtd = recordPrimitives['make-record-type'](sym('2d-thing'), list(sym('type-test'), sym('class'), sym('n')));
  const make = recordPrimitives['record-constructor'](rtd, list(sym('type-test'), sym('class'), sym('n')), sym('make-thing'));
  const makeReordered = recordPrimitives['record-constructor'](rtd, list(sym('n'), sym('type-test')), sym('make-other'));
  const isThing = recordPrimitives['record-predicate'](rtd);
  const typeTest = recordPrimitives['record-accessor'](rtd, sym('type-test'));
  const cls = recordPrimitives['record-accessor'](rtd, sym('class'));
  const n = recordPrimitives['record-accessor'](rtd, sym('n'));
  const setN = recordPrimitives['record-modifier'](rtd, sym('n'));
  const t = make('a', 'c', new Flonum(2));
  const r = makeReordered(7, 'x');
  setN(r, 8);
  return {
    name: rtd.name,
    fields: Object.keys(t),
    reads: [typeTest(t), cls(t), n(t) instanceof Flonum, isThing(t), isThing(5)],
    reordered: [typeTest(r), cls(r), n(r), Object.keys(r)],
    arity: thrown(() => make('a')),
    reorderedArity: thrown(() => makeReordered(1, 2, 3)),
    accessorError: thrown(() => typeTest(5)),
    modifierError: thrown(() => setN({}, 1)),
    emptyClass: Object.keys(new rtd())
  };
}

/**
 * Runs the tests of records made with and without code generation.
 * @param {Object} logger - Test logger.
 */
export function runRecordCodeTests(logger) {
  logger.title('Running record procedure tests, with and without code generation...');
  const generated = exercise();
  const realFunction = globalThis.Function;
  let generic;
  try {
    globalThis.Function = function () { throw new Error('unsafe-eval is not allowed'); };
    generic = exercise();
  } finally {
    globalThis.Function = realFunction;
  }
  assert(logger, 'a record has its fields in field order', generated.fields, ['type-test', 'class', 'n']);
  assert(logger, 'its fields read back, an inexact integer as inexact', generated.reads, ['a', 'c', true, true, false]);
  assert(logger, 'a constructor of other fields in another order sets every field',
    generated.reordered, ['x', undefined, 8, ['type-test', 'class', 'n']]);
  assert(logger, 'the class is named for the record type', generated.name, '_2d_thing');
  assert(logger, 'made with no arguments, a record has no fields', generated.emptyClass, []);
  assert(logger, 'a constructor given too few arguments says so', /wrong number of arguments/.test(generated.arity), true);
  assert(logger, 'an accessor given another value says so', /type-test accessor/.test(generated.accessorError), true);
  assert(logger, 'a modifier given another value says so', /n modifier/.test(generated.modifierError), true);
  assert(logger, 'where code generation is forbidden, records are made, read and refused alike',
    JSON.stringify(generic), JSON.stringify(generated));

  // Where it is allowed, each procedure is the record type's own, its field's
  // name in its code: the generic one reads it from a variable.
  const rtd = recordPrimitives['make-record-type'](intern('p'), list(intern('x')));
  assert(logger, 'where code generation is allowed, an accessor names its field in its own code',
    recordPrimitives['record-accessor'](rtd, intern('x')).toString().includes('obj["x"]'), true);
  assert(logger, 'and the class sets its fields by name',
    rtd.toString().includes('this["x"] = a0'), true);
}
