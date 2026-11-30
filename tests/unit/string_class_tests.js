/**
 * @fileoverview When a changed string is joined whole again
 * (`SchemeString` in `src/core/primitives/string_class.js`). Scheme sees only
 * a range's characters, which `tests/core/scheme/string_mutation_tests.scm`
 * checks; whether taking it joined the whole string, which decides what it
 * costs, only JavaScript can see.
 */

import { SchemeString, stringSlice } from '../../src/core/primitives/string_class.js';
import { assert } from '../harness/helpers.js';

/**
 * A string of eight characters whose first has been changed.
 * @returns {SchemeString}
 */
function changed() {
  const s = new SchemeString('abcdefgh');
  s.replace(0, 'A');
  return s;
}

/**
 * Runs the tests of ranges of changed strings.
 * @param {Object} logger - Test logger.
 */
export function runStringClassTests(logger) {
  logger.title('A range of a changed string');

  const unchanged = new SchemeString('abcdefgh');
  assert(logger, 'a range of a string never changed', unchanged.slice(2, 5), 'cde');

  // Shorter than half: its characters alone are joined, and the whole string
  // is left to be joined when it is needed.
  const short = changed();
  assert(logger, 'a range shorter than half is read from its characters', short.slice(0, 3), 'Abc');
  assert(logger, 'and the whole string is not joined for it', short.stale, true);

  // Half or more: the whole string is joined and kept, so taking it again
  // costs nothing until the next change.
  const half = changed();
  assert(logger, 'a range of half is read from the whole string', half.slice(4, 8), 'efgh');
  assert(logger, 'which is joined and kept', [half.stale, half.text], [false, 'Abcdefgh']);

  // Kept until the next change, which the next range sees.
  half.replace(7, 'H');
  assert(logger, 'a change after a joining is seen by the next range', [half.slice(6, 8), half.stale],
    ['gH', true]);
  assert(logger, 'and by a range read from the whole string', [half.slice(0, 8), half.stale],
    ['AbcdefgH', false]);

  assert(logger, 'stringSlice reads either kind of string', [stringSlice('abcdefgh', 1, 3), stringSlice(changed(), 0, 2)],
    ['bc', 'Ab']);
}
