/**
 * @fileoverview The room compiled frames are given on the JavaScript stack,
 * measured on the engine that runs them: what the engine's stack holds, in
 * the slots the emitter sizes frames in (`stackCapacity` in
 * `src/core/interpreter/stack_capacity.js`), and three quarters of it, never
 * more than `STACK_BUDGET` (`stackBudget` in `unwind.js`). That compiled code then runs on a stack smaller than
 * V8's default is `tests/functional/small_stack_tests.js`, Node-only.
 */

import { STACK_BUDGET, compiledStack, stackBudget } from '../../src/core/interpreter/unwind.js';
import { stackCapacity } from '../../src/core/interpreter/stack_capacity.js';
import { assert } from '../harness/helpers.js';

/**
 * Runs the tests of the stack budget.
 * @param {Object} logger - Test logger.
 */
export function runStackBudgetTests(logger) {
  logger.title('The compiled stack budget, measured');

  const limit = compiledStack.limit;
  assert(logger, 'the budget is a whole number of slots, more than none and at most STACK_BUDGET',
    [Number.isInteger(limit), limit > 0, limit <= STACK_BUDGET], [true, true, true]);

  // Asked to show no more than a thousand slots fit, the measure stops as
  // soon as it has, within one frame of the larger shape, eighteen slots.
  const shown = stackCapacity(1000);
  assert(logger, 'the measure stops once it has shown enough', [shown >= 1000, shown < 1018], [true, true]);

  // Unbounded, it measures the whole stack above it: finite, since every
  // engine stops a recursion that goes on. (Not compared with the budget,
  // measured as the module loaded on a shallower stack than a test runs on.)
  const whole = stackCapacity(Infinity);
  assert(logger, 'the whole stack holds a finite number of slots', Number.isFinite(whole) && whole > 0, true);

  const again = stackBudget();
  assert(logger, 'measured again, the budget is a whole number of slots, at most STACK_BUDGET',
    [Number.isInteger(again), again > 0, again <= STACK_BUDGET], [true, true, true]);
}
