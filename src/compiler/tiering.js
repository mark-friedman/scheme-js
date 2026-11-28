/**
 * @fileoverview Compiling a program's own code as it runs: attaching the tier
 * to a program's interpreter.
 *
 * The tier is Scheme, in `tier.scm`: which procedures to compile, when, and
 * what to do with the compiled ones. Its record, which the interpreter holds
 * as `interpreter.tier`, carries a Scheme procedure for each thing the
 * interpreter tells or asks it -- a closure bound to a top-level name, a
 * waiting closure's calls run out, a top-level form to run -- and the
 * interpreter calls them itself. What is here only makes the record and hands
 * it to the interpreter.
 */

import { compilerExports } from './lowering.js';
import { callSchemeProcedure } from '../core/interpreter/values.js';
import { systemOpenToDebugger } from '../core/interpreter/library_registry.js';

/**
 * Attaches a compiler tier to a program's interpreter, so that the program's
 * own procedures are compiled as it runs. Procedures the program has already
 * bound at top level are taken on as if bound now.
 *
 * @param {Object} interpreter - The interpreter.
 * @param {Object} env - The program's global environment.
 * @param {Object} [options] - Options.
 * @param {function(Array<string>): boolean} [options.isPrebuilt] - Whether a
 *   library has a prebuilt table installed over it as it loads, so that its
 *   procedures are not the tier's. None has, by default.
 * @param {boolean} [options.eager=false] - Compile every procedure as it is
 *   bound, for a debugger that steps only into compiled code, as DevTools
 *   does (`setEagerCompiling`).
 * @param {boolean} [options.declineCaptures=false] - Decline procedures that
 *   capture a continuation, or reach one that does, as the tier once did.
 * @returns {Object|null} The tier's record, whose `outcomes` is a `Map` from
 *   each name the tier tried to `'compiled'` or why not, and whose
 *   `expressions` counts the top-level forms it compiled; or null if code
 *   cannot be generated here -- a Content-Security-Policy forbids `new
 *   Function` -- or the compiler could not start, and the program runs
 *   interpreted, which is a tier and not a failure.
 */
export function attachTier(interpreter, env, options = {}) {
  const compiler = compilerExports();
  if (compiler === null) return null;
  // With the system's own Scheme open to the program's debugger, the
  // interpreter applies the tier's hooks in the program's run, where the
  // debugger can pause the compiler's code beneath them (src/compiler/lowering.js).
  const tier = callSchemeProcedure(compiler.get('make-tier'),
    [interpreter, env, options.isPrebuilt ?? (() => false), options.declineCaptures === true, new Map(),
      options.eager === true, systemOpenToDebugger()]);
  if (tier === false) return null;
  interpreter.tier = tier;
  return tier;
}

/**
 * Has a program's tier compile every procedure as it is bound, or go back to
 * compiling one only once it is called again: while the program is debugged
 * in DevTools, which steps only into compiled code, a procedure's first call
 * would otherwise be passed over. Turned on, the procedures the program has
 * bound at top level are compiled at once, and one waiting elsewhere at its
 * next call, which runs compiled (`tier-compile-eagerly!` in `tier.scm`).
 * @param {Object} interpreter - The interpreter.
 * @param {boolean} eager - Whether to compile every procedure as it is bound.
 * @returns {boolean} Whether a tier was attached to set.
 */
export function setEagerCompiling(interpreter, eager) {
  if (!interpreter.tier) return false;
  callSchemeProcedure(compilerExports().get('tier-compile-eagerly!'), [interpreter.tier, eager === true]);
  return true;
}

/**
 * Stops compiling a program's code. What is compiled stays compiled.
 * @param {Object} interpreter - The interpreter.
 */
export function detachTier(interpreter) {
  interpreter.tier = null;
}
