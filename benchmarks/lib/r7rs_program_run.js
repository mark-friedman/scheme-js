/**
 * Runs one assembled canonical program as a user's program is run, in the
 * `interp`, `interp-pure` or `tier` configuration (`r7rs_harness.js` says what
 * each is), and checks that what ran compiled is what the configuration says.
 *
 * Nothing here uses Node: the program comes as text, already assembled, and
 * its output goes to `console.log`, which the caller captures. So the same run
 * is made under Node, by `runR7rsBenchmark` in `r7rs_harness.js`, and in the
 * shells of other JavaScript engines, by `r7rs_shell_driver.mjs`, so that a
 * comparison between engines compares one path through the system.
 */

import { isPrebuilt, withBenchmarkInterpreter } from './benchmark_interpreter.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { seedLibrarySystem, systemLibrary } from '../../src/core/interpreter/library_seed.js';
import { callSchemeProcedure, SCHEME_PRIMITIVE } from '../../src/core/interpreter/values.js';
import { attachTier } from '../../src/compiler/tiering.js';
import { describeCompilerFailures, takeCompilerFailures } from '../../tests/harness/compiler_failures.js';

/** How every form is run: results stay Scheme values. */
const RAW = { jsAutoConvert: 'raw' };

/**
 * Wraps one of the tier's procedures so that the time spent in it is counted,
 * as `benchmarks/run_tier.js` counts it. Marked as taking Scheme values, so
 * the evaluator's call converts nothing.
 * @param {Function} hook - The tier's procedure.
 * @param {{ms: number}} spent - Where the time is added.
 * @returns {Function} The wrapper.
 */
function timed(hook, spent) {
  const wrapper = (...hookArgs) => {
    const start = performance.now();
    try {
      return callSchemeProcedure(hook, hookArgs);
    } finally {
      spent.ms += performance.now() - start;
    }
  };
  wrapper[SCHEME_PRIMITIVE] = true;
  return wrapper;
}

/**
 * How many of some values are compiled procedures.
 * @param {Iterable<*>} values - The values.
 * @returns {number}
 */
const compiledAmong = (values) => [...values].filter((v) => v?.$compiled === true).length;

/**
 * Runs an assembled program -- import declarations first, then what the
 * harness gives it, then the program, as `assembleAhead` in
 * `r7rs_protocol.js` makes it -- form by form through `runProgramForm`, as the
 * CLI runs a program, so that the tier, when it is attached, sees each form.
 *
 * The caller captures `console.log` around the call: the program's result line
 * is printed there. For `interp-pure`, the caller empties the shipped tables
 * first, in a process of its own.
 *
 * @param {string} body - The assembled program.
 * @param {string} mode - `interp-pure`, `interp` or `tier`.
 * @returns {{error: (string|null), compiled: number, definitions: number,
 *   compilingMs: number, checks: Object}} What went wrong, if anything; how
 *   many of the program's procedures ran compiled, of how many it defined; the
 *   time the tier spent compiling; and what the configuration checks found.
 */
export function runProgramBody(body, mode) {
  const spent = { ms: 0 };
  let compiled = 0;
  let definitions = 0;
  let checks = {};
  let error = null;
  try {
    withBenchmarkInterpreter({ compileStdlib: mode !== 'interp-pure' }, ({ interpreter, env }) => {
      let tier = null;
      if (mode === 'tier') {
        tier = attachTier(interpreter, env, { isPrebuilt });
        for (const hook of ['bound', 'due', 'form']) tier[hook] = timed(tier[hook], spent);
      }
      const run = programEnvironment(parse(body), analyze, interpreter, env);
      // What the program's environment holds before its forms run: what it
      // imported, taken now, since the program may define a name it imported
      // -- the harness's `read` -- and keep the import under another.
      const earlier = new Set(run.env.bindings.keys());
      const imported = new Set(run.env.bindings.values());
      for (const form of run.forms) runProgramForm(form, analyze, interpreter, run.env, RAW);
      const own = [...run.env.bindings.keys()].filter((key) => !earlier.has(key));
      definitions = own.length;
      // A name the program binds to a library's procedure -- `slatex` has
      // `(define slatex.member-string member)` -- holds the library's
      // procedure, compiled as the library is, not code of the program's.
      const ownValues = own.map((key) => run.env.bindings.get(key)).filter((value) => !imported.has(value));
      compiled = tier === null ? compiledAmong(ownValues)
        : [...tier.outcomes].filter(([key, outcome]) => outcome === 'compiled' && !earlier.has(key)).length;
      checks = configurationChecks(mode, run.env, earlier, compiled);
    });
  } catch (e) {
    error = e.message;
  }
  if (error === null) {
    const wrong = checks.wrong ?? null;
    const failures = mode === 'tier' ? takeCompilerFailures() : [];
    error = wrong ?? (failures.length > 0 ? `the compiler failed on ${describeCompilerFailures(failures)}` : null);
  }
  return { error, compiled, definitions, compilingMs: mode === 'tier' ? spent.ms : 0, checks };
}

/**
 * Checks that a run was the configuration its mode names, by what it found
 * compiled: a run that is not is reported as an error rather than timed, since
 * its time would be put down to the wrong configuration -- a stale table, for
 * one, leaves its library interpreted where `interp` says compiled, and a module
 * that planted the seed before `interp-pure` emptied the tables would leave the
 * seed compiled.
 * @param {string} mode - The mode.
 * @param {Environment} env - The program's environment.
 * @param {Set<*>} earlier - The names bound before the program ran.
 * @param {number} compiled - How many of the procedures the program made ran
 *   compiled.
 * @returns {{wrong: (string|null), libraryCompiled: number, seedCompiled: (number|undefined)}}
 */
function configurationChecks(mode, env, earlier, compiled) {
  const libraryCompiled = compiledAmong([...earlier].map((key) => env.bindings.get(key)));
  if (mode === 'interp-pure') {
    const seed = [
      seedLibrarySystem().get('load-library'),
      systemLibrary(['scheme-js', 'reader']).get('read-source'),
      systemLibrary(['scheme-js', 'expander']).get('expand')
    ];
    const seedCompiled = compiledAmong(seed);
    const wrong = seedCompiled > 0 ? `${seedCompiled} of the seed's procedures ran compiled`
      : libraryCompiled > 0 ? `${libraryCompiled} imported procedures ran compiled`
        : compiled > 0 ? `${compiled} of the program's procedures ran compiled` : null;
    return { wrong, libraryCompiled, seedCompiled };
  }
  const wrong = libraryCompiled === 0 ? 'no imported procedure ran compiled'
    : mode === 'interp' && compiled > 0 ? `${compiled} of the program's procedures ran compiled` : null;
  return { wrong, libraryCompiled };
}
