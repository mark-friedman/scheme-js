/**
 * Harness for the canonical R7RS benchmark suite: runs one program under this
 * branch's implementation, in one of its configurations.
 *
 * ## Why these programs
 *
 * The eight microbenchmarks in `benchmarks/programs/` were written for this
 * project, against this implementation, and the optimizations were then chosen
 * by measuring against them -- so suite and optimizations ended up fitted to
 * each other. These programs were not.
 * They come from the Gabriel and Gambit benchmark lineage by way of Larceny and
 * `ecraven/r7rs-benchmarks`, they predate this project by decades, and published
 * results exist for more than twenty other Scheme implementations. That makes
 * them useful in two ways a home-grown suite cannot be: as a workload nobody
 * here chose, and as a check that our *harness* agrees with everyone else's.
 *
 * ## The protocol
 *
 * The protocol itself -- assembling a run, its input, its result line, the
 * repetition count -- is in `r7rs_protocol.js`, apart from any interpreter, and
 * re-exported here. It is reproduced rather than replaced, because the value of
 * these programs lies in being the same programs. Two accommodations are made,
 * both recorded in `benchmarks/r7rs/README.md`:
 *
 *  - The `(import ...)` form is removed. Benchmarks are run against an
 *    interpreter bootstrapped exactly as the rest of `benchmarks/` bootstraps
 *    one, so that benchmark startup does not depend on the library loader.
 *  - `read` is rebound so that a call with no argument draws from the input
 *    text through a string port instead of from standard input, which has no
 *    meaning in a browser. A call *with* a port must still read from that port:
 *    `dynamic`, `read0`, `read1` and `sum1` open their own data files, and a
 *    shim that ignored the argument made all four return wrong answers rather
 *    than fail.
 *
 * ## Configurations
 *
 * `runR7rsBenchmark` takes a `mode`, which says what of the system is compiled:
 *
 *  - `interp-pure`: nothing. The shipped tables are emptied before anything is
 *    loaded, so the library system's own seed -- reader, expander, library
 *    system, `(scheme core)` -- is read and run interpreted, as are the
 *    libraries the program imports and the program. Only in a process of its
 *    own (`r7rs_worker.js`): the tables stay empty for the rest of it.
 *  - `interp`: the system as shipped -- every library restored compiled from its
 *    table -- and the program interpreted: `node repl.js --no-compile`.
 *  - `tier`: as shipped, with the compiler tier attached, as `node repl.js`
 *    runs a program: it compiles the program's procedures as it runs, and the
 *    time it takes is in the time measured.
 *  - `upfront`: as shipped, with every definition of the program compiled as it
 *    is defined, before the timed loop starts -- what compiled code runs at,
 *    with nothing of compiling in the time. No user's program is run so.
 *  - `interp-libsrc`: the libraries a program imports interpreted from their
 *    source, the seed compiled, the program interpreted -- what this harness
 *    called the interpreter until the modes above were added.
 *
 * `useCompiler`, the older option, chooses `upfront` or `interp-libsrc`.
 *
 * ## Timing
 *
 * Timing is taken **inside** the Scheme program by `run-r7rs-benchmark`, using
 * R7RS `current-jiffy`, for every implementation including this one. Timing our
 * own runs from JavaScript would be more precise, but it would measure a
 * different region than the Gambit and Racket runs measure, and asymmetric
 * measurement has already produced three wrong answers in this project.
 * The cost is that this implementation's `jiffies-per-second` is 1000, so a run
 * must last well beyond a millisecond for the figure to mean anything --
 * `checkResolution` exists to say when it does not.
 */

import { isPrebuilt, withBenchmarkInterpreter } from './harness.js';
import {
  R7RS_DIR, assembleAhead, parseCsvLine
} from './r7rs_protocol.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { DefineNode, LambdaNode } from '../../src/core/interpreter/ast_nodes.js';
import { tryCompileClosure, tryCompileExpression, runCompiledThunk } from '../../src/compiler/index.js';
import { recordCompiledOver } from '../../src/core/interpreter/library_registry.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { seedLibrarySystem, systemLibrary } from '../../src/core/interpreter/library_seed.js';
import { callSchemeProcedure, runCompiled, SCHEME_PRIMITIVE } from '../../src/core/interpreter/values.js';
import { attachTier } from '../../src/compiler/tiering.js';
import { globalContext } from '../../src/core/interpreter/context.js';
import { unsafeDefinitions } from '../../src/compiler/index.js';
import prebuiltLibraries from '../../src/packaging/compiled_libraries.js';
import { describeCompilerFailures, takeCompilerFailures } from '../../tests/harness/compiler_failures.js';

export {
  R7RS_DIR, schemeStringLiteral, buildPrelude, programSource, importsOf, withoutImports, readProgram,
  suiteFile, buildInput, assemble, assembleParts, assembleProgram, assembleAhead, assembleEmbedded,
  assembleUpstream, parseCsvLine, calibrateCount, calibrate, checkResolution, workingDirectory
} from './r7rs_protocol.js';

/** The configurations `runR7rsBenchmark` runs a program in. @type {string[]} */
export const MODES = ['interp-pure', 'interp', 'tier', 'upfront', 'interp-libsrc'];

/** How every form is run: results stay Scheme values. */
const RAW = { jsAutoConvert: 'raw' };

/**
 * Runs one benchmark under this implementation.
 *
 * A fresh interpreter is built per run so that global state from one program
 * cannot reach another, matching `runBenchmark` in `harness.js`.
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {Object} [options] - Options.
 * @param {string} [options.dir] - Suite directory.
 * @param {string} [options.mode] - One of `MODES`; see the module comment.
 * @param {boolean} [options.useCompiler] - Without `mode`: `upfront` if true,
 *   `interp-libsrc` otherwise.
 * @param {boolean} [options.declineCaptures] - In `upfront`, decline the
 *   definitions that capture a continuation, or reach one that does, as the
 *   tier once did.
 * @returns {{seconds: (number|null), label: string, incorrect: boolean,
 *   error: (string|null), compiled: number, definitions: number,
 *   output: string, compilingMs: (number|undefined), checks: (Object|undefined)}}
 *   The run's outcome, with how many of the program's definitions were
 *   compiled -- a speedup on a program where nothing compiled would mean the
 *   harness was measuring the wrong thing -- and, for the configurations that
 *   run a program as a user's is run, the time the tier spent compiling and
 *   what was found compiled, which says the configuration is the one named.
 */
export function runR7rsBenchmark(name, params, count, options = {}) {
  const { dir = R7RS_DIR, declineCaptures = false } = options;
  const mode = options.mode ?? (options.useCompiler ? 'upfront' : 'interp-libsrc');
  if (!MODES.includes(mode)) throw new Error(`no mode ${mode}: one of ${MODES.join(', ')}`);
  if (mode === 'upfront' || mode === 'interp-libsrc') {
    return runAsDefinitions(name, params, count, mode === 'upfront', declineCaptures, dir);
  }
  return runAsProgram(name, params, count, mode, dir);
}

/**
 * Empties the shipped tables, so that nothing loaded after is restored
 * compiled: the library system's seed is then read by the pinned seed's
 * interpreted reader and expander, and runs interpreted, and every library
 * after it is read from its source.
 */
function withoutPrebuiltTables() {
  for (const key of Object.keys(prebuiltLibraries)) delete prebuiltLibraries[key];
}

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
 * Runs one benchmark as a user's program is run -- `interp-pure`, `interp` or
 * `tier` -- and checks that what ran compiled is what the mode says.
 *
 * The program is run as a user's is, closed: its import declarations first,
 * and what the harness gives it -- its input, the `read` that takes from it --
 * defined inside it, after them, as for a build ahead of time
 * (`assembleAhead`). Since task 114 a program with import declarations
 * compiles differently from one without (`fixed-primitives` in
 * src/compiler/driver.scm), and it is these a user runs. It is run form by
 * form through `runProgramForm`, as the CLI runs a program, so that the
 * tier, when it is attached, sees each form.
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {string} mode - `interp-pure`, `interp` or `tier`.
 * @param {string} dir - Suite directory.
 * @returns {Object} As `runR7rsBenchmark` returns.
 */
function runAsProgram(name, params, count, mode, dir) {
  if (mode === 'interp-pure') withoutPrebuiltTables();
  const body = assembleAhead(name, params, count, 'scheme-js-4', dir);
  const chunks = [];
  const realLog = console.log;
  console.log = (...args) => chunks.push(args.join(' '));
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
  } finally {
    console.log = realLog;
  }
  if (error === null) {
    const wrong = checks.wrong ?? null;
    const failures = mode === 'tier' ? takeCompilerFailures() : [];
    error = wrong ?? (failures.length > 0 ? `the compiler failed on ${describeCompilerFailures(failures)}` : null);
  }
  const output = chunks.join('\n');
  return {
    ...parseCsvLine(output), error, compiled, definitions, output,
    compilingMs: mode === 'tier' ? spent.ms : 0, checks
  };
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

/**
 * Runs one benchmark as `interp-libsrc` or `upfront`: each of the program's
 * forms analyzed and run by the harness, and under `upfront` each definition
 * compiled as it appears.
 *
 * Definitions are compiled **as they appear** rather than in a sweep
 * beforehand. Sweeping first made an earlier version of the macro benchmark
 * report the tier as *slower* than the interpreter: a sweep can only see the
 * definitions that already exist, and a program's own hot procedures are
 * defined while it loads.
 *
 * Which definitions are *safe* to compile is a separate question and is decided
 * over the whole program up front, because it depends on the call graph rather
 * than on any one definition's text.
 *
 * @param {string} name - Program name.
 * @param {string|null} params - Replacement parameters, or null for canonical.
 * @param {number} count - Repetitions.
 * @param {boolean} useCompiler - `upfront` rather than `interp-libsrc`.
 * @param {boolean} declineCaptures - Decline definitions that capture.
 * @param {string} dir - Suite directory.
 * @returns {Object} As `runR7rsBenchmark` returns.
 */
function runAsDefinitions(name, params, count, useCompiler, declineCaptures, dir) {
  // Closed, as `runAsProgram` runs it.
  const body = assembleAhead(name, params, count, 'scheme-js-4', dir);

  const chunks = [];
  const realLog = console.log;
  console.log = (...args) => chunks.push(args.join(' '));

  let compiled = 0;
  let definitions = 0;
  try {
    // The standard library is compiled only under `upfront`, so the
    // interpreted baseline stays the interpreter throughout and the ratio
    // reports what the whole tier is worth -- generated code and a compiled
    // library together, since that is how it is shipped.
    withBenchmarkInterpreter({ compileStdlib: useCompiler }, ({ interpreter, env: global }) => {
      // The program's environment, its imports bound; each form analyzed and
      // run under its scope, as `runProgramForm` runs one.
      const run = programEnvironment(parse(body), analyze, interpreter, global);
      const env = run.env;
      const inScope = (thunk) => {
        if (env.libraryScope === undefined) return thunk();
        globalContext.pushDefiningScope(env.libraryScope);
        try {
          return thunk();
        } finally {
          globalContext.popDefiningScope();
        }
      };
      const asts = inScope(() => run.forms.map((form) => analyze(form, env)));

      // Only for `declineCaptures`, the old rule: which definitions a
      // continuation could be captured inside, computed over the whole program
      // before anything runs, because the answer for one procedure depends on
      // what its callees do -- `maze`'s `make-maze` names no control global and
      // is reached, because `dig-maze` escapes through it.
      const unsafe = useCompiler && declineCaptures ? unsafeDefinitions(asts, env) : new Map();

      for (const ast of asts) {
        const procedure = ast instanceof DefineNode && ast.valueExpr instanceof LambdaNode;
        if (ast instanceof DefineNode) definitions++;
        if (useCompiler && procedure) {
          // Defined as the interpreter defines it, then compiled from the
          // closure that made, as the tier compiles a program's procedures: so
          // one whose continuations are re-entered can be switched back to it.
          inScope(() => interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' }));
          if (unsafe.has(ast.name)) continue;
          const closure = env.lookup(ast.name);
          const result = tryCompileClosure(closure, ast.name, { declineCaptures });
          if (result.compiled) {
            runCompiled(closure, result.procedure);
            recordCompiledOver(new Map([[closure, result.procedure]]), env);
            compiled++;
          }
          continue;
        } else if (useCompiler && !procedure) {
          // A top-level expression, or a definition's value, that makes
          // procedures or loops: `nboyer` assigns every procedure it has from
          // inside one top-level `let`.
          const result = tryCompileExpression(ast instanceof DefineNode ? ast.valueExpr : ast, env, { declineCaptures });
          if (result.compiled) {
            const value = inScope(() => runCompiledThunk(interpreter, env, result.procedure));
            if (ast instanceof DefineNode) env.define(ast.name, value);
            continue;
          }
        }
        inScope(() => interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' }));
      }
    });
  } catch (e) {
    console.log = realLog;
    return {
      seconds: null, label: '', incorrect: false, compiled, definitions,
      error: e.message, output: chunks.join('\n')
    };
  } finally {
    console.log = realLog;
  }

  const output = chunks.join('\n');
  // A procedure the compiler failed on ran interpreted, so the program still
  // answers; the run is reported as failing all the same, since what it timed
  // is not what the compiler should have made, and the failure is a bug.
  const failures = useCompiler ? takeCompilerFailures() : [];
  const error = failures.length > 0 ? `the compiler failed on ${describeCompilerFailures(failures)}` : null;
  return { ...parseCsvLine(output), error, compiled, definitions, output };
}
