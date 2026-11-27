/**
 * @fileoverview The process's libraries: one instance of each shipped library,
 * shared by the program's registry, the compiler's and the library system's
 * seed.
 *
 * A library restored from the shipped libraries' table, from the text the
 * table was built from, is the process's (`process-library` in
 * src/core/scheme/library_system.scm): made once, in the seed's environment,
 * and registered by every registry that shares, so that each of its
 * procedures has one closure, which V8 specializes its optimized code to.
 * What only JavaScript can see is here: which instance each registry holds,
 * the compiler's, the seed's, and a registry made for a while. The library
 * system's rule itself is tested in Scheme
 * (tests/core/scheme/library_system_tests.scm).
 */

import { assert } from '../harness/helpers.js';
import { createInterpreter } from '../../src/core/interpreter/index.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { withPrivateLibraries, getLibraryEnv } from '../../src/core/interpreter/library_registry.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { systemLibrary } from '../../src/core/interpreter/library_seed.js';
import { callSchemeProcedure, SCHEME_PRIMITIVE } from '../../src/core/interpreter/values.js';
import { list, toArray } from '../../src/core/interpreter/cons.js';
import { compilerEnvironment, compilerSourceOf, COMPILER_LIBRARY } from '../../src/compiler/lowering.js';
import { registerCompilerHost } from '../../src/compiler/host.js';
import { SchemeDebugRuntime } from '../../src/debug/scheme_debug_runtime.js';
import { libraryRestorer, installLibraryTable } from '../../src/compiler/prebuilt.js';
import { BUNDLED_SOURCES } from '../../src/packaging/bundled_libraries.js';
import prebuiltLibraries from '../../src/packaging/compiled_libraries.js';
import prebuiltCompiler from '../../src/packaging/compiled_compiler.js';

/**
 * A shipped library's file, or one it includes, by the last part of its name.
 * @param {string[]} name - The library's name, or the file's path.
 * @returns {string}
 */
function shippedSource(name) {
  const last = name[name.length - 1];
  const source = BUNDLED_SOURCES[`${last}.sld`] ?? BUNDLED_SOURCES[last];
  if (source === undefined) throw new Error(`no shipped library ${name.join(' ')}`);
  return source;
}

/**
 * Runs a program in a registry of its own, its libraries restored from the
 * shipped tables as a page restores them, and gives `fn` what it needs to
 * look inside while the registry is current.
 * @param {Object} options - How.
 * @param {boolean} options.share - Whether the registry shares the process's
 *   libraries.
 * @param {function(string[]): string} [options.resolver] - Where its files
 *   come from: the shipped ones by default.
 * @param {Object<string, Object>} [options.tables] - The tables it restores
 *   from: the shipped libraries' by default.
 * @param {function({env: Object, run: function(string): *}): *} fn - What to
 *   run: given the interpreter's global environment, and what runs source as
 *   a program runs, its imports first, each run after the first in the
 *   environment the one before left.
 * @returns {*} What `fn` returned.
 */
function inProgram({ share, resolver = shippedSource, tables = prebuiltLibraries }, fn) {
  return withPrivateLibraries({
    resolver,
    hook: (name, env) => { installLibraryTable(tables, name, env, compilerSourceOf); },
    restorer: libraryRestorer(tables),
    share
  }, () => {
    const { interpreter, env } = createInterpreter();
    registerCompilerHost(env);
    let programEnv = env;
    const run = (source) => {
      const program = programEnvironment(parse(source), analyze, interpreter, programEnv);
      programEnv = program.env;
      let value;
      for (const form of program.forms) value = runProgramForm(form, analyze, interpreter, programEnv, { jsAutoConvert: 'raw' });
      return value;
    };
    return fn({ env, run });
  });
}

/**
 * Runs the tests.
 * @param {Object} logger - The test logger.
 */
export async function runSharedLibrariesTests(logger) {
  logger.title('The process\'s libraries');

  const seedMap = systemLibrary(['scheme', 'core']).get('map');
  const compilerMap = compilerEnvironment().env.lookup('map');

  const first = inProgram({ share: true }, ({ run }) => ({
    map: run('(import (scheme base)) map'),
    srfi1: (run('(import (srfi 1)) fold'), getLibraryEnv(['srfi', '1'])),
    output: run('(import (scheme base)) current-output-port')
  }));
  const second = inProgram({ share: true }, ({ run }) => ({
    map: run('(import (scheme base)) map'),
    srfi1: (run('(import (srfi 1)) fold'), getLibraryEnv(['srfi', '1']))
  }));
  const own = inProgram({ share: false }, ({ run }) => ({
    map: run('(import (scheme base)) map'),
    srfi1: (run('(import (srfi 1)) fold'), getLibraryEnv(['srfi', '1']))
  }));

  assert(logger, 'a program\'s map is the seed\'s, which the library system runs on', first.map === seedMap, true);
  assert(logger, 'and the compiler\'s', first.map === compilerMap, true);
  assert(logger, 'and another program\'s', second.map === first.map, true);
  assert(logger, 'a library the seed has not loaded, SRFI 1, is one instance in two programs',
    second.srfi1 !== null && second.srfi1 === first.srfi1, true);
  assert(logger, 'a program\'s current ports are the system\'s',
    first.output === systemLibrary(['scheme', 'core']).get('current-output-port'), true);
  assert(logger, 'a registry made for a while without sharing has its own',
    [own.map === first.map, own.srfi1 === first.srfi1], [false, false]);

  assert(logger, 'a shared procedure called from JavaScript runs',
    toArray(callSchemeProcedure(first.map, [(x) => x * 2, list(1, 2)])), [2, 4]);

  // A program's own definition is a binding of its own: the library's
  // procedures, and so the compiler's, read the library's.
  const redefined = inProgram({ share: true }, ({ run }) => {
    run('(import (scheme base))');
    run('(define (map f xs) \'mine)');
    return run('(map car \'((1)))');
  });
  assert(logger, 'a program defining map has its own', redefined && redefined.name, 'mine');
  assert(logger, 'and changes neither the compiler\'s',
    compilerEnvironment().env.lookup('map') === compilerMap, true);
  assert(logger, 'nor another program\'s',
    inProgram({ share: true }, ({ run }) => toArray(run('(import (scheme base)) (map car \'((1) (2)))'))), [1, 2]);

  // `(scheme repl)` and `(scheme eval)` choose primitives that answer for the
  // interpreter that made them: shared, they would answer for the seed's.
  const repl = inProgram({ share: true }, ({ env, run }) => {
    const here = run('(import (scheme base) (scheme repl)) (interaction-environment)');
    return { here, env, library: getLibraryEnv(['scheme', 'repl']) };
  });
  const otherRepl = inProgram({ share: true }, ({ run }) => {
    run('(import (scheme repl))');
    return getLibraryEnv(['scheme', 'repl']);
  });
  assert(logger, 'interaction-environment answers for the program\'s interpreter, its global environment',
    repl.here === repl.env, true);
  assert(logger, 'since (scheme repl) is each registry\'s own', repl.library !== null && repl.library !== otherRepl, true);
  assert(logger, 'environment, from (scheme eval), works in a program that shares', inProgram({ share: true },
    ({ run }) => run('(import (scheme base) (scheme eval)) (eval \'(car \'(1 2)) (environment \'(scheme base)))')), 1);

  // A library read from other text than its table's -- edited, the table not
  // rebuilt -- is loaded from that text, the registry's own.
  const edited = inProgram({
    share: true,
    resolver: (name) => (name.join('/') === 'srfi/1' ? `${shippedSource(name)}\n` : shippedSource(name))
  }, ({ run }) => (run('(import (srfi 1)) fold'), getLibraryEnv(['srfi', '1'])));
  assert(logger, 'a library read from other text than its table\'s is the registry\'s own',
    edited !== null && edited !== first.srfi1, true);

  // The compiler's own library is restored from the compiler's table, not
  // the shipped libraries': a program importing it has its own, with its own
  // state, apart from the tier's.
  const compiler = inProgram({ share: true, resolver: (name) => {
    const last = name[name.length - 1];
    return compilerSourceOf(`${last}.sld`) ?? compilerSourceOf(last);
  }, tables: { ...prebuiltLibraries, ...prebuiltCompiler } }, ({ run }) => {
    run('(import (scheme-js compiler))');
    return getLibraryEnv(COMPILER_LIBRARY);
  });
  assert(logger, 'the compiler\'s own library is never the process\'s',
    compiler !== null && compiler !== compilerEnvironment().env, true);

  // JavaScript the program calls, calling a shared procedure by
  // `callSchemeProcedure`, which the system's own calls into its Scheme use
  // and which so runs it on the seed's interpreter: a continuation the
  // program took, invoked from the program's procedure it calls, is passed on
  // to the program's run, which runs the rest of the form once. Taken by the
  // seed's run as its own, the rest ran there, and again in the program's.
  const finished = withPrivateLibraries({
    resolver: shippedSource,
    hook: (name, env) => { installLibraryTable(prebuiltLibraries, name, env, compilerSourceOf); },
    restorer: libraryRestorer(prebuiltLibraries),
    share: true
  }, () => {
    const { interpreter, env } = createInterpreter();
    const source = '(import (scheme base))\n'
      + '(define finished 0)\n'
      + '(begin\n'
      + '  (call/cc (lambda (k) (by-interop vector-map (lambda (x) (k x)) (vector 1 2))))\n'
      + '  (set! finished (+ finished 1)))\n'
      + 'finished';
    const run = programEnvironment(parse(source), analyze, interpreter, env);
    const byInterop = (procedure, ...args) => callSchemeProcedure(procedure, args);
    byInterop[SCHEME_PRIMITIVE] = true;
    run.env.define('by-interop', byInterop);
    let value;
    for (const form of run.forms) value = runProgramForm(form, analyze, interpreter, run.env, { jsAutoConvert: 'raw' });
    return value;
  });
  assert(logger, 'an escape from a procedure a shared one calls, called by callSchemeProcedure, runs the rest of the form once',
    finished, 1);

  // A shared library's procedure that compiled code or JavaScript calls runs
  // on the program's interpreter, as it did when each program made its own
  // (`Interpreter.joinsRunInProgress`), so the program's procedures it calls
  // run where the program's debugger looks. `with-output-to-file`, compiled,
  // calls its thunk inside `param-dynamic-bind`, which names `dynamic-wind`
  // and so is left interpreted, made by the seed's interpreter: run on that
  // interpreter, the thunk ran where no breakpoint fires. A browser has no
  // files, so this is for Node.
  if (typeof process !== 'undefined') {
    const fs = process.getBuiltinModule('node:fs');
    const file = 'shared_libraries_tests.tmp';
    const program = withPrivateLibraries({
      resolver: shippedSource,
      hook: (name, env) => { installLibraryTable(prebuiltLibraries, name, env, compilerSourceOf); },
      restorer: libraryRestorer(prebuiltLibraries),
      share: true
    }, () => {
      const { interpreter, env } = createInterpreter();
      const source = '(import (scheme base) (scheme file))\n'
        + '(define (thunk)\n'
        + '  (write-string "x"))\n'
        + `(define (write-it) (with-output-to-file "${file}" thunk))`;
      const run = programEnvironment(parse(source, { filename: 'thunk.scm' }), analyze, interpreter, env);
      for (const form of run.forms) runProgramForm(form, analyze, interpreter, run.env, { jsAutoConvert: 'raw' });
      return { interpreter, env: run.env, call: analyze(parse('(write-it)')[0], run.env) };
    });
    let paused = null;
    const runtime = new SchemeDebugRuntime({
      onPause: (info) => { paused = paused ?? info; setTimeout(() => runtime.resume(), 2); }
    });
    program.interpreter.setDebugRuntime(runtime);
    runtime.enable();
    const id = runtime.setBreakpoint('thunk.scm', 3);
    try {
      await program.interpreter.runAsync(program.call, program.env, {});
    } finally {
      runtime.removeBreakpoint(id);
      program.interpreter.setDebugRuntime(null);
      if (fs.existsSync(file)) fs.unlinkSync(file);
    }
    assert(logger, 'a breakpoint fires in a program\'s procedure that a shared procedure calls, through one left interpreted',
      paused !== null, true);
  }
}
