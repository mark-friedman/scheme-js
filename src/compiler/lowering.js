/**
 * @fileoverview Running the compiler's Scheme.
 *
 * The compiler is Scheme: lowering in `ir.scm`, code generation in `emit.scm`
 * and the files beside it, what to compile and why not in `driver.scm` and
 * `safety.scm`, and when, for a program's own code, in `tier.scm`. This module
 * is the door into all of it: it starts the Scheme interpreter the compiler
 * runs in and hands out its entry points (`compilerExports`), which
 * `index.js`, `tiering.js` and the tests call as JavaScript calls any Scheme
 * procedure -- with `callSchemeProcedure`, holding Scheme values, or by a
 * procedure's plain call. It calls none of them itself, beyond what starting
 * the compiler needs.
 *
 * ## Why the pass is Scheme
 *
 * Because the compiler is meant to be. A Scheme compiler good enough to compile
 * a Scheme compiler is the goal, and it cannot be argued from priors -- it has
 * to be run. Written in JavaScript, the lowering was fast and told us nothing
 * about the language it compiles; written in Scheme it is the compiler's own
 * first customer, and every cost it pays is a cost a real program pays.
 *
 * It pays about 16x against the JavaScript it replaced, measured over 952
 * lambdas from the canonical benchmarks and the standard library. For the
 * standard library that cost is off the path a user waits on, since it is
 * lowered at build time. For a program it is not: the tier compiles the
 * program's procedures as it runs, each once, at a few milliseconds each, and a
 * short program can spend most of its run doing it -- the canonical `scheme`
 * benchmark, run with the tier attached, nine tenths of it, compiling 93
 * procedures. Starting the compiler is on that path too: the tier's decisions
 * are Scheme, so a program with the tier attached starts it on attaching,
 * about 130 ms, most of it analyzing and running the source of the compiler
 * and of the libraries it imports, which its prebuilt tables then replace.
 *
 * ## The compiler is a library
 *
 * Its Scheme is the library `(scheme-js compiler)`, in `compiler.sld`, which
 * imports what it is written with -- `(scheme base)`, SRFI 1, SRFI 151,
 * SRFI 152 --
 * includes its files in order, and exports the entry points this module calls.
 * Which files make up the compiler, and in what order, is therefore said once,
 * in Scheme, where the build step that compiles them reads it too.
 *
 * ## The bootstrap, and why it terminates
 *
 * Lowering is what the compiler uses to produce code, so a compiler written in
 * the language it compiles has to start somewhere. It starts in the
 * interpreter, which can load the library from source with no compiler at all.
 * That is slow -- around 300x the JavaScript figure -- so it is not where it
 * stays:
 *
 *   1. The interpreter loads the library. The compiler now works, slowly.
 *   2. With it, the build compiles every library the bundle ships into
 *      `src/packaging/compiled_libraries.js`.
 *   3. With those, the build compiles the compiler's library into
 *      `src/packaging/compiled_compiler.js`. The compiler has compiled itself.
 *
 * Both tables are installed as their libraries load, and only after each
 * library's source has been interpreted, so a stale or missing build costs
 * speed and never correctness: `installLibraryTable` checks a fingerprint of
 * each library's sources and installs nothing from a table that has moved on.
 *
 * Step 2 is not an optimization of step 3. Lowering calls `memq` and `assq` on
 * every scope lookup and every global it records, and those are themselves
 * Scheme; with the library interpreted, compiling the compiler is worth 1.5x,
 * and with it compiled, 20x. The order matters more than either step.
 *
 * ## Libraries of its own, and the process's
 *
 * The compiler loads its library into a registry of its own and an
 * interpreter of its own, built once. Its library is its registry's own,
 * restored from the compiler's table: what it holds -- the failures it has
 * warned of, its weak tables, whether it generates for a build -- is the
 * tier's, and a program or a build step importing the library has another.
 *
 * The shipped libraries it imports -- `(scheme base)`, SRFI 1, 151 and 152 --
 * are the process's (`process-library` in src/core/scheme/library_system.scm):
 * the instances the program's registry and the library system's seed have,
 * so that each of their procedures has one closure, which V8 specializes its
 * optimized code to, rather than one for each registry. A program's
 * redefinition of one of their names is a binding of the program's own,
 * which the libraries never read; a library a program loads from other text,
 * or that a build step loads to compile, is that registry's own.
 */

import { createInterpreter } from '../core/interpreter/index.js';
import { analyze } from '../core/interpreter/expand.js';
import { loadLibrarySync } from '../core/interpreter/library_loader.js';
import { withPrivateLibraries, getLibraryEnv, systemOpenToDebugger } from '../core/interpreter/library_registry.js';
import { BUNDLED_SOURCES } from '../packaging/bundled_libraries.js';
import { COMPILER_SOURCES } from '../packaging/compiler_sources.js';
import prebuiltLibraries from '../packaging/compiled_libraries.js';
import prebuiltCompiler from '../packaging/compiled_compiler.js';
import { installLibraryTable, libraryRestorer } from './prebuilt.js';
import { registerCompilerHost } from './host.js';
import { setReentryPolicy } from '../core/interpreter/unwind.js';
import { setLateTwinMaker } from './runtime.js';
import { callSchemeProcedure } from '../core/interpreter/values.js';

/**
 * The compiler's library.
 * @type {string[]}
 */
export const COMPILER_LIBRARY = ['scheme-js', 'compiler'];

/**
 * The source of a file the compiler's libraries are made of: one of its own,
 * or one of a library the bundle ships.
 * @param {string} file - A file name, such as `ir.scm` or `1.sld`.
 * @returns {string|undefined} Its source, if there is such a file.
 */
export function compilerSourceOf(file) {
  return COMPILER_SOURCES[file] ?? BUNDLED_SOURCES[file];
}

/**
 * Finds a library's file, or a file a library includes, by the last part of
 * its name, as every resolver here does.
 * @param {string[]} name - A library name, or an include's path.
 * @returns {string} Its source.
 * @throws {Error} If there is no such file.
 */
function resolve(name) {
  const last = name[name.length - 1];
  const source = compilerSourceOf(`${last}.sld`) ?? compilerSourceOf(last);
  if (source === undefined) throw new Error(`the compiler cannot find ${name.join('/')}`);
  return source;
}

/**
 * The compiler, bootstrapped on first use, or null if it could not be.
 * @type {{interpreter: Object, env: Object, exports: Map<string, Function>}|null}
 */
let pass = null;

/**
 * Why the bootstrap failed, if it did.
 *
 * A compiler that cannot start is not an error the caller should have to
 * handle: every entry point here already reports "this could not be lowered"
 * and leaves the definition to the interpreter, which is a tier and not a
 * fallback. So a failed bootstrap declines everything, once, with a reason that
 * says what happened.
 *
 * @type {string|null}
 */
let bootstrapFailure = null;

/**
 * Loads the compiler's library, and finds its entry points.
 *
 * Each library is restored from its prebuilt table as it loads, without its
 * source running: its procedures bound from their compiled code, and its other
 * forms -- the macros the expander needs, record types, values -- run in their
 * places. A table that no longer matches its sources leaves its library to
 * load from source, and then makes the closures the source made run compiled,
 * defining nothing -- which is what lets the fingerprint check fail towards
 * leaving a procedure alone.
 *
 * @returns {Object} The interpreter, the library's environment, and what is
 *   read from its exports up front.
 */
function bootstrap() {
  return withCompilerLibrary((scheme) => scheme);
}

/**
 * Loads a compiler of its own, as `bootstrap` loads the one this module hands
 * out, and calls `fn` with it while its libraries are current: their scopes
 * are known to the expander only then, so a form expanded in the compiler's
 * environment afterwards finds none of the compiler library's keywords. For
 * the compiler's Scheme tests, which run in its environment.
 *
 * With the system open to the program's debugger (`openSystemToDebugger`),
 * the compiler's library, and those it imports, load from their source, as
 * the registry's own, their tables installed over the closures they made;
 * the registry's closures run compiled are switched by the program's
 * debugger; and the compiler's interpreter joins the run in progress, as the
 * library system's seed's does, so that a closure of the compiler the
 * debugger runs as itself runs in the program's run, where it can pause.
 * The tier then has its hooks applied by the program's interpreter
 * (`attachTier`), which puts the compiler's calls in that run.
 * @param {function({interpreter: Object, env: Object, exports: Map<string, Function>}): *} fn -
 *   What to run.
 * @returns {*} What `fn` returned.
 */
export function withCompilerLibrary(fn) {
  const tables = { ...prebuiltLibraries, ...prebuiltCompiler };
  const open = systemOpenToDebugger();
  return withPrivateLibraries({
    resolver: resolve,
    hook: (name, env) => installLibraryTable(tables, name, env, compilerSourceOf),
    restorer: open ? null : libraryRestorer(tables),
    share: true,
    debuggable: open
  }, () => {
    const { interpreter, env } = createInterpreter();
    interpreter.joinsRunInProgress = open;
    registerCompilerHost(env);
    const exports = loadLibrarySync(COMPILER_LIBRARY, analyze, interpreter, env);
    return fn({ interpreter, env: getLibraryEnv(COMPILER_LIBRARY), exports });
  });
}

/**
 * Starts the compiler, and hands the runtime what it asks the compiler's
 * Scheme about as a program runs: whether a procedure whose saved frames are
 * being resumed is re-entered often enough to switch back (`note-resume` in
 * `tier.scm`), and the resumable form of a procedure the compiler made
 * without one, the first time one of its frames is resumed (`make-late-twin`
 * in `driver.scm`). Until the compiler has started nothing is switched back,
 * which only a program running prebuilt library code with its own code
 * interpreted can see; and nothing has been made without its resumable form.
 * @returns {Object} What `bootstrap` returns.
 */
function start() {
  const scheme = bootstrap();
  setReentryPolicy(scheme.exports.get('note-resume'),
    Number(callSchemeProcedure(scheme.exports.get('first-resume-to-ask'), [])));
  setLateTwinMaker(scheme.exports.get('make-late-twin'));
  return scheme;
}

/**
 * The compiler, bootstrapping it if this is the first call.
 * @returns {Object|null} What `bootstrap` returns, or null if it could not be
 *   built.
 */
function lowering() {
  if (pass !== null || bootstrapFailure !== null) return pass;
  try {
    pass = start();
  } catch (e) {
    bootstrapFailure = e.message ?? String(e);
  }
  return pass;
}

/**
 * Starts the compiler if it has not started, and says why it could not.
 *
 * Every entry point declines rather than throws when the compiler cannot
 * start, which is right for a program -- it runs interpreted -- and wrong for
 * a build step, which would otherwise write tables with nothing in them and
 * report success.
 *
 * @returns {string|null} Why the compiler could not start, or null if it did.
 */
export function compilerStartFailure() {
  lowering();
  return bootstrapFailure;
}

/**
 * The interpreter the compiler's Scheme runs in, and its library's own
 * environment, for tests that exercise its internal procedures directly.
 * @returns {{interpreter: Object, env: Object}} The pair.
 * @throws {Error} If the compiler could not start.
 */
export function compilerEnvironment() {
  const scheme = lowering();
  if (scheme === null) throw new Error(`the Scheme compiler could not start: ${bootstrapFailure}`);
  return { interpreter: scheme.interpreter, env: scheme.env };
}

/**
 * The compiler's entry points, starting the compiler if it has not started:
 * the procedures `compiler.sld` exports, by name.
 * @returns {Map<string, Function>|null} The entry points; null if the compiler
 *   could not start, which `compilerStartFailure` says why.
 */
export function compilerExports() {
  const scheme = lowering();
  return scheme === null ? null : scheme.exports;
}
