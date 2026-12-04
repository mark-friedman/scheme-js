/**
 * @fileoverview Compiling a program's own code as it runs (`src/compiler/tiering.js`).
 *
 * The policy under test: a top-level procedure whose body loops or makes
 * procedures is compiled when it is defined, any other on its second call,
 * each over the interpreted closure it replaces, so a debugger can switch it
 * back; a top-level expression is compiled only if it loops. The switch needs
 * no on-stack replacement, because both tiers look a top-level name up at
 * every call, so a recursion that crosses the threshold continues compiled
 * from its next call -- that is tested with a probe that looks at the binding
 * while the recursion is still running.
 */

import { assert } from '../harness/helpers.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { writeString } from '../../src/core/primitives/io/printer.js';
import { settle } from '../../src/compiler/runtime.js';
import { attachTier, detachTier, setEagerCompiling } from '../../src/compiler/tiering.js';
import { SCHEME_PRIMITIVE, isCompiledProcedure, callSchemeProcedure } from '../../src/core/interpreter/values.js';
import { compilerExports } from '../../src/compiler/lowering.js';
import { isCompiledOver, withPrivateLibraries, getLibraryEnv } from '../../src/core/interpreter/library_registry.js';
import { BUNDLED_SOURCES } from '../../src/packaging/bundled_libraries.js';
import { installLibraryTable } from '../../src/compiler/prebuilt.js';
import prebuiltLibraries from '../../src/packaging/compiled_libraries.js';
import { createInterpreter } from '../../src/core/interpreter/index.js';
import { loadLibrarySync, applyImports, programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { SchemeDebugRuntime, pauseProcedure } from '../../src/debug/scheme_debug_runtime.js';
import { interpretedLibrary, installStandardLibrary } from '../harness/standard_library.js';

/**
 * An interpreter with the standard library installed compiled, as it ships,
 * and the tier attached.
 * @param {Object} [options] - For `attachTier`.
 * @returns {{interpreter: Object, env: Object, tier: Object, run: Function, compiled: Function}}
 *   The pair, the tier, a function running source form by form as a program's
 *   top level and returning the last value written out, and one saying whether
 *   a name is bound to a procedure compiled over its closure.
 */
function tiered(options) {
  const { interpreter, env } = interpretedLibrary();
  installStandardLibrary(env);
  const tier = attachTier(interpreter, env, options);
  const run = (source) => {
    let value;
    for (const form of parse(source)) {
      value = settle(interpreter.runTopLevel(analyze(form), env, { jsAutoConvert: 'raw' }));
    }
    return writeString(value);
  };
  // Runs compiled now: compiled by the tier, and not running as its closure
  // for a debugger.
  const compiled = (name) => env.lookup(name).$compiled === true;
  return { interpreter, env, tier, run, compiled };
}

/**
 * Runs the tiering tests.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>}
 */
export async function runTieringTests(logger) {
  logger.title('Tiering - When a Program\'s Procedures Are Compiled');
  {
    const t = tiered();
    assert(logger, 'the tier attaches', t.tier !== null && t.interpreter.tier === t.tier, true);

    t.run('(define (sum-to n) (let loop ((i 0) (acc 0)) (if (> i n) acc (loop (+ i 1) (+ acc i)))))');
    assert(logger, 'a procedure that loops is compiled when it is defined', t.compiled('sum-to'), true);
    assert(logger, 'and answers as before', t.run('(sum-to 100)'), '5050');

    t.run('(define (adder n) (lambda (x) (+ x n)))');
    assert(logger, 'a procedure that makes procedures is compiled when it is defined', t.compiled('adder'), true);
    assert(logger, 'and so are the procedures it makes', t.run('((adder 2) 3)'), '5');

    t.run('(define (square x) (* x x))');
    assert(logger, 'any other procedure is not compiled when it is defined', t.compiled('square'), false);
    t.run('(square 3)');
    assert(logger, 'nor after its first call', t.compiled('square'), false);
    assert(logger, 'its second call answers', t.run('(square 4)'), '16');
    assert(logger, 'and compiles it', t.compiled('square'), true);
    assert(logger, 'the outcome is recorded', t.tier.outcomes.get('square'), 'compiled');
    assert(logger, 'and it answers compiled', t.run('(square 5)'), '25');
  }

  logger.title('Tiering - A Procedure That Stops the Program for the Debugger');
  {
    // The `pause` the CLI and the REPL page bind stops the program at its
    // next step, which only an interpreted procedure has of its own.
    const t = tiered();
    t.env.define('pause', pauseProcedure(t.interpreter));
    t.run('(define (stops x) (pause) (* x 10))');
    t.run('(stops 1)');
    t.run('(stops 2)');
    assert(logger, 'one calling the debugger\'s pause is left interpreted, saying why',
      [t.compiled('stops'), t.tier.outcomes.get('stops')],
      [false, "calls 'pause', which stops the program for the debugger"]);
    // Asked of the binding, not the name.
    const own = tiered();
    own.run("(define (pause) 'mine)");
    own.run('(define (waits x) (pause) (* x 10))');
    own.run('(waits 1)');
    own.run('(waits 2)');
    assert(logger, 'one calling a program\'s own pause is compiled as any procedure is',
      [own.compiled('waits'), own.run('(waits 3)')], [true, '30']);
  }

  logger.title('Tiering - A Recursion Continues Compiled From Its Next Call');
  {
    const t = tiered();
    // `probe` is JavaScript, so it runs in the middle of the recursion without
    // becoming part of it, and reports what the binding holds at that moment.
    t.env.define('probe', () => isCompiledOver(t.env.lookup('countdown')));
    t.run('(define (countdown n) (if (= n 0) (probe) (countdown (- n 1))))');
    assert(logger, 'setup: a self tail call is not a loop the definition shows', t.compiled('countdown'), false);
    assert(logger, 'a tail-recursive loop is compiled while it runs, and finishes compiled',
      t.run('(countdown 10)'), '#t');

    t.env.define('probe-depth', () => isCompiledOver(t.env.lookup('depth')));
    t.run('(define (depth n) (if (= n 0) (if (probe-depth) 0 -1000000) (+ 1 (depth (- n 1)))))');
    assert(logger, 'a non-tail recursion is compiled while it runs, frames already made finishing interpreted',
      t.run('(depth 10)'), '10');

    t.run('(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))');
    assert(logger, 'fib answers across the switch', t.run('(fib 20)'), '6765');
    assert(logger, 'and is compiled after it', t.compiled('fib'), true);

    t.run('(define (deep n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))');
    assert(logger, 'a recursion 100,000 deep answers across the switch', t.run('(deep 100000)'), '100000');
  }

  logger.title('Tiering - Which Bindings, and Which Closures');
  {
    const t = tiered();
    t.run('(define g #f)');
    t.run('(let () (set! g (lambda (x) (+ x 1))))');
    t.run('(g 1)');
    t.run('(g 2)');
    assert(logger, 'a procedure assigned to a top-level name, as nboyer assigns them, is compiled on its second call',
      t.compiled('g'), true);

    t.run('(define (h x) x)');
    t.run('(define h-old h)');
    t.run('(define (h x) (* 2 x))');
    t.run('(h-old 1)');
    t.run('(h-old 1)');
    assert(logger, 'a closure its name no longer holds is not installed under it',
      t.run('(h 3)'), '6');
    assert(logger, 'and the redefinition keeps its own count', t.compiled('h'), false);

    // Held in a list, which binds no name, so the old closure keeps the name
    // it was defined under while that name is given to another.
    t.run('(define (m x) x)');
    t.run('(define ms (list m))');
    t.run('(define (m x) (* 3 x))');
    t.run('((car ms) 1)');
    t.run('((car ms) 1)');
    assert(logger, 'a closure whose name was redefined is not compiled over the redefinition',
      t.run('(m 3)'), '9');

    t.run('(define (twice x) (* 2 x))');
    t.run('(define twice-too twice)');
    t.run('(twice 1)');
    t.run('(twice 1)');
    assert(logger, 'every top-level name holding a compiled closure is given the compiled procedure',
      [t.compiled('twice'), t.compiled('twice-too')].join(' '), 'true true');

    t.run('(define (evaluates x) (let ((f (lambda () (eval x)))) (f)))');
    assert(logger, 'a procedure the tier declines stays interpreted', t.compiled('evaluates'), false);
    assert(logger, 'with its reason recorded', /eval/.test(t.tier.outcomes.get('evaluates')), true);
    assert(logger, 'and answers', t.run('(evaluates 7)'), '7');

    t.run('(define p-tier (make-parameter 10))');
    t.run('(define (wound x) (let ((log (quote ()))) (dynamic-wind (lambda () (set! log (cons (quote b) log))) (lambda () (set! log (cons x log))) (lambda () (set! log (cons (quote a) log)))) (reverse log)))');
    t.run('(define (with-param x) (parameterize ((p-tier x)) (+ (p-tier) 1)))');
    t.run('(define (guarded x) (guard (e (#t (list (quote caught) e))) (if (< x 0) (raise (quote neg)) (+ x 1))))');
    t.run('(define (handled x) (with-exception-handler (lambda (e) (+ e 10)) (lambda () (+ x (raise-continuable 5)))))');
    assert(logger, 'dynamic-wind procedure compiles in sjs-tier and runs',
      [t.compiled('wound'), t.run('(wound 7)')], [true, '(b 7 a)']);
    assert(logger, 'parameterize procedure compiles in sjs-tier and runs',
      [t.compiled('with-param'), t.run('(with-param 41)'), t.run('(p-tier)')], [true, '42', '10']);
    assert(logger, 'guard + raise procedure compiles in sjs-tier and runs',
      [t.compiled('guarded'), t.run('(guarded -1)'), t.run('(guarded 4)')], [true, '(caught neg)', '5']);
    assert(logger, 'with-exception-handler + raise-continuable procedure compiles in sjs-tier and runs',
      [t.compiled('handled'), t.run('(handled 3)')], [true, '18']);
  }

  logger.title('Tiering - Top-Level Expressions');
  {
    const t = tiered();
    const before = Number(t.tier.expressions);
    assert(logger, 'a top-level loop answers',
      t.run('(let loop ((i 0) (acc 0)) (if (= i 10) acc (loop (+ i 1) (+ acc i))))'), '45');
    assert(logger, 'and was compiled', Number(t.tier.expressions), before + 1);
    t.run('(define keep (let ((n 0)) (lambda () (set! n (+ n 1)) n)))');
    t.run('(list (keep) (keep))');
    assert(logger, 'an expression that only makes procedures is not compiled', Number(t.tier.expressions), before + 1);
    assert(logger, 'but the procedure it binds is, over its closure', t.compiled('keep'), true);
    assert(logger, 'and keeps its state', t.run('(keep)'), '3');
  }

  logger.title('Tiering - Closures the Tier Has No Name For');
  {
    // A procedure a top-level form makes and keeps in data, as `scheme` in
    // the canonical suite keeps the procedures its interpreter calls for `car`
    // and `cons`: interpreted at first, compiled over itself once its calls
    // reach the tier's count, and still the object the data holds.
    const t = tiered();
    t.run('(define ops (vector (lambda (x) (* x 2)) (lambda (x) (+ x 1))))');
    const doubling = () => t.env.lookup('ops')[0];
    const first = doubling();
    assert(logger, 'a procedure kept in data starts interpreted', first.$compiled === true, false);
    t.run('(let loop ((i 0)) (if (< i 250) (begin ((vector-ref ops 0) i) (loop (+ i 1)))))');
    assert(logger, 'and is compiled once it is called often', doubling().$compiled === true, true);
    assert(logger, 'over itself, the object the data holds', doubling() === first, true);
    assert(logger, 'and answers as before', t.run('((vector-ref ops 0) 21)'), '42');
    assert(logger, 'one called seldom stays interpreted', t.env.lookup('ops')[1].$compiled === true, false);
  }
  {
    // A lambda an interpreted procedure makes a closure of at each call -- one
    // the compiler declines, as it does one naming `eval` -- is compiled for
    // its first few closures only.
    const t = tiered();
    t.run(`(define made '())
            (define (make-one i)
              (if (eq? i 'never) (eval i (interaction-environment)))
              (set! made (cons (lambda (x) (+ x i)) made)))`);
    t.run('(for-each make-one (list 0 1 2 3 4 5 6 7))');
    assert(logger, 'setup: the procedure making them is declined, and runs interpreted',
      t.compiled('make-one'), false);
    t.run(`(for-each (lambda (f) (let loop ((k 0)) (if (< k 250) (begin (f k) (loop (+ k 1))))))
                     made)`);
    const closures = [];
    for (let c = t.env.lookup('made'); c !== null; c = c.cdr) closures.push(c.car);
    assert(logger, 'of eight closures of one lambda, each called often, three are compiled',
      closures.filter((f) => f.$compiled === true).length, 3);
    assert(logger, 'and every one answers as before',
      t.run('(map (lambda (f) (f 100)) made)'), '(107 106 105 104 103 102 101 100)');
  }

  logger.title('Tiering - Libraries');
  {
    // The program's libraries import the shipped ones, read from the bundled
    // sources, in a registry of their own so as to leave the shared one alone.
    const bundled = (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] ?? BUNDLED_SOURCES[name[name.length - 1]];
    const seen = withPrivateLibraries({ resolver: bundled }, () => {
      const t = tiered({ isPrebuilt: (name) => name.join(' ') === 'tier prebuilt' });
      t.run(`(define-library (tier own)
               (export own-sum own-inc)
               (import (scheme base))
               (begin
                 (define (own-sum n) (let loop ((i 0) (acc 0)) (if (> i n) acc (loop (+ i 1) (+ acc i)))))
                 (define (own-inc x) (+ x 1))))`);
      t.run('(import (tier own))');
      t.run(`(define-library (tier user)
               (export use-inc)
               (import (scheme base) (tier own))
               (begin (define (use-inc x) (own-inc x))))`);
      const ownSumLoaded = t.compiled('own-sum');
      t.run('(own-sum 1)');
      const ownSumOnce = t.compiled('own-sum');
      for (let i = 0; i < 9; i++) t.run('(own-sum 1)');
      const ownSum = t.compiled('own-sum');
      for (let i = 0; i < 10; i++) t.run('(own-inc 1)');
      const ownInc = t.compiled('own-inc');
      const inOther = isCompiledOver(getLibraryEnv(['tier', 'user']).bindings.get('own-inc'));
      const answers = t.run('(list (own-sum 10) (own-inc 10))');
      t.run(`(define-library (tier prebuilt)
               (export pre-sum)
               (import (scheme base))
               (begin (define (pre-sum n) (let loop ((i 0)) (if (> i n) i (loop (+ i 1)))))))`);
      t.run('(import (tier prebuilt))');
      // Called as often as would compile one of the tier's own.
      for (let i = 0; i < 10; i++) t.run('(pre-sum 1)');
      return { ownSumLoaded, ownSumOnce, ownSum, ownInc, inOther, answers, preSum: t.compiled('pre-sum') };
    });
    // Not while the library loads: running the compiler then would register
    // its definitions with the scopes the library's macros resolve through.
    assert(logger, 'a procedure of the program\'s own library is not compiled while the library loads',
      seen.ownSumLoaded, false);
    // Nor at its first call after, though it loops: a library's procedures
    // wait ten calls, however they loop, since most a library defines are
    // not hot in any one program.
    assert(logger, 'nor on its first call after', seen.ownSumOnce, false);
    assert(logger, 'but by its tenth', seen.ownSum, true);
    assert(logger, 'another is compiled by its tenth call too, and the program\'s imported copy follows',
      seen.ownInc, true);
    assert(logger, 'and so does the copy another of its libraries imported', seen.inOther, true);
    assert(logger, 'and both answer', seen.answers, '(55 11)');
    assert(logger, 'a library with a prebuilt table is left to it, however often it is called', seen.preSum, false);
  }

  logger.title('Tiering - A program that begins with import declarations');
  {
    // Such a program runs in an environment of its imports alone, not the
    // one the tier was attached to, and the tier takes its procedures and
    // forms as it takes any program's.
    const bundled = (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] ?? BUNDLED_SOURCES[name[name.length - 1]];
    const seen = withPrivateLibraries({ resolver: bundled }, () => {
      const t = tiered();
      const program = programEnvironment(parse(`(import (scheme base))
        (define (strict-sum n) (let loop ((i 0) (acc 0)) (if (> i n) acc (loop (+ i 1) (+ acc i)))))
        (define (strict-inc x) (+ x 1))
        (let loop ((i 0)) (if (< i 10) (loop (+ i 1)) i))`), analyze, t.interpreter, t.env);
      for (const form of program.forms) settle(runProgramForm(form, analyze, t.interpreter, program.env, { jsAutoConvert: 'raw' }));
      const calls = parse('(strict-inc 1)')[0];
      for (let i = 0; i < 2; i++) settle(runProgramForm(calls, analyze, t.interpreter, program.env, { jsAutoConvert: 'raw' }));
      const compiled = (name) => program.env.lookup(name).$compiled === true;
      return { looping: compiled('strict-sum'), called: compiled('strict-inc'), expressions: Number(t.tier.expressions) };
    });
    assert(logger, 'a procedure that loops is compiled when bound', seen.looping, true);
    assert(logger, 'any other on its second call', seen.called, true);
    assert(logger, 'and a top-level form that loops is compiled', seen.expressions, 1);
  }

  logger.title('Tiering - Debugging');
  {
    const t = tiered();
    t.interpreter.interpretForDebugger(true);
    t.run('(define (looping n) (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i)))');
    assert(logger, 'nothing is compiled while the program is being debugged',
      [t.compiled('looping'), t.tier.outcomes.has('looping')].join(' '), 'false false');
    assert(logger, 'and it answers', t.run('(looping 5)'), '5');
    t.interpreter.interpretForDebugger(false);
    t.run('(looping 5)');
    assert(logger, 'it is compiled on its first call after', t.compiled('looping'), true);
    t.run('(define (waits x) (+ x 1))');
    t.interpreter.interpretForDebugger(true);
    t.run('(waits 1)');
    t.run('(waits 1)');
    // Compiled then, it would be switched straight back to its closure; the
    // tier does not compile it at all.
    assert(logger, 'a procedure whose calls run out while the program is debugged is not compiled',
      t.tier.outcomes.has('waits'), false);
    const expressionsBefore = Number(t.tier.expressions);
    t.run('(let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i))');
    assert(logger, 'nor is a top-level loop', Number(t.tier.expressions), expressionsBefore);
    t.interpreter.interpretForDebugger(false);
    t.run('(waits 1)');
    assert(logger, 'and is compiled on its next call after', t.compiled('waits'), true);
    t.interpreter.interpretForDebugger(true);
    assert(logger, 'a compiled procedure runs as its closure while the program is debugged',
      t.compiled('looping'), false);
    t.interpreter.interpretForDebugger(false);
  }
  {
    // A breakpoint inside a procedure the tier compiled fires, as it does in
    // one the interpreter ran.
    const t = tiered();
    for (const form of parse('(define (poke x)\n  (* x 10))\n', { filename: 'tier.scm' })) {
      settle(t.interpreter.runTopLevel(analyze(form), t.env, { jsAutoConvert: 'raw' }));
    }
    t.run('(poke 1)');
    t.run('(poke 2)');
    const compiledBefore = t.compiled('poke');
    let paused = 0;
    const runtime = new SchemeDebugRuntime({
      onPause: () => { paused++; setTimeout(() => runtime.resume(), 2); }
    });
    t.interpreter.setDebugRuntime(runtime);
    runtime.enable();
    const id = runtime.setBreakpoint('tier.scm', 2);
    const result = await t.interpreter.runAsync(analyze(parse('(poke 3)')[0]), t.env, { stepsPerYield: 1000, jsAutoConvert: 'raw' });
    runtime.removeBreakpoint(id);
    t.interpreter.setDebugRuntime(null);
    assert(logger, 'setup: the procedure was compiled', compiledBefore, true);
    assert(logger, 'a breakpoint inside it pauses', paused, 1);
    assert(logger, 'and the program then finishes', writeString(result), '30');
    assert(logger, 'and it is compiled again after', t.compiled('poke'), true);
  }
  {
    // With only breakpoints set, the debugger runs as themselves only the
    // closures that hold one, so the tier goes on compiling: a procedure it
    // compiles then that holds none runs compiled, and one that holds one runs
    // as itself at once, where the breakpoint can fire. Each loops, so the
    // tier compiles it as it is bound.
    const t = tiered();
    const runtime = new SchemeDebugRuntime();
    t.interpreter.setDebugRuntime(runtime);
    runtime.enable();
    const id = runtime.setBreakpoint('held.scm', 2);
    const source = '(define (held n)\n  (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i)))\n'
      + '(define (free n) (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i)))\n';
    for (const form of parse(source, { filename: 'held.scm' })) {
      settle(t.interpreter.runTopLevel(analyze(form), t.env, { jsAutoConvert: 'raw' }));
    }
    const outcomes = [t.tier.outcomes.get('held'), t.tier.outcomes.get('free')].join(' ');
    const during = [t.compiled('held'), t.compiled('free')].join(' ');
    runtime.removeBreakpoint(id);
    const after = [t.compiled('held'), t.compiled('free')].join(' ');
    t.interpreter.setDebugRuntime(null);
    assert(logger, 'with only breakpoints set, the tier compiles', outcomes, 'compiled compiled');
    assert(logger, 'one holding a breakpoint runs as itself, the other compiled', during, 'false true');
    assert(logger, 'and both compiled once there is none', after, 'true true');
  }

  logger.title('Tiering - Compiling Every Procedure, for DevTools');
  {
    // Whether each call noted ran compiled: compiled code is a function named
    // for its procedure, which a stack trace taken inside it shows, while
    // interpreted code shows only the interpreter's functions.
    const stacks = [];
    const noting = (t) => {
      const note = () => { stacks.push(new Error().stack); return true; };
      note[SCHEME_PRIMITIVE] = true;
      t.env.define('note-stack!', note);
    };
    const ranCompiled = (name) => stacks.at(-1).split('\n').some((line) => line.trim().startsWith(`at ${name} (`));

    const plain = tiered();
    noting(plain);
    plain.run('(define (dt-plain x) (note-stack!) (* x x))');
    plain.run('(dt-plain 1)');
    const firstPlain = ranCompiled('dt-plain');
    plain.run('(dt-plain 2)');
    assert(logger, 'a procedure\'s first call runs interpreted; its second, which compiles it, runs compiled',
      [firstPlain, ranCompiled('dt-plain')], [false, true]);

    const t = tiered({ eager: true });
    noting(t);
    t.run('(define (dt-square x) (note-stack!) (* x x))');
    assert(logger, 'compiling every procedure, one that neither loops nor makes procedures is compiled when it is defined',
      t.compiled('dt-square'), true);
    assert(logger, 'and its first call runs compiled', [t.run('(dt-square 3)'), ranCompiled('dt-square')], ['9', true]);
    const before = Number(t.tier.expressions);
    assert(logger, 'a top-level form that does not loop is compiled too', [t.run('(list 1 2)'), Number(t.tier.expressions)],
      ['(1 2)', before + 1]);
    t.interpreter.interpretForDebugger(true);
    t.run('(define (dt-debugged x) (+ x 1))');
    assert(logger, 'but nothing is compiled while the program is being debugged in the REPL', t.compiled('dt-debugged'), false);
    t.interpreter.interpretForDebugger(false);

    const later = tiered();
    noting(later);
    later.run('(define (dt-once x) (note-stack!) (+ x 1))');
    later.run('(define (dt-never x) (note-stack!) (+ x 2))');
    later.run('(dt-once 1)');
    assert(logger, 'turned on as the program runs', setEagerCompiling(later.interpreter, true), true);
    assert(logger, 'the procedures waiting for their calls are compiled at once, one never called and one called once',
      [later.compiled('dt-never'), later.compiled('dt-once')], [true, true]);
    later.run('(dt-never 1)');
    assert(logger, 'and the next call runs compiled', ranCompiled('dt-never'), true);
    later.run('(define (dt-after x) (+ x 3))');
    assert(logger, 'and one defined after is compiled when it is defined', later.compiled('dt-after'), true);
    setEagerCompiling(later.interpreter, false);
    later.run('(define (dt-off x) (+ x 4))');
    later.run('(dt-off 1)');
    assert(logger, 'turned off, the tier waits for calls again', later.compiled('dt-off'), false);
    assert(logger, 'with no tier attached, there is nothing to turn on',
      setEagerCompiling(createInterpreter().interpreter, true), false);
  }
  {
    // A definition's value is compiled too, and a procedure it makes, which
    // has no interpreted closure behind it, keeps a way back to one: the
    // REPL's debugger, which pauses only in interpreted code, runs it as that
    // closure, sharing the variables it captured with the compiled code.
    const t = tiered({ eager: true });
    const define = (source) => {
      for (const form of parse(source, { filename: 'way-back.scm' })) {
        settle(t.interpreter.runTopLevel(analyze(form), t.env, { jsAutoConvert: 'raw' }));
      }
    };
    define('(define dt-handlers\n  (list (lambda (x)\n          (* x 2))))');
    assert(logger, "compiling every procedure, a definition's value is compiled, and a procedure it holds in data with it",
      [isCompiledProcedure(t.env.lookup('dt-handlers').car), t.run('((car dt-handlers) 21)')], [true, '42']);
    define('(define dt-counter\n  (let ((n 0))\n    (lambda ()\n      (set! n\n            (+ n 1))\n      n)))');
    const first = t.run('(dt-counter)');
    let paused = 0;
    const runtime = new SchemeDebugRuntime({
      onPause: () => { paused++; setTimeout(() => runtime.resume(), 2); }
    });
    t.interpreter.setDebugRuntime(runtime);
    runtime.enable();
    const id = runtime.setBreakpoint('way-back.scm', 4);
    const second = await t.interpreter.runAsync(analyze(parse('(dt-counter)')[0]), t.env, { jsAutoConvert: 'raw' });
    runtime.removeBreakpoint(id);
    t.interpreter.setDebugRuntime(null);
    const third = t.run('(dt-counter)');
    assert(logger, 'a breakpoint in a procedure such a value made pauses the REPL\'s debugger, and the procedure keeps '
      + 'its state, compiled, then interpreted, then compiled again', [first, paused, writeString(second), third],
      ['1', 1, '2', '3']);
  }
  {
    // A library's procedures cannot be compiled while it loads, so they are
    // compiled at their first call after.
    const bundled = (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] ?? BUNDLED_SOURCES[name[name.length - 1]];
    const seen = withPrivateLibraries({ resolver: bundled }, () => {
      const t = tiered({ eager: true });
      t.run(`(define-library (tier eager)
               (export eager-inc)
               (import (scheme base))
               (begin (define (eager-inc x) (+ x 1))))`);
      t.run('(import (tier eager))');
      const loaded = t.compiled('eager-inc');
      const answer = t.run('(eager-inc 1)');
      return { loaded, answer, called: t.compiled('eager-inc') };
    });
    assert(logger, "compiling every procedure, a library's is not compiled while the library loads", seen.loaded, false);
    assert(logger, 'but at its first call after', [seen.answer, seen.called], ['2', true]);
  }

  logger.title('Tiering - Attaching to a Program Already Running');
  {
    // As a browser page is: its scripts start before the compiler arrives. The
    // standard library is loaded through the library system, as a page loads
    // it, so each library's procedures live in its own environment.
    const bundled = (name) => BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] ?? BUNDLED_SOURCES[name[name.length - 1]];
    const install = (name, env) => {
      if (BUNDLED_SOURCES[`${name[name.length - 1]}.sld`] !== undefined && env) {
        installLibraryTable(prebuiltLibraries, name, env, (file) => BUNDLED_SOURCES[file]);
      }
    };
    const seen = withPrivateLibraries({ resolver: bundled, hook: install }, () => {
      const { interpreter } = createInterpreter();
      const env = interpreter.globalEnv;
      applyImports(env, loadLibrarySync(['scheme', 'base'], analyze, interpreter, env), { libraryName: ['scheme', 'base'] });
      for (const form of parse(`(define (early n) (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i)))
                                (define (early-simple x) (+ x 1))`)) {
        interpreter.run(analyze(form), env, [], undefined, { jsAutoConvert: 'raw' });
      }
      const libraryClosures = [...env.bindings.values()].filter((v) => typeof v === 'function' && v.body !== undefined).length;
      const tier = attachTier(interpreter, env, { isPrebuilt: () => true });
      const result = {
        libraryClosures,
        early: isCompiledOver(env.lookup('early')),
        simple: isCompiledOver(env.lookup('early-simple')),
        outcomes: [...tier.outcomes.keys()].join(' ')
      };
      detachTier(interpreter);
      return result;
    });
    assert(logger, 'setup: the library leaves interpreted procedures in the program\'s environment',
      seen.libraryClosures > 2, true);
    assert(logger, 'a procedure the program defined before, that loops, is compiled on attaching', seen.early, true);
    assert(logger, 'another waits for its second call', seen.simple, false);
    assert(logger, 'and the library\'s interpreted procedures are not taken for the program\'s', seen.outcomes, 'early');
  }

  logger.title('Tiering - The Interpreter Calls the Tier\'s Scheme');
  {
    const t = tiered();
    assert(logger, 'the tier the interpreter holds has a procedure for each thing it tells or asks the tier',
      ['bound', 'due', 'form'].map((hook) => typeof t.tier[hook]).join(' '), 'function function function');
    // An enabled debug runtime with nothing to pause at: the program is not
    // being debugged, so the tier compiles, and the runtime is told of every
    // call to a closure the program's interpreter makes. The tier's Scheme
    // runs compiled, or in the compiler's own interpreter, and so is never
    // among them.
    const runtime = new SchemeDebugRuntime();
    t.interpreter.setDebugRuntime(runtime);
    runtime.enable();
    const files = new Set();
    const enterFrame = runtime.enterFrame.bind(runtime);
    runtime.enterFrame = (info) => {
      files.add(info.source?.filename);
      return enterFrame(info);
    };
    const program = [
      '(define (helper x) (* x x))',
      // Loops, so it is compiled when bound, and `helper`'s second call, which
      // compiles it, comes from compiled code.
      '(define (sum-helpers n) (let loop ((i 0) (s 0)) (if (= i n) s (loop (+ i 1) (+ s (helper i))))))',
      '(sum-helpers 10)',
      '(let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i))'
    ].join('\n');
    for (const form of parse(program, { filename: 'program.scm' })) {
      settle(t.interpreter.runTopLevel(analyze(form), t.env, { jsAutoConvert: 'raw' }));
    }
    t.interpreter.setDebugRuntime(null);
    assert(logger, 'setup: the tier compiled at a binding, at a second call beneath compiled code, and a top-level loop',
      [t.compiled('sum-helpers'), t.compiled('helper'), Number(t.tier.expressions)].join(' '), 'true true 1');
    assert(logger, 'and the program\'s debugger was asked only about the program\'s own code',
      [...files].join(' '), 'program.scm');
  }

  {
    // A tier whose hooks the interpreter applies in the program's run, as it
    // applies any procedure, as the tier is made when the system's own Scheme
    // is open to the program's debugger (`applied-in-program` in
    // src/compiler/tier.scm): the program sees nothing of it.
    const { interpreter, env } = interpretedLibrary();
    installStandardLibrary(env);
    interpreter.tier = callSchemeProcedure(compilerExports().get('make-tier'),
      [interpreter, env, () => false, false, new Map(), false, true]);
    const t = {
      run: (source) => {
        let value;
        for (const form of parse(source)) value = settle(interpreter.runTopLevel(analyze(form), env, { jsAutoConvert: 'raw' }));
        return value;
      },
      compiled: (name) => env.lookup(name).$compiled === true
    };
    const defined = t.run('(define (inc x) (+ x 1))');
    const assigned = t.run('(define dec #f) (set! dec (lambda (x) (- x 1)))');
    const calls = [t.run('(inc 1)'), t.run('(inc 2)'), t.run('(inc 3)')];
    interpreter.tier = null;
    assert(logger, 'applied in the program\'s run, the hooks leave a definition\'s value and an assignment\'s nothing',
      [defined, assigned], [undefined, undefined]);
    assert(logger, 'a procedure due is compiled, and the call it was due at answers once', calls, [2, 3, 4]);
    assert(logger, 'and it runs compiled', t.compiled('inc'), true);
  }

  logger.title('Tiering - Detaching');
  {
    const t = tiered();
    detachTier(t.interpreter);
    assert(logger, 'the interpreter has no tier', t.interpreter.tier, null);
    t.run('(define (after-detach n) (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i)))');
    t.run('(after-detach 1)');
    t.run('(after-detach 1)');
    assert(logger, 'nothing is compiled after', t.compiled('after-detach'), false);
    assert(logger, 'and a program runs as before', t.run('(after-detach 3)'), '3');
  }
}
