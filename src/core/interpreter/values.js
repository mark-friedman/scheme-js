/**
 * Scheme Runtime Value Types
 * 
 * These classes and factory functions represent first-class values in the Scheme runtime
 * that are not primitive JavaScript values. They are used for closures, continuations,
 * and multiple return values.
 * 
 * IMPORTANT: Closures and Continuations are now created as callable JavaScript functions
 * with marker properties. This allows them to be called directly from JavaScript code
 * anywhere they appear (in variables, arrays, objects, Maps, etc.).
 */

import { suspendFlush, restoreFlush, jumpIfDriving, travelTo, windList, compiledStack } from './unwind.js';
import { LiteralNode, TailAppNode } from './ast_nodes.js';
import { Cons } from './cons.js';
import { SchemeError } from './errors.js';
import { jsToScheme, schemeToJsDeep } from './js_interop.js';

// =============================================================================
// Marker Symbols for Type Identification
// =============================================================================

/**
 * Symbol used to mark callable functions as Scheme closures.
 * @type {symbol}
 */
export const SCHEME_CLOSURE = Symbol.for('scheme.closure');

/**
 * Symbol used to mark callable functions as Scheme continuations.
 * @type {symbol}
 */
export const SCHEME_CONTINUATION = Symbol.for('scheme.continuation');

/**
 * Symbol used to mark JavaScript functions as Scheme-aware primitives: `true`
 * for a primitive, and for a procedure compiled code makes nested in another,
 * which also takes and returns Scheme values, its lambda's `CompiledLambda`.
 * Either is true, which is what a caller holding Scheme values asks.
 * @type {symbol}
 */
export const SCHEME_PRIMITIVE = Symbol.for('scheme.primitive');

/**
 * Symbol naming a closure's entry point for callers that already speak Scheme.
 *
 * A Scheme closure is represented as a callable JavaScript function so that it
 * can be handed to `addEventListener` and friends. Calling it therefore means
 * crossing *into* Scheme from JavaScript, and the wrapper converts accordingly:
 * arguments through `jsToScheme`, the result through `unpackForJs`.
 *
 * The compiler tier is not a JavaScript caller. It holds Scheme values and
 * expects Scheme values back, so it needs an entry that converts nothing --
 * otherwise an exact integer comes back as a double and a bignum outside the
 * safe integer range throws. That is what this symbol names.
 *
 * @type {symbol}
 */
export const SCHEME_RAW_CALL = Symbol.for('scheme.rawCall');

/**
 * Symbol naming a closure's entry point for primitives that hold Scheme values
 * and must also supply `this`: a method call through dot notation, a
 * `define-class` constructor body, a `super.method` call.
 *
 * Like `SCHEME_RAW_CALL` it converts nothing, so an integer-valued flonum stays
 * a flonum, a vector arrives as the caller's own vector rather than a copy,
 * and a bignum beyond 2^53 does not throw. Unlike it, it binds `this`, and it
 * marks the nested run's boundary exactly as the JavaScript-facing wrapper
 * does, since those primitives are reached the same way a JavaScript caller
 * is. Called as `closure[SCHEME_RAW_METHOD_CALL](thisArg, args)`.
 *
 * @type {symbol}
 */
export const SCHEME_RAW_METHOD_CALL = Symbol.for('scheme.rawMethodCall');

// =============================================================================
// Type Checking Functions
// =============================================================================

/**
 * Checks if a value is a Scheme closure (callable function with closure marker).
 * @param {*} x - Value to check
 * @returns {boolean}
 */
export function isSchemeClosure(x) {
    return typeof x === 'function' && x[SCHEME_CLOSURE] === true;
}

/**
 * Checks if a value is a Scheme continuation (callable function with continuation marker).
 * @param {*} x - Value to check
 * @returns {boolean}
 */
export function isSchemeContinuation(x) {
    return typeof x === 'function' && x[SCHEME_CONTINUATION] === true;
}

/**
 * Checks if a value is a Scheme-aware function (closure, continuation, or primitive).
 * Used by the interop layer to decide whether to auto-convert arguments.
 * @param {*} x - Value to check
 * @returns {boolean}
 */
export function isSchemePrimitive(x) {
    return typeof x === 'function' && (
        // `true`, or a nested compiled procedure's lambda (`CompiledLambda`).
        Boolean(x[SCHEME_PRIMITIVE]) ||
        x[SCHEME_CLOSURE] === true ||
        x[SCHEME_CONTINUATION] === true
    );
}

// =============================================================================
// Factory Functions
// =============================================================================

/**
 * The arguments JavaScript gives a procedure, fitted to its parameters.
 *
 * A Scheme procedure called with the wrong number of arguments signals an
 * error; a JavaScript function takes what it is given, and JavaScript calls
 * functions so -- an event handler with the event, `Array.prototype.map`'s
 * callback with an index and the array. So a procedure JavaScript calls takes
 * the arguments it has parameters for, as a JavaScript function would: those
 * beyond them are dropped, and a parameter given none is undefined.
 *
 * @param {Array<*>} args - The arguments JavaScript gave.
 * @param {number} required - How many parameters the procedure has, besides
 *   a rest parameter.
 * @param {boolean} rest - Whether it has a rest parameter, which takes any
 *   arguments beyond them.
 * @returns {Array<*>} As many arguments as the procedure takes.
 */
function fitToParameters(args, required, rest) {
    if (args.length === required || (rest && args.length > required)) return args;
    const fitted = new Array(required);
    for (let i = 0; i < required; i++) fitted[i] = args[i];
    return fitted;
}

/**
 * The arguments of a call of a procedure of no parameters, shared by every
 * such call, since nothing writes them.
 * @type {Array<*>}
 */
const NO_ARGUMENTS = Object.freeze([]);

/**
 * A call JavaScript makes of an interpreted closure, run by the interpreter:
 * its arguments, already fitted to its parameters, converted into Scheme, and
 * the closure applied to them in a run of the interpreter with a sentinel
 * frame beneath it, whose result is converted out. A closure of the libraries
 * the process shares runs on the program's interpreter, if one is running
 * (`callHost`).
 * @param {Function} closure - The closure.
 * @param {Interpreter} interpreter - The interpreter that made it.
 * @param {Array<*>} args - The arguments, as JavaScript passed them.
 * @param {*} thisArg - The receiver JavaScript called it on.
 * @returns {*} Its result, as a JavaScript value.
 */
function interpretCall(closure, interpreter, args, thisArg) {
    const ast = new TailAppNode(new LiteralNode(closure), args.map((val) => new LiteralNode(jsToScheme(val))));
    return interpreter.callHost().runWithSentinel(ast, thisArg);
}

/**
 * Arguments fitted to a Scheme procedure's parameters, as a JavaScript
 * caller's are (`fitToParameters`), for a caller that passes them as
 * JavaScript does -- a class's constructor, passing its arguments on to its
 * parent's, as `super(...args)` does. Anything else is given them as they are.
 * @param {Function} proc - The procedure.
 * @param {Array<*>} args - The arguments.
 * @returns {Array<*>} The arguments it takes.
 */
export function argumentsFittedTo(proc, args) {
    if (proc[SCHEME_CLOSURE] === true) {
        return fitToParameters(args, proc.params.length, proc.restParam !== null && proc.restParam !== undefined);
    }
    if (proc.$compiled === true) return fitToParameters(args, proc[SCHEME_RAW_CALL].length, proc.$rest === true);
    const lambda = compiledLambdaOf(proc);
    if (lambda !== undefined) return fitToParameters(args, proc.length, lambda.rest);
    return args;
}

/**
 * Creates a callable Scheme closure.
 * 
 * The returned function can be called directly from JavaScript and will
 * invoke the Scheme interpreter to execute the closure body.
 * 
 * @param {Array<string>} params - Parameter names.
 * @param {Executable} body - The body AST node.
 * @param {Environment} env - The captured lexical environment.
 * @param {string|null} restParam - Name of rest parameter, or null if none.
 * @param {Interpreter} interpreter - The interpreter instance.
 * @param {string} [name='anonymous'] - Optional name for debugging.
 * @param {Object} [source=null] - Optional source location.
 * @param {Array<string>} [originalParams] - Original parameter names.
 * @param {string|null} [originalRestParam] - Original rest parameter name.
 * @param {FrameShape|null} [shape] - The slots of its call's frame
 *   (`LocalFrame`), which its body reads its variables from; none, for a body
 *   that reads them by name, and its call binds them in a map.
 * @returns {Function} A callable function representing the Scheme closure.
 */
export function createClosure(params, body, env, restParam, interpreter, name = 'anonymous', source = null, originalParams = null, originalRestParam = null, shape = null) {
    // Create the callable wrapper, named as the procedure is. Named by the
    // key it is made under rather than by `Object.defineProperty` afterwards,
    // which leaves a function's properties in V8's slow dictionary form: every
    // read of one -- the interpreter's of its parameters and body at each
    // call, compiled code's of its raw entry -- a hash lookup.
    //
    // Run compiled, it is its compiled procedure (`runCompiled`); the
    // property is absent from a closure never compiled. A closure of up to
    // three parameters and no rest parameter takes them as its own, as a
    // compiled procedure does (`createCompiledProcedure`), so that
    // JavaScript's binding fits what it is given and no array of it is made.
    const rest = restParam !== null && restParam !== undefined;
    let closure;
    switch (rest ? -1 : params.length) {
        case 0:
            closure = { [name]: function () {
                const compiled = closure.compiled;
                return compiled !== undefined ? compiled.call(this)
                    : interpretCall(closure, interpreter, NO_ARGUMENTS, this);
            } }[name];
            break;
        case 1:
            closure = { [name]: function (a) {
                const compiled = closure.compiled;
                return compiled !== undefined ? compiled.call(this, a)
                    : interpretCall(closure, interpreter, [a], this);
            } }[name];
            break;
        case 2:
            closure = { [name]: function (a, b) {
                const compiled = closure.compiled;
                return compiled !== undefined ? compiled.call(this, a, b)
                    : interpretCall(closure, interpreter, [a, b], this);
            } }[name];
            break;
        case 3:
            closure = { [name]: function (a, b, c) {
                const compiled = closure.compiled;
                return compiled !== undefined ? compiled.call(this, a, b, c)
                    : interpretCall(closure, interpreter, [a, b, c], this);
            } }[name];
            break;
        default:
            closure = { [name]: function (...jsArgs) {
                const compiled = closure.compiled;
                return compiled !== undefined ? compiled.apply(this, jsArgs)
                    : interpretCall(closure, interpreter, fitToParameters(jsArgs, params.length, rest), this);
            } }[name];
    }

    // Entry point for callers that already hold Scheme values -- today, the
    // compiler tier. The wrapper above exists for JavaScript callers and so
    // converts in both directions; routing compiled code through it silently
    // turned exact integers into doubles and threw on bignums beyond 2^53.
    // The run sees the receiver of the method call it is part of, as one
    // run of the interpreter would.
    closure[SCHEME_RAW_CALL] = function (...schemeArgs) {
        const ast = new TailAppNode(
            new LiteralNode(closure),
            schemeArgs.map((value) => new LiteralNode(value)));
        return interpreter.callHost().runWithSentinel(
            ast, methodReceiver.v, { jsAutoConvert: 'raw', compiledBoundary: true });
    };

    // Entry point for primitives that hold Scheme values and bind `this`.
    closure[SCHEME_RAW_METHOD_CALL] = function (thisArg, schemeArgs) {
        const ast = new TailAppNode(
            new LiteralNode(closure),
            schemeArgs.map((value) => new LiteralNode(value)));
        return interpreter.callHost().runWithSentinel(ast, thisArg, { jsAutoConvert: 'raw' });
    };

    // Attach marker and closure data
    closure[SCHEME_CLOSURE] = true;
    closure.params = params;
    closure.body = body;
    closure.env = env;
    closure.restParam = restParam;
    closure.shape = shape;

    closure.schemeName = name; // Also store in custom property for clarity
    closure.source = source;
    closure.originalParams = originalParams || params;
    closure.originalRestParam = originalRestParam || restParam;
    // Calls left before the compiler tier compiles this closure, counted down
    // as it is applied; 0 when it is not waiting to be compiled. A closure
    // made while a tier is attached waits as many as the tier says
    // (`closure-calls` in src/compiler/tier.scm); a top-level procedure's
    // count is the tier's to set again when it is bound. Set here, so that
    // every closure has the same shape.
    closure.tierCountdown = interpreter?.tier?.['closure-calls'] ?? 0;

    // Custom toString for pretty-printing
    closure.toString = closureText;

    return closure;
}

/**
 * How a closure shows itself to JavaScript, as its `toString`: one function
 * for every closure, rather than one made for each.
 * @this {Function} The closure.
 * @returns {string} Its text.
 */
function closureText() {
    const name = this.schemeName;
    return `#<procedure${name !== 'anonymous' ? ' ' + name : ''}>`;
}

/**
 * A closure's own raw entry, which runs it on the interpreter, kept while it
 * runs compiled for when it runs interpreted again (`runInterpreted`). Kept
 * then, not when the closure is made: a closure made in a loop is made at
 * every turn, and nearly none is ever compiled.
 */
const INTERPRETED_RAW_CALL = Symbol('interpreted raw call');

/**
 * Makes a closure run as a compiled procedure, staying the object it is.
 *
 * Compiling a closure makes a new procedure, and every holder of the closure
 * -- a name bound to it, a library's exports, a list the program made, another
 * closure's environment -- holds the closure still. Rather than search them
 * all, the closure itself runs compiled: it stops being marked a closure and
 * answers as a compiled procedure, with the compiled procedure's raw entry, so
 * the interpreter and compiled code call that, as they call any compiled
 * procedure, with nothing more asked on the way; JavaScript calling it calls
 * the compiled procedure. It keeps what it needs to run interpreted again --
 * its parameters, its body, its environment.
 *
 * @param {Function} closure - An interpreted closure.
 * @param {Function} procedure - The compiled procedure to run as, made from
 *   it (`markProcedure` in src/compiler/runtime.js).
 */
export function runCompiled(closure, procedure) {
    if (closure.compiled === undefined) closure[INTERPRETED_RAW_CALL] = closure[SCHEME_RAW_CALL];
    closure[SCHEME_CLOSURE] = false;
    closure.compiled = procedure;
    closure[SCHEME_RAW_CALL] = procedure[SCHEME_RAW_CALL];
    closure.$compiled = true;
    closure.$environment = procedure.$environment;
    closure.$rest = procedure.$rest;
    closure.$resume = procedure.$resume;
    // Its entry on raw doubles, if it has one, under the name for its arity,
    // where other procedures' entries look for it (src/compiler/raw.scm).
    const doubles = '$raw' + procedure.length;
    if (procedure[doubles] !== undefined) closure[doubles] = procedure[doubles];
    // Compiled, it is not waiting to be.
    closure.tierCountdown = 0;
}

/**
 * Makes a closure run interpreted again, after `runCompiled`: what a debugger
 * does while a program is being debugged, and the compiler tier does to a
 * procedure whose saved frames are re-entered too often.
 *
 * @param {Function} closure - A closure run compiled.
 */
export function runInterpreted(closure) {
    if (closure.compiled !== undefined) {
        const doubles = '$raw' + closure.compiled.length;
        if (closure[doubles] !== undefined) closure[doubles] = undefined;
    }
    closure[SCHEME_CLOSURE] = true;
    closure.compiled = undefined;
    closure[SCHEME_RAW_CALL] = closure[INTERPRETED_RAW_CALL];
    closure.$compiled = undefined;
    closure.$environment = undefined;
    closure.$rest = undefined;
    closure.$resume = undefined;
}

/**
 * The interpreter each root environment belongs to -- a global environment,
 * or a library's, which is inside nothing -- for compiled code called from
 * JavaScript, which runs on it (`createCompiledProcedure`).
 * @type {WeakMap<Object, Object>}
 */
const interpreterOfGlobalEnvironment = new WeakMap();

/**
 * Records the interpreter a global environment belongs to. Called by the
 * interpreter when it is given one.
 * @param {Environment} env - A global environment.
 * @param {Interpreter} interpreter - Its interpreter.
 */
export function registerGlobalEnvironment(env, interpreter) {
    interpreterOfGlobalEnvironment.set(env, interpreter);
}

/**
 * The environment an environment is inside, outermost.
 * @param {Environment} env - An environment.
 * @returns {Environment}
 */
function rootOf(env) {
    let root = env;
    while (root.parent) root = root.parent;
    return root;
}

/**
 * Records that a root environment -- a library's, inside nothing -- belongs
 * to the interpreter another environment does.
 * @param {Environment} env - The root environment.
 * @param {Environment} other - An environment of the interpreter.
 */
export function shareInterpreter(env, other) {
    const interpreter = interpreterOfGlobalEnvironment.get(rootOf(other));
    if (interpreter !== undefined) interpreterOfGlobalEnvironment.set(env, interpreter);
}

/**
 * The interpreter an environment belongs to: that of the global environment
 * it is inside, as a library's environment is inside the global environment
 * of the interpreter that loaded it.
 * @param {Environment} env - The environment.
 * @returns {Interpreter} The interpreter.
 * @throws {SchemeError} If it is inside no interpreter's global environment.
 */
export function interpreterOf(env) {
    const interpreter = interpreterOfGlobalEnvironment.get(rootOf(env));
    if (interpreter === undefined) {
        throw new SchemeError('a compiled procedure was called from JavaScript, but its environment belongs to no interpreter');
    }
    return interpreter;
}

/**
 * Creates the procedure a compiled procedure's code is the raw entry of: the
 * value Scheme holds and JavaScript is given.
 *
 * Its plain call faces JavaScript as an interpreted closure's does
 * (`createClosure`): its arguments converted into Scheme, its code called, and
 * its result converted out, with what the code leaves -- a pending tail call,
 * a capture or a move of compiled frames to the heap -- finished on an
 * interpreter within the call (`Interpreter.callCompiledEntry`). Code that
 * holds Scheme values -- compiled code, the
 * interpreter, `callSchemeProcedure` -- calls the raw entry instead
 * (`SCHEME_RAW_CALL`), which takes and returns Scheme values and may return a
 * pending tail call or the unwind sentinel.
 *
 * The interpreter it runs on is the one whose global environment the
 * procedure's is inside: the program's, or for the compiler's own procedures
 * the compiler's. A procedure of the libraries the process shares, inside the
 * library system's seed's, runs on the program's interpreter, if one is running
 * (`Interpreter.callHost`).
 *
 * A procedure of up to three parameters and no rest parameter takes them as
 * parameters of its own, so that JavaScript's binding fits what it is given --
 * those beyond them dropped, one given none undefined -- and no array of what
 * JavaScript passed is made, nor one of them fitted, as taking them as a rest
 * parameter makes both. JavaScript calls a handler, a `map` callback or a
 * comparator so, often enough for the two arrays to be much of what a call
 * costs (`callbacks` in benchmarks/run_codegen.js). One of more parameters, or
 * a rest parameter, takes what it is given as an array and fits it.
 *
 * @param {Function} raw - The compiled code.
 * @param {Environment} env - The environment the procedure closes over.
 * @param {boolean} [rest=false] - Whether it has a rest parameter, which its
 *   code's `length` does not count.
 * @returns {Function} The procedure.
 */
export function createCompiledProcedure(raw, env, rest = false) {
    let procedure;
    switch (rest ? -1 : raw.length) {
        case 0:
            procedure = function () {
                return interpreterOf(env).callHost().callCompiledEntry(raw, NO_ARGUMENTS, this);
            };
            break;
        case 1:
            procedure = function (a) {
                return interpreterOf(env).callHost().callCompiledEntry(raw, [jsToScheme(a)], this);
            };
            break;
        case 2:
            procedure = function (a, b) {
                return interpreterOf(env).callHost().callCompiledEntry(raw,
                    [jsToScheme(a), jsToScheme(b)], this);
            };
            break;
        case 3:
            procedure = function (a, b, c) {
                return interpreterOf(env).callHost().callCompiledEntry(raw,
                    [jsToScheme(a), jsToScheme(b), jsToScheme(c)], this);
            };
            break;
        default:
            procedure = function (...jsArgs) {
                return interpreterOf(env).callHost().callCompiledEntry(raw,
                    fitToParameters(jsArgs, raw.length, rest).map(jsToScheme), this);
            };
    }
    procedure[SCHEME_RAW_CALL] = raw;
    // For `callSchemeProcedure`, which runs it on the same interpreter.
    procedure.$environment = env;
    return procedure;
}

/**
 * How a compiled procedure shows itself to JavaScript, as its `toString`: one
 * function for every procedure, rather than one made for each.
 * @this {Function} The procedure.
 * @returns {string} Its text.
 */
export function compiledProcedureText() {
    const name = this.schemeName;
    return `#<compiled-procedure${name && name !== 'anonymous' ? ' ' + name : ''}>`;
}

/**
 * What a procedure compiled code makes nested in another is: its lambda, one
 * for every closure of it, made with its unit (`render-factory` in
 * src/compiler/emit.scm).
 *
 * Such a procedure is its fast form alone, the function compiled code calls,
 * with this under `SCHEME_PRIMITIVE` and itself as its raw entry
 * (`SCHEME_RAW_CALL`), as a primitive has, since compiled code looks for the
 * raw entry first: two properties set as each closure is made, where a
 * procedure facing JavaScript over the fast form (as
 * `createCompiledProcedure` makes for a unit's own procedure) was a second
 * function made with each, with six properties, which a closure made at every
 * turn of a loop paid every turn. What faces JavaScript is made the first time
 * the procedure crosses into JavaScript (`facingFunction`).
 */
export class CompiledLambda {
    /**
     * @param {string} name - The name its procedures show as.
     * @param {Environment} env - The environment its unit runs in.
     * @param {boolean} rest - Whether it has a rest parameter.
     */
    constructor(name, env, rest) {
        this.name = name;
        this.env = env;
        this.rest = rest;
    }
}

/**
 * The lambda a procedure is a closure of, if it is one compiled code made
 * nested in another (`CompiledLambda`).
 * @param {*} x - A value.
 * @returns {CompiledLambda|undefined}
 */
export function compiledLambdaOf(x) {
    if (typeof x !== 'function') return undefined;
    const mark = x[SCHEME_PRIMITIVE];
    return mark instanceof CompiledLambda ? mark : undefined;
}

/**
 * Whether a value is a procedure compiled code is, in either of its
 * representations: one facing JavaScript over its fast form, as a unit's own
 * procedures and the function made for a nested one as it crosses into
 * JavaScript are (`$compiled`); or a fast form alone, as a procedure compiled
 * code makes nested in another is (`CompiledLambda`).
 * @param {*} x - A value.
 * @returns {boolean}
 */
export function isCompiledProcedure(x) {
    return typeof x === 'function' && (x.$compiled === true || x[SCHEME_PRIMITIVE] instanceof CompiledLambda);
}

/**
 * The function that faces JavaScript for a procedure compiled code made
 * nested in another: made the first time it is asked for, as a value crosses
 * into JavaScript (`schemeToJs` in js_interop.js), and kept on the procedure,
 * so that JavaScript sees one function for it. It is a procedure over the
 * fast form as `createCompiledProcedure` makes one for a unit's own
 * procedure, its plain call converting, and the fast form its raw entry, so
 * that Scheme handed it back calls the procedure, and takes it for the
 * procedure where it is converted back (`jsToScheme`).
 * @param {Function} fn - The procedure.
 * @param {CompiledLambda} lambda - Its lambda.
 * @returns {Function}
 */
export function facingFunction(fn, lambda) {
    let facing = fn[FACING_FUNCTION];
    if (facing === undefined) {
        facing = createCompiledProcedure(fn, lambda.env, lambda.rest);
        facing.$compiled = true;
        facing.$rest = lambda.rest;
        facing.schemeName = lambda.name;
        facing.toString = compiledProcedureText;
        fn[FACING_FUNCTION] = facing;
    }
    return facing;
}

/**
 * Where a procedure compiled code made nested in another keeps the function
 * that faces JavaScript for it, once made (`facingFunction`).
 * @type {symbol}
 */
const FACING_FUNCTION = Symbol('facing function');

/**
 * What a continuation is invoked with: nothing, one value, or several.
 * @param {Array<*>} args - The arguments it was called with.
 * @returns {*} The value.
 */
function continuationValue(args) {
    if (args.length === 0) return null;
    if (args.length === 1) return args[0];
    return new Values(args);
}

/**
 * Creates a callable Scheme continuation.
 * 
 * The returned function can be called directly from JavaScript and will
 * invoke the continuation, rewinding the Scheme stack appropriately.
 * 
 * @param {Array} fstack - The captured frame stack (will be copied).
 * @param {Interpreter} interpreter - The interpreter instance.
 * @returns {Function} A callable function representing the Scheme continuation.
 */
export function createContinuation(fstack, interpreter) {
    // Create the callable wrapper
    // Arguments entering Scheme from JavaScript are converted, as a closure's
    // are.
    const continuation = function (...jsArgs) {
        return interpreter.invokeContinuation(continuation, continuationValue(jsArgs.map(jsToScheme)), this);
    };

    // Attach marker and continuation data
    continuation[SCHEME_CONTINUATION] = true;
    continuation.fstack = [...fstack];  // Store a copy
    continuation.winds = windList.v;
    // For callers that hold Scheme values (`invokeWithSchemeValues`): a
    // property rather than an entry of its own, since a program may capture a
    // continuation at every call.
    continuation.interpreter = interpreter;

    // Custom toString for pretty-printing, one function for every continuation.
    continuation.toString = continuationText;

    return continuation;
}

/**
 * Creates the continuation of a capture a driver finished (`drive` in
 * unwind.js): a continuation like any other, but holding the driver and its
 * frames rather than a frame stack, which is made the first time the
 * interpreter invokes it (`nativeFrameStack`), and with an entry for callers
 * holding Scheme values -- the compiled code a driver runs -- that tries the
 * driver's jump first (`jumpIfDriving`). Made at every capture a driver
 * finishes, so it makes nothing more: a getter for the stack made `ctak`
 * slower than the interpreter's copies. With no interpreter -- a program
 * compiled ahead of time -- one not taken by a jump re-enters through a driver
 * of its own (`runAhead` in unwind.js).
 *
 * @param {Object} driver - The driver.
 * @param {Object|null} frames - Its frames, innermost first.
 * @param {Object|null} interpreter - The interpreter, or null if there is none.
 * @returns {Function} The continuation.
 */
export function createNativeContinuation(driver, frames, interpreter) {
    const continuation = function (...jsArgs) {
        const value = continuationValue(jsArgs.map(jsToScheme));
        if (interpreter !== null) return interpreter.invokeContinuation(continuation, value, this);
        travelTo(continuation);
        return driver.reenter(continuation, value);
    };
    continuation[SCHEME_CONTINUATION] = true;
    continuation.fstack = null;
    continuation.driver = driver;
    continuation.frames = frames;
    continuation.interpreter = interpreter;
    // The winds in force as it was captured, which invoking it goes back to
    // (`travelTo` with no interpreter, or `invokeContinuationFrom` under one).
    continuation.winds = windList.v;
    continuation.toString = continuationText;
    continuation[SCHEME_RAW_CALL] = (...args) => {
        const value = continuationValue(args);
        if (interpreter === null) {
            travelTo(continuation);
            jumpIfDriving(continuation, value);
            return driver.reenter(continuation, value);
        }
        if (windList.v === continuation.winds) {
            jumpIfDriving(continuation, value);
        }
        return invokeWithSchemeValues(continuation, args);
    };
    return continuation;
}

/**
 * How a continuation shows itself to JavaScript, as its `toString`.
 * @returns {string} Its text.
 */
function continuationText() {
    return '#<continuation>';
}

/**
 * Invokes a continuation with Scheme values, converting nothing: what compiled
 * code, a primitive and `callSchemeProcedure` do, where JavaScript's plain call
 * of the continuation converts its arguments.
 * @param {Function} continuation - The continuation.
 * @param {Array<*>} args - Scheme values.
 * @returns {*} What the run it is invoked in returns.
 */
function invokeWithSchemeValues(continuation, args) {
    return continuation.interpreter.invokeContinuation(continuation, continuationValue(args), undefined,
        { jsAutoConvert: 'raw' });
}

// =============================================================================
// Legacy Classes (Kept for reference and internal data access)
// =============================================================================

/**
 * Base class for all procedures.
 * @deprecated Use isSchemeClosure/isSchemeContinuation for type checking
 */
export class Procedure { }

/**
 * Closure data class - kept for backward compatibility and documentation.
 * 
 * @deprecated Closures are now created via createClosure() and are callable functions.
 *             Use isSchemeClosure() to check if a value is a Scheme closure.
 */
export class Closure extends Procedure {
    /**
     * @param {Array<string>} params - Parameter names.
     * @param {Executable} body - The body AST node.
     * @param {Environment} env - The captured lexical environment.
     * @param {string|null} restParam - Name of rest parameter, or null if none.
     */
    constructor(params, body, env, restParam = null) {
        super();
        this.params = params;
        this.body = body;
        this.env = env;
        this.restParam = restParam;
    }

    toString() {
        return "#<procedure>";
    }
}

/**
 * Continuation data class - kept for backward compatibility and documentation.
 * 
 * @deprecated Continuations are now created via createContinuation() and are callable functions.
 *             Use isSchemeContinuation() to check if a value is a Scheme continuation.
 */
export class Continuation {
    /**
     * @param {Array} fstack - The captured frame stack (copied).
     */
    constructor(fstack) {
        this.fstack = [...fstack];
    }

    toString() {
        return "#<continuation>";
    }
}

// =============================================================================
// Other Value Types
// =============================================================================

/**
 * TailCall "Thunk" for trampoline control flow.
 * Returned by primitives to request the interpreter to perform a tail call.
 */
export class TailCall {
    /**
     * @param {*} func - The target (Closure, AST node, etc.)
     * @param {Array} args - Arguments for the call.
     */
    constructor(func, args) {
        this.func = func;
        this.args = args;
    }
}

/**
 * A pending call, answered to a caller that may be compiled code: what a
 * primitive returns to have a call made in its place, and what compiled code
 * returns for a tail call it cannot make directly. It says so on the stack's
 * record (`compiledStack.unsettled` in unwind.js), which compiled code reads
 * after a call instead of testing every value's class.
 * @param {*} func - The target: a procedure, or an AST node to evaluate.
 * @param {*} args - Its arguments, or the environment of an AST node.
 * @returns {TailCall} The pending call.
 */
export function pendingCall(func, args) {
    compiledStack.unsettled = true;
    return new TailCall(func, args);
}

/**
 * Drives a value returned by a Scheme procedure to completion.
 *
 * A primitive that calls a Scheme procedure and then uses the result has to do
 * this first. A *compiled* procedure signals a tail call by returning a
 * `TailCall` instead of a value, so a primitive that treats what it gets back
 * as the answer is holding a promise to make a call, not the call's result.
 *
 * That is not a theoretical hazard. `call-with-input-file` read
 * `try { return proc(port); } finally { port.close(); }`, so when `proc` was
 * compiled and ended in a tail call, the port closed before the call ran and
 * the program failed with "port is closed" -- which is what the `read1`
 * benchmark did under the compiler tier while passing under the interpreter.
 *
 * A `TailCall` carrying an expression for the interpreter to evaluate --
 * what `call/cc` and the other control primitives answer with -- is evaluated
 * in a run of the interpreter in progress (`runPendingExpression`).
 *
 * @param {*} result - What the procedure returned.
 * @returns {*} The settled value.
 */
export function settleTailCalls(result) {
    if (!(result instanceof TailCall)) return result;
    // A primitive is the caller here, which could not receive the unwind that
    // moves compiled frames to the heap stack.
    const flush = suspendFlush();
    try {
        while (result instanceof TailCall) {
            result = typeof result.func === 'function'
                ? callWithSchemeValues(result.func, result.args || [])
                : runPendingExpression(result.func, result.args);
        }
    } finally {
        restoreFlush(flush);
    }
    return result;
}

/**
 * Evaluates the expression a pending call carries, for code that is not the
 * interpreter: compiled code stepping a call it was given, a driver of
 * compiled code, a primitive settling a tail call. Five primitives answer a
 * call with an expression for the interpreter rather than a value --
 * `call/cc` and `call-with-current-continuation`, `dynamic-wind`,
 * `call-with-values`, `with-exception-handler` and `eval`
 * (src/core/primitives/control.js, exception.js) -- since what they do is the
 * interpreter's: its frames, its handlers, its winds. A procedure that names
 * one is left interpreted, but one reached as a value, given to `map` or
 * applied, is called by compiled code all the same.
 *
 * It is evaluated in a run nested in the run in progress, as an interpreted
 * closure's raw entry runs its body: compiled code beneath may pass on a
 * continuation captured in it, which then holds its frames, and a JavaScript
 * caller beneath -- a primitive, with its frames kept from moving -- has the
 * run finish the capture.
 *
 * @param {Object} expression - The expression, an analyzed node.
 * @param {Object|null} env - The environment to evaluate it in, which only
 *   `eval`'s has; the global one otherwise.
 * @returns {*} Its value, a Scheme value, or the unwind sentinel.
 * @throws {SchemeError} If no run is in progress, as in a program built ahead
 *   of time, which has no interpreter.
 */
function runPendingExpression(expression, env) {
    const interpreter = innermostRun.v;
    if (interpreter === null) {
        throw new SchemeError('a control primitive was called as a value where no interpreter runs');
    }
    return interpreter.runWithSentinel(expression, methodReceiver.v,
        { jsAutoConvert: 'raw', compiledBoundary: true, env: env ?? undefined });
}

/**
 * Calls a Scheme procedure from JavaScript that holds Scheme values and wants
 * a Scheme value back, converting nothing either way: public, for any
 * JavaScript, and what the evaluator's hooks and the door into the compiler
 * (`src/compiler/lowering.js`) use. A procedure's plain call is exactly this
 * with `jsToScheme` on its arguments and `schemeToJsDeep` on its result
 * (`docs/Interoperability.md`).
 *
 * Otherwise it does what the plain call does. An interpreted closure or a
 * compiled procedure runs on the interpreter its environment belongs to, as
 * its plain call does, so pending tail calls run to a value, a recursion
 * deeper than the JavaScript stack moves to the interpreter's heap, and a
 * continuation captured inside works. Anything else -- a primitive, a
 * continuation, whose raw entry runs it on its own interpreter, or a function
 * of JavaScript's own -- is called directly, its pending tail calls run, with
 * compiled frames kept from moving to the heap beneath it, since the unwind
 * that moves them would come back here as its result.
 *
 * Called by the evaluator, the tier's Scheme therefore runs on the compiler's
 * own interpreter, never on the program's, so the program's debugger, which
 * can pause only that interpreter's run, never sees it.
 *
 * @param {Function} proc - A Scheme procedure.
 * @param {Array<*>} args - Scheme values.
 * @returns {*} Its result, a Scheme value.
 */
export function callSchemeProcedure(proc, args) {
    const lambda = proc.$compiled === true ? undefined : compiledLambdaOf(proc);
    const env = proc.$compiled === true ? proc.$environment
        : proc[SCHEME_CLOSURE] === true ? proc.env : lambda?.env;
    if (env !== undefined) {
        // A compiled procedure given as many arguments as it has parameters
        // is entered as its plain call enters it, a run started only if the
        // code needs one (`callCompiledEntry`); any other call is made by a
        // run, which checks its arguments and gathers a rest list.
        const compiled = proc.$compiled === true || lambda !== undefined;
        const rest = proc.$compiled === true ? proc.$rest : lambda?.rest;
        const raw = proc[SCHEME_RAW_CALL];
        if (compiled && !rest && typeof raw === 'function' && raw.length === args.length) {
            return interpreterOf(env).callCompiledEntry(raw, args, undefined, { jsAutoConvert: 'raw' });
        }
        const ast = new TailAppNode(new LiteralNode(proc), args.map((value) => new LiteralNode(value)));
        return interpreterOf(env).runWithSentinel(ast, undefined, { jsAutoConvert: 'raw' });
    }
    const flush = suspendFlush();
    try {
        return settleTailCalls(callWithSchemeValues(proc, args));
    } finally {
        restoreFlush(flush);
    }
}

/**
 * Calls a procedure with Scheme values, from code that holds them and is not
 * the interpreter: compiled code, a primitive settling a tail call.
 *
 * A function with a raw entry is called through it -- an interpreted closure
 * or a compiled procedure that way skips the conversions its JavaScript-facing
 * plain call makes. A function without one is a primitive, a continuation, or
 * JavaScript's own, and is called by `callForeign`.
 *
 * @param {Function} fn - The callee.
 * @param {Array<*>} args - Scheme values.
 * @returns {*} Its result, which may be a pending `TailCall`.
 */
export function callWithSchemeValues(fn, args) {
    const raw = fn[SCHEME_RAW_CALL];
    return raw !== undefined ? raw(...args) : callForeign(fn, args);
}

/**
 * Calls a function with no raw entry, from code holding Scheme values: a
 * continuation with its arguments unconverted (`invokeWithSchemeValues`), a
 * procedure marked `SCHEME_PRIMITIVE` directly, and a JavaScript function as
 * the interpreter calls one. Its arguments are converted to
 * JavaScript values throughout (`schemeToJsDeep`), an exact integer to a
 * number and a mutable string to the characters it holds, and its result back
 * one level, as `js-invoke` converts it: an integral number to an exact
 * integer -- always, as the interpreter converts both for the tail calls
 * compiled code hands it. Compiled frames may
 * not move to the heap while it runs, since a compiled procedure it calls back
 * would find no interpreter beneath it to finish the move.
 *
 * What a pending call carries in a callee's place may be an expression rather
 * than a function, one of the control primitives' (`runPendingExpression`);
 * its arguments are then the environment to evaluate it in, or null.
 *
 * @param {Function|Object} fn - The callee, or a pending call's expression.
 * @param {Array<*>|Object|null} args - Scheme values, or the expression's
 *   environment.
 * @returns {*} Its result.
 */
export function callForeign(fn, args) {
    if (typeof fn !== 'function') return runPendingExpression(fn, args);
    if (fn[SCHEME_CONTINUATION] === true) return invokeWithSchemeValues(fn, args);
    if (isSchemePrimitive(fn)) return fn(...args);
    const flush = suspendFlush();
    try {
        return jsToScheme(fn(...args.map((a) => schemeToJsDeep(a))));
    } finally {
        restoreFlush(flush);
    }
}

/**
 * Whether a function takes and returns Scheme values, so that a primitive
 * calling it should pass its arguments unconverted: an interpreted closure or
 * a compiled procedure, through its raw entry, or a function marked
 * `SCHEME_PRIMITIVE` -- a primitive, a `define-class` class, a procedure
 * compiled code made nested in another (`CompiledLambda`). A continuation is
 * excluded: its callable form is a JavaScript entry point that converts what it
 * is given.
 * @param {*} f - The value to check.
 * @returns {boolean}
 */
export function takesSchemeValues(f) {
    return typeof f === 'function' &&
        (f[SCHEME_CLOSURE] === true || Boolean(f[SCHEME_PRIMITIVE]) || f.$compiled === true);
}

/**
 * The receiver of the method call running: what `this` is to compiled code
 * (`thisAt` in src/compiler/runtime.js), as the THIS register is to the
 * interpreter. Each run of the interpreter sets it to its own for as long as
 * it runs, and so does each way JavaScript calls compiled code with a
 * receiver; each puts back what it found.
 * @type {{v: *}}
 */
export const methodReceiver = { v: undefined };

/**
 * The interpreter whose run is the innermost of the runs in progress, of any
 * interpreter, or null when none is: where a call into an interpreter that
 * joins the run in progress is made (`Interpreter.joinsRunInProgress`), and
 * where an expression a pending call carries is evaluated for code that is
 * not the interpreter (`runPendingExpression`). Code compiled code is running
 * for JavaScript counts as a run (`Interpreter.callCompiledEntry`), and an
 * asynchronous run is in progress across its waits, as its depth counts it.
 * Each run sets it for as long as it runs, and puts back what it found.
 * @type {{v: (Object|null)}}
 */
export const innermostRun = { v: null };

/**
 * The options of a call of compiled code made for a caller that holds Scheme
 * values (`Interpreter.callCompiledEntry`).
 * @type {Object}
 */
const SCHEME_VALUES = Object.freeze({ jsAutoConvert: 'raw' });

/**
 * Calls a procedure for which `takesSchemeValues` holds, from a primitive that
 * holds Scheme values, binding `this`. Nothing is converted in either
 * direction.
 * @param {Function} proc - The procedure.
 * @param {*} thisArg - The value `this` is bound to.
 * @param {Array} args - The arguments, as Scheme values.
 * @returns {*} The procedure's result, as a Scheme value.
 */
export function callSchemeMethod(proc, thisArg, args) {
    // Compiled -- made by compiled code, or a closure the tier compiled -- it
    // runs its compiled code, on the boundary JavaScript's calls of compiled
    // code use, so that a run of the interpreter finishes only what the code
    // cannot on the JavaScript stack, rather than every call being one.
    if (proc.$compiled === true) {
        return interpreterOf(proc.$environment).callHost()
            .callCompiledEntry(proc[SCHEME_RAW_CALL], args, thisArg, SCHEME_VALUES);
    }
    const method = proc[SCHEME_RAW_METHOD_CALL];
    if (method !== undefined) {
        return method(thisArg, args);
    }
    // A compiled procedure, through its raw entry, may return a pending tail
    // call rather than a value. It may not move its frames to the heap stack
    // beneath this JavaScript. What it reads as `this` is the receiver.
    const flush = suspendFlush();
    const receiver = methodReceiver.v;
    methodReceiver.v = thisArg;
    try {
        return settleTailCalls((proc[SCHEME_RAW_CALL] ?? proc).apply(thisArg, args));
    } finally {
        methodReceiver.v = receiver;
        restoreFlush(flush);
    }
}

/**
 * Thrown to unwind the JavaScript stack when invoking a Continuation.
 * This allows jumping across JS boundaries (e.g. inside js-eval).
 *
 * Not an Error: a control signal, as `CaptureUnwind` is, thrown at every
 * invocation of a continuation across JavaScript or compiled code. An Error
 * would capture a stack trace each time, which was half the time of compiled
 * `ctak` (benchmarks/r7rs/src/ctak.scm).
 */
export class ContinuationUnwind {
    /**
     * @param {Array} registers - The register state to restore.
     * @param {boolean} isReturn - True if this is a value return, false for tail call.
     * @param {Function} [continuation] - The continuation invoked, which a
     *   run whose own frames it holds invokes again there (`run`).
     * @param {Array<*>} [args] - What it was invoked with.
     * @param {Array} [target] - Its frame stack, sentinels and all.
     */
    constructor(registers, isReturn = false, continuation = null, args = [], target = []) {
        this.name = 'ContinuationUnwind';
        this.registers = registers;
        this.isReturn = isReturn;
        this.continuation = continuation;
        this.args = args;
        this.target = target;
    }
}

/**
 * Multiple Values wrapper.
 * Used by `values` and `call-with-values` to pass multiple return values.
 * 
 * In R7RS, (values 1 2 3) returns a "multiple values" object.
 * call-with-values unpacks it and applies to the consumer.
 */
export class Values {
    /**
     * @param {Array} values - The array of values being returned.
     */
    constructor(values) {
        this.values = values;
    }

    /**
     * Get the first value (used in single-value contexts and JS interop).
     * @returns {*} The first value, or undefined if empty.
     */
    first() {
        return this.values[0];
    }

    /**
     * Get all values as an array.
     * @returns {Array}
     */
    toArray() {
        return this.values;
    }

    toString() {
        return `#<values: ${this.values.length} values>`;
    }
}

/**
 * No values, as `(values)` returns them: a consumer of them is given no
 * arguments, and a REPL shows nothing for them, as for the unspecified value.
 * @type {Values}
 */
export const NO_VALUES = new Values(Object.freeze([]));
