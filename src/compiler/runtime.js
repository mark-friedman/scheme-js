/**
 * @fileoverview Runtime support for compiled Scheme procedures.
 *
 * Deliberately thin. Compiled code uses the interpreter's own value
 * representation and its own primitives, so there is no parallel runtime to
 * keep in step: a `Cons` is a `Cons`, an exact integer is a `BigInt`, and `+`
 * is the same function the interpreter calls.
 *
 * There *is* one conversion at the boundary, and getting it wrong silently
 * corrupted ten benchmarks. An interpreted closure is a callable
 * JavaScript function whose wrapper exists for JavaScript callers, so calling
 * it the ordinary way converts values as if they were leaving Scheme. `invoke`
 * below is how compiled code avoids that.
 */

import {
  TailCall, pendingCall, Values, SCHEME_PRIMITIVE, SCHEME_RAW_CALL, callWithSchemeValues, callForeign, createCompiledProcedure,
  compiledProcedureText, CompiledLambda,
  createNativeContinuation, callSchemeProcedure, methodReceiver, interpreterOf,
  takesSchemeValues, callSchemeMethod
} from '../core/interpreter/values.js';
import { schemeToJsDeep, jsToScheme } from '../core/interpreter/js_interop.js';
// The capture protocol belongs to the interpreter, which owns what a
// continuation is; this module only makes it reachable from generated code.
import {
  UNWIND, reify, beginCompiledCapture, beginFlush, compiledStack, suspendForPrimitive, suspendFlush, restoreFlush,
  CAPTURE_UNDER_PRIMITIVE, runAhead as runAheadWith, escaping, EscapeToken, takeEscape, saveRegion, isEscapeJump,
  escapeLeaver, windList, handlerList, errorRaiser, hasHandlerAbove
} from '../core/interpreter/unwind.js';
import { raisedValue } from '../core/interpreter/ast_nodes.js';
import {
  SchemeError, SchemeApplicationError, SchemeArityError, SchemeUnboundError, SchemeTypeError
} from '../core/interpreter/errors.js';
import { assertProcedure } from '../core/interpreter/type_check.js';
import { Cons } from '../core/interpreter/cons.js';
import { Complex } from '../core/primitives/complex.js';
import { Rational } from '../core/primitives/rational.js';
import { EOF_OBJECT } from '../core/primitives/io/ports.js';
// Kept by the interpreter, which sees every binding write; generated code only
// reads a cell, once per inlined primitive.
import { primitiveCell } from '../core/interpreter/primitive_bindings.js';
import {
  Flonum, inexactReal, heldDouble, addNumbers, subNumbers, mulNumbers, addReals, subReals, mulReals,
  lessReals, lessEqualReals, equalReals
} from '../core/interpreter/number_representation.js';
import { bitAnd2, bitIor2, bitXor2, bitSet2 } from '../extras/primitives/bitwise.js';
export { Flonum, inexactReal } from '../core/interpreter/number_representation.js';
export { bitAnd2 as bitAnd, bitIor2 as bitIor, bitXor2 as bitXor, bitSet2 as bitSet };
// What compiled code makes `call-with-values` of (`lower-call-with-values` in
// ir.scm): the primitives themselves, whatever the environment the code runs
// in binds under their names.
export { applyProcedure, valuesToList } from '../core/primitives/apply.js';
import { applyProcedure } from '../core/primitives/apply.js';

export { TailCall, Cons, Values, SCHEME_RAW_CALL, SCHEME_PRIMITIVE, UNWIND, reify, SchemeError, primitiveCell, callForeign };
// What generated code tests a value against, for the inline expansions of the
// character procedures and the type predicates ("Characters, and what a value
// is" in inline.scm).
export { Char, makeChar } from '../core/primitives/char_class.js';
// What `real-part`, `imag-part`, `number?`, `real?`, and `eof-object?` test a value against, inline.
export { Complex, Rational, EOF_OBJECT };
export { Symbol as SchemeSymbol } from '../core/interpreter/symbol.js';
export { SchemeString } from '../core/primitives/string_class.js';
// What a record's accessor and modifier carry, and what reading and writing a
// field does with a number, for compiled code that reads and writes the field
// itself ("Records" in emit.scm).
export { RECORD_READS, RECORD_WRITES, RECORD_TESTS, RECORD_MAKES, RECORD_TYPE } from '../core/primitives/record.js';
export { storedToScheme, noteSchemeStore } from '../core/interpreter/js_interop.js';
// What a value stored in a JavaScript object's property inline is made
// ("JavaScript objects" in inline.scm).
export { storable } from '../extras/primitives/interop.js';

// =============================================================================
// A way back to the interpreter, for the REPL's debugger
// =============================================================================
//
// While the tier compiles for DevTools, a procedure compiled code makes, which
// has no interpreted closure behind it, asks on entry whether the REPL's
// debugger runs it interpreted, and if so runs as a closure made from the
// lambda it came from (`way-back` in src/compiler/emit.scm). The closure is
// made by `closureOver` in src/core/interpreter/assembler.js, which the
// runtime the tier's code is given carries (`instantiate` in host.js): a
// program built ahead of time, whose runtime this is too, carries no
// interpreter, and never compiles for DevTools.

/**
 * What the debugger of the interpreter an environment belongs to last said of
 * which compiled procedures run interpreted (`Interpreter.debugCell`).
 * @param {Object} env - The environment a unit's code runs in.
 * @returns {{which: (boolean|Function), generation: number}}
 */
export function debuggingCell(env) {
  return interpreterOf(env).debugCell;
}

/**
 * Whether the code the tier compiled in an environment's interpreter with an
 * imported primitive taken for the primitive runs as interpreted closures
 * (`Interpreter.fallbackCell`), which each such procedure asks on entry, as
 * `way-back` in src/compiler/emit.scm writes it.
 * @param {Object} env - The environment a unit's code runs in.
 * @returns {{which: boolean, generation: number}}
 */
export function fallbackCell(env) {
  return interpreterOf(env).fallbackCell;
}

/**
 * The interpreted closure a compiled procedure is to run as, while the
 * debugger runs it so, or null. The closure is made the first time it is
 * asked for, and whether the debugger chooses it asked again only when what
 * the debugger said has changed.
 * @param {Function} procedure - The compiled procedure.
 * @param {{which: (boolean|Function), generation: number}} cell - The
 *   debugger's choice (`debuggingCell`).
 * @param {function(): Function} make - Makes the closure (`closureOver` in
 *   src/core/interpreter/assembler.js).
 * @returns {Function|null}
 */
export function wayBack(procedure, cell, make) {
  let back = procedure.$back;
  if (back === undefined) {
    back = { closure: make(), generation: -1, interpreted: false };
    procedure.$back = back;
  }
  if (back.generation !== cell.generation) {
    back.generation = cell.generation;
    const which = cell.which;
    back.interpreted = which === true
      || (typeof which === 'function' && callSchemeProcedure(which, [back.closure]) !== false);
  }
  return back.interpreted ? back.closure : null;
}

/**
 * Reports a capture beneath a redefined inlined primitive.
 *
 * An inline expansion is not a call site the resumable form splits at, so there
 * is no point for the frame to resume from. Only reachable when the guarded
 * binding has been replaced by something that captures.
 *
 * A function rather than a thrown literal at each site because the message is
 * long and there are hundreds of sites: inlining it accounted for a fifth of
 * the generated standard library.
 *
 * @returns {void}
 * @throws {SchemeError} Always.
 */
export function captureUnderPrimitive() {
  throw new SchemeError(CAPTURE_UNDER_PRIMITIVE);
}

/**
 * Calls whatever a primitive's name is bound to now, from an inline expansion
 * whose fast path does not apply.
 *
 * Reached when the binding is no longer the primitive that was inlined, so it
 * may be anything at all -- including an interpreted closure, whose plain call
 * signature converts Scheme values as if they were leaving Scheme, and which
 * may return a pending tail call; hence `invoke` and `settle`. Also reached
 * when the operands are outside the fast path, with the primitive itself.
 *
 * A redefinition that captures a continuation has nowhere to resume: an inline
 * expansion is not a call site the resumable form splits at. The check for
 * that lives here, on the slow path, rather than after every expansion, where
 * it was a statement per inlined primitive that the fast path never needed.
 *
 * The binding may have been redefined to something that is not a procedure at
 * all, which is reported as the interpreter reports it.
 *
 * @param {Function} fn - The name's current binding.
 * @param {Array<*>} args - Scheme values.
 * @returns {*} The call's value.
 * @throws {SchemeError} If a continuation was captured beneath it.
 * @throws {SchemeApplicationError} If the binding is not a procedure.
 */
export function callBinding(fn, args) {
  if (typeof fn !== 'function') notAProcedure(fn);
  // No resume point, so compiled code beneath may not move its frames either,
  // and a continuation captured beneath is refused.
  const saved = suspendForPrimitive();
  let value;
  try {
    value = settle(invoke(fn, args));
  } finally {
    restoreFlush(saved);
  }
  if (value === UNWIND) captureUnderPrimitive();
  return value;
}

// ============================================================================
// JavaScript methods and constructors, called inline
// ============================================================================

// `(o.m a ...)`, with the method named in the code, reads the method at a site
// of its own and calls it here, and `(js-new C a ...)` constructs here
// ("JavaScript objects" in src/compiler/inline.scm): one function for each
// count of arguments, so that none is passed in an array, doing what
// `js-invoke` and `js-new` do (src/extras/primitives/interop.js). A
// JavaScript function's arguments are converted out of Scheme throughout and
// its result one level back in, a constructed object is not converted, and
// compiled frames may not move to the heap while it runs, since a compiled
// procedure it calls back would find no interpreter beneath it to finish the
// move. A Scheme procedure stored as a method -- a `define-class` method --
// is Scheme calling Scheme, and gets its arguments as they are; one compiled
// is called as compiled code calls a compiled procedure (`settleMethod`), so
// that each call is a call site of the caller's, which may suspend there
// (`emit-guarded-inline!` in src/compiler/emit.scm).

/**
 * An argument for a JavaScript function, converted (`schemeToJsDeep`), with
 * a number, a string literal and a boolean, which cross as they are, asked
 * about here, where V8 inlines the question.
 * @param {*} value - A Scheme value.
 * @returns {*} The JavaScript value.
 */
function jsArgument(value) {
  return typeof value === 'number' || typeof value === 'string' || typeof value === 'boolean'
    ? value : schemeToJsDeep(value);
}

/**
 * A method that is no JavaScript function: a Scheme procedure, called with
 * the receiver and its arguments as they are; anything else, the error
 * `js-invoke` signals.
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @param {Array<*>} args - The arguments, Scheme values.
 * @returns {*} The method's value.
 */
function schemeMethod(object, method, args) {
  if (typeof method !== 'function') throw new SchemeTypeError('js-invoke', 2, 'function', method);
  return callSchemeMethod(method, object, args);
}

/**
 * The entry compiled code calls a method by directly, if the method is a
 * procedure compiled code is: the raw entry of one facing JavaScript -- a
 * `define-class` method the tier compiled -- or the fast form alone of one
 * compiled code made nested in another -- a method of a class defined in
 * compiled code, as a program built ahead of time defines its classes. Each
 * takes Scheme values.
 * @param {*} method - What the method's property holds.
 * @returns {Function|undefined} The entry, or undefined for anything else.
 */
function compiledEntry(method) {
  if (typeof method !== 'function') return undefined;
  if (method.$compiled === true) return method[SCHEME_RAW_CALL];
  return method[SCHEME_PRIMITIVE] instanceof CompiledLambda ? method : undefined;
}

/**
 * The room the helpers calling a method compiled code is take (`invoke0`
 * and `schemeInvoke0`, and the rest), in slots: their frames lie between the
 * caller's and the method's on JavaScript's stack, and a recursion through
 * methods makes them at every level, which the room has to count or it is
 * spent only after the stack is.
 * @type {number}
 */
const METHOD_CALL_ROOM = 24;

/**
 * What a method compiled code is (`$compiled`) answers, called from compiled
 * code by its raw entry with the receiver set (each `invokeN`): its pending
 * tail calls made, each with the room the helper left, as the caller's own
 * call site would make them, so that what they read as `this` is the method's
 * receiver too, as it is where the interpreter runs the method; and its value,
 * or the signal of a capture or a move, which the caller joins. Called this
 * way the method takes its frame from the room the caller left, and a
 * recursion through methods moves its frames to the heap as one through
 * procedures does; through the boundary JavaScript's calls of compiled code
 * use, each call started with the whole room again, and such a recursion
 * filled JavaScript's stack a few thousand calls deep.
 * @param {*} result - What the raw entry returned.
 * @param {number} room - The room the caller left (`stack`), less the
 *   helper's own (`METHOD_CALL_ROOM`).
 * @returns {*} The value, or `UNWIND`.
 */
function settleMethod(result, room) {
  while (result instanceof TailCall) {
    compiledStack.room = room;
    result = invoke(result.func, result.args);
  }
  return result;
}

/**
 * Calls a method that takes Scheme values, with no arguments: a compiled
 * procedure by its entry (`compiledEntry`), with the receiver set and its
 * frame taken from the caller's room (`settleMethod`); anything else as
 * `js-invoke` calls it (`schemeMethod`). Apart from its `invoke`: written
 * inside it, it made each call of a JavaScript method of two arguments 1.4
 * ns slower, 10.6 to 12.1 (`run_codegen.js`'s `interop` group).
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @returns {*} The method's value, or `UNWIND`.
 */
function schemeInvoke0(object, method) {
  const entry = compiledEntry(method);
  if (entry === undefined) return schemeMethod(object, method, []);
  const receiver = methodReceiver.v, room = compiledStack.room - METHOD_CALL_ROOM;
  methodReceiver.v = object;
  compiledStack.room = room;
  try {
    return settleMethod(entry(), room);
  } finally {
    methodReceiver.v = receiver;
  }
}

/**
 * Calls a method that takes Scheme values, with one argument, as
 * `schemeInvoke0` calls one with none.
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @param {*} a - The argument, a Scheme value.
 * @returns {*} The method's value, or `UNWIND`.
 */
function schemeInvoke1(object, method, a) {
  const entry = compiledEntry(method);
  if (entry === undefined) return schemeMethod(object, method, [a]);
  const receiver = methodReceiver.v, room = compiledStack.room - METHOD_CALL_ROOM;
  methodReceiver.v = object;
  compiledStack.room = room;
  try {
    return settleMethod(entry(a), room);
  } finally {
    methodReceiver.v = receiver;
  }
}

/**
 * Calls a method that takes Scheme values, with two arguments, as
 * `schemeInvoke0` calls one with none.
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @returns {*} The method's value, or `UNWIND`.
 */
function schemeInvoke2(object, method, a, b) {
  const entry = compiledEntry(method);
  if (entry === undefined) return schemeMethod(object, method, [a, b]);
  const receiver = methodReceiver.v, room = compiledStack.room - METHOD_CALL_ROOM;
  methodReceiver.v = object;
  compiledStack.room = room;
  try {
    return settleMethod(entry(a, b), room);
  } finally {
    methodReceiver.v = receiver;
  }
}

/**
 * Calls a method that takes Scheme values, with three arguments, as
 * `schemeInvoke0` calls one with none.
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @returns {*} The method's value, or `UNWIND`.
 */
function schemeInvoke3(object, method, a, b, c) {
  const entry = compiledEntry(method);
  if (entry === undefined) return schemeMethod(object, method, [a, b, c]);
  const receiver = methodReceiver.v, room = compiledStack.room - METHOD_CALL_ROOM;
  methodReceiver.v = object;
  compiledStack.room = room;
  try {
    return settleMethod(entry(a, b, c), room);
  } finally {
    methodReceiver.v = receiver;
  }
}

/**
 * Calls a method that takes Scheme values, with four arguments, as
 * `schemeInvoke0` calls one with none.
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @param {*} d - The fourth.
 * @returns {*} The method's value, or `UNWIND`.
 */
function schemeInvoke4(object, method, a, b, c, d) {
  const entry = compiledEntry(method);
  if (entry === undefined) return schemeMethod(object, method, [a, b, c, d]);
  const receiver = methodReceiver.v, room = compiledStack.room - METHOD_CALL_ROOM;
  methodReceiver.v = object;
  compiledStack.room = room;
  try {
    return settleMethod(entry(a, b, c, d), room);
  } finally {
    methodReceiver.v = receiver;
  }
}

/**
 * Calls a method that takes Scheme values, with five arguments, as
 * `schemeInvoke0` calls one with none.
 * @param {*} object - The receiver.
 * @param {*} method - What its property holds.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @param {*} d - The fourth.
 * @param {*} e - The fifth.
 * @returns {*} The method's value, or `UNWIND`.
 */
function schemeInvoke5(object, method, a, b, c, d, e) {
  const entry = compiledEntry(method);
  if (entry === undefined) return schemeMethod(object, method, [a, b, c, d, e]);
  const receiver = methodReceiver.v, room = compiledStack.room - METHOD_CALL_ROOM;
  methodReceiver.v = object;
  compiledStack.room = room;
  try {
    return settleMethod(entry(a, b, c, d, e), room);
  } finally {
    methodReceiver.v = receiver;
  }
}

/**
 * Calls a method of no arguments.
 * @param {*} object - The receiver.
 * @param {*} method - Its method, read by the caller.
 * @returns {*} The method's value, as a Scheme value, or `UNWIND` from a
 *   compiled method.
 */
export function invoke0(object, method) {
  if (typeof method !== 'function' || takesSchemeValues(method)) return schemeInvoke0(object, method);
  const flush = suspendFlush();
  try {
    return jsToScheme(method.call(object));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Calls a method of one argument.
 * @param {*} object - The receiver.
 * @param {*} method - Its method, read by the caller.
 * @param {*} a - The argument, a Scheme value.
 * @returns {*} The method's value, as a Scheme value, or `UNWIND` from a
 *   compiled method.
 */
export function invoke1(object, method, a) {
  if (typeof method !== 'function' || takesSchemeValues(method)) return schemeInvoke1(object, method, a);
  const flush = suspendFlush();
  try {
    return jsToScheme(method.call(object, jsArgument(a)));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Calls a method of two arguments.
 * @param {*} object - The receiver.
 * @param {*} method - Its method, read by the caller.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @returns {*} The method's value, as a Scheme value, or `UNWIND` from a
 *   compiled method.
 */
export function invoke2(object, method, a, b) {
  if (typeof method !== 'function' || takesSchemeValues(method)) return schemeInvoke2(object, method, a, b);
  const flush = suspendFlush();
  try {
    return jsToScheme(method.call(object, jsArgument(a), jsArgument(b)));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Calls a method of three arguments.
 * @param {*} object - The receiver.
 * @param {*} method - Its method, read by the caller.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @returns {*} The method's value, as a Scheme value, or `UNWIND` from a
 *   compiled method.
 */
export function invoke3(object, method, a, b, c) {
  if (typeof method !== 'function' || takesSchemeValues(method)) return schemeInvoke3(object, method, a, b, c);
  const flush = suspendFlush();
  try {
    return jsToScheme(method.call(object, jsArgument(a), jsArgument(b), jsArgument(c)));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Calls a method of four arguments.
 * @param {*} object - The receiver.
 * @param {*} method - Its method, read by the caller.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @param {*} d - The fourth.
 * @returns {*} The method's value, as a Scheme value, or `UNWIND` from a
 *   compiled method.
 */
export function invoke4(object, method, a, b, c, d) {
  if (typeof method !== 'function' || takesSchemeValues(method)) return schemeInvoke4(object, method, a, b, c, d);
  const flush = suspendFlush();
  try {
    return jsToScheme(method.call(object, jsArgument(a), jsArgument(b), jsArgument(c), jsArgument(d)));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Calls a method of five arguments.
 * @param {*} object - The receiver.
 * @param {*} method - Its method, read by the caller.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @param {*} d - The fourth.
 * @param {*} e - The fifth.
 * @returns {*} The method's value, as a Scheme value, or `UNWIND` from a
 *   compiled method.
 */
export function invoke5(object, method, a, b, c, d, e) {
  if (typeof method !== 'function' || takesSchemeValues(method)) return schemeInvoke5(object, method, a, b, c, d, e);
  const flush = suspendFlush();
  try {
    return jsToScheme(method.call(object, jsArgument(a), jsArgument(b), jsArgument(c), jsArgument(d), jsArgument(e)));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Constructs with no arguments.
 * @param {Function} constructor - The class or constructor function.
 * @returns {Object} The object made.
 */
export function construct0(constructor) {
  const flush = suspendFlush();
  try {
    return new constructor();
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Constructs with one argument.
 * @param {Function} constructor - The class or constructor function.
 * @param {*} a - The argument, a Scheme value.
 * @returns {Object} The object made.
 */
export function construct1(constructor, a) {
  const flush = suspendFlush();
  try {
    return new constructor(jsArgument(a));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Constructs with two arguments.
 * @param {Function} constructor - The class or constructor function.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @returns {Object} The object made.
 */
export function construct2(constructor, a, b) {
  const flush = suspendFlush();
  try {
    return new constructor(jsArgument(a), jsArgument(b));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Constructs with three arguments.
 * @param {Function} constructor - The class or constructor function.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @returns {Object} The object made.
 */
export function construct3(constructor, a, b, c) {
  const flush = suspendFlush();
  try {
    return new constructor(jsArgument(a), jsArgument(b), jsArgument(c));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Constructs with four arguments.
 * @param {Function} constructor - The class or constructor function.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @param {*} d - The fourth.
 * @returns {Object} The object made.
 */
export function construct4(constructor, a, b, c, d) {
  const flush = suspendFlush();
  try {
    return new constructor(jsArgument(a), jsArgument(b), jsArgument(c), jsArgument(d));
  } finally {
    restoreFlush(flush);
  }
}

/**
 * Constructs with five arguments.
 * @param {Function} constructor - The class or constructor function.
 * @param {*} a - The first argument, a Scheme value.
 * @param {*} b - The second.
 * @param {*} c - The third.
 * @param {*} d - The fourth.
 * @param {*} e - The fifth.
 * @returns {Object} The object made.
 */
export function construct5(constructor, a, b, c, d, e) {
  const flush = suspendFlush();
  try {
    return new constructor(jsArgument(a), jsArgument(b), jsArgument(c), jsArgument(d), jsArgument(e));
  } finally {
    restoreFlush(flush);
  }
}

// ============================================================================
// Inline arithmetic and comparison
// ============================================================================

// Each is a binary arithmetic or comparison primitive for an inline
// expansion, whose guard has established that the name is still bound to the
// primitive, called where the inline code does not apply: two JavaScript
// numbers, or any operand held as a number or a Flonum -- an inexact integer,
// boxed (src/core/interpreter/number_representation.js) -- taken directly, the
// result of arithmetic with a box inexact and boxed if it is an integer. Each
// is small, so that V8 inlines it where it is called, and hands anything else
// -- a BigInt, a rational, a complex, a wrong type -- to `otherwise`, which is
// not inlined. Each is written out, rather than made by one function from the
// operation, so that each call of an operation is a call site of its own.

/**
 * @typedef {Object} SlowPath
 * @property {string} name - The primitive's name.
 * @property {function(*, *): *} op - The operation on two reals held as
 *   numbers, BigInts or Flonums, `undefined` where it does not apply.
 * @property {function(*, *): *|null} complex - The operation on two inexact
 *   complex numbers, `undefined` where it does not apply, or null.
 * @property {Function|null} primitive - The primitive, once found.
 */

/**
 * An operation's way for `otherwise`. The primitive is found by its name the
 * first time it is needed, and kept: found on every call, it cost
 * arithmetic on complex numbers (benchmarks/r7rs/src/mbrotZ.scm) an eighth
 * of its time.
 * @param {string} name - The primitive's name.
 * @param {function(*, *): *} op - The operation on two reals.
 * @param {function(*, *): *|null} [complex=null] - The operation on two
 *   inexact complex numbers.
 * @returns {SlowPath}
 */
function slowPath(name, op, complex = null) {
  return { name, op, complex, primitive: null };
}

// Two inexact complex numbers, whose parts are doubles, are combined here, as
// the tower combines them (`complexAdd` and the rest in
// src/core/primitives/math.js), rather than through the primitive: `*` on two
// passed through the variadic primitive, the conversions to the tower's
// representation and back, and its tests of what each operand is, and
// `benchmarks/r7rs/src/mbrotZ.scm` spent most of its time on that path. An
// operand that is anything else -- an exact complex, a real -- goes to the
// primitive, where exactness decides the result.

/**
 * Whether two values are both inexact complex numbers.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {boolean}
 */
function inexactComplexes(a, b) {
  return a instanceof Complex && b instanceof Complex && a.exact === false && b.exact === false;
}

/**
 * The sum of two inexact complex numbers, or `undefined`.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {Complex|undefined}
 */
function addComplex(a, b) {
  return inexactComplexes(a, b) ? new Complex(a.real + b.real, a.imag + b.imag, false) : undefined;
}

/**
 * The difference of two inexact complex numbers, or `undefined`.
 * @param {*} a - The minuend.
 * @param {*} b - The subtrahend.
 * @returns {Complex|undefined}
 */
function subComplex(a, b) {
  return inexactComplexes(a, b) ? new Complex(a.real - b.real, a.imag - b.imag, false) : undefined;
}

/**
 * The product of two inexact complex numbers, (a+bi)(c+di) = (ac-bd) +
 * (ad+bc)i, or `undefined`.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {Complex|undefined}
 */
function mulComplex(a, b) {
  return inexactComplexes(a, b)
    ? new Complex(a.real * b.real - a.imag * b.imag, a.real * b.imag + a.imag * b.real, false)
    : undefined;
}

const ADD = slowPath('+', addReals, addComplex);
const SUB = slowPath('-', subReals, subComplex);
const MUL = slowPath('*', mulReals, mulComplex);
const LT = slowPath('<', lessReals);
const GT = slowPath('>', (a, b) => lessReals(b, a));
const LE = slowPath('<=', lessEqualReals);
const GE = slowPath('>=', (a, b) => lessEqualReals(b, a));
const NUM_EQ = slowPath('=', equalReals);
let divPrimitive = null;
let minPrimitive = null;
let maxPrimitive = null;

/**
 * `/` of two operands: divides inexact reals directly as doubles and delegates
 * exact fractions, BigInts, complexes, and errors to the `/` primitive.
 * @param {*} a - Dividend.
 * @param {*} b - Divisor.
 * @returns {*}
 */
export function div(a, b) {
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) {
    if ((typeof a === 'number' && !Number.isInteger(a)) ||
        (typeof b === 'number' && !Number.isInteger(b)) ||
        typeof a !== 'number' || typeof b !== 'number') {
      return inexactReal(x / y);
    }
    if (y !== 0 && x % y === 0) return (x / y) + 0;
  }
  return (divPrimitive ?? (divPrimitive = primitiveCell('/').primitive))(a, b);
}

/**
 * `min` of two operands, preserving R7RS exactness contagion and NaN.
 * @param {*} a - One operand.
 * @param {*} b - The other.
 * @returns {*}
 */
export function min2(a, b) {
  if (typeof a === 'number' && typeof b === 'number') {
    if (Number.isInteger(a) && Number.isInteger(b)) return a < b ? a : b;
    return inexactReal(Math.min(a, b));
  }
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return inexactReal(Math.min(x, y));
  return (minPrimitive ?? (minPrimitive = primitiveCell('min').primitive))(a, b);
}

/**
 * `max` of two operands, preserving R7RS exactness contagion and NaN.
 * @param {*} a - One operand.
 * @param {*} b - The other.
 * @returns {*}
 */
export function max2(a, b) {
  if (typeof a === 'number' && typeof b === 'number') {
    if (Number.isInteger(a) && Number.isInteger(b)) return a > b ? a : b;
    return inexactReal(Math.max(a, b));
  }
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return inexactReal(Math.max(x, y));
  return (maxPrimitive ?? (maxPrimitive = primitiveCell('max').primitive))(a, b);
}

/**
 * Rounds an inexact JS double to the nearest even integer (R7RS §6.2.6) and
 * returns the Scheme inexact real representation.
 * @param {number} x - Non-integral double.
 * @returns {number|Flonum}
 */
export function roundDouble(x) {
  const r = Math.round(x);
  return inexactReal(r - x === 0.5 && r % 2 !== 0 ? r - 1 : r);
}

/**
 * An operation on two operands that are not both held as numbers or Flonums:
 * a real held as a BigInt (`addReals` and the rest), two inexact complex
 * numbers, and otherwise the primitive, so that every error is its own.
 * @param {SlowPath} slow - The operation.
 * @param {*} a - One operand.
 * @param {*} b - The other.
 * @returns {*}
 */
function otherwise(slow, a, b) {
  if (slow.complex !== null) {
    const z = slow.complex(a, b);
    if (z !== undefined) return z;
  }
  const r = slow.op(a, b);
  if (r !== undefined) return r;
  return (slow.primitive ?? (slow.primitive = primitiveCell(slow.name).primitive))(a, b);
}

/**
 * `+` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function add(a, b) {
  if (typeof a === 'number' && typeof b === 'number') return addNumbers(a, b);
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return inexactReal(x + y);
  return otherwise(ADD, a, b);
}

/**
 * `-` of two operands.
 * @param {*} a - The minuend.
 * @param {*} b - The subtrahend.
 * @returns {*}
 */
export function sub(a, b) {
  if (typeof a === 'number' && typeof b === 'number') return subNumbers(a, b);
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return inexactReal(x - y);
  return otherwise(SUB, a, b);
}

/**
 * `*` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function mul(a, b) {
  if (typeof a === 'number' && typeof b === 'number') return mulNumbers(a, b);
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return inexactReal(x * y);
  return otherwise(MUL, a, b);
}

/**
 * `<` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function lt(a, b) {
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return x < y;
  return otherwise(LT, a, b);
}

/**
 * `>` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function gt(a, b) {
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return x > y;
  return otherwise(GT, a, b);
}

/**
 * `<=` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function le(a, b) {
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return x <= y;
  return otherwise(LE, a, b);
}

/**
 * `>=` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function ge(a, b) {
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return x >= y;
  return otherwise(GE, a, b);
}

/**
 * `=` of two operands.
 * @param {*} a - One.
 * @param {*} b - The other.
 * @returns {*}
 */
export function numEq(a, b) {
  const x = heldDouble(a), y = heldDouble(b);
  if (x !== undefined && y !== undefined) return x === y;
  return otherwise(NUM_EQ, a, b);
}

/**
 * A tail call a call site does not make directly (see `stack`), returned
 * to the trampoline.
 *
 * A callee that is not a function is not a procedure, and is reported here as
 * the interpreter reports it. Returned as a `TailCall`, it would reach a
 * trampoline that takes a `TailCall` of something other than a function for an
 * expression to evaluate, and fail with a message about the interpreter's
 * internals -- "ctl.step is not a function".
 *
 * @param {*} callee - What is called.
 * @param {Array<*>} args - Scheme values.
 * @returns {TailCall} The pending call.
 * @throws {SchemeApplicationError} If the callee is not a procedure.
 */
export function tailCall(callee, args) {
  if (typeof callee !== 'function') notAProcedure(callee);
  return pendingCall(callee, args);
}

/**
 * Reports a call to a value that is not a procedure, as the interpreter does.
 *
 * Where generated code wants a call's value it tests the callee first,
 * because calling what is not a function makes JavaScript report the
 * temporary that held it -- "$t0 is not a function" -- and calling the empty
 * list, which is `null`, fails before that, reading its raw entry.
 *
 * @param {*} callee - What was called.
 * @returns {never}
 * @throws {SchemeApplicationError} Always.
 */
export function notAProcedure(callee) {
  throw new SchemeApplicationError(callee);
}

/**
 * Reports an operand of `call-with-values` that is not a procedure, as the
 * primitive reports it, for compiled code, which calls the producer and
 * applies the consumer itself (`lower-call-with-values` in
 * src/compiler/ir.scm). Generated code tests the operand first
 * (`emit-argument-check!` in src/compiler/emit.scm) and calls this only for
 * one that is not a function.
 * @param {*} value - The operand.
 * @param {number} position - Which operand: 1 the producer, 2 the consumer.
 * @returns {Function} The operand, where it is a procedure.
 * @throws {SchemeTypeError} If it is not a procedure.
 */
export function callWithValuesArgument(value, position) {
  return assertProcedure('call-with-values', position, value);
}

/**
 * The one value a producer returned, for compiled code that runs a consumer
 * of one parameter, written in place, where it is written
 * (`lower-values-in-place` in src/compiler/ir.scm). A producer of any other
 * number of values returns a `Values` -- `values` of one value is the value
 * -- so a `Values` here is always the wrong number, reported as applying the
 * consumer to them would report it. A consumer written in place is a lambda
 * the expander names "anonymous".
 * @param {*} result - What the producer returned.
 * @returns {*} The value.
 * @throws {SchemeArityError} If the producer returned none or several.
 */
export function singleValue(result) {
  if (result instanceof Values) wrongArity('anonymous', 1, false, result.values.length);
  return result;
}

/**
 * The values a producer returned, as an array, for compiled code that runs a
 * consumer written in place where it is written, its parameters read from the
 * array (`lower-values-in-place` in src/compiler/ir.scm): as many as the
 * consumer has parameters, or, if it has a rest parameter, at least as many
 * as it has before it, checked as applying the consumer would check them. The
 * array is the `Values`' own, read and never kept or changed.
 * @param {*} result - What the producer returned.
 * @param {number} count - The consumer's parameters, besides a rest one.
 * @param {boolean} rest - Whether it has a rest parameter.
 * @returns {Array} The values.
 * @throws {SchemeArityError} If their number is not what the consumer takes.
 */
export function spreadValues(result, count, rest) {
  const items = result instanceof Values ? result.values : [result];
  if (rest ? items.length < count : items.length !== count) wrongArity('anonymous', count, rest, items.length);
  return items;
}

/**
 * The values after a consumer's fixed parameters, as the list its rest
 * parameter is bound to (`spreadValues`).
 * @param {Array} items - The values.
 * @param {number} start - How many fixed parameters there are.
 * @returns {Cons|null} The list.
 */
export function valuesFrom(items, start) {
  let list = null;
  for (let i = items.length - 1; i >= start; i--) list = new Cons(items[i], list);
  return list;
}

// ---------------------------------------------------------------------------
// `apply`, at its call
// ---------------------------------------------------------------------------
//
// The primitive gathers its arguments into an array -- the rest array, the
// list's elements concatenated -- and answers with a pending call that the
// call site's trampoline then makes: 40 ns more than calling the procedure,
// 95 with an argument before the list. Generated code calls these instead
// where `apply` is the primitive (`apply-expansions` in inline.scm): they
// call a procedure whose entry takes Scheme values with the list's elements
// as its arguments, a list of up to four elements taken apart into the call,
// and return what it returns -- a value, a pending call or the unwind
// sentinel -- for the call site to settle as any call's. Anything else --
// another kind of procedure, which a trampoline calls, what is not a
// procedure, an improper list -- goes to the primitive, so it answers as it
// always has.

/**
 * The entry through which `apply` calls a procedure directly, as a tail call
 * is made directly (`tail` in src/compiler/emit.scm): a compiled procedure's
 * raw entry, a nested one's fast form, a primitive, with the helper's own
 * room taken from what the caller left. Undefined for anything else.
 * @param {*} procedure - What is applied.
 * @returns {Function|undefined}
 */
function directEntry(procedure) {
  if (typeof procedure !== 'function') return undefined;
  const entry = procedure[SCHEME_RAW_CALL] ?? procedure;
  if (entry[SCHEME_PRIMITIVE] === undefined) return undefined;
  compiledStack.room -= APPLY_CALL_ROOM;
  return entry;
}

/**
 * The room a helper calling a procedure for `apply` takes, in slots, as
 * `METHOD_CALL_ROOM` is the method helpers': its frame lies between the
 * caller's and the procedure's on JavaScript's stack, at every level of a
 * recursion through `apply`, which the room has to count or it is spent only
 * after the stack is.
 * @type {number}
 */
const APPLY_CALL_ROOM = 16;

/**
 * The elements of a list pushed onto an array, or undefined if the list is
 * not a proper one.
 * @param {Array} items - The arguments before the list.
 * @param {*} list - The list.
 * @returns {Array|undefined}
 */
function withListItems(items, list) {
  for (; list instanceof Cons; list = list.cdr) items.push(list.car);
  return list === null ? items : undefined;
}

/**
 * `(apply procedure list)`.
 * @param {*} procedure - What is applied.
 * @param {*} list - Its arguments.
 * @returns {*} What the procedure returns, or what the primitive does.
 */
export function applyList(procedure, list) {
  const entry = directEntry(procedure);
  if (entry !== undefined) {
    if (list === null) return entry();
    if (list instanceof Cons) {
      const l1 = list.cdr;
      if (l1 === null) return entry(list.car);
      if (l1 instanceof Cons) {
        const l2 = l1.cdr;
        if (l2 === null) return entry(list.car, l1.car);
        if (l2 instanceof Cons) {
          const l3 = l2.cdr;
          if (l3 === null) return entry(list.car, l1.car, l2.car);
          if (l3 instanceof Cons && l3.cdr === null) return entry(list.car, l1.car, l2.car, l3.car);
        }
      }
      const items = withListItems([], list);
      if (items !== undefined) return entry(...items);
    }
  }
  return applyProcedure(procedure, list);
}

/**
 * `(apply procedure a list)`.
 * @param {*} procedure - What is applied.
 * @param {*} a - Its first argument.
 * @param {*} list - The rest.
 * @returns {*} What the procedure returns, or what the primitive does.
 */
export function applyList1(procedure, a, list) {
  const entry = directEntry(procedure);
  if (entry !== undefined) {
    if (list === null) return entry(a);
    if (list instanceof Cons) {
      const l1 = list.cdr;
      if (l1 === null) return entry(a, list.car);
      if (l1 instanceof Cons) {
        const l2 = l1.cdr;
        if (l2 === null) return entry(a, list.car, l1.car);
        if (l2 instanceof Cons && l2.cdr === null) return entry(a, list.car, l1.car, l2.car);
      }
      const items = withListItems([a], list);
      if (items !== undefined) return entry(...items);
    }
  }
  return applyProcedure(procedure, a, list);
}

/**
 * `(apply procedure a b list)`.
 * @param {*} procedure - What is applied.
 * @param {*} a - Its first argument.
 * @param {*} b - Its second.
 * @param {*} list - The rest.
 * @returns {*} What the procedure returns, or what the primitive does.
 */
export function applyList2(procedure, a, b, list) {
  const entry = directEntry(procedure);
  if (entry !== undefined) {
    if (list === null) return entry(a, b);
    if (list instanceof Cons) {
      const l1 = list.cdr;
      if (l1 === null) return entry(a, b, list.car);
      if (l1 instanceof Cons && l1.cdr === null) return entry(a, b, list.car, l1.car);
      const items = withListItems([a, b], list);
      if (items !== undefined) return entry(...items);
    }
  }
  return applyProcedure(procedure, a, b, list);
}

/**
 * `(apply procedure a b c list)`.
 * @param {*} procedure - What is applied.
 * @param {*} a - Its first argument.
 * @param {*} b - Its second.
 * @param {*} c - Its third.
 * @param {*} list - The rest.
 * @returns {*} What the procedure returns, or what the primitive does.
 */
export function applyList3(procedure, a, b, c, list) {
  const entry = directEntry(procedure);
  if (entry !== undefined) {
    if (list === null) return entry(a, b, c);
    if (list instanceof Cons) {
      if (list.cdr === null) return entry(a, b, c, list.car);
      const items = withListItems([a, b, c], list);
      if (items !== undefined) return entry(...items);
    }
  }
  return applyProcedure(procedure, a, b, c, list);
}

/**
 * Reports a compiled procedure called with the wrong number of arguments, as
 * the interpreter reports an interpreted one. Generated code tests the count
 * on entry to a procedure's fast form and calls this when it is wrong.
 *
 * @param {string} name - The procedure's name.
 * @param {number} required - How many parameters it has, besides a rest one.
 * @param {boolean} rest - Whether it has a rest parameter.
 * @param {number} given - How many arguments it was called with.
 * @returns {never}
 * @throws {SchemeArityError} Always.
 */
export function wrongArity(name, required, rest, given) {
  throw new SchemeArityError(name, required, rest ? Infinity : required, given);
}

/**
 * What makes a procedure's resumable form the first time one of its frames is
 * resumed: a Scheme procedure, the compiler's (`make-late-twin` in
 * src/compiler/driver.scm), registered as the compiler starts, which it always
 * has before it generates code that asks.
 * @type {Function|null}
 */
let lateTwinMaker = null;

/**
 * Registers what makes resumable forms when they are first needed.
 * @param {Function} maker - The compiler's `make-late-twin`.
 */
export function setLateTwinMaker(maker) {
  lateTwinMaker = maker;
}

/**
 * A procedure's resumable form, made now: called by the stub in its place
 * the first time one of the procedure's frames is resumed ("Resumable forms
 * made when first needed" in src/compiler/emit.scm).
 * @param {Object} late - The unit's procedures, which the compiler kept.
 * @param {number} index - The procedure's number among them.
 * @param {Object} env - The environment the unit runs in.
 * @param {Object} factories - The unit's factories, by name.
 * @returns {Function} The resumable form.
 */
export function lateTwin(late, index, env, factories) {
  return callSchemeProcedure(lateTwinMaker, [late, index, env, factories]);
}

/**
 * Captures the current continuation from compiled code.
 *
 * Compiled code cannot build a continuation itself: a continuation is the
 * interpreter's frame stack, and the compiled frames between here and the
 * interpreter are JavaScript frames that nothing can read. So this does not
 * return one. It records what the capture will need and returns the unwind
 * sentinel, which makes every compiled frame on the way out record itself --
 * the same protocol as a capture made by an interpreted callee, entered from
 * the other end.
 *
 * The value therefore arrives later, at the resume point, rather than from
 * this call. Generated code is written accordingly: it spills and returns
 * immediately afterwards.
 *
 * @param {*} receiver - The procedure to apply to the continuation.
 * @returns {symbol} `UNWIND`, always.
 */
export function capture(receiver) {
  beginCompiledCapture(receiver);
  compiledStack.unsettled = true;
  return UNWIND;
}

// ---------------------------------------------------------------------------
// Regions: `call/cc` used only to escape
// ---------------------------------------------------------------------------
//
// A `call/cc` whose continuation is only ever called, within the extent of
// the call, is compiled as a call of `callWithEscape` (`escape-sites` in
// src/compiler/escape.scm, `emit-escape!` in src/compiler/emit.scm). It makes
// no capture: the receiver is called with an escape procedure, and an escape
// returns the unwind sentinel through the frames between, each passing it on
// without saving itself, to the region, which takes it ("Escapes" in
// src/core/interpreter/unwind.js). A `guard` whose body returns costs an
// escape procedure and a test, where a capture saved and resumed every frame
// beneath it.

/**
 * Calls a region's receiver with an escape procedure, and gives the region's
 * value: what the receiver returns, or what an escape to the region was
 * called with. A capture or a move to the heap begun inside saves the region
 * with the frames it saves (`saveRegion`), where a later escape finds it.
 *
 * An error JavaScript throws inside -- a primitive's, or what compiled code's
 * `error` throws -- while a handler installed inside the region is in force
 * is raised here, as a driver raises one (`ahead` in unwind.js): the frames
 * the throw left are never resumed, and the handler's escape comes back to
 * this frame, which the throw has not left.
 * @param {Function} receiver - The receiver, compiled: a lambda written in
 *   place.
 * @returns {*} The region's value, or `UNWIND` if a capture, a move or an
 *   escape to a region outside it is under way.
 */
export function callWithEscape(receiver) {
  const token = new EscapeToken(windList.v, handlerList.v);
  const room = compiledStack.room;
  let result;
  try {
    result = (receiver[SCHEME_RAW_CALL] ?? receiver)(escapeProcedure(token));
    if (!compiledStack.unsettled) return result;
    result = settleRegion(result, room);
  } catch (e) {
    result = raisedInRegion(e, token, room);
  }
  if (result !== UNWIND) return result;
  if (escaping.token === token) return takeEscape();
  if (escaping.token === null) saveRegion(token);
  return UNWIND;
}

/**
 * Makes the tail calls a region's body answered with, each given the room
 * the region's caller left, as `settleAt` makes a call site's.
 * @param {*} result - What the body answered with.
 * @param {number} room - The room.
 * @returns {*} A value, or `UNWIND`, the stack's record left set.
 */
function settleRegion(result, room) {
  while (result instanceof TailCall) {
    compiledStack.room = room;
    result = invoke(result.func, result.args);
  }
  if (result !== UNWIND) compiledStack.unsettled = false;
  return result;
}

/**
 * What a region answers when its body threw: an escape to it thrown past
 * JavaScript, taken as one returned; an error raised while a handler
 * installed inside it is in force, raised from here, and anything that raise
 * throws in turn; anything else thrown on.
 * @param {*} e - What was thrown.
 * @param {EscapeToken} token - The region's token.
 * @param {number} room - The room the region's caller left.
 * @returns {*} A value, or `UNWIND`.
 * @throws {*} What the region does not take.
 */
function raisedInRegion(e, token, room) {
  for (;;) {
    if (isEscapeJump(e) && escaping.token === token) {
      compiledStack.unsettled = true;
      return UNWIND;
    }
    if (!(e instanceof Error) || errorRaiser.v === null || !hasHandlerAbove(handlerList.v, token.handlers)) throw e;
    try {
      compiledStack.room = room;
      const result = invoke(errorRaiser.v, [raisedValue(e)]);
      return compiledStack.unsettled ? settleRegion(result, room) : result;
    } catch (again) {
      e = again;
    }
  }
}

/**
 * A region's escape procedure, which its receiver is called with. Called --
 * by compiled code, by the interpreter, with Scheme values -- it goes back to
 * the winds the region was entered with, leaving the extents entered since
 * through the Scheme procedure that leaves them (`escapeLeaver`), as invoking
 * a continuation would; then puts back the region's handlers, records the
 * escape, and answers the unwind sentinel.
 * @param {EscapeToken} token - The region's token.
 * @returns {Function} The procedure.
 */
function escapeProcedure(token) {
  const escape = function (value) {
    if (arguments.length !== 1) value = arguments.length === 0 ? null : new Values([...arguments]);
    if (windList.v !== token.winds) return pendingCall(escapeLeaver.v, [escape, token.winds, value]);
    handlerList.v = token.handlers;
    escaping.token = token;
    escaping.value = value;
    compiledStack.unsettled = true;
    return UNWIND;
  };
  escape[SCHEME_PRIMITIVE] = true;
  return escape;
}

/**
 * Invokes a callee with Scheme values, without crossing the JavaScript boundary.
 *
 * A primitive is a plain function that takes Scheme values, so it is called
 * directly. An interpreted closure or a compiled procedure is also a plain
 * function, but calling it that way means entering Scheme from JavaScript, and
 * it converts accordingly -- exact integers become doubles, bignums beyond 2^53
 * throw. Compiled code is not a JavaScript caller, so it uses the procedure's
 * raw entry instead: for a compiled procedure, its code.
 *
 * A function with no raw entry is a primitive, or JavaScript's own, which gets
 * its arguments as JavaScript values, as the interpreter gives them
 * (`callForeign` in `src/core/interpreter/values.js`).
 *
 * The check is one property load on a value already in hand. It is worth
 * stating why it cannot be hoisted to compile time: the callee of a Scheme call
 * is a value, not a name, and which tier it belongs to is not known until the
 * call happens.
 *
 * @param {Function} fn - The callee.
 * @param {Array<*>} args - Scheme values.
 * @returns {*} The callee's result, which may be a pending `TailCall`.
 */
export function invoke(fn, args) {
  return callWithSchemeValues(fn, args);
}

/**
 * How much more stack compiled frames above the nearest interpreter frame may
 * take, in slots, and whether they may move to the heap when it runs out:
 * `compiledStack` in `src/core/interpreter/unwind.js`, which owns it because
 * the interpreter opens and closes the segments it measures. Generated code
 * takes its frame from `room` on entry, stores what is left before each call,
 * makes a tail call directly only while room is left, and with none, where
 * `flushable` allows, moves its frames to the heap with `flush`.
 *
 * @type {{room: number, limit: number, flushable: boolean}}
 */
export const stack = compiledStack;

/**
 * Moves the compiled frames on the JavaScript stack to the interpreter's heap
 * stack, from a procedure entered too deep to run. Every compiled frame
 * beneath it saves itself on seeing the unwind sentinel, as it would for a
 * continuation capture, and the interpreter then calls the procedure again
 * with the JavaScript stack empty -- with the receiver it was entered with,
 * where there was one (`withReceiver`).
 *
 * @param {Function} procedure - The procedure that was entered.
 * @param {Array<*>} args - Its arguments.
 * @returns {symbol} `UNWIND`, always.
 */
export function flush(procedure, args) {
  const receiver = methodReceiver.v;
  beginFlush(receiver === undefined ? procedure : withReceiver(procedure, receiver), args);
  compiledStack.unsettled = true;
  return UNWIND;
}

/**
 * A procedure entered too deep to run, to be called again where its frames
 * moved to the heap end (`flush`), with the receiver it was entered with: a
 * method compiled code called (`invoke0` and the rest) is moved as it is
 * entered, before it reads `this`, and called again by the run or driver that
 * finishes the move, whose own receiver is another's -- in a recursion through
 * methods, the outermost method's object. Like `invoke0` and the rest, it
 * holds the receiver for the call and its pending tail calls, and sets it back
 * however the call ends.
 * @param {Function} procedure - The compiled procedure entered.
 * @param {*} receiver - The receiver it was entered with.
 * @returns {Function} A function making the call, called as a compiled
 *   procedure is.
 */
function withReceiver(procedure, receiver) {
  // A procedure compiled code made nested in another is its fast form alone.
  const raw = procedure[SCHEME_RAW_CALL] ?? procedure;
  const call = function (...args) {
    const outer = methodReceiver.v, room = compiledStack.room;
    methodReceiver.v = receiver;
    try {
      return settleMethod(raw(...args), room);
    } finally {
      methodReceiver.v = outer;
    }
  };
  // Called as compiled code is, by its raw entry, which takes Scheme values,
  // in a segment whose frames may move to the heap.
  call[SCHEME_PRIMITIVE] = true;
  call[SCHEME_RAW_CALL] = call;
  call.$compiled = true;
  call.schemeName = procedure.schemeName;
  return call;
}


/**
 * What a call answered with, once the stack's record says it may be other
 * than a value (`compiledStack.unsettled`): a pending tail call is made, and
 * any it answers with in turn, each given the room the caller leaves, as the
 * call was; the unwind sentinel is answered with as it came. The record is
 * cleared, so that the caller's next call reads its callee's; a caller given
 * the sentinel sets it again as it saves its frame (`reify`), for the frames
 * beneath. Clearing it whatever the value, rather than comparing the value with
 * the sentinel, made a call through `call-with-values` 5 ns faster, a pending
 * call made at each (`run_codegen.js`, `call-with-values`).
 *
 * Compiled procedures signal a tail call they do not make directly (see
 * `stack`) by returning the interpreter's own `TailCall`, which is why an
 * interpreted procedure and a compiled one are interchangeable at a call site
 * in either direction. One that carries an expression rather than a procedure
 * -- what `call/cc`, `dynamic-wind` and the other control primitives answer
 * with -- is evaluated by the interpreter in progress (`callForeign` in
 * values.js).
 * @param {*} value - What the call answered with.
 * @param {number} room - The room the caller leaves its callees.
 * @returns {*} The value, or `UNWIND`.
 */
export function settleAt(value, room) {
  while (value instanceof TailCall) {
    compiledStack.room = room;
    value = invoke(value.func, value.args);
  }
  compiledStack.unsettled = false;
  return value;
}

/**
 * Drives a call to completion, resolving any chain of tail calls.
 * @param {*} value - A value or a pending `TailCall`.
 * @returns {*} The final value.
 */
export function settle(value) {
  while (value instanceof TailCall) {
    value = invoke(value.func, value.args);
  }
  return value;
}

/**
 * The cell a global read resolves to before its first read.
 *
 * Generated code reads a global as `(C.v ?? G())`: the cell's value, or, when
 * that is `undefined` or `null`, the resolver `G`. Starting every site at this
 * cell sends its first read to the resolver, which finds the real cell with
 * `globalCell`, keeps it in `C` and returns its value. A value that really is
 * `null` -- the empty list -- or `undefined` takes the resolver at every read,
 * which, finding `C` already resolved, returns its value without looking the
 * global up again.
 *
 * @type {{v: undefined}}
 */
export const UNRESOLVED = Object.freeze({ v: undefined });

/**
 * Thrown by a procedure's entry on raw doubles called with no room left on
 * the stack for its frame ("Procedures on raw doubles" in
 * src/compiler/raw.scm), and caught where it was entered, its fast form then
 * making the call the ordinary way: a frame on raw doubles cannot be saved
 * to move to the heap. Not an `Error`, which would take a stack trace each
 * time.
 * @type {Object}
 */
export const rawRoom = Object.freeze({ reason: 'no room on the stack for a call on raw doubles' });

/**
 * Thrown by an entry on raw doubles that met a value it does not take -- an
 * exact integer where it took an inexact real, a complex number, a value of
 * the wrong type, a primitive whose answer it does not compute -- and caught
 * where the procedure's fast form entered it, which counts it, the fast form
 * making the call the ordinary way, from the start ("Procedures on raw
 * doubles" in src/compiler/raw.scm). Nothing an entry does can be seen, so
 * nothing it did before it failed needs undoing. Not an `Error`, which would
 * take a stack trace each time.
 * @type {Object}
 */
export const rawFail = Object.freeze({ reason: 'a value an entry on raw doubles does not take' });

/**
 * Fails an entry on raw doubles (`rawFail`): the slow arm of each test it
 * makes, as an expression.
 * @returns {never}
 * @throws {Object} `rawFail`.
 */
export function rawMiss() {
  throw rawFail;
}

/**
 * What a procedure's attempt at its entry on raw doubles answers where it
 * made no call of the entry, or the entry failed: the fast form then makes
 * the call itself ("Procedures on raw doubles" in src/compiler/raw.scm). No
 * Scheme value, so that any value the entry answers is told from it.
 * @type {Object}
 */
export const rawNo = Object.freeze({ reason: 'no call made on raw doubles' });

/**
 * Thrown by an entry on raw doubles that calls a procedure with no such entry
 * of its own, and caught where the outermost entry was entered, which then
 * skips its entry for as long as it would after many failures: unlike a
 * value it does not take, which the next call may not pass it, the callee
 * will have no entry on the next call either, unless the tier compiles it
 * meanwhile ("Procedures on raw doubles" in src/compiler/raw.scm). Not an
 * `Error`, which would take a stack trace each time.
 * @type {Object}
 */
export const rawAbsent = Object.freeze({ reason: 'a callee with no entry on raw doubles' });

/**
 * Fails an entry on raw doubles at a call of a procedure that has no such
 * entry (`rawAbsent`): what the call applies in place of the callee's.
 * @returns {never}
 * @throws {Object} `rawAbsent`.
 */
export function rawCalleeMiss() {
  throw rawAbsent;
}

/**
 * The double of an inexact real, for an entry on raw doubles that takes a
 * value it was given or read for one: a JavaScript number that is not an
 * integer, or the box of one that is. Anything else fails the entry: an exact
 * integer among them, since arithmetic on two of them is exact.
 * @param {*} v - The value.
 * @returns {number}
 * @throws {Object} `rawFail`.
 */
export function rawDouble(v) {
  if (typeof v === 'number') {
    if (!Number.isInteger(v)) return v;
  } else if (v instanceof Flonum) {
    return v.value;
  }
  throw rawFail;
}

/**
 * The double of a real held as a number -- an exact integer in the safe
 * range, an inexact real -- or of an inexact integer's box: an operand of
 * arithmetic whose other operand is an inexact real, which R7RS makes the
 * result inexact; and, from a value held as a raw double or a Scheme object
 * (`fromQ`), the double it holds. Anything else fails the entry.
 * @param {*} v - The value.
 * @returns {number}
 * @throws {Object} `rawFail`.
 */
export function realDouble(v) {
  if (typeof v === 'number') return v;
  if (v instanceof Flonum) return v.value;
  throw rawFail;
}

/**
 * A Scheme value as an entry on raw doubles answers another: a raw double
 * stands for an inexact real, and any other value for itself, so an exact
 * integer, held as a JavaScript number too, cannot be answered, and fails the
 * entry.
 * @param {*} v - The value.
 * @returns {*}
 * @throws {Object} `rawFail`.
 */
export function toQ(v) {
  if (typeof v === 'number' && Number.isInteger(v)) throw rawFail;
  return v;
}

/**
 * The Scheme value an entry on raw doubles answered (`toQ`): a raw double's
 * inexact real, boxed if it is an integer, and any other value as it is.
 * @param {*} v - What the entry answered.
 * @returns {*}
 */
export function fromQ(v) {
  return typeof v === 'number' ? inexactReal(v) : v;
}

/**
 * The square root of a raw double that is not below zero, as `sqrt` answers
 * it (`sqrt` in src/core/primitives/math.js). A negative one's root is
 * complex, and NaN's the primitive's, so either fails the entry.
 * @param {number} x - The double.
 * @returns {number}
 * @throws {Object} `rawFail`.
 */
export function rawSqrt(x) {
  if (x >= 0) return Math.sqrt(x);
  throw rawFail;
}

/**
 * Resolves a global for compiled code: the cell of the frame holding it.
 *
 * Compiled code cannot take a global's value at compile time: a definition
 * may be a forward reference, and Scheme allows a top-level binding to be
 * redefined or assigned afterwards -- by a later `define`, a `set!`, or the
 * REPL running the compiled code. The frame holding the name keeps a cell for
 * it current through every write (`Environment.cellFor`), so compiled code
 * reads the cell, one property load, rather than looking the name up in the
 * frame's map on every reference as it used to -- a hash lookup that cost up
 * to 1.5x of compiled run time on call-heavy code.
 *
 * The frame is found once. A later `define` of the same name in a frame
 * nearer the reader would shadow it and go unseen; that was equally true of
 * the lookup this replaces, and does not arise for the top-level and library
 * frames compiled procedures close over.
 *
 * @param {Object} env - The environment the compiled procedure closes over.
 * @param {string} name - The global's name.
 * @returns {{v: *}} The cell to read it through.
 * @throws {SchemeUnboundError} If the name is bound nowhere, in Scheme or as a
 *   JavaScript global; the site then stays unresolved, so a later definition
 *   is picked up.
 */
export function globalCell(env, name) {
  const holder = env.findEnv(name);
  if (holder !== null) return holder.cellFor(name);
  // A JavaScript global, or nothing (in which case this throws). A JavaScript
  // global has no frame to keep a cell current, so it is read afresh each
  // time, and a Scheme definition of the name made later is found then.
  env.lookup(name);
  return {
    get v() {
      const found = env.findEnv(name);
      return found === null ? env.lookup(name) : found.bindings.get(name);
    }
  };
}

/**
 * Makes the function compiled code assigns a global with, on the global's
 * first assignment, for its later ones too.
 *
 * `Environment.set` finds the frame holding the name, notes the binding for
 * the primitive of the same name, writes the frame's map and brings the
 * name's cell up to date: four lookups in maps on every assignment, about 2%
 * of `benchmarks/r7rs/src/maze.scm`'s time, which conses each character it
 * writes onto a global. This makes them once, the frame and the cell
 * (`globalCell`, whose frame it is) and the primitive's cell, and leaves the
 * map's write alone on each assignment: the interpreter reads the map.
 *
 * @param {Object} env - The environment the compiled procedure closes over.
 * @param {string} name - The global's name.
 * @returns {function(*): *} The assigner: it takes the value, and returns it.
 *   For a JavaScript global, which has no frame, it is `Environment.set`
 *   each time, so a Scheme definition of the name made later is found.
 * @throws {SchemeUnboundError} If the name is bound nowhere, in Scheme or as a
 *   JavaScript global; the site then has no assigner, so a later definition
 *   is picked up.
 */
export function globalAssigner(env, name) {
  const holder = env.findEnv(name);
  if (holder === null) {
    if (!Reflect.has(globalThis, name)) throw new SchemeUnboundError(name, true);
    return (value) => env.set(name, value);
  }
  const cell = holder.cellFor(name);
  const primitive = primitiveCell(name);
  return (value) => {
    holder.bindings.set(name, value);
    cell.v = value;
    if (primitive.intact && value !== primitive.primitive) primitive.intact = false;
    return value;
  };
}

/**
 * Returns the value a name is bound to right now, or null if it is unbound.
 *
 * Used at compile time to decide whether a global still denotes the primitive
 * an inline expansion reproduces; an expansion is only emitted if it does.
 *
 * @param {Object} env - The environment.
 * @param {string} name - The name.
 * @returns {*} The current value, or null if unbound.
 */
export function currentBinding(env, name) {
  const holder = env.findEnv(name);
  return holder === null ? null : holder.bindings.get(name);
}

/**
 * Builds a Scheme list from an array, for a rest parameter.
 * @param {Array<*>} items - The trailing arguments.
 * @returns {*} A proper Scheme list.
 */
export function listFrom(items) {
  let list = null;
  for (let i = items.length - 1; i >= 0; i--) list = new Cons(items[i], list);
  return list;
}

/**
 * Makes a compiled procedure of its generated code.
 *
 * The code is the procedure's raw entry, which takes and returns Scheme values
 * and is what compiled code calls; the procedure itself, which this returns
 * and Scheme holds, faces JavaScript as an interpreted closure does
 * (`createCompiledProcedure` in `src/core/interpreter/values.js`). The raw
 * entry is marked `SCHEME_PRIMITIVE`, a function taking Scheme values, which
 * is what a direct tail call tests for (`tail` in emit.scm).
 *
 * Whether the procedure has a rest parameter is recorded, since a call from
 * JavaScript is fitted to its parameters, and the code's `length` counts only
 * the others.
 *
 * @param {Function} code - The generated function.
 * @param {string} name - The Scheme procedure's name, for stack traces.
 * @param {Object} env - The environment the procedure closes over.
 * @param {boolean} [rest=false] - Whether it has a rest parameter.
 * @returns {Function} The procedure.
 */
export function markProcedure(code, name, env, rest = false) {
  code[SCHEME_PRIMITIVE] = true;
  const procedure = createCompiledProcedure(code, env, rest);
  procedure.$compiled = true;
  procedure.$rest = rest;
  procedure.schemeName = name;
  // One function for every procedure, rather than one made for each.
  procedure.toString = compiledProcedureText;
  return procedure;
}

/**
 * The descriptor of a lambda nested in a unit's procedure, made once with the
 * unit, which every closure of it carries as its mark of a function taking
 * Scheme values (`CompiledLambda` in `src/core/interpreter/values.js`;
 * `render-factory` in emit.scm).
 * @param {string} name - The name its procedures show as.
 * @param {Object} env - The environment the unit runs in.
 * @param {boolean} [rest=false] - Whether it has a rest parameter.
 * @returns {CompiledLambda}
 */
export function compiledLambda(name, env, rest = false) {
  return new CompiledLambda(name, env, rest);
}

/**
 * Records where a compiled procedure's source is, under the same property an
 * interpreted closure uses.
 *
 * Generated code cannot know this -- it is produced from IR, which carries no
 * positions -- so it is attached afterwards by whatever installs the procedure,
 * from the closure or definition it replaces. Using the interpreted closure's
 * own property name means the debugger asks one question of either tier:
 * `procedure.source` says where it was defined, and `$compiled` says whether it
 * will stop at a breakpoint there.
 *
 * @param {Function} procedure - A compiled procedure.
 * @param {Object|null|undefined} source - The span it was compiled from.
 * @returns {Function} The same procedure.
 */
export function recordSource(procedure, source) {
  if (source) procedure.source = source;
  return procedure;
}

// =============================================================================
// Running with no interpreter
// =============================================================================

/**
 * What a driver with no interpreter beneath it needs (`runAhead` in
 * unwind.js): how compiled code calls a procedure, how it tells a pending
 * tail call, and the continuations it makes.
 * @type {Object}
 */
const AHEAD_HOOKS = {
  call: callWithSchemeValues,
  callScheme: callSchemeProcedure,
  isTailCall: (x) => x instanceof TailCall,
  nativeContinuation: createNativeContinuation
};

/**
 * Calls a procedure with Scheme values and runs the call to its end with no
 * interpreter at all, as a program compiled ahead of time runs: the
 * continuations it captures and the frames it moves to the heap finished by
 * a driver of the runtime's own.
 * @param {Function} procedure - The procedure: compiled, or a primitive.
 * @param {Array<*>} args - Its arguments, Scheme values.
 * @returns {*} Its value.
 */
export function runAhead(procedure, args) {
  return runAheadWith(procedure, args, AHEAD_HOOKS);
}

/**
 * What stands for the interpreter of an environment a program compiled ahead
 * of time runs in, which has none: JavaScript calling one of its procedures
 * (`createCompiledProcedure` in values.js) runs the call with `runAhead`, and
 * gets its value as it would from the interpreter, the first of several and
 * converted for JavaScript. It is the only runner such a program has, so a
 * call is made on it whatever else is running (`callHost`, which an
 * interpreter of libraries shared by the process answers otherwise).
 * Scheme calling a compiled method through it (`callSchemeMethod`) passes
 * `jsAutoConvert: 'raw'`, and gets the value as it is.
 * @type {{callHost: function(): Object, callCompiledEntry: function(Function, Array<*>, *, Object=): *}}
 */
export const aheadRunner = {
  callHost() {
    return this;
  },
  callCompiledEntry(raw, args, thisContext = undefined, options = {}) {
    // What the code reads as `this` is the receiver it was called with.
    const receiver = methodReceiver.v;
    methodReceiver.v = thisContext;
    try {
      // The raw entry as a procedure whose raw entry it is, for `callWithSchemeValues`.
      let result = runAhead({ [SCHEME_RAW_CALL]: raw }, args);
      if (options.jsAutoConvert === 'raw') return result;
      if (result instanceof Values) result = result.first();
      return schemeToJsDeep(result);
    } finally {
      methodReceiver.v = receiver;
    }
  }
};

// =============================================================================
// this
// =============================================================================

/**
 * What a lambda that reads `this` holds where there was no receiver as it was
 * entered, nor one the lambda around it took.
 */
const NO_RECEIVER = Object.freeze({ receiver: 'none' });

/**
 * The receiver a lambda that reads `this` takes as it is entered
 * (`receiver-binding` in ir.scm): that of the method call running, as the
 * interpreter binds `this` at each application while one runs; or else the
 * one the lambda around it took, as the interpreter's lambda sees, called
 * after, the `this` of the application it was made in.
 * @param {*} [outer] - The receiver the lambda around it took.
 * @returns {*}
 */
export function thisAt(outer = NO_RECEIVER) {
  const receiver = methodReceiver.v;
  return receiver !== undefined ? receiver : outer;
}

/**
 * A read of `this` (`receiver-read` in ir.scm): the receiver, or, where there
 * was none, the error the interpreter raises for an unbound variable.
 * @param {*} receiver - What the lambda took (`thisAt`).
 * @returns {*}
 */
export function thisOf(receiver) {
  if (receiver === NO_RECEIVER) throw new SchemeUnboundError('this');
  return receiver;
}

// Generated code calls both as JavaScript calls a function, never through a
// call's protocol (`plain-runtime-globals` in src/compiler/emit.scm).
