
import { Cons, toArray } from './cons.js';
// Vector is Array in this runtime
import { Complex } from '../primitives/complex.js';
import { Rational } from '../primitives/rational.js';
import { Char } from '../primitives/char_class.js';
import { SchemeString } from '../primitives/string_class.js';
import { Closure, Continuation, Values, SCHEME_PRIMITIVE, SCHEME_RAW_CALL, CompiledLambda, facingFunction } from './values.js';
import { Flonum, exactInteger } from './number_representation.js';

// Registry for the JS Object Record constructor
let JsObjectRecord = null;

/**
 * Registers the js-object record constructor for use in conversion.
 * @param {Function} ctor - The record constructor class/function
 */
export function registerJsObjectRecord(ctor) {
    JsObjectRecord = ctor;
}

// ============================================================================
// Hpers
// ============================================================================

function isPrimitive(val) {
    return (val === null ||
        typeof val === 'undefined' ||
        typeof val === 'boolean' ||
        typeof val === 'number' ||
        typeof val === 'string' ||
        typeof val === 'symbol');
}

// ============================================================================
// Scheme -> JS Conversion
// ============================================================================

/**
 * Shallow conversion from Scheme to JS.

 - BigInt: converted to Number within safe range (default)
 - Rational: converted to Number, but may lose precision
 - Char: converted to String
 - A mutable Scheme string: converted to the JavaScript string it holds now
 - Several values: the first of them, converted, since JavaScript receives one
 - A procedure compiled code made nested in another: the function that faces
   JavaScript for it (`facingFunction` in values.js)
 - Other: returned as-is
 */
export function schemeToJs(val) {
    if (val instanceof Values) val = val.first();
    // An inexact integer is boxed in Scheme (number_representation.js);
    // JavaScript has only the double.
    if (val instanceof Flonum) return val.value;
    // Convert BigInt to Number for JS API calls
    // (JS APIs like Date, Math, etc. require Number, not BigInt)
    if (typeof val === 'bigint') {
        if (val >= Number.MIN_SAFE_INTEGER && val <= Number.MAX_SAFE_INTEGER) {
            return Number(val);
        }
        throw new Error(`BigInt ${val} is outside safe integer range for JS API call.`);
    }
    if (val instanceof Char) return val.toString();
    // JavaScript has no mutable strings, so a Scheme string crosses as the
    // characters it holds now, as a number crosses as its value.
    if (val instanceof SchemeString) return val.toString();
    if (val instanceof Rational) return val.toNumber();
    if (typeof val === 'function') return facingProcedure(val);
    // Complex, Vector, Records, Cons -> passed as opaque objects
    return val;
}

/**
 * A function as JavaScript is to be given it: a procedure compiled code made
 * nested in another, which is its fast form and takes and returns Scheme
 * values, as the function that faces JavaScript for it; any other as it is.
 * @param {Function} fn - The function.
 * @returns {Function}
 */
function facingProcedure(fn) {
    const lambda = fn[SCHEME_PRIMITIVE];
    return lambda instanceof CompiledLambda ? facingFunction(fn, lambda) : fn;
}

/**
 * A function JavaScript gives Scheme, as Scheme is to hold it: the function
 * that faces JavaScript for a procedure compiled code made nested in another
 * as the procedure, so that the procedure JavaScript was given comes back the
 * same procedure; any other as it is.
 * @param {Function} fn - The function.
 * @returns {Function}
 */
export function schemeProcedure(fn) {
    const raw = fn[SCHEME_RAW_CALL];
    return raw !== undefined && raw !== fn && raw[SCHEME_PRIMITIVE] instanceof CompiledLambda ? raw : fn;
}

/**
 * Deep converts a Scheme value to its JavaScript equivalent.
 *
 * - BigInt: converted to Number within safe range (default)
 * - Rational: converted to Number, but may lose precision
 * - Char: converted to String
 * - A mutable Scheme string: converted to the JavaScript string it holds now
 * - Several values: the first of them, converted, since JavaScript receives one
 * - Vector: recursively converted to Array
 * - JsObjectRecord: recursively converted to plain Object
 * - A procedure compiled code made nested in another: the function that faces
 *   JavaScript for it
 * - Other: returned as-is
 *
 * @param {*} val - Value to convert
 * @param {Object} [options] - Conversion options
 * @param {boolean} [options.convertBigInt=true] - Whether to convert BigInt to Number
 * @returns {*} Converted value
 */
export function schemeToJsDeep(val, options = undefined) {
    // What JavaScript holds as Scheme does -- a number, a string literal, a
    // boolean, undefined, null -- crosses as it is, with nothing more asked:
    // most arguments a JavaScript function is passed are one.
    if (val === null || (typeof val !== 'object' && typeof val !== 'function' && typeof val !== 'bigint')) {
        return val;
    }
    const convertBigInt = options === undefined || options.convertBigInt !== false;
    if (val instanceof Values) val = val.first();
    if (val instanceof Flonum) return val.value;

    // 1. Primitive Conversion (Shallow Check first)
    if (typeof val === 'bigint') {
        if (!convertBigInt) return val;
        if (val >= Number.MIN_SAFE_INTEGER && val <= Number.MAX_SAFE_INTEGER) {
            return Number(val);
        }
        throw new Error(`BigInt ${val} is outside safe integer range for JS API call.`);
    }

    if (val instanceof Char) return val.toString();
    if (val instanceof SchemeString) return val.toString();
    if (val instanceof Rational) return val.toNumber();
    if (typeof val === 'function') return facingProcedure(val);

    // Vectors are Arrays in this implementation. JavaScript is given a new
    // array, so that its changes reach no Scheme vector
    // (docs/Interoperability.md).
    if (Array.isArray(val)) {
        return arrayToJs(val, options);
    }

    // 4. js-object Record -> JS Object (Unwrap)
    // If we have the registry, check instanceof. If not, check static prop.
    if ((JsObjectRecord && val instanceof JsObjectRecord) ||
        (val && val.constructor && val.constructor.schemeName === 'js-object')) {

        // This record wraps properties directly on itself (transparent wrapper).
        // BUT it might have internal properties we don't want (like constructor, toString).
        // "duplciates the JS object's properties"

        const obj = {};
        // Copy own enumerable properties, recursively converting
        for (const key of Object.keys(val)) {
            obj[key] = schemeToJsDeep(val[key], options);
        }
        return obj;
    }

    // 5. General Fallback (Identity for unknown records, opaque types)
    return val;
}

/**
 * A vector as JavaScript is given it: a new array of its elements, each
 * converted (`schemeToJsDeep`). One whose elements need no converting, which
 * is most, is copied with `slice`, a native copy.
 * @param {Array<*>} vector - The vector.
 * @param {Object|undefined} options - As for `schemeToJsDeep`.
 * @returns {Array<*>} The array.
 */
function arrayToJs(vector, options) {
    for (let i = 0; i < vector.length; i++) {
        const element = vector[i];
        if (schemeToJsDeep(element, options) !== element) {
            return vector.map((v) => schemeToJsDeep(v, options));
        }
    }
    return vector.slice();
}

// ============================================================================
// JS -> Scheme Conversion
// ============================================================================

/**
 * A JavaScript number or BigInt as the Scheme number it is: an integral
 * number is an exact integer, held as it is in the safe range
 * (number_representation.js), -0 as the exact zero, and past it as the BigInt
 * of its value, which is how Scheme holds an integer that large, so that it is
 * eqv? to the same integer made in Scheme; a BigInt is one too, held as a
 * number in the safe range; any other number is an inexact real. Anything else
 * is itself.
 * @param {*} val - The value.
 * @returns {*}
 */
function schemeNumber(val) {
    if (typeof val === 'number') {
        if (Number.isSafeInteger(val)) return val === 0 ? 0 : val;
        return Number.isInteger(val) ? exactInteger(BigInt(val)) : val;
    }
    if (typeof val === 'bigint') return exactInteger(val);
    return val;
}

/**
 * A Scheme value wrapped to go through JavaScript unchanged: `(js-opaque x)`.
 *
 * The boundary converts what crosses it -- a string to its characters, an
 * inexact integer to a number that comes back exact -- and JavaScript holds
 * the wrapper, an object it can only pass back, instead. Wherever a value
 * enters Scheme the wrapper comes off (`jsToScheme`, `jsToSchemeDeep`,
 * `storedToScheme`), and Scheme has the value itself again, the same string,
 * the same exact integer past 2^53. Going out, the conversions pass it as an
 * object they do not know, as it is.
 */
export class JsOpaque {
    /**
     * @param {*} value - The Scheme value.
     */
    constructor(value) {
        this.value = value;
    }

    /**
     * What JavaScript's `String` makes of it, for a log.
     * @returns {string}
     */
    toString() {
        return '#<js-opaque>';
    }
}

/**
 * Shallow conversion JS -> Scheme: a number as `schemeNumber` takes it, a
 * function as `schemeProcedure` does, and a wrapped value as the value.
 */
export function jsToScheme(val) {
    if (typeof val === 'function') return schemeProcedure(val);
    if (val instanceof JsOpaque) return val.value;
    return schemeNumber(val);
}

/**
 * Deep recursive conversion JS -> Scheme.
 */
export function jsToSchemeDeep(val) {
    if (typeof val === 'function') return schemeProcedure(val);
    if (val instanceof JsOpaque) return val.value;
    val = schemeNumber(val);

    if (isPrimitive(val)) return val;

    // Arrays -> Vector
    if (Array.isArray(val)) {
        return val.map(jsToSchemeDeep);
    }

    // Plain JS Objects -> js-object Record
    if (val.constructor === Object) {
        if (!JsObjectRecord) {
            console.warn("js-object record type not registered. Returning JS Object as-is.");
            return val;
        }

        const rec = new JsObjectRecord();
        for (const [k, v] of Object.entries(val)) {
            rec[k] = jsToSchemeDeep(v);
        }
        return rec;
    }

    // Fallback
    return val;
}

// ============================================================================
// Numbers Stored in JavaScript Properties
// ============================================================================

// A JavaScript number carries no exactness. Scheme holds an integral number as
// an exact integer and boxes an inexact one (number_representation.js), and an
// integer JavaScript writes into a property reads back as exact. But Scheme
// stores an inexact integer into a JavaScript object's property as JavaScript's
// double, the box unwrapped, so an integral number in a property is ambiguous:
// inexact if Scheme stored it, exact if JavaScript did. Neither the property
// nor the value can say which, so every Scheme-side store -- record
// constructors and modifiers, `js-set!`, and `define-class` construction --
// notes each inexact integer it stores, by object and property, and every
// Scheme-side read consults the note.
//
// A note is consulted only while the property still holds the very number it
// records, so a later JavaScript write of any other value is read as
// JavaScript's; a Scheme store of an exact integer clears it. A note is not
// cleared when Scheme later stores a non-number, which keeps those stores free
// of a lookup; the only cost is that JavaScript writing back that same integer
// afterwards reads as inexact.
//
// A WeakMap keeps the notes off the objects themselves, so objects keep one
// shape and JavaScript sees no extra property. Guarded by `anyFlonumStored`
// so reads and writes of integer properties skip WeakMap lookups completely
// until Scheme stores at least one Flonum on an object.
const schemeFlonums = new WeakMap();
let anyFlonumStored = false;

/**
 * Whether a value is an integer-valued JavaScript number: the one kind of
 * stored value whose exactness depends on who stored it.
 * @param {*} value - A stored value.
 * @returns {boolean} True for a finite, integer-valued number, including -0.
 */
export function isIntegerNumber(value) {
    return typeof value === 'number' && Number.isInteger(value);
}

/**
 * Notes a value Scheme has just stored in an object's property, so that it
 * reads back with its exactness. Only an integer-valued flonum needs a note;
 * anything else is ignored.
 * @param {Object|Function} object - The object written to.
 * @param {string} key - The property written.
 * @param {*} value - The Scheme value stored.
 */
export function noteSchemeStore(object, key, value) {
    if (!(value instanceof Flonum)) {
        // An exact integer is an integral number too, which a note left by
        // an inexact one stored before would read back as inexact.
        if (anyFlonumStored && isIntegerNumber(value)) schemeFlonums.get(object)?.delete(key);
        return;
    }
    anyFlonumStored = true;
    let keys = schemeFlonums.get(object);
    if (keys === undefined) {
        keys = new Map();
        schemeFlonums.set(object, keys);
    }
    keys.set(key, value.value);
}

/**
 * Converts a value read from an object's property to Scheme: an integer
 * JavaScript wrote becomes exact, and a flonum Scheme stored stays a flonum.
 * @param {*} object - The object read from.
 * @param {string} key - The property read.
 * @param {*} value - The value the property holds.
 * @returns {*} The Scheme value.
 */
export function storedToScheme(object, key, value) {
    // An integer first: compiled code calls this only for a field holding a
    // number (an accessor's `typeof ... === 'number'` arm, in
    // src/compiler/emit.scm), and an integer is neither a function nor a
    // wrapped value, so the tests for those would be paid for nothing on
    // every read.
    if (isIntegerNumber(value)) {
        if (anyFlonumStored) {
            const keys = schemeFlonums.get(object);
            // Object.is, so that a JavaScript 0 over a Scheme -0.0 counts as a new value.
            if (keys !== undefined && Object.is(keys.get(key), value)) {
                return new Flonum(value);
            }
        }
        return schemeNumber(value);
    }
    if (typeof value === 'function') return schemeProcedure(value);
    if (value instanceof JsOpaque) return value.value;
    return value;
}
