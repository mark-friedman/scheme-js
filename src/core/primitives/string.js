/**
 * String Primitives for Scheme.
 * 
 * Provides string operations per R7RS §6.7.
 * A string is a JavaScript string -- a literal, one `symbol->string` returned,
 * or one from JavaScript, all immutable -- or a `SchemeString`, which every
 * procedure here that newly allocates a string returns and which may be
 * changed (`string_class.js`). So every procedure reads its string arguments
 * through `stringValue`.
 */

import { intern, Symbol } from '../interpreter/symbol.js';
import { Cons, toArray } from '../interpreter/cons.js';
import { Values } from '../interpreter/values.js';
// From its own module: the reader's starts the library system's seed.
import { parseNumber } from '../interpreter/reader/number_parser.js';
import { Char, makeChar } from './char_class.js';
import { foldString } from './char.js';
import { SchemeString, stringValue, stringSlice, freshString } from './string_class.js';
import {
    assertType,
    assertString,
    assertSymbol,
    assertNumber,
    assertInteger,
    assertChar,
    assertArity,
    isChar
} from '../interpreter/type_check.js';
import { SchemeRangeError, SchemeError } from '../interpreter/errors.js';
import { Complex } from './complex.js';
import { Rational } from './rational.js';
import { Flonum, inexactText } from '../interpreter/number_representation.js';

// =============================================================================
// Helper Functions
// =============================================================================

/**
 * Asserts all arguments are strings.
 * @param {string} procName - Procedure name for error messages
 * @param {Array} args - Arguments to check
 */
function assertAllStrings(procName, args) {
    args.forEach((arg, i) => assertString(procName, i + 1, arg));
}

/**
 * Asserts all arguments are characters.
 * @param {string} procName - Procedure name for error messages
 * @param {Array} args - Arguments to check
 */
function assertAllChars(procName, args) {
    args.forEach((arg, i) => assertChar(procName, i + 1, arg));
}

/**
 * Variadic string comparison helper.
 * @param {string} procName - Procedure name
 * @param {Function} compare - Comparison function (a, b) => boolean
 * @param {Array} args - String arguments
 * @returns {boolean} True if comparison holds for all adjacent pairs
 */
function compareStrings(procName, compare, args) {
    assertArity(procName, args, 2, Infinity);
    assertAllStrings(procName, args);
    for (let i = 0; i < args.length - 1; i++) {
        if (!compare(stringValue(args[i]), stringValue(args[i + 1]))) return false;
    }
    return true;
}

/**
 * Variadic case-insensitive string comparison helper.
 * @param {string} procName - Procedure name
 * @param {Function} compare - Comparison function (a, b) => boolean
 * @param {Array} args - String arguments
 * @returns {boolean} True if comparison holds for all adjacent pairs
 */
function compareCiStrings(procName, compare, args) {
    assertArity(procName, args, 2, Infinity);
    assertAllStrings(procName, args);
    for (let i = 0; i < args.length - 1; i++) {
        const a = foldString(stringValue(args[i]));
        const b = foldString(stringValue(args[i + 1]));
        if (!compare(a, b)) return false;
    }
    return true;
}

/**
 * Validates and returns start/end range for string operations.
 * @param {string} procName - Procedure name
 * @param {string} str - The string
 * @param {number|undefined} start - Start index (default 0)
 * @param {number|undefined} end - End index (default str.length)
 * @returns {[number, number]} Validated [start, end]
 */
function validateRange(procName, str, start, end) {
    const s = start === undefined ? 0 : Number(start);
    const e = end === undefined ? str.length : Number(end);

    if (!Number.isInteger(s) || s < 0 || s > str.length) {
        throw new SchemeRangeError(procName, 'start', 0, str.length, s);
    }
    if (!Number.isInteger(e) || e < s || e > str.length) {
        throw new SchemeRangeError(procName, 'end', s, str.length, e);
    }
    return [s, e];
}

/**
 * Asserts that a string may be changed: one a procedure newly allocated, not
 * a literal, one `symbol->string` returned, or one from JavaScript.
 * @param {string} procName - Procedure name for error messages
 * @param {*} str - The string
 * @returns {SchemeString} The string
 */
function assertMutable(procName, str) {
    if (!(str instanceof SchemeString)) {
        throw new SchemeError(
            `${procName}: this string is immutable -- a literal, a symbol's name, `
            + 'or a string from JavaScript; string-copy makes one that can be changed',
            [str],
            procName
        );
    }
    return str;
}

// =============================================================================
// String Primitives
// =============================================================================

/**
 * String primitives exported to Scheme.
 */
export const stringPrimitives = {
    // -------------------------------------------------------------------------
    // Type Predicate
    // -------------------------------------------------------------------------

    /**
     * String type predicate.
     * @param {*} obj - Value to check.
     * @returns {boolean} True if obj is a string.
     */
    'string?': (obj) => typeof obj === 'string' || obj instanceof SchemeString,

    // -------------------------------------------------------------------------
    // Constructors
    // -------------------------------------------------------------------------

    /**
     * Creates a string of given length, optionally filled with a character.
     * @param {number} k - Length of string
     * @param {string} [char] - Fill character (default unspecified)
     * @returns {string} New string
     */
    'make-string': (k, char) => {
        assertInteger('make-string', 1, k);
        const len = Number(k);
        if (len < 0) {
            throw new SchemeRangeError('make-string', 'length', 0, Infinity, k);
        }
        if (char !== undefined) {
            assertChar('make-string', 2, char);
            return freshString(char.toString().repeat(len));
        }
        // R7RS: unspecified fill, we use space
        return freshString(' '.repeat(len));
    },

    /**
     * Creates a string from character arguments.
     * @param {...string} chars - Characters
     * @returns {string} New string
     */
    'string': (...chars) => {
        assertAllChars('string', chars);
        return freshString(chars.map(c => c.toString()).join(''));
    },

    // -------------------------------------------------------------------------
    // Accessors
    // -------------------------------------------------------------------------

    /**
     * Returns the length of a string.
     * @param {string} str - String
     * @returns {bigint} Length (exact integer)
     */
    'string-length': (str) => {
        assertString('string-length', 1, str);
        return str.length;
    },

    /**
     * Returns the character at position k.
     * @param {string} str - String
     * @param {number} k - Index
     * @returns {string} Character at index
     */
    'string-ref': (str, k) => {
        assertString('string-ref', 1, str);
        assertInteger('string-ref', 2, k);
        const idx = Number(k);
        if (idx < 0 || idx >= str.length) {
            throw new SchemeRangeError('string-ref', 'index', 0, str.length - 1, k);
        }
        return makeChar(str.codePointAt(idx));
    },

    /**
     * Stores a character at position k.
     * @param {SchemeString} str - A string that may be changed
     * @param {bigint} k - Index
     * @param {Char} char - The character
     * @returns {undefined}
     */
    'string-set!': (str, k, char) => {
        assertString('string-set!', 1, str);
        assertInteger('string-set!', 2, k);
        assertChar('string-set!', 3, char);
        assertMutable('string-set!', str);
        const idx = Number(k);
        if (idx < 0 || idx >= str.length) {
            throw new SchemeRangeError('string-set!', 'index', 0, str.length - 1, k);
        }
        str.setChar(idx, char.codePoint);
        return undefined;
    },

    // -------------------------------------------------------------------------
    // Comparison (Case-Sensitive)
    // -------------------------------------------------------------------------

    /**
     * Returns #t if all strings are equal.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string=?': (...args) => compareStrings('string=?', (a, b) => a === b, args),

    /**
     * Returns #t if strings are monotonically increasing.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string<?': (...args) => compareStrings('string<?', (a, b) => a < b, args),

    /**
     * Returns #t if strings are monotonically decreasing.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string>?': (...args) => compareStrings('string>?', (a, b) => a > b, args),

    /**
     * Returns #t if strings are monotonically non-decreasing.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string<=?': (...args) => compareStrings('string<=?', (a, b) => a <= b, args),

    /**
     * Returns #t if strings are monotonically non-increasing.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string>=?': (...args) => compareStrings('string>=?', (a, b) => a >= b, args),

    // -------------------------------------------------------------------------
    // Comparison (Case-Insensitive)
    // -------------------------------------------------------------------------

    /**
     * Case-insensitive string=?.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string-ci=?': (...args) => compareCiStrings('string-ci=?', (a, b) => a === b, args),

    /**
     * Case-insensitive string<?.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string-ci<?': (...args) => compareCiStrings('string-ci<?', (a, b) => a < b, args),

    /**
     * Case-insensitive string>?.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string-ci>?': (...args) => compareCiStrings('string-ci>?', (a, b) => a > b, args),

    /**
     * Case-insensitive string<=?.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string-ci<=?': (...args) => compareCiStrings('string-ci<=?', (a, b) => a <= b, args),

    /**
     * Case-insensitive string>=?.
     * @param {...string} strs - Strings to compare
     * @returns {boolean}
     */
    'string-ci>=?': (...args) => compareCiStrings('string-ci>=?', (a, b) => a >= b, args),

    // -------------------------------------------------------------------------
    // Substring and Copy
    // -------------------------------------------------------------------------

    /**
     * Extracts a substring.
     * @param {string} str - Source string
     * @param {number} start - Start index
     * @param {number} end - End index
     * @returns {string} Substring
     */
    'substring': (str, start, end) => {
        assertString('substring', 1, str);
        assertInteger('substring', 2, start);
        assertInteger('substring', 3, end);
        const [s, e] = validateRange('substring', str, start, end);
        return freshString(stringSlice(str, s, e));
    },

    /**
     * Concatenates strings.
     * @param {...string} args - Strings to append.
     * @returns {string} Concatenated string.
     */
    'string-append': (...args) => {
        args.forEach((arg, i) => assertString('string-append', i + 1, arg));
        let text = '';
        for (const arg of args) text += stringValue(arg);
        return freshString(text);
    },

    /**
     * Copies a string, optionally a portion of it.
     * @param {string} str - Source string
     * @param {number} [start] - Start index (default 0)
     * @param {number} [end] - End index (default length)
     * @returns {string} Copied string
     */
    'string-copy': (str, start, end) => {
        assertString('string-copy', 1, str);
        const [s, e] = validateRange('string-copy', str, start, end);
        return freshString(stringSlice(str, s, e));
    },

    /**
     * Stores a character at every position of a string, or of a range of it.
     * @param {SchemeString} str - A string that may be changed
     * @param {Char} char - The character
     * @param {bigint} [start] - Start index (default 0)
     * @param {bigint} [end] - End index (default length)
     * @returns {undefined}
     */
    'string-fill!': (str, char, start, end) => {
        assertString('string-fill!', 1, str);
        assertChar('string-fill!', 2, char);
        assertMutable('string-fill!', str);
        const [s, e] = validateRange('string-fill!', str, start, end);
        str.fill(char.toString(), s, e);
        return undefined;
    },

    /**
     * Copies the characters of a string, or of a range of it, into another at
     * a position. The two may be the same string, overlapping.
     * @param {SchemeString} to - A string that may be changed
     * @param {bigint} at - Where the first character goes
     * @param {string|SchemeString} from - The string copied from
     * @param {bigint} [start] - Start index in `from` (default 0)
     * @param {bigint} [end] - End index in `from` (default its length)
     * @returns {undefined}
     */
    'string-copy!': (to, at, from, start, end) => {
        assertString('string-copy!', 1, to);
        assertInteger('string-copy!', 2, at);
        assertString('string-copy!', 3, from);
        assertMutable('string-copy!', to);
        const [s, e] = validateRange('string-copy!', from, start, end);
        const a = Number(at);
        if (a < 0 || a + (e - s) > to.length) {
            throw new SchemeRangeError('string-copy!', 'at', 0, to.length - (e - s), at);
        }
        // Read out first, so that copying within one string is not disturbed
        // by the positions it writes.
        const units = stringSlice(from, s, e).split('');
        const target = to.unitsForChange();
        for (let i = 0; i < units.length; i++) target[a + i] = units[i];
        return undefined;
    },

    // -------------------------------------------------------------------------
    // Conversion
    // -------------------------------------------------------------------------

    /**
     * Converts string to list of characters.
     * @param {string} str - String to convert
     * @param {number} [start] - Start index
     * @param {number} [end] - End index
     * @returns {Cons|null} List of characters
     */
    'string->list': (str, start, end) => {
        assertString('string->list', 1, str);
        const [s, e] = validateRange('string->list', str, start, end);
        const chars = Array.from(stringSlice(str, s, e));
        // Built from the end, pair by pair: passed to `list` as arguments, a
        // long string's characters would overflow the call stack.
        let result = null;
        for (let i = chars.length - 1; i >= 0; i--) {
            result = new Cons(makeChar(chars[i].codePointAt(0)), result);
        }
        return result;
    },

    /**
     * Converts list of characters to string.
     * @param {Cons|null} lst - List of characters
     * @returns {string} String
     */
    'list->string': (lst) => {
        const chars = toArray(lst);
        chars.forEach((c, i) => {
            if (!isChar(c)) {
                throw new SchemeError(
                    `list->string: element ${i + 1} is not a character`,
                    [c],
                    'list->string'
                );
            }
        });
        return freshString(chars.map(c => c.toString()).join(''));
    },

    /**
     * Converts number to string.
     * @param {number} num - Number to convert.
     * @param {number} [radix] - Radix (2, 8, 10, 16)
     * @returns {string} String representation.
     */
    'number->string': (num, radix) => freshString(numberToString(num, radix)),

    /**
     * Parses a string to a number.
     * @param {string} str - String to parse
     * @param {number} [radix] - Radix (2, 8, 10, 16)
     * @returns {number|boolean} Number or #f if invalid
     */
    'string->number': (str, radix) => {
        assertString('string->number', 1, str);
        return stringToNumber(stringValue(str), radix);
    },

    /**
     * Converts string to symbol.
     * @param {string} str - String to convert.
     * @returns {Symbol} Interned symbol.
     */
    'string->symbol': (str) => {
        assertString('string->symbol', 1, str);
        return intern(stringValue(str));
    },

    /**
     * Converts symbol to string. R7RS makes the result immutable, so it is the
     * symbol's own name.
     * @param {Symbol} sym - Symbol to convert.
     * @returns {string} Symbol's name.
     */
    'symbol->string': (sym) => {
        assertSymbol('symbol->string', 1, sym);
        return sym.name;
    },

    // -------------------------------------------------------------------------
    // Case Conversion
    // -------------------------------------------------------------------------

    /**
     * Returns uppercase version of string.
     * @param {string} str - String
     * @returns {SchemeString} Uppercase string
     */
    'string-upcase': (str) => {
        assertString('string-upcase', 1, str);
        return freshString(stringValue(str).toUpperCase());
    },

    /**
     * Returns lowercase version of string.
     * @param {string} str - String
     * @returns {SchemeString} Lowercase string
     */
    'string-downcase': (str) => {
        assertString('string-downcase', 1, str);
        return freshString(stringValue(str).toLowerCase());
    },

    /**
     * Returns the string case-folded, by Unicode's full folding
     * (`foldString` in char.js): "Maß" folds to "mass".
     * @param {string} str - String
     * @returns {SchemeString} Folded string
     */
    'string-foldcase': (str) => {
        assertString('string-foldcase', 1, str);
        return freshString(foldString(stringValue(str)));
    },

    // -------------------------------------------------------------------------
    // Whole-String Host Search & Split Primitives (for SRFI 152)
    // -------------------------------------------------------------------------

    /**
     * Checks whether `s1[start1..end1)` is a prefix of `s2[start2..end2)`
     * using `String.prototype.startsWith`.
     * @param {string|SchemeString} s1
     * @param {string|SchemeString} s2
     * @param {number} start1
     * @param {number} end1
     * @param {number} start2
     * @param {number} end2
     * @returns {boolean}
     */
    '%string-prefix?': (s1, s2, start1, end1, start2, end2) => {
        const t1 = stringValue(s1);
        const t2 = stringValue(s2);
        const len = end1 - start1;
        if (len > end2 - start2) return false;
        const needle = (start1 === 0 && end1 === t1.length) ? t1 : t1.slice(start1, end1);
        return t2.startsWith(needle, start2);
    },

    /**
     * Checks whether `s1[start1..end1)` is a suffix of `s2[start2..end2)`
     * using `String.prototype.endsWith`.
     * @param {string|SchemeString} s1
     * @param {string|SchemeString} s2
     * @param {number} start1
     * @param {number} end1
     * @param {number} start2
     * @param {number} end2
     * @returns {boolean}
     */
    '%string-suffix?': (s1, s2, start1, end1, start2, end2) => {
        const t1 = stringValue(s1);
        const t2 = stringValue(s2);
        const len = end1 - start1;
        if (len > end2 - start2) return false;
        const needle = (start1 === 0 && end1 === t1.length) ? t1 : t1.slice(start1, end1);
        return t2.endsWith(needle, end2);
    },

    /**
     * Finds the first occurrence of `s2[start2..end2)` within `s1[start1..end1)`
     * using `String.prototype.indexOf`, or returns `false`.
     * @param {string|SchemeString} s1
     * @param {string|SchemeString} s2
     * @param {number} start1
     * @param {number} end1
     * @param {number} start2
     * @param {number} end2
     * @returns {number|boolean}
     */
    '%string-contains': (s1, s2, start1, end1, start2, end2) => {
        const t1 = stringValue(s1);
        const t2 = stringValue(s2);
        const needle = (start2 === 0 && end2 === t2.length) ? t2 : t2.slice(start2, end2);
        if (needle.length === 0) return start1 <= end1 ? start1 : false;
        const idx = t1.indexOf(needle, start1);
        return (idx === -1 || idx + needle.length > end1) ? false : idx;
    },

    /**
     * Splits a whole non-empty string on a non-empty delimiter using
     * `String.prototype.split`, returning a Scheme list of fresh mutable strings.
     * @param {string|SchemeString} s
     * @param {string|SchemeString} delimiter
     * @returns {Cons|null}
     */
    '%string-split': (s, delimiter) => {
        const t = stringValue(s);
        if (t.length === 0) return null;
        const parts = t.split(stringValue(delimiter));
        let list = null;
        for (let i = parts.length - 1; i >= 0; i--) {
            list = new Cons(freshString(parts[i]), list);
        }
        return list;
    }
};

// =============================================================================
// Number conversion
// =============================================================================

/**
 * A number written as a string, as `number->string` writes it.
 * @param {*} num - Number to convert.
 * @param {bigint} [radix] - Radix (2, 8, 10, 16)
 * @returns {string} Its representation.
 */
function numberToString(num, radix) {
    assertNumber('number->string', 1, num);

    const r = radix === undefined ? 10 : Number(radix);
    if (radix !== undefined) {
        assertInteger('number->string', 2, radix);
        if (![2, 8, 10, 16].includes(r)) {
            throw new SchemeRangeError('number->string', 'radix', 2, 16, radix);
        }
    }

    // Complex numbers have their own toString
    if (num instanceof Complex) {
        return num.toString(r);
    }

    // Rational numbers have their own toString
    if (num instanceof Rational) {
        return num.toString(r);
    }

    // An integral number is an exact integer (number_representation.js)
    if (typeof num === 'number' && Number.isInteger(num)) return num.toString(r);
    if (num instanceof Flonum) num = num.value;

    // Any other number is an inexact real.
    if (typeof num === 'number') return inexactText(num, r);

    // BigInt (exact integers) - no decimal point
    if (typeof num === 'bigint') {
        return num.toString(r);
    }

    return num.toString(r);
}

/**
 * Parses a string to a number, as `string->number` does.
 * @param {string} str - String to parse
 * @param {bigint} [radix] - Radix (2, 8, 10, 16)
 * @returns {*} The number, or #f if it is not one.
 */
function stringToNumber(str, radix) {
    const r = radix === undefined ? 10 : Number(radix);
    if (radix !== undefined) {
        assertInteger('string->number', 2, radix);
    }

    // Delegate to reader's parseNumber for robust Scheme numeric syntax support
    // Note: radix argument overrides any prefix in string if inconsistent?
    // R7RS: "If radix is not supplied, ... If radix is supplied, ... interpret with that radix"

    let prefix = "";

    // If radix is explicit, we prepend the corresponding prefix if not present?
    if (r === 2) prefix = "#b";
    else if (r === 8) prefix = "#o";
    else if (r === 10) prefix = "#d";
    else if (r === 16) prefix = "#x";

    try {
        // Simplified approach: use parseNumber directly.

        // If customized radix (not 2,8,10,16), full custom logic required.
        if (![2, 8, 10, 16].includes(r)) {
            // Fallback to old simple parsing for non-standard bases (integers only)
            const num = parseInt(str, r);
            if (isNaN(num)) return false;
            // Validate chars
            const validChars = '0123456789abcdefghijklmnopqrstuvwxyz'.slice(0, r);
            const cleanStr = str.replace(/^[+-]/, '');
            for (const ch of cleanStr.toLowerCase()) {
                if (!validChars.includes(ch)) return false;
            }
            return num;
        }

        // Standard bases: Use parseNumber
        // If string starts with #, parseNumber handles it.
        // If string DOES NOT start with #, pretend it has #d (default) or the radix prefix.

        // Decimal needs no prefix, and one before a number that begins with a
        // sign and no digit, `+i`, made it unreadable.
        let targetStr = str;
        if (!str.trim().startsWith('#') && r !== 10) {
            targetStr = prefix + str;
        }
        // If explicit radix given, we check if logic is consistent
        // If (string->number "#x10" 10) -> Should fail or ignore prefix?
        // R7RS: "If the string has a radix prefix, and a radix argument is also supplied,
        // and they imply different radices, an error is signaled."
        // We return #f for now to be safe (or false).
        if (radix !== undefined) {
            const match = str.match(/^#[boxd]/i);
            if (match) {
                const p = match[0].toLowerCase();
                if (r === 2 && p !== '#b') return false;
                if (r === 8 && p !== '#o') return false;
                if (r === 10 && p !== '#d') return false;
                if (r === 16 && p !== '#x') return false;
            }
        }

        const result = parseNumber(targetStr);
        if (result === null) return false;

        return result;

    } catch (e) {
        return false;
    }
}
