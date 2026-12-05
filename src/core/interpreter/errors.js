/**
 * Scheme Error Classes
 * 
 * Provides structured exception types for the Scheme interpreter.
 * All Scheme exceptions inherit from SchemeError.
 */

import { Cons, list } from './cons.js';
import { Symbol } from './symbol.js';
import { SchemeString } from '../primitives/string_class.js';
import { Flonum } from './number_representation.js';

/**
 * Returns a human-readable type name for a value.
 * @param {*} value - Any value
 * @returns {string} Type description
 */
export function getTypeName(value) {
    if (value === null) return 'null';
    if (value === undefined) return 'undefined';
    if (typeof value === 'boolean') return 'boolean';
    if (typeof value === 'number' || value instanceof Flonum) return 'number';
    if (typeof value === 'string' || value instanceof SchemeString) return 'string';
    if (typeof value === 'function') return 'procedure';
    if (value instanceof Symbol) return 'symbol';
    if (value instanceof Cons) return 'pair';
    if (Array.isArray(value)) return 'vector';
    if (value.constructor && value.constructor.name) {
        return value.constructor.name.toLowerCase();
    }
    return typeof value;
}

/**
 * Base class for all Scheme exceptions.
 * Captures stack trace and supports R7RS "irritants" concept.
 */
export class SchemeError extends Error {
    /**
     * @param {string} message - Error message
     * @param {Array} irritants - R7RS irritants (additional values related to error)
     * @param {string} [procName] - Name of procedure that raised the error
     */
    constructor(message, irritants = [], procName = null) {
        super(message);
        this.name = 'SchemeError';
        this.irritants = irritants;
        this.procName = procName;
        this.schemeStack = []; // Populated by interpreter when raised

        // Capture JS stack trace
        if (Error.captureStackTrace) {
            Error.captureStackTrace(this, this.constructor);
        }
    }

    /**
     * Returns the irritants as a Scheme list.
     * @returns {Cons|null}
     */
    getIrritantsList() {
        return list(...this.irritants);
    }

    /**
     * Formats the complete error with Scheme stack if available.
     * @returns {string}
     */
    toSchemeString() {
        let result = this.message;
        if (this.schemeStack && this.schemeStack.length > 0) {
            result += '\n  Scheme stack:';
            for (const frame of this.schemeStack) {
                result += `\n    at ${frame}`;
            }
        }
        return result;
    }
}

/**
 * Error for type mismatches in procedure arguments.
 */
export class SchemeTypeError extends SchemeError {
    /**
     * @param {string} procName - Procedure name
     * @param {number} argPos - Argument position (1-indexed)
     * @param {string} expectedType - Expected type name
     * @param {*} actualValue - The actual value received
     */
    constructor(procName, argPos, expectedType, actualValue) {
        const actualType = getTypeName(actualValue);
        const message = `${procName}: expected ${expectedType} at argument ${argPos}, got ${actualType}`;
        super(message, [actualValue], procName);
        this.name = 'SchemeTypeError';
        this.argPos = argPos;
        this.expectedType = expectedType;
        this.actualValue = actualValue;
    }
}

/**
 * Error for wrong number of arguments.
 */
export class SchemeArityError extends SchemeError {
    /**
     * @param {string} procName - Procedure name
     * @param {number} expectedMin - Minimum expected arguments
     * @param {number} expectedMax - Maximum expected arguments (Infinity for variadic)
     * @param {number} actualCount - Actual argument count
     */
    constructor(procName, expectedMin, expectedMax, actualCount) {
        let expected;
        if (expectedMin === expectedMax) {
            expected = `${expectedMin}`;
        } else if (expectedMax === Infinity) {
            expected = `at least ${expectedMin}`;
        } else {
            expected = `${expectedMin}-${expectedMax}`;
        }
        const message = `${procName}: wrong number of arguments (expected ${expected}, got ${actualCount})`;
        super(message, [], procName);
        this.name = 'SchemeArityError';
        this.expectedMin = expectedMin;
        this.expectedMax = expectedMax;
        this.actualCount = actualCount;
    }
}

/**
 * Error for index or value out of range.
 */
export class SchemeRangeError extends SchemeError {
    /**
     * @param {string} procName - Procedure name
     * @param {string} argName - Argument or parameter name
     * @param {number} minVal - Minimum valid value
     * @param {number} maxVal - Maximum valid value
     * @param {number} actualVal - Actual value received
     */
    constructor(procName, argName, minVal, maxVal, actualVal) {
        const message = `${procName}: ${argName} out of range [${minVal}, ${maxVal}], got ${actualVal}`;
        super(message, [actualVal], procName);
        this.name = 'SchemeRangeError';
        this.argName = argName;
        this.minVal = minVal;
        this.maxVal = maxVal;
        this.actualVal = actualVal;
    }
}

/**
 * Error during reading/parsing of Scheme code.
 */
export class SchemeReadError extends SchemeError {
    /**
     * @param {string} message - Error description
     * @param {string} [context] - What was being read (e.g., "list", "string")
     * @param {number} [line] - Line number if available
     * @param {number} [column] - Column number if available
     */
    constructor(message, context = null, line = null, column = null) {
        const location = line !== null ? ` at line ${line}` : '';
        const fullMessage = context
            ? `read: ${message} (while reading ${context})${location}`
            : `read: ${message}${location}`;
        super(fullMessage, [], 'read');
        this.name = 'SchemeReadError';
        this.context = context;
        this.line = line;
        this.column = column;
        /**
         * Whether the input ended inside a datum, so that more input could
         * complete it. Set by `endOfInput`.
         * @type {boolean}
         */
        this.incomplete = false;
        /**
         * Where in the input the token or block comment the input ended
         * inside begins, so that the text before it can be read: by
         * `endOfInput`, for the reader's errors that know it.
         * @type {number|null}
         */
        this.offset = null;
    }

    /**
     * A read error for input that ends inside a datum: a list or vector not
     * closed, a string, |symbol| or block comment not ended, a quote, `#;`
     * or `#\` with nothing after it. Reading more could complete the datum,
     * so a REPL asks for another line rather than report the error.
     * @param {string} message - Error description
     * @param {string} [context] - What was being read
     * @param {number} [line] - Line number if available
     * @param {number} [column] - Column number if available
     * @param {number} [offset] - Where in the input the unfinished token or
     *   block comment begins, if the input ended inside one
     * @returns {SchemeReadError} An error whose `incomplete` is true
     */
    static endOfInput(message, context = null, line = null, column = null, offset = null) {
        const error = new SchemeReadError(message, context, line, column);
        error.incomplete = true;
        error.offset = offset;
        return error;
    }
}

/**
 * Error for syntax violations in Scheme code.
 */
export class SchemeSyntaxError extends SchemeError {
    /**
     * @param {string} message - Error description
     * @param {*} form - The problematic form (for display)
     * @param {string} [context] - What special form or macro was being analyzed
     */
    constructor(message, form = null, context = null) {
        const prefix = context ? `${context}: ` : '';
        super(`${prefix}${message}`, form ? [form] : [], context);
        this.name = 'SchemeSyntaxError';
        this.form = form;
        this.context = context;
    }
}

/**
 * Error for unbound variables.
 */
export class SchemeUnboundError extends SchemeError {
    /**
     * @param {string} varName - The unbound variable name
     * @param {boolean} [isSet] - True if this was a set! operation
     */
    constructor(varName, isSet = false) {
        const operation = isSet ? 'set!' : 'reference';
        const message = `${operation}: unbound variable: ${varName}`;
        super(message, [varName], isSet ? 'set!' : null);
        this.name = 'SchemeUnboundError';
        this.varName = varName;
        this.isSet = isSet;
    }
}

/**
 * Error for library loading issues.
 */
export class SchemeLibraryError extends SchemeError {
    /**
     * @param {string} message - Error description
     * @param {string} libraryName - Library identifier (e.g., "(scheme base)")
     */
    constructor(message, libraryName = null) {
        const prefix = libraryName ? `library ${libraryName}: ` : 'library: ';
        super(`${prefix}${message}`, libraryName ? [libraryName] : []);
        this.name = 'SchemeLibraryError';
        this.libraryName = libraryName;
    }
}

/**
 * Error for applying non-procedures.
 */
export class SchemeApplicationError extends SchemeError {
    /**
     * @param {*} notAProc - The value that was attempted to be called
     */
    constructor(notAProc) {
        const typeName = getTypeName(notAProc);
        super(`application: not a procedure: ${typeName}`, [notAProc]);
        this.name = 'SchemeApplicationError';
        this.notAProc = notAProc;
    }
}

/**
 * What a raise nobody handles throws when what was raised is not an error:
 * an error describing it, for JavaScript, which keeps what was raised as
 * `raised`. Code that hands the raise back to Scheme hands that back, as the
 * reactions an `async-lambda` attaches to promises reject their promises
 * with it (`src/extras/primitives/promise.js`), so that a `guard` waiting on
 * one is given what was raised, as it would have been without the wait.
 */
export class SchemeUnhandledRaise extends SchemeError {
    /**
     * @param {*} raised - What was raised.
     */
    constructor(raised) {
        super(`Unhandled exception: ${raised}`, [raised]);
        this.raised = raised;
    }
}
