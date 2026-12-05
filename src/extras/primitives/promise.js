/**
 * JavaScript Promise Interop Primitives for Scheme.
 * 
 * Provides transparent interoperability between Scheme and JavaScript Promises.
 * These are thin wrappers around the native Promise API, allowing Scheme
 * procedures to be used as callbacks.
 */

import { suspendFlush, restoreFlush } from '../../core/interpreter/unwind.js';
import { toArray } from '../../core/interpreter/cons.js';
import { Closure, callSchemeProcedure } from '../../core/interpreter/values.js';
import { assertProcedure, isList } from '../../core/interpreter/type_check.js';
import { SchemeTypeError, SchemeUnhandledRaise } from '../../core/interpreter/errors.js';
import { schemeToJs, jsToScheme } from '../../core/interpreter/js_interop.js';

/**
 * A Scheme procedure as a callback for JavaScript: every Scheme procedure is
 * a JavaScript function already, which runs on its own interpreter, or, in a
 * program compiled ahead of time, on the driver.
 *
 * @param {Closure|Function} proc - A Scheme closure or JS function
 * @returns {Function} A JavaScript function that can be called by Promise.then()
 */
function wrapSchemeCallback(proc) {
    // A procedure is a function JavaScript can call, converting, as it is
    // given one (`schemeToJs`): a closure or a continuation is that already.
    if (typeof proc === 'function') {
        return schemeToJs(proc);
    }

    throw new SchemeTypeError('wrapSchemeCallback', 1, 'procedure', proc);
}

/**
 * A Scheme procedure as a reaction to a promise that an `async-lambda`
 * attaches, to run the rest of its body: called as Scheme calls a procedure
 * (`callSchemeProcedure`), its result unconverted, so that the value the body
 * goes on with or returns is the Scheme value it was -- an inexact integer
 * still inexact, a character still a character -- where a callback's plain
 * call would convert it for JavaScript. What it is given is converted as a
 * plain call converts its argument, since a promise of JavaScript's may give
 * it a JavaScript value. A raise nobody handles inside it rejects the promise
 * with what was raised, as a `guard` would have been given it, rather than
 * with the error describing it that JavaScript is thrown.
 *
 * @param {Function} proc - The procedure, of one argument.
 * @returns {Function} The reaction.
 */
function asyncReaction(proc) {
    return (value) => {
        try {
            return callSchemeProcedure(proc, [jsToScheme(value)]);
        } catch (e) {
            throw e instanceof SchemeUnhandledRaise ? e.raised : e;
        }
    };
}

/**
 * The promise primitives. They need nothing of the interpreter, so a program
 * compiled ahead of time has them too (src/compiler/ahead.js).
 * @type {Object<string, Function>}
 */
export const promisePrimitives = {
    /**
     * Tests if a value is a JavaScript Promise.
     * @param {*} obj - Value to test
     * @returns {boolean} True if obj is a Promise
     */
    'js-promise?': (obj) => {
        return obj instanceof Promise;
    },

    /**
     * Creates a resolved Promise with the given value.
     * @param {*} value - Value to resolve with
     * @returns {Promise} A resolved Promise
     */
    'js-promise-resolve': (value) => {
        return Promise.resolve(value);
    },

    /**
     * Creates a rejected Promise with the given reason.
     * @param {*} reason - Rejection reason
     * @returns {Promise} A rejected Promise
     */
    'js-promise-reject': (reason) => {
        return Promise.reject(reason);
    },

    /**
     * Creates a new Promise with a resolver procedure.
     * The procedure is called with two arguments: resolve and reject,
     * which are procedures that can be called to settle the promise.
     * 
     * Usage: (make-js-promise (lambda (resolve reject) ...))
     * 
     * @param {Function|Closure} executor - (resolve, reject) => void
     * @returns {Promise} A new Promise
     */
    'make-js-promise': (executor) => {
        assertProcedure('make-js-promise', 1, executor);

        const wrappedExecutor = wrapSchemeCallback(executor);

        return new Promise((resolve, reject) => {
            // Call the Scheme executor with resolve and reject
            // These are already JS functions so they can be passed directly.
            // Compiled code may not move its frames to the heap stack
            // beneath the Promise constructor.
            const flush = suspendFlush();
            try {
                wrappedExecutor(resolve, reject);
            } finally {
                restoreFlush(flush);
            }
        });
    },

    /**
     * Attaches fulfillment and/or rejection handlers to a Promise.
     * 
     * @param {Promise} promise - The promise to attach handlers to
     * @param {Function|Closure} onFulfilled - Success handler
     * @param {Function|Closure} [onRejected] - Optional rejection handler
     * @returns {Promise} A new Promise for chaining
     */
    'js-promise-then': (promise, onFulfilled, onRejected) => {
        if (!(promise instanceof Promise)) {
            throw new SchemeTypeError('js-promise-then', 1, 'Promise', promise);
        }
        assertProcedure('js-promise-then', 2, onFulfilled);

        const wrappedFulfilled = wrapSchemeCallback(onFulfilled);

        if (onRejected !== undefined) {
            assertProcedure('js-promise-then', 3, onRejected);
            const wrappedRejected = wrapSchemeCallback(onRejected);
            return promise.then(wrappedFulfilled, wrappedRejected);
        }

        return promise.then(wrappedFulfilled);
    },

    /**
     * Attaches a rejection handler to a Promise.
     * 
     * @param {Promise} promise - The promise to attach handler to
     * @param {Function|Closure} onRejected - Rejection handler
     * @returns {Promise} A new Promise for chaining
     */
    'js-promise-catch': (promise, onRejected) => {
        if (!(promise instanceof Promise)) {
            throw new SchemeTypeError('js-promise-catch', 1, 'Promise', promise);
        }
        assertProcedure('js-promise-catch', 2, onRejected);

        const wrappedRejected = wrapSchemeCallback(onRejected);
        return promise.catch(wrappedRejected);
    },

    /**
     * Attaches a handler that runs regardless of fulfillment or rejection.
     * 
     * @param {Promise} promise - The promise to attach handler to
     * @param {Function|Closure} onFinally - Handler to run
     * @returns {Promise} A new Promise for chaining
     */
    'js-promise-finally': (promise, onFinally) => {
        if (!(promise instanceof Promise)) {
            throw new SchemeTypeError('js-promise-finally', 1, 'Promise', promise);
        }
        assertProcedure('js-promise-finally', 2, onFinally);

        const wrappedFinally = wrapSchemeCallback(onFinally);
        return promise.finally(wrappedFinally);
    },

    /**
     * What an `await` in an `async-lambda` expands into: runs the rest of the
     * body once what it waits for is fulfilled. Only the expansion calls it;
     * (scheme-js promise) does not export it.
     *
     * @param {*} awaited - What is waited for: a promise, or any other value,
     *   waited for as a promise fulfilled with it.
     * @param {Function} reaction - The rest of the body, of the value.
     * @returns {Promise} A promise of what the reaction returns.
     */
    '%async-then': (awaited, reaction) => {
        assertProcedure('%async-then', 2, reaction);
        return Promise.resolve(awaited).then(asyncReaction(reaction));
    },

    /**
     * What a `guard` in an `async-lambda` whose body or clauses wait expands
     * into: runs the clauses once the promise of the body is rejected. Only
     * the expansion calls it; (scheme-js promise) does not export it.
     *
     * @param {Promise} promise - The promise of the guard's body.
     * @param {Function} handler - The clauses, of what was raised.
     * @returns {Promise} A promise of the body's value, or of the handler's.
     */
    '%async-catch': (promise, handler) => {
        if (!(promise instanceof Promise)) {
            throw new SchemeTypeError('%async-catch', 1, 'Promise', promise);
        }
        assertProcedure('%async-catch', 2, handler);
        return promise.then(undefined, asyncReaction(handler));
    },

    /**
     * Waits for all promises in a list to resolve.
     * 
     * @param {Cons|Array} promises - List of promises
     * @returns {Promise<Array>} Promise that resolves to array of results
     */
    'js-promise-all': (promises) => {
        let arr;
        if (isList(promises)) {
            arr = toArray(promises);
        } else if (Array.isArray(promises)) {
            arr = promises;
        } else {
            throw new SchemeTypeError('js-promise-all', 1, 'list of promises', promises);
        }

        return Promise.all(arr);
    },

    /**
     * Waits for the first promise to settle (resolve or reject).
     * 
     * @param {Cons|Array} promises - List of promises  
     * @returns {Promise} Promise that settles with first result
     */
    'js-promise-race': (promises) => {
        let arr;
        if (isList(promises)) {
            arr = toArray(promises);
        } else if (Array.isArray(promises)) {
            arr = promises;
        } else {
            throw new SchemeTypeError('js-promise-race', 1, 'list of promises', promises);
        }

        return Promise.race(arr);
    },

    /**
     * Waits for all promises to settle (resolve or reject).
     * Unlike promise-all, does not short-circuit on rejection.
     * 
     * @param {Cons|Array} promises - List of promises
     * @returns {Promise<Array>} Promise that resolves to array of outcome objects
     */
    'js-promise-all-settled': (promises) => {
        let arr;
        if (isList(promises)) {
            arr = toArray(promises);
        } else if (Array.isArray(promises)) {
            arr = promises;
        } else {
            throw new SchemeTypeError('js-promise-all-settled', 1, 'list of promises', promises);
        }

        return Promise.allSettled(arr);
    }
};

