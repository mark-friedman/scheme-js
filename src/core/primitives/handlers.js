/**
 * @fileoverview The handlers in force, as `with-exception-handler` and the
 * raises written in Scheme read and set them ((scheme-js handlers),
 * src/core/scheme/handlers.scm): the list the runtime keeps, and the
 * procedure a driver with no interpreter
 * hands an error JavaScript threw to (`handlerList` and `errorRaiser` in
 * src/core/interpreter/unwind.js); and the procedure compiled code's escape
 * procedures leave extents with (`escapeLeaver`).
 */

import { handlerList, errorRaiser, escapeLeaver } from '../interpreter/unwind.js';
import { Cons } from '../interpreter/cons.js';
import { SchemeTypeError } from '../interpreter/errors.js';
import { isCompiledProcedure } from '../interpreter/values.js';

/**
 * The handlers primitives.
 * @type {Object<string, Function>}
 */
export const handlerPrimitives = {
    /**
     * The handlers in force: a list of `(handler . winds)`, innermost first.
     * @returns {Cons|null}
     */
    '%handlers': () => handlerList.v,

    /**
     * Makes a list of handlers the ones in force.
     * @param {Cons|null} handlers - The list.
     * @returns {undefined}
     */
    '%set-handlers!': (handlers) => {
        if (handlers !== null && !(handlers instanceof Cons)) {
            throw new SchemeTypeError('%set-handlers!', 1, 'list', handlers);
        }
        handlerList.v = handlers;
        return undefined;
    },

    /**
     * Makes a procedure the one a driver with no interpreter hands an error
     * JavaScript threw to while a handler is in force.
     * @param {Function} raise - The procedure.
     * @returns {undefined}
     */
    '%set-error-raiser!': (raise) => {
        if (typeof raise !== 'function') {
            throw new SchemeTypeError('%set-error-raiser!', 1, 'procedure', raise);
        }
        // Keep the prebuilt compiled raiser if one is already installed so a
        // fresh interpreted library load in tests never binds errorRaiser to an
        // interpreted closure on a private interpreter.
        if (errorRaiser.v === null || !isCompiledProcedure(errorRaiser.v) || isCompiledProcedure(raise)) {
            errorRaiser.v = raise;
        }
        return undefined;
    },

    /**
     * Makes a procedure the one compiled code's escape procedures call when
     * extents have been entered since their region was: given the escape,
     * the region's winds and the value, it leaves the extents and calls the
     * escape again (`escapeLeaver` in src/core/interpreter/unwind.js).
     * @param {Function} leaver - The procedure.
     * @returns {undefined}
     */
    '%set-escape-leaver!': (leaver) => {
        if (typeof leaver !== 'function') {
            throw new SchemeTypeError('%set-escape-leaver!', 1, 'procedure', leaver);
        }
        // As for the error raiser: the prebuilt compiled one is kept.
        if (escapeLeaver.v === null || !isCompiledProcedure(escapeLeaver.v) || isCompiledProcedure(leaver)) {
            escapeLeaver.v = leaver;
        }
        return undefined;
    }
};
