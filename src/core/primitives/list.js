/**
 * List Primitives for Scheme.
 * 
 * Provides basic pair and list operations for the Scheme runtime.
 * Implements R7RS §6.4 list procedures.
 * 
 * NOTE: Only primitives that REQUIRE JavaScript are implemented here.
 * Higher-level list procedures are in core.scm.
 */

import { Cons, cons, list } from '../interpreter/cons.js';
import { assertPair, isList } from '../interpreter/type_check.js';
import { SchemeTypeError } from '../interpreter/errors.js';

// =============================================================================
// List Primitives (JavaScript-required)
// =============================================================================

/**
 * List primitives exported to Scheme.
 */
export const listPrimitives = {
    /**
     * Constructs a pair.
     * @param {*} a - Car element.
     * @param {*} d - Cdr element.
     * @returns {Cons} New pair.
     */
    'cons': cons,

    /**
     * Returns the car of a pair.
     * @param {Cons} p - A pair.
     * @returns {*} The car element.
     */
    'car': (p) => {
        assertPair('car', 1, p);
        return p.car;
    },

    /**
     * Returns the cdr of a pair.
     * @param {Cons} p - A pair.
     * @returns {*} The cdr element.
     */
    'cdr': (p) => {
        assertPair('cdr', 1, p);
        return p.cdr;
    },

    /**
     * Constructs a list from arguments.
     */
    'list': list,

    // =========================================================================
    // Type Predicates (require JavaScript instanceof)
    // =========================================================================

    /**
     * Pair type predicate.
     * @param {*} p - Value to check.
     * @returns {boolean} True if p is a pair.
     */
    'pair?': (p) => p instanceof Cons,

    /**
     * Null check.
     * @param {*} p - Value to check.
     * @returns {boolean} True if p is null (empty list).
     */
    'null?': (p) => p === null,

    /**
     * List type predicate.
     * @param {*} p - Value to check.
     * @returns {boolean} True if p is a proper list.
     */
    'list?': (p) => isList(p),

    // =========================================================================
    // Mutators (require direct object mutation)
    // =========================================================================

    /**
     * Mutates the car of a pair.
     * @param {Cons} p - A pair.
     * @param {*} val - New value for car.
     * @returns {null} Unspecified.
     */
    'set-car!': (p, val) => {
        assertPair('set-car!', 1, p);
        p.car = val;
        return null; // R7RS: unspecified
    },

    /**
     * Mutates the cdr of a pair.
     * @param {Cons} p - A pair.
     * @param {*} val - New value for cdr.
     * @returns {null} Unspecified.
     */
    'set-cdr!': (p, val) => {
        assertPair('set-cdr!', 1, p);
        p.cdr = val;
        return null; // R7RS: unspecified
    },

    /**
     * Appends lists together.
     * @param {...*} args - Lists to append (last can be any value).
     * @returns {*} The concatenated list.
     */
    'append': (...args) => {
        if (args.length === 0) return null;
        if (args.length === 1) return args[0];

        // Append all but last, then attach last
        let result = args[args.length - 1];

        for (let i = args.length - 2; i >= 0; i--) {
            const lst = args[i];
            result = appendTwo(lst, result, i + 1);
        }
        return result;
    },

    /**
     * Reverses a proper list: a new list of its elements, last first.
     *
     * JavaScript, as `append` is. The loops that build a list -- `map` and
     * the rest of list.scm's, the expander's walks -- build it reversed and
     * reverse it once, and with nothing compiled a reversal written in Scheme
     * is a second interpreted pass as dear as the loop: `map` was slower so
     * than the recursion the loop replaced. Here it is one loop the
     * interpreter does not step through.
     *
     * One pass, checked as it goes rather than by `isList` first, which
     * would walk the list a second time: `slow` follows a pair for every
     * two `rest` passes, and meets it only if the list is circular.
     *
     * @param {*} lst - A proper list.
     * @returns {Cons|null} A new list of lst's elements, last first.
     * @throws {SchemeTypeError} If lst is not a proper list.
     */
    'reverse': (lst) => {
        let result = null;
        let rest = lst;
        let slow = lst;
        while (rest instanceof Cons) {
            result = new Cons(rest.car, result);
            rest = rest.cdr;
            if (!(rest instanceof Cons)) break;
            result = new Cons(rest.car, result);
            rest = rest.cdr;
            slow = slow.cdr;
            if (rest === slow) break;
        }
        if (rest !== null) {
            throw new SchemeTypeError('reverse', 1, 'list', lst);
        }
        return result;
    }
};

/**
 * Appends two lists (helper for n-ary append).
 *
 * A loop rather than recursion: recursing once per element overflowed the
 * JavaScript stack on a list of 10,000 elements, in either tier.
 *
 * @param {Cons|null} list1 - First list (must be proper).
 * @param {*} list2 - Second list (can be improper tail).
 * @param {number} argPos - Argument position for error reporting.
 * @returns {Cons|*} The concatenated list.
 * @throws {SchemeTypeError} If list1 is not a proper list.
 */
function appendTwo(list1, list2, argPos) {
    if (list1 === null) return list2;
    const head = new Cons(null, null);
    let last = head;
    let rest = list1;
    while (rest instanceof Cons) {
        const next = new Cons(rest.car, null);
        last.cdr = next;
        last = next;
        rest = rest.cdr;
    }
    if (rest !== null) {
        throw new SchemeTypeError('append', argPos, 'list', rest);
    }
    last.cdr = list2;
    return head.cdr;
}

// Mark primitives that should receive raw Scheme objects (no JS bridge wrapping)
listPrimitives['cons'].skipBridge = true;
listPrimitives['car'].skipBridge = true;
listPrimitives['cdr'].skipBridge = true;
listPrimitives['set-car!'].skipBridge = true;
listPrimitives['set-cdr!'].skipBridge = true;
listPrimitives['list'].skipBridge = true;
listPrimitives['append'].skipBridge = true;
listPrimitives['reverse'].skipBridge = true;
