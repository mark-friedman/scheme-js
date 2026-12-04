/**
 * @fileoverview The JavaScript core under SRFI 151 bitwise operations.
 *
 * Everything SRFI 151 defines is Scheme, in `src/extras/scheme/bitwise.scm`,
 * except what needs JavaScript's operators on integers: an exact integer, taken
 * as a `BigInt`, has `&`, `|`, `^` and shifts that already treat it as an infinite
 * two's-complement bit string, which is exactly SRFI 151's model, and which
 * Scheme arithmetic could only imitate a bit at a time. Population count and
 * length are here for the same reason: both read the integer's binary digits.
 *
 * An exact integer up to 2^53 is a JavaScript number, and most that these are
 * given are -- the compiler's sets of locals are such integers -- so each
 * operation works on numbers while its arguments and result are numbers, and
 * on `BigInt`s only past them: converting every argument to a `BigInt` and the
 * result back cost the compiler a tenth of the time it spent generating code
 * under the tier. JavaScript's operators on numbers work on 32 bits, so an
 * integer that does not fit is taken as two halves, its low 32 bits and the
 * rest, each of which they can work on; for an integer up to 2^53 the rest is
 * under 2^21 either way from zero, and the bits above the 53rd are all its
 * sign, as the infinite bit string's are.
 *
 * The names are `%`-prefixed and `151.sld` exports them under SRFI 151's own,
 * so that a program sees them only by importing the library. The associative
 * operations take any number of arguments themselves rather than through a
 * Scheme wrapper, since a wrapper's rest list would be allocated on every call
 * and they are what a bit set's union, intersection and difference are made of.
 */

import { isRational, bitLength } from '../../core/primitives/rational.js';
import { SchemeTypeError } from '../../core/interpreter/errors.js';
import { exactInteger as schemeInteger } from '../../core/interpreter/number_representation.js';

// =============================================================================
// Exact integers as numbers and as BigInts
// =============================================================================

/** 2^32, the weight of an integer's bits above its low 32. */
const TWO_32 = 4294967296;

/**
 * Whether a value is an exact integer held as a number, which an integral
 * number is: an inexact integer is a `Flonum`, and an exact integer past 2^53 a
 * `BigInt`.
 * @param {*} x - The value.
 * @returns {boolean}
 */
function isSmall(x) {
  return Number.isSafeInteger(x);
}

/**
 * The bits of an integer above its low 32, as an integer: for one up to 2^53,
 * under 2^21 either way from zero.
 * @param {number} x - An integer up to 2^53.
 * @returns {number}
 */
function high(x) {
  return (x - (x >>> 0)) / TWO_32;
}

/**
 * The integer whose bits above the low 32 are one integer and whose low 32 are
 * another, as Scheme holds it. For high bits under 2^21 either way from zero
 * it is from -2^53 to 2^53 - 1, and two operands above -2^53 can make -2^53
 * itself (`bitwise-and` of -2^53 + 2^32 and -2^53 + 2^33), which is past the
 * safe range and so a `BigInt`.
 * @param {number} hi - The high bits, an integer.
 * @param {number} lo - The low 32 bits, from 0 to 2^32 - 1.
 * @returns {number|bigint}
 */
function join(hi, lo) {
  const n = hi * TWO_32 + lo;
  return Number.isSafeInteger(n) ? n : schemeInteger(BigInt(n));
}

/**
 * An argument as a `BigInt`, which it must be an exact integer to become.
 * @param {string} who - The procedure, for the message.
 * @param {number} position - The argument's position, from 1.
 * @param {*} value - The argument.
 * @returns {bigint} Its value.
 */
function exactInteger(who, position, value) {
  if (typeof value === 'number' && Number.isInteger(value)) return BigInt(value);
  if (typeof value === 'bigint') return value;
  if (isRational(value) && value.exact !== false && value.denominator === 1n) return value.numerator;
  throw new SchemeTypeError(who, position, 'exact integer', value);
}

// =============================================================================
// The associative operations
// =============================================================================

/**
 * The bits set in both of two integers up to 2^53.
 * @param {number} a - One.
 * @param {number} b - The other.
 * @returns {number|bigint} A `BigInt` only for -2^53 (`join`).
 */
function and(a, b) {
  if ((a | 0) === a && (b | 0) === b) return a & b;
  return join(high(a) & high(b), ((a >>> 0) & (b >>> 0)) >>> 0);
}

/**
 * The bits set in either of two integers up to 2^53.
 * @param {number} a - One.
 * @param {number} b - The other.
 * @returns {number|bigint} A `BigInt` only for -2^53 (`join`).
 */
function ior(a, b) {
  if ((a | 0) === a && (b | 0) === b) return a | b;
  return join(high(a) | high(b), ((a >>> 0) | (b >>> 0)) >>> 0);
}

/**
 * The bits set in one of two integers up to 2^53 and not the other.
 * @param {number} a - One.
 * @param {number} b - The other.
 * @returns {number|bigint} A `BigInt` only for -2^53 (`join`).
 */
function xor(a, b) {
  if ((a | 0) === a && (b | 0) === b) return a ^ b;
  return join(high(a) ^ high(b), ((a >>> 0) ^ (b >>> 0)) >>> 0);
}

/**
 * An associative operation over its arguments from one on, as `BigInt`s: from
 * the first argument past 2^53, or the first after the result so far has
 * become -2^53, and every one after it.
 *
 * What the arguments before it came to is combined with it only if it is not
 * the operation's identity, as it is when the first argument is past 2^53:
 * the compiler's sets of a procedure's locals are past 2^53 once it has more
 * than 53 locals, and the conversion and operation spared are about a quarter
 * of the time of `bitwise-ior` on one of them and a small integer.
 * @param {string} who - The procedure, for the message.
 * @param {function(bigint, bigint): bigint} op - The operation.
 * @param {number} identity - The operation's identity, as a number.
 * @param {number|bigint} acc - What the arguments before it came to.
 * @param {Array<*>} is - The arguments.
 * @param {number} from - The index of the first not yet taken.
 * @returns {number|bigint} The result, as Scheme holds an exact integer.
 */
function onBigInts(who, op, identity, acc, is, from) {
  let result = exactInteger(who, from + 1, is[from]);
  if (acc !== identity) result = op(BigInt(acc), result);
  for (let k = from + 1; k < is.length; k++) result = op(result, exactInteger(who, k + 1, is[k]));
  return schemeInteger(result);
}

/** The `BigInt` operations, for `onBigInts`. */
const bigAnd = (a, b) => a & b;
const bigIor = (a, b) => a | b;
const bigXor = (a, b) => a ^ b;

// =============================================================================
// Counting bits
// =============================================================================

/**
 * The number of 1 bits in 32 bits.
 * @param {number} x - The bits, as an integer from 0 to 2^32 - 1.
 * @returns {number}
 */
function popCount32(x) {
  x -= (x >>> 1) & 0x55555555;
  x = (x & 0x33333333) + ((x >>> 2) & 0x33333333);
  return Math.imul((x + (x >>> 4)) & 0x0F0F0F0F, 0x01010101) >>> 24;
}

/**
 * The number of 1 bits in a non-negative integer.
 * @param {bigint} n - The integer, at least 0.
 * @returns {bigint} The count.
 */
function popCount(n) {
  let count = 0n;
  for (const digit of n.toString(2)) if (digit === '1') count++;
  return count;
}

/**
 * The bits that differ from an integer's sign, as a non-negative integer: the
 * integer itself if it is not negative, its complement if it is.
 * @param {number} n - An integer up to 2^53.
 * @returns {number}
 */
function magnitude(n) {
  return n >= 0 ? n : -n - 1;
}

// =============================================================================
// The primitives
// =============================================================================

/**
 * The bitwise primitives: the operations that need JavaScript's operators on
 * integers. Each gives its result as Scheme holds an exact integer, a number
 * in the safe range (number_representation.js).
 */
/**
 * Direct 2-arg `bitwise-and` without rest-array allocation (used by both the
 * `%bitwise-and` primitive and compiled code's runtime fallback).
 * @param {*} a - First exact integer.
 * @param {*} b - Second exact integer.
 * @returns {number|bigint}
 */
export function bitAnd2(a, b) {
  if (isSmall(a) && isSmall(b)) return and(a, b);
  return schemeInteger(exactInteger('bitwise-and', 1, a) & exactInteger('bitwise-and', 2, b));
}

/**
 * Direct 2-arg `bitwise-ior` without rest-array allocation.
 * @param {*} a - First exact integer.
 * @param {*} b - Second exact integer.
 * @returns {number|bigint}
 */
export function bitIor2(a, b) {
  if (isSmall(a) && isSmall(b)) return ior(a, b);
  return schemeInteger(exactInteger('bitwise-ior', 1, a) | exactInteger('bitwise-ior', 2, b));
}

/**
 * Direct 2-arg `bitwise-xor` without rest-array allocation.
 * @param {*} a - First exact integer.
 * @param {*} b - Second exact integer.
 * @returns {number|bigint}
 */
export function bitXor2(a, b) {
  if (isSmall(a) && isSmall(b)) return xor(a, b);
  return schemeInteger(exactInteger('bitwise-xor', 1, a) ^ exactInteger('bitwise-xor', 2, b));
}

/**
 * Direct 2-arg `bit-set?` testing bit `index` of exact integer `i` without
 * allocating a shifted copy for small integers or out-of-range BigInt indices.
 * @param {*} index - Non-negative exact integer bit position.
 * @param {*} i - Exact integer.
 * @returns {boolean}
 */
export function bitSet2(index, i) {
  if (typeof index === 'number' && Number.isSafeInteger(index) && index >= 0) {
    if (isSmall(i)) {
      if (index < 32) return (((i >>> 0) >>> index) & 1) !== 0;
      if (index < 53) return ((high(i) >> (index - 32)) & 1) !== 0;
      return i < 0;
    }
    const n = exactInteger('bit-set?', 2, i);
    return ((n >> BigInt(index)) & 1n) !== 0n;
  }
  const k = exactInteger('bit-set?', 1, index);
  if (k < 0n) throw new SchemeTypeError('bit-set?', 1, 'non-negative exact integer', index);
  const n = exactInteger('bit-set?', 2, i);
  return ((n >> k) & 1n) !== 0n;
}

export const bitwisePrimitives = {
  /**
   * SRFI 151's `bitwise-not`: every bit inverted (`-1 - i`).
   * @param {number|bigint} i - An exact integer.
   * @returns {number|bigint}
   */
  '%bitwise-not': function (i) {
    if (typeof i === 'number') {
      if ((i | 0) === i) return ~i;
      if (Number.isSafeInteger(i)) {
        const r = -1 - i;
        return Number.isSafeInteger(r) ? r : schemeInteger(-1n - BigInt(i));
      }
    }
    return schemeInteger(~exactInteger('bitwise-not', 1, i));
  },

  /**
   * SRFI 151's `bitwise-and`: the bits set in every argument.
   * @param {...(number|bigint)} is - Exact integers.
   * @returns {number|bigint} -1 for none.
   */
  '%bitwise-and': function (a, b) {
    const len = arguments.length;
    if (len === 2) return bitAnd2(a, b);
    let acc = -1;
    for (let k = 0; k < len; k++) {
      const i = arguments[k];
      if (!isSmall(i) || !isSmall(acc)) return onBigInts('bitwise-and', bigAnd, -1, acc, arguments, k);
      acc = and(acc, i);
    }
    return acc;
  },

  /**
   * SRFI 151's `bitwise-ior`: the bits set in any argument.
   * @param {...(number|bigint)} is - Exact integers.
   * @returns {number|bigint} 0 for none.
   */
  '%bitwise-ior': function (a, b) {
    const len = arguments.length;
    if (len === 2) return bitIor2(a, b);
    let acc = 0;
    for (let k = 0; k < len; k++) {
      const i = arguments[k];
      if (!isSmall(i) || !isSmall(acc)) return onBigInts('bitwise-ior', bigIor, 0, acc, arguments, k);
      acc = ior(acc, i);
    }
    return acc;
  },

  /**
   * SRFI 151's `bitwise-xor`: the bits set in an odd number of arguments.
   * @param {...(number|bigint)} is - Exact integers.
   * @returns {number|bigint} 0 for none.
   */
  '%bitwise-xor': function (a, b) {
    const len = arguments.length;
    if (len === 2) return bitXor2(a, b);
    let acc = 0;
    for (let k = 0; k < len; k++) {
      const i = arguments[k];
      if (!isSmall(i) || !isSmall(acc)) return onBigInts('bitwise-xor', bigXor, 0, acc, arguments, k);
      acc = xor(acc, i);
    }
    return acc;
  },

  /**
   * SRFI 151's `bit-set?`: whether bit `index` of `i` is 1.
   * @param {number|bigint} index - Non-negative exact integer.
   * @param {number|bigint} i - Exact integer.
   * @returns {boolean}
   */
  '%bit-set?': bitSet2,

  /**
   * SRFI 151's `arithmetic-shift`: shifted left by `count`, or right, rounding
   * towards negative infinity, by minus `count`. On numbers while the result
   * is one: a shift right always, a shift left while it stays under 2^53.
   * @param {number|bigint} i - An exact integer.
   * @param {number|bigint} count - An exact integer.
   * @returns {number|bigint}
   */
  '%arithmetic-shift': (i, count) => {
    if (isSmall(i) && isSmall(count)) {
      if (count <= 0) {
        if ((i | 0) === i) return count <= -32 ? (i < 0 ? -1 : 0) : i >> -count;
        return count <= -53 ? (i < 0 ? -1 : 0) : Math.floor(i / 2 ** -count);
      }
      if (i === 0) return 0;
      if (count < 53) {
        const shifted = i * 2 ** count;
        if (Number.isSafeInteger(shifted)) return shifted;
      }
    }
    const n = exactInteger('arithmetic-shift', 1, i);
    const k = exactInteger('arithmetic-shift', 2, count);
    return schemeInteger(k >= 0n ? n << k : n >> -k);
  },

  /**
   * SRFI 151's `bit-count`: how many bits differ from the sign -- the 1 bits
   * of a non-negative integer, the 0 bits of a negative one.
   * @param {number|bigint} i - An exact integer.
   * @returns {number}
   */
  '%bit-count': (i) => {
    if (isSmall(i)) {
      const m = magnitude(i);
      return popCount32(m >>> 0) + popCount32(high(m));
    }
    const n = exactInteger('bit-count', 1, i);
    return schemeInteger(popCount(n >= 0n ? n : -n - 1n));
  },

  /**
   * SRFI 151's `integer-length`: how many bits the integer needs beside its
   * sign.
   * @param {number|bigint} i - An exact integer.
   * @returns {number}
   */
  '%integer-length': (i) => {
    if (isSmall(i)) {
      const m = magnitude(i);
      const hi = high(m);
      return hi > 0 ? 64 - Math.clz32(hi) : 32 - Math.clz32(m >>> 0);
    }
    const n = exactInteger('integer-length', 1, i);
    const m = n >= 0n ? n : -n - 1n;
    return m === 0n ? 0 : m.toString(2).length;
  }
};
