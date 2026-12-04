/**
 * Rational Number Support for Scheme.
 * 
 * Implements exact rational numbers (fractions) per R7RS §6.2.
 * Rationals are represented as numerator/denominator pairs using BigInt for
 * arbitrary precision. They maintain an `exact` flag for R7RS compliance.
 */

// =============================================================================
// Helper Functions
// =============================================================================

/**
 * Computes the greatest common divisor of two safe non-negative JS integers
 * using the Euclidean algorithm, avoiding BigInt allocations in the common
 * small-fraction case.
 * @param {number} a
 * @param {number} b
 * @returns {number}
 */
function gcdNumber(a, b) {
    a = a < 0 ? -a : a;
    b = b < 0 ? -b : b;
    while (b !== 0) {
        const t = b;
        b = a % b;
        a = t;
    }
    return a;
}

/** Threshold below which the product of two integers stays within 53 bits. */
const HALF_SAFE = 67108864; // 2^26
const HALF_SAFE_BIG = 67108864n;
const MAX_SAFE_BIG = 9007199254740991n;
const MIN_SAFE_BIG = -9007199254740991n;

/**
 * Computes the greatest common divisor using Euclidean algorithm.
 * Works with BigInt, delegating to `gcdNumber` when both operands fit in
 * safe JS numbers.
 * @param {bigint} a 
 * @param {bigint} b 
 * @returns {bigint}
 */
function gcdBigInt(a, b) {
    a = a < 0n ? -a : a;
    b = b < 0n ? -b : b;
    if (a <= MAX_SAFE_BIG && b <= MAX_SAFE_BIG) {
        return BigInt(gcdNumber(Number(a), Number(b)));
    }
    while (b !== 0n) {
        const t = b;
        b = a % b;
        a = t;
    }
    return a;
}

/**
 * How many bits a positive integer takes.
 * @param {bigint} n - The integer.
 * @returns {number}
 */
export function bitLength(n) {
    const hex = n.toString(16);
    return 4 * (hex.length - 1) + (32 - Math.clz32(parseInt(hex[0], 16)));
}

/** The largest integer below which every integer is a double. */
const DOUBLE_INTEGERS = 2n ** 53n;

/**
 * The double nearest the quotient of two integers, a tie going to the even
 * one, as IEEE 754 rounds.
 *
 * When both integers are doubles that is one division, which IEEE 754 rounds
 * correctly. Otherwise converting each to a double first rounds twice, and
 * past 2^1024 divides infinity by infinity: `(inexact (/ (+ (expt 10 400) 1)
 * (expt 10 399)))` was +nan.0. So the quotient is taken exactly, scaled by the
 * power of two that puts 53 significant bits before the binary point -- fewer
 * for a subnormal, whose last bit is 2^-1074 -- and rounded there; the
 * rounded integer is then a double, and scaling it back is exact.
 * @param {bigint} n - The numerator.
 * @param {bigint} d - The denominator, positive.
 * @returns {number}
 */
export function ratioToNumber(n, d) {
    if (-DOUBLE_INTEGERS <= n && n <= DOUBLE_INTEGERS && d <= DOUBLE_INTEGERS) {
        return Number(n) / Number(d);
    }
    const a = n < 0n ? -n : n;
    // e with 2^e <= a/d < 2^(e+1).
    let e = bitLength(a) - bitLength(d);
    if (e >= 0 ? a < d << BigInt(e) : a << BigInt(-e) < d) e -= 1;
    if (e >= 1024) return n < 0n ? -Infinity : Infinity;
    const shift = Math.min(52 - e, 1074);
    const p = shift >= 0 ? a << BigInt(shift) : a;
    const q = shift >= 0 ? d : d << BigInt(-shift);
    let m = p / q;
    const twiceRemainder = (p % q) * 2n;
    if (twiceRemainder > q || (twiceRemainder === q && (m & 1n) === 1n)) m += 1n;
    const magnitude = Number(m) * 2 ** -shift;
    return n < 0n ? -magnitude : magnitude;
}

// =============================================================================
// Rational Class
// =============================================================================

/**
 * Represents a rational number (fraction).
 * 
 * Invariants:
 * - numerator and denominator are always BigInt
 * - denominator is always positive
 * - numerator and denominator are always coprime (reduced form)
 * - denominator is never zero
 */
export class Rational {
    /**
     * Creates a new Rational number in lowest terms.
     *
     * Small rationals (`|num| < 2^26` and `den < 2^26`) store their reduced
     * components in `_n` and `_d` as plain JS numbers so arithmetic and
     * comparisons avoid BigInt allocations; `.numerator` and `.denominator`
     * materialize `BigInt` values lazily on demand.
     *
     * @param {bigint|number} numerator - The numerator
     * @param {bigint|number} denominator - The denominator (default: 1n)
     * @param {boolean} [exact=true] - Whether this rational is exact
     * @param {boolean} [reduced=false] - Internal: true when already normalized and reduced
     */
    constructor(numerator, denominator = 1n, exact = true, reduced = false) {
        this._n = 0;
        this._d = 0;
        this._num = null;
        this._den = null;
        this.exact = exact;

        if (reduced) {
            if (typeof numerator === 'number') {
                if (numerator > -HALF_SAFE && numerator < HALF_SAFE && denominator < HALF_SAFE) {
                    this._n = numerator;
                    this._d = denominator;
                } else {
                    this._num = BigInt(numerator);
                    this._den = BigInt(denominator);
                }
            } else {
                this._num = numerator;
                this._den = denominator;
                if (numerator > -HALF_SAFE_BIG && numerator < HALF_SAFE_BIG && denominator < HALF_SAFE_BIG) {
                    this._n = Number(numerator);
                    this._d = Number(denominator);
                }
            }
            return;
        }

        // Fast path when both numerator and denominator arrive as safe JS integers.
        if (typeof numerator === 'number' && typeof denominator === 'number') {
            if (!Number.isInteger(numerator)) {
                throw new Error('Rational: numerator must be an integer');
            }
            if (!Number.isInteger(denominator)) {
                throw new Error('Rational: denominator must be an integer');
            }
            if (denominator === 0) {
                throw new Error('Rational: division by zero');
            }
            if (Number.isSafeInteger(numerator) && Number.isSafeInteger(denominator)) {
                if (denominator < 0) {
                    numerator = -numerator;
                    denominator = -denominator;
                }
                const g = gcdNumber(numerator, denominator);
                const rn = numerator / g;
                const rd = denominator / g;
                if (rn > -HALF_SAFE && rn < HALF_SAFE && rd < HALF_SAFE) {
                    this._n = rn;
                    this._d = rd;
                } else {
                    this._num = BigInt(rn);
                    this._den = BigInt(rd);
                }
                return;
            }
            numerator = BigInt(numerator);
            denominator = BigInt(denominator);
        } else {
            // Convert to BigInt if needed
            if (typeof numerator === 'number') {
                if (!Number.isInteger(numerator)) {
                    throw new Error('Rational: numerator must be an integer');
                }
                numerator = BigInt(numerator);
            }
            if (typeof denominator === 'number') {
                if (!Number.isInteger(denominator)) {
                    throw new Error('Rational: denominator must be an integer');
                }
                denominator = BigInt(denominator);
            }
        }

        if (typeof numerator !== 'bigint') {
            throw new Error('Rational: numerator must be an integer or BigInt');
        }
        if (typeof denominator !== 'bigint') {
            throw new Error('Rational: denominator must be an integer or BigInt');
        }
        if (denominator === 0n) {
            throw new Error('Rational: division by zero');
        }

        // Ensure denominator is positive
        if (denominator < 0n) {
            numerator = -numerator;
            denominator = -denominator;
        }

        // Reduce to lowest terms (using safe-integer GCD when operands fit)
        if (numerator >= MIN_SAFE_BIG && numerator <= MAX_SAFE_BIG && denominator <= MAX_SAFE_BIG) {
            const n = Number(numerator);
            const d = Number(denominator);
            const g = gcdNumber(n, d);
            const rn = n / g;
            const rd = d / g;
            if (rn > -HALF_SAFE && rn < HALF_SAFE && rd < HALF_SAFE) {
                this._n = rn;
                this._d = rd;
                if (g === 1) {
                    this._num = numerator;
                    this._den = denominator;
                }
            } else {
                this._num = g === 1 ? numerator : BigInt(rn);
                this._den = g === 1 ? denominator : BigInt(rd);
            }
        } else {
            const g = gcdBigInt(numerator, denominator);
            this._num = g === 1n ? numerator : numerator / g;
            this._den = g === 1n ? denominator : denominator / g;
        }
    }

    /**
     * Exact numerator as a `BigInt` (materialized lazily for small rationals).
     * @returns {bigint}
     */
    get numerator() {
        return this._num !== null ? this._num : (this._num = BigInt(this._n));
    }

    /**
     * Exact positive denominator as a `BigInt` (materialized lazily for small rationals).
     * @returns {bigint}
     */
    get denominator() {
        return this._den !== null ? this._den : (this._den = BigInt(this._d));
    }

    /**
     * Constructs a Rational from already-reduced BigInt numerator and positive
     * denominator, skipping GCD reduction.
     * @param {bigint} numerator
     * @param {bigint} denominator
     * @param {boolean} [exact=true]
     * @returns {Rational}
     */
    static raw(numerator, denominator, exact = true) {
        return new Rational(numerator, denominator, exact, true);
    }

    /**
     * Constructs a reduced Rational from two safe JS numbers (`|n|, |d| <= 2^53`),
     * performing sign normalization and Euclidean GCD in unboxed numbers and
     * skipping BigInt allocation when the reduced result fits below `2^26`.
     * @param {number} num
     * @param {number} den
     * @param {boolean} [exact=true]
     * @returns {Rational}
     */
    static fromSafeNumbers(num, den, exact = true) {
        if (den < 0) {
            num = -num;
            den = -den;
        }
        const g = gcdNumber(num, den);
        return new Rational(num / g, den / g, exact, true);
    }

    /**
     * Creates a Rational from a number (if exact integer).
     * @param {number|bigint} n 
     * @returns {Rational}
     */
    static fromNumber(n) {
        if (typeof n === 'bigint') {
            return new Rational(n, 1n, true, true);
        }
        if (Number.isInteger(n)) {
            if (Number.isSafeInteger(n)) {
                return new Rational(n, 1, true, true);
            }
            return new Rational(BigInt(n), 1n, true, true);
        }
        throw new Error('Cannot convert inexact number to exact rational');
    }

    /**
     * Returns true if this rational represents an integer.
     * @returns {boolean}
     */
    isInteger() {
        return this._d !== 0 ? this._d === 1 : this._den === 1n;
    }

    /**
     * Converts to the nearest JavaScript number.
     * @returns {number}
     */
    toNumber() {
        if (this._d !== 0) return this._n / this._d;
        return ratioToNumber(this.numerator, this.denominator);
    }

    /**
     * Returns the rational's string representation.
     * @returns {string}
     */
    toString() {
        if (this._d !== 0) {
            return this._d === 1 ? String(this._n) : `${this._n}/${this._d}`;
        }
        if (this._den === 1n) {
            return String(this._num);
        }
        return `${this._num}/${this._den}`;
    }

    /**
     * Adds two rationals (or a rational and an exact integer).
     * @param {Rational|bigint|number} other 
     * @returns {Rational}
     */
    add(other) {
        if (other instanceof Rational) {
            const exact = this.exact && other.exact;
            if (this._d !== 0 && other._d !== 0) {
                const num = this._n * other._d + other._n * this._d;
                const den = this._d * other._d;
                if (Number.isSafeInteger(num) && Number.isSafeInteger(den)) {
                    return Rational.fromSafeNumbers(num, den, exact);
                }
            }
            return new Rational(
                this.numerator * other.denominator + other.numerator * this.denominator,
                this.denominator * other.denominator,
                exact
            );
        }
        if (typeof other === 'number' && Number.isSafeInteger(other)) {
            if (this._d !== 0 && other > -HALF_SAFE && other < HALF_SAFE) {
                const num = this._n + other * this._d;
                if (Number.isSafeInteger(num)) {
                    // Adding an integer preserves gcd(num, den) === 1.
                    return new Rational(num, this._d, this.exact, true);
                }
            }
            return new Rational(this.numerator + BigInt(other) * this.denominator, this.denominator, this.exact, true);
        }
        if (typeof other === 'bigint') {
            return new Rational(this.numerator + other * this.denominator, this.denominator, this.exact, true);
        }
        other = Rational._coerce(other);
        return this.add(other);
    }

    /**
     * Subtracts another rational (or exact integer) from this one.
     * @param {Rational|bigint|number} other 
     * @returns {Rational}
     */
    subtract(other) {
        if (other instanceof Rational) {
            const exact = this.exact && other.exact;
            if (this._d !== 0 && other._d !== 0) {
                const num = this._n * other._d - other._n * this._d;
                const den = this._d * other._d;
                if (Number.isSafeInteger(num) && Number.isSafeInteger(den)) {
                    return Rational.fromSafeNumbers(num, den, exact);
                }
            }
            return new Rational(
                this.numerator * other.denominator - other.numerator * this.denominator,
                this.denominator * other.denominator,
                exact
            );
        }
        if (typeof other === 'number' && Number.isSafeInteger(other)) {
            if (this._d !== 0 && other > -HALF_SAFE && other < HALF_SAFE) {
                const num = this._n - other * this._d;
                if (Number.isSafeInteger(num)) {
                    return new Rational(num, this._d, this.exact, true);
                }
            }
            return new Rational(this.numerator - BigInt(other) * this.denominator, this.denominator, this.exact, true);
        }
        if (typeof other === 'bigint') {
            return new Rational(this.numerator - other * this.denominator, this.denominator, this.exact, true);
        }
        other = Rational._coerce(other);
        return this.subtract(other);
    }

    /**
     * Multiplies two rationals (or a rational and an exact integer).
     * @param {Rational|bigint|number} other 
     * @returns {Rational}
     */
    multiply(other) {
        if (other instanceof Rational) {
            const exact = this.exact && other.exact;
            if (this._d !== 0 && other._d !== 0) {
                const num = this._n * other._n;
                const den = this._d * other._d;
                if (Number.isSafeInteger(num) && Number.isSafeInteger(den)) {
                    return Rational.fromSafeNumbers(num, den, exact);
                }
            }
            return new Rational(
                this.numerator * other.numerator,
                this.denominator * other.denominator,
                exact
            );
        }
        if (typeof other === 'number' && Number.isSafeInteger(other)) {
            if (this._d !== 0 && other > -HALF_SAFE && other < HALF_SAFE) {
                return Rational.fromSafeNumbers(this._n * other, this._d, this.exact);
            }
            return new Rational(this.numerator * BigInt(other), this.denominator, this.exact);
        }
        if (typeof other === 'bigint') {
            return new Rational(this.numerator * other, this.denominator, this.exact);
        }
        other = Rational._coerce(other);
        return this.multiply(other);
    }

    /**
     * Divides this rational by another (or an exact integer).
     * @param {Rational|bigint|number} other 
     * @returns {Rational}
     */
    divide(other) {
        if (other instanceof Rational) {
            if (other._d !== 0 ? other._n === 0 : other._num === 0n) {
                throw new Error('Rational: division by zero');
            }
            const exact = this.exact && other.exact;
            if (this._d !== 0 && other._d !== 0) {
                const num = this._n * other._d;
                const den = this._d * other._n;
                if (Number.isSafeInteger(num) && Number.isSafeInteger(den)) {
                    return Rational.fromSafeNumbers(num, den, exact);
                }
            }
            return new Rational(
                this.numerator * other.denominator,
                this.denominator * other.numerator,
                exact
            );
        }
        if (typeof other === 'number' && Number.isSafeInteger(other)) {
            if (other === 0) throw new Error('Rational: division by zero');
            if (this._d !== 0 && other > -HALF_SAFE && other < HALF_SAFE) {
                return Rational.fromSafeNumbers(this._n, this._d * other, this.exact);
            }
            return new Rational(this.numerator, this.denominator * BigInt(other), this.exact);
        }
        if (typeof other === 'bigint') {
            if (other === 0n) throw new Error('Rational: division by zero');
            return new Rational(this.numerator, this.denominator * other, this.exact);
        }
        other = Rational._coerce(other);
        return this.divide(other);
    }

    /**
     * Returns the negation of this rational.
     * @returns {Rational}
     */
    negate() {
        if (this._d !== 0) return new Rational(-this._n, this._d, this.exact, true);
        return new Rational(-this._num, this._den, this.exact, true);
    }

    /**
     * Returns the absolute value.
     * @returns {Rational}
     */
    abs() {
        if (this._d !== 0) {
            return new Rational(this._n < 0 ? -this._n : this._n, this._d, this.exact, true);
        }
        const absNum = this._num < 0n ? -this._num : this._num;
        return new Rational(absNum, this._den, this.exact, true);
    }

    /**
     * Compares this rational to another rational or exact integer without
     * allocating wrapper objects.
     * @param {Rational|bigint|number} other 
     * @returns {number} -1, 0, or 1
     */
    compareTo(other) {
        if (other instanceof Rational) {
            if (this._d !== 0 && other._d !== 0) {
                const lhs = this._n * other._d;
                const rhs = other._n * this._d;
                return lhs < rhs ? -1 : lhs > rhs ? 1 : 0;
            }
            const diff = this.numerator * other.denominator - other.numerator * this.denominator;
            return diff < 0n ? -1 : diff > 0n ? 1 : 0;
        }
        if (typeof other === 'number' && Number.isSafeInteger(other)) {
            if (this._d !== 0 && other > -HALF_SAFE && other < HALF_SAFE) {
                const rhs = other * this._d;
                return this._n < rhs ? -1 : this._n > rhs ? 1 : 0;
            }
            const diff = this.numerator - BigInt(other) * this.denominator;
            return diff < 0n ? -1 : diff > 0n ? 1 : 0;
        }
        if (typeof other === 'bigint') {
            const diff = this.numerator - other * this.denominator;
            return diff < 0n ? -1 : diff > 0n ? 1 : 0;
        }
        other = Rational._coerce(other);
        return this.compareTo(other);
    }

    /**
     * Checks equality with another rational.
     * @param {Rational|bigint|number} other 
     * @returns {boolean}
     */
    equals(other) {
        if (other instanceof Rational) {
            if (this._d !== 0 && other._d !== 0) {
                return this._n === other._n && this._d === other._d;
            }
            return this.numerator === other.numerator && this.denominator === other.denominator;
        }
        if (typeof other === 'number' && Number.isSafeInteger(other)) {
            if (this._d !== 0) return this._d === 1 && this._n === other;
            return this._den === 1n && this._num === BigInt(other);
        }
        if (typeof other === 'bigint') {
            return this.denominator === 1n && this.numerator === other;
        }
        other = Rational._coerce(other);
        return this.numerator === other.numerator &&
            this.denominator === other.denominator;
    }

    /**
     * Coerces a value to Rational.
     * @param {Rational|bigint|number} val
     * @returns {Rational}
     * @private
     */
    static _coerce(val) {
        if (val instanceof Rational) return val;
        if (typeof val === 'bigint') return new Rational(val, 1n, true);
        if (typeof val === 'number' && Number.isInteger(val)) {
            return new Rational(BigInt(val), 1n, false); // Number is inexact
        }
        throw new Error('Rational: cannot coerce non-integer to Rational');
    }
}

/**
 * Checks if a value is a Rational.
 * @param {*} val 
 * @returns {boolean}
 */
export function isRational(val) {
    return val instanceof Rational;
}

/**
 * Creates a Rational from numerator and denominator.
 * @param {bigint|number} num 
 * @param {bigint|number} den 
 * @returns {Rational}
 */
export function makeRational(num, den) {
    return new Rational(num, den);
}
