/**
 * @fileoverview Mutable Scheme strings.
 *
 * R7RS lets a program change a string with `string-set!`, `string-fill!` and
 * `string-copy!`, and every string a procedure newly allocates may be changed
 * -- `make-string`'s, `string-append`'s, `substring`'s. A JavaScript string is
 * a value with no identity: it cannot be changed in place for everyone holding
 * it, and two strings with the same characters are the same value, so which
 * of them a `string-set!` meant could not be told. So a string that may be
 * changed is an object from the moment it is made.
 *
 * Inside, it keeps a JavaScript string until it is first changed, so a string
 * that never is -- nearly all of them -- costs one small object and keeps V8's
 * representation of it, which makes `string-append` close to free. The first
 * change splits it into an array of UTF-16 code units, and the string is joined
 * again only when it is next needed whole. A range of it is read as `slice`
 * says, so that what a range costs follows the range, not the whole string.
 *
 * Literals, the strings `symbol->string` returns, and strings that come from
 * JavaScript stay JavaScript strings, which R7RS allows to be immutable: a
 * `string-set!` on one is an error. A Scheme string crossing into JavaScript
 * becomes a JavaScript string holding its characters at that moment
 * (`schemeToJs` in `src/core/interpreter/js_interop.js`): JavaScript has no
 * mutable strings, so a string crosses as its value, as a number does.
 *
 * Positions count UTF-16 code units, as for every string here: a character
 * beyond the Basic Multilingual Plane takes two positions, and storing one
 * replaces one position with two.
 */

/**
 * Converts a slice of UTF-16 code units in `codes[start..end)` to a JS string.
 * Short slices use a direct loop (avoiding `subarray` view allocation), while
 * longer slices batch `String.fromCharCode.apply` in 4096-unit chunks.
 * @param {Uint16Array} codes
 * @param {number} start
 * @param {number} end
 * @returns {string}
 */
function codesToString(codes, start, end) {
    const len = end - start;
    if (len <= 0) return '';
    if (len <= 32) {
        let out = '';
        for (let i = start; i < end; i++) out += String.fromCharCode(codes[i]);
        return out;
    }
    if (len <= 4096) {
        return String.fromCharCode.apply(null, codes.subarray(start, end));
    }
    let out = '';
    for (let i = start; i < end; i += 4096) {
        const stop = i + 4096 < end ? i + 4096 : end;
        out += String.fromCharCode.apply(null, codes.subarray(i, stop));
    }
    return out;
}

/**
 * A string that may be changed.
 */
export class SchemeString {
    /**
     * @param {string} text - Its characters.
     */
    constructor(text) {
        /**
         * Its characters as a JavaScript string, valid unless `stale`.
         * @type {string}
         */
        this.text = text;

        /**
         * Its UTF-16 code units in a typed array once mutated with BMP
         * characters, avoiding per-unit 1-char string allocations.
         * @type {Uint16Array|null}
         */
        this.codes = null;

        /**
         * Fallback array of 1-char code-unit strings used only when an astral
         * mutation changes the code-unit length via `splice`.
         * @type {Array<string>|null}
         */
        this.units = null;

        /**
         * Whether `codes` or `units` holds changes `text` does not.
         * @type {boolean}
         */
        this.stale = false;
    }

    /**
     * Its characters as a JavaScript string.
     * @returns {string}
     */
    toString() {
        if (this.stale) {
            this.text = this.codes !== null
                ? codesToString(this.codes, 0, this.codes.length)
                : this.units.join('');
            this.stale = false;
        }
        return this.text;
    }

    /**
     * The characters in a range, as a JavaScript string.
     *
     * Changed since it was last joined, the string is joined whole only for a
     * range of half of it or more, and kept so; a shorter range joins its own
     * code units alone. Joining the whole for every range made a program that
     * writes each token into a long buffer and takes it out with `substring`
     * pay for the whole buffer at every token (`parsing`, in
     * `benchmarks/r7rs/src/parsing.scm`, 1,024 characters a token); joining
     * only the range would make a program that copies a changed string whole
     * again and again join it every time. Either way a range costs at most
     * twice its length.
     * @param {number} start - The first position.
     * @param {number} end - The position after the last.
     * @returns {string}
     */
    slice(start, end) {
        if (this.stale) {
            if (this.codes !== null && 2 * (end - start) < this.codes.length) {
                return codesToString(this.codes, start, end);
            }
            if (this.units !== null && 2 * (end - start) < this.units.length) {
                return this.units.slice(start, end).join('');
            }
        }
        return this.toString().slice(start, end);
    }

    /**
     * Its length in code units.
     * @returns {number}
     */
    get length() {
        if (this.codes !== null) return this.codes.length;
        if (this.units !== null) return this.units.length;
        return this.text.length;
    }

    /**
     * The code point starting at a position, as `String.prototype.codePointAt`
     * reads it: a surrogate pair's two units as one character.
     * @param {number} index - A position.
     * @returns {number} The code point.
     */
    codePointAt(index) {
        if (this.codes !== null) {
            const high = this.codes[index];
            if (high >= 0xD800 && high <= 0xDBFF && index + 1 < this.codes.length) {
                const low = this.codes[index + 1];
                if (low >= 0xDC00 && low <= 0xDFFF) return (high - 0xD800) * 0x400 + (low - 0xDC00) + 0x10000;
            }
            return high;
        }
        if (this.units === null) return this.text.codePointAt(index);
        const high = this.units[index].charCodeAt(0);
        if (high >= 0xD800 && high <= 0xDBFF && index + 1 < this.units.length) {
            const low = this.units[index + 1].charCodeAt(0);
            if (low >= 0xDC00 && low <= 0xDFFF) return (high - 0xD800) * 0x400 + (low - 0xDC00) + 0x10000;
        }
        return high;
    }

    /**
     * Materializes the BMP `Uint16Array` backing store on first mutation.
     * @returns {Uint16Array}
     */
    codesForChange() {
        if (this.codes === null) {
            const s = this.text;
            const n = s.length;
            const codes = new Uint16Array(n);
            for (let i = 0; i < n; i++) codes[i] = s.charCodeAt(i);
            this.codes = codes;
        }
        this.stale = true;
        return this.codes;
    }

    /**
     * The code units as an array of 1-char strings, promoting from `codes` if
     * an astral mutation needs to resize the code-unit sequence.
     * @returns {Array<string>}
     */
    unitsForChange() {
        if (this.units === null) {
            if (this.codes !== null) {
                const n = this.codes.length;
                const u = new Array(n);
                for (let i = 0; i < n; i++) u[i] = String.fromCharCode(this.codes[i]);
                this.units = u;
                this.codes = null;
            } else {
                this.units = this.text.split('');
            }
        }
        this.stale = true;
        return this.units;
    }

    /**
     * Stores a Unicode code point at `index` without allocating intermediate
     * 1-char strings in the common BMP case (`codePoint <= 0xFFFF`).
     * @param {number} index - Target code-unit position.
     * @param {number} codePoint - Unicode code point.
     */
    setChar(index, codePoint) {
        if (codePoint <= 0xFFFF) {
            if (this.units === null) {
                const codes = this.codes !== null ? this.codes : this.codesForChange();
                codes[index] = codePoint;
                this.stale = true;
            } else {
                this.units[index] = String.fromCharCode(codePoint);
                this.stale = true;
            }
        } else {
            const units = this.unitsForChange();
            const pair = String.fromCodePoint(codePoint);
            units.splice(index, 1, pair[0], pair[1]);
        }
    }

    /**
     * Stores characters at a position, replacing as many code units as they
     * take.
     * @param {number} index - Where the first goes.
     * @param {string} chars - The characters, as a JavaScript string.
     */
    replace(index, chars) {
        if (chars.length === 1 && this.units === null) {
            const codes = this.codes !== null ? this.codes : this.codesForChange();
            codes[index] = chars.charCodeAt(0);
            this.stale = true;
        } else {
            const units = this.unitsForChange();
            if (chars.length === 1) {
                units[index] = chars;
            } else {
                units.splice(index, 1, ...chars.split(''));
            }
        }
    }

    /**
     * Stores one character at every position in a range.
     * @param {string} char - The character, as a JavaScript string.
     * @param {number} start - The first position.
     * @param {number} end - The position after the last.
     */
    fill(char, start, end) {
        if (char.length === 1 && this.units === null) {
            this.codesForChange().fill(char.charCodeAt(0), start, end);
        } else {
            const units = this.unitsForChange();
            if (char.length === 1) {
                for (let i = start; i < end; i++) units[i] = char;
            } else {
                // Two units each: the range keeps its length in characters.
                units.splice(start, end - start, ...char.repeat(end - start).split(''));
            }
        }
    }
}

/**
 * Whether a value is a Scheme string: a JavaScript string or a `SchemeString`.
 * @param {*} x - The value.
 * @returns {boolean}
 */
export function isString(x) {
    return typeof x === 'string' || x instanceof SchemeString;
}

/**
 * A Scheme string's characters as a JavaScript string.
 * @param {string|SchemeString} s - A Scheme string.
 * @returns {string}
 */
export function stringValue(s) {
    return typeof s === 'string' ? s : s.toString();
}

/**
 * The characters in a range of a Scheme string, as a JavaScript string,
 * without joining all of a changed one for a short range
 * (`SchemeString.prototype.slice`).
 * @param {string|SchemeString} s - A Scheme string.
 * @param {number} start - The first position.
 * @param {number} end - The position after the last.
 * @returns {string}
 */
export function stringSlice(s, start, end) {
    return s.slice(start, end);
}

/**
 * A newly allocated Scheme string, which may be changed.
 * @param {string} text - Its characters.
 * @returns {SchemeString}
 */
export function freshString(text) {
    return new SchemeString(text);
}
