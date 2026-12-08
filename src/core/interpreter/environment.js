import { SchemeUnboundError } from './errors.js';
import { noteBinding } from './primitive_bindings.js';

/**
 * What a frame's slot holds before the definition it is for has been made:
 * the name is not bound there yet, and is looked for in the frames around it,
 * as it is in a frame that binds it in a map.
 * @type {symbol}
 */
export const UNBOUND = Symbol('unbound');

/**
 * What a frame that holds its variables in slots passes for its bindings
 * (`LocalFrame`), which it reads from them rather than from a map of its own.
 * @type {symbol}
 */
const SLOTS = Symbol('slots');

/**
 * Manages lexical scope via a chain of frames: a map of bindings each, or for
 * a procedure's frame, slots (`LocalFrame`).
 */
export class Environment {
    /**
     * @param {Environment | null} parent - The parent environment.
     * @param {Map<string, *>} [bindings] - Local bindings for this frame.
     * @param {Map<string, string> | null} [nameMap] - Mapping from original name
     *   to alpha-renamed name. Allocated lazily: it exists only for the
     *   debugger's `:eval`, which reconstructs the expander's renaming from it,
     *   and a `Map` per frame per call is a cost every program was paying for a
     *   facility almost no program uses.
     */
    constructor(parent = null, bindings = new Map(), nameMap = null) {
        this.parent = parent;
        // A frame of slots reads both from its slots (`LocalFrame`).
        if (bindings !== SLOTS) {
            this.bindings = bindings;
            /** @type {Map<string, string> | null} */
            this.nameMap = nameMap;
        }
        /**
         * Cells compiled code reads this frame's bindings through, by name.
         * Created only when compiled code first asks for one, so a frame the
         * interpreter makes for a call carries no more than a null.
         * @type {Map<string, {v: *}> | null}
         */
        this.cells = null;
    }

    /**
     * Creates a new child environment.
     * @param {string} name - The variable name to bind.
     * @param {*} value - The value to bind.
     * @param {string} [originalName] - The original name before alpha-renaming.
     * @returns {Environment} A new child environment.
     */
    extend(name, value, originalName = null) {
        const nameMap = originalName ? new Map([[originalName, name]]) : null;
        return new Environment(this, new Map([[name, value]]), nameMap);
    }

    /**
     * Creates a new child environment with multiple bindings.
     * @param {Array<string>} names - The variable names.
     * @param {Array<*>} values - The corresponding values.
     * @param {Array<string>} [originalNames] - The original names before alpha-renaming.
     * @returns {Environment} A new child environment.
     */
    extendMany(names, values, originalNames = null) {
        const newBindings = new Map();
        let newNameMap = null;
        for (let i = 0; i < names.length; i++) {
            newBindings.set(names[i], values[i]);
            if (originalNames && originalNames[i]) {
                if (newNameMap === null) newNameMap = new Map();
                newNameMap.set(originalNames[i], names[i]);
            }
        }
        return new Environment(this, newBindings, newNameMap);
    }

    /**
     * Creates a child environment binding `names` to a slice of `values`.
     *
     * Exists so the common closure-application path does not have to allocate
     * an argument array just to drop the operator off the front: the evaluated
     * operator and operands arrive in one array, and this reads the operands
     * directly out of it.
     *
     * @param {Array<string>} names - The variable names.
     * @param {Array<*>} values - Array containing the values.
     * @param {number} offset - Index in `values` of the value for `names[0]`.
     * @param {Array<string>} [originalNames] - Names before alpha-renaming.
     * @returns {Environment} A new child environment.
     */
    extendManyFrom(names, values, offset, originalNames = null) {
        const newBindings = new Map();
        let newNameMap = null;
        for (let i = 0; i < names.length; i++) {
            newBindings.set(names[i], values[offset + i]);
            if (originalNames && originalNames[i]) {
                if (newNameMap === null) newNameMap = new Map();
                newNameMap.set(originalNames[i], names[i]);
            }
        }
        return new Environment(this, newBindings, newNameMap);
    }

    /**
     * Finds a variable's value by searching up the scope chain.
     * @param {string} name - The variable name to look up.
     * @returns {*} The bound value.
     * @throws {SchemeUnboundError} If the variable is not bound.
     */
    lookup(name) {
        // Walked iteratively rather than recursively.
        let env = this;
        do {
            const value = env.ownValue(name);
            if (value !== UNBOUND) return value;
            env = env.parent;
        } while (env !== null);

        // Fallback to JS global environment
        if (Reflect.has(globalThis, name)) {
            return globalThis[name];
        }
        throw new SchemeUnboundError(name);
    }

    /**
     * Finds the environment where a variable is defined.
     * @param {string} name - The variable name.
     * @returns {Environment | null} The environment, or null if not found.
     */
    findEnv(name) {
        let env = this;
        do {
            if (env.hasOwn(name)) return env;
            env = env.parent;
        } while (env !== null);
        return null;
    }

    /**
     * What this frame itself binds a name to.
     * @param {string} name - The name.
     * @returns {*} The value, or `UNBOUND` if this frame does not bind it.
     */
    ownValue(name) {
        // One hash lookup rather than has()-then-get(): a binding whose value
        // is genuinely `undefined` -- which `letrec` creates before its
        // initializers run -- is the only case needing the second probe.
        const value = this.bindings.get(name);
        return value !== undefined || this.bindings.has(name) ? value : UNBOUND;
    }

    /**
     * Whether this frame itself binds a name.
     * @param {string} name - The name.
     * @returns {boolean}
     */
    hasOwn(name) {
        return this.bindings.has(name);
    }

    /**
     * Binds a name in this frame itself, as it stands, telling no one.
     * @param {string} name - The name.
     * @param {*} value - Its value.
     * @returns {void}
     */
    setOwn(name, value) {
        this.bindings.set(name, value);
    }

    /**
   * Updates an existing variable in the scope chain.
   * Throws an error if the variable is not bound.
   * @param {string} name - The variable name.
   * @param {*} value - The new value.
   * @returns {*} The new value.
   * @throws {SchemeUnboundError} If the variable is not bound.
   */
    set(name, value) {
        const env = this.findEnv(name);
        if (!env) {
            // Check JS global environment
            if (Reflect.has(globalThis, name)) {
                globalThis[name] = value;
                return value;
            }
            throw new SchemeUnboundError(name, true);
        }
        noteBinding(name, value);
        env.setOwn(name, value);
        syncCell(env, name, value);
        return value;
    }

    /**
     * Defines a variable in the *current* environment frame.
     * Shadows any outer bindings of the same name.
     * @param {string} name - The variable name.
     * @param {*} value - The value to bind.
     * @returns {*} The value.
     */
    define(name, value) {
        noteBinding(name, value);
        this.setOwn(name, value);
        syncCell(this, name, value);
        return value;
    }

    /**
     * Replaces a binding in this frame with an equivalent value.
     *
     * For installing a compiled procedure over the interpreted closure it was
     * compiled from, or over a library's copy of one. That is not a program
     * binding the name to something new, so the primitive-binding record is
     * not told, as a `define` would tell it.
     *
     * @param {string} name - A name bound in this frame.
     * @param {*} value - Its new value.
     * @returns {void}
     */
    rebind(name, value) {
        this.setOwn(name, value);
        syncCell(this, name, value);
    }

    /**
     * The cell compiled code reads one of this frame's bindings through.
     *
     * A global read by compiled code cannot be taken at compile time, since
     * the binding may be defined later or changed, and looking it up in this
     * frame's map on every read costs a hash lookup each time -- up to 1.5x of
     * compiled run time on call-heavy code. So the frame hands out a cell per
     * name, which every write to the binding here keeps current, and compiled
     * code reads the cell. Scheme has no way to remove a binding, so a cell
     * never has to be retired.
     *
     * @param {string} name - A name bound in this frame.
     * @returns {{v: *}} Its cell, the same one every time.
     */
    cellFor(name) {
        if (this.cells === null) this.cells = new Map();
        let cell = this.cells.get(name);
        if (cell === undefined) {
            const value = this.ownValue(name);
            cell = { v: value === UNBOUND ? undefined : value };
            this.cells.set(name, cell);
        }
        return cell;
    }
}

// =============================================================================
// Frames of slots
// =============================================================================

/**
 * The names a procedure's frame, or a `letrec`'s, binds, in the order of its
 * slots: its parameters, then the names its body defines. Made once, by the
 * assembler, for each `lambda` and `letrec`, which reads each local variable
 * as its frame's depth and slot (`LocalVariableNode`).
 *
 * Slot 0 is not a variable's: a procedure's frame is the array its call was
 * evaluated into, the procedure first and its arguments after
 * (`applyValues`), so that no other is made for it.
 */
export class FrameShape {
    /**
     * @param {Array<string>} names - The names, as the expander renamed them.
     * @param {Array<string>} writtenNames - The parameters or the `letrec`'s
     *   names, the first of `names`, as the program wrote them, for the
     *   debugger. The expander does not rename a body's definitions.
     */
    constructor(names, writtenNames) {
        this.names = names;
        this.writtenNames = writtenNames;
        /** The length of a frame's slots. */
        this.size = names.length + 1;
        /** @type {Map<string, number>} Each name's slot. */
        this.index = new Map();
        for (let i = 0; i < names.length; i++) this.index.set(names[i], i + 1);
    }
}

/**
 * The frame of a procedure's call, or of a `letrec`: its variables held in
 * slots, laid out by its `FrameShape`, rather than in a map. A call made a
 * map of its parameters and an entry for each, and every reference to a local
 * looked it up by name through every frame between, where its depth and slot
 * are known when the code is assembled: about a sixth of an interpreted
 * program's time between them.
 *
 * Anything that reads a frame by name -- `set!` and `define`, the debugger,
 * compiled code reading a closure's variables, a variable the assembler could
 * not place -- reads one of these as it reads any frame: `ownValue`, `hasOwn`
 * and `setOwn` are answered from the slots, and `bindings` and `nameMap` are
 * made from them when asked for. A name a definition the assembler did not see
 * binds here -- one the debugger evaluates in a paused frame -- is kept beside
 * the slots.
 */
export class LocalFrame extends Environment {
    /**
     * @param {Environment} parent - The frame around it.
     * @param {FrameShape} shape - Its names' slots.
     * @param {Array<*>} slots - The slots, `shape.size` of them, a slot whose
     *   definition is not yet made holding `UNBOUND`.
     */
    constructor(parent, shape, slots) {
        super(parent, SLOTS);
        this.shape = shape;
        this.slots = slots;
        /**
         * The receiver of the method call this frame is for, which the
         * procedure's body reads as `this`, or undefined if it is not one.
         * @type {*}
         */
        this.self = undefined;
        /** @type {Map<string, *> | null} Names bound here the shape lacks. */
        this.extra = null;
    }

    ownValue(name) {
        const slot = this.shape.index.get(name);
        if (slot !== undefined) {
            const value = this.slots[slot];
            if (value !== UNBOUND) return value;
        }
        if (name === 'this' && this.self !== undefined) return this.self;
        if (this.extra !== null && this.extra.has(name)) return this.extra.get(name);
        return UNBOUND;
    }

    hasOwn(name) {
        return this.ownValue(name) !== UNBOUND;
    }

    setOwn(name, value) {
        const slot = this.shape.index.get(name);
        if (slot !== undefined) this.slots[slot] = value;
        else if (name === 'this' && this.self !== undefined) this.self = value;
        else (this.extra ??= new Map()).set(name, value);
    }

    /**
     * The names this frame binds and their values, as a map of them reads.
     * @returns {FrameBindings}
     */
    get bindings() {
        return new FrameBindings(this);
    }

    /**
     * Each parameter or `letrec` name this frame binds, as the program wrote
     * it, mapped to the name the expander renamed it to: what the debugger's
     * `:eval` rebuilds the renaming from.
     * @returns {Map<string, string>}
     */
    get nameMap() {
        const renamings = new Map();
        const { names, writtenNames } = this.shape;
        for (let i = 0; i < writtenNames.length; i++) {
            if (this.slots[i + 1] !== UNBOUND) renamings.set(writtenNames[i], names[i]);
        }
        if (this.self !== undefined) renamings.set('this', 'this');
        return renamings;
    }
}

/**
 * A frame of slots' bindings, read as a map of them (`LocalFrame.bindings`):
 * the names whose slots hold a value, the receiver as `this`, and any bound
 * beside the slots.
 */
class FrameBindings {
    /**
     * @param {LocalFrame} frame - The frame.
     */
    constructor(frame) {
        this.frame = frame;
    }

    has(name) {
        return this.frame.hasOwn(name);
    }

    get(name) {
        const value = this.frame.ownValue(name);
        return value === UNBOUND ? undefined : value;
    }

    set(name, value) {
        this.frame.setOwn(name, value);
        return this;
    }

    *entries() {
        const { shape, slots, self, extra } = this.frame;
        for (let i = 0; i < shape.names.length; i++) {
            if (slots[i + 1] !== UNBOUND) yield [shape.names[i], slots[i + 1]];
        }
        if (self !== undefined) yield ['this', self];
        if (extra !== null) yield* extra.entries();
    }

    [Symbol.iterator]() {
        return this.entries();
    }

    *keys() {
        for (const [name] of this.entries()) yield name;
    }

    *values() {
        for (const [, value] of this.entries()) yield value;
    }

    forEach(fn, thisArg) {
        for (const [name, value] of this.entries()) fn.call(thisArg, value, name, this);
    }

    get size() {
        let count = 0;
        for (const _ of this.entries()) count++;
        return count;
    }
}

/**
 * The bindings of a frame whose variables compiled code holds too: each a
 * value the code copied, which never changes, or the box -- a one-element
 * array -- the code holds an assigned variable in, which these read and write
 * through, so that the frame and the code share it.
 */
class SharedBindings extends Map {
    /**
     * @param {Array<*>} held - Three elements to a variable: its name, its
     *   value or box, and whether it is a box.
     */
    constructor(held) {
        super();
        /** @type {Set<string>} */
        this.boxed = new Set();
        for (let i = 0; i < held.length; i += 3) {
            super.set(held[i], held[i + 1]);
            if (held[i + 2] === true) this.boxed.add(held[i]);
        }
    }

    get(name) {
        const held = super.get(name);
        return this.boxed.has(name) ? held[0] : held;
    }

    set(name, value) {
        if (this.boxed.has(name)) super.get(name)[0] = value;
        else super.set(name, value);
        return this;
    }

    *entries() {
        for (const [name, held] of super.entries()) yield [name, this.boxed.has(name) ? held[0] : held];
    }

    [Symbol.iterator]() {
        return this.entries();
    }

    *values() {
        for (const [, value] of this.entries()) yield value;
    }

    forEach(fn, thisArg) {
        for (const [name, value] of this.entries()) fn.call(thisArg, value, name, this);
    }
}

/**
 * The frame of a procedure compiled code made, run as an interpreted closure
 * again for the REPL's debugger (`closureOver` in src/compiler/runtime.js):
 * its variables are those the compiled procedure captured, shared with it
 * (`SharedBindings`). Only such a closure has one, so every other frame's
 * bindings stay a plain `Map`.
 */
export class SharedFrame extends Environment {
    /**
     * @param {Environment} parent - The environment the procedure's globals
     *   resolve in.
     * @param {Array<*>} held - As for `SharedBindings`.
     */
    constructor(parent, held) {
        super(parent, new SharedBindings(held));
    }

    /**
     * A cell over a variable that is a box reads and writes the box, as the
     * compiled code does.
     * @param {string} name - A name bound in this frame.
     * @returns {{v: *}}
     */
    cellFor(name) {
        if (!this.bindings.boxed.has(name)) return super.cellFor(name);
        const box = Map.prototype.get.call(this.bindings, name);
        return { get v() { return box[0]; }, set v(value) { box[0] = value; } };
    }
}

/**
 * Brings a binding's cell, if compiled code has asked for one, up to date.
 * @param {Environment} env - The frame written to.
 * @param {string} name - The name written.
 * @param {*} value - Its new value.
 * @returns {void}
 */
function syncCell(env, name, value) {
    if (env.cells !== null) {
        const cell = env.cells.get(name);
        if (cell !== undefined) cell.v = value;
    }
}
