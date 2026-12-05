/**
 * Class Primitives for Scheme.
 * 
 * Provides operations to create and manipulate JS-compatible classes from Scheme.
 */

import { isString, stringValue } from './string_class.js';
import { suspendFlush, restoreFlush } from '../interpreter/unwind.js';
import { toArray } from '../interpreter/cons.js';
import { assertString, assertSymbol } from '../interpreter/type_check.js';
import { SchemeTypeError } from '../interpreter/errors.js';
import { SCHEME_PRIMITIVE, takesSchemeValues, callSchemeMethod, argumentsFittedTo } from '../interpreter/values.js';
import { noteSchemeStore, schemeToJs, schemeToJsDeep, jsToScheme } from '../interpreter/js_interop.js';

// ============================================================================
// Construction from Scheme
// ============================================================================

// A class made here is both a Scheme procedure and a JavaScript constructor,
// and the two kinds of caller pass different kinds of value: Scheme passes
// Scheme values, JavaScript passes JavaScript ones, whose integers must become
// exact. They are told apart by `new`. The interpreter applies a class as a
// plain function, so a class called without `new` is being constructed from
// Scheme; one called with `new` -- from JavaScript, from `js-new`, or as the
// parent under a subclass's constructor -- from JavaScript. JavaScript code
// that calls a class without `new` is therefore taken for Scheme.
//
// The class's JavaScript constructor needs to know which kind of construction
// it is running, to run the Scheme constructor body without conversion and to
// pass the knowledge on to its parent's constructor. It is handed over here,
// naming the class whose constructor may take it: set just before that
// constructor runs, taken by it before anything else happens, and cleared
// when the construction returns. Naming the class keeps an unrelated
// construction -- one a JavaScript parent's constructor performs, say -- from
// taking it.
let schemeConstruction = null;

// What a class records, as it is made, of the prototype its own prototype
// inherits from: where a super call written in its methods looks
// (`class-super-call`). JavaScript finds it from the method's home object at
// each call; reading it there costs a compiled super call a fifth of its time,
// and a class's prototype chain is not changed once the class is made, short
// of `Object.setPrototypeOf` from JavaScript, which this does not follow.
const PROTOTYPE_ABOVE = Symbol('prototypeAbove');

/**
 * Constructs an instance of a class for a Scheme caller.
 * @param {Function} cls - The class's wrapper, as `make-class` returns it.
 * @param {Function} InternalClass - The class's JavaScript constructor.
 * @param {Array} args - The constructor's arguments, as Scheme values.
 * @returns {Object} The new instance.
 */
function constructFromScheme(cls, InternalClass, args) {
    schemeConstruction = cls;
    try {
        return new InternalClass(...args);
    } finally {
        schemeConstruction = null;
    }
}

/**
 * Called first by a class's JavaScript constructor: whether this construction
 * is for a Scheme caller.
 * @param {Function} cls - The class's wrapper.
 * @returns {boolean} True if the construction was handed to `cls` from Scheme.
 */
function takeSchemeConstruction(cls) {
    if (schemeConstruction === cls) {
        schemeConstruction = null;
        return true;
    }
    return false;
}

/**
 * Runs a Scheme procedure a class was given -- a constructor body, or the
 * computation of a parent's constructor arguments -- converting nothing for
 * a Scheme construction and converting as for any JavaScript caller otherwise.
 * @param {Function} proc - The Scheme procedure.
 * @param {*} thisArg - The value `this` is bound to.
 * @param {Array} args - The constructor's arguments.
 * @param {boolean} fromScheme - Whether the construction is for Scheme.
 * @returns {*} The procedure's result.
 */
function runConstructorProcedure(proc, thisArg, args, fromScheme) {
    // A class's arguments are passed on to its parent's constructor as they
    // are, as `super(...args)` passes them, so a constructor takes those it has
    // parameters for, as a JavaScript caller's procedure does.
    if (fromScheme) return callSchemeMethod(proc, thisArg, argumentsFittedTo(proc, args));
    // A JavaScript construction: compiled code may not move its frames to the
    // heap stack beneath it.
    const flush = suspendFlush();
    try {
        return proc.apply(thisArg, args);
    } finally {
        restoreFlush(flush);
    }
}

// ============================================================================
// Class Primitives
// ============================================================================

/**
 * Class primitives exported to Scheme.
 */
export const classPrimitives = {
    /**
     * Creates a class whose constructor sets each own field from the
     * constructor parameter of the same name.
     * @param {string|Symbol} name - The class name.
     * @param {Function|null} parent - The parent class or null.
     * @param {Cons} fieldTags - List of own field symbols.
     * @param {Cons} constructorTags - List of constructor parameter symbols;
     *   with a parent, all of them are also passed to the parent's constructor.
     * @returns {Function} The class constructor wrapper.
     */
    'make-class': (name, parent, fieldTags, constructorTags) => {
        const typeName = isString(name) ? stringValue(name) : name.name;
        const ownFieldNames = toArray(fieldTags).map(s => s.name);
        const constructorParamNames = toArray(constructorTags).map(s => s.name);
        const jsClassName = typeName.replace(/[^a-zA-Z0-9_$]/g, '_');

        // What the generated constructor calls back into. `Wrapper` is
        // assigned below, before any construction can run.
        let Wrapper;
        const hooks = {
            take: () => takeSchemeConstruction(Wrapper),
            handToParent: () => { schemeConstruction = parent; },
            note: noteSchemeStore
        };
        // Each own field is set, and for a Scheme construction noted so that
        // an integer-valued flonum reads back as a flonum.
        const setFields = ownFieldNames.map(f =>
            `if (${f} !== undefined) { this.${f} = ${f}; if (fromScheme) hooks.note(this, ${JSON.stringify(f)}, ${f}); }`
        ).join('\n');

        // Dynamically create the class
        let InternalClass;
        if (parent) {
            // The parent's constructor runs inside `super`, so a Scheme
            // construction is handed on to it first.
            const classSrc = `
                return class ${jsClassName} extends parent {
                    static get schemeName() { return ${JSON.stringify(typeName)}; }
                    constructor(${constructorParamNames.join(', ')}) {
                        const fromScheme = hooks.take();
                        if (fromScheme) hooks.handToParent();
                        super(${constructorParamNames.join(', ')});
                        ${setFields}
                    }
                }
            `;
            InternalClass = new Function('parent', 'hooks', classSrc)(parent, hooks);
        } else {
            const classSrc = `
                return class ${jsClassName} {
                    static get schemeName() { return ${JSON.stringify(typeName)}; }
                    constructor(${constructorParamNames.join(', ')}) {
                        const fromScheme = hooks.take();
                        ${setFields}
                    }
                }
            `;
            InternalClass = new Function('hooks', classSrc)(hooks);
        }

        // Return a wrapper that allows calling without 'new' in Scheme/JS
        Wrapper = function (...args) {
            if (new.target) {
                return Reflect.construct(InternalClass, args, new.target);
            }
            return constructFromScheme(Wrapper, InternalClass, args);
        };

        // Ensure instanceof and static members work
        Object.setPrototypeOf(Wrapper, InternalClass);
        Wrapper.prototype = InternalClass.prototype;
        Wrapper[PROTOTYPE_ABOVE] = Object.getPrototypeOf(Wrapper.prototype);
        // Mark it so we can identify it's a class wrapper
        Wrapper.isSchemeClass = true;
        Wrapper[SCHEME_PRIMITIVE] = true;

        return Wrapper;
    },

    /**
     * Sets a method on a class's prototype.
     * @param {Function} cls - The class constructor.
     * @param {string|Symbol} name - The method name.
     * @param {Function} proc - The Scheme procedure (callable closure).
     */
    'class-method-set!': (cls, name, proc) => {
        const methodName = isString(name) ? stringValue(name) : name.name;
        if (typeof proc !== 'function') {
            throw new SchemeTypeError('class-method-set!', 3, 'procedure', proc);
        }
        // JavaScript calls a method as a JavaScript function, so it is given
        // what faces JavaScript for the procedure (`schemeToJs`); Scheme
        // calling it through dot notation calls the procedure's raw entry.
        cls.prototype[methodName] = schemeToJs(proc);
    },

    /**
     * Calls a method as `super.m(...)` in a JavaScript method does: the
     * method found from the prototype the home class's prototype inherits
     * from, called with the current instance as `this`.
     * @param {Function} home - The class whose method or constructor body
     *   the call is written in.
     * @param {Object} instance - The current instance (this).
     * @param {string|Symbol} methodName - The method name to call.
     * @param {...*} args - Arguments to pass to the method.
     * @returns {*} The result of calling the method.
     */
    'class-super-call': (home, instance, methodName, ...args) => {
        const name = isString(methodName) ? stringValue(methodName) : methodName.name;
        // Resolved from the class that wrote the call, not from the
        // instance's class: a middle class's method that calls `super` runs
        // on its subclasses' instances too, and must still reach the class
        // above its own. A class with no parent has Object.prototype above it,
        // as a JavaScript base class does. A class `define-class` made has
        // recorded what is above it; any other has it looked up.
        let above = home?.[PROTOTYPE_ABOVE];
        if (above === undefined) {
            if (typeof home !== 'function' || home.prototype == null) {
                throw new SchemeTypeError('class-super-call', 1, 'class', home);
            }
            above = Object.getPrototypeOf(home.prototype);
        }
        const method = above === null ? undefined : above[name];
        if (typeof method !== 'function') {
            throw new Error(`class-super-call: no method '${name}' above ${home.schemeName ?? home.name}`);
        }
        // A Scheme method gets the caller's values unconverted, and a
        // JavaScript method -- a JavaScript parent's -- gets them converted
        // and its result converted back, as through dot notation
        // (`js-invoke`).
        if (takesSchemeValues(method)) {
            return callSchemeMethod(method, instance, args);
        }
        const jsArgs = args.map(arg => schemeToJsDeep(arg));
        const flush = suspendFlush();
        try {
            return jsToScheme(method.apply(instance, jsArgs));
        } finally {
            restoreFlush(flush);
        }
    },

    /**
     * Creates a class with custom super call and initialization.
     * @param {string|Symbol} name - The class name.
     * @param {Function|null} parent - The parent class or null.
     * @param {Cons} fieldTags - List of field symbols.
     * @param {Cons} constructorTags - List of constructor parameter symbols.
     * @param {Function|null} superArgsFn - Scheme procedure that returns args for super call, or null.
     * @param {Function|null} initFn - Scheme procedure for post-super initialization, or null.
     * @returns {Function} The class constructor wrapper.
     */
    'make-class-with-init': (name, parent, fieldTags, constructorTags, superArgsFn, initFn) => {
        const typeName = isString(name) ? stringValue(name) : name.name;

        let InternalClass;
        let Wrapper;
        if (parent) {
            // Two-phase construction: get super args, construct parent, then init
            const CustomClass = function (...args) {
                const fromScheme = takeSchemeConstruction(Wrapper);

                // Phase 1: Get super args (call with null this, just computing args)
                let superArgs = args; // Default: pass all args to super
                if (superArgsFn) {
                    const result = runConstructorProcedure(superArgsFn, undefined, args, fromScheme);
                    // Result should be a list/array of args
                    superArgs = Array.isArray(result) ? result : [result];
                }

                // Phase 2: Construct with parent using computed super args,
                // handing a Scheme construction on to the parent's constructor.
                // The instance is made for `new.target`, the class actually
                // being constructed, as `super(...)` makes it: for a subclass
                // of this class, that is the subclass, whose prototype its
                // instance must have.
                const newTarget = new.target;
                let instance;
                if (fromScheme) {
                    schemeConstruction = parent;
                    try {
                        instance = Reflect.construct(parent, superArgs, newTarget);
                    } finally {
                        schemeConstruction = null;
                    }
                } else {
                    instance = Reflect.construct(parent, superArgs, newTarget);
                }

                // Phase 3: Run init with this bound to instance
                if (initFn) {
                    runConstructorProcedure(initFn, instance, args, fromScheme);
                }

                return instance;
            };

            // Set up prototype chain
            CustomClass.prototype = Object.create(parent.prototype);
            CustomClass.prototype.constructor = CustomClass;
            Object.setPrototypeOf(CustomClass, parent);
            Object.defineProperty(CustomClass, 'schemeName', { get: () => typeName });

            InternalClass = CustomClass;
        } else {
            // No parent - simpler case
            InternalClass = class {
                static get schemeName() { return typeName; }
                constructor(...args) {
                    const fromScheme = takeSchemeConstruction(Wrapper);
                    if (initFn) {
                        runConstructorProcedure(initFn, this, args, fromScheme);
                    }
                }
            };
        }

        // Return wrapper that allows calling without 'new'
        Wrapper = function (...args) {
            if (new.target) {
                return Reflect.construct(InternalClass, args, new.target);
            }
            return constructFromScheme(Wrapper, InternalClass, args);
        };

        Object.setPrototypeOf(Wrapper, InternalClass);
        Wrapper.prototype = InternalClass.prototype;
        Wrapper[PROTOTYPE_ABOVE] = Object.getPrototypeOf(Wrapper.prototype);
        Wrapper.isSchemeClass = true;
        Wrapper[SCHEME_PRIMITIVE] = true;

        return Wrapper;
    }
};
