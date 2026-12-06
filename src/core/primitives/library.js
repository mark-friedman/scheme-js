/**
 * @fileoverview What the library system's Scheme needs of the host.
 *
 * The library system is Scheme (src/core/scheme/library_system.scm). What it
 * cannot do in Scheme is here: calling the host's file resolver and load hook,
 * reading a file's text into forms (the reader), making a library's
 * environment and binding names in it (`Environment`), the expander's
 * tables of library scopes, syntactic keywords and macros (context.js,
 * macro_registry.js), and running a closure compiled or as itself (the value
 * representation).
 *
 * Names arrive as symbols and leave as the strings the JavaScript keys its
 * tables by. A resolver's path and a library's name go to the host as arrays
 * of strings, as the resolver and the load hook have always been given them.
 */

import { Environment } from '../interpreter/environment.js';
import { globalContext } from '../interpreter/context.js';
import { GLOBAL_SCOPE_ID } from '../interpreter/syntax_object.js';
import { globalMacroRegistry } from '../interpreter/macro_registry.js';
import { parse } from '../interpreter/reader.js';
import { cons, list, toArray } from '../interpreter/cons.js';
import { intern } from '../interpreter/symbol.js';
import { SYNTAX_KEYWORDS, getFileResolver } from '../interpreter/library_registry.js';
import { stringValue } from './string_class.js';
import { runCompiled, runInterpreted, shareInterpreter, interpreterOf } from '../interpreter/values.js';

/**
 * The names each environment imported and has not defined itself since, by
 * environment. Kept apart from `Environment`, whose every call frame would
 * otherwise carry the field; weak, so an environment's record goes with it.
 * @type {WeakMap<Environment, Set<string>>}
 */
const importedNames = new WeakMap();

/**
 * The imports of each environment that the tier compiled code taking for the
 * primitives they hold, with no test that they still do (`fixed-primitives`
 * in src/compiler/driver.scm). Should one change -- the debugger assign it, or
 * the unit define the name itself -- that code runs as interpreted closures
 * from then on (`fallBack`).
 * @type {WeakMap<Environment, Set<string>>}
 */
const assumedFixed = new WeakMap();

/**
 * The variables of each environment that code expanded since it was made
 * assigns: by `set!`, or by a top-level definition after the first of the
 * name. The expander notes each as it expands it
 * (`%environment-note-assigned!`, `%environment-note-defined!`), and code has
 * to be expanded before it runs, so a variable not here holds what its one
 * definition made, unless code expanded later assigns it -- which falls back
 * what the tier compiled copying it (`inlinable-callee` in
 * src/compiler/driver.scm).
 * @type {WeakMap<Environment, Set<string>>}
 */
const assignedNames = new WeakMap();

/**
 * The names each environment's top-level definitions define, as the expander
 * expanded them, for a second definition of one to be noted as assigning it.
 * @type {WeakMap<Environment, Set<string>>}
 */
const definedNames = new WeakMap();

/**
 * Adds a name to an environment's set in one of these tables.
 * @param {WeakMap<Environment, Set<string>>} table - The table.
 * @param {Environment} env - The environment.
 * @param {string} name - The name.
 * @returns {boolean} Whether the set held it already.
 */
function noteName(table, env, name) {
    let names = table.get(env);
    if (names === undefined) table.set(env, names = new Set());
    if (names.has(name)) return true;
    names.add(name);
    return false;
}

/**
 * Makes the code the tier compiled in an environment's interpreter taking
 * this name of this environment for good -- an imported primitive taken for
 * the primitive, or a procedure of its own copied where it is called -- run
 * as interpreted closures: each such procedure asks on entry
 * (`Interpreter.fallbackCell`).
 * @param {Environment} env - The environment.
 * @param {string} name - The name whose binding changes.
 */
function fallBackIfAssumed(env, name) {
    if (assumedFixed.get(env)?.has(name) !== true) return;
    const cell = interpreterOf(env).fallbackCell;
    cell.which = true;
    cell.generation++;
}

/**
 * Notes that code just expanded assigns an environment's variable, and falls
 * back code the tier compiled taking it for good (`fallBackIfAssumed`).
 * @param {Environment} env - The environment.
 * @param {string} name - The variable's name.
 */
function noteAssigned(env, name) {
    noteName(assignedNames, env, name);
    fallBackIfAssumed(env, name);
}

/**
 * Calls a file resolver for a file it can return now.
 *
 * A resolver may answer with a promise, when it has to fetch the file; a
 * synchronous load cannot wait for one, so it is the same as no answer. The
 * promise is left to settle on its own, its failure no error: nothing waits
 * for it.
 *
 * @param {Function} resolver - The host's resolver, from an array of strings
 *   to a file's text or a promise of it.
 * @param {string[]} path - The path.
 * @param {string[]} [library] - For a file a library includes, the path of
 *   the library's own file, which the resolver is given too.
 * @returns {*} The resolver's answer, or false for a promise.
 */
export function resolveNow(resolver, path, library) {
    const source = library === undefined ? resolver(path) : resolver(path, library);
    if (source !== null && typeof source === 'object' && typeof source.then === 'function') {
        source.then(() => {}, () => {});
        return false;
    }
    return source;
}

/**
 * Strings in a Scheme list, as an array of JavaScript strings.
 * @param {Cons|null} strings - The list.
 * @returns {string[]}
 */
function stringsOf(strings) {
    return toArray(strings).map(stringValue);
}

/**
 * A new environment for a library, or for what `environment` makes: with a
 * fresh scope of its own, which the keywords imported into it are bound under
 * and the definitions made in it are noted in, and inside nothing -- so it
 * holds what is imported into it and defined in it, and no more (R7RS 5.6.1),
 * a name it lacks being looked up among JavaScript's globals only, and among
 * the macros defined for the whole process not at all (`strict`). It belongs
 * to the interpreter of the environment given, which runs its compiled code.
 * @param {Environment} base - An environment of the interpreter it is for.
 * @returns {Environment}
 */
export function makeScopedEnvironment(base) {
    const env = new Environment(null);
    shareInterpreter(env, base);
    const scope = globalContext.freshScope();
    globalContext.registerLibraryScope(scope, env);
    env.libraryScope = scope;
    env.strict = true;
    return env;
}

export const libraryPrimitives = {
    /**
     * The file a path names, from the host's resolver, or #f if the resolver
     * can answer only later (`resolveNow`); for a file a library includes,
     * given the path of the library's own file too, else #f or nothing.
     */
    '%resolve': (resolver, path, library = false) =>
        resolveNow(resolver, stringsOf(path), library === false ? undefined : stringsOf(library)),

    /**
     * The text of a file an `include` form names, from the resolver the
     * libraries are read through, or #f if it cannot be read now: there is
     * no resolver, it has no such file, or it can answer only later.
     */
    '%include-source': (name) => {
        const resolver = getFileResolver();
        if (resolver === null) return false;
        try {
            const source = resolveNow(resolver, [stringValue(name)]);
            return typeof source === 'string' ? source : false;
        } catch (e) {
            return false;
        }
    },

    /**
     * Calls the host's load hook with a library just loaded: its name, as
     * strings, and its environment.
     */
    '%call-load-hook': (hook, name, env) => {
        hook(stringsOf(name), env);
        return undefined;
    },

    /**
     * The forms a library's file holds, read, each carrying its location in
     * the file named, if one is; folding case as `#!fold-case` does if asked.
     * Dot notation is off, since a library is written in R7RS, where a dot is
     * a character of an identifier, unless the file turns it on.
     */
    '%read-forms': (source, filename, foldCase) => {
        const options = { caseFold: foldCase === true, dotAccess: false };
        if (filename !== false) options.filename = stringValue(filename);
        return list(...parse(stringValue(source), options));
    },

    /**
     * A new library's environment, inside the one given: named for the
     * compiler tier, which treats a library's top level as it does a
     * program's, and with a fresh scope of its own, which its imports record
     * the keywords they rename under and its body's definitions are made in.
     */
    '%make-library-environment': (base, name) => {
        const env = makeScopedEnvironment(base);
        env.libraryName = stringsOf(name);
        return env;
    },

    /**
     * The scope an environment's syntactic keywords are bound under: its
     * library's, or a program's top level's.
     */
    '%environment-scope': (env) => env.libraryScope ?? GLOBAL_SCOPE_ID,

    /**
     * Makes a closure run as a compiled procedure, staying the object every
     * holder of it has (`runCompiled` in values.js).
     */
    '%run-compiled!': (closure, procedure) => {
        runCompiled(closure, procedure);
        return undefined;
    },

    /** Makes a closure run compiled run as itself again (`runInterpreted`). */
    '%run-interpreted!': (closure) => {
        runInterpreted(closure);
        return undefined;
    },

    /**
     * A compiled procedure's resumable form, which the frames of its calls
     * saved and resumed carry; #f for any other value.
     */
    '%resumable-form': (procedure) =>
        typeof procedure === 'function' && procedure.$resume !== undefined ? procedure.$resume : false,

    /** Whether an environment, or one it is inside, binds a name. */
    '%environment-bound?': (env, name) => env.findEnv(name.name) !== null,

    /** The value of a name in an environment. */
    '%environment-ref': (env, name) => env.lookup(name.name),

    /** Defines a name in an environment. */
    '%environment-define!': (env, name, value) => {
        env.define(name.name, value);
        return undefined;
    },

    /**
     * Binds a name in an environment by an import: defines it, and notes it
     * imported, so that the expander refuses to assign it where the
     * environment is closed (`expand-set` in src/core/scheme/expander.scm).
     */
    '%environment-import!': (env, name, value) => {
        env.define(name.name, value);
        let names = importedNames.get(env);
        if (names === undefined) importedNames.set(env, names = new Set());
        names.add(name.name);
        return undefined;
    },

    /**
     * Whether an environment binds a name by an import that no definition of
     * its own has replaced since.
     */
    '%environment-imported?': (env, name) => importedNames.get(env)?.has(name.name) === true,

    /**
     * Notes that an environment's binding of a name is its own definition
     * now; code that took the import for the primitive falls back
     * (`fallBackIfAssumed`).
     */
    '%environment-forget-import!': (env, name) => {
        importedNames.get(env)?.delete(name.name);
        fallBackIfAssumed(env, name.name);
        return undefined;
    },

    /**
     * Notes that the debugger is to assign an environment's import; code that
     * took it for the primitive falls back (`fallBackIfAssumed`).
     */
    '%environment-import-assigned!': (env, name) => {
        fallBackIfAssumed(env, name.name);
        return undefined;
    },

    /**
     * Notes that a `set!` of an environment's own variable was just expanded
     * (`assignedNames`).
     */
    '%environment-note-assigned!': (env, name) => {
        noteAssigned(env, name.name);
        return undefined;
    },

    /**
     * Notes that a top-level definition of an environment's was just
     * expanded: after the first of the name, one that assigns it
     * (`assignedNames`).
     */
    '%environment-note-defined!': (env, name) => {
        if (noteName(definedNames, env, name.name)) noteAssigned(env, name.name);
        return undefined;
    },

    /**
     * Whether code has been expanded that assigns an environment's variable
     * (`assignedNames`).
     */
    '%environment-assigned?': (env, name) => assignedNames.get(env)?.has(name.name) === true,

    /**
     * Notes the names of an environment the tier compiles code taking for
     * good: imports, for the primitives they hold, and procedures of its own,
     * copied where they are called.
     */
    '%environment-assume-fixed!': (env, names) => {
        let assumed = assumedFixed.get(env);
        if (assumed === undefined) assumedFixed.set(env, assumed = new Set());
        for (const name of toArray(names)) assumed.add(name.name);
        return undefined;
    },

    /**
     * Whether the code the tier compiled in an environment's interpreter with
     * imports taken for their primitives has fallen back, so that no more is.
     */
    '%fallen-back?': (env) => interpreterOf(env).fallbackCell.which === true,

    /**
     * The syntactic keyword a name is bound to under a scope, as
     * `(keyword . transformer)`, the transformer #f for a special form or
     * auxiliary keyword; or #f if nothing binds the name there as a keyword --
     * a variable defined over a macro's name included.
     */
    '%keyword-binding': (scope, name) => {
        const bound = globalContext.keywordBinding(scope, name.name);
        return bound === undefined || bound.keyword === null
            ? false
            : cons(intern(bound.keyword), bound.transformer ?? false);
    },

    /** Binds a name under a scope to a syntactic keyword. */
    '%define-keyword!': (scope, name, keyword, transformer) => {
        globalContext.defineKeyword(scope, name.name, keyword.name, transformer === false ? null : transformer);
        return undefined;
    },

    /** The transformer of the macro a name is defined as by name, or #f. */
    '%global-macro': (name) =>
        globalMacroRegistry.isMacro(name.name) ? globalMacroRegistry.lookup(name.name) : false,

    /** Whether a name is a keyword the expander handles itself. */
    '%special-keyword?': (name) => SYNTAX_KEYWORDS.has(name.name)
};
