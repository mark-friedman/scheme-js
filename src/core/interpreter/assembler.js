/**
 * @fileoverview The evaluator's door: core forms into its nodes.
 *
 * The expander, `(scheme-js expander)` (src/core/scheme/expander.scm), turns
 * a form into a core form, a tagged list:
 *
 *     (lit datum)                    (var name)
 *     (library-var name env)         (scoped-var name scopes)
 *     (if test then else)            (seq forms)
 *     (lambda params rest name body original-params original-rest)
 *     (letrec names inits body original-names)
 *     (set name value)               (library-set name env value)
 *     (define name value)            (app operator operands)
 *     (import import-sets)           (define-library form)
 *     (define-syntax name definition)
 *     (node executable)
 *
 * and this builds the node the evaluator steps through for each, which keeps
 * the core form it was made of, as `core`, for the compiler, which lowers core
 * forms. The expander's header says what each form means; here they are only
 * read.
 * Names are symbols, read here as the strings the evaluator binds; a lambda's
 * own name is a string; a span, where a form has one, is its `source`
 * property, as on the data the reader makes.
 *
 * A procedure's call and a `letrec` each make a frame that holds its
 * variables in slots (`LocalFrame`), laid out by the frame's shape: its
 * parameters or names, then the names its body defines. A reference to a
 * variable of one of the frames around it is made a `LocalVariableNode`, its
 * frame's depth and its slot; any other, a `VariableNode` that starts looking
 * past the frames that cannot bind it.
 */

import {
  LiteralNode, VariableNode, LocalVariableNode, ScopedVariable, LibraryVariableNode, LibrarySetNode, LambdaNode,
  LetRecNode, IfNode, SetNode, DefineNode, TailAppNode, BeginNode, ImportNode, DefineLibraryNode,
  DefineSyntaxNode
} from './ast_nodes.js';
import { globalScopeRegistry } from './syntax_object.js';
import { importLibraries, defineLibrary } from './library_loader.js';
import { getLibraryEnv } from './library_registry.js';
import { Executable, CTL } from './stepables_base.js';
import { stringValue } from '../primitives/string_class.js';
import { createClosure, interpreterOf } from './values.js';
import { SharedFrame, FrameShape } from './environment.js';
import { SchemeError } from './errors.js';

/**
 * A core form's fields, after its tag.
 * @param {Cons} form - The form.
 * @returns {Array<*>}
 */
function fields(form) {
  const out = [];
  for (let rest = form.cdr; rest !== null; rest = rest.cdr) out.push(rest.car);
  return out;
}

/**
 * A list's elements.
 * @param {Cons|null} items - A proper list.
 * @returns {Array<*>}
 */
function elements(items) {
  const out = [];
  for (let rest = items; rest !== null; rest = rest.cdr) out.push(rest.car);
  return out;
}

/** A name, a symbol, as the string the evaluator binds. */
const nameOf = (symbol) => symbol.name;

/** A name that may be #f, as a string or null. */
const optionalName = (symbol) => (symbol === false ? null : symbol.name);

/**
 * A library's environment, as a core form holds it: itself, or, restored from
 * a prebuilt table, `{library: name}`, the environment of the library of that
 * name -- in the registry libraries are loaded into now, or as whoever is
 * restoring the form finds it (`assemble`).
 * @param {Object} env - The environment, or the name of its library.
 * @param {function(Array<string>): Environment} libraryEnvironment - What
 *   finds a library's environment by its name.
 * @returns {Environment}
 */
const environmentOf = (env, libraryEnvironment) => (env.library !== undefined ? libraryEnvironment(env.library) : env);

/**
 * The node a core form denotes.
 * @param {Cons} form - The core form.
 * @param {Function} analyze - What an `import` or `define-library` it holds
 *   analyzes the libraries it loads with.
 * @param {function(Array<string>): Environment} [libraryEnvironment] - What
 *   finds the environment of a library a form restored from a table names:
 *   the current registry's by default; the library system's seed, whose
 *   libraries are in no registry, finds its own.
 * @param {Scope|null} [scope] - The frames of slots around the form, inside
 *   whatever frame it is evaluated in; none at a top level.
 * @returns {Executable}
 */
export function assemble(form, analyze, libraryEnvironment = getLibraryEnv, scope = null) {
  const node = build(form, analyze, libraryEnvironment, scope);
  if (form.source !== undefined && form.source !== null) node.source = form.source;
  node.core = form;
  return node;
}

/**
 * The interpreted closure of a lambda over the variables a procedure
 * compiled from it captured, its frame sharing them with the compiled code
 * (`SharedFrame`): what such a procedure runs as while the REPL's debugger
 * runs it interpreted, compiled code having made it with no closure behind
 * it (`wayBack` in src/compiler/runtime.js, `way-back` in emit.scm).
 * @param {Environment} env - The environment the procedure's globals resolve
 *   in.
 * @param {Cons} core - The lambda, as a core form, its spans kept.
 * @param {Array<*>} held - Three elements to a variable: its name, its value
 *   or box, and whether it is a box.
 * @returns {Function} The closure.
 */
export function closureOver(env, core, held) {
  const node = assemble(core, () => {
    throw new SchemeError('a procedure made interpreted again holds no import');
  });
  return createClosure(node.params, node.body, new SharedFrame(env, held), node.restParam, interpreterOf(env),
    node.name, node.source ?? null, node.originalParams, node.originalRestParam, node.shape);
}

// =============================================================================
// Frames of slots
// =============================================================================

/**
 * A frame of slots around the code being assembled: a procedure's or a
 * `letrec`'s, as the code will find it when it runs, the innermost first.
 */
class Scope {
  /**
   * @param {FrameShape} shape - Its slots.
   * @param {Scope|null} parent - The frame of slots around it, or null.
   * @param {boolean} open - Whether its body may bind names in it that its
   *   shape lacks -- by importing a library, or by running a node the
   *   expander was handed whole -- so that a name it does not hold is still
   *   looked for in it.
   */
  constructor(shape, parent, open) {
    this.shape = shape;
    this.parent = parent;
    this.open = open;
  }
}

/**
 * A reference to a variable, where `scope` is: a `LocalVariableNode` if a
 * frame around it holds the variable in a slot, else a `VariableNode` that
 * looks past every frame around it that cannot bind it. `this`, a method
 * call's receiver, is bound by the frame of whichever call it is, so is
 * looked for from the innermost.
 * @param {string} name - The variable's name.
 * @param {Scope|null} scope - The frames of slots around it.
 * @returns {Executable}
 */
function reference(name, scope) {
  if (name === 'this') return new VariableNode(name, 0);
  let depth = 0;
  for (let frame = scope; frame !== null; frame = frame.parent, depth++) {
    const slot = frame.shape.index.get(name);
    if (slot !== undefined) return new LocalVariableNode(name, depth, slot);
    if (frame.open) return new VariableNode(name, depth);
  }
  return new VariableNode(name, depth);
}

/**
 * The frame a `lambda`'s call or a `letrec` makes, as a scope for its body.
 * @param {Array<string>} names - The names it binds first: the parameters,
 *   or the `letrec`'s names.
 * @param {Array<string>} writtenNames - The same, as the program wrote them.
 * @param {Cons} body - Its body, a core form.
 * @param {Scope|null} parent - The frames of slots around it.
 * @returns {Scope}
 */
function frameScope(names, writtenNames, body, parent) {
  const all = names.slice();
  const seen = new Set(all);
  const open = gatherDefinitions(body, (name) => {
    if (!seen.has(name)) {
      seen.add(name);
      all.push(name);
    }
  });
  return new Scope(new FrameShape(all, writtenNames), parent, open);
}

/**
 * Tells of each name a body defines in the frame it runs in, in order: every
 * `define` in it but those in a procedure or `letrec` inside it, which define
 * in their own. The expander leaves the names of internal definitions as they
 * were written.
 * @param {Cons} form - The body, a core form.
 * @param {function(string): void} found - Told of each name.
 * @returns {boolean} Whether the body may bind names in the frame otherwise
 *   (`Scope`'s `open`).
 */
function gatherDefinitions(form, found) {
  const parts = fields(form);
  switch (form.car.name) {
    case 'define':
      found(nameOf(parts[0]));
      return gatherDefinitions(parts[1], found);
    case 'seq':
      return elements(parts[0]).reduce((open, f) => gatherDefinitions(f, found) || open, false);
    case 'if':
      return parts.reduce((open, f) => gatherDefinitions(f, found) || open, false);
    case 'app':
      return [parts[0], ...elements(parts[1])].reduce((open, f) => gatherDefinitions(f, found) || open, false);
    case 'set':
      return gatherDefinitions(parts[1], found);
    case 'library-set':
      return gatherDefinitions(parts[2], found);
    case 'import':
    case 'define-library':
    case 'node':
      return true;
    default:
      return false;
  }
}

/**
 * A core form a library's prebuilt table restores, made into its node when
 * it runs rather than when the table is read: by then the libraries the
 * library imports are loaded, and a library the form names
 * (`environmentOf`) is found.
 */
export class RestoredForm extends Executable {
  /**
   * @param {*} form - The core form.
   * @param {Function} analyze - As for `assemble`.
   * @param {function(Array<string>): Environment} [libraryEnvironment] - As
   *   for `assemble`.
   */
  constructor(form, analyze, libraryEnvironment = getLibraryEnv) {
    super();
    this.form = form;
    this.analyze = analyze;
    this.libraryEnvironment = libraryEnvironment;
  }

  step(registers) {
    registers[CTL] = assemble(this.form, this.analyze, this.libraryEnvironment);
    return true;
  }
}

/**
 * The node a core form denotes, without its span.
 * @param {Cons} form - The core form.
 * @param {Function} analyze - As for `assemble`.
 * @param {function(Array<string>): Environment} libraryEnvironment - As for
 *   `assemble`.
 * @param {Scope|null} scope - As for `assemble`.
 * @returns {Executable}
 */
function build(form, analyze, libraryEnvironment, scope) {
  const sub = (f) => assemble(f, analyze, libraryEnvironment, scope);
  const parts = fields(form);
  switch (form.car.name) {
    case 'lit':
      return new LiteralNode(parts[0]);
    case 'var':
      return reference(nameOf(parts[0]), scope);
    case 'library-var':
      return new LibraryVariableNode(nameOf(parts[0]), environmentOf(parts[1], libraryEnvironment));
    case 'scoped-var':
      return new ScopedVariable(nameOf(parts[0]), new Set(elements(parts[1])), globalScopeRegistry);
    case 'if':
      return new IfNode(sub(parts[0]), sub(parts[1]), sub(parts[2]));
    case 'seq':
      return new BeginNode(elements(parts[0]).map(sub));
    case 'lambda': {
      const [params, rest, name, body, originalParams, originalRest] = parts;
      const paramNames = elements(params).map(nameOf);
      const writtenParams = elements(originalParams).map(nameOf);
      const restName = optionalName(rest);
      const writtenRest = optionalName(originalRest) ?? restName;
      const inner = restName === null
        ? frameScope(paramNames, writtenParams, body, scope)
        : frameScope([...paramNames, restName], [...writtenParams, writtenRest], body, scope);
      return new LambdaNode(paramNames, assemble(body, analyze, libraryEnvironment, inner), restName,
        stringValue(name), writtenParams, writtenRest, inner.shape);
    }
    case 'letrec': {
      const [names, inits, body, originalNames] = parts;
      const bound = elements(names).map(nameOf);
      const written = elements(originalNames).map(nameOf);
      const inner = frameScope(bound, written, body, scope);
      const within = (f) => assemble(f, analyze, libraryEnvironment, inner);
      return new LetRecNode(bound, elements(inits).map(within), within(body), written, inner.shape);
    }
    case 'set':
      return new SetNode(nameOf(parts[0]), sub(parts[1]));
    case 'library-set':
      return new LibrarySetNode(nameOf(parts[0]), environmentOf(parts[1], libraryEnvironment), sub(parts[2]));
    case 'define':
      return new DefineNode(nameOf(parts[0]), sub(parts[1]));
    case 'app':
      return new TailAppNode(sub(parts[0]), elements(parts[1]).map(sub));
    case 'import':
      return new ImportNode(elements(parts[0]), importLibraries, analyze);
    case 'define-library':
      return new DefineLibraryNode(parts[0], defineLibrary, analyze);
    case 'define-syntax':
      return new DefineSyntaxNode(nameOf(parts[0]), parts[1]);
    case 'node':
      return parts[0];
    default:
      throw new Error(`not a core form: ${form.car.name}`);
  }
}
