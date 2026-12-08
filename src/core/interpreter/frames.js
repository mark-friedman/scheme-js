/**
 * Frame Classes for the Scheme interpreter.
 * 
 * This module contains all Frame classes. Frames represent "the rest of the
 * computation" and are pushed onto the frame stack (fstack). They are popped
 * and executed after AST nodes complete their immediate work.
 * 
 * All frames extend Executable and implement a step() method.
 */

import { Executable, ANS, CTL, ENV, FSTACK, THIS } from './stepables_base.js';
import { isSchemeClosure, isSchemeContinuation, isSchemePrimitive, SCHEME_PRIMITIVE, TailCall, ContinuationUnwind, Values, createContinuation, createNativeContinuation, SCHEME_RAW_CALL, isCompiledProcedure, callWithSchemeValues, callSchemeProcedure } from './values.js';
import { registerFrames, getWindFrameClass } from './frame_registry.js';
import { schemeToJsDeep, jsToScheme } from './js_interop.js';
import { Cons } from './cons.js';
import { Environment, LocalFrame, UNBOUND } from './environment.js';
import { globalContext } from './context.js';
import { GlobalRef, GLOBAL_SCOPE_ID, globalScopeRegistry } from './syntax_object.js';
import { SchemeApplicationError, SchemeArityError } from './errors.js';
import { UNWIND, finishUnwind, nativeFrameStack, openCompiledSegment, suspendFlush, restoreFlush, noteResume, windList, commonWinds, escapeTwin } from './unwind.js';

// Import AST nodes needed by frames (Literal, TailApp, RestoreContinuation)
// Note: This creates a dependency on ast_nodes, but it's a one-way dependency
import {
    LiteralNode, VariableNode, LocalVariableNode, LibraryVariableNode, TailAppNode, LambdaNode, RestoreContinuation,
    RaiseNode, raisedValue, freeValue, localValue
} from './ast_nodes.js';

// =============================================================================
// Helper Functions
// =============================================================================

/**
 * Register a binding with all currently active scopes.
 * Called when a define is evaluated during library loading.
 * Uses globalContext for scope tracking.
 * 
 * @param {string} name - The binding name
 * @param {any} [value] - The bound value (unused if GlobalRef is preferred)
 */
function registerBindingWithCurrentScopes(name, value) {
    const definingScopes = globalContext.getDefiningScopes();
    // Determine scope set (default to GLOBAL_SCOPE_ID if empty)
    const scopes = definingScopes.length > 0
        ? new Set(definingScopes)
        : new Set([GLOBAL_SCOPE_ID]);

    // Determine the specific defining scope (for Environment resolution)
    const definingScope = definingScopes.length > 0
        ? definingScopes[definingScopes.length - 1]
        : null;

    // Always bind as a GlobalRef to ensure dynamic lookup in the environment
    globalScopeRegistry.bind(name, scopes, new GlobalRef(name, definingScope));
}

/**
 * Filters out SentinelFrames from a stack.
 * SentinelFrames are JS boundary markers that should not be executed
 * when restoring a continuation.
 * @param {Array} stack - The stack to filter
 * @returns {Array} Stack with SentinelFrames removed
 */
function filterSentinelFrames(stack) {
    // Matched by a property rather than by `constructor.name`, so that a
    // sentinel carrying extra information -- a compiled-code boundary, say --
    // is still recognised as one.
    return stack.filter(f => f.isSentinel !== true);
}

// =============================================================================
// Frames - Let/Letrec
// =============================================================================

/**
 * Frame for a 'let' binding.
 * Waits for the binding value, then extends the environment and evaluates body.
 */
export class LetFrame extends Executable {
    /**
     * @param {string} varName - The variable name to bind.
     * @param {Executable} body - The body expression.
     * @param {Environment} env - The captured environment.
     */
    constructor(varName, body, env) {
        super();
        this.varName = varName;
        this.body = body;
        this.env = env;
    }

    step(registers, interpreter) {
        const bindingResult = registers[ANS];
        const newEnv = this.env.extend(this.varName, bindingResult);

        registers[CTL] = this.body;
        registers[ENV] = newEnv;
        return true;
    }
}

/**
 * Frame for a 'letrec' binding.
 * Waits for the lambda value, updates the placeholder, then evaluates body.
 */
export class LetRecFrame extends Executable {
    /**
     * @param {string} varName - The variable name to bind.
     * @param {Executable} body - The body expression.
     * @param {Environment} env - The captured environment (with placeholder).
     */
    constructor(varName, body, env) {
        super();
        this.varName = varName;
        this.body = body;
        this.env = env;
    }

    step(registers, interpreter) {
        const closure = registers[ANS];
        this.env.rebind(this.varName, closure);

        registers[CTL] = this.body;
        registers[ENV] = this.env;
        return true;
    }
}

// =============================================================================
// Frames - Control Flow
// =============================================================================

/**
 * Frame for an 'if' expression.
 * Waits for the test result, then evaluates appropriate branch.
 */
export class IfFrame extends Executable {
    /**
     * @param {Executable} consequent - The 'then' branch.
     * @param {Executable} alternative - The 'else' branch.
     * @param {Environment} env - The captured environment.
     */
    constructor(consequent, alternative, env) {
        super();
        this.consequent = consequent;
        this.alternative = alternative;
        this.env = env;
    }

    step(registers, interpreter) {
        const testResult = registers[ANS];

        if (testResult !== false) {
            registers[CTL] = this.consequent;
        } else {
            registers[CTL] = this.alternative;
        }
        registers[ENV] = this.env;
        return true;
    }
}

/**
 * Frame for a 'set!' expression.
 * Waits for the value, then updates the binding.
 */
export class SetFrame extends Executable {
    /**
     * @param {string} name - The variable name to set.
     * @param {Environment} env - The captured environment.
     */
    constructor(name, env) {
        super();
        this.name = name;
        this.env = env;
    }

    step(registers, interpreter) {
        const value = registers[ANS];
        this.env.set(this.name, value);
        // A procedure assigned to a top-level name, as `nboyer` assigns every
        // one of its own, is the compiler tier's as much as a defined one.
        if (interpreter.tier && isSchemeClosure(value)) {
            const args = [this.name, value, this.env.findEnv(this.name) ?? false];
            if (interpreter.tier['applied-in-program'] === true) {
                return applyInProgram(interpreter.tier.bound, args, new RestoreValueFrame(undefined), registers);
            }
            callSchemeProcedure(interpreter.tier.bound, args);
        }
        registers[ANS] = undefined;
        return false;
    }
}

/**
 * Frame for a 'define' expression.
 * Waits for the value, then creates a binding in the current scope.
 * Also registers the binding with any active defining scopes (for macro hygiene).
 */
export class DefineFrame extends Executable {
    /**
     * @param {string} name - The variable name to define.
     * @param {Environment} env - The captured environment.
     */
    constructor(name, env) {
        super();
        this.name = name;
        this.env = env;
    }

    step(registers, interpreter) {
        const value = registers[ANS];
        this.env.define(this.name, value);

        // Register binding with current defining scopes for macro referential transparency
        registerBindingWithCurrentScopes(this.name, value);

        // The compiler tier decides when a top-level procedure is compiled.
        if (interpreter.tier && isSchemeClosure(value)) {
            const args = [this.name, value, this.env];
            if (interpreter.tier['applied-in-program'] === true) {
                return applyInProgram(interpreter.tier.bound, args, new RestoreValueFrame(undefined), registers);
            }
            callSchemeProcedure(interpreter.tier.bound, args);
        }

        registers[ANS] = undefined;
        return false;
    }
}

/**
 * Records entry into a procedure for the debugger's shadow call stack.
 *
 * Tail calls must replace the current shadow frame rather than push a new one.
 * Pushing would both misreport the stack (a tail-recursive loop would appear
 * as unbounded recursion) and, worse, defeat tail-call optimization outright:
 * each pushed `DebugExitFrame` stays on the real frame stack until the whole
 * chain returns, so a tail loop's memory would grow with its iteration count
 * whenever debugging was switched on.
 *
 * Tail position is detected from the frame stack rather than from the expander,
 * which does not compute it. A `DebugExitFrame` sitting on top of the stack at
 * the moment of application means nothing is pending in the calling procedure,
 * so this call's result flows straight to that procedure's exit -- which is
 * exactly what it means to be in tail position. In a non-tail call the pending
 * work has already pushed its own frame above the exit frame.
 *
 * @param {Object} interpreter - The interpreter, carrying the debug runtime.
 * @param {Array} fstack - The current frame stack.
 * @param {Object} frameInfo - `{name, env, source}` for the procedure entered.
 * @returns {void}
 */
function recordDebugFrameEntry(interpreter, fstack, frameInfo) {
    const isTailCall = fstack.length > 0 && fstack[fstack.length - 1] instanceof DebugExitFrame;

    if (isTailCall) {
        // Reuse the exit frame already on the stack; replacing keeps the shadow
        // stack the same depth and records the TCO count for display.
        interpreter.debugRuntime.replaceFrame(frameInfo);
    } else {
        interpreter.debugRuntime.enterFrame(frameInfo);
        fstack.push(new DebugExitFrame());
    }
}

/**
 * Special frame pushed by the debugger to track function exit.
 */
export class DebugExitFrame extends Executable {
    step(registers, interpreter) {
        if (interpreter.debugRuntime) {
            interpreter.debugRuntime.exitFrame();
        }
        return false;
    }
}

/**
 * Frame for a 'begin' expression, or any other sequence: a procedure body of
 * several expressions, and the forms that expand to `begin` such as `when`,
 * `unless` and `cond` clauses. Evaluates the remaining expressions in turn;
 * the sequence's value is the last one's.
 *
 * The frame exists only while some expression after the current one is left
 * to evaluate. The last expression is in tail position (R7RS 3.5) -- the
 * sequence has nothing left to do with its value -- so it is evaluated with no
 * frame for the sequence beneath it. An exhausted frame left there would make
 * any loop whose body ends in a sequence gain a frame per iteration, and would
 * hide a procedure's `DebugExitFrame` from the debugger's tail-call detection.
 */
export class BeginFrame extends Executable {
    /**
     * @param {Array<Executable>} remainingExprs - Expressions left to evaluate.
     * @param {Environment} env - The captured environment.
     */
    constructor(remainingExprs, env) {
        super();
        this.remainingExprs = remainingExprs;
        this.env = env;
    }

    step(registers, interpreter) {
        if (this.remainingExprs.length === 0) {
            return false;
        }

        const nextExpr = this.remainingExprs[0];
        if (this.remainingExprs.length > 1) {
            registers[FSTACK].push(new BeginFrame(this.remainingExprs.slice(1), this.env));
        }

        registers[CTL] = nextExpr;
        registers[ENV] = this.env;
        return true;
    }
}

// =============================================================================
// Frames - Application
// =============================================================================

/**
 * Frame for a function application.
 * Accumulates evaluated arguments, then performs the application.
 */
export class AppFrame extends Executable {
    /**
     * @param {Array<Executable>} exprs - The operator followed by the operand
     *   expressions. This array belongs to the AST node and is shared by every
     *   frame for this call site; it is never modified.
     * @param {number} index - Index within `exprs` of the expression whose
     *   value is being awaited.
     * @param {Array<*>} values - Values of `exprs[0..index-1]`, in order.
     * @param {Environment} env - The captured environment.
     */
    constructor(exprs, index, values, env) {
        super();
        this.exprs = exprs;
        this.index = index;
        this.values = values;
        this.env = env;
    }

    step(registers, interpreter) {
        // A fresh `values` array is built on every step rather than the frame
        // being advanced in place. That is deliberate: `call/cc` captures the
        // frame stack by copying the array, so frames are shared with every
        // continuation captured while this call was being evaluated. Mutating a
        // frame would let a captured continuation observe operands evaluated
        // after its capture. `dynamic-wind` compounds this: its unwind/rewind
        // logic finds the common ancestor of two stacks by frame identity, so
        // frames cannot be cloned at capture time either.
        return continueApplication(
            this.exprs,
            this.index + 1,
            [...this.values, registers[ANS]],
            this.env,
            registers,
            interpreter
        );
    }

}


// =============================================================================
// Application
// =============================================================================

/**
 * Invokes a captured continuation, running the `dynamic-wind` thunks that lie
 * between the current stack and the captured one.
 *
 * A module-level function rather than a method so that both `AppFrame` and the
 * inlined application path can reach it.
 *
 * @param {Function} func - The continuation being invoked.
 * @param {Array<*>} args - The values being passed to it.
 * @param {Environment} env - Environment for any wind thunks that must run.
 * @param {Array} registers - The interpreter register array.
 * @param {Object} interpreter - The interpreter instance.
 * @returns {boolean} Whether the trampoline should continue.
 */
function invokeContinuationFrom(func, args, env, registers, interpreter) {
    const currentStack = registers[FSTACK];
    // A continuation a driver made has its frame stack made when first needed.
    const targetStack = func.fstack ?? (func.fstack = nativeFrameStack(func));

    // Handle multiple values: wrap 2+ args in Values, like `values` primitive
    let value;
    if (args.length === 0) {
        value = null;
    } else if (args.length === 1) {
        value = args[0];
    } else {
        value = new Values(args);
    }

    // Get WindFrame class for instanceof check
    const WindFrameClass = getWindFrameClass();

    // 1. Find common ancestor
    let i = 0;
    while (i < currentStack.length && i < targetStack.length && currentStack[i] === targetStack[i]) {
        i++;
    }
    const ancestorIndex = i;

    // A continuation captured in this run of the interpreter, while the run
    // is still going: the two stacks share everything up to and including the
    // run's sentinel. A run that JavaScript started -- a callback, or the
    // library system called from the expander -- has the Scheme frames beneath
    // its caller under that sentinel, so its continuations hold them too; but
    // a jump to one of its own continuations stays in it, and the run returns
    // to the JavaScript that started it. Only a continuation reaching past the
    // run unwinds to the outermost one, which is all that can reinstate frames
    // beneath JavaScript that cannot be resumed.
    let sentinel = currentStack.length - 1;
    while (sentinel >= 0 && currentStack[sentinel].isSentinel !== true) sentinel--;
    const withinRun = sentinel >= 0 && ancestorIndex > sentinel;

    // 2. Identify WindFrames to unwind
    const toUnwind = currentStack.slice(ancestorIndex).reverse().filter(f => f instanceof WindFrameClass);

    // 3. Identify WindFrames to rewind
    const toRewind = targetStack.slice(ancestorIndex).filter(f => f instanceof WindFrameClass);

    // 4. Construct sequence of operations
    const actions = [];

    for (const frame of toUnwind) {
        actions.push(new TailAppNode(new LiteralNode(frame.after), []));
    }
    for (const frame of toRewind) {
        actions.push(new TailAppNode(new LiteralNode(frame.before), []));
    }

    const fromWinds = windList.v;
    const targetWinds = func.winds ?? null;
    if (fromWinds !== targetWinds) {
        const common = commonWinds(fromWinds, targetWinds);
        for (let w = fromWinds; w !== common; w = w.cdr) {
            actions.push(new SetWindsNode(w.cdr));
            actions.push(new TailAppNode(new LiteralNode(w.car.cdr), []));
        }
        const entered = [];
        for (let w = targetWinds; w !== common; w = w.cdr) entered.push(w);
        for (let i = entered.length - 1; i >= 0; i--) {
            actions.push(new SetWindsNode(entered[i].cdr));
            actions.push(new TailAppNode(new LiteralNode(entered[i].car.car), []));
            actions.push(new SetWindsNode(entered[i]));
        }
    }

    if (withinRun) {
        if (actions.length === 0) {
            registers[FSTACK] = [...targetStack];
            registers[ANS] = value;
            return false;
        }
        actions.push(new RestoreContinuation([...targetStack], value));
        if (actions.length > 1) registers[FSTACK].push(new BeginFrame(actions.slice(1), env));
        registers[CTL] = actions[0];
        return true;
    }

    // CRITICAL: Unwind JS stack (Return Value Mode)
    if (actions.length === 0) {
        const filteredStack = filterSentinelFrames(targetStack);
        registers[FSTACK] = [...filteredStack];
        registers[ANS] = value;

        if (interpreter.inNestedRun()) {
            throw new ContinuationUnwind(registers, true, func, args, targetStack);
        }
        return false;
    }

    // Append the final restoration (with SentinelFrames filtered out)
    const filteredStack = filterSentinelFrames(targetStack);
    actions.push(new RestoreContinuation(filteredStack, value));

    // Execute via BeginFrame mechanism
    const firstAction = actions[0];
    const remainingActions = actions.slice(1);

    if (remainingActions.length > 0) {
        registers[FSTACK].push(new BeginFrame(remainingActions, env));
    }

    registers[CTL] = firstAction;

    // CRITICAL: Unwind JS stack (Tail Call Mode)
    if (interpreter.inNestedRun()) {
        throw new ContinuationUnwind(registers, false, func, args, targetStack);
    }

    return true;
}

/**
 * Restores `windList.v` between wind thunk steps during continuation invocation.
 */
class SetWindsNode extends Executable {
    /**
     * @param {Cons|null} winds - The winds list to set in force.
     */
    constructor(winds) {
        super();
        this.winds = winds;
    }

    step() {
        windList.v = this.winds;
        return false;
    }
}

/**
 * Makes a call's frame of slots, its procedure's or its lambda's, and enters
 * it.
 *
 * The array the call was evaluated into is the frame's slots: the procedure,
 * then its arguments -- the rest of them a list, for a rest parameter -- then
 * a slot for each name its body defines. No continuation holds the array
 * (`AppFrame`), so the frame may.
 *
 * @param {Environment} parent - The environment the procedure was made in.
 * @param {FrameShape} shape - The frame's slots.
 * @param {string|null} restParam - The rest parameter's name, or null.
 * @param {number} required - How many parameters precede it.
 * @param {Array<*>} values - The procedure, then its arguments.
 * @param {Array} registers - The interpreter register array.
 * @returns {LocalFrame} The frame.
 */
function enterFrame(parent, shape, restParam, required, values, registers) {
    if (restParam) {
        let restList = null;
        for (let i = values.length - 1; i > required; i--) restList = new Cons(values[i], restList);
        values.length = required + 1;
        values.push(restList);
    }
    while (values.length < shape.size) values.push(UNBOUND);
    const frame = new LocalFrame(parent, shape, values);
    // A method call's receiver, which the body reads as `this`.
    if (registers[THIS] !== undefined) frame.self = registers[THIS];
    registers[ENV] = frame;
    return frame;
}

/**
 * Frame for an application whose operator and operands have been evaluated,
 * waiting for the compiler tier's hook to return before it applies them
 * (`applyInProgram`). The call has been counted already, so the tier is not
 * told of it again.
 */
export class ApplyFrame extends Executable {
    /**
     * @param {Array<*>} values - The operator's value, then the operands'.
     * @param {Environment} env - The environment of the call site.
     */
    constructor(values, env) {
        super();
        this.values = values;
        this.env = env;
    }

    step(registers, interpreter) {
        // Copied, since a continuation may take this frame up again, and the
        // call's frame is made of the array it is given.
        return applyValues(this.values.slice(), this.env, registers, interpreter);
    }
}

/**
 * Applies one of the compiler tier's hooks in this run, as any procedure of
 * the program is applied, and then takes up the frame given: with the
 * system's own Scheme open to the program's debugger, so that the compiler's
 * code beneath the hook runs where the debugger can pause it
 * (`applied-in-program` in src/compiler/tier.scm). Called directly, on the
 * compiler's interpreter, it would run in a run of its own, where the
 * debugger cannot wait.
 *
 * @param {Function} hook - The hook, a Scheme procedure.
 * @param {Array<*>} args - Its arguments, Scheme values.
 * @param {Executable} after - The frame that takes up what the step was doing.
 * @param {Array} registers - The interpreter register array.
 * @returns {boolean} True, to continue the trampoline.
 */
function applyInProgram(hook, args, after, registers) {
    registers[FSTACK].push(after);
    registers[CTL] = new TailAppNode(new LiteralNode(hook), args.map((arg) => new LiteralNode(arg)));
    return true;
}

/**
 * Continues an application: evaluates any operands that remain, then applies.
 *
 * `values` holds the already-evaluated operator and operands, in order;
 * `exprs[index]` is the next expression needing evaluation. `values` must be an
 * array owned by the caller -- it is mutated here before being handed to a new
 * frame, which is safe only because no frame already on the stack, and no
 * captured continuation, holds a reference to it.
 *
 * @param {Array<Executable>} exprs - Operator followed by operand expressions.
 * @param {number} index - Index of the next expression to evaluate.
 * @param {Array<*>} values - Values evaluated so far.
 * @param {Environment} env - The environment of the call site.
 * @param {Array} registers - The interpreter register array.
 * @param {Object} interpreter - The interpreter instance.
 * @returns {boolean} Whether the trampoline should continue.
 */
export function continueApplication(exprs, index, values, env, registers, interpreter) {
    // Operands that cannot capture a continuation are evaluated here rather
    // than suspended into a frame and bounced through the trampoline. A
    // literal and a variable reference each produce a value with no
    // sub-computation, so there is nothing for a continuation to be
    // captured in the middle of, and evaluating them in place is
    // indistinguishable from evaluating them through the trampoline.
    //
    // This matters because the frame machinery, not the work it schedules,
    // dominates the profile: a call like `(< n 2)` previously cost three
    // frames and six dispatches to compute one comparison.
    //
    // Not done while debugging: the debugger's breakpoint check happens per
    // dispatch, so inlining an operand would make it unstoppable. Suspending
    // on every operand reproduces the previous behaviour exactly, and the
    // fidelity matters more than the speed on that path.
    if (!(interpreter.debugRuntime && interpreter.debugRuntime.enabled)) {
        while (index < exprs.length) {
            const expr = exprs[index];
            const kind = expr.constructor;
            if (kind === LiteralNode) {
                values.push(expr.value);
            } else if (kind === LocalVariableNode) {
                values.push(localValue(expr, env));
            } else if (kind === VariableNode) {
                values.push(freeValue(expr, env));
            } else if (kind === LibraryVariableNode) {
                values.push(expr.env.lookup(expr.name));
            } else if (kind === TailAppNode) {
                // An operand that applies a primitive is applied here too
                // (`applyInPlace`), and one that cannot be is left to the
                // trampoline with this application waiting beneath it.
                const base = registers[FSTACK].length;
                const value = applyInPlace(expr, env, registers, interpreter);
                if (value === LEFT) return waitBeneath(registers, base, new AppFrame(exprs, index, values, env));
                values.push(value);
            } else {
                break;
            }
            index++;
        }
    }

    if (index < exprs.length) {
        registers[FSTACK].push(new AppFrame(exprs, index, values, env));
        registers[CTL] = exprs[index];
        registers[ENV] = env;
        return true;
    }

    // All arguments evaluated, ready to apply
    const func = values[0];

    // A top-level procedure waiting to be compiled, whose calls have run out,
    // or any of whose calls is due while the tier compiles every procedure
    // (`set-tier-eager!` in src/compiler/tier.scm). Compiled, it no longer
    // answers as a closure, and this call runs compiled below, as any call to
    // a compiled procedure does -- once the tier's hook has returned, when it
    // is applied in this run.
    if (isSchemeClosure(func) && func.tierCountdown !== 0
        && (--func.tierCountdown === 0 || interpreter.tier?.eager === true) && interpreter.tier) {
        if (interpreter.tier['applied-in-program'] === true) {
            return applyInProgram(interpreter.tier.due, [func], new ApplyFrame(values, env), registers);
        }
        callSchemeProcedure(interpreter.tier.due, [func]);
    }
    return applyValues(values, env, registers, interpreter);
}

/**
 * Applies a procedure to its arguments, evaluated: the operator and operands'
 * values, in order.
 *
 * @param {Array<*>} values - The operator's value, then the operands'.
 * @param {Environment} env - The environment of the call site.
 * @param {Array} registers - The interpreter register array.
 * @param {Object} interpreter - The interpreter instance.
 * @returns {boolean} Whether the trampoline should continue.
 */
function applyValues(values, env, registers, interpreter) {
    const func = values[0];

    // 1. SCHEME CLOSURE APPLICATION
    // Check for callable Scheme closures first (they are typeof 'function')
    if (isSchemeClosure(func)) {
        // Called with the wrong number of arguments, it is an error (R7RS
        // 4.1.4), signalled as compiled code signals it. JavaScript's calls
        // arrive fitted to the parameters (`createClosure`), so only
        // Scheme's are checked.
        const argc = values.length - 1;
        const required = func.params.length;
        if (func.restParam ? argc < required : argc !== required) {
            throw new SchemeArityError(func.name || 'anonymous', required, func.restParam ? Infinity : required, argc);
        }
        registers[CTL] = func.body;

        const shape = func.shape;
        if (shape !== null) {
            const frame = enterFrame(func.env, shape, func.restParam, required, values, registers);
            if (interpreter.debugRuntime?.enabled) {
                recordDebugFrameEntry(interpreter, registers[FSTACK], {
                    name: func.name || 'anonymous',
                    env: frame,
                    source: func.source
                });
            }
        } else if (func.restParam) {
            // The operands are only materialized as their own array on the
            // paths that need one. The fixed-parameter path -- the common
            // case by a wide margin -- reads them in place instead.
            const args = values.slice(1);
            // Required params get their args, rest param gets remaining as list
            const requiredCount = func.params.length;
            const requiredArgs = args.slice(0, requiredCount);
            const restArgs = args.slice(requiredCount);

            // Build a Scheme list from rest args
            let restList = null;
            for (let i = restArgs.length - 1; i >= 0; i--) {
                restList = new Cons(restArgs[i], restList);
            }

            // Extend environment with required params + rest param
            const allParams = [...func.params, func.restParam];
            const allOriginalParams = [...(func.originalParams || func.params), (func.originalRestParam || func.restParam)];
            const allArgs = [...requiredArgs, restList];
            let newEnv = func.env.extendMany(allParams, allArgs, allOriginalParams);
            // Bind 'this' pseudo-variable if available (method call)
            if (registers[THIS] !== undefined) {
                registers[ENV] = newEnv.extend('this', registers[THIS], 'this');
            } else {
                registers[ENV] = newEnv;
            }

            // Instrumentation: record frame entry (tail-call aware), while
            // debugging is on: a runtime attached and off, as the CLI's is
            // until asked, would otherwise cost every call.
            if (interpreter.debugRuntime?.enabled) {
                recordDebugFrameEntry(interpreter, registers[FSTACK], {
                    name: func.name || 'anonymous',
                    env: newEnv,
                    source: func.source
                });
            }
        } else {
            // Read operands straight out of `values` at offset 1, rather
            // than from the `args` copy, saving an array per call.
            let newEnv = func.env.extendManyFrom(func.params, values, 1, func.originalParams);
            // Bind 'this' pseudo-variable if available (method call)
            if (registers[THIS] !== undefined) {
                registers[ENV] = newEnv.extend('this', registers[THIS], 'this');
            } else {
                registers[ENV] = newEnv;
            }

            // Instrumentation: record frame entry (tail-call aware), while
            // debugging is on: a runtime attached and off, as the CLI's is
            // until asked, would otherwise cost every call.
            if (interpreter.debugRuntime?.enabled) {
                recordDebugFrameEntry(interpreter, registers[FSTACK], {
                    name: func.name || 'anonymous',
                    env: newEnv,
                    source: func.source
                });
            }
        }
        return true;
    }

    // A lambda applied where it is written, a `let`: as a closure of it would
    // be, made where the application is.
    if (func instanceof LambdaNode) {
        const argc = values.length - 1;
        const required = func.params.length;
        if (func.restParam ? argc < required : argc !== required) {
            throw new SchemeArityError(func.name || 'anonymous', required, func.restParam ? Infinity : required, argc);
        }
        registers[CTL] = func.body;
        enterFrame(env, func.shape, func.restParam, required, values, registers);
        return true;
    }

    const args = values.slice(1);

    // 2. SCHEME CONTINUATION INVOCATION
    // Check for callable Scheme continuations (they are also typeof 'function')
    if (isSchemeContinuation(func)) {
        return invokeContinuationFrom(func, args, env, registers, interpreter);
    }

    // 3. JS FUNCTION APPLICATION
    // Regular JavaScript functions (including callable closures passed to JS)
    if (typeof func === 'function') {
        // CRITICAL: Push the current Scheme context before calling JS.
        // This allows callable closures/continuations invoked by JS to
        // properly track dynamic-wind frames for unwinding/rewinding.
        interpreter.pushJsContext(registers[FSTACK]);

        // Compiled code called from here may move its frames to the heap
        // stack when the JavaScript stack gets deep, since the unwind that
        // does it ends here, or passes through this run to one it ends in;
        // beneath any other function it would not. Given
        // back after a normal return only: after an exception, `run` gives back
        // what it found on entry, and until then every call out of this run
        // sets it again. A `finally` here would sit in every nested run on the
        // JavaScript stack, and cost recursion alternating between compiled
        // and interpreted code 8% of the depth it can reach.
        // A procedure compiled code made nested in another is compiled too,
        // and is its own raw entry (`CompiledLambda` in values.js).
        const compiled = isCompiledProcedure(func);
        const flush = compiled ? openCompiledSegment(interpreter.unwindsOut) : suspendFlush();
        // A compiled procedure's plain call faces JavaScript, converting; the
        // interpreter holds Scheme values, so calls its raw entry.
        const callee = compiled ? (func[SCHEME_RAW_CALL] ?? func) : func;
        let result;
        try {
            // A JavaScript function of JavaScript's own, rather than one that
            // takes Scheme values, is given its arguments converted
            // throughout, and its result is converted back one level, as
            // `js-invoke` converts it (an integral number to an exact
            // integer) -- always, as compiled code converts them (`callForeign`
            // in values.js): nothing else may choose a conversion here, or a
            // compiled procedure's tail calls, which come here, and its other
            // calls, which do not, would give one function different values.
            const foreign = !isSchemePrimitive(callee);
            const appliedArgs = foreign ? args.map(a => schemeToJsDeep(a)) : args;

            result = callee(...appliedArgs);
            if (foreign) result = jsToScheme(result);
            restoreFlush(flush);
        } finally {
            // Pop the context after JS returns (or throws)
            interpreter.popJsContext();
        }

        // The callee was compiled, and something below it began capturing a
        // continuation. Every compiled frame between that capture and here has
        // recorded itself on the way out; splicing them in where the boundary
        // sat completes the stack, and the capture can finish.
        if (result === UNWIND) {
            return finishUnwind(registers, interpreter, CAPTURE_HOOKS);
        }

        if (result instanceof TailCall) return takeTailCall(result, registers);

        registers[ANS] = result;
        return false;
    }

    throw new SchemeApplicationError(func);
}

// =============================================================================
// Applying primitives in place
// =============================================================================

/**
 * What an expression evaluated in place answers when it could not finish
 * there: the rest of its work is the run's next step, in `registers[CTL]`,
 * and its value will arrive in `registers[ANS]` as any step's does.
 */
const LEFT = Symbol('left to the trampoline');

/**
 * Evaluates an operand, or an `if`'s test, that is an application on the
 * JavaScript stack, where its operator's value is a primitive: its operands
 * the same way, the primitive called directly, its value answered. Through
 * the trampoline, each such application cost a frame for the application
 * waiting on it, a copy of that frame's values, and three steps -- `(tak (- x
 * 1) y z)` four frames and a dozen steps to make one call -- and the
 * trampoline's own machinery, not the work it schedules, is most of an
 * interpreted program's time.
 *
 * Where it cannot finish here, it leaves the rest to the trampoline and
 * answers `LEFT`: an operator that is not a primitive, or an operand that is
 * not an application, a literal or a variable, is left as the expression to
 * evaluate, before anything of it is done; a primitive that answers a pending
 * call -- `apply`, `call/cc`, `raise` -- or the unwind sentinel leaves the
 * call's rest. Each application it was evaluating an operand of then puts its
 * frame beneath what that left (`waitBeneath`), so the stack is the one the
 * trampoline would have built had it evaluated them, and the run goes on
 * from the same point. Nothing is done twice: only what has done nothing --
 * read a variable -- is left to be evaluated again.
 *
 * A primitive is a function marked `SCHEME_PRIMITIVE` and not compiled:
 * compiled procedures, closures and continuations are applied by the
 * trampoline. A primitive that calls Scheme back sees, beneath its call, the
 * frames on the stack, not those of the applications waiting here, which are
 * not on it yet; none of them is a `dynamic-wind`'s, which is what a run
 * started from JavaScript needs of them (`getParentContext`).
 *
 * @param {TailAppNode} app - The application.
 * @param {Environment} env - Where it is evaluated.
 * @param {Array} registers - The interpreter register array.
 * @param {Object} interpreter - The interpreter instance.
 * @returns {*} Its value, or `LEFT`.
 */
function applyInPlace(app, env, registers, interpreter) {
    const exprs = app.exprs;
    const operator = exprs[0];
    let func;
    if (operator.constructor === VariableNode) func = freeValue(operator, env);
    else if (operator.constructor === LibraryVariableNode) func = operator.env.lookup(operator.name);
    else if (operator.constructor === LocalVariableNode) func = localValue(operator, env);
    else return leave(app, env, registers);
    if (typeof func !== 'function' || func[SCHEME_PRIMITIVE] !== true || func.$compiled === true) {
        return leave(app, env, registers);
    }

    // The operands, the first three held apart so that most calls make no
    // array of them.
    const count = exprs.length - 1;
    const base = registers[FSTACK].length;
    let a, b, c, more = null;
    if (count >= 1) {
        a = operandInPlace(exprs[1], env, registers, interpreter);
        if (a === LEFT) { waitBeneath(registers, base, new AppFrame(exprs, 1, [func], env)); return LEFT; }
    }
    if (count >= 2) {
        b = operandInPlace(exprs[2], env, registers, interpreter);
        if (b === LEFT) { waitBeneath(registers, base, new AppFrame(exprs, 2, [func, a], env)); return LEFT; }
    }
    if (count >= 3) {
        c = operandInPlace(exprs[3], env, registers, interpreter);
        if (c === LEFT) { waitBeneath(registers, base, new AppFrame(exprs, 3, [func, a, b], env)); return LEFT; }
    }
    if (count >= 4) {
        more = [a, b, c];
        for (let i = 4; i <= count; i++) {
            const value = operandInPlace(exprs[i], env, registers, interpreter);
            if (value === LEFT) { waitBeneath(registers, base, new AppFrame(exprs, i, [func, ...more], env)); return LEFT; }
            more.push(value);
        }
    }

    // Called as `applyValues` calls a function: the stack beneath recorded
    // for a run it starts, and the compiled code it calls kept from moving
    // its frames through it.
    interpreter.pushJsContext(registers[FSTACK]);
    let result;
    try {
        const flush = suspendFlush();
        switch (count) {
            case 0: result = func(); break;
            case 1: result = func(a); break;
            case 2: result = func(a, b); break;
            case 3: result = func(a, b, c); break;
            default: result = func(...more);
        }
        restoreFlush(flush);
    } finally {
        interpreter.popJsContext();
    }
    if (result === UNWIND) {
        registers[CTL] = new CompiledEntryRemainder('unwind', null);
        return LEFT;
    }
    if (result instanceof TailCall) {
        takeTailCall(result, registers);
        return LEFT;
    }
    return result;
}

/**
 * An operand evaluated in place: a literal, a variable or an application of
 * a primitive (`applyInPlace`); anything else left to the trampoline.
 * @param {Executable} expr - The operand.
 * @param {Environment} env - Where it is evaluated.
 * @param {Array} registers - The interpreter register array.
 * @param {Object} interpreter - The interpreter instance.
 * @returns {*} Its value, or `LEFT`.
 */
function operandInPlace(expr, env, registers, interpreter) {
    const kind = expr.constructor;
    if (kind === LiteralNode) return expr.value;
    if (kind === LocalVariableNode) return localValue(expr, env);
    if (kind === VariableNode) return freeValue(expr, env);
    if (kind === LibraryVariableNode) return expr.env.lookup(expr.name);
    if (kind === TailAppNode) return applyInPlace(expr, env, registers, interpreter);
    return leave(expr, env, registers);
}

/**
 * Leaves an expression, nothing of it done, for the trampoline to evaluate.
 * @param {Executable} expr - The expression.
 * @param {Environment} env - Where it is evaluated.
 * @param {Array} registers - The interpreter register array.
 * @returns {symbol} `LEFT`.
 */
function leave(expr, env, registers) {
    registers[CTL] = expr;
    registers[ENV] = env;
    return LEFT;
}

/**
 * Puts the frame of what was waiting on an expression left to the
 * trampoline beneath what that expression left on the stack: at `base`, the
 * stack's height when the waiting began. Frames of applications nested in
 * one another are put there innermost first, so each goes beneath the ones
 * inside it.
 * @param {Array} registers - The interpreter register array.
 * @param {number} base - The stack's height when the waiting began.
 * @param {Executable} frame - The waiting frame.
 * @returns {boolean} True, to continue the trampoline.
 */
function waitBeneath(registers, base, frame) {
    const fstack = registers[FSTACK];
    if (fstack.length === base) fstack.push(frame);
    else fstack.splice(base, 0, frame);
    return true;
}

/**
 * An `if` whose test is an application: the test applied in place
 * (`applyInPlace`) and the branch taken, or, where it is left to the
 * trampoline, the `if`'s frame put beneath it.
 * @param {IfNode} node - The `if`.
 * @param {Environment} env - Where it is evaluated.
 * @param {Array} registers - The interpreter register array.
 * @param {Object} interpreter - The interpreter instance.
 * @returns {boolean} True, to continue the trampoline.
 */
function branchInPlace(node, env, registers, interpreter) {
    const base = registers[FSTACK].length;
    const test = applyInPlace(node.test, env, registers, interpreter);
    if (test === LEFT) return waitBeneath(registers, base, new IfFrame(node.consequent, node.alternative, env));
    registers[CTL] = test !== false ? node.consequent : node.alternative;
    return true;
}

/**
 * Makes the tail call a procedure returned, as the run's next step.
 * @param {TailCall} result - The tail call.
 * @param {Array} registers - The interpreter registers.
 * @returns {boolean} True, to continue the trampoline.
 */
function takeTailCall(result, registers) {
    const target = result.func;
    if (isSchemeClosure(target) || isSchemeContinuation(target) || typeof target === 'function') {
        const tailArgs = result.args || [];
        const argLiterals = tailArgs.map(a => new LiteralNode(a));
        registers[CTL] = new TailAppNode(new LiteralNode(target), argLiterals);
        return true;
    }
    // What is neither a procedure nor a node -- `(apply 5 '())` -- is reported
    // as an application of it is, not run as a node.
    if (!(target instanceof Executable)) throw new SchemeApplicationError(target);
    registers[CTL] = target;
    // `eval` hands back the expression with the environment it is to run in,
    // which is not the one around the call.
    if (result.args instanceof Environment) registers[ENV] = result.args;
    return true;
}

/**
 * The first step of a run started to finish what a compiled procedure that
 * JavaScript called directly could not finish on its own
 * (`Interpreter.callCompiledEntry`): an unwind it began, moving its frames to
 * the heap or capturing a continuation, which the run's stack takes as a run's
 * own call would have; a tail call it returned; or what it threw, thrown
 * again here, where the run's handlers -- its exception handlers, a
 * continuation's unwinding -- deal with it as they would have had the run made
 * the call. Each is what the run would have met as the call's own step, had
 * the call gone through it as before, so the run's stack is the same.
 */
export class CompiledEntryRemainder extends Executable {
    /**
     * @param {'unwind'|'tail'|'throw'} kind - What is left.
     * @param {*} value - The tail call, or what was thrown.
     */
    constructor(kind, value) {
        super();
        this.kind = kind;
        this.value = value;
    }

    step(registers, interpreter) {
        if (this.kind === 'unwind') return finishUnwind(registers, interpreter, CAPTURE_HOOKS);
        if (this.kind === 'tail') return takeTailCall(this.value, registers);
        throw this.value;
    }
}


// =============================================================================
// Frames - Dynamic Wind
// =============================================================================

/**
 * Frame used to set up 'dynamic-wind' after 'before' thunk runs.
 */
export class DynamicWindSetupFrame extends Executable {
    /**
     * @param {Closure} before - The 'before' thunk.
     * @param {Closure} thunk - The main thunk.
     * @param {Closure} after - The 'after' thunk.
     * @param {Environment} env - The captured environment.
     */
    constructor(before, thunk, after, env) {
        super();
        this.before = before;
        this.thunk = thunk;
        this.after = after;
        this.env = env;
    }

    step(registers, interpreter) {
        // 'before' has completed. 'ans' is ignored.
        registers[FSTACK].push(new WindFrame(
            this.before,
            this.after,
            this.env
        ));

        registers[CTL] = new TailAppNode(new LiteralNode(this.thunk), []);
        registers[ENV] = this.env;
        return true;
    }
}

/**
 * Frame for 'dynamic-wind' execution.
 * Represents an active dynamic extent.
 * When we return through this frame normally, we run 'after'.
 */
export class WindFrame extends Executable {
    /**
     * @param {Closure} before - The 'before' thunk.
     * @param {Closure} after - The 'after' thunk.
     * @param {Environment} env - The captured environment.
     */
    constructor(before, after, env) {
        super();
        this.before = before;
        this.after = after;
        this.env = env;
    }

    step(registers, interpreter) {
        const result = registers[ANS];

        registers[FSTACK].push(new RestoreValueFrame(result));

        registers[CTL] = new TailAppNode(new LiteralNode(this.after), []);
        return true;
    }
}

/**
 * Frame for 'dynamic-wind' to restore a value after the 'after' thunk runs.
 */
export class RestoreValueFrame extends Executable {
    /**
     * @param {*} savedValue - The value to restore to 'ans'.
     */
    constructor(savedValue) {
        super();
        this.savedValue = savedValue;
    }

    step(registers, interpreter) {
        registers[ANS] = this.savedValue;
        return false;
    }
}

// =============================================================================
// Frames - Multiple Values
// =============================================================================

/**
 * Frame for call-with-values.
 * Waits for producer result, unpacks Values if present, then applies consumer.
 */
export class CallWithValuesFrame extends Executable {
    /**
     * @param {Closure} consumer - The consumer procedure
     * @param {Environment} env - The captured environment
     */
    constructor(consumer, env) {
        super();
        this.consumer = consumer;
        this.env = env;
    }

    step(registers, interpreter) {
        const result = registers[ANS];

        // Unpack Values object, or treat single value as 1-element array
        let args;
        if (result instanceof Values) {
            args = result.toArray();
        } else {
            args = [result];
        }

        // Create argument Literals for TailApp
        const argLiterals = args.map(a => new LiteralNode(a));

        // Invoke consumer with the values
        registers[CTL] = new TailAppNode(new LiteralNode(this.consumer), argLiterals);
        registers[ENV] = this.env;
        return true;
    }
}

// =============================================================================
// Frames - Exceptions
// =============================================================================

/**
 * Frame representing an active exception handler.
 * Installed by with-exception-handler, searched by raise.
 * When control returns normally through this frame, it just passes through.
 */
export class ExceptionHandlerFrame extends Executable {
    /**
     * @param {Closure|Function} handler - Exception handler procedure
     * @param {Environment} env - The captured environment
     */
    constructor(handler, env) {
        super();
        this.handler = handler;
        this.env = env;
    }

    step(registers, interpreter) {
        // Handler frame is popped normally - just pass through
        // The value in ANS is the result of the thunk
        return false;
    }
}

/**
 * Frame for handling return from a non-continuable exception.
 * If the handler returns, this frame re-raises the exception to outer handlers,
 * as per R7RS which states returning from a non-continuable exception handler
 * is undefined behavior (we implement it as re-raise).
 */
export class RaiseNonContinuableResumeFrame extends Executable {
    /**
     * @param {*} exception - The exception being raised
     * @param {Environment} env - The captured environment
     */
    constructor(exception, env) {
        super();
        this.exception = exception;
        this.env = env;
    }

    step(registers, interpreter) {
        // Handler returned from non-continuable exception
        // Re-raise the exception to continue propagating to outer handlers
        registers[CTL] = new RaiseNode(this.exception, false);
        return true;
    }
}

// =============================================================================
// Compiled Frames
// =============================================================================

/**
 * A suspended compiled procedure, as an interpreter frame.
 *
 * Once one of these is on the frame stack, a compiled procedure is part of a
 * continuation like anything else: the interpreter pops it and calls `step`,
 * and `step` resumes the procedure just after the call it was making.
 */
export class CompiledFrame extends Executable {
    /**
     * @param {Function} twin - The procedure's resumable form.
     * @param {number} pc - The block to continue at.
     * @param {Object} slots - Spilled local variables.
     */
    constructor(twin, pc, slots) {
        super();
        this.twin = twin;
        this.pc = pc;
        this.slots = slots;
    }

    /**
     * Resumes the procedure just after the call it was suspended at.
     * @param {Array} registers - The interpreter registers.
     * @param {Object} interpreter - The interpreter.
     * @returns {boolean} Whether to continue the trampoline.
     */
    step(registers, interpreter) {
        // The procedure resumes directly above the interpreter's frames, so
        // what it calls may move its frames to the heap stack as well. Given
        // back as for a call the interpreter makes; see `continueApplication`.
        const flush = openCompiledSegment(interpreter.unwindsOut);
        // As when the interpreter calls compiled code: whatever the procedure
        // calls back into Scheme -- an interpreted procedure, a continuation --
        // starts from this stack. Without it, invoking a continuation from a
        // resumed frame started from whatever stack was recorded last, one
        // without the winds in force here, and ran their before-thunks again.
        interpreter.pushJsContext(registers[FSTACK]);
        let result;
        try {
            noteResume(this.twin, callSchemeProcedure);
            // The saved locals are shared, never copied: the resumable form
            // reads them into locals of its own and never assigns the frame,
            // so a continuation invoked more than once -- what makes it
            // multi-shot -- finds the frame as it was saved each time.
            result = this.twin(this.pc, this.slots, registers[ANS]);
            while (result instanceof TailCall) {
                result = callWithSchemeValues(result.func, result.args);
            }
        } finally {
            interpreter.popJsContext();
        }
        restoreFlush(flush);

        // Reinstating this frame ran code that captured a continuation of its
        // own. The frame's remaining work went into that capture on the way
        // out, like any other suspension, and this frame has already been
        // popped -- so what is left on the stack below is exactly the rest of
        // the new continuation, and the capture can be finished here.
        if (result === UNWIND) {
            return finishUnwind(registers, interpreter, CAPTURE_HOOKS);
        }

        registers[ANS] = result;
        return false;
    }

    /**
     * What is left of this frame on the stack once an escape is taken, if it
     * is the region the escape is meant for, saved to the heap ("Escapes" in
     * unwind.js): nothing.
     * @param {Object} token - The region's token.
     * @returns {null|undefined} Null if it is the region, undefined if not.
     */
    beneathRegion(token) {
        return this.slots === token && this.twin === escapeTwin ? null : undefined;
    }
}

/**
 * Compiled frames moved to the heap because the JavaScript stack got deep, as
 * one interpreter frame.
 *
 * Moving them one frame each made the interpreter's frame stack as deep as the
 * recursion, and every call from compiled code into an interpreted procedure
 * starts a nested run with a copy of that stack -- so `map`, compiled, given an
 * interpreted procedure and a list of 20,000 elements took a second, and ran
 * out of memory at 100,000. Held here, a move adds at most one frame: one that
 * finds the frames of an earlier move on top of the stack, still waiting,
 * links to them instead.
 *
 * Nothing here is ever changed, only replaced, because a continuation shares
 * the frames of the stack it was taken from and may be resumed more than once.
 */
export class MovedFrames extends Executable {
    /**
     * @param {Array<CompiledFrame>} frames - Outermost first.
     * @param {number} top - The index of the innermost frame not yet resumed.
     * @param {MovedFrames|null} below - The frames of an earlier move, beneath.
     */
    constructor(frames, top, below) {
        super();
        this.frames = frames;
        this.top = top;
        this.below = below;
    }

    /**
     * Resumes the innermost frame, leaving the rest to be resumed after it.
     *
     * The frame is handed back to the interpreter to run, rather than run from
     * here: a resumed frame can be a long-running outer loop, and run from here
     * `earley`'s ran 13% slower.
     *
     * @param {Array} registers - The interpreter registers.
     * @param {Object} interpreter - The interpreter.
     * @returns {boolean} True: the frame is the next thing to run.
     */
    step(registers, interpreter) {
        const rest = this.top > 0 ? new MovedFrames(this.frames, this.top - 1, this.below) : this.below;
        if (rest !== null) registers[FSTACK].push(rest);
        registers[CTL] = this.frames[this.top];
        return true;
    }

    /**
     * What is left of these frames on the stack once an escape is taken, if
     * the region it is meant for is among them, saved to the heap
     * ("Escapes" in unwind.js): those beneath the region's.
     * @param {Object} token - The region's token.
     * @returns {MovedFrames|null|undefined} The frames beneath the region's,
     *   or undefined if it is not among them.
     */
    beneathRegion(token) {
        for (let moved = this; moved !== null; moved = moved.below) {
            for (let i = moved.top; i >= 0; i--) {
                if (moved.frames[i].beneathRegion(token) === null) {
                    return i > 0 ? new MovedFrames(moved.frames, i - 1, moved.below) : moved.below;
                }
            }
        }
        return undefined;
    }
}

/**
 * Links one contiguous sequence of `CompiledFrame`s onto a `MovedFrames` frame,
 * extending an earlier `MovedFrames` on top of the stack if present.
 * @param {Array} fstack - The frame stack.
 * @param {Array<CompiledFrame>} frames - Outermost-first compiled frames.
 * @returns {void}
 */
function pushCompiledRun(fstack, frames) {
    const top = fstack[fstack.length - 1];
    if (top instanceof MovedFrames) {
        fstack[fstack.length - 1] = new MovedFrames(frames, frames.length - 1, top);
    } else {
        fstack.push(new MovedFrames(frames, frames.length - 1, null));
    }
}

/**
 * Puts frames moved to the heap onto the frame stack: contiguous runs of
 * `CompiledFrame`s are packed into `MovedFrames`, while interpreter frames
 * (such as `ExceptionHandlerFrame` or `WindFrame` from unwound nested runs)
 * stay directly on `fstack` so stack searches still see them.
 * @param {Array} fstack - The frame stack.
 * @param {Array<Executable>} frames - The frames, outermost first.
 * @returns {void}
 */
function pushMovedFrames(fstack, frames) {
    if (frames.length === 0) return;
    let start = 0;
    for (let i = 0; i < frames.length; i++) {
        if (!(frames[i] instanceof CompiledFrame)) {
            if (i > start) pushCompiledRun(fstack, frames.slice(start, i));
            fstack.push(frames[i]);
            start = i + 1;
        }
    }
    if (start < frames.length) {
        pushCompiledRun(fstack, start === 0 ? frames : frames.slice(start));
    }
}

/**
 * What `unwind.js` needs from the interpreter in order to finish a capture,
 * in a run (`completeCapture`) or in a driver of its own (`finishUnwind`).
 *
 * It owns the protocol but deliberately not the interpreter's vocabulary, so
 * the dependency points one way: the interpreter knows about compiled code only
 * through that module, and that module knows nothing about the compiler.
 */
const CAPTURE_HOOKS = {
    frameFor: (twin, pc, slots) => new CompiledFrame(twin, pc, slots),
    makeContinuation: (stack, interp) => createContinuation(stack, interp),
    // The receiver is an expression when `call/cc` was reached in interpreted
    // code, and a procedure value when compiled code called it directly, where
    // there is no expression left to evaluate.
    applyReceiver: (receiver, continuation) => new TailAppNode(
        receiver instanceof Executable ? receiver : new LiteralNode(receiver),
        [new LiteralNode(continuation)]),
    applyCall: (procedure, args) => new TailAppNode(
        new LiteralNode(procedure), args.map((arg) => new LiteralNode(arg))),
    pushMoved: pushMovedFrames,
    call: callWithSchemeValues,
    callScheme: callSchemeProcedure,
    takeTailCall: (result, registers) => takeTailCall(result, registers),
    nativeContinuation: createNativeContinuation,
    isTailCall: (x) => x instanceof TailCall,
    raisedValue,
    // A run's stack is its parent's, then the sentinel it started on, then its
    // own frames; the parent's are there already, where the unwind ends.
    segmentOf: (fstack) => {
        let start = fstack.length;
        while (start > 0 && fstack[start - 1].isSentinel !== true) start--;
        return fstack.slice(start);
    }
};

// =============================================================================
// Frame Registration
// =============================================================================

registerFrames({
    LetFrame,
    LetRecFrame,
    IfFrame,
    SetFrame,
    DefineFrame,
    AppFrame,
    BeginFrame,
    DynamicWindSetupFrame,
    WindFrame,
    RestoreValueFrame,
    CallWithValuesFrame,
    ExceptionHandlerFrame,
    RaiseNonContinuableResumeFrame,
    continueApplication,
    branchInPlace
});
