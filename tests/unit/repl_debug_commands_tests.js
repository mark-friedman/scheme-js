/**
 * @fileoverview Unit tests for ReplDebugCommands.
 */

import { createTestLogger, assert, loadSpecialForms } from '../harness/helpers.js';
import { createInterpreter } from '../../src/core/interpreter/index.js';
import { SchemeDebugRuntime } from '../../src/debug/scheme_debug_runtime.js';
import { ReplDebugBackend } from '../../src/debug/repl_debug_backend.js';
import { ReplDebugCommands } from '../../src/debug/repl_debug_commands.js';
import { Symbol } from '../../src/core/interpreter/symbol.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { programEnvironment } from '../../src/core/interpreter/library_loader.js';
import { globalContext } from '../../src/core/interpreter/context.js';
import { tryCompileClosure } from '../../src/compiler/index.js';
import { runCompiled } from '../../src/core/interpreter/values.js';
import { writeString } from '../../src/core/primitives/io/printer.js';

export async function runReplDebugCommandsTests(interpreter, logger) {
    logger.title('ReplDebugCommands Tests');

    const runtime = new SchemeDebugRuntime();
    const backend = new ReplDebugBackend(() => { });
    const commands = new ReplDebugCommands(interpreter, runtime, backend);
    runtime.setBackend(backend);
    interpreter.setDebugRuntime(runtime);

    // Test: isDebugCommand
    {
        assert(logger, 'identifies debug command with colon',
            commands.isDebugCommand(':break 10'), true);
        assert(logger, 'identifies non-debug command',
            commands.isDebugCommand('(define x 10)'), false);
    }

    // Test: handleDebug
    {
        runtime.disable();
        assert(logger, 'debug toggle on',
            await commands.execute(':debug on'), ';; Debugging enabled');
        assert(logger, 'runtime is enabled',
            runtime.enabled, true);

        assert(logger, 'debug status check',
            await commands.execute(':debug'), ';; Debugging is ON');

        // A run that is not being debugged holds a browser's page until it
        // ends, which turning debugging off there warns of.
        const browser = !(typeof process !== 'undefined' && process.versions?.node);
        assert(logger, 'debug toggle off',
            await commands.execute(':debug off'),
            browser ? ';; Debugging disabled\n;; WARNING: Fast Mode enabled. UI will freeze during long computations.' : ';; Debugging disabled');

        assert(logger, 'runtime is disabled',
            runtime.enabled, false);
    }

    // Test: Breakpoints
    {
        runtime.enable();
        const output = await commands.execute(':break test.scm 10');
        assert(logger, 'set breakpoint output',
            output.includes('Breakpoint bp-1 set at test.scm:10'), true);

        const list = await commands.execute(':breakpoints');
        assert(logger, 'list breakpoints',
            list.includes('bp-1: test.scm:10'), true);

        const remove = await commands.execute(':unbreak bp-1');
        assert(logger, 'remove breakpoint',
            remove, ';; Breakpoint bp-1 removed');

        assert(logger, 'list empty breakpoints',
            await commands.execute(':breakpoints'), ';; No breakpoints set');
    }

    // Test: Locals and Eval in Scope (Simulation)
    {
        // Mock a stack frame
        const mockEnv = interpreter.globalEnv.extend();
        mockEnv.define('debug-var', 42n);

        runtime.enterFrame({
            name: 'test-proc',
            source: { filename: 'test.scm', line: 20 },
            env: mockEnv
        });
        runtime.pause(null, null, 'test');

        const locals = await commands.execute(':locals');
        assert(logger, 'show locals contains variable',
            locals.includes('debug-var = 42'), true);

        const checkVar = await commands.execute(':eval debug-var');
        assert(logger, 'eval variable direct',
            checkVar, ';; result: 42');

        const evalResult = await commands.execute(':eval (+ debug-var #e8)');
        assert(logger, 'eval in scope',
            evalResult, ';; result: 50');

        const evalError = await commands.execute(':eval (undefined-var)');
        assert(logger, 'eval error handling',
            evalError.includes('Error during eval'), true);

        // Both REPLs give the debugger every line typed while paused, and one
        // that is not a command is evaluated in the selected frame.
        assert(logger, 'a line that is not a command, while paused, is evaluated in scope',
            await commands.execute('(+ debug-var #e8)'), ';; result: 50');
        assert(logger, 'a variable alone, while paused',
            await commands.execute('debug-var'), ';; result: 42');

        runtime.exitFrame();
        runtime.resume();

        assert(logger, 'a line that is not a command, while running, is not evaluated',
            await commands.execute('debug-var'), ';; Not paused');
    }

    // Test: a closed program is open while it is debugged. A program that
    // begins with import declarations may not assign what it imports -- the
    // expander refuses it -- but an expression typed in one of its paused
    // frames may.
    {
        // Imported from libraries that need no resolver: the special forms,
        // from the bundle, and the built-in primitives.
        loadSpecialForms(interpreter, interpreter.globalEnv);
        const { env: programEnv } = programEnvironment(
            parse('(import (scheme-js special-forms) (only (scheme primitives) car cdr list)) 0'),
            analyze, interpreter, interpreter.globalEnv);
        globalContext.pushDefiningScope(programEnv.libraryScope);
        try {
            let refused = null;
            try {
                analyze(parse('(set! car cdr)')[0], programEnv);
            } catch (e) {
                refused = e.message;
            }
            assert(logger, 'the program itself may not assign an import',
                /cannot assign car: it is imported/.test(refused ?? ''), true);

            runtime.enterFrame({ name: 'closed-proc', source: { filename: 'closed.scm', line: 2 },
                env: programEnv.extend('local-var', 1) });
            runtime.pause(null, null, 'test');
            assert(logger, 'but an expression typed in its paused frame may',
                await commands.execute(':eval (begin (set! car cdr) (car (list 1 2)))'), ';; result: (2)');
            runtime.exitFrame();
            runtime.resume();
            commands.resetSelection();
        } finally {
            globalContext.popDefiningScope();
        }
    }

    // Test: code compiled taking a closed program's import for its primitive
    // falls back to interpreted closures when an expression typed in a paused
    // frame assigns the import, and sees the assignment.
    {
        const { env: programEnv } = programEnvironment(
            parse('(import (scheme-js special-forms) (only (scheme primitives) car cdr list)) 0'),
            analyze, interpreter, interpreter.globalEnv);
        globalContext.pushDefiningScope(programEnv.libraryScope);
        try {
            interpreter.run(analyze(parse('(define (first l) (car l))')[0], programEnv), programEnv);
            const closure = programEnv.lookup('first');
            const outcome = tryCompileClosure(closure, 'first');
            runCompiled(closure, outcome.procedure);
            const call = () => writeString(interpreter.run(analyze(parse('(first (list 1 2))')[0], programEnv),
                programEnv, [], undefined, { jsAutoConvert: 'raw' }));
            assert(logger, 'setup: the procedure is compiled, and answers', [outcome.compiled, call()], [true, '1']);

            runtime.enterFrame({ name: 'closed-proc', source: { filename: 'closed.scm', line: 2 },
                env: programEnv.extend('local-var', 1) });
            runtime.pause(null, null, 'test');
            assert(logger, 'an import the compiled code took for its primitive, assigned in a paused frame',
                await commands.execute(':eval (begin (set! car cdr) (first (list 1 2)))'), ';; result: (2)');
            runtime.exitFrame();
            runtime.resume();
            commands.resetSelection();
            assert(logger, 'and the compiled code goes on seeing it', call(), '(2)');
        } finally {
            globalContext.popDefiningScope();
        }
    }

    // Test: Stack Navigation
    {
        runtime.enterFrame({ name: 'frame-0', env: interpreter.globalEnv });
        runtime.enterFrame({ name: 'frame-1', env: interpreter.globalEnv });
        runtime.pause(null, null, 'test');

        // The backtrace marks the selected frame.
        const selected = async () => (await commands.execute(':bt')).match(/=> #(\d+)/)[1];
        assert(logger, 'initial frame is newest', await selected(), '1');

        await commands.execute(':up');
        assert(logger, 'frame up', await selected(), '0');

        await commands.execute(':up'); // stay at oldest
        assert(logger, 'frame up at boundary', await selected(), '0');

        await commands.execute(':down');
        assert(logger, 'frame down', await selected(), '1');

        runtime.exitFrame();
        runtime.exitFrame();
        runtime.resume();
        commands.resetSelection();
    }

    interpreter.setDebugRuntime(null);
}

export default runReplDebugCommandsTests;
