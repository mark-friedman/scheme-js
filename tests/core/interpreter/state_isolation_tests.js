import { assert } from '../../harness/helpers.js';
import { InterpreterContext } from '../../../src/core/interpreter/context.js';

/**
 * State Isolation Tests
 *
 * Verifies that an interpreter context's `reset()` returns its state --
 * counters, registries, caches -- to what a new context has, as isolating a
 * test calls for.
 *
 * Each test resets a context of its own, never the process's
 * `globalContext`: the process's libraries -- the library system's seed's,
 * and every shipped library restored from its table, which the program's
 * registry and the compiler's share -- are made once, and their scopes and
 * keywords live in the global context's tables, so resetting it in the middle
 * of the suite would leave every library loaded so far unable to expand its
 * own macros.
 */
export function runStateIsolationTests(logger) {
    logger.title('State Isolation Tests');

    try {
        // Test 1: Scope Counter Reset
        const context = new InterpreterContext();
        const s1 = context.freshScope();
        const s2 = context.freshScope();
        assert(logger, 'Scopes increment', s2 > s1, true);

        context.reset();
        const s3 = context.freshScope();
        assert(logger, 'Scope counter reset', s3, s1);

        // Test 2: Syntax Cache Clearing
        context.reset();
        const scopes1 = [context.freshScope()];
        const key1 = context.getSyntaxKey('foo', new Set(scopes1));
        // Manually add to cache to test clearing
        context.syntaxInternCache.set(key1, { name: 'foo', scopes: scopes1 });
        assert(logger, 'Syntax cache has entry', context.syntaxInternCache.has(key1), true);

        context.reset();
        assert(logger, 'Syntax cache cleared', context.syntaxInternCache.size, 0);

        // Test 3: Macro Registry Clearing
        context.reset();
        context.macroRegistry.define('my-macro', () => { });
        assert(logger, 'Macro defined', context.macroRegistry.isMacro('my-macro'), true);

        context.reset();
        assert(logger, 'Macro registry cleared', context.macroRegistry.isMacro('my-macro'), false);

        // Test 4: Unique ID Counter Reset
        context.reset();
        const id1 = context.freshUniqueId();
        const id2 = context.freshUniqueId();
        assert(logger, 'IDs increment', id2 > id1, true);

        context.reset();
        const id3 = context.freshUniqueId();
        assert(logger, 'Unique ID counter reset', id3, 0);

        // Test 5: a reset leaves no library's scope
        context.reset();
        assert(logger, 'No library scope after a reset', context.libraryScopeEnvMap.size, 0);

    } catch (e) {
        logger.fail(`State isolation test failed: ${e.message}`);
        console.error(e);
    }
}
