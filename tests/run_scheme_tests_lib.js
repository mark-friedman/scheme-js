import { run, settled } from './harness/helpers.js';
import { loadLibrary, applyImports, setFileResolver, registerBuiltinLibrary, createPrimitiveExports } from '../src/core/interpreter/library_loader.js';
import { analyze } from '../src/core/interpreter/expand.js';
import { parse } from '../src/core/interpreter/reader.js';
import { writeString } from '../src/core/primitives/io/printer.js';
import { SCHEME_PRIMITIVE } from '../src/core/interpreter/values.js';

export async function runSchemeTests(interpreter, logger, testFiles, fileLoader) {
    logger.title('Running Scheme Tests...');

    // Re-register (scheme primitives) in case previous tests cleared the registry
    const primitiveExports = createPrimitiveExports(interpreter.globalEnv);
    registerBuiltinLibrary(['scheme', 'primitives'], primitiveExports, interpreter.globalEnv);

    // Set up the file resolver for the library loader
    // Handles both library names and include file paths
    setFileResolver(async (pathParts) => {
        // pathParts is an array like:
        // - ['scheme', 'base'] for library imports -> base.sld
        // - ['scheme', 'macros.scm'] for include directives -> macros.scm
        // - ['scheme-js', 'promise'] for extension libraries
        const fileName = pathParts[pathParts.length - 1];

        // Try to find the library in multiple locations
        const searchPaths = [];

        // The build's own libraries, in scripts/lib/, are tested here too.
        if (fileName.endsWith('.scm') || fileName.endsWith('.sld')) {
            // Include directive - fileName already has extension
            searchPaths.push(`src/core/scheme/${fileName}`);
            searchPaths.push(`src/extras/scheme/${fileName}`);
            searchPaths.push(`scripts/lib/${fileName}`);
        } else {
            // Library import - add .sld extension
            // Check standard library first, then extras
            searchPaths.push(`src/core/scheme/${fileName}.sld`);
            searchPaths.push(`src/extras/scheme/${fileName}.sld`);
            searchPaths.push(`scripts/lib/${fileName}.sld`);
        }

        // Try each path until one succeeds
        for (const libPath of searchPaths) {
            try {
                const content = await fileLoader(libPath);
                return content;
            } catch (e) {
                // Continue to next path
            }
        }

        throw new Error(`Library not found: ${pathParts.join('/')}`);
    });

    // 1. Bootstrap standard libraries
    const baseExports = await loadLibrary(['scheme', 'base'], analyze, interpreter, interpreter.globalEnv);
    const replExports = await loadLibrary(['scheme', 'repl'], analyze, interpreter, interpreter.globalEnv);
    const caseLambdaExports = await loadLibrary(['scheme', 'case-lambda'], analyze, interpreter, interpreter.globalEnv);
    const lazyExports = await loadLibrary(['scheme', 'lazy'], analyze, interpreter, interpreter.globalEnv);
    const evalExports = await loadLibrary(['scheme', 'eval'], analyze, interpreter, interpreter.globalEnv);
    // Extension libraries
    const promiseExports = await loadLibrary(['scheme-js', 'promise'], analyze, interpreter, interpreter.globalEnv);
    const jsConversionExports = await loadLibrary(['scheme-js', 'js-conversion'], analyze, interpreter, interpreter.globalEnv);
    const interopExports = await loadLibrary(['scheme-js', 'interop'], analyze, interpreter, interpreter.globalEnv);
    const defineMacroExports = await loadLibrary(['scheme-js', 'define-macro'], analyze, interpreter, interpreter.globalEnv);
    // Loaded but not imported: test files import these themselves. An import in
    // a test file runs synchronously, and this resolver is asynchronous, so a
    // library a test imports has to be loaded before the file runs.
    await loadLibrary(['srfi', '128'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '125'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '1'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '2'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '26'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '133'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '152'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '151'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['srfi', '241'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'library-system'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'debugger'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'devtools'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'reader'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'winds'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'handlers'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'expander'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'table-writer'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'inexact'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'file'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'read'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'write'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'char'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'complex'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'cxr'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'load'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme', 'r5rs'], analyze, interpreter, interpreter.globalEnv);
    await loadLibrary(['scheme-js', 'procedural-macros'], analyze, interpreter, interpreter.globalEnv);
    applyImports(interpreter.globalEnv, baseExports, { libraryName: ['scheme', 'base'] });
    applyImports(interpreter.globalEnv, replExports, { libraryName: ['scheme', 'repl'] });
    applyImports(interpreter.globalEnv, caseLambdaExports, { libraryName: ['scheme', 'case-lambda'] });
    applyImports(interpreter.globalEnv, lazyExports, { libraryName: ['scheme', 'lazy'] });
    applyImports(interpreter.globalEnv, evalExports, { libraryName: ['scheme', 'eval'] });
    applyImports(interpreter.globalEnv, promiseExports, { libraryName: ['scheme-js', 'promise'] });
    applyImports(interpreter.globalEnv, jsConversionExports, { libraryName: ['scheme-js', 'js-conversion'] });
    applyImports(interpreter.globalEnv, interopExports, { libraryName: ['scheme-js', 'interop'] });
    applyImports(interpreter.globalEnv, defineMacroExports, { libraryName: ['scheme-js', 'define-macro'] });

    // Note: time and process-context primitives are loaded via primitives/index.js

    // Reload macros because hygiene_tests.js clears globalMacroRegistry
    // which destroys macros like 'and', 'let', 'letrec', 'cond'
    // Note: (scheme base) already loads these, but hygiene tests might clear them later.
    // For now, let's rely on the bootstrap.

    // And control macros: 'when', 'unless', 'or', etc. are now in (scheme base) via (scheme control)

    // Inject native reporter. It writes the values as Scheme does, so it takes
    // them as Scheme values: converted for JavaScript, an exact integer beyond
    // 2^53 could not be passed at all.
    // A test's name is a string, or the expression it tests, written as
    // Scheme writes it -- which terminates if a literal in it is circular.
    const nameOf = (name) => (typeof name === 'string' ? name : writeString(name));
    const reportTestResult = (name, passed, expected, actual) => {
        const expectedStr = writeString(expected);
        const actualStr = writeString(actual);
        if (passed) {
            logger.pass(`${nameOf(name)} (Expected: ${expectedStr}, Got: ${actualStr})`);
        } else {
            logger.fail(`${nameOf(name)} (Expected: ${expectedStr}, Got: ${actualStr})`);
        }
    };
    reportTestResult[SCHEME_PRIMITIVE] = true;
    interpreter.globalEnv.bindings.set('native-report-test-result', reportTestResult);

    interpreter.globalEnv.bindings.set('native-log-title', (title) => {
        logger.title(title);
    });

    interpreter.globalEnv.bindings.set('native-report-test-skip', (name, reason) => {
        logger.skip(`${nameOf(name)} (Reason: ${reason})`);
    });

    // 2. Load test.scm (Harness)
    const testLibCode = await fileLoader('tests/core/scheme/test.scm');
    run(interpreter, testLibCode);

    let allPassed = true;

    // 3. Run each test file
    for (const file of testFiles) {
        console.log(`Running Scheme test: ${file}`);

        // Use the loader to read the file content
        const code = await fileLoader(file); // Changed: pass file directly to loader, loader handles relativity

        // Run the test file a top-level form at a time, as a program is run:
        // a library the file defines is loaded, and the macros it exports
        // known, before the forms after it are analyzed.
        for (const form of parse(code)) interpreter.run(analyze(form, interpreter.globalEnv));

        // A `test-async` test is reported when its promise settles.
        const unsettled = await settled(run(interpreter, '(pending-tests-settled)'));
        if (unsettled) logger.fail(`${file}: ${unsettled}`);

        const result = run(interpreter, '(test-report)');
        if (result !== true) {
            allPassed = false;
            logger.fail(`${file} FAILED`);
        } else {
            logger.pass(`${file} PASSED`);
        }

        // Reset counters for next file
        run(interpreter, '(set! *test-failures* 0)');
        run(interpreter, '(set! *test-passes* 0)');
    }

    if (!allPassed) {
        throw new Error("Some Scheme tests failed");
    }
}
