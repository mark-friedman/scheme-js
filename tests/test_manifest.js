/**
 * Test Manifest - Single source of truth for all test suites.
 *
 * Paths are relative to the `tests/` directory.
 * Each runner adds its environment-specific prefix:
 * - Node.js (run_all.js): "./"
 * - Browser (core/interpreter/tests.js): "../"
 */

// Unit Tests (in tests/core/interpreter/ and tests/unit/)
export const unitTests = [
    { path: 'core/interpreter/data_tests.js', fn: 'runDataTests', needsInterpreter: false },
    { path: 'core/interpreter/primitives_tests.js', fn: 'runPrimitiveTests', needsInterpreter: false },
    { path: 'core/interpreter/unit_tests.js', fn: 'runUnitTests', needsInterpreter: true },
    { path: 'core/interpreter/winders_tests.js', fn: 'runWindersTests', needsInterpreter: true },
    { path: 'core/interpreter/reader_tests.js', fn: 'runReaderTests', needsInterpreter: false },
    { path: 'core/interpreter/error_tests.js', fn: 'runErrorTests', needsInterpreter: false },
    { path: 'core/interpreter/syntax_object_tests.js', fn: 'runSyntaxObjectTests', needsInterpreter: false },
    { path: 'core/interpreter/assembler_tests.js', fn: 'runAssemblerTests', needsInterpreter: false },
    { path: 'core/interpreter/state_isolation_tests.js', fn: 'runStateIsolationTests', needsInterpreter: false },
    // IO Unit Tests
    { path: 'core/primitives/io/string_port_tests.js', fn: 'runStringPortTests', needsInterpreter: false },
    { path: 'core/primitives/io/bytevector_port_tests.js', fn: 'runBytevectorPortTests', needsInterpreter: false },
    { path: 'core/primitives/io/file_port_tests.js', fn: 'runFilePortTests', needsInterpreter: false, nodeOnly: true },
    { path: 'core/primitives/io/stdin_port_tests.js', fn: 'runStandardInputPortTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'core/primitives/io/stdout_port_tests.js', fn: 'runStandardOutputPortTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'core/primitives/io/console_port_tests.js', fn: 'runConsolePortTests', needsInterpreter: false },
    { path: 'core/primitives/io/printer_tests.js', fn: 'runPrinterTests', needsInterpreter: false },
    // Reader Unit Tests
    { path: 'core/interpreter/reader/number_parser_tests.js', fn: 'runNumberParserTests', needsInterpreter: false },
    { path: 'core/interpreter/reader/source_location_tests.js', fn: 'runSourceLocationTests', needsInterpreter: false },
    // The browser REPL's questions about its input
    { path: 'core/interpreter/expression_utils_tests.js', fn: 'runExpressionUtilsTests', needsInterpreter: false },
    // Debug Unit Tests
    { path: 'unit/repl_debug_commands_tests.js', fn: 'runReplDebugCommandsTests', needsInterpreter: true },
    { path: 'unit/repl_parens_tests.js', fn: 'runReplParensTests', needsInterpreter: false },
    // Benchmark harness arithmetic
    { path: 'unit/r7rs_compare_tests.js', fn: 'runR7rsCompareTests', needsInterpreter: false },
    { path: 'unit/fast_harness_logic_tests.js', fn: 'runFastHarnessLogicTests', needsInterpreter: false },
    { path: 'unit/new_benchmarks_tests.js', fn: 'runNewBenchmarksTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'unit/r7rs_protocol_tests.js', fn: 'runR7rsProtocolTests', needsInterpreter: false, nodeOnly: true },
    { path: 'unit/r7rs_shell_columns_tests.js', fn: 'runR7rsShellColumnsTests', needsInterpreter: false, nodeOnly: true },
    { path: 'unit/r7rs_browser_columns_tests.js', fn: 'runR7rsBrowserColumnsTests', needsInterpreter: false, nodeOnly: true },
    { path: 'unit/sjscompiler_tests.js', fn: 'runSjscompilerTests', needsInterpreter: false, nodeOnly: true },
    { path: 'unit/summarize_profile_tests.js', fn: 'runSummarizeProfileTests', needsInterpreter: false, nodeOnly: true },
    { path: 'unit/record_code_tests.js', fn: 'runRecordCodeTests', needsInterpreter: false },
    { path: 'unit/page_libraries_tests.js', fn: 'runPageLibrariesTests', needsInterpreter: false },
    { path: 'unit/stack_budget_tests.js', fn: 'runStackBudgetTests', needsInterpreter: false },
    { path: 'unit/string_class_tests.js', fn: 'runStringClassTests', needsInterpreter: false },
];

// Functional Tests (all need interpreter)
export const functionalTests = [
    { path: 'functional/core_tests.js', fn: 'runCoreTests', async: false },
    { path: 'extras/primitives/interop_tests.js', fn: 'runInteropTests', async: false },
    { path: 'functional/interop_conversion_tests.js', fn: 'runInteropConversionTests', async: false },
    { path: 'functional/js_global_tests.js', fn: 'runJsGlobalTests', async: false },
    { path: 'functional/quasiquote_tests.js', fn: 'runQuasiquoteTests', async: false },
    { path: 'functional/quote_tests.js', fn: 'runQuoteTests', async: false },
    { path: 'functional/macro_tests.js', fn: 'runMacroTests', async: true },
    { path: 'functional/syntax_rules_tests.js', fn: 'runSyntaxRulesTests', async: true },
    { path: 'functional/hygiene_tests.js', fn: 'runHygieneTests', async: true },
    { path: 'functional/define_tests.js', fn: 'runDefineTests', async: false },
    { path: 'functional/eval_apply_tests.js', fn: 'runEvalApplyTests', async: true },
    { path: 'functional/record_interop_tests.js', fn: 'runRecordInteropTests', async: true, needsLoader: true },
    { path: 'functional/multiple_values_tests.js', fn: 'runMultipleValuesTests', async: false },
    { path: 'functional/exception_interop_tests.js', fn: 'runExceptionInteropTests', async: true },
    { path: 'functional/js_exception_tests.js', fn: 'runJsExceptionTests', async: true },
    { path: 'functional/char_tests.js', fn: 'runCharTests', async: false },
    { path: 'functional/string_tests.js', fn: 'runStringTests', async: false },
    { path: 'functional/vector_tests.js', fn: 'runVectorExpansionTests', async: false },
    { path: 'functional/io_tests.js', fn: 'runIOTests', async: true },
    { path: 'functional/cli_stdin_tests.js', fn: 'runCliStdinTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/cli_stdout_tests.js', fn: 'runCliStdoutTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/cli_repl_input_tests.js', fn: 'runCliReplInputTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/cli_repl_debug_tests.js', fn: 'runCliReplDebugTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/cli_debug_system_tests.js', fn: 'runCliDebugSystemTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/cli_program_tests.js', fn: 'runCliProgramTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/cli_build_tests.js', fn: 'runCliBuildTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/scope_marking_tests.js', fn: 'runScopeMarkingTests', async: true },
    { path: 'functional/class_interop_tests.js', fn: 'runClassInteropTests', async: false },
    { path: 'functional/debug_hooks_tests.js', fn: 'runDebugHooksTests', async: true },
    { path: 'functional/tail_position_tests.js', fn: 'runTailPositionTests', async: true },
    { path: 'functional/instrumentation_tests.js', fn: 'runInstrumentationTests', async: true },
    { path: 'functional/compiler_tests.js', fn: 'runCompilerTests', async: true },
    { path: 'debug/compiled_breakpoint_tests.js', fn: 'runCompiledBreakpointTests', async: true, needsInterpreter: false },
    { path: 'debug/macro_breakpoint_tests.js', fn: 'runMacroBreakpointTests', async: true, needsInterpreter: false },
    { path: 'debug/macro_stepping_tests.js', fn: 'runMacroSteppingTests', async: true, needsInterpreter: false },
    { path: 'debug/abort_tests.js', fn: 'runAbortTests', async: true, needsInterpreter: false },
    { path: 'debug/pause_tests.js', fn: 'runPauseTests', async: true, needsInterpreter: false },
    { path: 'functional/library_compilation_tests.js', fn: 'runLibraryCompilationTests', async: true, needsInterpreter: false },
    { path: 'functional/prebuilt_library_tests.js', fn: 'runPrebuiltLibraryTests', async: true, needsInterpreter: false },
    { path: 'functional/library_release_tests.js', fn: 'runLibraryReleaseTests', async: true, needsInterpreter: false },
    { path: 'functional/shared_libraries_tests.js', fn: 'runSharedLibrariesTests', async: true, needsInterpreter: false },
    { path: 'functional/global_cell_tests.js', fn: 'runGlobalCellTests', async: true, needsInterpreter: false },
    { path: 'functional/loop_compilation_tests.js', fn: 'runLoopCompilationTests', async: true, needsInterpreter: false },
    { path: 'functional/direct_tail_call_tests.js', fn: 'runDirectTailCallTests', async: true, needsInterpreter: false },
    { path: 'functional/compiled_stack_tests.js', fn: 'runCompiledStackTests', async: true, needsInterpreter: false },
    { path: 'functional/deep_recursion_tests.js', fn: 'runDeepRecursionTests', async: true, needsInterpreter: false },
    { path: 'functional/compiled_error_tests.js', fn: 'runCompiledErrorTests', async: true, needsInterpreter: false },
    { path: 'functional/scheme_call_tests.js', fn: 'runSchemeCallTests', async: true, needsInterpreter: false },
    { path: 'functional/compiled_closure_tests.js', fn: 'runCompiledClosureTests', async: true, needsInterpreter: false },
    { path: 'functional/nested_procedure_tests.js', fn: 'runNestedProcedureTests', async: true, needsInterpreter: false },
    { path: 'functional/javascript_boundary_tests.js', fn: 'runJavaScriptBoundaryTests', async: true, needsInterpreter: false },
    { path: 'functional/tiering_tests.js', fn: 'runTieringTests', async: true, needsInterpreter: false },
    { path: 'functional/string_interop_tests.js', fn: 'runStringInteropTests', needsInterpreter: false },
    { path: 'functional/capture_policy_tests.js', fn: 'runCapturePolicyTests', async: true, needsInterpreter: false },
    { path: 'functional/native_unwind_tests.js', fn: 'runNativeUnwindTests', async: true, needsInterpreter: false },
    { path: 'functional/escape_region_tests.js', fn: 'runEscapeRegionTests', async: true, needsInterpreter: false },
    { path: 'functional/raw_entry_tests.js', fn: 'runRawEntryTests', async: true, needsInterpreter: false },
    { path: 'functional/runtime_separation_tests.js', fn: 'runRuntimeSeparationTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/ahead_program_tests.js', fn: 'runAheadProgramTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/small_stack_tests.js', fn: 'runSmallStackTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'devtools/stepping_tests.js', fn: 'runDevToolsSteppingTests', async: true, needsInterpreter: false, nodeOnly: true },
    { path: 'functional/primitive_binding_tests.js', fn: 'runPrimitiveBindingTests', async: true, needsInterpreter: false },
    { path: 'debug/async_trampoline_tests.js', fn: 'runAsyncTrampolineTests', async: true },
    { path: 'debug/async_interop_tests.js', fn: 'runAsyncInteropTests', async: true },
    { path: 'debug/async_mode_functional_tests.js', fn: 'runAsyncModeFunctionalTests', async: true },
    { path: 'functional/exception_debugging_tests.js', fn: 'runExceptionDebuggingTests', async: true },
    // The browser REPL's page, typed at: it needs a DOM
    { path: 'functional/web_repl_debug_tests.js', fn: 'runWebReplDebugTests', async: true, needsInterpreter: false, browserOnly: true },
];

// Integration Tests
export const integrationTests = [
    { path: 'integration/library_loader_tests.js', fn: 'runLibraryLoaderTests', async: true, needsInterpreter: false },
    { path: 'integration/program_tests.js', fn: 'runProgramTests', async: true, needsInterpreter: false },
    { path: 'integration/seed_bootstrap_tests.js', fn: 'runSeedBootstrapTests', needsInterpreter: false },
    { path: 'integration/multi_interpreter_tests.js', fn: 'runMultiInterpreterTests', async: true, needsInterpreter: true },
    { path: 'test_bundle.js', fn: 'runBundleTests', async: true, needsInterpreter: false },
    { path: 'functional/callable_closures_tests.js', fn: 'runCallableClosuresTests', async: true },
    { path: 'integration/cond_expand_library_tests.js', fn: 'runLibraryLoaderTests', async: true, needsInterpreter: true },
    // The interop suites above that the tier compiles code from, again with it attached.
    { path: 'functional/tiered_interop_tests.js', fn: 'runTieredInteropTests', async: true, needsInterpreter: false },
];

// Whole-program tests: real Scheme programs run end to end under both tiers,
// checked against expected results that came from another implementation.
//
// Separate from the functional tests because these are not assertions about a
// feature -- they are forty-one programs nobody here wrote, each asserting its
// own answer. They run in child processes and read their inputs from disk, so
// they are Node-only.
export const programTests = [
    { path: 'programs/program_correctness_tests.js', fn: 'runProgramCorrectnessTests', async: true, needsInterpreter: false, nodeOnly: true },
    // The R7RS conformance suites, with the standard library interpreted and
    // with it compiled as the browser installs it.
    { path: 'core/scheme/compliance/compliance_tests.js', fn: 'runComplianceTests', async: true, needsInterpreter: false, needsLoader: true },
    // Generated programs, run in both tiers and compared.
    { path: 'fuzz/differential_fuzz_tests.js', fn: 'runDifferentialFuzzTests', async: true, needsInterpreter: false, needsLoader: true },
];

// Scheme tests run twice, with the program's own code interpreted and with it
// compiled by the tier, each in an environment set up as a page's is (paths
// relative to project root, used by file loader)
export const tieredSchemeTestFiles = [
    'tests/tiers/js_caller_tests.scm',
    'tests/tiers/tier_compiles_tests.scm',
    'tests/tiers/js_callee_tests.scm',
    'tests/tiers/js_opaque_tests.scm',
    'tests/tiers/case_integer_tests.scm',
    'tests/tiers/variadic_arithmetic_tests.scm',
    'tests/tiers/vector_ref_tests.scm',
    'tests/tiers/vector_set_tests.scm',
    'tests/tiers/global_set_tests.scm',
    'tests/tiers/current_port_tests.scm',
    'tests/tiers/arity_tests.scm',
    'tests/tiers/library_values_tests.scm',
    'tests/tiers/double_loop_tests.scm',
    'tests/tiers/double_procedure_tests.scm',
    'tests/tiers/raw_entry_tests.scm',
    'tests/tiers/small_loop_tests.scm',
    'tests/tiers/complex_loop_tests.scm',
    'tests/tiers/vector_write_loop_tests.scm',
    'tests/tiers/inexact_constant_tests.scm',
    'tests/tiers/complex_arithmetic_tests.scm',
    'tests/tiers/continuation_tests.scm',
    'tests/tiers/escape_tests.scm',
    'tests/tiers/control_values_tests.scm',
    'tests/tiers/exact_division_tests.scm',
    'tests/tiers/exact_integer_tests.scm',
    'tests/tiers/numeric_predicate_tests.scm',
    'tests/tiers/small_integer_arithmetic_tests.scm',
    'tests/tiers/local_names_tests.scm',
    'tests/tiers/character_tests.scm',
    'tests/tiers/record_tests.scm',
    'tests/tiers/rest_list_tests.scm',
    'tests/tiers/placed_loop_tests.scm',
    'tests/tiers/list_building_tests.scm',
    'tests/tiers/late_twin_tests.scm',
    'tests/tiers/nested_procedure_tests.scm',
    'tests/tiers/phase2_inlines_tests.scm',
    'tests/tiers/bitwise_inline_tests.scm',
    'tests/tiers/phase2_text_ports_tests.scm',
    'tests/tiers/case_switch_tests.scm',
    'tests/tiers/interop_inline_tests.scm',
    'tests/tiers/callback_arity_tests.scm',
    'tests/tiers/class_method_tests.scm',
    'tests/tiers/class_super_tests.scm',
    'tests/tiers/async_lambda_tests.scm',
    'tests/tiers/apply_non_procedure_tests.scm',
    'tests/tiers/call_with_values_check_tests.scm',
    'tests/tiers/internal_definition_tests.scm',
    'tests/tiers/multiple_values_tests.scm',
    'tests/tiers/apply_list_tests.scm',
    'tests/tiers/match_clause_chain_tests.scm',
    'tests/tiers/quasiquote_sharing_tests.scm',
    'tests/tiers/literal_comparison_tests.scm',
    'tests/tiers/local_frame_tests.scm',
];

// Scheme tests of the compiler's own Scheme, run in the environment the
// compiler runs in (paths relative to project root, used by file loader)
export const compilerSchemeTestFiles = [
    'tests/compiler/liveness_tests.scm',
    'tests/compiler/emit_tests.scm',
    'tests/compiler/loop_tests.scm',
    'tests/compiler/driver_tests.scm',
    'tests/compiler/sourcemap_tests.scm',
    'tests/compiler/scopes_tests.scm',
    'tests/compiler/lowering_walk_tests.scm',
    'tests/compiler/fixing_letrec_tests.scm',
    'tests/compiler/values_lowering_tests.scm',
    'tests/compiler/cp0_tests.scm',
    'tests/compiler/escape_tests.scm',
];

// Scheme Test Files (paths relative to project root, used by file loader)
export const schemeTestFiles = [
    'tests/test_script.scm',
    'tests/core/scheme/primitive_tests.scm',
    'tests/core/scheme/test_harness_tests.scm',
    'tests/core/scheme/boot_tests.scm',
    'tests/core/scheme/record_tests.scm',
    'tests/core/scheme/definition_shadowing_tests.scm',
    'tests/core/scheme/closed_world_tests.scm',
    'tests/core/scheme/r7rs_remaining_tests.scm',
    'tests/core/scheme/tco_tests.scm',
    'tests/core/scheme/dynamic_wind_tests.scm',
    'tests/core/scheme/dynamic_wind_interop_tests.scm',
    'tests/core/scheme/control_tests.scm',
    'tests/core/scheme/exception_tests.scm',
    'tests/core/scheme/error_tests.scm',
    'tests/core/scheme/list_walk_tests.scm',
    'tests/core/scheme/list_building_tests.scm',
    'tests/core/scheme/equal_large_tests.scm',
    'tests/core/scheme/repl_tests.scm',
    'tests/core/scheme/parameter_tests.scm',
    'tests/core/scheme/hygiene_tests.scm',
    'tests/core/scheme/case_lambda_tests.scm',
    'tests/core/scheme/cond_expand_tests.scm',
    'tests/core/scheme/lazy_tests.scm',
    'tests/core/scheme/time_tests.scm',
    'tests/core/scheme/eval_tests.scm',
    'tests/core/scheme/process_context_tests.scm',
    'tests/core/scheme/bytevector_tests.scm',
    'tests/core/scheme/features_tests.scm',
    'tests/core/scheme/iteration_tests.scm',
    'tests/core/scheme/write_tests.scm',
    'tests/core/scheme/binary_io_tests.scm',
    'tests/core/scheme/port_tests.scm',
    'tests/core/scheme/import_set_tests.scm',
    'tests/core/scheme/strict_library_tests.scm',
    'tests/core/scheme/syntax_error_tests.scm',
    'tests/core/scheme/string_mutation_tests.scm',
    'tests/core/scheme/number_tests.scm',
    'tests/core/scheme/rational_tests.scm',
    'tests/core/scheme/complex_tests.scm',
    'tests/core/scheme/complex_functions_tests.scm',
    'tests/core/scheme/unicode_tests.scm',
    'tests/core/scheme/base_prefix_tests.scm',
    'tests/core/scheme/reader_tests.scm',
    'tests/core/scheme/reader_syntax_tests.scm',
    'tests/core/scheme/define_values_tests.scm',
    'tests/core/scheme/macro_hygiene_tests.scm',
    'tests/core/scheme/library_macro_tests.scm',
    'tests/core/scheme/er_macro_transformer_tests.scm',
    'tests/core/scheme/syntax_rules_vector_tests.scm',
    'tests/core/scheme/syntax_rules_compiled_tests.scm',
    'tests/core/scheme/keyword_rename_tests.scm',
    'tests/core/scheme/datum_label_literal_tests.scm',
    'tests/core/scheme/nested_macro_tests.scm',
    'tests/core/scheme/bigint_exactness_tests.scm',
    'tests/core/scheme/r7rs-pitfalls.scm',
    'tests/core/scheme/library_system_tests.scm',
    'tests/core/scheme/debugger_tests.scm',
    'tests/core/scheme/devtools_tests.scm',
    'tests/core/scheme/read_source_tests.scm',
    'tests/core/scheme/expander_tests.scm',
    'tests/core/scheme/winds_tests.scm',
    'tests/core/scheme/handlers_tests.scm',
    'tests/scripts/table_writer_tests.scm',
    // Extension library tests
    'tests/extras/scheme/promise_tests.scm',
    'tests/extras/scheme/promise_interop_tests.scm',
    'tests/extras/scheme/jsref_tests.scm',
    'tests/extras/scheme/js_conversion_tests.scm',
    'tests/extras/scheme/class_tests.scm',
    'tests/extras/scheme/dot_access_tests.scm',
    'tests/extras/scheme/srfi_128_tests.scm',
    'tests/extras/scheme/srfi_125_tests.scm',
    'tests/extras/scheme/srfi_1_tests.scm',
    'tests/extras/scheme/srfi_2_tests.scm',
    'tests/extras/scheme/srfi_26_tests.scm',
    'tests/extras/scheme/srfi_133_tests.scm',
    'tests/extras/scheme/srfi_152_tests.scm',
    'tests/extras/scheme/srfi_151_tests.scm',
    'tests/extras/scheme/srfi_241_tests.scm',
    'tests/functional/test_defmacro.scm',
];


/**
 * Runs a single test module with the given path prefix.
 * @param {string} pathPrefix - Path prefix for imports (e.g., "./" or "../")
 * @param {Object} test - Test descriptor from manifest
 * @param {Object} interpreter - Interpreter instance
 * @param {Object} logger - Logger instance
 * @param {Function} loader - File loader (for tests that need it)
 */
export async function runTestModule(pathPrefix, test, interpreter, logger, loader) {
    // Skip Node.js-only tests in the browser, and browser-only ones in Node.js
    const inBrowser = typeof process === 'undefined';
    if (test.nodeOnly && inBrowser) {
        logger.skip(`${test.path} (Node.js only)`);
        return;
    }
    if (test.browserOnly && !inBrowser) {
        logger.skip(`${test.path} (browser only)`);
        return;
    }

    const fullPath = pathPrefix + test.path;
    const module = await import(fullPath);
    const testFn = module[test.fn];

    if (!testFn) {
        logger.fail(`Test function ${test.fn} not found in ${fullPath}`);
        return;
    }

    const args = [];
    if (test.needsInterpreter !== false) {
        args.push(interpreter);
    }
    args.push(logger);
    if (test.needsLoader) {
        args.push(loader);
    }

    if (test.async) {
        await testFn(...args);
    } else {
        testFn(...args);
    }
}

/**
 * Runs all tests from the manifest with the given path prefix.
 * @param {string} pathPrefix - Path prefix for imports
 * @param {Object} interpreter - Interpreter instance
 * @param {Object} logger - Logger instance
 * @param {Function} loader - File loader for Scheme tests
 * @param {Function} runSchemeTests - Scheme test runner function
 */
export async function runAllFromManifest(pathPrefix, interpreter, logger, loader, runSchemeTests, loadBootstrap) {
    // Unit tests (run BEFORE core.scm is loaded to test raw analyzer)
    try {
        for (const test of unitTests) {
            await runTestModule(pathPrefix, test, interpreter, logger, loader);
        }
    } catch (e) {
        logger.fail(`Unit test suite crashed: ${e.message}`);
    }

    // Load core.scm and control.scm AFTER unit tests, BEFORE functional tests
    // This ensures unit tests test the raw interpreter, while functional tests
    // have access to Scheme-defined procedures and macros.
    if (loadBootstrap) {
        await loadBootstrap();
    }

    // Functional tests
    try {
        for (const test of functionalTests) {
            console.log(`Running functional test: ${test.path}`);
            await runTestModule(pathPrefix, test, interpreter, logger, loader);
        }
    } catch (e) {
        logger.fail(`Functional test suite crashed: ${e.message}`);
    }

    // Integration tests
    try {
        for (const test of integrationTests) {
            await runTestModule(pathPrefix, test, interpreter, logger, loader);
        }
    } catch (e) {
        logger.fail(`Integration test suite crashed: ${e.message}`);
    }

    // Whole-program tests
    try {
        for (const test of programTests) {
            await runTestModule(pathPrefix, test, interpreter, logger, loader);
        }
    } catch (e) {
        logger.fail(`Program test suite crashed: ${e.message}`);
    }

    // Scheme tests
    if (loader && runSchemeTests) {
        try {
            await runSchemeTests(interpreter, logger, schemeTestFiles, loader);
        } catch (e) {
            logger.fail(`Scheme test suite crashed: ${e.message}`);
        }
    }

    // Scheme tests of the compiler
    if (loader) {
        try {
            const { runCompilerSchemeTests } = await import('./run_compiler_scheme_tests_lib.js');
            await runCompilerSchemeTests(logger, compilerSchemeTestFiles, loader);
        } catch (e) {
            logger.fail(`Compiler Scheme test suite crashed: ${e.message}`);
        }
    }

    // Scheme tests in both tiers
    if (loader) {
        try {
            const { runTieredSchemeTests } = await import('./run_tiered_scheme_tests_lib.js');
            await runTieredSchemeTests(logger, tieredSchemeTestFiles, loader);
        } catch (e) {
            logger.fail(`Scheme test suite in both tiers crashed: ${e.message}`);
        }
    }

    // The compiler leaves a procedure it fails on interpreted, so no test
    // above sees the failure but by a warning; the suite fails on any here.
    // A test that makes the compiler fail on purpose takes its failure itself.
    {
        const { takeCompilerFailures, describeCompilerFailures } = await import('./harness/compiler_failures.js');
        const failures = takeCompilerFailures();
        logger.title('The compiler\'s own failures');
        if (failures.length === 0) logger.pass('the compiler failed on nothing the suite compiled');
        else logger.fail(`the compiler failed on ${failures.length}: ${describeCompilerFailures(failures)}`);
    }

    // Summary
    if (logger.summary) {
        logger.summary();
    }
}
