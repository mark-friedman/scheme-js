// A canonical program compiled up front, as the harness's `upfront` mode runs
// it, but with the feedback V8 holds for every procedure the program imported
// cleared just before the timed run, when `clear` is given: what the system's
// own Scheme taught V8 about the shared library procedures is forgotten.
// Usage: node --allow-natives-syntax cleared.mjs <program> <count> [clear]
import path from 'node:path';
const ROOT = '/Users/mark/code/scheme-js-4';
const { withBenchmarkInterpreter } = await import(`${ROOT}/benchmarks/lib/harness.js`);
const { assembleAhead, workingDirectory } = await import(`${ROOT}/benchmarks/lib/r7rs_harness.js`);
const { selectBenchmarks } = await import(`${ROOT}/benchmarks/r7rs/manifest.js`);
const { parse } = await import(`${ROOT}/src/core/interpreter/reader.js`);
const { analyze } = await import(`${ROOT}/src/core/interpreter/expand.js`);
const { DefineNode, LambdaNode } = await import(`${ROOT}/src/core/interpreter/ast_nodes.js`);
const { tryCompileClosure, tryCompileExpression, runCompiledThunk } = await import(`${ROOT}/src/compiler/index.js`);
const { recordCompiledOver } = await import(`${ROOT}/src/core/interpreter/library_registry.js`);
const { programEnvironment } = await import(`${ROOT}/src/core/interpreter/library_loader.js`);
const { runCompiled, SCHEME_RAW_CALL } = await import(`${ROOT}/src/core/interpreter/values.js`);
const { globalContext } = await import(`${ROOT}/src/core/interpreter/context.js`);
const [name, count, clear] = process.argv.slice(2);
const bench = selectBenchmarks('full').find((b) => b.name === name);
const body = assembleAhead(name, bench.params, Number(count), 'scheme-js-4');
process.chdir(workingDirectory(name));
const forget = new Function('f', '%DeoptimizeFunction(f); %ClearFunctionFeedback(f);');
withBenchmarkInterpreter({ compileStdlib: true }, ({ interpreter, env: global }) => {
  const run = programEnvironment(parse(body), analyze, interpreter, global);
  const env = run.env;
  const imported = new Set(env.bindings.values());
  const inScope = (thunk) => {
    if (env.libraryScope === undefined) return thunk();
    globalContext.pushDefiningScope(env.libraryScope);
    try { return thunk(); } finally { globalContext.popDefiningScope(); }
  };
  const asts = inScope(() => run.forms.map((form) => analyze(form, env)));
  asts.forEach((ast, i) => {
    if (i === asts.length - 1 && clear) {
      let n = 0;
      for (const v of imported) {
        const raw = typeof v === 'function' ? v[SCHEME_RAW_CALL] : undefined;
        if (typeof raw === 'function' && v.$compiled) { forget(raw); n++; }
      }
      console.error(`cleared ${n}`);
    }
    const procedure = ast instanceof DefineNode && ast.valueExpr instanceof LambdaNode;
    if (procedure) {
      inScope(() => interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' }));
      const closure = env.lookup(ast.name);
      const result = tryCompileClosure(closure, ast.name, {});
      if (result.compiled) { runCompiled(closure, result.procedure); recordCompiledOver(new Map([[closure, result.procedure]]), env); }
      return;
    } else if (!procedure) {
      const result = tryCompileExpression(ast instanceof DefineNode ? ast.valueExpr : ast, env, {});
      if (result.compiled) {
        const value = inScope(() => runCompiledThunk(interpreter, env, result.procedure));
        if (ast instanceof DefineNode) env.define(ast.name, value);
        return;
      }
    }
    inScope(() => interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' }));
  });
});
