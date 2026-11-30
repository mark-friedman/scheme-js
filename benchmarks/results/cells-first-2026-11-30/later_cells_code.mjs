// What V8 makes of run_codegen.js's 'later cells' group in one tree: the group's definitions and its
// timed loop over (last-eight key-a), each compiled as run_codegen.js compiles them, the loop run
// eight times a million calls. Run it under V8's printers:
//
//   node --print-opt-code later_cells_code.mjs <tree>                  TurboFan's code, by function
//   node --print-bytecode --print-bytecode-filter=last-eight later_cells_code.mjs <tree>
//
// In `last-eight`'s TurboFan code, a context slot an ARM64 `ldur` reaches is one load,
// `ldur xN, [x2, #off]`; one past it, two instructions, `movz xN, #off` and `ldr xN, [x2, xN]`.
// The loop's code says whether `last-eight` was inlined into it ("Inlined functions").
import path from 'node:path';
const root = path.resolve(process.argv[2]);
const { withBenchmarkInterpreter } = await import(`${root}/benchmarks/lib/harness.js`);
const { tryCompileDefinition } = await import(`${root}/src/compiler/index.js`);
const { parse } = await import(`${root}/src/core/interpreter/reader.js`);
const { analyze } = await import(`${root}/src/core/interpreter/expand.js`);
const { settle } = await import(`${root}/src/compiler/runtime.js`);
const defs = `(define (one x) 1)
  (define g1 1) (define g2 1) (define g3 1) (define g4 1) (define g5 1) (define g6 1) (define g7 1)
  (define g8 1) (define g9 1) (define g10 1) (define g11 1) (define g12 1) (define g13 1) (define g14 1)
  (define (last-eight x) (if (eq? x 'never) (+ g1 g2 g3 g4 g5 g6) (+ g7 g8 g9 g10 g11 g12 g13 g14)))
  (define key-a 'a)
  (define (workload-1 n) (let loop ((i 0) (acc 0)) (if (= i n) acc (loop (+ i 1) (+ acc (last-eight key-a))))))`;
withBenchmarkInterpreter({ compileStdlib: true }, ({ interpreter, env }) => {
  for (const form of parse(defs)) {
    const ast = analyze(form, env);
    const r = tryCompileDefinition(ast, env);
    if (r.compiled) env.define(r.name, r.procedure);
    else interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' });
  }
  const call = (n) => settle(interpreter.run(analyze(parse(`(workload-1 ${n})`)[0], env), env, [], undefined,
    { jsAutoConvert: 'raw' }));
  for (let r = 0; r < 8; r++) call(1000000);
});
