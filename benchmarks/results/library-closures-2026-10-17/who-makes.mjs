// Counts the calls of one library procedure's factory in a run of a program
// compiled up front, with the stack of each, to see who makes the procedure.
const ROOT = '/Users/mark/code/scheme-js-4';
const LIBRARIES = (await import(`${ROOT}/src/packaging/compiled_libraries.js`)).default;
const [library, procedure] = process.argv.slice(2);
const entry = LIBRARIES[library].procedures[procedure];
const original = entry.make;
let calls = 0;
entry.make = function (...args) {
  calls++;
  const stack = new Error().stack.split('\n').slice(2, 14).map((l) => l.trim().replace(/\(file:\/\/\/Users\/mark\/code\/scheme-js-4\//, '(').replace(/^at /, '')).join('\n    ');
  console.error(`make #${calls}:\n    ${stack}`);
  return original.apply(this, args);
};
const { runR7rsBenchmark } = await import(`${ROOT}/benchmarks/lib/r7rs_harness.js`);
process.chdir(`${ROOT}/benchmarks/r7rs`);
const result = runR7rsBenchmark('fib', '5\n5', 1, { mode: 'upfront' });
console.error(`calls ${calls}; result error ${result.error}`);
