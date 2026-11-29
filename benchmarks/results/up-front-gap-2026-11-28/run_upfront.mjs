// Runs one suite program in the up-front mode, as the harness's column does,
// with the suite's parameters for it.
//   node run_upfront.mjs <name> <count>
const [name, count] = process.argv.slice(2);
const { runR7rsBenchmark } = await import(process.cwd() + '/benchmarks/lib/r7rs_harness.js');
const { R7RS_BENCHMARKS } = await import(process.cwd() + '/benchmarks/r7rs/manifest.js');
const bench = R7RS_BENCHMARKS.find((b) => b.name === name);
const r = runR7rsBenchmark(name, bench.params, Number(count), { mode: 'upfront' });
console.log(JSON.stringify({ seconds: r.seconds, compiled: r.compiled, definitions: r.definitions, error: r.error }));
