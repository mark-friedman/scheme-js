// Prints a canonical program's manifest params as JSON (null for upstream's input).
import { selectBenchmarks } from '../../r7rs/manifest.js';
console.log(JSON.stringify(selectBenchmarks('full').find((b) => b.name === process.argv[2]).params));
