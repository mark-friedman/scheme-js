#!/usr/bin/env node

/**
 * The command-line entry: turns on Node's compile cache, then runs the CLI,
 * `cli.js`.
 *
 * The cache has to be on before the CLI's modules load, and an ES module's
 * imports all load before its own code runs, so the CLI is imported here,
 * after it. A run after the first then compiles what it loads -- the prebuilt
 * tables above all, 6.5 MB of the libraries' compiled code and the
 * compiler's -- from V8's cache rather than parsing it again: a one-line
 * program started in 0.26 s rather than 0.35. Node keeps the cache where
 * NODE_COMPILE_CACHE says, or else in the temporary directory's
 * `node-compile-cache`. `enableCompileCache` is Node 22.1's; an older Node
 * runs the CLI without it.
 */
import module from 'node:module';

module.enableCompileCache?.();
await import('./cli.js');
