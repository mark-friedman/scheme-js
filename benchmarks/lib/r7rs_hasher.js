/**
 * @fileoverview Single-process SHA-256 codegen hasher for Zero-Diff benchmark
 * skipping.
 *
 * Compiles all requested canonical benchmarks in one warm Node process (without
 * executing them) and hashes:
 *   1. `src/compiler/runtime.js`
 *   2. Reachable prebuilt library tables (`src/packaging/compiled_libraries.js`)
 *   3. The emitted JavaScript source for every definition/expression in the
 *      benchmark program
 *
 * When invoked as a CLI script (`node benchmarks/lib/r7rs_hasher.js '<json>'`),
 * reads the workspace it lives in and writes `{ hashes, elapsedMs }` to stdout.
 */

import crypto from 'crypto';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

import { selectBenchmarks } from '../r7rs/manifest.js';
import { R7RS_DIR, assembleAhead, importsOf, programSource } from './r7rs_protocol.js';
import { withBenchmarkInterpreter } from './harness.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { DefineNode, LambdaNode } from '../../src/core/interpreter/ast_nodes.js';
import { programEnvironment } from '../../src/core/interpreter/library_loader.js';
import { globalContext } from '../../src/core/interpreter/context.js';
import { tryCompileClosure, tryCompileExpression } from '../../src/compiler/index.js';
import prebuiltLibraries from '../../src/packaging/compiled_libraries.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..', '..');

/**
 * Computes a SHA-256 hex digest of UTF-8 text or a list of strings.
 * @param {string|string[]} chunks
 * @returns {string}
 */
function sha256(chunks) {
  const hash = crypto.createHash('sha256');
  if (Array.isArray(chunks)) {
    for (const part of chunks) {
      hash.update(String(part));
      hash.update('\u0000');
    }
  } else {
    hash.update(String(chunks));
  }
  return hash.digest('hex');
}

/**
 * Extracts library table keys (e.g. `'scheme.base'`, `'srfi.1'`) referenced by a
 * benchmark's `(import ...)` declaration, plus always-used core tables.
 * @param {string} name - Benchmark name.
 * @param {string} dir - Suite directory.
 * @returns {string[]}
 */
function libraryKeysForProgram(name, dir) {
  const keys = new Set(['scheme.core', 'scheme.base', 'scheme.control', 'scheme.cxr']);
  try {
    const src = programSource(name, dir);
    const importText = importsOf(src);
    const matches = importText.matchAll(/\(([^()]+)\)/g);
    for (const m of matches) {
      const tokens = m[1].trim().split(/\s+/);
      if (tokens.length >= 2 && (tokens[0] === 'scheme' || tokens[0] === 'srfi' || tokens[0] === 'scheme-js')) {
        keys.add(tokens.join('.'));
      }
    }
  } catch (e) {
    // Programs without a parseable import fall back to core tables.
  }
  return [...keys].sort();
}

/**
 * Compiles all benchmark programs in a single warm interpreter process and
 * returns SHA-256 digests keyed by benchmark name.
 *
 * @param {Array<{name: string, params: (string|null)}>} benchmarks
 * @param {Object} [options]
 * @param {string} [options.dir=R7RS_DIR]
 * @returns {{hashes: Object<string, (string|null)>, elapsedMs: number}}
 */
export function hashBenchmarks(benchmarks, options = {}) {
  const dir = options.dir ?? R7RS_DIR;
  const startedAt = performance.now();

  const runtimeSource = fs.readFileSync(path.join(ROOT, 'src', 'compiler', 'runtime.js'), 'utf8');
  const runtimeHash = sha256(runtimeSource);

  const libHashCache = new Map();
  const libHash = (key) => {
    if (!libHashCache.has(key)) {
      const table = prebuiltLibraries[key];
      libHashCache.set(key, table ? sha256(JSON.stringify(table)) : 'missing');
    }
    return libHashCache.get(key);
  };

  const hashes = {};

  withBenchmarkInterpreter({ compileStdlib: true }, ({ interpreter, env: global }) => {
    for (const bench of benchmarks) {
      try {
        const body = assembleAhead(bench.name, bench.params, 1, 'scheme-js-4', dir);
        const run = programEnvironment(parse(body), analyze, interpreter, global);
        const env = run.env;
        const inScope = (thunk) => {
          if (env.libraryScope === undefined) return thunk();
          globalContext.pushDefiningScope(env.libraryScope);
          try {
            return thunk();
          } finally {
            globalContext.popDefiningScope();
          }
        };
        const asts = inScope(() => run.forms.map((form) => analyze(form, env)));
        const sources = [];

        for (const ast of asts) {
          const isProc = ast instanceof DefineNode && ast.valueExpr instanceof LambdaNode;
          if (isProc) {
            inScope(() => interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' }));
            const closure = env.lookup(ast.name);
            const res = tryCompileClosure(closure, ast.name, {});
            sources.push(`DEF:${ast.name}:${res.compiled ? res.source : 'DECLINED:' + res.reason}`);
          } else {
            const targetAst = ast instanceof DefineNode ? ast.valueExpr : ast;
            const res = tryCompileExpression(targetAst, env, {});
            sources.push(`EXPR:${res.compiled ? res.source : 'DECLINED:' + res.reason}`);
          }
        }

        const libDigests = libraryKeysForProgram(bench.name, dir).map((k) => `${k}=${libHash(k)}`);
        hashes[bench.name] = sha256([runtimeHash, ...libDigests, ...sources]);
      } catch (e) {
        // Leave hash null if a benchmark fails to compile/hash so callers run it explicitly.
        hashes[bench.name] = null;
      }
    }
  });

  return {
    hashes,
    elapsedMs: Math.round(performance.now() - startedAt)
  };
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const req = process.argv[2] ? JSON.parse(process.argv[2]) : {};
  let benches = selectBenchmarks(req.profile ?? 'default');
  if (Array.isArray(req.names) && req.names.length > 0) {
    const wanted = new Set(req.names);
    benches = benches.filter((b) => wanted.has(b.name));
  }
  const out = hashBenchmarks(benches, { dir: req.dir ?? R7RS_DIR });
  process.stdout.write(JSON.stringify(out));
}
