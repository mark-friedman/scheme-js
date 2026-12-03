/**
 * @fileoverview Worker process for `benchmarks/run_modern.js`.
 *
 * Loads a single `modern-scheme` benchmark as a user page runs it (restoring
 * shipped libraries from prebuilt tables and reading `benchmarks/modern/libs/`
 * from disk), optionally attaches `sjs-tier`, executes `run-benchmark`, and
 * reports timing, checksum, and heap delta as JSON.
 */

import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

import { createInterpreter } from '../../src/core/interpreter/index.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { withPrivateLibraries } from '../../src/core/interpreter/library_registry.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { attachTier } from '../../src/compiler/tiering.js';
import { pageLibraries } from '../../tests/harness/page_libraries.js';
import { asOwnPage, BUNDLED_SOURCES_MAP } from './modern_env.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..', '..');
const LIBS_DIR = path.join(ROOT, 'benchmarks', 'modern', 'libs');
const CORE_DIR = path.join(ROOT, 'src', 'core', 'scheme');
const EXTRAS_DIR = path.join(ROOT, 'src', 'extras', 'scheme');

const req = JSON.parse(process.argv[2]);
// Prevent the standalone script trailer from running during load; the worker
// drives warmup and timed iterations explicitly below.
process.argv = [process.execPath, req.file, '--no-main'];

const resolve = (parts) => {
  const last = parts[parts.length - 1];
  const ext = last.endsWith('.scm') || last.endsWith('.sld') ? last : `${last}.sld`;
  for (const dir of [LIBS_DIR, CORE_DIR, EXTRAS_DIR]) {
    const candidate = path.join(dir, ext);
    if (fs.existsSync(candidate)) return fs.readFileSync(candidate, 'utf8');
  }
  if (BUNDLED_SOURCES_MAP[ext] !== undefined) return BUNDLED_SOURCES_MAP[ext];
  throw new Error(`modern_worker: library not found: ${parts.join('/')}`);
};

const isShipped = (parts) => {
  const last = parts[parts.length - 1];
  return BUNDLED_SOURCES_MAP[`${last}.sld`] !== undefined;
};

let result;
try {
  const libs = pageLibraries({ resolve, isShipped });
  result = asOwnPage(() =>
    withPrivateLibraries(
      { resolver: libs.resolve, hook: libs.hook, restorer: libs.restorer, share: libs.share },
      () => {
        const { interpreter, env: globalEnv } = createInterpreter();
        if (req.useTier) {
          attachTier(interpreter, globalEnv, { isPrebuilt: libs.isPrebuilt });
        }
        const source = fs.readFileSync(path.join(ROOT, req.file), 'utf8');
        const program = programEnvironment(parse(source), analyze, interpreter, globalEnv);
        for (const form of program.forms) {
          runProgramForm(form, analyze, interpreter, program.env, { jsAutoConvert: 'raw' });
        }

        const runOne = (n) => {
          const expr = parse(`(run-benchmark ${n})`)[0];
          const t0 = performance.now();
          const val = runProgramForm(expr, analyze, interpreter, program.env, { jsAutoConvert: 'raw' });
          const ms = performance.now() - t0;
          return { checksum: String(val), ms };
        };

        // Short warmup to trigger sjs-tier compilation and V8 feedback before timing.
        const warmN = Math.max(10, Math.min(req.size, 200));
        runOne(warmN);

        const times = [];
        let checksum = null;
        let heapDeltaKB = null;

        for (let r = 0; r < req.runs; r++) {
          if (r === req.runs - 1 && typeof global.gc === 'function') {
            global.gc();
            const h0 = process.memoryUsage().heapUsed;
            const out = runOne(req.size);
            checksum = out.checksum;
            times.push(out.ms);
            const h1 = process.memoryUsage().heapUsed;
            heapDeltaKB = Math.round((h1 - h0) / 1024);
          } else {
            const out = runOne(req.size);
            checksum = out.checksum;
            times.push(out.ms);
          }
        }

        times.sort((a, b) => a - b);
        return {
          name: req.name,
          size: req.size,
          checksum,
          ms: times[Math.floor(times.length / 2)],
          times,
          heapDeltaKB,
          error: null
        };
      }
    )
  );
} catch (e) {
  result = {
    name: req.name,
    size: req.size,
    checksum: null,
    ms: null,
    times: [],
    heapDeltaKB: null,
    error: (e.message || String(e)).slice(0, 400)
  };
}

process.stdout.write(JSON.stringify(result));
