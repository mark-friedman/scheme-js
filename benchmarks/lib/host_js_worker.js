/**
 * @fileoverview Worker process for `benchmarks/run_host_js.js`.
 *
 * Measures a single `host-js` benchmark under one mode (`plain-js`, `interp`,
 * or `tier`), awaiting Promises seamlessly for async workloads.
 */

import fs from 'fs';
import path from 'path';
import { fileURLToPath, pathToFileURL } from 'url';

import { createInterpreter } from '../../src/core/interpreter/index.js';
import { parse } from '../../src/core/interpreter/reader.js';
import { analyze } from '../../src/core/interpreter/expand.js';
import { withPrivateLibraries } from '../../src/core/interpreter/library_registry.js';
import { programEnvironment, runProgramForm } from '../../src/core/interpreter/library_loader.js';
import { callSchemeProcedure } from '../../src/core/interpreter/values.js';
import { schemeToJs } from '../../src/core/interpreter/js_interop.js';
import { attachTier } from '../../src/compiler/tiering.js';
import { pageLibraries } from '../../tests/harness/page_libraries.js';
import { asOwnPage, BUNDLED_SOURCES_MAP } from './modern_env.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..', '..');
const CORE_DIR = path.join(ROOT, 'src', 'core', 'scheme');
const EXTRAS_DIR = path.join(ROOT, 'src', 'extras', 'scheme');

const req = JSON.parse(process.argv[2]);

const resolve = (parts) => {
  const last = parts[parts.length - 1];
  const ext = last.endsWith('.scm') || last.endsWith('.sld') ? last : `${last}.sld`;
  for (const dir of [CORE_DIR, EXTRAS_DIR]) {
    const candidate = path.join(dir, ext);
    if (fs.existsSync(candidate)) return fs.readFileSync(candidate, 'utf8');
  }
  if (BUNDLED_SOURCES_MAP[ext] !== undefined) return BUNDLED_SOURCES_MAP[ext];
  throw new Error(`host_js_worker: library not found: ${parts.join('/')}`);
};

const isShipped = (parts) => {
  const last = parts[parts.length - 1];
  return BUNDLED_SOURCES_MAP[`${last}.sld`] !== undefined;
};

async function runPlainJsMode(mod) {
  const warmSize = Math.max(10, Math.min(req.size, 200));
  await mod.runPlainJs(warmSize);

  const times = [];
  let checksum = null;
  for (let r = 0; r < req.runs; r++) {
    const t0 = performance.now();
    const out = await mod.runPlainJs(req.size);
    const ms = performance.now() - t0;
    checksum = String(out);
    times.push(ms);
  }
  times.sort((a, b) => a - b);
  return { name: req.name, mode: req.mode, size: req.size, checksum, ms: times[Math.floor(times.length / 2)], error: null };
}

async function runSchemeMode(mod, useTier) {
  const libs = pageLibraries({ resolve, isShipped });
  const envData = asOwnPage(() =>
    withPrivateLibraries(
      { resolver: libs.resolve, hook: libs.hook, restorer: libs.restorer, share: libs.share },
      () => {
        const { interpreter, env: globalEnv } = createInterpreter();
        if (useTier) {
          attachTier(interpreter, globalEnv, { isPrebuilt: libs.isPrebuilt });
        }
        const source = fs.readFileSync(path.join(ROOT, req.scmFile), 'utf8');
        const program = programEnvironment(parse(source), analyze, interpreter, globalEnv);
        for (const form of program.forms) {
          runProgramForm(form, analyze, interpreter, program.env, { jsAutoConvert: 'raw' });
        }
        const proc = program.env.lookup('run-host-benchmark');
        const makeCtx = () => (req.name === 'dom-scene' ? mod.createMockCanvas() : mod.makeEventDriver());

        return {
          callOnce: async (n) => {
            const ctx = makeCtx();
            const t0 = performance.now();
            const raw = callSchemeProcedure(proc, [ctx, BigInt(n)]);
            const val = raw instanceof Promise ? await raw : raw;
            const ms = performance.now() - t0;
            return { checksum: String(schemeToJs(val)), ms };
          }
        };
      }
    )
  );

  // Warm up tier / V8 JIT before measuring rounds.
  const warmSize = Math.max(10, Math.min(req.size, 200));
  await envData.callOnce(warmSize);

  const times = [];
  let checksum = null;
  for (let r = 0; r < req.runs; r++) {
    const out = await envData.callOnce(req.size);
    checksum = out.checksum;
    times.push(out.ms);
  }
  times.sort((a, b) => a - b);
  return { name: req.name, mode: req.mode, size: req.size, checksum, ms: times[Math.floor(times.length / 2)], error: null };
}

async function main() {
  const jsUrl = pathToFileURL(path.join(ROOT, req.jsFile)).href;
  const mod = await import(jsUrl);
  let res;
  if (req.mode === 'plain-js') {
    res = await runPlainJsMode(mod);
  } else {
    res = await runSchemeMode(mod, req.mode === 'tier');
  }
  process.stdout.write(JSON.stringify(res));
}

main().catch((e) => {
  process.stdout.write(JSON.stringify({
    name: req.name,
    mode: req.mode,
    size: req.size,
    checksum: null,
    ms: null,
    error: (e.message || String(e)).slice(0, 400)
  }));
});
