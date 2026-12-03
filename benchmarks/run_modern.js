/**
 * @fileoverview Runs the `modern-scheme` classified benchmark suite (`P0.2`):
 *   - `modular-adt`       (multi-library records, case-lambda, SRFI 133)
 *   - `values-pipeline`   (let-values, define-values, internal define, letrec*)
 *   - `lazy-streams`      (iterative (scheme lazy) delay-force stream)
 *   - `hash-text`         (SRFI 125 tables, SRFI 152 strings, N-ary string-append)
 *   - `symbolic-rewriter` (SRFI 241 match, quasiquote, guard/parameterize, 64-arm case)
 *
 * Verifies exact checksum agreement between interpreted (`--no-compile`) and
 * `sjs-tier`-compiled executions.
 *
 * Usage:
 *   node benchmarks/run_modern.js [--only name,name] [--runs N] [--check] [--json]
 */

import { execFileSync } from 'child_process';
import path from 'path';
import { fileURLToPath } from 'url';
import { geometricMean } from './lib/r7rs_compare.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..');
const WORKER = path.join(HERE, 'lib', 'modern_worker.js');

const BENCHMARKS = [
  { name: 'modular-adt', file: 'benchmarks/modern/modular_adt.scm', size: 3000, checkSize: 200 },
  { name: 'values-pipeline', file: 'benchmarks/modern/values_pipeline.scm', size: 40000, checkSize: 1000 },
  { name: 'lazy-streams', file: 'benchmarks/modern/lazy_streams.scm', size: 80000, checkSize: 2000 },
  { name: 'hash-text', file: 'benchmarks/modern/hash_text.scm', size: 2500, checkSize: 100 },
  { name: 'symbolic-rewriter', file: 'benchmarks/modern/symbolic_rewriter.scm', size: 1200, checkSize: 60 }
];

const args = process.argv.slice(2);
const valueOf = (flag, fallback) => {
  const i = args.indexOf(flag);
  return i >= 0 && i + 1 < args.length ? args[i + 1] : fallback;
};

const ONLY = valueOf('--only', null);
const CHECK = args.includes('--check');
const RUNS = CHECK ? 1 : parseInt(valueOf('--runs', '3'), 10);
const JSON_OUT = args.includes('--json');

function runWorker(bench, size, useTier) {
  const payload = JSON.stringify({
    name: bench.name,
    file: bench.file,
    size,
    runs: RUNS,
    useTier
  });
  const out = execFileSync(process.execPath, ['--expose-gc', WORKER, payload], {
    cwd: ROOT,
    encoding: 'utf8',
    timeout: 120000,
    maxBuffer: 1 << 24
  });
  return JSON.parse(out);
}

function main() {
  let selected = BENCHMARKS;
  if (ONLY) {
    const wanted = new Set(ONLY.split(',').map((s) => s.trim()).filter(Boolean));
    selected = BENCHMARKS.filter((b) => wanted.has(b.name));
  }

  if (!JSON_OUT) {
    console.log(`modern-scheme suite (${selected.length} benchmarks, runs=${RUNS}${CHECK ? ', check mode' : ''})\n`);
    console.log(
      `${'benchmark'.padEnd(20)} ${'interp'.padStart(10)} ${'sjs-tier'.padStart(10)} ${'speedup'.padStart(9)} ${'heap(tier)'.padStart(12)}  status`
    );
  }

  const rows = [];
  let hasFailure = false;

  for (const bench of selected) {
    const size = CHECK ? bench.checkSize : bench.size;
    const interp = runWorker(bench, size, false);
    const tier = runWorker(bench, size, true);

    const match = interp.error === null && tier.error === null && interp.checksum !== null && interp.checksum === tier.checksum;
    if (!match) hasFailure = true;

    const speedup = match && tier.ms > 0 ? interp.ms / tier.ms : null;
    const row = {
      name: bench.name,
      workload: 'modern-scheme',
      size,
      interpMs: interp.ms,
      tierMs: tier.ms,
      speedup,
      heapDeltaKB: tier.heapDeltaKB,
      checksum: tier.checksum,
      interpChecksum: interp.checksum,
      agree: match,
      error: tier.error || interp.error || (!match ? `checksum mismatch: ${interp.checksum} vs ${tier.checksum}` : null)
    };
    rows.push(row);

    if (!JSON_OUT) {
      const iStr = interp.ms !== null ? `${interp.ms.toFixed(1)} ms` : '--';
      const tStr = tier.ms !== null ? `${tier.ms.toFixed(1)} ms` : '--';
      const sStr = speedup !== null ? `${speedup.toFixed(2)}x` : '--';
      const hStr = tier.heapDeltaKB !== null ? `${tier.heapDeltaKB} KB` : '--';
      const status = row.error ? `ERR: ${row.error}` : `ok (${row.checksum})`;
      console.log(
        `${bench.name.padEnd(20)} ${iStr.padStart(10)} ${tStr.padStart(10)} ${sStr.padStart(9)} ${hStr.padStart(12)}  ${status}`
      );
    }
  }

  const ratios = rows.filter((r) => r.speedup > 0).map((r) => r.speedup);
  const gm = geometricMean(ratios);

  if (JSON_OUT) {
    console.log(JSON.stringify({ workload: 'modern-scheme', geometricMean: gm, rows }, null, 2));
  } else if (gm !== null) {
    console.log(`\nmodern-scheme class speedup (tier vs interp): ${gm.toFixed(2)}x over ${ratios.length} programs`);
  }

  if (hasFailure) {
    process.exitCode = 1;
  }
}

main();
