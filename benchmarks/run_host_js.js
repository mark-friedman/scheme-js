/**
 * @fileoverview Runs the `host-js` classified benchmark suite (`P0.2`):
 *   - `dom-scene`  (define-class hierarchy, .prop, method calls, #{...} literals)
 *   - `event-loop` (0..3-arg callbacks, Array.map, guard/parameterize, async-lambda)
 *
 * Compares `plain-js`, `interp`, and `sjs-tier` while verifying exact checksum
 * agreement across all three columns.
 *
 * Usage:
 *   node benchmarks/run_host_js.js [--only name,name] [--runs N] [--check] [--json]
 */

import { execFileSync } from 'child_process';
import path from 'path';
import { fileURLToPath } from 'url';
import { geometricMean } from './lib/r7rs_compare.js';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.join(HERE, '..');
const WORKER = path.join(HERE, 'lib', 'host_js_worker.js');

const BENCHMARKS = [
  {
    name: 'dom-scene',
    jsFile: 'benchmarks/host_js/dom_scene.js',
    scmFile: 'benchmarks/host_js/dom_scene.scm',
    size: 2500,
    checkSize: 80
  },
  {
    name: 'event-loop',
    jsFile: 'benchmarks/host_js/event_loop.js',
    scmFile: 'benchmarks/host_js/event_loop.scm',
    size: 4000,
    checkSize: 200
  }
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

function runWorker(bench, size, mode) {
  const payload = JSON.stringify({
    name: bench.name,
    jsFile: bench.jsFile,
    scmFile: bench.scmFile,
    size,
    runs: RUNS,
    mode
  });
  const out = execFileSync(process.execPath, [WORKER, payload], {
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
    console.log(`host-js suite (${selected.length} benchmarks, runs=${RUNS}${CHECK ? ', check mode' : ''})\n`);
    console.log(
      `${'benchmark'.padEnd(16)} ${'plain-js'.padStart(10)} ${'interp'.padStart(10)} ${'sjs-tier'.padStart(10)}`
      + ` ${'vs-js'.padStart(8)} ${'tier-gain'.padStart(10)}  status`
    );
  }

  const rows = [];
  let hasFailure = false;

  for (const bench of selected) {
    const size = CHECK ? bench.checkSize : bench.size;
    const js = runWorker(bench, size, 'plain-js');
    const interp = runWorker(bench, size, 'interp');
    const tier = runWorker(bench, size, 'tier');

    const agree = js.error === null && interp.error === null && tier.error === null
      && js.checksum !== null && js.checksum === interp.checksum && js.checksum === tier.checksum;
    if (!agree) hasFailure = true;

    const vsJs = agree && js.ms > 0 ? tier.ms / js.ms : null;
    const tierGain = agree && tier.ms > 0 ? interp.ms / tier.ms : null;
    const err = js.error || interp.error || tier.error
      || (!agree ? `checksum mismatch: js=${js.checksum} interp=${interp.checksum} tier=${tier.checksum}` : null);

    rows.push({
      name: bench.name,
      workload: 'host-js',
      size,
      plainJsMs: js.ms,
      interpMs: interp.ms,
      tierMs: tier.ms,
      tierVsJs: vsJs,
      tierVsInterp: tierGain,
      checksum: js.checksum,
      agree,
      error: err
    });

    if (!JSON_OUT) {
      const fMs = (v) => (v !== null ? `${v.toFixed(2)} ms` : '--');
      const vStr = vsJs !== null ? `${vsJs.toFixed(1)}x` : '--';
      const gStr = tierGain !== null ? `${tierGain.toFixed(2)}x` : '--';
      const status = err ? `ERR: ${err}` : `ok (${js.checksum})`;
      console.log(
        `${bench.name.padEnd(16)} ${fMs(js.ms).padStart(10)} ${fMs(interp.ms).padStart(10)}`
        + ` ${fMs(tier.ms).padStart(10)} ${vStr.padStart(8)} ${gStr.padStart(10)}  ${status}`
      );
    }
  }

  const vsJsRatios = rows.filter((r) => r.tierVsJs > 0).map((r) => r.tierVsJs);
  const gainRatios = rows.filter((r) => r.tierVsInterp > 0).map((r) => r.tierVsInterp);
  const gmVsJs = geometricMean(vsJsRatios);
  const gmGain = geometricMean(gainRatios);

  if (JSON_OUT) {
    console.log(JSON.stringify({ workload: 'host-js', geometricMeanVsJs: gmVsJs, geometricMeanTierGain: gmGain, rows }, null, 2));
  } else if (gmVsJs !== null) {
    console.log(
      `\nhost-js class summary: sjs-tier ${gmGain.toFixed(2)}x faster than interp`
      + ` (${gmVsJs.toFixed(1)}x vs plain-js, ${rows.length} programs)`
    );
  }

  if (hasFailure) {
    process.exitCode = 1;
  }
}

main();
