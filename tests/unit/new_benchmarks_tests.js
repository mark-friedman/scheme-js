/**
 * Correctness verification for the `modern-scheme` and `host-js` benchmark
 * suites (`benchmarks/run_modern.js` and `benchmarks/run_host_js.js`).
 *
 * Ensures every benchmark executes cleanly in `--check` mode and that
 * `sjs-tier`, `interp`, and `plain-js` produce identical checksums.
 */

import { assert } from '../harness/helpers.js';

/**
 * Runs `--check --json` on both benchmark suites under Node.js.
 * @param {Object} logger - Test logger.
 */
export async function runNewBenchmarksTests(logger) {
  if (typeof process === 'undefined') {
    logger.skip('modern-scheme and host-js benchmark correctness (Node.js only)');
    return;
  }

  logger.title('Running modern-scheme and host-js benchmark checks...');

  const { execFileSync } = await import('child_process');
  const modernOut = execFileSync(
    process.execPath,
    ['benchmarks/run_modern.js', '--check', '--json'],
    { encoding: 'utf8', timeout: 60000 }
  );
  const modern = JSON.parse(modernOut);
  assert(logger, 'modern-scheme runs all 5 benchmarks', modern.rows.length, 5);
  for (const row of modern.rows) {
    assert(logger, `modern-scheme ${row.name} interp matches tier`, row.agree, true);
    assert(logger, `modern-scheme ${row.name} has no errors`, row.error, null);
  }

  const hostOut = execFileSync(
    process.execPath,
    ['benchmarks/run_host_js.js', '--check', '--json'],
    { encoding: 'utf8', timeout: 60000 }
  );
  const host = JSON.parse(hostOut);
  assert(logger, 'host-js runs both benchmarks', host.rows.length, 2);
  for (const row of host.rows) {
    assert(logger, `host-js ${row.name} plain-js, interp, and tier agree`, row.agree, true);
    assert(logger, `host-js ${row.name} has no errors`, row.error, null);
  }
}
