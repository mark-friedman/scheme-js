/**
 * Unit tests for `benchmarks/summarize_profile.js`: the window a timed run
 * takes in a profile, and the units of a program built ahead of time that self
 * time is grouped by. A sample outside the timed run's frame but inside its
 * window -- compiled Scheme resumed from the top of the stack -- must count,
 * and one before or after the window must not.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import { bundleUnits, summarize } from '../../benchmarks/summarize_profile.js';
import { assert } from '../harness/helpers.js';

/**
 * A profile node.
 * @param {number} id - Its id.
 * @param {string} functionName - Its function.
 * @param {number[]} children - Its children's ids.
 * @param {string} [url] - Its file.
 * @param {number} [lineNumber] - Its line, from 0.
 * @returns {Object}
 */
const node = (id, functionName, children, url = '', lineNumber = 0) =>
  ({ id, callFrame: { functionName, url, lineNumber }, children });

/**
 * Runs the profile summary's tests.
 * @param {Object} logger - Test logger.
 */
export function runSummarizeProfileTests(logger) {
  logger.title('Running profile summary tests...');

  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'summarize-profile-'));
  const bundle = path.join(dir, 'p.mjs');
  fs.writeFileSync(bundle, [
    '// header',
    'var program = {',
    '  units: [',
    '    {',
    '      library: ["scheme","core"],',
    '      imports: [],',
    '      items: [',
    '        {define: "assq"}',
    '      ]',
    '    },',
    '    {',
    '      imports: [["car", "scheme.core", "car"]],',
    '      items: [',
    '        {define: "main"}',
    '      ]',
    '    }',
    '  ]',
    '};',
    '// =============================================================================',
    'function runtimeHelper() {}'
  ].join('\n'));
  const units = bundleUnits(bundle);
  assert(logger, 'a bundle has a unit for each library and one for the program',
    units.map((u) => u.name), ['(scheme core)', 'the program']);
  assert(logger, 'a unit runs to the line before the next, the program to the runtime',
    units.map((u) => [u.from, u.to]), [[5, 11], [12, 18]]);

  const url = `file://${bundle}`;
  const profile = {
    nodes: [
      node(1, '(root)', [2, 3, 6, 7]),
      node(2, 'run-r7rs-benchmark', [4], url, 13),
      node(3, 'startup', [], url, 13),
      node(4, 'assq', [], url, 7),
      node(5, 'unused', [], url, 0),
      node(6, '(garbage collector)', []),
      node(7, 'runtimeHelper', [], url, 19)
    ],
    samples: [3, 2, 4, 6, 7, 2, 3],
    timeDeltas: [0, 100, 10, 20, 30, 40, 50, 1000]
  };
  // A sample's time is the interval to the next: the second sample, under the run, has 10.
  const { all, counted, byOrigin, byFunction } = summarize(profile, /run-r7rs-benchmark/, units);
  assert(logger, 'the whole profile', all, 1250);
  assert(logger, 'the window runs from the first sample under the run to the last', counted, 150);
  assert(logger, 'self time by origin',
    Object.fromEntries(byOrigin), { 'the program': 60, '(scheme core)': 20, '(garbage collector)': 30, 'the runtime': 40 });
  assert(logger, 'a sample in the window but outside the run counts', byFunction.get(`runtimeHelper  ${path.basename(dir)}/p.mjs:20`), 40);
  assert(logger, 'a sample before the window does not', [...byFunction.keys()].some((k) => k.startsWith('startup')), false);

  fs.rmSync(dir, { recursive: true, force: true });
}
