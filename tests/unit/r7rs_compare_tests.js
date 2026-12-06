/**
 * Unit tests for the arithmetic behind the cross-implementation comparison of
 * the canonical R7RS suite (`benchmarks/compare_r7rs.js`).
 *
 * The comparison reuses scheme-js-4 figures from an earlier `run_r7rs.js` run
 * rather than measuring them again, and reports each of our tiers against each
 * reference implementation, per workload class. Getting a ratio upside down or
 * letting a failed run into a geometric mean would produce a table that looks
 * like a result and is not one, so the arithmetic is tested on its own.
 */

import {
  RESULTS_MARKER,
  extractJsonResults,
  oursFromR7rsResults,
  geometricMean,
  summarizeByClass,
  median,
  spread,
  rowsBySuite,
  rowsFromRecords,
  summarizeColumns,
  intervalsByClass
} from '../../benchmarks/lib/r7rs_compare.js';
import { assert } from '../harness/helpers.js';

/**
 * Runs the comparison-arithmetic tests.
 * @param {Object} logger - Test logger.
 */
export function runR7rsCompareTests(logger) {
  logger.title('Running R7RS comparison arithmetic tests...');

  // === Reading a run_r7rs.js log ===

  {
    const log = [
      'Canonical R7RS benchmarks -- profile \'default\'',
      '  fib          call           187.8 ms    2.8 ms  66.71x  4/4 compiled',
      '',
      RESULTS_MARKER,
      '{ "profile": "default", "rows": [] }'
    ].join('\n');
    const parsed = extractJsonResults(log);
    assert(logger, 'extractJsonResults reads the JSON after the marker',
      parsed.profile, 'default');
  }

  {
    let message = null;
    try {
      extractJsonResults('fib 187.8 ms\nno results here\n');
    } catch (e) {
      message = e.message;
    }
    assert(logger, 'extractJsonResults names the missing marker',
      message !== null && message.includes(RESULTS_MARKER), true);
  }

  // === Our figures, keyed by program ===

  {
    const ours = oursFromR7rsResults({
      rows: [
        { name: 'fib', workload: 'call', interpretedSeconds: 0.19, compiledSeconds: 0.0028 },
        { name: 'equal', workload: 'list', interpretedSeconds: null, compiledSeconds: null }
      ]
    });
    assert(logger, 'oursFromR7rsResults keeps the interpreted time',
      ours.get('fib').interpreter, 0.19);
    assert(logger, 'oursFromR7rsResults keeps the compiled time',
      ours.get('fib').compiled, 0.0028);
    assert(logger, 'oursFromR7rsResults keeps a failed run as null',
      ours.get('equal').compiled, null);
  }

  // === Geometric mean ===

  assert(logger, 'geometricMean of nothing is null', geometricMean([]), null);
  assert(logger, 'geometricMean of 2 and 8 is 4',
    Math.abs(geometricMean([2, 8]) - 4) < 1e-12, true);

  // === Per-class summary ===

  const rows = [
    { name: 'fib', workload: 'call',
      ours: { interpreter: 10, compiled: 2 }, refs: { gsi: 1, racket: 0.5 } },
    { name: 'tak', workload: 'call',
      ours: { interpreter: 40, compiled: 8 }, refs: { gsi: 2, racket: 1 } },
    { name: 'pi', workload: 'bignum',
      ours: { interpreter: 6, compiled: 6 }, refs: { gsi: 0.1, racket: null } },
    { name: 'equal', workload: 'list',
      ours: { interpreter: null, compiled: null }, refs: { gsi: 1, racket: 1 } }
  ];
  const summary = summarizeByClass(rows, ['interpreter', 'compiled'], ['gsi', 'racket']);
  const find = (workload, tier, reference) => summary.find((s) =>
    s.workload === workload && s.tier === tier && s.reference === reference);

  {
    const call = find('call', 'compiled', 'gsi');
    assert(logger, 'summary ratio is ours over the reference (2/1 and 8/2 -> geomean 2.83)',
      Math.abs(call.geometricMean - Math.sqrt(8)) < 1e-12, true);
    assert(logger, 'summary reports the smallest ratio', call.min, 2);
    assert(logger, 'summary reports the largest ratio', call.max, 4);
    assert(logger, 'summary counts the programs behind a figure', call.programs, 2);
  }

  {
    const interp = find('call', 'interpreter', 'racket');
    assert(logger, 'summary covers every tier and reference (10/0.5 and 40/1 -> 28.28)',
      Math.abs(interp.geometricMean - Math.sqrt(20 * 40)) < 1e-9, true);
  }

  assert(logger, 'a reference that failed is left out rather than counted',
    find('bignum', 'compiled', 'racket'), undefined);
  assert(logger, 'a class where our run failed is left out rather than counted',
    find('list', 'compiled', 'gsi'), undefined);
  assert(logger, 'classes appear in the order the programs do',
    summary.map((s) => s.workload).filter((w, i, all) => all.indexOf(w) === i).join(','),
    'call,bignum');

  // === A cell's samples ===

  assert(logger, 'median of nothing is null', median([]), null);
  assert(logger, 'median of an odd number of samples is the middle one', median([3, 1, 2]), 2);
  assert(logger, 'median of an even number is the mean of the middle two', median([4, 1, 3, 2]), 2.5);
  assert(logger, 'spread is the largest sample over the smallest', spread([2, 3, 2.5]), 1.5);
  assert(logger, 'spread of one sample is null: nothing to spread', spread([2]), null);

  // === Records written as cells are measured ===

  {
    const records = [
      { type: 'session', commit: 'abc' },
      { type: 'cell', program: 'fib', workload: 'call', column: 'sjs-tier', seconds: 0.004 },
      { type: 'cell', program: 'fib', workload: 'call', column: 'racket', seconds: 0.001 },
      { type: 'cell', program: 'slatex', workload: 'string', column: 'racket', seconds: 0.002, inMeans: false },
      { type: 'cell', program: 'fib', workload: 'call', column: 'sjs-tier', seconds: 0.003 }
    ];
    const rows = rowsFromRecords(records);
    assert(logger, 'rowsFromRecords keeps one row per program, in the order met',
      rows.map((r) => r.name).join(','), 'fib,slatex');
    assert(logger, 'a cell measured again replaces the earlier record (a resumed run)',
      rows[0].cells['sjs-tier'].seconds, 0.003);
    assert(logger, 'a program kept out of the means says so', rows[1].inMeans, false);
    assert(logger, 'a canonical program\'s row says which suite it is of', rows[0].suite, 'canonical');
    const modern = rowsFromRecords([...records,
      { type: 'cell', program: 'hash-text', workload: 'string', column: 'racket', seconds: 0.01 }]);
    assert(logger, 'and a modern program\'s, from the manifest, which records before it named none',
      modern[2].suite, 'modern');
    const split = rowsBySuite(modern);
    assert(logger, 'rowsBySuite gives each suite its rows, canonical first',
      split.map(([suite, rs]) => `${suite}:${rs.map((r) => r.name).join('+')}`).join(','),
      'canonical:fib+slatex,modern:hash-text');
    assert(logger, 'and no suite with no rows', rowsBySuite(rows).map(([suite]) => suite).join(','), 'canonical');
    const again = rowsFromRecords([...records,
      { type: 'cell', program: 'slatex', workload: 'string', column: 'racket', seconds: 0.03 }]);
    assert(logger, 'and is back in them once measured again without being kept out',
      again[1].inMeans, true);
    const pairs = summarizeColumns(rows, ['sjs-tier'], ['racket']);
    assert(logger, 'summarizeColumns compares a column of ours with one of theirs (0.003/0.001)',
      Math.abs(pairs[0].geometricMean - 3) < 1e-12, true);
    assert(logger, 'and leaves a program out of the means when its row says to',
      pairs.length, 1);
  }
  {
    // A cell whose first runs were timed and a later one failed: the record keeps
    // the samples and the error, and the tables count it as failed.
    const records = [
      { type: 'cell', program: 'cpstak', workload: 'call', column: 'sjs-tier', seconds: 0.004, samples: [0.004],
        error: 'InternalError: too much recursion' },
      { type: 'cell', program: 'cpstak', workload: 'call', column: 'racket', seconds: 0.001, samples: [0.001],
        error: null }
    ];
    const rows = rowsFromRecords(records);
    assert(logger, 'a cell with a time and an error has no time in the table',
      rows[0].cells['sjs-tier'].seconds, null);
    assert(logger, 'and keeps its error', rows[0].cells['sjs-tier'].error, 'InternalError: too much recursion');
    assert(logger, 'and its samples', rows[0].cells['sjs-tier'].samples.length, 1);
    assert(logger, 'so no ratio is made with it', summarizeColumns(rows, ['sjs-tier'], ['racket']).length, 0);
    assert(logger, 'a cell with a time and no error keeps its time', rows[0].cells.racket.seconds, 0.001);
  }
  {
    // Two programs of one class, ours against theirs; the interval comes from
    // each cell's own samples, resampled.
    const cell = (program, column, samples) => ({
      type: 'cell', program, workload: 'call', column, samples, seconds: median(samples)
    });
    const steady = rowsFromRecords([cell('fib', 'ours', [4, 4, 4]), cell('fib', 'theirs', [1, 1, 1]),
      cell('tak', 'ours', [9, 9, 9]), cell('tak', 'theirs', [1, 1, 1])]);
    const [fixed] = intervalsByClass(steady, ['ours'], ['theirs']);
    assert(logger, 'intervalsByClass: samples that all agree give an interval of the one value (sqrt(4*9))',
      [fixed.workload, fixed.low, fixed.high].map((x) => (typeof x === 'number' ? x.toFixed(6) : x)),
      ['call', '6.000000', '6.000000']);
    const noisy = rowsFromRecords([cell('fib', 'ours', [3, 4, 5]), cell('fib', 'theirs', [1, 1, 1]),
      cell('tak', 'ours', [8, 9, 10]), cell('tak', 'theirs', [1, 1, 1])]);
    const [spreadOut] = intervalsByClass(noisy, ['ours'], ['theirs']);
    const point = summarizeColumns(noisy, ['ours'], ['theirs'])[0].geometricMean;
    assert(logger, 'samples that disagree give an interval around the median, within the samples\' extremes',
      spreadOut.low < point && point < spreadOut.high && spreadOut.low >= Math.sqrt(3 * 8) - 1e-9
        && spreadOut.high <= Math.sqrt(5 * 10) + 1e-9, true);
    assert(logger, 'and the same interval each time, its resampling seeded',
      JSON.stringify(intervalsByClass(noisy, ['ours'], ['theirs'])), JSON.stringify([spreadOut]));
    const single = rowsFromRecords([cell('fib', 'ours', [4]), cell('fib', 'theirs', [1])]);
    assert(logger, 'a cell of one sample counts as its one value',
      [intervalsByClass(single, ['ours'], ['theirs'])[0].low, intervalsByClass(single, ['ours'], ['theirs'])[0].high],
      [4, 4]);
  }
}
