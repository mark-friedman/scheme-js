/**
 * Unit tests for assembling the canonical R7RS suite's runs
 * (`benchmarks/lib/r7rs_protocol.js`): the program each implementation is
 * given, and the count calibration starts from.
 *
 * Every implementation must run the same program at the same size; a run
 * assembled wrongly -- an input that drifts from the manifest's, a count the
 * built program ignores, an import left where an implementation cannot take
 * one -- would measure something else and still print a time. Node only: the
 * suite is read from disk.
 */

import fs from 'fs';
import path from 'path';

import {
  R7RS_DIR, assembleAhead, assembleEmbedded, assembleUpstream, buildInput, calibrate, importsOf, withoutImports,
  workingDirectory
} from '../../benchmarks/lib/r7rs_protocol.js';
import { assert } from '../harness/helpers.js';

/**
 * Runs the protocol tests.
 * @param {Object} logger - Test logger.
 */
export function runR7rsProtocolTests(logger) {
  logger.title('Running R7RS protocol tests...');

  // === Imports ===

  {
    const source = '; comment\n(import (scheme base)\n        (scheme write))\n\n(define x 1)\n';
    assert(logger, 'importsOf finds an import declaration over several lines',
      importsOf(source), '(import (scheme base)\n        (scheme write))\n');
    assert(logger, 'withoutImports removes it and keeps the rest',
      withoutImports(source).includes('(import'), false);
    assert(logger, 'withoutImports keeps the definitions', withoutImports(source).includes('(define x 1)'), true);
  }

  // === Built ahead of time, the count from the environment ===

  {
    const text = assembleAhead('fib', '25\n75025', 1, 'scheme-js-4-ahead', undefined, { countFromEnvironment: true });
    assert(logger, 'a built program reads its count from R7RS_COUNT',
      text.includes('(string->number (%bench-getenv "R7RS_COUNT"))'), true);
    assert(logger, 'from process-context, imported under a name of its own',
      text.includes('(get-environment-variable %bench-getenv)'), true);
    assert(logger, 'and keeps the rest of its input as data',
      text.includes("(cdr '(1\n25\n75025\n\n))"), true);
    assert(logger, 'a built program is read with dot notation off, as the interpreter reads it',
      text.includes('#!no-dot-notation'), true);
    assert(logger, 'with its own imports first',
      text.startsWith('(import (scheme base) (scheme read) (scheme write) (scheme time))'), true);
    const fixed = assembleAhead('fib', '25\n75025', 7, 'scheme-js-4-ahead');
    assert(logger, 'without countFromEnvironment, the count is written in', fixed.includes("'(7\n25\n75025"), true);
    assert(logger, 'and nothing is read from the environment', fixed.includes('R7RS_COUNT'), false);
  }

  // === Given as data, after a prelude of ours ===

  {
    const text = assembleEmbedded('fib', '25\n75025', 3, '(define (this-scheme-implementation-name) "x")');
    assert(logger, 'the prelude comes first', text.startsWith('(define (this-scheme-implementation-name) "x")'), true);
    assert(logger, 'the input is the one buildInput makes, as data',
      text.includes(`(define %bench-input '(${buildInput('fib', '25\n75025', 3)}\n))`), true);
    assert(logger, 'the program is given without its imports', text.includes('(import (scheme'), false);
    assert(logger, 'and run', text.trimEnd().endsWith('(run-benchmark)'), true);
  }

  // === As upstream assembles it ===

  {
    const chibi = assembleUpstream('fib', { prelude: 'Chibi-prelude.scm', postlude: 'Chibi-postlude.scm' });
    const order = ['(import (only (chibi ast) chibi-version))', '(define (fib n)', '(define (run-r7rs-benchmark',
      '(string-append "chibi-" chibi-version)'].map((part) => chibi.indexOf(part));
    assert(logger, 'prelude, program, common.scm, postlude and the shared postlude, in that order',
      order.every((at, i) => at >= 0 && (i === 0 || at > order[i - 1])) && chibi.trimEnd().endsWith('(run-benchmark)'),
      true);
    assert(logger, 'with the program\'s imports kept', chibi.includes('(import (scheme base) (scheme read)'), true);
    const petite = assembleUpstream('fib',
      { prelude: 'Petite-Chez-prelude.scm', postlude: 'Petite-Chez-postlude.scm', stripImports: true });
    assert(logger, 'or removed, for a Scheme upstream gives them without',
      petite.includes('(import (scheme base)'), false);
    const kawa = assembleUpstream('fib', { ownPrelude: 'Kawa-prelude.scm' });
    const own = fs.readFileSync(path.join(R7RS_DIR, 'preludes', 'Kawa-prelude.scm'), 'utf8');
    assert(logger, 'a prelude of ours, from preludes/, takes the place of upstream\'s', kawa.startsWith(own), true);
    assert(logger, 'the rest as upstream assembles it, imports kept',
      kawa.includes('(import (scheme base) (scheme read)') && kawa.trimEnd().endsWith('(run-benchmark)'), true);
  }

  // === Where a program runs ===

  assert(logger, 'a program runs in the suite\'s directory, whose data it opens by relative paths',
    workingDirectory('fib'), R7RS_DIR);
  {
    const own = workingDirectory('slatex');
    assert(logger, 'one that writes files runs in a directory of its own, under outputs/, which git ignores',
      own, path.join(R7RS_DIR, 'outputs', 'slatex'));
    assert(logger, 'with the suite\'s inputs/ linked into it, so its paths mean what they do from the root',
      fs.existsSync(path.join(own, 'inputs', 'slatex-data', 'test.tex')), true);
    assert(logger, 'and asking again finds it made', workingDirectory('slatex'), own);
  }

  // === Calibration from a hint ===

  {
    const counts = [];
    const result = calibrate((count) => { counts.push(count); return { seconds: count * 0.01 }; }, 1.0, null, 4, 40);
    assert(logger, 'calibration starts at the count it is given', counts[0], 40);
    assert(logger, 'and goes on from there to one long enough', result.count, 100);
    assert(logger, 'reporting the time per iteration', Math.abs(result.seconds - 0.01) < 1e-12, true);
  }
}
