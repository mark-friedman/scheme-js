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
import os from 'os';
import path from 'path';

import {
  R7RS_DIR, assembleAhead, assembleEmbedded, assembleParts, assembleUpstream, buildInput, calibrate, importsOf,
  programGlue, withGlue, withoutImports, workingDirectory
} from '../../benchmarks/lib/r7rs_protocol.js';
import { R7RS_BENCHMARKS } from '../../benchmarks/r7rs/manifest.js';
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

  // === Glue: what a program needs that R7RS-small lacks ===

  {
    // A suite of one program, with glue for two Schemes, one copying from a
    // fetched reference.
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'r7rs-glue-'));
    try {
      const write = (file, text) => {
        fs.mkdirSync(path.dirname(path.join(dir, file)), { recursive: true });
        fs.writeFileSync(path.join(dir, file), text);
      };
      write('src/p.scm', ';; p\n(import (scheme base)\n        (scheme write))\n(define (run-benchmark) (display 1))\n');
      write('src/common.scm', ';; common\n');
      write('src/common-postlude.scm', ';; common postlude\n');
      write('src/X-prelude.scm', ';; the column\'s prelude\n');
      write('glue/p/a.scm', '(import (srfi 1))\n');
      write('glue/p/b.scm', '(define here 1)\n;;@reference ref lib/r.scm 1-1 3-4\n');
      write('glue/p/b-prelude.scm', ';; the program\'s prelude for b\n');
      write('downloads/ref/lib/r.scm', ';; notice\n(define skipped 0)\n(define (f x)\n  x)\n');

      assert(logger, 'a Scheme with no glue for the program gets none', programGlue('p', 'c', dir), '');
      assert(logger, 'nor does an assembly for no Scheme', programGlue('p', null, dir), '');
      assert(logger, 'glue that names lines of a reference has them copied in, and nothing else of it',
        programGlue('p', 'b', dir), '(define here 1)\n;; From ref, lib/r.scm:\n;; notice\n(define (f x)\n  x)\n');
      fs.rmSync(path.join(dir, 'downloads'), { recursive: true });
      let missing = null;
      try { programGlue('p', 'b', dir); } catch (e) { missing = e.message; }
      assert(logger, 'and a reference not fetched says how to fetch it',
        /fetch_references\.js/.test(missing ?? ''), true);

      assert(logger, 'glue goes after the import declaration, where R7RS allows another',
        withGlue('(import (scheme base))\n(define x 1)\n', '(import (srfi 1))'),
        '(import (scheme base))\n(import (srfi 1))\n(define x 1)\n');
      assert(logger, 'or first, in a program given without its imports',
        withGlue('(define x 1)\n', '(define y 2)'), '(define y 2)\n(define x 1)\n');

      const upstream = assembleUpstream('p', { prelude: 'X-prelude.scm' }, dir, 'a');
      assert(logger, 'as upstream assembles it, the glue follows the program\'s import declaration',
        upstream.indexOf('(import (srfi 1))') > upstream.indexOf('(scheme write))'), true);
      assert(logger, 'before its definitions',
        upstream.indexOf('(import (srfi 1))') < upstream.indexOf('(define (run-benchmark)'), true);
      write('downloads/ref/lib/r.scm', ';; notice\n(define skipped 0)\n(define (f x)\n  x)\n');
      const own = assembleUpstream('p', { prelude: 'X-prelude.scm', stripImports: true }, dir, 'b');
      assert(logger, 'a prelude of the program\'s own for a Scheme replaces the column\'s',
        own.startsWith(';; the program\'s prelude for b') && !own.includes('the column\'s prelude'), true);
      assert(logger, 'and with the imports removed, the glue is where they were',
        own.indexOf('(define here 1)') < own.indexOf('(define (run-benchmark)') && !own.includes('(import'), true);
      const { prelude, body } = assembleParts('p', '', 1, 'scheme-js-4', dir, 'a');
      assert(logger, 'run by our interpreter, the glue ends the prelude, before the program, which counts it imported',
        prelude.trimEnd().endsWith('(import (srfi 1))') && !body.includes('(srfi 1)'), true);
      const ahead = assembleAhead('p', '', 1, 'scheme-js-4-ahead', dir, { scheme: 'a' });
      assert(logger, 'built ahead of time, it follows the import declaration',
        ahead.indexOf('(import (srfi 1))') > ahead.indexOf('(scheme write))')
          && ahead.indexOf('(import (srfi 1))') < ahead.indexOf('%bench-input'), true);
      const embedded = assembleEmbedded('p', '', 1, ';; the embedded prelude', dir, 'a');
      assert(logger, 'given its input as data, it follows the column\'s prelude',
        embedded.startsWith(';; the embedded prelude\n(import (srfi 1))'), true);
      assert(logger, 'and a program with no glue is assembled as before',
        assembleUpstream('p', { prelude: 'X-prelude.scm' }, dir, 'c').includes('(srfi 1)'), false);
    } finally {
      fs.rmSync(dir, { recursive: true, force: true });
    }
  }

  {
    const chez = assembleUpstream('sjscompiler',
      { prelude: 'Petite-Chez-prelude.scm', postlude: 'Petite-Chez-postlude.scm', stripImports: true },
      R7RS_DIR, 'chez');
    assert(logger, 'sjscompiler under Chez has the prelude of its own, with R7RS records',
      chez.startsWith(';;; chez-prelude.scm'), true);
    assert(logger, 'and its glue',
      chez.includes(';;; chez.scm -- what sjscompiler.scm needs'), true);
    assert(logger, 'and every other column Scheme-JS\'s glue',
      assembleParts('sjscompiler', null, 1, 'scheme-js-4').prelude.includes('(only (srfi 151)'), true);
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
    // The correctness pass runs a program interpreted and compiled at once:
    // sharing a directory, one run deleted a file the other had just seen.
    const apart = workingDirectory('slatex', R7RS_DIR, 'compiled');
    assert(logger, 'a run beside another of the same program has a directory apart',
      apart, path.join(R7RS_DIR, 'outputs', 'slatex-compiled'));
    assert(logger, 'with the inputs linked into it as well',
      fs.existsSync(path.join(apart, 'inputs', 'slatex-data', 'test.tex')), true);
    assert(logger, 'but one that writes no files still runs from the root',
      workingDirectory('fib', R7RS_DIR, 'compiled'), R7RS_DIR);
  }

  // === Calibration from a hint ===

  {
    const counts = [];
    const result = calibrate((count) => { counts.push(count); return { seconds: count * 0.01 }; }, 1.0, null, 4, 40);
    assert(logger, 'calibration starts at the count it is given', counts[0], 40);
    assert(logger, 'and goes on from there to one long enough', result.count, 100);
    assert(logger, 'reporting the time per iteration', Math.abs(result.seconds - 0.01) < 1e-12, true);
  }

  // === Calibration of a program far faster than its clock ===

  {
    // Racket's `deriv` on 2026-12-05: 1e-7 s an iteration on a millisecond
    // clock reads zero up to 10,000 iterations. Doubling from a zero ran out
    // of rounds at 8,000, three ticks of the clock.
    const counts = [];
    const result = calibrate((count) => {
      counts.push(count);
      return { seconds: Math.floor(count * 1e-7 * 1000) / 1000 };
    }, 1.0, null, 4, 1);
    assert(logger, 'a zero reading grows the count tenfold', counts.slice(0, 3), [1, 1000, 10000]);
    assert(logger, 'and calibration ends at a count long enough for the clock',
      result.result.seconds >= 0.5, true);
    assert(logger, 'measuring the time per iteration', Math.abs(result.seconds - 1e-7) < 1e-9, true);
  }

  // === A program that ignores its count ===

  {
    // `equal` takes 0.45 s whatever count it is given; scaling the count
    // would divide that by a count it never repeated.
    const counts = [];
    const result = calibrate((count) => { counts.push(count); return { seconds: 0.45 }; }, 1.0, null, 0, 1);
    assert(logger, 'with no rounds, calibration runs once, at one', counts, [1]);
    assert(logger, 'and the run is the time', result.seconds, 0.45);
    const equal = R7RS_BENCHMARKS.find((b) => b.name === 'equal');
    assert(logger, 'equal is marked as ignoring its count', equal.ignoresCount, true);
  }
}
