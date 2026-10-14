/**
 * Tests of `sjscompiler`, the canonical suite's program made of this
 * implementation's own compiler (`benchmarks/r7rs/sjscompiler/make.scm`):
 * that the program, its corpus, its expected answer and every Scheme's glue
 * are what the compiler makes now, and that every column that runs it has its
 * Scheme's glue. Whether it runs, and answers right, the correctness tests
 * see (`tests/programs/`), which run every program of the suite in both
 * tiers. Node only: it runs the CLI.
 */

import fs from 'fs';
import path from 'path';
import { spawnSync } from 'child_process';

import { COLUMNS } from '../../benchmarks/lib/r7rs_columns.js';
import { R7RS_DIR, importsOf, programSource } from '../../benchmarks/lib/r7rs_protocol.js';
import { assert } from '../harness/helpers.js';

/**
 * Runs the tests.
 * @param {Object} logger - Test logger.
 */
export function runSjscompilerTests(logger) {
  logger.title('Running sjscompiler tests...');

  const root = path.join(R7RS_DIR, '..', '..');
  const checked = spawnSync(process.execPath,
    ['repl.js', '-I', 'scripts/lib', 'benchmarks/r7rs/sjscompiler/make.scm', '--check'],
    { cwd: root, encoding: 'utf8', timeout: 300000 });
  const said = `${checked.stdout ?? ''}${checked.stderr ?? ''}`.trim().split('\n');
  assert(logger, 'the program, its corpus and its glue are what the compiler makes now',
    `${checked.status}: ${said[said.length - 1]}`, '0: sjscompiler is current');

  assert(logger, 'the program imports only R7RS-small, the rest coming from glue',
    importsOf(programSource('sjscompiler')).match(/\([a-z-]+ [a-z-]+\)/g)
      .every((library) => library.startsWith('(scheme ')), true);

  // A column with no glue would run the program with SRFI procedures unbound.
  const glueless = COLUMNS.filter((c) => c.scheme)
    .filter((c) => !fs.existsSync(path.join(R7RS_DIR, 'glue', 'sjscompiler', `${c.scheme}.scm`)))
    .map((c) => c.name);
  assert(logger, 'every column but plain JavaScript names a Scheme with glue for it', glueless, []);
  assert(logger, 'plain JavaScript runs no program but its own kernels',
    COLUMNS.filter((c) => !c.scheme).map((c) => c.name), ['plain-js']);
}
