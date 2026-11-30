/**
 * @fileoverview Compiled code on a JavaScript stack smaller than V8's default.
 *
 * Compiled frames live on the JavaScript stack until a budget of it is spent,
 * and then move to the heap (`compiledStack` in
 * `src/core/interpreter/unwind.js`). A budget sized for one engine's stack
 * overflows a smaller one before it is spent: a Web Worker's in Chrome or
 * Firefox, or SpiderMonkey's shell, holds less than a page's main thread or
 * Node's. Node's own stack is made smaller here with `--stack-size`, in KB,
 * to stand for those: 500 is about half of V8's default, and a Worker's in
 * Chrome holds about half of what its page does. Each program is run built
 * ahead of time and under the tier, the two ways compiled code runs. The
 * interpreter, whose frames are on the heap, runs both at any size. Only Node
 * can be given a smaller stack, so these are Node-only.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import { spawnSync } from 'child_process';
import { assert } from '../harness/helpers.js';
import { runCli } from '../harness/cli_process.js';

/**
 * The stack Node is given, in KB.
 * @type {number}
 */
const SMALL_STACK = 500;

/**
 * `cpstak` (benchmarks/r7rs/src/cpstak.scm): tak in continuation-passing
 * style, every call a tail call, so that its chain of direct tail calls is as
 * long as the budget allows before it goes to the trampoline.
 * @type {string}
 */
const CPSTAK = `(import (scheme base) (scheme write))
(define (cpstak x y z)
  (define (tak x y z k)
    (if (not (< y x))
        (k z)
        (tak (- x 1) y z
             (lambda (v1)
               (tak (- y 1) z x
                    (lambda (v2)
                      (tak (- z 1) x y
                           (lambda (v3) (tak v1 v2 v3 k)))))))))
  (tak x y z (lambda (a) a)))
(write (cpstak 18 12 6))
(newline)`;

/**
 * A recursion that is not a tail call, a hundred thousand deep, so that its
 * frames have to move to the heap.
 * @type {string}
 */
const DEEP = `(import (scheme base) (scheme write))
(define (count-up n) (if (= n 0) '() (cons n (count-up (- n 1)))))
(write (length (count-up 100000)))
(newline)`;

/**
 * Runs the tests of compiled code on a small stack.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>} Resolves when every run has finished.
 */
export async function runSmallStackTests(logger) {
  if (typeof process === 'undefined') {
    logger.skip('Small stack tests (Node.js only)');
    return;
  }

  logger.title(`Compiled code on a ${SMALL_STACK} KB stack`);
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'scheme-js-small-stack-'));
  const nodeOptions = [`--stack-size=${SMALL_STACK}`];
  try {
    for (const [name, source, expected] of [['cpstak', CPSTAK, '7'], ['deep', DEEP, '100000']]) {
      const program = path.join(dir, `${name}.scm`);
      const built = path.join(dir, `${name}.mjs`);
      fs.writeFileSync(program, source);
      const build = await runCli(['--build', program, '-o', built]);
      assert(logger, `${name} builds`, build.status, 0);
      const ahead = spawnSync(process.execPath, [...nodeOptions, built], { encoding: 'utf8' });
      assert(logger, `${name} built ahead of time runs`, [ahead.status, ahead.stdout.trim(), ahead.stderr], [0, expected, '']);
      const [tier, interpreted] = await Promise.all([
        runCli([program], { nodeOptions }),
        runCli(['--no-compile', program], { nodeOptions })
      ]);
      assert(logger, `${name} under the tier runs`, [tier.status, tier.stdout.trim(), tier.stderr], [0, expected, '']);
      assert(logger, `${name} interpreted runs`, [interpreted.status, interpreted.stdout.trim()], [0, expected]);
    }
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
}
