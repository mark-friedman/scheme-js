/**
 * The CLI's `--debug-system`: the system's own Scheme open to the program's
 * debugger.
 *
 * Without it, the shipped libraries are restored from their prebuilt tables,
 * compiled code with no closures or spans to stop at, and the compiler runs
 * apart from the program, on an interpreter of its own: a breakpoint set in
 * one of their files never fires, and a step passes over their code. With
 * it, each loads from its source, its table installed over the closures it
 * made, which run compiled until the debugger asks for them; the compiler
 * too, its calls from the tier applied in the program's run
 * (docs/debugging_system_scheme_2026-11-27.md). The debugger's own Scheme
 * stays out either way, so that stepping never enters the code that steps.
 *
 * These run `repl.js` in a child process with its input piped, each line
 * written once the REPL has answered the one before, so they are Node-only.
 */

import fs from 'fs';
import { fileURLToPath } from 'url';
import { assert } from '../harness/helpers.js';
import { runCli, atEachPrompt, outputOf } from '../harness/cli_process.js';

/**
 * The line of a file holding the first line after a definition's opening
 * that contains a text, so that a test names a place in the system's own
 * Scheme that moves with the file.
 * @param {string} file - The file, relative to the repository's root.
 * @param {string} definition - The definition's opening, `(define (map`.
 * @param {string} [text] - What the line holds; the definition's next line by
 *   default.
 * @returns {number} The line, from one.
 */
function lineOf(file, definition, text) {
  const lines = fs.readFileSync(fileURLToPath(new URL(`../../${file}`, import.meta.url)), 'utf8').split('\n');
  const start = lines.findIndex((line) => line.startsWith(definition));
  const found = lines.findIndex((line, i) => i > start && (text === undefined || line.includes(text)));
  return found + 1;
}

/**
 * Runs the tests of `--debug-system`.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>} Resolves when the runs have finished.
 */
export async function runCliDebugSystemTests(logger) {
  if (typeof process === 'undefined') {
    logger.skip('CLI --debug-system tests (Node.js only)');
    return;
  }

  // In `map`, the line of its loop's `cons`, which runs once for each element.
  const mapLine = lineOf('src/core/scheme/list.scm', '(define (map ', '(cons (proc (car l))');
  // The first line of `map`'s body.
  const mapBody = lineOf('src/core/scheme/list.scm', '(define (map ');
  // The first line of the body of `compile-closure`, which the tier calls to
  // compile a procedure whose calls have run out.
  const compileLine = lineOf('src/compiler/driver.scm', '(define (compile-closure ');

  logger.title('CLI - --debug-system: the shipped libraries');
  {
    const run = await runCli(['--debug-system'], {
      onOutput: atEachPrompt([
        ':debug on',
        `:break list.scm ${mapLine}`,
        '(map (lambda (x) (* x 2)) (list 1))',
        ':bt',
        ':unbreak bp-1',
        ':c'
      ])
    });
    const { stdout } = run;
    const answered = (text) => (stdout.includes(text) ? true : outputOf(run));
    assert(logger, 'a breakpoint in list.scm is set with no warning',
      stdout.includes(`set at list.scm:${mapLine}`) && !stdout.includes('Warning') ? true : outputOf(run), true);
    assert(logger, 'and fires when the program calls map',
      answered(`Paused: breakpoint bp-1 hit at list.scm:${mapLine}`), true);
    assert(logger, 'the stack shows the frame there, in its file', /#0 \S+ at list\.scm:\d+/.test(stdout) ? true : outputOf(run), true);
    assert(logger, 'and the program runs on to its result', answered(';; Continuing...\n(2)\n'), true);
  }
  {
    const run = await runCli(['--debug-system'], {
      onOutput: atEachPrompt([
        '(define (g l) (pause #f #f "before map") (map car l))',
        ':debug on',
        '(g (list (list 1)))',
        ':s',
        ':s',
        ':c'
      ])
    });
    const { stdout } = run;
    assert(logger, 'a step into a call of map enters it',
      stdout.includes(`Paused: step complete at list.scm:${mapBody}`) ? true : outputOf(run), true);
    assert(logger, 'and the program runs on to its result', stdout.includes(';; Continuing...\n(1)\n') ? true : outputOf(run), true);
    assert(logger, 'the debugger\'s own code is never stepped', stdout.includes('debugger.scm') ? outputOf(run) : true, true);
  }

  logger.title('CLI - --debug-system: the compiler');
  {
    const run = await runCli(['--debug-system'], {
      onOutput: atEachPrompt([
        ':debug on',
        `:break driver.scm ${compileLine}`,
        '(define (f x) (+ x 1))',
        '(f 1)',
        '(f 2)',
        ':bt',
        ':unbreak bp-1',
        ':c',
        '(procedure? (js-ref f "compiled"))'
      ])
    });
    const { stdout } = run;
    const answered = (text) => (stdout.includes(text) ? true : outputOf(run));
    assert(logger, 'a breakpoint in driver.scm fires when the tier compiles a procedure of the program',
      answered(`Paused: breakpoint bp-1 hit at driver.scm:${compileLine}`), true);
    assert(logger, 'paused in compile-closure', answered('compile-closure at driver.scm'), true);
    assert(logger, 'resumed, the compile finishes and the call answers', answered(';; Continuing...\n3\n'), true);
    assert(logger, 'and the procedure runs compiled from then on', answered('> #t\n'), true);
  }

  logger.title('CLI - without --debug-system');
  {
    const run = await runCli([], {
      onOutput: atEachPrompt([
        ':debug on',
        `:break list.scm ${mapLine}`,
        '(map (lambda (x) (* x 2)) (list 1))',
        `:break driver.scm ${compileLine}`,
        '(define (f x) (+ x 1))',
        '(f 1)',
        '(f 2)',
        '(define (g l) (pause #f #f "before map") (map car l))',
        '(g (list (list 1)))',
        ':s',
        ':s'
      ])
    });
    const { stdout } = run;
    assert(logger, 'a breakpoint in list.scm is said to be in compiled code',
      stdout.includes("inside compiled procedure 'map'") ? true : outputOf(run), true);
    assert(logger, 'and does not fire', stdout.includes('hit at list.scm') ? outputOf(run) : true, true);
    assert(logger, 'nor does one in driver.scm, the compile going on beside the program',
      !stdout.includes('hit at driver.scm') && stdout.includes('> 3\n') ? true : outputOf(run), true);
    assert(logger, 'and a step passes over the call of map',
      !stdout.includes('complete at list.scm') && stdout.includes('\n(1)\n') ? true : outputOf(run), true);
  }
}

export default runCliDebugSystemTests;
