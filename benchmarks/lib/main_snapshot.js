/**
 * A copy of another branch's source tree, for measuring its interpreter beside
 * this one's: by default `main`, the interpreter as it was before the compiler
 * effort (`r7rs_main_worker.js`).
 *
 * The copy is `git archive` of the branch's commit, extracted once into the
 * system's temporary directory under a name that carries the commit, and
 * reused while the branch stays at that commit. Nothing is built: `main`'s
 * interpreter is plain ES modules that import only Node's own.
 */

import { execFileSync, execSync } from 'child_process';
import fs from 'fs';
import os from 'os';
import path from 'path';
import { fileURLToPath } from 'url';

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), '..', '..');

/** The file written once a copy is complete, so a half-made one is not used. */
const COMPLETE = '.complete';

/**
 * A branch's source tree, extracted if it is not already.
 * @param {string} [ref] - The branch or commit.
 * @param {string|null} [given] - A directory to use instead, already holding
 *   the tree, as `--main-src` names one.
 * @returns {{dir: string, commit: (string|null)}} Where the tree is, and the
 *   commit it is of, when it was extracted here.
 */
export function ensureSnapshot(ref = 'main', given = null) {
  if (given !== null) return { dir: path.resolve(given), commit: null };
  const commit = execFileSync('git', ['rev-parse', '--verify', `${ref}^{commit}`],
    { cwd: ROOT, encoding: 'utf8' }).trim();
  const dir = path.join(os.tmpdir(), `scheme-js-${ref.replace(/[^\w-]/g, '_')}-${commit.slice(0, 12)}`);
  if (!fs.existsSync(path.join(dir, COMPLETE))) {
    fs.mkdirSync(dir, { recursive: true });
    execSync(`git archive ${commit} | tar -x -C "${dir}"`, { cwd: ROOT, stdio: 'pipe' });
    fs.writeFileSync(path.join(dir, COMPLETE), `${commit}\n`);
  }
  return { dir, commit };
}
