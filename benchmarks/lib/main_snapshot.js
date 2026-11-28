/**
 * A copy of another branch's source tree, for measuring its interpreter beside
 * this one's: by default `main`, the interpreter as it was before the compiler
 * effort (`r7rs_main_worker.js`).
 *
 * The copy is `git archive` of the branch's commit, extracted into the
 * system's temporary directory under a name that carries the commit, and
 * reused for a day while the branch stays at that commit. Nothing is built: `main`'s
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
 * The age past which a copy is made afresh, in milliseconds. macOS clears old
 * files out of its temporary directory each night: at 03:35 during the
 * 2026-11-27 stocktake it emptied a copy made days before, and every later
 * program under `main` failed to load its interpreter. A copy no older than a
 * day, its files dated when it was made (`tar -m`) rather than at the commit,
 * outlasts a run of a day.
 */
const FRESH_MS = 24 * 60 * 60 * 1000;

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
  const complete = path.join(dir, COMPLETE);
  if (!fs.existsSync(complete) || Date.now() - fs.statSync(complete).mtimeMs > FRESH_MS) {
    fs.rmSync(dir, { recursive: true, force: true });
    fs.mkdirSync(dir, { recursive: true });
    execSync(`git archive ${commit} | tar -xm -C "${dir}"`, { cwd: ROOT, stdio: 'pipe' });
    fs.writeFileSync(complete, `${commit}\n`);
  }
  return { dir, commit };
}
