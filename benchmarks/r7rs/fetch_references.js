/**
 * Fetches the reference implementations a program of the suite needs
 * (`references.json`): other people's code, under their licenses, kept out of
 * this repository and recorded instead, each a GitHub repository pinned to a
 * commit. A glue file of the suite (`glue/<program>/<scheme>.scm`) names lines
 * of one with `;;@reference`, and the harness copies them in
 * (`programGlue` in `benchmarks/lib/r7rs_protocol.js`). A source already
 * fetched is left alone.
 *
 * Usage: node benchmarks/r7rs/fetch_references.js
 * Fetches into `benchmarks/r7rs/downloads/`, which git ignores.
 */

import fs from 'fs';
import path from 'path';
import { execFileSync } from 'child_process';
import { fileURLToPath } from 'url';

const here = path.dirname(fileURLToPath(import.meta.url));

/**
 * Where the references are fetched to.
 * @type {string}
 */
export const REFERENCE_DOWNLOADS = path.join(here, 'downloads');

/**
 * The references, as `references.json` records them.
 * @returns {Array<Object>}
 */
export function referenceSources() {
  return JSON.parse(fs.readFileSync(path.join(here, 'references.json'), 'utf8')).sources;
}

/**
 * Checks out one repository at its recorded commit, fetching only that commit.
 * @param {Object} source - An entry of `references.json`.
 * @param {string} dir - Where to put it.
 */
function fetchGit(source, dir) {
  fs.mkdirSync(dir, { recursive: true });
  const git = (...args) => execFileSync('git', args, { cwd: dir, stdio: 'pipe' });
  git('init', '-q');
  git('fetch', '-q', '--depth', '1', source.url, source.commit);
  git('checkout', '-q', 'FETCH_HEAD');
}

/**
 * Fetches every reference not already fetched.
 */
function main() {
  for (const source of referenceSources()) {
    const dir = path.join(REFERENCE_DOWNLOADS, source.name);
    if (fs.existsSync(dir)) continue;
    process.stdout.write(`${source.name} ... `);
    try {
      fetchGit(source, dir);
      console.log('ok');
    } catch (e) {
      fs.rmSync(dir, { recursive: true, force: true });
      console.log(`failed: ${e.message}`);
      process.exitCode = 1;
    }
  }
}

if (process.argv[1] && fileURLToPath(import.meta.url) === path.resolve(process.argv[1])) main();
