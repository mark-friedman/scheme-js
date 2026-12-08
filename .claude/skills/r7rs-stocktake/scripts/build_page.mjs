#!/usr/bin/env node
/**
 * Builds the stocktake's standalone page: the charts page (`../assets/page.html`, the same page
 * the dashboard runs) inside the standalone shell (`../assets/shell.html`, which defines the
 * colours for light and dark, loads d3 from cdnjs and stands in for the dashboard's `dash`
 * interface), with the data `export_datasets.mjs` wrote embedded, `history.csv` among them where it
 * wrote one.
 *
 * Usage:
 *   node build_page.mjs DATA_DIR OUT.html [RECORDS_NAME]
 * RECORDS_NAME is the records file the page says its data come from; by default OUT's name with
 * `.jsonl` in place of `.html`.
 */

import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

const here = path.dirname(fileURLToPath(import.meta.url));
const [dataDir, out, recordsName] = process.argv.slice(2);
if (!dataDir || !out) {
  console.error('usage: node build_page.mjs DATA_DIR OUT.html [RECORDS_NAME]');
  process.exit(2);
}
const read = (file) => fs.readFileSync(path.join(dataDir, file), 'utf8');
const setup = JSON.parse(read('setup.json'));
const data = { times: read('times.csv'), outcomes: read('outcomes.csv'), columns: read('columns.csv'), setup };
if (fs.existsSync(path.join(dataDir, 'history.csv'))) data.history = read('history.csv');
const measured = setup.find((r) => r.key === 'measured')?.value ?? '';
const shell = fs.readFileSync(path.join(here, '..', 'assets', 'shell.html'), 'utf8');
const page = fs.readFileSync(path.join(here, '..', 'assets', 'page.html'), 'utf8');
// Each placeholder is replaced by a function, so a `$` in the data is not read as a pattern.
const html = shell
  .replace('__TITLE__', () => 'Scheme-JS Benchmark Stocktake')
  .replace('__MEASURED__', () => measured)
  .replace('__RECORDS__', () => recordsName ?? path.basename(out).replace(/\.html$/, '.jsonl'))
  .replace('__DATA__', () => JSON.stringify(data))
  .replace('__PAGE__', () => page);
fs.writeFileSync(out, html);
console.log(`${out}: ${(Buffer.byteLength(html) / 1024).toFixed(0)} KB`);
