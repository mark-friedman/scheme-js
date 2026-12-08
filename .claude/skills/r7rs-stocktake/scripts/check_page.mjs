#!/usr/bin/env node
/**
 * Checks a stocktake page as a reader opens it, in headless Chrome: reports every console error,
 * how many bars and lines the two main charts drew, how many lines the two charts of Scheme-JS
 * over time drew where the page has its history, and the takeaway as it reads, and saves
 * full-page screenshots in light and dark to look at. Run it from the repository's root, whose
 * node_modules has puppeteer.
 *
 * It runs Chrome's headless shell, which puppeteer installs beside Chrome: in a sandboxed session,
 * full headless Chrome was seen to hang taking a screenshot that the shell took in seconds. Every
 * step has a time limit, so a page that never settles fails the check rather than stalling it.
 *
 * Usage:
 *   node .claude/skills/r7rs-stocktake/scripts/check_page.mjs PAGE.html SCREENSHOT_PREFIX
 */

import path from 'path';
import { pathToFileURL } from 'url';

const [file, prefix] = process.argv.slice(2);
if (!file || !prefix) {
  console.error('usage: node check_page.mjs PAGE.html SCREENSHOT_PREFIX');
  process.exit(2);
}
const { default: puppeteer } = await import(pathToFileURL(path.resolve('node_modules/puppeteer/lib/esm/puppeteer/puppeteer.js')).href);
const LIMIT_MS = 60000;
const watchdog = setTimeout(() => {
  console.log(`no result within ${(3 * LIMIT_MS) / 1000} s: the page did not settle, or Chrome hung`);
  process.exit(1);
}, 3 * LIMIT_MS);
const browser = await puppeteer.launch({ headless: true, protocolTimeout: LIMIT_MS });
const page = await browser.newPage();
page.setDefaultTimeout(LIMIT_MS);
let errors = 0;
page.on('console', (m) => { if (m.type() === 'error') { errors++; console.log('console error:', m.text()); } });
page.on('pageerror', (e) => { errors++; console.log('page error:', e.message); });
for (const scheme of ['light', 'dark']) {
  await page.emulateMediaFeatures([{ name: 'prefers-color-scheme', value: scheme }]);
  await page.setViewport({ width: 1280, height: 900 });
  await page.goto(pathToFileURL(path.resolve(file)).href, { waitUntil: 'networkidle0', timeout: LIMIT_MS });
  await new Promise((r) => setTimeout(r, 500));
  await page.screenshot({ path: `${prefix}-${scheme}.png`, fullPage: true });
}
const bars = await page.$$eval('#standing-chart rect', (r) => r.length);
const lines = await page.$$eval('#progression-chart path', (r) => r.length);
const withHistory = await page.$eval('#history', (el) => !el.hidden);
const historyLines = await page.$$eval('#history .sx-history-line', (r) => r.length);
const takeaway = await page.$eval('#takeaway', (el) => el.textContent.replace(/\s+/g, ' ').trim());
await browser.close();
clearTimeout(watchdog);
console.log(`bars drawn: ${bars}; class lines drawn: ${lines}; `
  + `${withHistory ? `lines over time drawn: ${historyLines}` : 'no history'}; console errors: ${errors}`);
console.log(`takeaway: ${takeaway}`);
console.log(`screenshots: ${prefix}-light.png, ${prefix}-dark.png`);
process.exitCode = errors > 0 || bars === 0 || lines === 0 || (withHistory && historyLines === 0) ? 1 : 0;
