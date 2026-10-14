#!/usr/bin/env node
/**
 * Checks a stocktake page as a reader opens it, in headless Chrome: reports every console error,
 * how many bars and lines the two main charts drew, and the takeaway as it reads, and saves
 * full-page screenshots in light and dark to look at. Run it from the repository's root, whose
 * node_modules has puppeteer.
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
const browser = await puppeteer.launch({ headless: true });
const page = await browser.newPage();
let errors = 0;
page.on('console', (m) => { if (m.type() === 'error') { errors++; console.log('console error:', m.text()); } });
page.on('pageerror', (e) => { errors++; console.log('page error:', e.message); });
for (const scheme of ['light', 'dark']) {
  await page.emulateMediaFeatures([{ name: 'prefers-color-scheme', value: scheme }]);
  await page.setViewport({ width: 1280, height: 900 });
  await page.goto(pathToFileURL(path.resolve(file)).href, { waitUntil: 'networkidle0' });
  await new Promise((r) => setTimeout(r, 500));
  await page.screenshot({ path: `${prefix}-${scheme}.png`, fullPage: true });
}
const bars = await page.$$eval('#standing-chart rect', (r) => r.length);
const lines = await page.$$eval('#progression-chart path', (r) => r.length);
const takeaway = await page.$eval('#takeaway', (el) => el.textContent.replace(/\s+/g, ' ').trim());
await browser.close();
console.log(`bars drawn: ${bars}; class lines drawn: ${lines}; console errors: ${errors}`);
console.log(`takeaway: ${takeaway}`);
console.log(`screenshots: ${prefix}-light.png, ${prefix}-dark.png`);
process.exitCode = errors > 0 || bars === 0 || lines === 0 ? 1 : 0;
