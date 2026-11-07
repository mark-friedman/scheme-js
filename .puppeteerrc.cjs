/**
 * @fileoverview The Chrome the tests drive with Puppeteer. Pinned past the one
 * Puppeteer 24.39 carries (146), because DevTools before 157 reads a source
 * map's scopes in an older draft of ECMA-426's scopes proposal, and drops a
 * map written in the current one (`src/compiler/sourcemap.scm`).
 * `npx @puppeteer/browsers install chrome@157.0.8103.38 --path ~/.cache/puppeteer`
 * installs it.
 */
module.exports = {
  chrome: { version: '157.0.8103.38' },
};
