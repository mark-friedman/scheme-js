// Times pages in Safari over WebDriver: serves a directory, opens each page
// in a window of its own, and polls its `globalThis.lines` (as the pages
// `profile_page.mjs` writes collect console.log) for the elapsed time.
//   node safari_time.mjs <root> <port> <rounds> <page under root>...
import { spawn } from 'node:child_process';
import path from 'node:path';
const [root, port, rounds, ...pages] = process.argv.slice(2);
const driverPort = 4900 + Math.floor(Math.random() * 90);
const base = `http://127.0.0.1:${driverPort}`;
const command = async (method, route, body) => {
  const r = await fetch(`${base}${route}`, { method, headers: { 'Content-Type': 'application/json' }, body: body === undefined ? undefined : JSON.stringify(body) });
  const j = await r.json().catch(() => ({}));
  if (!r.ok) throw new Error(`safaridriver: ${j.value?.message ?? r.status}`);
  return j.value;
};
const server = spawn('python3', ['-m', 'http.server', port, '--bind', '127.0.0.1', '--directory', root], { stdio: 'ignore' });
const driver = spawn('/usr/bin/safaridriver', ['-p', String(driverPort)], { stdio: 'ignore' });
let session = null;
try {
  for (let i = 0; i < 50; i++) { try { await command('GET', '/status'); break; } catch { await new Promise((r) => setTimeout(r, 100)); } }
  await new Promise((r) => setTimeout(r, 500));
  session = (await command('POST', '/session', { capabilities: { alwaysMatch: { browserName: 'safari' } } })).sessionId;
  for (let round = 0; round < Number(rounds); round++) {
    for (const page of pages) {
      await command('POST', `/session/${session}/url`, { url: `http://127.0.0.1:${port}/${page}` });
      let line = null;
      for (let i = 0; i < 600 && !line; i++) {
        await new Promise((r) => setTimeout(r, 500));
        const lines = await command('POST', `/session/${session}/execute/sync`, { script: 'return globalThis.lines || [];', args: [] });
        line = lines.find((l) => l.startsWith('Elapsed time'));
      }
      const hidden = await command('POST', `/session/${session}/execute/sync`, { script: 'return document.hidden;', args: [] });
      console.log(`${page} ${line ? line.split(' ')[2] : 'none'}${hidden ? ' (hidden)' : ''}`);
    }
  }
} finally {
  if (session) await command('DELETE', `/session/${session}`).catch(() => {});
  driver.kill('SIGKILL');
  server.kill('SIGKILL');
}
