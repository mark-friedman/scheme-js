// Runs a micro benchmark script inside Safari over WebDriver and prints what
// it reports. The script reports through `out(line)`.
import { spawn } from 'node:child_process';
import fs from 'node:fs';
const file = process.argv[2];
const code = fs.readFileSync(file, 'utf8');
const port = 4472;
const driver = spawn('/usr/bin/safaridriver', ['-p', String(port)], { stdio: 'ignore' });
const call = async (method, path, body) => {
  const r = await fetch(`http://127.0.0.1:${port}${path}`, { method, headers: { 'content-type': 'application/json' }, body: body && JSON.stringify(body) });
  const j = await r.json();
  if (!r.ok) throw new Error(JSON.stringify(j.value).slice(0, 300));
  return j.value;
};
let session = null;
try {
  for (let i = 0; i < 40; i++) { try { await fetch(`http://127.0.0.1:${port}/status`); break; } catch { await new Promise((r) => setTimeout(r, 250)); } }
  session = await call('POST', '/session', { capabilities: { alwaysMatch: { browserName: 'safari' } } });
  const id = session.sessionId;
  await call('POST', `/session/${id}/timeouts`, { script: 300000 });
  await call('POST', `/session/${id}/url`, { url: 'about:blank' });
  const lines = await call('POST', `/session/${id}/execute/sync`, {
    script: `const lines = []; const print = (s) => lines.push(String(s));\n${code}\nreturn lines;`, args: [] });
  for (const l of lines) console.log(l);
} catch (e) {
  console.log('error', e.message);
} finally {
  if (session) await call('DELETE', `/session/${session.sessionId}`).catch(() => {});
  driver.kill();
}
