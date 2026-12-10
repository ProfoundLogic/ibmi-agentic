'use strict';
// The launchers of options 14 and 15 fill the browser window: the iframe's
// bottom edge is the window's bottom edge, nothing around it scrolls, at
// five window sizes, on both Genie skin layouts (pls, Classic), through
// live resizes, the 480 px minimum and the Retry panel.  Runs
// tools/launcher-fit-check.js --stub (no trklog server, no IBM i) against
// the proxy emulator in headless Chromium; skipped when playwright-core or
// a Chromium is not installed.
const test = require('node:test');
const assert = require('node:assert');
const fs = require('node:fs');
const os = require('node:os');
const net = require('node:net');
const path = require('node:path');
const { spawn, spawnSync } = require('node:child_process');

const TOOLS = path.join(__dirname, '../tools');

function browserAvailable() {
  let core = null;
  for (const t of [process.env.PLAYWRIGHT_CORE, 'playwright-core', '/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core'].filter(Boolean)) {
    try { require.resolve(t); core = t; break; } catch (e) { /* next */ }
  }
  if (!core) return null;
  if (process.env.CHROME_PATH || process.env.CHROME) return core;
  const base = path.join(os.homedir(), '.cache/ms-playwright');
  const ok = fs.existsSync(base) && fs.readdirSync(base).some((d) => /^chromium-\d+$/.test(d) && fs.existsSync(path.join(base, d, 'chrome-linux64/chrome')));
  return ok ? core : null;
}

function freePort() {
  return new Promise((resolve, reject) => {
    const s = net.createServer();
    s.listen(0, '127.0.0.1', () => { const { port } = s.address(); s.close(() => resolve(port)); });
    s.on('error', reject);
  });
}

async function waitFor(url, ms) {
  const t0 = Date.now();
  while (Date.now() - t0 < ms) {
    try { const r = await fetch(url); if (r.status < 500) return; } catch (e) { /* not yet */ }
    await new Promise((r) => setTimeout(r, 100));
  }
  throw new Error('emulator did not start');
}

const core = browserAvailable();

test('launchers fill the browser window (geometry, both skins)', { skip: core ? false : 'playwright-core or Chromium not installed', timeout: 180000 }, async () => {
  const port = await freePort();
  const emu = spawn(process.execPath, [path.join(TOOLS, 'proxy-emulator.js'), '--port', String(port)], { stdio: 'ignore' });
  try {
    await waitFor(`http://127.0.0.1:${port}/profoundui/userdata/ui/tlloadnd/launch.css`, 10000);
    const r = spawnSync(process.execPath, [path.join(TOOLS, 'launcher-fit-check.js'), '--stub', '--emulator', `http://127.0.0.1:${port}`],
      { encoding: 'utf8', timeout: 170000, env: { ...process.env, PLAYWRIGHT_CORE: core } });
    const out = `${r.stdout || ''}${r.stderr || ''}`;
    const failed = out.split('\n').filter((l) => l.startsWith('FAIL'));
    assert.deepStrictEqual(failed, [], out.slice(-2000));
    assert.strictEqual(r.status, 0, out.slice(-2000));
    assert.match(out, /(\d+) of \1 checks passed/);
  } finally {
    emu.kill();
  }
});
