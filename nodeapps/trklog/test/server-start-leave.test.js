'use strict';
// A client that leaves before the first screen must not leave its session
// behind.  The server runs as a child process with a fake `ssh` first in
// PATH: the fake bridge never sends its ready line, so the start request
// hangs exactly where a slow sign-on would, and the test aborts it.

const test = require('node:test');
const assert = require('node:assert');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const net = require('node:net');
const { spawn } = require('node:child_process');

const SERVER = path.join(__dirname, '..', 'server.js');

function freePort() {
  return new Promise((resolve, reject) => {
    const srv = net.createServer();
    srv.on('error', reject);
    srv.listen(0, '127.0.0.1', () => { const { port } = srv.address(); srv.close(() => resolve(port)); });
  });
}

const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

async function waitFor(what, fn, ms = 8000) {
  const until = Date.now() + ms;
  let last;
  while (Date.now() < until) {
    last = await fn();
    if (last) return last;
    await sleep(50);
  }
  assert.fail('timed out waiting for ' + what);
}

test('a start request abandoned before the first screen ends its session and bridge', async (t) => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'trklog-leave-'));
  const log = path.join(dir, 'bridge.log');
  // Fake ssh: records that it started, never says ready, exits once its
  // stdin is closed (which is what Bridge.close does first).
  fs.writeFileSync(path.join(dir, 'ssh'), [
    '#!' + process.execPath,
    "const fs = require('fs');",
    `const log = ${JSON.stringify(log)};`,
    "fs.appendFileSync(log, 'started ' + process.pid + '\\n');",
    "process.stdin.resume();",
    "process.stdin.on('end', () => { fs.appendFileSync(log, 'closed\\n'); process.exit(0); });",
    "process.on('SIGTERM', () => { fs.appendFileSync(log, 'killed\\n'); process.exit(0); });",
  ].join('\n'), { mode: 0o755 });

  const port = await freePort();
  const server = spawn(process.execPath, [SERVER], {
    env: { ...process.env, PATH: dir + path.delimiter + process.env.PATH, PORT: String(port), HOST: '127.0.0.1', TRKLOG_LIBRARY: 'TESTLIB' },
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  let stderr = '';
  server.stderr.on('data', (d) => { stderr += d; });
  t.after(() => { server.kill('SIGKILL'); fs.rmSync(dir, { recursive: true, force: true }); });

  const base = `http://127.0.0.1:${port}`;
  const health = async () => {
    try { return (await (await fetch(base + '/api/health')).json()).sessions; } catch (e) { return undefined; }
  };
  const baseline = await waitFor('server to listen', async () => { const n = await health(); return n === undefined ? false : { n }; });
  assert.strictEqual(baseline.n, 0);

  // Start a session and leave while the bridge is still "signing on".
  const ac = new AbortController();
  const pending = fetch(base + '/api/5250/start', {
    method: 'POST', headers: { 'content-type': 'application/json' },
    body: JSON.stringify({ program: 'TLLOADR' }), signal: ac.signal,
  }).catch((e) => e);
  await waitFor('the session to be registered', async () => (await health()) === 1);
  await waitFor('the fake bridge to start', async () => fs.existsSync(log) && /started/.test(fs.readFileSync(log, 'utf8')));
  ac.abort();
  const outcome = await pending;
  assert.strictEqual(outcome.name, 'AbortError');

  // Back to baseline at once, not after the idle timeout, and the bridge
  // process was told to stop.
  await waitFor('the session count to return to baseline', async () => (await health()) === baseline.n);
  await waitFor('the bridge to be closed', async () => /closed|killed/.test(fs.readFileSync(log, 'utf8')));

  // The server is still healthy and did not log a crash.
  assert.strictEqual(server.exitCode, null);
  assert.doesNotMatch(stderr, /ERR_|Unhandled|TypeError/);
});
