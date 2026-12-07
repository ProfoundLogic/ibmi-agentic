'use strict';
// Ending a session while its program waits on a database read: the reply
// that arrives afterwards must be dropped, the program must make no more
// requests, and other sessions (the rest of the server) carry on.  The
// bridge process is a fake that answers every request with no rows.
const test = require('node:test');
const assert = require('node:assert/strict');
const { EventEmitter } = require('node:events');
const { PassThrough } = require('node:stream');
const { Bridge } = require('../lib/db');
const { Session } = require('../lib/session');

const HEADER = '0=mi1&1=04%2F12%2F2026&2=mi1-ce1&crow=5&ccol=33&aid=241';

/** spawn() replacement: a bridge process that can hold its replies. */
function fakeBridge() {
  const ctl = { requests: [], held: [], hold: false, procs: [] };
  ctl.spawn = () => {
    const p = new EventEmitter();
    p.stdin = new PassThrough();
    p.stdout = new PassThrough();
    p.stderr = new PassThrough();
    p.kill = () => p.emit('exit', null);
    let buf = '';
    p.stdin.on('data', (d) => {
      buf += d;
      let i;
      while ((i = buf.indexOf('\n')) >= 0) {
        const m = JSON.parse(buf.slice(0, i));
        buf = buf.slice(i + 1);
        ctl.requests.push(m);
        const reply = () => p.stdout.write(JSON.stringify({ id: m.id, rows: [], count: 0 }) + '\n');
        if (ctl.hold) ctl.held.push(reply); else reply();
      }
    });
    // like the real bridge: stdin closed -> the process ends
    p.stdin.on('finish', () => setImmediate(() => p.emit('exit', 0)));
    setImmediate(() => p.stdout.write(JSON.stringify({ ready: true, user: 'FAKE', now: '2026-12-04 18:30:00' }) + '\n'));
    ctl.procs.push(p);
    return p;
  };
  return ctl;
}

const tick = () => new Promise((r) => setImmediate(r));

test('a closed bridge rejects pending and new requests and drops late replies', async () => {
  const ctl = fakeBridge();
  const b = new Bridge('TESTLIB', { spawn: ctl.spawn });
  await b.start();
  ctl.hold = true;
  const pending = b.query('select 1 from sysibm.sysdummy1');
  await tick();
  b.close();
  await assert.rejects(pending, /closed/);
  ctl.held.forEach((reply) => reply());       // the successful reply arrives late
  await tick();
  await assert.rejects(b.query('select 2 from sysibm.sysdummy1'), /closed/);
  assert.equal(ctl.requests.length, 1, 'nothing is written after close');
});

test('a broken pipe fails the requests instead of throwing', async () => {
  const ctl = fakeBridge();
  const b = new Bridge('TESTLIB', { spawn: ctl.spawn });
  await b.start();
  ctl.hold = true;
  const pending = b.query('select 1 from sysibm.sysdummy1');
  await tick();
  ctl.procs[0].stdin.emit('error', Object.assign(new Error('write EPIPE'), { code: 'EPIPE' }));
  await assert.rejects(pending, /connection lost/);
  await assert.rejects(b.query('select 2 from sysibm.sysdummy1'), /closed|lost/);
});

test('two sessions: ending one as its read succeeds leaves the other working', async () => {
  const uncaught = [];
  const onUncaught = (e) => uncaught.push(e);
  process.on('uncaughtException', onUncaught);
  try {
    const ca = fakeBridge();
    const cb = fakeBridge();
    const a = new Session({ program: 'TLLOADR', library: 'TESTLIB', makeDb: (lib) => new Bridge(lib, { spawn: ca.spawn }) });
    const b = new Session({ program: 'TLLOADR', library: 'TESTLIB', makeDb: (lib) => new Bridge(lib, { spawn: cb.spawn }) });
    await a.start();
    await b.start();

    // A: Enter on the header reads TLCTL, then TLSITE; hold the first read
    ca.hold = true;
    const before = ca.requests.length;
    const aPut = a.put(HEADER);
    await tick();
    assert.equal(ca.requests.length, before + 1, 'A waits on its first read');
    await a.end();
    ca.held.forEach((reply) => reply());       // that read now succeeds
    await aPut;                                // A's program has stopped
    for (let i = 0; i < 5; i++) await tick();
    assert.equal(ca.requests.length, before + 1, 'A makes no request after its end');

    // B carries on
    const r = await b.put(HEADER);
    assert.equal(r.screen.buffer[23].trim(), 'La filiale MI1 non esiste.');
    assert.deepEqual(uncaught.map((e) => e.message), []);
  } finally {
    process.off('uncaughtException', onUncaught);
  }
});
