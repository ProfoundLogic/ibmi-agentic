'use strict';
// The differential's RPG capture cache key (tools/differential/fingerprint.js):
// scenarios that differ only in a value a step closure captured must get
// different keys, or a changed scenario would reuse stale RPG posts.
const test = require('node:test');
const assert = require('node:assert/strict');
const { fingerprint, captureReusable } = require('../tools/differential/fingerprint');
const scenarios = require('../tools/differential/scenarios');
const board = require('../tools/differential/scenarios-tldeptr');

const { AID, helpers: { hdr, key, pick, opts, reply, sql } } = scenarios;
const sc = (steps) => ({ name: 'x', steps });

test('Page Up and Page Down give different keys', () => {
  assert.equal(String(key(AID.PGUP)), String(key(AID.PGDN)), 'the closures have the same source');
  assert.notEqual(fingerprint(sc([hdr('mi1'), key(AID.PGUP)])), fingerprint(sc([hdr('mi1'), key(AID.PGDN)])));
});

test('picks of different shipment ids give different keys', () => {
  assert.notEqual(fingerprint(sc([pick('261201043')])), fingerprint(sc([pick('261201044')])));
  assert.notEqual(fingerprint(sc([opts([['261201043', '1']])])), fingerprint(sc([opts([['261201044', '1']])])));
});

test('option, header value, reply and SQL text are part of the key', () => {
  assert.notEqual(fingerprint(sc([pick('XE108JP', '1')])), fingerprint(sc([pick('XE108JP', '4')])));
  assert.notEqual(fingerprint(sc([hdr('mi1', '04/12/2026')])), fingerprint(sc([hdr('mi1', '05/12/2026')])));
  assert.notEqual(fingerprint(sc([reply('C')])), fingerprint(sc([reply('G')])));
  assert.notEqual(fingerprint(sc([sql('update a')])), fingerprint(sc([sql('update b')])));
});

test('the same definition gives the same key; held rows are part of it', () => {
  assert.equal(fingerprint(sc([hdr('mi1'), key(AID.F6), pick('XE108JP')])), fingerprint(sc([hdr('mi1'), key(AID.F6), pick('XE108JP')])));
  const lock = (w) => sc([{ hold: 'TLDRVR', where: w }, 'crow=1&ccol=1&aid=58', { release: true }]);
  assert.notEqual(fingerprint(lock("DRDRVR = 'D0005'")), fingerprint(lock("DRDRVR = 'D0006'")));
});

test('every scenario of both sets has a key, and no two share one', () => {
  for (const set of [scenarios, board]) {
    const keys = set.map(fingerprint);
    assert.equal(new Set(keys).size, keys.length);
  }
});

test('a step closure no helper described is refused', () => {
  assert.throws(() => fingerprint(sc([(s) => 'crow=1&ccol=1&aid=241'])), /without describe/);
});

test('a stored RPG capture is reused only when it has every table the run compares', () => {
  const cap = { fingerprint: 'f1', library: 'LIB1', db: { TLCTL: { rows: 1 }, TLTRIP: { rows: 70 } } };
  const want = (tables, extra = {}) => captureReusable(cap, { fingerprint: 'f1', library: 'LIB1', tables, ...extra });
  assert.deepEqual(want(['TLCTL']), { ok: true, missing: [] }, 'a narrower selection reuses it');
  assert.deepEqual(want(['TLCTL', 'TLTRIP']), { ok: true, missing: [] });
  assert.deepEqual(want(['TLCTL', 'TLTRIP', 'TLSHIP']), { ok: false, missing: ['TLSHIP'] }, 'a broader one records again');
  assert.equal(want(['TLCTL'], { fingerprint: 'f2' }).ok, false, 'another scenario');
  assert.equal(want(['TLCTL'], { library: 'LIB2' }).ok, false, 'another library');
  assert.deepEqual(captureReusable({ fingerprint: 'f1', library: 'LIB1' }, { fingerprint: 'f1', library: 'LIB1', tables: ['TLCTL'] }), { ok: false, missing: ['TLCTL'] }, 'no database end state at all');
  assert.equal(captureReusable(null, { fingerprint: 'f1', library: 'LIB1', tables: [] }).ok, false);
});
