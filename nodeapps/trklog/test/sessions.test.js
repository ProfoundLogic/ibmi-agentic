'use strict';
// lib/sessions.js: ended session ids are remembered for a while, so the
// server can answer POST /api/5250/<id>/end after F3 with {ended:true}.
const test = require('node:test');
const assert = require('node:assert/strict');
const { Sessions } = require('../lib/sessions');

test('a session that ended is remembered; an id never issued is not', () => {
  const s = new Sessions();
  s.set('a1', {});
  assert.equal(s.size, 1);
  assert.equal(s.wasEnded('a1'), false);
  assert.equal(s.delete('a1'), true);
  assert.equal(s.size, 0);
  assert.equal(s.get('a1'), undefined);
  assert.equal(s.wasEnded('a1'), true);
  assert.equal(s.delete('a1'), false, 'a second delete changes nothing');
  assert.equal(s.wasEnded('a1'), true);
  assert.equal(s.wasEnded('ffff'), false);
  assert.equal(s.delete('ffff'), false);
  assert.equal(s.wasEnded('ffff'), false, 'deleting an unknown id does not make it known');
});

test('ended ids are forgotten after keepMs and beyond max', () => {
  const s = new Sessions({ keepMs: 1000, max: 2 });
  for (const id of ['a', 'b', 'c']) { s.set(id, {}); s.delete(id); }
  assert.equal(s.wasEnded('a'), false, 'oldest dropped beyond max');
  assert.equal(s.wasEnded('b'), true);
  assert.equal(s.wasEnded('c'), true);
  s.prune(Date.now() + 5000);
  assert.equal(s.wasEnded('b'), false);
  assert.equal(s.wasEnded('c'), false);
});

test('iteration and size see only live sessions', () => {
  const s = new Sessions();
  s.set('a', 1); s.set('b', 2); s.delete('a');
  assert.deepEqual([...s.keys()], ['b']);
  assert.deepEqual([...s.values()], [2]);
});
