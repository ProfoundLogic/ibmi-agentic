'use strict';
// RPG operation code semantics of lib/rpg.js on a tiny in-memory program.
const test = require('node:test');
const assert = require('node:assert/strict');
const { Runtime, zonedDecode, zonedEncode } = require('../lib/rpg');
const D = require('../lib/decimal');

function rt() {
  const prog = {
    FILES: {}, DSS: {}, CONSTS: {}, CTDATA: {}, KLISTS: {},
    DEFS: {
      A5: { t: 'A', len: 5, dec: 0 },
      A10: { t: 'A', len: 10, dec: 0 },
      P52: { t: 'P', len: 5, dec: 2 },
      P30: { t: 'P', len: 3, dec: 0 },
      S30: { t: 'S', len: 3, dec: 0 },
    },
    program: () => async () => {},
  };
  return new Runtime(prog, { display: null, nativeio: null });
}

test('MOVEL: left adjusted, keeps the rest unless (P)', () => {
  const r = rt();
  r.$.movel('A10', 'ABC', false);
  assert.equal(r.v.A10, 'ABC       ');
  r.$.movel('A10', 'XY', false);
  assert.equal(r.v.A10, 'XYC       ');
  r.$.movel('A10', 'XY', true);
  assert.equal(r.v.A10, 'XY        ');
});

test('MOVE: right adjusted, keeps the left part unless (P)', () => {
  const r = rt();
  r.$.move('A5', 'ABCDEFG', false);
  assert.equal(r.v.A5, 'CDEFG');
  r.$.move('A10', 'XY', false);
  r.$.move('A10', 'Z', false);
  assert.equal(r.v.A10, '        XZ');
  r.$.move('A5', 123, true);
  assert.equal(r.v.A5, '  123');
});

test('MOVE character to numeric uses the EBCDIC digit portion', () => {
  const r = rt();
  r.$.move('S30', 'A12', false);
  assert.equal(String(r.v.S30), '112');
  assert.equal(String(zonedDecode('12J', 0)), '-121');
  assert.equal(zonedEncode(D.dec(-121), 3, 0), '12J');
});

test('Z-ADD and MULT truncate, EVAL overflows with RNX0103', () => {
  const r = rt();
  r.$.zadd('P30', 12345);
  assert.equal(String(r.v.P30), '345');
  r.$.mult('P30', 99, 99);
  assert.equal(String(r.v.P30), '801');
  assert.throws(() => r.$.eval('P30', D.dec(1234)), (e) => e.rpgStatus === 103);
});

test('half adjust on Z-ADD(H)', () => {
  const r = rt();
  r.$.zadd('P52', D.dec('1.235'), true);
  assert.equal(String(r.v.P52), '1.24');
  r.$.zadd('P52', D.dec('-1.235'), true);
  assert.equal(String(r.v.P52), '-1.24');
});

test('CAT with blanks; without (P) the old trailing characters stay', () => {
  const r = rt();
  r.$.cat('A10', 'AB', 'CD', 1, true);
  assert.equal(r.v.A10, 'AB CD     ');
  r.$.movel('A10', 'XXXXXXXXXX', true);
  r.$.cat('A10', 'AB', 'CD', 0, false);
  assert.equal(r.v.A10, 'ABCDXXXXXX');
});

test('CHECK: first character not in the comparator; EQ indicator when found', () => {
  const rt = new Runtime({ FILES: {}, DSS: {}, CONSTS: {}, CTDATA: {}, KLISTS: {}, DEFS: { POS: { t: 'P', len: 3, dec: 0 } }, program: () => async () => {} }, { display: null });
  const $ = rt.$;
  $.check(null, '0123456789', '12', { eq: '90' });
  assert.equal(rt.in['90'], false);
  $.check(null, '0123456789', '1A', { eq: '90' });
  assert.equal(rt.in['90'], true);
  $.check('POS', '0123456789', '2026', {});
  assert.equal(D.cmp(rt.v.POS, D.dec('0')), 0);
  $.check('POS', '0123456789', '20 6', { eq: '91' });
  assert.equal(D.cmp(rt.v.POS, D.dec('3')), 0);
  assert.equal(rt.in['91'], true);
});
