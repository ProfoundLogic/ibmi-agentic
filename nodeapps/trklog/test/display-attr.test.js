'use strict';
// The 5250 attribute byte from COLOR and DSPATR (lib/display.js attrOf).
// Bits: RI 01, HI 02, UL 04, BL 08, CS 10; a colour is encoded in HI/BL/CS,
// so COLOR replaces those and keeps RI and UL; ND sets the three low bits.
// SSTATO (TLLOADD) with HI and RED both on = 28 is from a Genie capture of
// the RPG (test/differential/draft-row-not-loadable.rpg.json).
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const { Display } = require('../lib/display');

const attr = (kws, usage = 'O', on = {}) => {
  const kw = kws.map(([k, p, n]) => ({ kw: k, params: p.split(' '), ind: n ? [{ n, not: false }] : [] }));
  const hex = Display.prototype.attrOf.call({}, { kw, usage }, on).attr.toString(16).toUpperCase();
  return hex;
};

test('DSPATR alone', () => {
  assert.equal(attr([]), '20');
  assert.equal(attr([['DSPATR', 'HI']]), '22');
  assert.equal(attr([['DSPATR', 'RI']]), '21');
  assert.equal(attr([['DSPATR', 'UL']]), '24');
  assert.equal(attr([['DSPATR', 'BL']]), '28');
  assert.equal(attr([['DSPATR', 'ND']]), '27');
  assert.equal(attr([['DSPATR', 'RI PC']], 'B'), '25');
  assert.equal(attr([], 'B'), '24');
});

test('COLOR alone: the colour table', () => {
  for (const [c, a] of [['GRN', '20'], ['WHT', '22'], ['RED', '28'], ['TRQ', '30'], ['YLW', '32'], ['PNK', '38'], ['BLU', '3A']]) assert.equal(attr([['COLOR', c]]), a, c);
});

test('COLOR replaces HI, BL and CS in either keyword order', () => {
  assert.equal(attr([['DSPATR', 'HI'], ['COLOR', 'RED']]), '28');
  assert.equal(attr([['COLOR', 'RED'], ['DSPATR', 'HI']]), '28');
  assert.equal(attr([['COLOR', 'GRN'], ['DSPATR', 'HI']]), '20');
  assert.equal(attr([['COLOR', 'BLU'], ['DSPATR', 'BL']]), '3A');
  assert.equal(attr([['COLOR', 'WHT'], ['DSPATR', 'CS']]), '22');
});

test('COLOR keeps RI and UL; inputs stay underlined; ND stays non-display', () => {
  assert.equal(attr([['COLOR', 'RED'], ['DSPATR', 'RI']]), '29');
  assert.equal(attr([['COLOR', 'PNK'], ['DSPATR', 'UL']]), '3C');
  assert.equal(attr([['COLOR', 'BLU'], ['DSPATR', 'RI UL']]), '3F');
  assert.equal(attr([['COLOR', 'TRQ']], 'B'), '34');
  assert.equal(attr([['COLOR', 'YLW'], ['DSPATR', 'ND']]), '37');
  assert.equal(attr([['COLOR', 'RED'], ['DSPATR', 'HI ND']]), '2F');
});

test('indicator-conditioned: SSTATO 53 HI, 54 RED', () => {
  const k = [['DSPATR', 'HI', '53'], ['COLOR', 'RED', '54']];
  assert.equal(attr(k, 'O', {}), '20');
  assert.equal(attr(k, 'O', { 53: true }), '22');
  assert.equal(attr(k, 'O', { 54: true }), '28');
  assert.equal(attr(k, 'O', { 53: true, 54: true }), '28');
});

test('the Genie capture of the RPG agrees: SSTATO In carico with 53 and 54 on is 28', () => {
  const f = path.join(__dirname, 'differential/draft-row-not-loadable.rpg.json');
  const cap = JSON.parse(fs.readFileSync(f, 'utf8'));
  const cell = cap.screens[6].layers[0].fields.find((x) => x.row === 12 && x.col === 71);
  assert.deepEqual([cell.data, cell.attr], ['In carico', '28']);
});
