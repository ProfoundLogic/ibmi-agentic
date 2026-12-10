'use strict';
// Edit words and edit codes as the display file shows numeric fields.
const test = require('node:test');
const assert = require('node:assert/strict');
const D = require('../lib/decimal');
const E = require('../lib/edit');

test('edit words of TLLOADD', () => {
  assert.equal(E.editWord(D.dec(0), 5, 0, '  . 0 '), '     0');
  assert.equal(E.editWord(D.dec(1633), 5, 0, '  . 0 '), ' 1.633');
  assert.equal(E.editWord(D.dec(15973), 7, 0, ' .   . 0 '), '   15.973');
  assert.equal(E.editWord(D.dec('0.5'), 5, 2, ' 0 ,  '), '  0,50');
  assert.equal(E.editWord(D.dec('88.0'), 4, 1, ' 0 , '), ' 88,0');
});

test('edit code 3 suppresses leading zeros but shows zero', () => {
  assert.equal(E.editCode(D.dec(0), 3, 0, '3'), '  0');
  assert.equal(E.editCode(D.dec(12), 3, 0, '3'), ' 12');
  assert.equal(E.editedLength(3, 0, '3', null), 3);
});
