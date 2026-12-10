'use strict';
// Exact decimal arithmetic (BigInt) used for every numeric RPG field.
const test = require('node:test');
const assert = require('node:assert/strict');
const D = require('../lib/decimal');

const s = (x) => D.dec(x).toString();

test('add, subtract, multiply keep exact decimals', () => {
  assert.equal(s(D.add('0.1', '0.2')), '0.3');
  assert.equal(s(D.sub('10.00', '0.01')), '9.99');
  assert.equal(s(D.mul('2.5', '0.4')), '1.00');
  assert.equal(s(D.neg('3.25')), '-3.25');
});

test('division to a scale, divide by zero is RNX0102', () => {
  assert.equal(D.cmp(D.div('1', '3', 5), '0.33333'), 0);
  assert.throws(() => D.div('1', '0'), /RNX0102/);
});

test('fit trunc drops high-order digits (Z-ADD, MULT, MOVE)', () => {
  assert.equal(s(D.fit('12345.678', 5, 2, 'trunc')), '345.67');
  assert.equal(s(D.fit('-98765', 3, 0, 'trunc')), '-765');
});

test('fit eval refuses overflow with RNX0103', () => {
  assert.throws(() => D.fit('1000', 3, 0, 'eval'), (e) => e.rpgStatus === 103 && /RNX0103/.test(e.message));
  assert.equal(s(D.fit('999', 3, 0, 'eval')), '999');
});

test('half adjust rounds half away from zero', () => {
  assert.equal(s(D.fit('1.235', 5, 2, 'trunc', true)), '1.24');
  assert.equal(s(D.fit('-1.235', 5, 2, 'trunc', true)), '-1.24');
  assert.equal(s(D.fit('1.234', 5, 2, 'trunc', true)), '1.23');
  assert.equal(s(D.fit('1.239', 5, 2, 'trunc', false)), '1.23');
});

test('compare and digits', () => {
  assert.equal(D.cmp('1.10', '1.1'), 0);
  assert.equal(D.cmp('-2', '1'), -1);
  assert.equal(D.intDigits(D.dec('12345.6')), 5);
});
