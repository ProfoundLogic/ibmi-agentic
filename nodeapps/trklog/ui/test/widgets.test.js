'use strict';
/*
 * The gauge count-up (ui/web/widgets.js): the number a gauge shows between
 * two screens is the underlying value interpolated at the field's own
 * precision, never outside the start/end range, written the Italian or
 * English way.  Its last frame is the screen's own text, so the format is
 * checked against every gauge value the RPG edition showed (the golden
 * captures in trklog/tests/golden/tlloadr).
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('fs');
const path = require('path');
const vm = require('vm');
const M = require('../web/views/tlloadr-model');

const sandbox = { window: {} };
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../web/widgets.js'), 'utf8'), sandbox);
const W = sandbox.window.ArcoWidgets;

test('tween: start, end and every step stay within the range, at the precision', () => {
  const cases = [[0, 70.49, 2], [70.49, 0, 2], [12.5, 88, 1], [0, 19878, 0], [27000, 1992, 0], [33, 33, 0], [0.01, 0.02, 2]];
  for (const [from, to, dec] of cases) {
    assert.equal(W.tween(from, to, 0, dec), from);
    assert.equal(W.tween(from, to, 1, dec), to);
    const lo = Math.min(from, to);
    const hi = Math.max(from, to);
    for (let i = 0; i <= 200; i++) {
      const k = i / 200;
      for (const kk of [k, 1 - Math.pow(1 - k, 3)]) {        // linear and the ease-out countTo uses
        const v = W.tween(from, to, kk, dec);
        assert.ok(v >= lo && v <= hi, `${from}->${to} at ${kk}: ${v}`);
        assert.equal(Number(v.toFixed(dec)), v, `${v} has more than ${dec} decimals`);
      }
    }
  }
});

test('tween: progress outside 0..1 is clamped, and rounding cannot step past the end', () => {
  assert.equal(W.tween(0, 70.49, -1, 2), 0);
  assert.equal(W.tween(0, 70.49, 2, 2), 70.49);
  assert.equal(W.tween(0, 70.49, 0.99999999, 2), 70.49);
  assert.equal(W.tween(0, 0.05, 1, 1), 0.05);              // 0.05 rounds to 0.1 at 1 decimal: clamped to the end
  assert.equal(W.tween(10, 9.96, 0.5, 1), 10);             // 9.98 rounds to 10.0: still inside the range
});

test('numText: Italian and English grouping and decimals', () => {
  assert.equal(W.numText(19878, 0, 'it'), '19.878');
  assert.equal(W.numText(19878, 0, 'en'), '19,878');
  assert.equal(W.numText(70.49, 2, 'it'), '70,49');
  assert.equal(W.numText(70.49, 2, 'en'), '70.49');
  assert.equal(W.numText(1000, 0, 'it'), '1.000');
  assert.equal(W.numText(88, 1, 'it'), '88,0');
  assert.equal(W.numText(0, 2, 'it'), '0,00');
  assert.equal(W.numText(1234567.5, 1, 'en'), '1,234,567.5');
  assert.equal(W.numText(-1992, 0, 'it'), '-1.992');
});

test('decimalsOf: the precision of a screen number', () => {
  assert.equal(W.decimalsOf('70,49', 'it'), 2);
  assert.equal(W.decimalsOf(' 88,0', 'it'), 1);
  assert.equal(W.decimalsOf('19.878', 'it'), 0);
  assert.equal(W.decimalsOf('19,878', 'en'), 0);
  assert.equal(W.decimalsOf('70.49', 'en'), 2);
  assert.equal(W.decimalsOf('', 'it'), 0);
});

// every gauge value on the RPG's pool and review screens
const GOLD = path.resolve(__dirname, '../../../../trklog/tests/golden/tlloadr');
const AT = {
  POOL: [[4, 14], [4, 20], [4, 32], [4, 44], [4, 60], [4, 69], [5, 12], [5, 21]],
  REVIEW: [[14, 28], [14, 40], [15, 22], [15, 36], [16, 25], [16, 37], [17, 22], [17, 36]],
};
function screenOf(cap) {
  const t = cap.buffer[0];
  if (cap.layers.length !== 1) return null;
  if (/Riepilogo carico/.test(t)) return 'REVIEW';
  if (/Costruzione carico di linea/.test(t) && /^ Linea:/.test(cap.buffer[1])) return 'POOL';
  return null;
}
const values = new Set();
for (const f of fs.readdirSync(GOLD).filter((x) => x.endsWith('.json'))) {
  const g = JSON.parse(fs.readFileSync(path.join(GOLD, f), 'utf8'));
  for (const s of g.steps) {
    const kind = s.capture && screenOf(s.capture);
    if (!kind) continue;
    for (const [r, c] of AT[kind]) {
      const fld = s.capture.layers[0].fields.find((x) => x.row === r && x.col === c);
      if (fld && String(fld.data).trim()) values.add(String(fld.data).trim());
    }
  }
}

test('the count-up writes every gauge value exactly as the RPG screen does', () => {
  assert.ok(values.size >= 50, `${values.size} distinct gauge values`);
  for (const t of values) {
    const dec = W.decimalsOf(t, 'it');
    const n = dec ? M.dec(t) : M.num(t);
    assert.equal(W.numText(n, dec, 'it'), t, `it ${t}`);
    // English: the same number with the separators swapped (what ctx.n shows)
    const en = t.replace(/[.,]/g, (ch) => (ch === '.' ? ',' : '.'));
    assert.equal(W.numText(n, dec, 'en'), en, `en ${t}`);
    // a count-up from 0 never passes the value and ends on it
    for (let i = 0; i <= 20; i++) assert.ok(W.tween(0, n, i / 20, dec) <= n);
    assert.equal(W.numText(W.tween(0, n, 1, dec), dec, 'it'), t);
  }
});
