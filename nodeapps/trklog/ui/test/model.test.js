'use strict';
/*
 * The Load Builder insight model (ui/web/views/tlloadr-model.js) against
 * the RPG: every golden capture recorded from the RPG edition
 * (trklog/tests/golden/tlloadr) is a fixture.
 *
 *   - Satur.% on the review: the model's rule gives the RPG's VPOSP, VKGP,
 *     VM3P and VPTSP from the numbers on the same screen, on every review;
 *   - the pool gauges: the percentage the pool shows (same rule from
 *     PPOSU/PPOSM, PKGU/PKGM, ...) equals the review's Satur.% for the same
 *     draft (the F10 that follows);
 *   - the floor plan: the model's positions give the RPG's lanes VLAN1-3;
 *   - parsing of every edited number on those screens.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('fs');
const path = require('path');
const M = require('../web/views/tlloadr-model');

const GOLD = path.resolve(__dirname, '../../../../trklog/tests/golden/tlloadr');
const goldens = fs.readdirSync(GOLD).filter((f) => f.endsWith('.json')).map((f) => JSON.parse(fs.readFileSync(path.join(GOLD, f), 'utf8')));

function at(cap, row, col) {
  const f = cap.layers[0].fields.find((x) => x.row === row && x.col === col);
  return f ? f.data : null;
}
function screen(cap) {
  if (!cap) return null;
  const t = cap.buffer[0];
  if (/Riepilogo carico/.test(t) && cap.layers.length === 1) return 'REVIEW';
  if (/Costruzione carico di linea/.test(t) && /^ Linea:/.test(cap.buffer[1]) && cap.layers.length === 1) return 'POOL';
  return null;
}
const REVIEW = {
  pos: [[14, 28], [14, 40], [14, 47], M.num],
  kg: [[15, 22], [15, 36], [15, 47], M.num],
  m3: [[16, 25], [16, 37], [16, 47], M.dec],
  pts: [[17, 22], [17, 36], [17, 47], M.num],
};
const POOL = { pos: [[4, 14], [4, 20], M.num], kg: [[4, 32], [4, 44], M.num], m3: [[4, 60], [4, 69], M.dec], pts: [[5, 12], [5, 21], M.num] };

const reviews = [];
const pairs = [];
for (const g of goldens) {
  g.steps.forEach((s, i) => {
    if (screen(s.capture) === 'REVIEW') {
      reviews.push({ id: g.id, n: s.n, cap: s.capture });
      // the pool screen this review came from (F10, aid 58)
      const prev = g.steps.slice(0, i).reverse().find((p) => p.capture);
      if (s.post && /aid=58$/.test(s.post) && prev && screen(prev.capture) === 'POOL') pairs.push({ id: g.id, n: s.n, pool: prev.capture, review: s.capture });
    }
  });
}

test('there are review screens and pool -> review pairs to check', () => {
  assert.ok(reviews.length >= 40, `${reviews.length} reviews`);
  assert.ok(pairs.length >= 30, `${pairs.length} pairs`);
});

test('Satur.% = value x 100 / limit half-adjusted, capped 9999: every review in every golden', () => {
  let checked = 0;
  for (const r of reviews) {
    for (const [name, [u, m, p, parse]] of Object.entries(REVIEW)) {
      const used = parse(at(r.cap, ...u));
      const max = parse(at(r.cap, ...m));
      const shown = M.num(at(r.cap, ...p));
      assert.notEqual(used, null, `${r.id} step ${r.n} ${name} used`);
      assert.equal(M.pct(used, max), shown, `${r.id} step ${r.n} ${name}: ${used} / ${max} -> model ${M.pct(used, max)}, RPG ${shown}`);
      checked++;
    }
  }
  assert.ok(checked >= 160);
});

test('the pool gauges show the percentage the review then shows for the same draft', () => {
  let checked = 0;
  for (const p of pairs) {
    for (const name of Object.keys(POOL)) {
      const [u, m, parse] = POOL[name];
      const pu = parse(at(p.pool, ...u));
      const pm = parse(at(p.pool, ...m));
      const ru = REVIEW[name][3](at(p.review, ...REVIEW[name][0]));
      if (pu !== ru) continue;      // a cap on the pool header (999 positions, 99.999 points)
      assert.equal(M.pct(pu, pm), M.num(at(p.review, ...REVIEW[name][2])), `${p.id} step ${p.n} ${name}`);
      checked++;
    }
  }
  assert.ok(checked >= 100, `${checked} checked`);
});

test('the floor plan: model positions give the RPG lanes (VLAN1-3) on every review', () => {
  let checked = 0;
  for (const r of reviews) {
    const lanes = [at(r.cap, 7, 10), at(r.cap, 8, 10), at(r.cap, 9, 10)].map((x) => x || '');
    const lf = M.floorFromLanes(lanes, null);
    const nN = lf.cells.filter((c) => c.state === 'N').length;
    const nS = lf.cells.filter((c) => c.state === 'S').length;
    const max = M.num(at(r.cap, 14, 40));
    // the review draws the trailer's own positions (at most 39); positions over the limit are VEXC
    const drawn = Math.min(39, max);
    assert.equal(lf.cells.length, drawn, `${r.id} step ${r.n}: ${lf.cells.length} cells drawn, ${drawn} expected`);
    const model = M.floor(max, nN, 2 * nS, null).slice(0, drawn);
    assert.deepEqual(model.map((c) => c.state), lf.cells.map((c) => c.state), `${r.id} step ${r.n}`);
    // singles first from the cab, then the stacked pairs, then the free positions
    assert.equal(model.filter((c) => c.state !== '.').length, Math.min(drawn, M.num(at(r.cap, 14, 28))));
    const used = M.num(at(r.cap, 14, 28));
    if (used > max) assert.equal(M.num(at(r.cap, 11, 65)), used - max, `${r.id} step ${r.n}: Oltre`);
    checked++;
  }
  assert.ok(checked >= 40);
});

test('edited numbers parse as the RPG shows them', () => {
  assert.equal(M.num('27.000'), 27000);
  assert.equal(M.num(' 1.167'), 1167);
  assert.equal(M.num(''), 0);
  assert.equal(M.dec('88,0'), 88);
  assert.equal(M.dec('68,94'), 68.94);
  assert.equal(M.ymd('04/12/2026'), 20261204);
  assert.deepEqual(M.clock('04/12/2026 18:30'), { date: 20261204, time: 1830 });
});

test('Express cut-off on the business clock: equal is still in time, one minute later is not', () => {
  assert.equal(M.cutoffLeft('04/12/2026 18:30', '04/12/2026', '19:00'), 30);
  assert.equal(M.cutoffLeft('04/12/2026 19:00', '04/12/2026', '19:00'), 0);
  assert.equal(M.cutoffLeft('04/12/2026 19:01', '04/12/2026', '19:00'), -1);
  assert.equal(M.cutoffLeft('04/12/2026 18:30', '05/12/2026', '19:00'), 24 * 60 + 30);
  const ctx = { site: 'MI1', hub: 'RM1', sites: { TR1: { hub: 'RM1' } }, adrm: [], depDate: 20261204, cutoff: 1900 };
  const exp = { orig: 'MI1', hub: 'RM1', trip: 0, status: 'R', dest: 'TR1', svc: 'EXP', tcat: '' };
  assert.equal(M.reason(exp, Object.assign({ now: { date: 20261204, time: 1900 } }, ctx)), '');
  assert.equal(M.reason(exp, Object.assign({ now: { date: 20261204, time: 1901 } }, ctx)), 'C');
});

test('positions: non-stackable pallets plus stackable pallets two high (spec 5.2)', () => {
  const el = (ship, plt, stk, extra) => Object.assign({ ship, plt, stk, kg: 100, m3: 1, cls: '', haccp: false, wine: false, tcat: '', adrq: 0 }, extra);
  const t = M.totals([el(1, 2, 0), el(2, 3, 3), el(3, 1, 1)], { adrm: [], pairs: [], adrMax: 1000 });
  assert.equal(t.nonstack, 2);
  assert.equal(t.stack, 4);
  assert.equal(t.positions, 4);
  const cells = M.floor(33, t.nonstack, t.stack, [el(1, 2, 0), el(2, 3, 3), el(3, 1, 1, { haccp: true })]);
  assert.deepEqual(cells.slice(0, 5).map((c) => c.state), ['N', 'N', 'S', 'S', '.']);
  assert.deepEqual(cells[3].ships, [2, 3]);          // pooled across shipments
  assert.deepEqual(cells[3].kinds, ['standard', 'haccp']);
});

test('prohibited pairs follow label order, labels are cut as the screen cuts them', () => {
  const pairs = [{ a: '1.4', b: '3', rule: 'ADR 7.5.2.1' }];
  assert.deepEqual(M.prohibitedPairs(['1.4', '8', '3'], pairs), [{ a: '1.4', b: '3', rule: 'ADR 7.5.2.1' }]);
  assert.deepEqual(M.prohibitedPairs(['3', '1.4'], pairs), []);
  assert.equal(M.labelText(['2.1', '3', '4.1', '5.1', '6.1', '8', 'HACC'], 23), '2.1 3 4.1 5.1 6.1 8 HAC');
});
