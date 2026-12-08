'use strict';
/*
 * The Departure Board insight model (ui/web/views/tldeptr-model.js) against
 * the RPG: every figure the branded views derive is recomputed here for the
 * screens the RPG program itself drew (the recorded flows in
 * test/golden/tldeptr and test/golden/tldeptr-sweep) and must give the
 * screen's own text:
 *
 *   - the ban line HBAN and every row's overnight bar BBAR, from TLBAN (the
 *     seed) and the row's BDEP/BETA: what the timeline draws;
 *   - the detail screen's Quota / Tot.giorno of each driver, from the trip,
 *     the screen's LNDRVM and the driver's DRDRVMN: what the 561/2006 rings
 *     draw on the board;
 *   - the schedule screen's Turni line, Pause and Esito: what the schedule
 *     rings and the trip timeline draw;
 *   - the detail screen's Rit. column: the promise check;
 * plus the estimate constants and the minute clock.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('fs');
const path = require('path');
const zlib = require('zlib');
const M = require('../web/views/tldeptr-model');
const { loadSeed } = require('../../test/seed');

const GOLD = path.resolve(__dirname, '../../test/golden');

function loadCap(file) {
  const b = fs.readFileSync(file);
  return JSON.parse(file.endsWith('.gz') ? zlib.gunzipSync(b).toString('utf8') : b.toString('utf8'));
}
/** Every screen of every recorded flow: [{ flow, step, screen, writes }] */
function screens() {
  const out = [];
  for (const dir of ['tldeptr', 'tldeptr-sweep']) {
    for (const f of fs.readdirSync(path.join(GOLD, dir)).filter((x) => /^[A-Z]\d+\.json(\.gz)?$/.test(x)).sort()) {
      const cap = loadCap(path.join(GOLD, dir, f));
      const id = f.replace(/\.json(\.gz)?$/, '');
      // a flow writes once its database end state has a change; a screen
      // before the first write still shows the seed
      const writes = !!(cap.db && Object.values(cap.db).some((t) => t.changed.length || t.added.length || t.deleted.length));
      if (cap.start && cap.start.screen) out.push({ flow: id, step: 0, screen: cap.start.screen, writes });
      (cap.steps || []).forEach((s) => { if (s.screen) out.push({ flow: id, step: s.n, screen: s.screen, writes }); });
    }
  }
  return out;
}
const ALL = screens();
const seed = loadSeed();
const S = (v) => (typeof v === 'string' ? v.trimEnd() : Number(v));
const CTL = seed.TLCTL.rows[0];
const ctl = { drvmx: S(CTL.CTDRVMX), drvex: S(CTL.CTDRVEX), extmx: S(CTL.CTEXTMX), brkaf: S(CTL.CTBRKAF), brkmn: S(CTL.CTBRKMN) };
const BANS = seed.TLBAN.rows.map((r) => ({ date: S(r.BNDATE), from: S(r.BNFROM), to: S(r.BNTO) }));
const TRIPS = new Map(seed.TLTRIP.rows.map((r) => [S(r.TPTRIP), r]));
const DRIVERS = Object.fromEntries(seed.TLDRVR.rows.map((r) => [S(r.DRDRVR), { drvmn: S(r.DRDRVMN), extUsed: S(r.DREXTUS) }]));
const WEEKDAYS = ['lunedì', 'martedì', 'mercoledì', 'giovedì', 'venerdì', 'sabato', 'domenica'];

function B(scr, row, col, len) { return (scr.buffer[row - 1] || '').substr(col - 1, len); }
function only(title) { return ALL.filter((x) => x.screen.layers.length === 1 && B(x.screen, 1, 30, 30).trim() === title); }

test('the minute clock: 1900-01-01 is day 0 and a Monday; rolls over midnight and month ends', () => {
  assert.equal(M.days(19000101), 0);
  assert.equal(M.weekday(19000101), 0);
  assert.equal(WEEKDAYS[M.weekday(20261204)], 'venerdì');
  assert.equal(M.abs(20261204, 1600) + 960, M.abs(20261205, 800));
  assert.deepEqual(M.fromAbs(M.abs(20261231, 2330) + 60), { date: 20270101, time: 30 });
  assert.equal(M.addDays(20261130, 1), 20261201);
});

test('board: HBAN and every overnight bar BBAR are what the RPG drew (timeline and ban shading)', () => {
  let screensChecked = 0;
  let bars = 0;
  let banned = 0;
  for (const x of only('Quadro partenze linee')) {
    const s = x.screen;
    const hdat = B(s, 3, 22, 10).trim();
    const wdate = M.ymd(hdat);
    // the list describes the date typed only when the header was accepted
    // (the weekday of HDAT is the one shown); a header redisplayed as typed
    // still shows the previous list
    if (!wdate || WEEKDAYS[M.weekday(wdate)] !== B(s, 3, 33, 9).trim()) continue;
    screensChecked++;
    const hban = B(s, 6, 37, 32).trim();
    assert.equal(M.banLine(wdate, BANS), hban, `${x.flow}#${x.step} HBAN on ${hdat}`);
    if (hban !== 'nessuno') banned++;
    const slots = M.banSlots(wdate, BANS);
    for (let k = 0; k < 6; k++) {
      const sta = B(s, 9 + 2 * k, 21, 1);
      if (!/[SDA]/.test(sta)) continue;
      const span = M.rowSpan(wdate, B(s, 10 + 2 * k, 14, 5), B(s, 10 + 2 * k, 20, 16));
      assert.ok(span, `${x.flow}#${x.step} row ${k + 1}: departure and ETA`);
      assert.equal(M.tripBar(wdate, span.dep, span.eta, slots), B(s, 10 + 2 * k, 37, 32), `${x.flow}#${x.step} row ${k + 1} BBAR`);
      bars++;
    }
  }
  assert.ok(screensChecked >= 100, `${screensChecked} board screens`);
  assert.ok(bars >= 300, `${bars} bars`);
  assert.ok(banned >= 4, `${banned} screens with a ban line`);
});

test('the bar marks: < before 16:00, > after 08:00, ! in a ban slot, dots outside the window', () => {
  const w = 20261205;            // Saturday: the Sunday ban 09:00-22:00 is on the next day
  const slots = M.banSlots(w, BANS);
  assert.equal(M.banLine(w, BANS), 'nessuno');           // the window ends at 08:00 on Sunday
  assert.equal(M.banLine(20261206, BANS), '############....................');
  assert.equal(M.tripBar(w, M.abs(w, 1500), M.abs(w, 1700), slots).slice(0, 2), '<=');
  assert.equal(M.tripBar(w, M.abs(w, 2000), M.abs(20261206, 1000), slots).slice(-1), '>');
  assert.equal(M.tripBar(20261206, M.abs(20261206, 1600), M.abs(20261206, 1700), M.banSlots(20261206, BANS)).slice(0, 3), '!!.');
  assert.equal(M.tripBar(w, M.abs(w, 900), M.abs(w, 1000), slots), '.'.repeat(32));
});

test('detail: every driver\'s Quota and Tot.giorno are the model\'s day totals (board 561/2006 rings)', () => {
  let n = 0;
  for (const x of only('Dettaglio viaggio')) {
    const s = x.screen;
    const trip = TRIPS.get(Number(B(s, 2, 12, 7)));
    if (!trip || x.writes) continue;                // a flow that schedules: drivers differ from the seed
    const d1 = B(s, 8, 13, 5).trim();
    const d2 = B(s, 9, 13, 5).trim();
    if (d1 !== S(trip.TPDRV1) || d2 !== S(trip.TPDRV2)) continue;
    const rows = M.dayTotals({ date: M.ymd(B(s, 2, 27, 10)), drv1: d1, drv2: d2 }, { drvm: M.num(B(s, 4, 30, 6)) }, DRIVERS, M.ymd(B(s, 1, 64, 10)));
    rows.forEach((r) => {
      const row = 7 + r.n;
      assert.equal(String(r.share), B(s, row, 55, 5).trim().replace('.', ''), `${x.flow}#${x.step} ${r.code} Quota`);
      assert.equal(String(r.total), B(s, row, 72, 5).trim().replace('.', ''), `${x.flow}#${x.step} ${r.code} Tot.giorno`);
      n++;
    });
  }
  assert.ok(n >= 60, `${n} driver rows`);
  // spec section 12: detail 1000059 (S, double) D0001 363 / 363, D0006 362 / 452
  const t = M.dayTotals({ date: 20261204, drv1: 'D0001', drv2: 'D0006' }, { drvm: 725 }, DRIVERS, 20261204);
  assert.deepEqual(t.map((r) => [r.code, r.share, r.total]), [['D0001', 363, 363], ['D0006', 362, 452]]);
});

test('schedule: Turni, Pause, Totale and Esito are the model\'s (rings and trip timeline)', () => {
  let n = 0;
  for (const x of only('Programmazione viaggio')) {
    const s = x.screen;
    const stn = B(s, 22, 11, 66).trim();
    if (!stn) continue;
    const drvm = M.num(B(s, 6, 32, 6));
    const crew = B(s, 14, 30, 5).trim() ? 2 : 1;     // driver 2 given (an ND field still shows 0 in the buffer)
    assert.equal(M.stints(drvm, crew, ctl.brkaf), stn, `${x.flow}#${x.step} Turni`);
    assert.equal(String(M.breaks(drvm, crew, ctl)), B(s, 17, 18, 5).trim(), `${x.flow}#${x.step} Pause`);
    for (const r of crew === 2 ? [20, 21] : [20]) {
      const sh = M.num(B(s, r, 15, 5));
      const dm = M.num(B(s, r, 23, 5));
      const tt = M.num(B(s, r, 33, 5));
      assert.equal(sh + dm, tt, `${x.flow}#${x.step} row ${r} Totale`);
      const ex = M.extOf(B(s, r, 42, 3));
      const v = M.verdict(tt, ctl, ex.used);
      assert.equal(v.text, B(s, r, 55, 20).trim(), `${x.flow}#${x.step} row ${r} Esito`);
      assert.equal(M.verdictOfText(v.text, ctl).limit, v.limit);
    }
    n++;
  }
  assert.ok(n >= 15, `${n} schedule results`);
  assert.equal(M.stints(725, 2, 270), '182(1) 181(2) 181(1) 181(2)');
  assert.equal(M.stints(537, 1, 270), '270(1) 267(1)');
  assert.equal(M.stints(0, 1, 270), '');
});

test('detail: Rit. is Sì exactly when the promise date is before the ETA date', () => {
  let n = 0;
  let lates = 0;
  for (const x of only('Dettaglio viaggio')) {
    const s = x.screen;
    const eta = M.ymd(B(s, 6, 47, 10));
    for (let r = 15; r <= 21; r++) {
      const prom = M.ymd(B(s, r, 67, 10));
      if (!prom) continue;
      const shown = B(s, r, 78, 2).trim() === 'Sì';
      assert.equal(M.late(prom, eta), shown, `${x.flow}#${x.step} row ${r}`);
      assert.equal(M.marginDays(prom, eta) < 0, shown);
      n++;
      if (shown) lates++;
    }
  }
  assert.ok(n >= 300, `${n} shipment rows`);
  assert.ok(lates >= 1, `${lates} late rows`);
});

test('promise card: late shipments over the whole trip (every page) by the program\'s rule', () => {
  // the promises provider: the trip's TLTRPL lines in TDSEQ order with SHPROM
  const SHIP = new Map(seed.TLSHIP.rows.map((r) => [S(r.SHSHIP), r]));
  const lines = (trip) => seed.TLTRPL.rows.filter((r) => S(r.TDTRIP) === trip).sort((a, b) => S(a.TDSEQ) - S(b.TDSEQ))
    .map((r) => { const sh = SHIP.get(S(r.TDSHIP)); return { ship: S(r.TDSHIP), prom: sh ? S(sh.SHPROM) : null }; });
  let rows = 0;
  const pages61 = [];
  for (const x of only('Dettaglio viaggio')) {
    if (x.writes) continue;                     // the seed's data only
    const s = x.screen;
    const trip = Number(B(s, 2, 12, 7));
    const eta = M.ymd(B(s, 6, 47, 10));
    const list = lines(trip);
    const byShip = new Map(list.map((l) => [l.ship, l]));
    let pageLate = 0;
    for (let r = 15; r <= 21; r++) {
      const ship = Number(B(s, r, 2, 9));
      if (!ship) continue;
      const shown = B(s, r, 78, 2).trim() === 'Sì';
      assert.ok(byShip.has(ship), `${x.flow}#${x.step} ${ship} on trip ${trip}`);
      assert.equal(M.lateCount([byShip.get(ship)], eta), shown ? 1 : 0, `${x.flow}#${x.step} ${ship}`);
      if (shown) pageLate++;
      rows++;
    }
    if (trip === 1000061) pages61.push({ late: M.lateCount(list, eta), pageLate, total: list.length });
  }
  assert.ok(rows >= 300, `${rows} rows`);
  // 1000061: one late shipment of 18, on its first page only; the headline keeps it on every page
  assert.ok(pages61.length >= 3, `${pages61.length} detail screens of 1000061`);
  pages61.forEach((p) => assert.deepEqual([p.late, p.total], [1, 18]));
  assert.ok(pages61.some((p) => p.pageLate === 0), 'a page of 1000061 with no late row');
  assert.equal(M.lateCount([{ ship: 1, prom: null }, { ship: 2, prom: 0 }], 20261205), 1);
});

test('the time left to a cut-off, in days when over 24 h (the 07/12 board: 4,230 min)', () => {
  assert.equal(M.cutoffLeft(20261204, 1830, 20261207, 1700), 4230);
  assert.deepEqual(M.daysLeft(4230), { days: 2, rest: 1350 });
  assert.deepEqual(M.daysLeft(1440), { days: 1, rest: 0 });
  assert.deepEqual(M.daysLeft(30), { days: 0, rest: 30 });
});

test('the Express cut-off on the business clock', () => {
  assert.equal(M.cutoffLeft(20261204, 1830, 20261204, 1900), 30);
  assert.equal(M.cutoffLeft(20261204, 1830, 20261204, 1700), -90);
  assert.equal(M.cutoffLeft(20261204, 1830, 20261205, 1700), 1350);
  assert.equal(M.cutoffLeft(0, 1830, 20261204, 1900), null);
});

test('the 561/2006 verdicts and ring limits follow CTDRVMX / CTDRVEX / CTEXTMX', () => {
  assert.equal(M.verdict(540, ctl, 0).key, 'within');
  assert.equal(M.verdict(541, ctl, 0).key, 'ext');
  assert.equal(M.verdict(600, ctl, 1).limit, 600);
  assert.equal(M.verdict(601, ctl, 0).key, 'over');
  assert.equal(M.verdict(599, ctl, 2).key, 'exhausted');
  assert.deepEqual(M.dayState(545, ctl), { key: 'ext', limit: 600 });
  assert.equal(M.ringPct(545, 600), 90.8);
  assert.equal(M.hours(545), '9 h 05');
});

test('estimates: one constants block, km x 31 l/100 km x EUR 1.661/l, 2.65 kg CO2/l', () => {
  assert.deepEqual(M.ESTIMATE, { dieselEurPerLitre: 1.661, dieselPriceWeek: '12-18/01/2026', litresPer100km: 31, kgCo2PerLitre: 2.65 });
  assert.throws(() => { 'use strict'; M.ESTIMATE.litresPer100km = 1; });
  assert.deepEqual(M.estimate(258), { km: 258, litres: 80, eur: 132.85, kgCo2: 212 });
  assert.deepEqual(M.estimate(0), { km: 0, litres: 0, eur: 0, kgCo2: 0 });
  // 2.65 is derived, not typed: IPCC 2006 defaults x the density
  const D = M.ESTIMATE_DERIVATION;
  const perKg = D.co2KgPerTJ * D.ncvTJPerGg / 1e6;
  assert.equal(Math.round(perKg * 1000) / 1000, 3.186);
  assert.equal(Math.round(perKg * D.densityKgPerLitre * 100) / 100, M.ESTIMATE.kgCo2PerLitre);
  assert.ok(D.densityKgPerLitre >= 0.820 && D.densityKgPerLitre <= 0.845, 'inside EN 590');
  assert.match(D.litresPer100kmSource, /roughly 31 L\/100 km/);
});

test('a detail ban line splits into date, window, description and INTERSECA', () => {
  const line = '06/12/2026 09:00-22:00 Divieto mezzi pesanti - Domenica    INTERSECA';
  const b = M.banLineOf(line.padEnd(68));
  assert.deepEqual([b.date, b.from, b.to, b.desc, b.hits], [20261206, 900, 2200, 'Divieto mezzi pesanti - Domenica', true]);
  assert.equal(M.banLineOf('nessuno'), null);
});

test('detail: load and trailer capacity read as numbers, the capacity bars as % of the trailer', () => {
  // DTPLTP/DTTVP (pos.), DTKG/DTTVK (kg, '.' thousands), DTM3/DTTVM (m3, ',' decimals)
  assert.equal(M.dec(' 52,56'), 52.56);
  assert.equal(M.dec(' 88,0'), 88);
  assert.equal(M.dec('27.000'), 27000);
  assert.equal(M.dec(''), 0);
  let n = 0;
  const seen = new Set();
  for (const x of only('Dettaglio viaggio')) {
    const s = x.screen;
    const trip = Number(B(s, 2, 12, 7));
    const trl = B(s, 10, 12, 7).trim();
    if (!trl || seen.has(trip) || x.writes) continue;
    seen.add(trip);
    const kg = M.dec(B(s, 11, 29, 9)), cap = M.dec(B(s, 10, 32, 6));
    const m3 = M.dec(B(s, 11, 42, 6)), m3cap = M.dec(B(s, 10, 42, 5));
    const t = TRIPS.get(trip);
    // the screen's load is the trip's (TPKG, TPM3) as stored
    assert.equal(kg, S(t.TPKG), `trip ${trip} kg`);
    assert.equal(Math.round(m3 * 100), Math.round(S(t.TPM3) * 100), `trip ${trip} m3`);
    assert.ok(cap > 0 && m3cap > 0, `trip ${trip} trailer`);
    assert.equal(M.ringPct(kg, cap), Math.max(0, Math.min(100, Math.round(kg * 1000 / cap) / 10)));
    n++;
  }
  assert.ok(n >= 40, `${n} trips`);
});

test('timeline: a trip outside the 16:00-08:00 night draws no running segment (its BBAR is all dots)', () => {
  const wdate = 20261204;
  const day = M.rowSpan(wdate, '09:00', '04/12/2026 10:00');
  assert.equal(M.tripBar(wdate, day.dep, day.eta, null), '.'.repeat(32));
  assert.equal(day.runs, false, '09:00-10:00 does not intersect the night');
  const late = M.rowSpan(wdate, '15:00', '04/12/2026 16:00');
  assert.equal(late.runs, false, 'arriving at 16:00 ends where the night starts');
  const night = M.rowSpan(wdate, '22:00', '05/12/2026 06:00');
  assert.equal(night.runs, true);
  const before = M.rowSpan(wdate, '14:00', '04/12/2026 17:00');
  assert.equal(before.runs, true, 'departs before 16:00, runs into the night');
  assert.equal(before.before, true);
});
