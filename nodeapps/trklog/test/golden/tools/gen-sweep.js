#!/usr/bin/env node
'use strict';
// gen-sweep.js - writes the sweep flows of the Departure Schedule Board
// into test/golden/tldeptr-sweep/flows, for record-rpg.js:
//
//   S01  every board date from 30/11 to 09/12: all pages in view T and C
//   S02  every origin site of the seed (TLSITE STORIG = 'Y') on the
//        business date 04/12, where seven of the twelve have no trip, in
//        views T and C, then the day before (F7, every site has trips on
//        03/12) and back (F8); last the site '*' again
//   D02..D08  the detail (option 5) of every trip of a board date, all
//        its shipment pages (one flow per date that has trips)
//   P01  every confirmed trip: option 2, Enter with nothing typed, F4 on
//        the departure (the quarter-hour prompt) with all its pages
//
// The board order of the trips is computed from the seed SQL with the
// TLTRIPL1 key (origin, date, departure, trip) in EBCDIC order.  Nothing in
// these flows writes to the database.
//   node nodeapps/trklog/test/golden/tools/gen-sweep.js

const fs = require('fs');
const path = require('path');
const { loadSeed } = require('../../seed.js');
const { compare: cmpChar } = require('../../../lib/ebcdic.js');

// seed values are BigInt (no decimals) or Dec; the board keys are all integers
const cmp = (a, b) => (BigInt(a) < BigInt(b) ? -1 : BigInt(a) > BigInt(b) ? 1 : 0);
const addDays = (iso, n) => { const t = new Date(Date.UTC(Number(iso) / 10000 | 0, (Number(iso) / 100 | 0) % 100 - 1, Number(iso) % 100 + n)); return t.getUTCFullYear() * 10000 + (t.getUTCMonth() + 1) * 100 + t.getUTCDate(); };

const OUT = path.resolve(__dirname, '../tldeptr-sweep/flows');
fs.mkdirSync(OUT, { recursive: true });
const seed = loadSeed();
const trips = seed.TLTRIP.rows.filter((t) => 'CSDA'.includes(t.TPSTAT));
const nShip = new Map();
for (const l of seed.TLTRPL.rows) nShip.set(l.TDTRIP, (nShip.get(l.TDTRIP) || 0) + 1);

const fmtDate = (d) => { const s = String(d); return `${s.slice(6, 8)}/${s.slice(4, 6)}/${s.slice(0, 4)}`; };
function board(date, view = 'T') {
  return trips.filter((t) => t.TPDATE === date && (view === 'T' || t.TPSTAT === 'C')).sort((a, b) =>
    cmpChar(a.TPORIG, b.TPORIG) || cmp(a.TPDEPT, b.TPDEPT) || cmp(a.TPTRIP, b.TPTRIP));
}
const pages = (n, size) => Math.max(1, Math.ceil(n / size));
const setDate = (date) => ({ key: 'enter', cursor: [3, 22], fields: { '3,22': fmtDate(date) }, expect: [fmtDate(date)], note: `board date ${fmtDate(date)}` });
const write = (flow) => fs.writeFileSync(path.join(OUT, flow.id + '.json'), JSON.stringify(flow, null, 1) + '\n');

// S01: board pages of every date
const s01 = { id: 'S01', title: 'Board: every date 30/11-09/12, all pages, views T and C', spec: ['3', '12'], steps: [] };
for (let day = 0; day < 10; day++) {
  const d = addDays(20261130, day);
  const dateN = BigInt(d);
  s01.steps.push(setDate(d));
  for (const view of ['T', 'C']) {
    const n = board(dateN, view).length;
    if (view === 'C') s01.steps.push({ key: 'f11', expect: ['Da programmare (C)'], note: `${fmtDate(d)} view C, ${n} trips` });
    for (let p = 1; p < pages(n, 6); p++) s01.steps.push({ key: 'pgdn', note: `${fmtDate(d)} view ${view} page ${p + 1}` });
    s01.steps.push({ key: 'pgdn', expect: ['TLD0012'.length ? 'Fine elenco' : ''], note: 'past the last page' });
    if (view === 'C') s01.steps.push({ key: 'f11', expect: ['Tutti i viaggi'], note: 'back to view T' });
  }
}
s01.steps.push({ key: 'f3', note: 'end' });

// S02: the board of every origin site
const BUSDATE = BigInt(seed.TLCTL.rows[0].CTBUSDT);
const origins = seed.TLSITE.rows.filter((r) => r.STORIG === 'Y').map((r) => r.STSITE).sort(cmpChar);
const setSite = (site, note) => ({ key: 'enter', cursor: [2, 22], fields: { '2,22': site }, note });
const s02 = { id: 'S02', title: `Board of each of the ${origins.length} origin sites on ${fmtDate(BUSDATE)} (views T and C) and the day before`, spec: ['3', '7.1'], steps: [] };
const siteBoard = (site, date) => board(date).filter((t) => t.TPORIG === site);
for (const site of origins) {
  const n = siteBoard(site, BUSDATE).length;
  const nc = siteBoard(site, BUSDATE).filter((t) => t.TPSTAT === 'C').length;
  s02.steps.push({ ...setSite(site, `site ${site}: ${n} trips on ${fmtDate(BUSDATE)}`), expect: n ? [site] : [site, 'Nessun viaggio da visualizzare'] });
  for (let p = 1; p < pages(n, 6); p++) s02.steps.push({ key: 'pgdn', note: `${site} page ${p + 1}` });
  s02.steps.push({ key: 'pgdn', note: `${site}: past the last page` });
  s02.steps.push({ key: 'f11', expect: ['Da programmare (C)'], note: `${site} view C, ${nc} trips` });
  s02.steps.push({ key: 'f11', expect: ['Tutti i viaggi'], note: 'back to view T' });
  const prev = addDays(Number(BUSDATE), -1);
  s02.steps.push({ key: 'f7', expect: [fmtDate(prev)], note: `${site}: ${siteBoard(site, BigInt(prev)).length} trips on ${fmtDate(prev)}` });
  s02.steps.push({ key: 'f8', expect: [fmtDate(BUSDATE)], note: `${site}: back to ${fmtDate(BUSDATE)}` });
}
s02.steps.push({ ...setSite('*', 'all sites again'), expect: ['Tutte le sedi'] });
s02.steps.push({ key: 'f3', note: 'end' });

// D: details of every trip, one flow per date
const dates = [...new Set(trips.map((t) => t.TPDATE))].sort((a, b) => cmp(a, b));
const counts = {};
for (const date of dates) {
  const list = board(date);
  counts[fmtDate(date)] = list.length;
  const id = 'D' + String(date).slice(6, 8);
  const flow = { id, title: `Detail of every trip of ${fmtDate(date)} (${list.length} trips), all shipment pages`, spec: ['6', '12'], steps: [setDate(date)] };
  list.forEach((t, i) => {
    const page = Math.floor(i / 6), row = 9 + 2 * (i % 6);
    flow.steps.push({ key: 'f5', note: 'board page 1' });
    for (let p = 0; p < page; p++) flow.steps.push({ key: 'pgdn' });
    const trip = String(t.TPTRIP);
    flow.steps.push({ key: 'enter', cursor: [row, 2], fields: { [`${row},2`]: '5' }, expect: ['Dettaglio viaggio', trip], note: `detail ${trip} (${t.TPSTAT}, ${nShip.get(t.TPTRIP) || 0} shipments)` });
    for (let p = 1; p < pages(nShip.get(t.TPTRIP) || 0, 7); p++) flow.steps.push({ key: 'pgdn', expect: [trip], note: `${trip} shipments page ${p + 1}` });
    flow.steps.push({ key: 'f12', expect: ['Quadro partenze linee'], note: 'back to the board' });
  });
  flow.steps.push({ key: 'f3', note: 'end' });
  write(flow);
}

// P01: time prompt of every confirmed trip
const p01 = { id: 'P01', title: 'Every confirmed trip: option 2, Enter with nothing typed, F4 departure-time prompt, all pages', spec: ['5', '7.4'], steps: [] };
for (const date of dates) {
  const list = board(date);
  let first = true;
  list.forEach((t, i) => {
    if (t.TPSTAT !== 'C') return;
    if (first) { p01.steps.push(setDate(date)); first = false; }
    const page = Math.floor(i / 6), row = 9 + 2 * (i % 6);
    const trip = String(t.TPTRIP);
    p01.steps.push({ key: 'f5', note: 'board page 1' });
    for (let p = 0; p < page; p++) p01.steps.push({ key: 'pgdn' });
    p01.steps.push({ key: 'enter', cursor: [row, 2], fields: { [`${row},2`]: '2' }, expect: ['Programmazione viaggio', trip], note: `schedule ${trip}` });
    p01.steps.push({ key: 'enter', cursor: [11, 30], note: `${trip}: Enter with nothing typed` });
    p01.steps.push({ key: 'f4', cursor: [11, 30], expect: ['Selezione ora di partenza'], note: `${trip}: F4 on the departure` });
    for (let p = 0; p < 4; p++) p01.steps.push({ key: 'pgdn', note: `${trip}: prompt page down` });
    p01.steps.push({ key: 'f12', note: 'close the prompt' });
    p01.steps.push({ key: 'f12', expect: ['Quadro partenze linee'], note: 'back to the board' });
  });
}
p01.steps.push({ key: 'f3', note: 'end' });

write(s01);
write(s02);
write(p01);
console.log(JSON.stringify(counts), 'S01', s01.steps.length, 'S02', s02.steps.length, 'P01', p01.steps.length);
