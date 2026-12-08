'use strict';
/*
 * The Departure Board's read-only data providers (ui/server/tldeptr.js)
 * and the data route (ui/server/routes.js), against stand-ins for the
 * session's SELECT that answer from fixtures:
 *
 *   - promises counts every shipment line of a trip, as CHKLATE reads every
 *     TLTRPL row (no limit): a late shipment past the 999th line is counted;
 *   - a lookup that overlaps the end of the session (the bridge closes
 *     while the SELECT runs, or before the next one starts) answers 409
 *     "session has ended", never an unexplained 500, for the board's and
 *     the Load Builder's lookups alike; a real SQL error is still a 500.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const { data } = require('../server/tldeptr');
const { handle } = require('../server/routes');
const M = require('../web/views/tldeptr-model');

/** A SELECT stand-in: rows from a fixture, honouring "fetch first n rows only". */
function fixtureSelect(rowsFor) {
  return async function select(sql, params) {
    let rows = rowsFor(sql, params || []);
    const m = /\bfetch\s+first\s+(\d+)\s+rows?\s+only\b/i.exec(sql);
    if (m) rows = rows.slice(0, Number(m[1]));
    return rows;
  };
}
function ctxOf(select, query, session) {
  return {
    session: session || { program: 'TLDEPTR', ended: false, db: { closed: false }, rt: null },
    library: 'TESTLIB',
    query: new URLSearchParams(query || {}),
    select,
  };
}

test('promises: every shipment line of the trip, a late one past line 999 included (CHKLATE has no limit)', async () => {
  const eta = 20261205;
  // 1,200 lines, all on time except line 1,100
  const lines = [];
  for (let i = 1; i <= 1200; i++) lines.push({ TDSHIP: 300000000 + i, SHPROM: i === 1100 ? 20261204 : 20261210 });
  const select = fixtureSelect((sql) => (/from TESTLIB\/TLTRPL/.test(sql) ? lines : []));
  const out = await data.promises(ctxOf(select, { trip: '1000999' }));
  assert.equal(out.shipments.length, 1200);
  assert.equal(M.lateCount(out.shipments, eta), 1, 'the late shipment on line 1,100 is counted');
});

test('promises: a shipment line with no TLSHIP record is not late (CHKLATE: %FOUND(TLSHIP) AND SHPROM < WETAD)', async () => {
  const select = fixtureSelect(() => [{ TDSHIP: 1, SHPROM: null }, { TDSHIP: 2, SHPROM: 20261201 }]);
  const out = await data.promises(ctxOf(select, { trip: '1000061' }));
  assert.equal(M.lateCount(out.shipments, 20261205), 1);
});

/**
 * GET /api/ui/<s>/data/<name> through ui/server/routes.js with a stand-in
 * session whose bridge closes while the SELECT runs (the program ended by
 * F3, or the session ended, during the lookup), or fails for another reason.
 */
async function route(program, name, query, onQuery) {
  const session = { program, library: 'TESTLIB', ended: false, queue: Promise.resolve(), rt: null };
  session.db = { closed: false, query: (sql, params) => onQuery(session, sql, params) };
  const sessions = new Map([['abc123', session]]);
  let answer = null;
  const send = (res, status, body) => { answer = { status, body }; };
  const url = new URL(`http://x/api/ui/abc123/data/${name}${query ? '?' + query : ''}`);
  await handle({ method: 'GET' }, {}, { url, sessions, send });
  return answer;
}
const closesDuring = (session) => { session.ended = true; session.db.closed = true; return Promise.reject(new Error('database bridge is closed')); };

test('a lookup that overlaps the end of the session answers 409, not 500 (every board and Load Builder lookup)', async () => {
  const lookups = [
    ['TLDEPTR', 'night', ''], ['TLDEPTR', 'crews', 'trips=1000061'], ['TLDEPTR', 'promises', 'trip=1000061'],
    ['TLDEPTR', 'transit', 'line=MI1-PD1'], ['TLDEPTR', 'bans', 'from=20261204&to=20261205'], ['TLDEPTR', 'network', ''],
    ['TLLOADR', 'network', ''], ['TLLOADR', 'trailer', 'plate=XH453PB'],
  ];
  for (const [program, name, query] of lookups) {
    const a = await route(program, name, query, closesDuring);
    assert.deepEqual(a, { status: 409, body: { error: 'session has ended' } }, program + ' ' + name);
  }
});

test('a bridge that closed before the session noticed also answers 409', async () => {
  const a = await route('TLDEPTR', 'crews', 'trips=1000061', (session) => { session.db.closed = true; return Promise.reject(new Error('database bridge is closed')); });
  assert.equal(a.status, 409);
});

test('a real SQL error on a live session is still an error (500), and a bad parameter a 400', async () => {
  const a = await route('TLDEPTR', 'crews', 'trips=1000061', () => Promise.reject(new Error('SQL0204 TLTRIP in TESTLIB type *FILE not found')));
  assert.equal(a.status, 500);
  assert.match(a.body.error, /SQL0204/);
  const b = await route('TLDEPTR', 'crews', 'trips=x', () => Promise.resolve([]));
  assert.equal(b.status, 400);
});
