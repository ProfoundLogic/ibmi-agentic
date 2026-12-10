'use strict';
// The generated board program (programs/tldeptr.js) as a whole, with no
// IBM i: a Session (lib/session.js) with its real virtual display, the
// shared runtime and the seed in memory (test/memory-io.js).
//  - every recorded RPG flow (test/golden/tldeptr, test/golden/tldeptr-sweep)
//    is replayed post by post: every screen must be identical to the one
//    Genie captured from the RPG (buffer, fields, error line, cursor) and
//    the database end state must have the same changes;
//  - the cases one Genie session cannot record (a record held by another
//    job, no commitment control) follow the spec.
// The same captures are replayed against the live server and Db2 by
// test/golden/tools/replay-node.js.
//   node --test test/*.test.js

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const zlib = require('node:zlib');
const D = require('../lib/decimal');
const { Session } = require('../lib/session');
const { diff } = require('../tools/differential/screen');
const { MemoryIO, noBridge } = require('./memory-io');
const { loadSeed } = require('./seed');

const GOLD = path.join(__dirname, 'golden');
const FIELD_KEYS = ['type', 'row', 'col', 'size', 'data', 'attr', 'idx', 'bypass', 'noRender'];
const pick = (o, keys) => { const r = {}; for (const k of keys) if (o[k] !== undefined) r[k] = o[k]; return r; };
const norm = (s) => (s ? {
  buffer: s.buffer,
  layers: s.layers.map((l, i) => ({ ...(i ? { row: l.row, col: l.col } : {}), width: l.width, height: l.height, fields: l.fields.map((f) => pick(f, FIELD_KEYS)) })),
  error: s.error || '',
  cursor: { row: s.cursor.row, col: s.cursor.col },
} : null);

function load(file) {
  const b = fs.readFileSync(file);
  return JSON.parse(file.endsWith('.gz') ? zlib.gunzipSync(b).toString('utf8') : b.toString('utf8'));
}

/** A board session on the in-memory database. */
async function start(opts = {}) {
  let io;
  const s = new Session({
    program: 'TLDEPTR', library: 'MEMLIB', user: opts.user || 'AIDEMO',
    makeDb: () => noBridge(),
    makeIO: (meta, files) => (io = new MemoryIO(meta, files, opts)),
  });
  const first = await s.start();
  return { s, first, io: () => io };
}

// database end state as the recorder stores it (test/golden/tools/record-rpg.js)
const KEYS = { TLTRIP: ['TPTRIP'], TLTRPL: ['TDTRIP', 'TDSEQ'], TLSHIP: ['SHSHIP'], TLDRVR: ['DRDRVR'], TLCTL: ['CTKEY'] };
const jv = (v) => (typeof v === 'bigint' ? Number(v) : v instanceof D.Dec ? Number(v.toString()) : v);
function dbChanges(tables) {
  const seed = loadSeed();
  const out = {};
  for (const [t, keys] of Object.entries(KEYS)) {
    const changed = [];
    seed[t].rows.forEach((before, i) => {
      const after = tables[t].rows.find((r) => r._rrn === i + 1);
      const cols = {};
      for (const f of seed[t].fields) if (jv(before[f.name]) !== jv(after[f.name])) cols[f.name] = { before: jv(before[f.name]), after: jv(after[f.name]) };
      if (Object.keys(cols).length) changed.push({ key: keys.map((k) => String(jv(before[k])).trimEnd()).join('|'), columns: cols });
    });
    out[t] = changed;
  }
  return out;
}

async function replay(cap) {
  const problems = [];
  const { s, first, io } = await start();
  const check = (label, want, got) => { const d = diff(norm(want), norm(got)); if (d.length) problems.push(`${label}: ${d.slice(0, 3).join(' / ')}`); };
  check('start', cap.start.screen, first.screen);
  for (const st of cap.steps) {
    const r = await s.put(st.post);
    if (st.ended || r.ended) {
      if (!(st.ended && r.ended)) problems.push(`step ${st.n}: ended rpg ${!!st.ended} node ${!!r.ended} ${r.error ? JSON.stringify(r.error) : ''}`);
      break;
    }
    check(`step ${st.n} (${st.post})`, st.screen, r.screen);
  }
  if (!s.ended) await s.end();
  if (cap.db) {
    const mine = dbChanges(io().tables);
    for (const t of Object.keys(KEYS)) {
      const want = JSON.stringify(cap.db[t].changed);
      const got = JSON.stringify(mine[t]);
      if (want !== got) problems.push(`database ${t}: rpg ${want.slice(0, 400)} node ${got.slice(0, 400)}`);
    }
  }
  return problems;
}

for (const dir of ['tldeptr', 'tldeptr-sweep']) {
  for (const f of fs.readdirSync(path.join(GOLD, dir)).filter((x) => /^[A-Z]\d+\.json(\.gz)?$/.test(x)).sort()) {
    test(`RPG capture ${dir}/${f}`, async () => {
      const problems = await replay(load(path.join(GOLD, dir, f)));
      assert.deepEqual(problems, [], `${problems.length} differences from the RPG`);
    });
  }
}

// ---------------------------------------------------------------------------
// scripted sessions (Genie POST strings, as the captures)
const lines = (scr) => scr.buffer[23];
const msgsOf = async (s) => {
  // every message on line 24: roll the message subfile with the cursor on it
  const out = [];
  let scr = s.screen().screen;
  for (let i = 0; i < 10 && scr; i++) {
    out.push(lines(scr).slice(1, 77).trimEnd());
    if (!/\+ *$/.test(lines(scr))) break;
    scr = (await s.put('crow=24&ccol=2&aid=245')).screen;
  }
  return out;
};
const LOCK_MSG = (trip) => `Viaggio ${trip} in uso da un altro lavoro: nessuna modifica, riprovare.`;
const NO_CMT = 'Controllo di commit non disponibile: solo consultazione, nessuna modifica.';
// as recorded in F10: option 2 on 1000061 (option field 5), 22:00, GE531ZE,
// D0005, Enter shows the late-promise warning, F10 confirms
const SCHEDULE_1000061 = ['crow=15&ccol=2&aid=241&5=2', 'crow=11&ccol=30&aid=241&0=22%3A00&1=GE531ZE&2=D0005', 'crow=11&ccol=30&aid=58'];
// as recorded in F13: option 7 on 1000057 (option field 3)
const DEPART_1000057 = 'crow=11&ccol=2&aid=241&3=7';
const seedRrn = (t, k, v) => loadSeed()[t].rows.findIndex((r) => String(jv(r[k])).trimEnd() === String(v)) + 1;
const row = (io, t, k, v) => io.tables[t].rows.find((r) => String(jv(r[k])).trimEnd() === String(v));

test('spec 12: F10 on 1000061 while another job holds driver D0005: TLD0027, all rolled back', async () => {
  const { s, io } = await start({ lockedByOther: new Set([`TLDRVR:${seedRrn('TLDRVR', 'DRDRVR', 'D0005')}`]) });
  for (const p of SCHEDULE_1000061) await s.put(p);
  assert.ok((await msgsOf(s)).includes(LOCK_MSG(1000061)));
  assert.equal(row(io(), 'TLTRIP', 'TPTRIP', 1000061).TPSTAT, 'C');
  assert.equal(row(io(), 'TLDRVR', 'DRDRVR', 'D0005').DREXTUS, 0n);
  assert.ok(io().log.some((l) => l[0] === 'ROLBK'));
  await s.end();
});

test('spec 12: the same save without the lock writes trip and DREXTUS, committed', async () => {
  const { s, io } = await start();
  for (const p of SCHEDULE_1000061) await s.put(p);
  const trip = row(io(), 'TLTRIP', 'TPTRIP', 1000061);
  assert.equal(trip.TPSTAT, 'S');
  assert.equal(trip.TPETAT, 158n);
  assert.equal(trip.TPSCHU.trimEnd(), 'AIDEMO');
  assert.equal(row(io(), 'TLDRVR', 'DRDRVR', 'D0005').DREXTUS, 1n);
  assert.ok(io().log.some((l) => l[0] === 'COMMIT'));
  await s.end();
});

test('spec 12: option 7 on 1000057 with a shipment held by another job: TLD0027, nothing moved', async () => {
  const { s, io } = await start({ lockedByOther: new Set([`TLSHIP:${seedRrn('TLSHIP', 'SHSHIP', 261200760)}`]) });
  await s.put(DEPART_1000057);
  assert.ok((await msgsOf(s)).includes(LOCK_MSG(1000057)));
  assert.equal(row(io(), 'TLTRIP', 'TPTRIP', 1000057).TPSTAT, 'S');
  const seed = loadSeed();
  for (const l of seed.TLTRPL.rows.filter((x) => x.TDTRIP === 1000057n)) assert.equal(row(io(), 'TLSHIP', 'SHSHIP', l.TDSHIP).SHSTAT, 'L');
  await s.end();
});

test('no commitment control: TLD0030 on the first board, option 7 refused', async () => {
  const { s, first, io } = await start({ notJournaled: new Set(['TLTRIP']) });
  assert.equal(lines(first.screen).slice(1).trimEnd(), NO_CMT);
  await s.put(DEPART_1000057);
  assert.ok((await msgsOf(s)).includes(NO_CMT));
  assert.equal(row(io(), 'TLTRIP', 'TPTRIP', 1000057).TPSTAT, 'S');
  assert.ok(!io().log.some((l) => l[0] === 'UPDATE'));
  await s.end();
});

// ---------------------------------------------------------------------------
// two jobs on one database (MemoryIO.shared): record locks as the RPG's
// commitment control *CHG keeps them
const optionField = (scr, trip) => {
  const r = scr.buffer.findIndex((l) => l.slice(4, 11) === String(trip)) + 1;
  const f = scr.layers[0].fields.find((x) => x.type === 'I' && x.row === r && x.col === 2);
  assert.ok(f, `no option field for trip ${trip}`);
  return f;
};
const option = (scr, trip, opt) => { const f = optionField(scr, trip); return `crow=${f.row}&ccol=${f.col}&aid=241&${f.idx}=${opt}`; };
const CHANGED_MSG = (trip, st) => `Viaggio ${trip} cambiato da un altro lavoro (stato ${st}): non eseguito.`;

test('spec 12: an UNLOCKed trip is free at once: option 7 fails its recheck, the other job\'s option 9 completes', async () => {
  // A types 7 on 1000057 (S).  Pass 1 (no lock) accepts it; while A's
  // CHAIN for update waits, B departs the trip (S -> D) and commits; A gets
  // the record, finds D and UNLOCKs it (TLD0024).  B's option 9 then needs
  // the same record: it must be free at once, not after A's next COMMIT.
  const shared = MemoryIO.shared();
  const b = await start({ shared, user: 'OPERB' });
  let raced = false;
  const a = await start({
    shared,
    beforeLock: async (file, kv) => {
      if (raced || file !== 'TLTRIP' || String(kv[0]) !== '1000057') return;
      raced = true;
      await b.s.put(DEPART_1000057);
    },
  });
  await a.s.put(option(a.first.screen, 1000057, '7'));
  assert.ok(raced, 'option 7 never read the trip for update');
  assert.equal(row(b.io(), 'TLTRIP', 'TPTRIP', 1000057).TPSTAT, 'D');
  assert.ok((await msgsOf(a.s)).includes(CHANGED_MSG(1000057, 'D')));
  assert.ok(!a.io().locks.has(`TLTRIP:${seedRrn('TLTRIP', 'TPTRIP', 1000057)}`), 'A still holds trip 1000057');
  // B's option 9 on the same trip gets the record at once: no TLD0027
  await b.s.put(option(b.s.screen().screen, 1000057, '9'));
  const msgs = await msgsOf(b.s);
  assert.ok(!msgs.includes(LOCK_MSG(1000057)), msgs.join(' | '));
  assert.equal(row(b.io(), 'TLTRIP', 'TPTRIP', 1000057).TPSTAT, 'A');
  for (const l of loadSeed().TLTRPL.rows.filter((x) => x.TDTRIP === 1000057n)) assert.equal(row(b.io(), 'TLSHIP', 'SHSHIP', l.TDSHIP).SHSTAT, 'A');
  await a.s.end();
  await b.s.end();
});

test('spec 12: a changed record stays locked until COMMIT; an unchanged one goes with UNLOCK', async () => {
  // the lock rules of test/memory-io.js themselves, on one TLTRIP record
  const shared = MemoryIO.shared();
  const meta = { files: { TLTRIP: { pf: 'TLTRIP', keys: ['TPTRIP'], fields: loadSeed().TLTRIP.fields } }, formats: { TLTRIPR: { file: 'TLTRIP' } } };
  const files = { TLTRIP: { type: 'U', keyed: true } };
  const rt = { lastError: false, fileStateOf: () => ({}), set() {}, ext: () => null };
  const one = new MemoryIO(meta, files, { shared });
  const two = new MemoryIO(meta, files, { shared });
  const rrn = seedRrn('TLTRIP', 'TPTRIP', 1000057);
  await one.openCommit('TLTRIP');
  one.held.TLTRIP = rrn; one.acquire('TLTRIP', rrn);
  const rec = shared.tables.TLTRIP.rows.find((r) => r._rrn === rrn);
  assert.equal(two.lockable('TLTRIP', rec), false);
  await one.unlock(rt, 'TLTRIP');
  assert.equal(two.lockable('TLTRIP', rec), true, 'UNLOCK frees an unchanged record');
  one.held.TLTRIP = rrn; one.acquire('TLTRIP', rrn);
  one.locks.get(`TLTRIP:${rrn}`).changed = true;
  await one.unlock(rt, 'TLTRIP');
  assert.equal(two.lockable('TLTRIP', rec), false, 'a changed record stays locked');
  await one.commit();
  assert.equal(two.lockable('TLTRIP', rec), true, 'COMMIT frees it');
});
