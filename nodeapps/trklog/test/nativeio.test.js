'use strict';
// Record positioning, locking connections and the library guard of
// lib/nativeio.js, against an in-memory table that evaluates the SQL the
// module generates.
const test = require('node:test');
const assert = require('node:assert/strict');
const { Runtime } = require('../lib/rpg');
const { NativeIO, checkLibrary } = require('../lib/nativeio');
const { Session } = require('../lib/session');

const FIELDS = [
  { name: 'K1', t: 'A', len: 3, dec: 0 },
  { name: 'K2', t: 'P', len: 3, dec: 0 },
  { name: 'DATA', t: 'A', len: 5, dec: 0 },
];

/** Minimal evaluator for the statements NativeIO generates. */
class FakeDb {
  constructor(rows) {
    this.rows = rows.map((r, i) => ({ ...r, K1: r.K1.padEnd(3, ' '), RRN__: i + 1 }));
    this.calls = [];
  }

  where(sql, params) {
    const m = / where (.*?)(?: order by | with | fetch | for update|$)/.exec(sql);
    if (!m) return () => true;
    let i = 0;
    const p = params.slice();
    // As idb-connector does: a string bound straight to CAST(? AS DECIMAL
    // or NUMERIC) arrives as 0; through VARCHAR first it keeps its value.
    const js = m[1]
      .replace(/cast\(cast\(\? as varchar\(40\)\) as [A-Za-z]+\(\d+, \d+\)\)|cast\(\? as ([A-Za-z]+)\(\d+(?:, \d+)?\)\)|\?/g, (all, bareType) => {
        const n = i++;
        if (bareType && /^(decimal|numeric)$/i.test(bareType)) p[n] = '0';
        return `$p[${n}]`;
      })
      .replace(/\b([A-Z][A-Z0-9_]*)\b/g, 'r.$1')
      .replace(/rrn\(t\)/g, 'r.RRN__')
      .replace(/ = /g, ' === ')
      .replace(/ and /g, ' && ')
      .replace(/ or /g, ' || ');
    // numbers compare as numbers, characters as strings
    const conv = p.map((v) => (/^-?\d+(\.\d+)?$/.test(v) ? Number(v) : v));
    // eslint-disable-next-line no-new-func
    const f = new Function('r', '$p', `return ${js};`);
    return (r) => f(r, conv);
  }

  order(a, b) {
    for (const k of ['K1', 'K2', 'RRN__']) {
      if (a[k] < b[k]) return -1;
      if (a[k] > b[k]) return 1;
    }
    return 0;
  }

  async query(sql, params = [], conn) {
    this.calls.push({ sql, params, conn });
    assert.ok(!/ where\s*(order|with|fetch|$)/.test(sql), 'empty WHERE: ' + sql);
    const ok = this.where(sql, params);
    let rows = this.rows.filter(ok).sort((a, b) => this.order(a, b));
    const n = /fetch first (\d+) rows? only/.exec(sql);
    if (n) rows = rows.slice(0, Number(n[1]));
    return rows.map((r) => ({ ...r, DATA: r.DATA.padEnd(5, ' ') }));
  }

  async exec(sql, params = [], conn) {
    this.calls.push({ sql, params, conn });
    if (/^insert/.test(sql)) {
      this.rows.push({ K1: params[0], K2: Number(params[1]), DATA: params[2].trimEnd(), RRN__: this.rows.length + 1 });
    }
    if (/^update/.test(sql)) {
      const r = this.rows.find((x) => x.RRN__ === Number(params[3]));
      Object.assign(r, { K1: params[0], K2: Number(params[1]), DATA: params[2].trimEnd() });
    }
    return 1;
  }

  async commit(conn) { this.calls.push({ op: 'commit', conn }); }

  async hold(key, sql, params = [], conn) {
    const rows = await this.query(sql, params, conn);
    this.calls[this.calls.length - 1] = { op: 'hold', key, conn, sql };
    return rows.slice(0, 1);
  }

  async release(key, conn) { this.calls.push({ op: 'release', key, conn }); }

  async rollback(conn) { this.calls.push({ op: 'rollback', conn }); }
}

function setup(rows, usage = 'U') {
  const db = new FakeDb(rows);
  const prog = {
    FILES: { TF: { name: 'TF', type: usage, keyed: true, rename: {} } },
    DSS: {}, CONSTS: {}, CTDATA: {}, KLISTS: {},
    DEFS: {},
    program: () => async () => {},
  };
  const extDefs = Object.fromEntries(FIELDS.map((f) => [f.name, { t: f.t, len: f.len, dec: f.dec }]));
  const io = new NativeIO(db, 'TESTLIB', { TF: { pf: 'TF', keys: ['K1', 'K2'], format: 'TFR', fields: FIELDS } }, { TFR: { file: 'TF' } }, prog.FILES);
  const rt = new Runtime(prog, { display: null, nativeio: io, extDefs, formats: { TFR: { fields: FIELDS } } });
  return { db, io, rt, st: () => rt.fileStateOf('TF') };
}

const DATA = [
  { K1: 'B', K2: 2, DATA: 'b2' },
  { K1: 'A', K2: 1, DATA: 'a1' },
  { K1: 'B', K2: 1, DATA: 'b1' },
  { K1: 'C', K2: 1, DATA: 'c1' },
  { K1: 'B', K2: 1, DATA: 'b1bis' },
];

test('SETLL on an exact key: %EQUAL and %FOUND on, READ starts at that key', async () => {
  const { rt, st } = setup(DATA);
  await rt.$.setll(['B'], 'TFR');
  assert.equal(st().equal, true);
  assert.equal(st().found, true);
  const got = [];
  for (;;) {
    await rt.$.read('TFR');
    if (st().eof) break;
    got.push(rt.v.DATA.trim());
  }
  // no equality filter: READ continues past the B group to the end
  assert.deepEqual(got, ['b1', 'b1bis', 'b2', 'c1']);
});

test('SETLL between keys: %FOUND on, %EQUAL off, READ starts at the next key', async () => {
  const { rt, st } = setup(DATA);
  await rt.$.setll(['AZ'], 'TFR');
  assert.equal(st().equal, false);
  assert.equal(st().found, true);
  await rt.$.read('TFR');
  assert.equal(rt.v.DATA.trim(), 'b1');
  await rt.$.setll(['D'], 'TFR');
  assert.equal(st().found, false);
  assert.equal(st().equal, false);
  await rt.$.read('TFR');
  assert.equal(st().eof, true);
});

test('SETLL on full key with a duplicate key positions before the first duplicate', async () => {
  const { rt, st } = setup(DATA);
  await rt.$.setll(['B', 1], 'TFR');
  assert.equal(st().equal, true);
  await rt.$.reade(['B', 1], 'TFR');
  assert.equal(rt.v.DATA.trim(), 'b1');
  await rt.$.reade(['B', 1], 'TFR');
  assert.equal(rt.v.DATA.trim(), 'b1bis');
  await rt.$.reade(['B', 1], 'TFR');
  assert.equal(st().eof, true);
});

test('READE compares the next record: a different key gives %EOF, no restart of a group', async () => {
  const { rt, st } = setup(DATA);
  await rt.$.setll(['A'], 'TFR');
  await rt.$.reade(['A'], 'TFR');
  assert.equal(rt.v.DATA.trim(), 'a1');
  // the next record is B/1: READE with key B returns it (the B group
  // starts right after the position), it does not go back to the start
  await rt.$.reade(['B'], 'TFR');
  assert.equal(st().eof, false);
  assert.equal(rt.v.DATA.trim(), 'b1');
  // next record is B/1 bis; READE with key A is %EOF and does not move
  await rt.$.reade(['A'], 'TFR');
  assert.equal(st().eof, true);
  await rt.$.read('TFR');
  assert.equal(rt.v.DATA.trim(), 'b1bis');
});

test('CHAIN positions after the record it read', async () => {
  const { rt, st } = setup(DATA, 'I');
  await rt.$.chain(['B', 2], 'TFR', '');
  assert.equal(st().found, true);
  assert.equal(rt.v.DATA.trim(), 'b2');
  await rt.$.read('TFR');
  assert.equal(rt.v.DATA.trim(), 'c1');
  await rt.$.chain(['Q'], 'TFR', '');
  assert.equal(st().found, false);
});

test('CHAIN on a duplicate key, then READ: the next duplicate, not the same record again', async () => {
  const { rt } = setup(DATA, 'I');
  await rt.$.chain(['B', 1], 'TFR', '');
  assert.equal(rt.v.DATA.trim(), 'b1');
  await rt.$.read('TFR');
  assert.equal(rt.v.DATA.trim(), 'b1bis');
  await rt.$.read('TFR');
  assert.equal(rt.v.DATA.trim(), 'b2');
});

test('READ across read-ahead block boundaries returns every record once, in key order', async () => {
  for (const size of [1, 2, 3, 200]) {
    const { rt, io, st } = setup(DATA, 'I');
    io.blockSize = size;
    await rt.$.setll(rt.$.fig('*LOVAL'), 'TFR');
    const got = [];
    for (;;) {
      await rt.$.read('TFR');
      if (st().eof) break;
      got.push(rt.v.DATA.trim());
      assert.ok(got.length <= DATA.length, `block ${size}: endless read ${got.join(',')}`);
    }
    assert.deepEqual(got, ['a1', 'b1', 'b1bis', 'b2', 'c1'], `block size ${size}`);
  }
});

test('SETLL *LOVAL and an arrival-sequence file never produce an empty WHERE', async () => {
  const { rt, db, st } = setup(DATA);
  await rt.$.setll(rt.$.fig('*LOVAL'), 'TFR');
  assert.equal(st().found, true);
  await rt.$.read('TFR');
  assert.equal(rt.v.DATA.trim(), 'a1');
  for (const c of db.calls) if (c.sql) assert.ok(!/ where\s*(order|with|fetch|$)/.test(c.sql), c.sql);
});

test('read for update locks on the file\'s own connection; UPDATE commits there at once', async () => {
  const { rt, db } = setup(DATA);
  await rt.$.chain(['C'], 'TFR', 'E');
  const chain = db.calls.find((c) => c.sql && /keep exclusive locks/.test(c.sql));
  assert.equal(chain.conn, 'L:TF');
  rt.set('DATA', 'c1new');
  await rt.$.update('TFR', 'E');
  const i = db.calls.findIndex((c) => c.sql && /^update/.test(c.sql));
  assert.equal(db.calls[i].conn, 'L:TF');
  assert.deepEqual(db.calls[i + 1], { op: 'commit', conn: 'L:TF' });
  assert.equal(db.rows.find((r) => r.K1 === 'C  ').DATA, 'c1new');
  // a WRITE goes through the autocommit connection, durable at once
  rt.set('K1', 'D'); rt.set('K2', 1); rt.set('DATA', 'd1');
  await rt.$.dbWrite('TFR', 'E');
  assert.equal(db.calls[db.calls.length - 1].conn, undefined);
});

test('a second read for update of the same file releases the first lock', async () => {
  const { rt, db } = setup(DATA);
  await rt.$.chain(['A'], 'TFR', 'E');
  await rt.$.chain(['C'], 'TFR', 'E');
  const ops = db.calls.map((c) => c.op || (/keep exclusive/.test(c.sql) ? 'lock' : 'q'));
  assert.deepEqual(ops, ['lock', 'rollback', 'lock']);
});

test('commitment control: a read for update is a hold on "C"; UNLOCK closes it, nothing rolled back', async () => {
  const { rt, db, io } = setup(DATA);
  io.cmt.add('TF');
  await rt.$.chain(['C'], 'TFR', 'E');
  assert.equal(rt.v.DATA.trim(), 'c1');
  const ops = () => db.calls.map((c) => (c.op ? `${c.op}:${c.conn}` : /^select/.test(c.sql) ? `find:${c.conn || 'main'}` : 'sql'));
  assert.deepEqual(ops(), ['find:main', 'hold:C']);
  assert.match(db.calls[1].sql, /where rrn\(t\) = \? for update$/);
  await rt.$.unlock('TF');
  // a rollback would undo the pending changes of the transaction too
  assert.deepEqual(ops(), ['find:main', 'hold:C', 'release:C']);
  // the next read for update frees the record held before the same way
  await rt.$.chain(['A'], 'TFR', 'E');
  await rt.$.chain(['B'], 'TFR', 'E');
  assert.deepEqual(ops().slice(3), ['find:main', 'hold:C', 'release:C', 'find:main', 'hold:C']);
});

test('UNLOCK(E): a release that fails sets %ERROR and returns; UNLOCK without (E) ends the program', async () => {
  for (const cmt of [true, false]) {
    const { rt, db, io } = setup(DATA);
    if (cmt) io.cmt.add('TF');
    const fail = async () => { throw new Error('database bridge is closed'); };
    await rt.$.chain(['C'], 'TFR', 'E');
    db.release = fail; db.rollback = fail;
    await rt.$.unlock('TF', 'E');
    assert.equal(rt.lastError, true, `${cmt ? 'commit' : 'plain'} file: %ERROR`);
    await rt.$.chain(['A'], 'TFR', 'E').catch(() => {});
    io.lastRrn.TF = 1;
    await assert.rejects(rt.$.unlock('TF'), /I\/O error on UNLOCK TF: database bridge is closed/);
  }
  // a successful UNLOCK(E) leaves %ERROR off
  const { rt } = setup(DATA);
  await rt.$.chain(['C'], 'TFR', 'E');
  rt.lastError = true;
  await rt.$.unlock('TF', 'E');
  assert.equal(rt.lastError, false);
});

test('commitment control: UPDATE stays pending on "C" and its hold is closed, no commit', async () => {
  const { rt, db, io } = setup(DATA);
  io.cmt.add('TF');
  await rt.$.chain(['C'], 'TFR', 'E');
  rt.set('DATA', 'c1new');
  await rt.$.update('TFR', 'E');
  const tail = db.calls.slice(-2);
  assert.match(tail[0].sql, /^update/);
  assert.equal(tail[0].conn, 'C');
  assert.deepEqual(tail[1], { op: 'release', key: 'TF', conn: 'C' });
  assert.ok(!db.calls.some((c) => c.op === 'commit' || c.op === 'rollback'));
  // nothing left to release: UNLOCK after UPDATE calls nothing
  const n = db.calls.length;
  await rt.$.unlock('TF');
  assert.equal(db.calls.length, n);
});

test('the shared base library is refused before any database call', () => {
  assert.throws(() => checkLibrary('AIDEMOBASE'), /shared base library/);
  assert.throws(() => checkLibrary('aidemobase'), /shared base library/);
  assert.throws(() => checkLibrary(''), /not valid/);
  assert.equal(checkLibrary('aitsk00001'), 'AITSK00001');
  let made = 0;
  assert.throws(() => new Session({ program: 'TLLOADR', library: 'AIDEMOBASE', makeDb: () => { made++; return {}; } }), /shared base library/);
  assert.equal(made, 0);
});

test('session user profile: optional, validated, upper-cased', () => {
  assert.equal(new Session({ program: 'TLLOADR', library: 'TESTLIB' }).user, undefined);
  assert.equal(new Session({ program: 'TLLOADR', library: 'TESTLIB', user: 'operator' }).user, 'OPERATOR');
  assert.throws(() => new Session({ program: 'TLLOADR', library: 'TESTLIB', user: 'bad name' }), /not valid/);
});

test('a bridge that does not acknowledge a hold is refused: it would lock nothing', async () => {
  const { EventEmitter } = require('node:events');
  const { PassThrough } = require('node:stream');
  const readline = require('node:readline');
  const { Bridge } = require('../lib/db');
  const bridgeOf = (ack) => new Bridge('TESTLIB', {
    spawn: () => {
      const p = new EventEmitter();
      p.stdin = new PassThrough(); p.stdout = new PassThrough(); p.stderr = new PassThrough();
      p.kill = () => {};
      p.stdout.write(JSON.stringify({ ready: true, libl: [], user: 'T' }) + '\n');
      readline.createInterface({ input: p.stdin }).on('line', (l) => {
        const req = JSON.parse(l);
        p.stdout.write(JSON.stringify({ id: req.id, rows: [{ X: 1 }], ...(ack ? { held: true } : {}) }) + '\n');
      });
      return p;
    },
  });
  const old = bridgeOf(false);
  await assert.rejects(old.hold('TF', 'select 1 from x for update', [], 'C'), /does not support record holds/);
  old.close();
  const now = bridgeOf(true);
  assert.deepEqual(await now.hold('TF', 'select 1 from x for update', [], 'C'), [{ X: 1 }]);
  now.close();
});
