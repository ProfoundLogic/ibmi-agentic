'use strict';
// memory-io.js - an in-memory stand-in for lib/nativeio.js, for tests only:
// the trklog seed (test/seed.js) as tables, read in the key order of the
// file the program opened (EBCDIC for character keys, then relative record
// number), with the record locks and commitment control of NativeIO:
//
//   new MemoryIO(meta, progFiles, { lockedByOther, notJournaled, shared })
//     lockedByOther  Set of 'TABLE:rrn': records another job holds (a read
//                    for update of one fails like a lock wait that expired)
//     notJournaled   Set of physical files that cannot be opened under
//                    commitment control
//     shared         MemoryIO.shared(): one set of tables and record locks
//                    for several sessions, so two "jobs" contend for records
//     beforeLock     async (file, keyValues) called by each read for update
//                    before it looks for the record: another job's work
//                    that lands while this job waits for the lock
//
// Record locks follow the RPG: without commitment control a record read for
// update is released by UPDATE, UNLOCK, the next read for update of the file
// or CLOSE; under commitment control (*CHG) the same, except that a changed
// record stays locked until the COMMIT or ROLBK.
//   io.tables        { TLTRIP: { fields, rows: [{..., _rrn}] } }, live
//   io.log           ['COMMIT'], ['ROLBK'], ['UPDATE', file, rrn] ...
//
// Session({ makeIO }) uses it instead of NativeIO, so a whole program runs
// with its real display and screens and no IBM i.

const D = require('../lib/decimal');
const EB = require('../lib/ebcdic');
const { RpgError, Fig, isNum } = require('../lib/rpg');
const { loadSeed } = require('./seed');

const toDec = (v) => (typeof v === 'bigint' ? D.dec(v.toString()) : D.dec(v));

class MemoryIO {
  constructor(meta, progFiles, opts = {}) {
    this.files = meta.files;
    this.formats = meta.formats;
    this.progFiles = progFiles;
    this.lockedByOther = opts.lockedByOther || new Set();
    this.beforeLock = opts.beforeLock || null;
    this.notJournaled = opts.notJournaled || new Set();
    const shared = opts.shared || MemoryIO.shared();
    this.tables = shared.tables;
    this.owners = shared.owners;   // 'TABLE:rrn' -> the MemoryIO that holds the record
    this.locks = new Map();        // 'TABLE:rrn' -> { cmt, changed }: this session's record locks
    this.pos = {};
    this.held = {};       // file -> rrn read for update
    this.cmt = new Set();
    this.journal = [];    // before-images of pending changes under commitment control
    this.log = [];
  }

  /** Tables and record locks for sessions that share one database. */
  static shared() {
    const tables = {};
    for (const [t, v] of Object.entries(loadSeed())) {
      tables[t] = { fields: v.fields, rows: v.rows.map((r, i) => ({ ...r, _rrn: i + 1 })) };
    }
    return { tables, owners: new Map() };
  }

  lockKey(file, rrn) { return `${this.files[file].pf}:${rrn}`; }

  acquire(file, rrn) {
    const k = this.lockKey(file, rrn);
    this.owners.set(k, this);
    if (!this.locks.has(k)) this.locks.set(k, { cmt: this.cmt.has(file), changed: false });
  }

  free(k) {
    if (this.owners.get(k) === this) this.owners.delete(k);
    this.locks.delete(k);
  }

  /** The record read for update goes, unless it was changed under commitment control. */
  releaseHeld(file) {
    const rrn = this.held[file];
    if (rrn === undefined) return;
    delete this.held[file];
    const k = this.lockKey(file, rrn);
    const lk = this.locks.get(k);
    if (lk && !lk.changed) this.free(k);
  }

  /** COMMIT / ROLBK: every lock taken under commitment control goes. */
  freeCommitted() {
    for (const f of Object.keys(this.held)) if (this.cmt.has(f)) delete this.held[f];
    for (const [k, lk] of [...this.locks]) if (lk.cmt) this.free(k);
  }

  fileOf(fmt) {
    const f = this.formats[fmt];
    if (!f) throw new RpgError(`record format ${fmt} not found`, 0);
    return f.file;
  }

  table(file) { return this.tables[this.files[file].pf]; }

  keys(file) { const pf = this.progFiles[file]; return pf && pf.keyed === false ? [] : this.files[file].keys; }

  field(file, name) { return this.files[file].fields.find((x) => x.name === name); }

  pname(file, name) { const pf = this.progFiles[file]; return pf && pf.prefix ? pf.prefix + name : name; }

  cmpVal(f, a, b) {
    if (isNum(f)) return D.cmp(toDec(a), toDec(b));
    return EB.compare(String(a).padEnd(f.len, ' '), String(b).padEnd(f.len, ' '));
  }

  /** Compare a row's first vals.length key fields with vals. */
  cmpKey(file, row, vals) {
    const ks = this.keys(file);
    for (let i = 0; i < vals.length; i++) {
      const f = this.field(file, ks[i]);
      const c = this.cmpVal(f, row[ks[i]], vals[i] instanceof D.Dec ? vals[i] : vals[i]);
      if (c) return c;
    }
    return 0;
  }

  sorted(file) {
    const ks = this.keys(file);
    return this.table(file).rows.slice().sort((a, b) => {
      for (const k of ks) { const c = this.cmpVal(this.field(file, k), a[k], b[k]); if (c) return c; }
      return a._rrn - b._rrn;
    });
  }

  keyVals(file, key) {
    return key.map((v, i) => {
      const f = this.field(file, this.keys(file)[i]);
      return isNum(f) ? toDec(v) : String(v).padEnd(f.len, ' ').slice(0, f.len);
    });
  }

  load(rt, file, row) {
    for (const f of this.files[file].fields) {
      const v = row[f.name];
      rt.set(this.pname(file, f.name), isNum(f) ? toDec(v) : v);
    }
  }

  store(rt, file, row) {
    for (const f of this.files[file].fields) {
      const v = rt.get(this.pname(file, f.name));
      row[f.name] = isNum(f) ? (f.dec ? D.rescale(v, f.dec) : v.m) : v;
    }
  }

  lockable(file, row) {
    const k = this.lockKey(file, row._rrn);
    if (this.lockedByOther.has(k)) return false;
    const o = this.owners.get(k);
    return !o || o === this;
  }

  ioError(rt, ext, msg) {
    if (ext.includes('E')) { rt.lastError = true; return; }
    throw new RpgError(`I/O error: ${msg}`, 1299);
  }

  async chain(rt, key, fmt, ext) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    if (ext.includes('E')) rt.lastError = false;
    const lock = this.progFiles[file].type === 'U' && !ext.includes('N');
    if (lock) this.releaseHeld(file);   // a new read for update frees the record held before
    const kv = this.keyVals(file, key);
    if (lock && this.beforeLock) await this.beforeLock(file, kv);
    const row = this.sorted(file).find((r) => this.cmpKey(file, r, kv) === 0);
    if (row && lock && !this.lockable(file, row)) {
      st.found = false;
      this.log.push(['LOCKWAIT', file, row._rrn]);
      return this.ioError(rt, ext, `record ${row._rrn} of ${file} in use (CPF5027)`);
    }
    st.found = !!row;
    if (!row) { this.pos[file] = { kind: 'none' }; return undefined; }
    this.load(rt, file, row);
    this.pos[file] = { kind: 'after', row };
    if (lock) { this.held[file] = row._rrn; this.acquire(file, row._rrn); }
    return undefined;
  }

  async setll(rt, key, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    if (key instanceof Fig) {
      this.pos[file] = key.f === '*HIVAL' ? { kind: 'none' } : { kind: 'start' };
      st.found = key.f !== '*HIVAL' && this.table(file).rows.length > 0;
      st.equal = false;
      return;
    }
    const kv = this.keyVals(file, key);
    this.pos[file] = { kind: 'ge', kv };
    const row = this.sorted(file).find((r) => this.cmpKey(file, r, kv) >= 0);
    st.found = !!row;
    st.equal = !!row && this.cmpKey(file, row, kv) === 0;
  }

  async setgt(rt, key, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    const kv = this.keyVals(file, key);
    this.pos[file] = { kind: 'gt', kv };
    st.found = this.sorted(file).some((r) => this.cmpKey(file, r, kv) > 0);
  }

  next(file) {
    const p = this.pos[file] || { kind: 'start' };
    if (p.kind === 'none') return null;
    const rows = this.sorted(file);
    for (const r of rows) {
      if (p.kind === 'start') return r;
      if (p.kind === 'ge' && this.cmpKey(file, r, p.kv) >= 0) return r;
      if (p.kind === 'gt' && this.cmpKey(file, r, p.kv) > 0) return r;
      if (p.kind === 'after') {
        const c = this.cmpKey(file, r, this.keys(file).map((k) => p.row[k]));
        if (c > 0 || (c === 0 && r._rrn > p.row._rrn)) return r;
      }
    }
    return null;
  }

  async reade(rt, key, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    const kv = this.keyVals(file, key);
    const row = this.next(file);
    if (!row || this.cmpKey(file, row, kv) !== 0) { st.eof = true; this.pos[file] = { kind: 'none' }; return; }
    st.eof = false;
    this.load(rt, file, row);
    this.pos[file] = { kind: 'after', row };
  }

  async read(rt, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    const row = this.next(file);
    if (!row) { st.eof = true; this.pos[file] = { kind: 'none' }; return; }
    st.eof = false;
    this.load(rt, file, row);
    this.pos[file] = { kind: 'after', row };
  }

  async write() { throw new RpgError('WRITE is not used by the programs tested here', 0); }

  async update(rt, fmt, ext) {
    const file = this.fileOf(fmt);
    if (ext.includes('E')) rt.lastError = false;
    const rrn = this.held[file];
    if (rrn === undefined) return this.ioError(rt, ext, `UPDATE ${fmt} without a prior read for update (RNX1211)`);
    const row = this.table(file).rows.find((r) => r._rrn === rrn);
    if (this.cmt.has(file)) this.journal.push({ row, before: { ...row } });
    this.store(rt, file, row);
    this.log.push(['UPDATE', file, rrn]);
    delete this.held[file];
    const k = this.lockKey(file, rrn);
    if (this.cmt.has(file)) { const lk = this.locks.get(k); if (lk) lk.changed = true; } else this.free(k);
    return undefined;
  }

  async del() { throw new RpgError('DELETE is not used by the programs tested here', 0); }

  async unlock(rt, file) { this.releaseHeld(file); }

  async openCommit(file) {
    if (this.notJournaled.has(this.files[file].pf)) return false;
    this.cmt.add(file);
    delete this.pos[file];
    return true;
  }

  openPlain(file) { this.cmt.delete(file); delete this.pos[file]; }

  async closeFile(file) { this.releaseHeld(file); this.cmt.delete(file); delete this.pos[file]; }

  async commit() {
    this.journal = [];
    this.freeCommitted();
    this.log.push(['COMMIT']);
  }

  async rollback() {
    for (const j of this.journal.reverse()) Object.assign(j.row, j.before);
    this.journal = [];
    this.freeCommitted();
    this.log.push(['ROLBK']);
  }

  async end() { this.held = {}; for (const k of [...this.locks.keys()]) this.free(k); }
}

/** A database "bridge" for Session that is never asked anything. */
function noBridge(user = 'AIDEMO') {
  return { start: async () => ({ user, now: '2026-12-04 18:30:00' }), close() {} };
}

module.exports = { MemoryIO, noBridge };
