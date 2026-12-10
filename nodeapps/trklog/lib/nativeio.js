'use strict';
/*
 * Native record-level file I/O (CHAIN, SETLL, READ, READE, WRITE, UPDATE,
 * DELETE, UNLOCK) emulated with SQL through the Db2 bridge.
 *
 * Positioning follows RPG.  A file opened keyed is read in the key order of
 * the file the program opened: a logical file is read as its physical file
 * ordered by the logical file's key fields, then by relative record number
 * for duplicate keys.  Db2 orders CHAR keys in EBCDIC, like the access path.
 * - SETLL key positions before the first record whose key is >= key.
 *   %EQUAL: a record with that key exists.  %FOUND: a record with a key
 *   >= key exists.  SETLL *LOVAL positions at the start.
 * - READ returns the next record from the position.  READE key returns the
 *   next record only when its key equals key (on the key fields given),
 *   otherwise %EOF: it compares the next record, it never restarts a group.
 * - CHAIN reads the first record with the key (%FOUND) and positions after
 *   it, so READ/READE continue from there.
 * Records are fetched in blocks from the position; a WRITE, UPDATE or
 * DELETE to the same physical file makes the next read fetch again from the
 * position, so the program sees its own changes.
 *
 * Locks and durability, as for an RPG program WITHOUT commitment control:
 * - WRITE runs on the bridge's autocommit connection: final at once.
 * - A read for update (CHAIN without (N) on an update file) runs on the
 *   file's own lock connection "L:<FILE>" and keeps the row locked (WITH RS
 *   USE AND KEEP EXCLUSIVE LOCKS).  UPDATE / DELETE of that row run on the
 *   same connection and are committed at once, which releases the lock.
 *   UNLOCK, another read for update of the same file and the end of the
 *   program release it (rollback: nothing else is pending there).
 * So TLLOADR's confirm keeps TLCTL locked from its first CHAIN to its final
 * UPDATE while the trip header, each shipment claim and each trip line are
 * durable the moment they are written - an interrupted confirm leaves the
 * same rows as the RPG.
 * - A lock that cannot be obtained (SQL0913) or a duplicate key (SQL0803)
 *   sets %ERROR for an operation with the (E) extender; without (E) it
 *   ends the program like an unmonitored RPG I/O error.
 * - Locks need the files to be journaled (commitment control): SQL7008 is
 *   reported as such.
 *
 * A file opened under commitment control (F spec COMMIT, after STRCMTCTL,
 * see OPEN in lib/rpg.js) works like the RPG's LCKLVL(*CHG) instead: its
 * reads for update, UPDATEs and DELETEs all run on the one connection "C"
 * with autocommit off, so the changes stay pending and their rows locked
 * until COMMIT (db.commit) or ROLBK (db.rollback, which also undoes them).
 * A read for update there is a hold (db.hold): a FOR UPDATE cursor under
 * cursor stability left open on the row.  As under *CHG, a record read for
 * update and not changed is released by UNLOCK, by the next read for update
 * of the same file or by CLOSE (db.release closes the cursor) while the
 * changed records, and their pending changes, keep their locks until the
 * COMMIT or ROLBK.
 *
 * PREFIX(xx_): the program's names of a file's fields carry the prefix.
 */
const D = require('./decimal');
const { RpgError, Fig, isNum } = require('./rpg');

function sqlType(f) {
  if (f.t === 'P') return `DECIMAL(${f.len}, ${f.dec})`;
  if (f.t === 'S') return `NUMERIC(${f.len}, ${f.dec})`;
  return `CHAR(${f.len})`;
}

/**
 * Parameter marker for a field.  Numbers travel as exact decimal text:
 * a string bound straight to CAST(? AS DECIMAL) arrives as 0 through
 * idb-connector, and a JS number would go through floating point.
 */
function marker(f) {
  if (f.t === 'A') return `cast(? as ${sqlType(f)})`;
  return `cast(cast(? as varchar(40)) as ${sqlType(f)})`;
}

const REFUSED_LIBRARIES = ['AIDEMOBASE'];

/** The task's data library: refused before any database call when shared. */
function checkLibrary(library) {
  const lib = String(library || '').trim().toUpperCase();
  if (!/^[A-Z0-9_$#@]{1,10}$/.test(lib)) throw Object.assign(new Error('library name missing or not valid'), { status: 400 });
  if (REFUSED_LIBRARIES.includes(lib)) {
    throw Object.assign(new Error(`library ${lib} is the shared base library and is never used as a target; use the task library`), { status: 400 });
  }
  return lib;
}

class NativeIO {
  /**
   * @param db       Bridge
   * @param library  library holding the files (the task library)
   * @param files    { FILE: { pf, keys:[...], format, fields:[{name,t,len,dec}] } }
   * @param formats  { FMT (as renamed in the program): { file } }
   * @param progFiles  FILES of the converted program (usage, keyed, rename)
   */
  constructor(db, library, files, formats, progFiles) {
    this.db = db;
    this.lib = checkLibrary(library);
    this.files = files;
    this.formats = formats;
    this.progFiles = progFiles;
    this.pos = {};        // file -> { kind:'start'|'ge'|'gt'|'none', vals, rrn }
    this.buf = {};        // file -> { rows, i, done }
    this.lastRrn = {};    // file -> rrn of the record locked by the last read for update
    this.lockConns = new Set();
    this.cmt = new Set();  // files open under commitment control
    this.blockSize = 200; // records fetched per read-ahead
  }

  /** Program name of a file's field (PREFIX). */
  pname(file, name) { const pf = this.progFiles[file]; return pf && pf.prefix ? pf.prefix + name : name; }

  fileOf(fmt) {
    const f = this.formats[fmt];
    if (!f) throw new RpgError(`record format ${fmt} not found`, 0);
    return f.file;
  }

  table(file) { return `${this.lib}/${this.files[file].pf}`; }

  cols(file) { return this.files[file].fields.map((f) => f.name).join(', '); }

  field(file, name) { return this.files[file].fields.find((x) => x.name === name); }

  /** Key fields the program reads the file by (none: arrival sequence). */
  keys(file) {
    const pf = this.progFiles[file];
    return pf && pf.keyed === false ? [] : this.files[file].keys;
  }

  order(file) { return this.keys(file).concat(['rrn(t)']).join(', '); }

  value(f, v) {
    if (isNum(f)) return D.dec(v).toString();
    return String(v).padEnd(f.len, ' ').slice(0, f.len);
  }

  keyParams(rt, key, file) {
    return key.map((v, i) => this.value(this.field(file, this.keys(file)[i]), v));
  }

  /**
   * Lexicographic comparison of the key fields (and optionally the relative
   * record number) with values: { sql, params } or null when there is
   * nothing to compare.
   */
  keyCompare(file, vals, op, rrn) {
    const cols = this.keys(file).slice(0, vals.length).map((k) => ({ sql: k, marker: marker(this.field(file, k)) }));
    const pv = vals.slice();
    // the relative record number travels like any decimal: through
    // VARCHAR, since a string bound straight to CAST(? AS DECIMAL) is 0
    if (rrn !== undefined) { cols.push({ sql: 'rrn(t)', marker: 'cast(cast(? as varchar(40)) as decimal(15, 0))' }); pv.push(String(rrn)); }
    if (!cols.length) return null;
    if (op === '=') {
      return { sql: cols.map((c) => `${c.sql} = ${c.marker}`).join(' and '), params: pv };
    }
    const terms = [];
    const params = [];
    for (let i = 0; i < cols.length; i++) {
      const last = i === cols.length - 1;
      const parts = [];
      for (let j = 0; j < i; j++) { parts.push(`${cols[j].sql} = ${cols[j].marker}`); params.push(pv[j]); }
      parts.push(`${cols[i].sql} ${last ? op : '>'} ${cols[i].marker}`);
      params.push(pv[i]);
      terms.push('(' + parts.join(' and ') + ')');
    }
    return { sql: terms.join(' or '), params };
  }

  where(cmp) { return cmp && cmp.sql ? ` where ${cmp.sql}` : ''; }

  /** Move a fetched row into the program's fields. */
  load(rt, file, row) {
    for (const f of this.files[file].fields) {
      const v = row[f.name];
      const n = this.pname(file, f.name);
      if (isNum(f)) rt.set(n, D.dec(v === null || v === undefined ? 0 : String(v).trim()));
      else rt.set(n, v === null || v === undefined ? '' : String(v));
    }
  }

  recordValues(rt, file) {
    return this.files[file].fields.map((f) => this.value(f, rt.get(this.pname(file, f.name))));
  }

  rowKey(file, row) {
    return this.keys(file).map((k) => {
      const f = this.field(file, k);
      const v = row[k] === null || row[k] === undefined ? '' : String(row[k]);
      return this.value(f, isNum(f) ? (v.trim() || '0') : v);
    });
  }

  /** Key prefix of a row equal to the given values? */
  keyEquals(file, row, vals) {
    const ks = this.keys(file);
    for (let i = 0; i < vals.length; i++) {
      const f = this.field(file, ks[i]);
      const rv = row[ks[i]];
      if (isNum(f)) { if (D.cmp(D.dec(String(rv === null || rv === undefined ? '' : rv).trim() || '0'), D.dec(vals[i])) !== 0) return false; } else if (String(rv).padEnd(f.len, ' ') !== String(vals[i]).padEnd(f.len, ' ')) return false;
    }
    return true;
  }

  async sql(kind, file, text, params, conn) {
    try {
      if (kind === 'hold') return await this.db.hold(file, text, params, conn);
      return kind === 'query' ? await this.db.query(text, params, conn) : await this.db.exec(text, params, conn);
    } catch (e) {
      if (e.sqlcode === -7008 || /SQL7008/.test(e.message)) {
        throw new RpgError(`File ${this.files[file].pf} in ${this.lib} is not journaled: record locks need commitment control. Journal the TL* files (STRJRNPF) and try again. (${e.message})`, 1299);
      }
      throw e;
    }
  }

  ioError(rt, ext, e, what) {
    if (e instanceof RpgError) throw e;
    if (ext.includes('E')) { rt.lastError = true; return; }
    throw new RpgError(`I/O error on ${what}: ${e.message}`, 1299);
  }

  /** Changes to a physical file: re-fetch every cursor over it. */
  changed(file) {
    const pf = this.files[file].pf;
    for (const f of Object.keys(this.buf)) if (this.files[f] && this.files[f].pf === pf) delete this.buf[f];
  }

  lockConn(file) {
    const c = this.cmt.has(file) ? 'C' : 'L:' + file;
    this.lockConns.add(c);
    return c;
  }

  async releaseLock(file) {
    if (this.lastRrn[file] === undefined) return;
    delete this.lastRrn[file];
    // under commitment control a rollback would undo the pending changes
    // too: closing the hold frees this record alone, and only if unchanged
    if (this.cmt.has(file)) await this.db.release(file, this.lockConn(file));
    else await this.db.rollback(this.lockConn(file));
  }

  /**
   * Read for update under commitment control: find the record (WITH NC),
   * then hold it by RRN with a FOR UPDATE cursor (a FOR UPDATE cursor
   * cannot have the ORDER BY of the key).  If the record changed key or
   * went away in between, look again.
   */
  async holdRecord(file, find, params, kv) {
    for (let tries = 0; tries < 5; tries++) {
      const found = await this.sql('query', file, find, params, undefined);
      if (!found.length) return [];
      const rows = await this.sql('hold', file, `select ${this.cols(file)}, rrn(t) as RRN__ from ${this.table(file)} t where rrn(t) = ? for update`, [Number(found[0].RRN__)], this.lockConn(file));
      if (rows.length && this.keyEquals(file, rows[0], kv)) return rows;
      await this.db.release(file, this.lockConn(file));
    }
    return [];
  }

  /**
   * OPEN under commitment control: only a journaled file can be (the RPG
   * OPEN fails otherwise).  Returns false when it cannot.
   */
  async openCommit(file) {
    const rows = await this.db.query(
      'select journal_name as J from table(qsys2.object_statistics(cast(? as varchar(10)), \'*FILE\', cast(? as varchar(10)))) x with nc',
      [this.lib, this.files[file].pf]);
    if (!rows.length || !rows[0].J || !String(rows[0].J).trim()) return false;
    this.cmt.add(file);
    this.resetFile(file);
    return true;
  }

  openPlain(file) { this.cmt.delete(file); this.resetFile(file); }

  resetFile(file) { delete this.pos[file]; delete this.buf[file]; }

  /** CLOSE: the file's own record lock goes (pending commitment control changes stay). */
  async closeFile(file) {
    await this.releaseLock(file);
    this.cmt.delete(file);
    this.resetFile(file);
  }

  /** COMMIT: every pending change under commitment control is final, every lock released. */
  async commit() {
    for (const f of Object.keys(this.lastRrn)) if (this.cmt.has(f)) delete this.lastRrn[f];
    if (this.lockConns.has('C')) await this.db.commit('C');
  }

  /** ROLBK: the pending changes are undone, every lock released. */
  async rollback() {
    for (const f of Object.keys(this.lastRrn)) if (this.cmt.has(f)) delete this.lastRrn[f];
    if (this.lockConns.has('C')) await this.db.rollback('C');
    for (const f of this.cmt) this.changed(f);
  }

  async chain(rt, key, fmt, ext) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    if (ext.includes('E')) rt.lastError = false;
    const usage = this.progFiles[file] ? this.progFiles[file].type : 'I';
    const lock = usage === 'U' && !ext.includes('N');
    const kv = this.keyParams(rt, key, file);
    const cmp = this.keyCompare(file, kv, '=');
    const hold = lock && this.cmt.has(file);
    const text = `select ${hold ? 'rrn(t) as RRN__' : `${this.cols(file)}, rrn(t) as RRN__`} from ${this.table(file)} t${this.where(cmp)} order by ${this.order(file)} fetch first 1 row only `
      + (lock && !hold ? 'with rs use and keep exclusive locks' : 'with nc');
    let rows;
    try {
      if (lock) await this.releaseLock(file);   // a new read for update frees the record held before
      if (hold) rows = await this.holdRecord(file, text, cmp ? cmp.params : [], kv);
      else rows = await this.sql('query', file, text, cmp ? cmp.params : [], lock ? this.lockConn(file) : undefined);
    } catch (e) {
      st.found = false;
      return this.ioError(rt, ext, e, `CHAIN ${fmt}`);
    }
    st.found = rows.length > 0;
    delete this.buf[file];
    if (st.found) {
      this.load(rt, file, rows[0]);
      this.pos[file] = { kind: 'gt', vals: this.rowKey(file, rows[0]), rrn: Number(rows[0].RRN__) };
      if (lock) this.lastRrn[file] = Number(rows[0].RRN__);
    } else {
      this.pos[file] = { kind: 'none' };
    }
  }

  async setll(rt, key, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    delete this.buf[file];
    if (key instanceof Fig) {
      const hi = key.f === '*HIVAL';
      this.pos[file] = hi ? { kind: 'none' } : { kind: 'start' };
      if (hi) { st.found = false; st.equal = false; return; }
      const rows = await this.sql('query', file, `select 1 as X from ${this.table(file)} t fetch first 1 row only with nc`, [], undefined);
      st.found = rows.length > 0;
      st.equal = false;
      return;
    }
    const kv = this.keyParams(rt, key, file);
    this.pos[file] = { kind: 'ge', vals: kv };
    const cmp = this.keyCompare(file, kv, '>=');
    const rows = await this.sql('query', file, `select ${this.keys(file).join(', ') || '1 as X'} from ${this.table(file)} t${this.where(cmp)} order by ${this.order(file)} fetch first 1 row only with nc`, cmp ? cmp.params : [], undefined);
    st.found = rows.length > 0;
    st.equal = st.found && this.keyEquals(file, rows[0], kv);
  }

  /** SETGT key: positions after the last record whose key equals key. */
  async setgt(rt, key, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    delete this.buf[file];
    if (key instanceof Fig) {
      this.pos[file] = key.f === '*HIVAL' ? { kind: 'none' } : { kind: 'start' };
      st.found = false;
      return;
    }
    const kv = this.keyParams(rt, key, file);
    this.pos[file] = { kind: 'gtkey', vals: kv };
    const cmp = this.keyCompare(file, kv, '>');
    const rows = await this.sql('query', file, `select 1 as X from ${this.table(file)} t${this.where(cmp)} fetch first 1 row only with nc`, cmp ? cmp.params : [], undefined);
    st.found = rows.length > 0;
  }

  /** Next record from the position (fetched in blocks), or null. */
  async next(file, consume, accept) {
    const pos = this.pos[file] || (this.pos[file] = { kind: 'start' });
    if (pos.kind === 'none') return null;
    let b = this.buf[file];
    if (!b || (b.i >= b.rows.length && !b.done)) {
      let cmp = null;
      if (pos.kind === 'ge') cmp = this.keyCompare(file, pos.vals, '>=');
      else if (pos.kind === 'gtkey') cmp = this.keyCompare(file, pos.vals, '>');
      else if (pos.kind === 'gt') cmp = this.keyCompare(file, pos.vals, '>', pos.rrn);
      const block = this.blockSize;
      const rows = await this.sql('query', file, `select ${this.cols(file)}, rrn(t) as RRN__ from ${this.table(file)} t${this.where(cmp)} order by ${this.order(file)} fetch first ${block} rows only with nc`, cmp ? cmp.params : [], undefined);
      b = this.buf[file] = { rows, i: 0, done: rows.length < block };
    }
    if (b.i >= b.rows.length) return null;
    const row = b.rows[b.i];
    if (accept && !accept(row)) return null;
    if (consume) {
      b.i++;
      this.pos[file] = { kind: 'gt', vals: this.rowKey(file, row), rrn: Number(row.RRN__) };
    }
    return row;
  }

  async reade(rt, key, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    const kv = this.keyParams(rt, key, file);
    const row = await this.next(file, true, (r) => this.keyEquals(file, r, kv));
    if (!row) { st.eof = true; return; }
    st.eof = false;
    this.load(rt, file, row);
  }

  async read(rt, fmt) {
    const file = this.fileOf(fmt);
    const st = rt.fileStateOf(file);
    const row = await this.next(file, true);
    if (!row) { st.eof = true; return; }
    st.eof = false;
    this.load(rt, file, row);
  }

  async write(rt, fmt, ext) {
    const file = this.fileOf(fmt);
    if (ext.includes('E')) rt.lastError = false;
    const f = this.files[file];
    const text = `insert into ${this.table(file)} (${this.cols(file)}) values (${f.fields.map((x) => marker(x)).join(', ')}) with nc`;
    try {
      await this.sql('exec', file, text, this.recordValues(rt, file), undefined);
      this.changed(file);
    } catch (e) {
      return this.ioError(rt, ext, e, `WRITE ${fmt}`);
    }
  }

  async update(rt, fmt, ext) {
    const file = this.fileOf(fmt);
    if (ext.includes('E')) rt.lastError = false;
    const rrn = this.lastRrn[file];
    if (rrn === undefined) return this.ioError(rt, ext, new Error('UPDATE without a prior read for update (RNX1211)'), `UPDATE ${fmt}`);
    const f = this.files[file];
    const conn = this.lockConn(file);
    const text = `update ${this.table(file)} t set ${f.fields.map((x) => `${x.name} = ${marker(x)}`).join(', ')} where rrn(t) = ? with cs`;
    try {
      await this.sql('exec', file, text, [...this.recordValues(rt, file), rrn], conn);
      // final at once, the lock goes with it; under commitment control both
      // wait for the COMMIT / ROLBK (the changed row stays locked when its
      // hold is closed)
      if (!this.cmt.has(file)) await this.db.commit(conn);
      else await this.db.release(file, conn);
      delete this.lastRrn[file];
      this.changed(file);
    } catch (e) {
      await this.releaseLock(file).catch(() => {});
      return this.ioError(rt, ext, e, `UPDATE ${fmt}`);
    }
  }

  async del(rt, fmt, ext) {
    const file = this.fileOf(fmt);
    if (ext.includes('E')) rt.lastError = false;
    const rrn = this.lastRrn[file];
    if (rrn === undefined) return this.ioError(rt, ext, new Error('DELETE without a prior read for update (RNX1211)'), `DELETE ${fmt}`);
    const conn = this.lockConn(file);
    try {
      await this.sql('exec', file, `delete from ${this.table(file)} t where rrn(t) = ? with cs`, [rrn], conn);
      if (!this.cmt.has(file)) await this.db.commit(conn);
      else await this.db.release(file, conn);
      delete this.lastRrn[file];
      this.changed(file);
    } catch (e) {
      await this.releaseLock(file).catch(() => {});
      return this.ioError(rt, ext, e, `DELETE ${fmt}`);
    }
  }

  /** UNLOCK: a release that fails sets %ERROR with (E), otherwise ends the program. */
  async unlock(rt, file, ext = '') {
    if (ext.includes('E')) rt.lastError = false;
    try {
      await this.releaseLock(file);
    } catch (e) {
      return this.ioError(rt, ext, e, `UNLOCK ${file}`);
    }
    return undefined;
  }

  /** End of the program (or of the job): every record lock is released. */
  async end() {
    this.lastRrn = {};
    for (const c of this.lockConns) {
      try { await this.db.rollback(c); } catch (e) { /* bridge gone */ }
    }
  }
}

/** File metadata for NativeIO from the program's F specs and the DDS. */
function describeFiles(progFiles, ddsDir, dds) {
  const fs = require('node:fs');
  const path = require('node:path');
  const files = {};
  const formats = {};
  const extDefs = {};
  const formatFields = {};
  const load = (name) => {
    const base = path.join(ddsDir, name.toLowerCase());
    if (fs.existsSync(base + '.pf')) return { kind: 'pf', d: dds.loadDbf(base + '.pf') };
    if (fs.existsSync(base + '.lf')) return { kind: 'lf', d: dds.loadDbf(base + '.lf') };
    if (fs.existsSync(base + '.dspf')) return { kind: 'dspf', d: dds.loadDspf(base + '.dspf') };
    throw new Error('DDS not found for ' + name);
  };
  for (const f of Object.values(progFiles)) {
    const src = load(f.name);
    if (src.kind === 'dspf') {
      for (const recName of src.d.order) {
        formats[recName] = { file: f.name };
        for (const fl of src.d.records[recName].fields) {
          if (!fl.name) continue;
          let def;
          const k = fl.kw.map((x) => x.kw);
          if (k.includes('SFLMSGKEY')) def = { t: 'A', len: 4, dec: 0 };
          else if (k.includes('SFLPGMQ')) def = { t: 'A', len: 10, dec: 0 };
          else if (fl.type === 'Y' || fl.type === 'S' || fl.type === 'P') def = { t: 'S', len: fl.len, dec: fl.dec };
          else def = { t: 'A', len: fl.len, dec: 0 };
          if (!extDefs[fl.name]) extDefs[fl.name] = def;
        }
        formatFields[recName] = { fields: src.d.records[recName].fields.filter((x) => x.name).map((x) => ({ name: x.name })) };
      }
      continue;
    }
    let pf = src.d;
    let pfName = f.name;
    if (src.kind === 'lf') { pfName = src.d.pfile; pf = load(pfName).d; }
    const fields = pf.fields.map((x) => ({ name: x.name, t: x.type, len: x.len, dec: x.dec }));
    files[f.name] = { pf: pfName, keys: src.d.keys, format: src.d.format, fields };
    const as = f.rename[src.d.format] || src.d.format;
    formats[as] = { file: f.name };
    const pre = f.prefix || '';
    formatFields[as] = { fields: fields.map((x) => ({ ...x, name: pre + x.name })) };
    for (const x of fields) if (!extDefs[pre + x.name]) extDefs[pre + x.name] = { t: x.t, len: x.len, dec: x.dec };
  }
  return { files, formats, extDefs, formatFields };
}

module.exports = { NativeIO, describeFiles, sqlType, marker, checkLibrary };
