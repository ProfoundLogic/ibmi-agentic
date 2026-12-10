'use strict';
/*
 * Virtual 5250 display station for one display file.
 *
 * Driven by the parsed DDS (lib/dds.js) and message file (lib/msgf.js):
 * the program WRITEs / EXFMTs record formats, writes subfile records and
 * reads changed ones; the client posts Genie-style input strings.  The
 * screen is kept as a list of painted fields (row, col, attribute, text),
 * which is also how Genie describes a 5250 screen, and captured in the
 * same JSON shape Genie returns (buffer, layers, error, cursor).
 *
 * Device rules reproduced here (each one verified against Genie captures
 * of the RPG program, see README "Display emulation"):
 *  - OVERLAY: a record erases the rows it owns (first to last row of its
 *    fields, plus the subfile page rows when SFLDSP is active), nothing else.
 *  - A window record opens a window: the screen under it is saved, the
 *    frame clips the fields under it, and writing any non-window record
 *    removes every window and restores the saved screen first.
 *  - Genie recognises a window when its right border is not in the last
 *    column; then it is a separate layer with window-relative positions and
 *    the fields under it become output-only.  Otherwise it is flat in layer 0.
 *  - Subfiles with SFLSIZ > SFLPAG page by the system (no program involved);
 *    with SFLSIZ = SFLPAG the program pages (PAGEDOWN/PAGEUP = ROLLUP/ROLLDOWN).
 *  - A subfile record may take several lines: the page is SFLPAG records of
 *    that many lines each.
 *  - SFLNXTCHG: a record written or updated with it is read again by READC.
 *  - A message subfile (SFLPGMQ) whose control record has SFLINZ is filled
 *    from the program message queue when the control record is written.
 *  - Page Down/Up (ROLLUP/ROLLDOWN) goes, in this order (as recorded from
 *    the RPG through Genie, test/golden/tldeptr F21-F23):
 *      1. cursor on the line of a message subfile showing at least one
 *         message: the device rolls the messages (past either end: "Roll up
 *         or down past the first or last record in file."), even when the
 *         record being read has PAGEDOWN/PAGEUP;
 *      2. the record's own PAGEDOWN/PAGEUP (ROLLUP/ROLLDOWN): the program;
 *      3. the record's own subfile, shown: the system pages it;
 *      4. a message subfile showing messages: the device rolls it, wherever
 *         the cursor is;
 *      5. otherwise "Function key not allowed.".
 *  - SFLMSGID on a control record shows that message on the message line
 *    (of the window, for a window record) while its indicator is on.
 *  - Response keys not defined for the record being read are refused with
 *    "Function key not allowed." and the program never sees them.
 */
const D = require('./decimal');
const E = require('./edit');
const M = require('./msgf');

const COLORS = { GRN: 0x20, WHT: 0x22, RED: 0x28, TRQ: 0x30, YLW: 0x32, PNK: 0x38, BLU: 0x3A };
const ROWS = 24;
const COLS = 80;

function hex(a) { return a.toString(16).toUpperCase().padStart(2, '0'); }
function rtrim(s) { return s.replace(/ +$/, ''); }
function key(f) { return (f.row - 1) * 80 + (f.col - 1); }

function indOn(ind, conds) {
  for (const c of conds || []) {
    const v = !!ind[c.n];
    if (c.not ? v : !v) return false;
  }
  return true;
}

function aidName(aid) {
  aid = Number(aid);
  if (aid === 241) return 'ENTER';
  if (aid >= 49 && aid <= 60) return 'F' + (aid - 48);
  if (aid >= 177 && aid <= 188) return 'F' + (aid - 164);
  return { 244: 'ROLLDOWN', 245: 'ROLLUP', 243: 'HELP', 246: 'PRINT', 189: 'CLEAR' }[aid] || 'UNKNOWN';
}

/** Pre-digested record format. */
function compileRecord(rec, file) {
  const r = { name: rec.name, src: rec, fields: rec.fields, kw: rec.kw };
  const has = (k) => rec.kw.find((x) => x.kw === k);
  r.overlay = !!has('OVERLAY');
  r.isSfl = !!has('SFL');
  const ctl = has('SFLCTL');
  r.sflName = ctl ? String(ctl.params[0]).toUpperCase() : null;
  const num = (k) => { const x = has(k); return x ? Number(x.params[0]) : null; };
  r.sflsiz = num('SFLSIZ');
  r.sflpag = num('SFLPAG');
  const w = has('WINDOW');
  r.window = w ? { row: Number(w.params[0]), col: Number(w.params[1]), h: Number(w.params[2]), w: Number(w.params[3]) } : null;
  r.keys = {};
  for (const k of rec.kw) {
    const m = /^C([AF])(\d\d)$/.exec(k.kw);
    if (m) r.keys['F' + Number(m[2])] = { type: 'C' + m[1], ind: Number(k.params[0]), cond: k.ind };
  }
  // PAGEDOWN / PAGEUP are the same keys as ROLLUP / ROLLDOWN
  const up = has('ROLLUP') || has('PAGEDOWN');
  const down = has('ROLLDOWN') || has('PAGEUP');
  r.rollup = up ? Number(up.params[0]) : null;
  r.rolldown = down ? Number(down.params[0]) : null;
  const rc = has('RTNCSRLOC');
  r.rtncsrloc = rc ? rc.params.filter((p) => typeof p === 'string' && p.startsWith('&')).map((p) => p.slice(1).toUpperCase()) : null;
  const mr = has('SFLMSGRCD');
  r.sflmsgrcd = mr ? Number(mr.params[0]) : null;
  r.cond = (k) => rec.kw.filter((x) => x.kw === k);
  r.sflrcdnbr = rec.fields.find((f) => f.kw.some((k) => k.kw === 'SFLRCDNBR')) || null;
  const rows = rec.fields.filter((f) => f.row).map((f) => f.row);
  r.minRow = rows.length ? Math.min(...rows) : null;
  r.maxRow = rows.length ? Math.max(...rows) : null;
  // lines one subfile record takes
  r.lines = r.isSfl && rows.length ? r.maxRow - r.minRow + 1 : 1;
  r.sflinz = !!has('SFLINZ');
  r.pgmq = !!has('SFLPGMQ') || rec.fields.some((f) => f.kw.some((k) => k.kw === 'SFLPGMQ'));
  return r;
}

class Display {
  /**
   * @param dspf parsed display file
   * @param msgf parsed message file(s) by name: { TLLOADM: {...} }
   */
  constructor(dspf, msgfs) {
    this.dspf = dspf;
    this.msgfs = msgfs;
    this.recs = {};
    for (const n of dspf.order) this.recs[n] = compileRecord(dspf.records[n], dspf);
    for (const n of dspf.order) {
      const r = this.recs[n];
      if (r.sflName) {
        r.sfl = this.recs[r.sflName];
        r.sfl.ctl = r;
        if (r.sfl.sflmsgrcd) r.sflmsgrcd = r.sfl.sflmsgrcd;
      }
    }
    this.subfiles = {};            // sfl name -> { recs: Map(rrn -> {vals, ind, mdt:Set}), readcPos }
    this.main = [];                // painted fields of the main screen (absolute positions)
    this.windows = [];             // open windows (top last)
    this.pending = null;           // record being read (EXFMT)
    this.error = '';
    this.state = ' ';
    this.alarm = false;
    this.cursor = { row: 1, col: 1 };
    this.cursorShown = null;       // cursor as Genie reports it
    this.msgq = [];                // program message queue
    this.msgKey = 0;
  }

  // ------------------------------------------------------------------
  // formatting
  // ------------------------------------------------------------------
  msgText(id, msgfName, data) {
    const mf = this.msgfs[String(msgfName || '').toUpperCase()] || Object.values(this.msgfs)[0];
    return M.format(mf && mf[String(id).toUpperCase()], data);
  }

  fieldText(f, vals) {
    if (f.constant !== null) return f.constant;
    if (f.msgcon) return this.msgText(f.msgcon.id, f.msgcon.msgf, '').padEnd(f.len, ' ').slice(0, f.len);
    const v = vals(f.name);
    const edtcde = f.kw.find((k) => k.kw === 'EDTCDE');
    const edtwrd = f.kw.find((k) => k.kw === 'EDTWRD');
    if (f.type === 'Y' || f.type === 'S' || f.type === 'P') {
      if (edtwrd) return E.editWord(v, f.len, f.dec, edtwrd.params[0].q);
      if (edtcde) return E.editCode(v, f.len, f.dec, String(edtcde.params[0]));
      return E.digitString(v, f.len, f.dec);
    }
    return String(v === undefined || v === null ? '' : v).padEnd(f.len, ' ').slice(0, f.len);
  }

  fieldLen(f) {
    if (f.constant !== null || f.msgcon) return f.len;
    const edtcde = f.kw.find((k) => k.kw === 'EDTCDE');
    const edtwrd = f.kw.find((k) => k.kw === 'EDTWRD');
    if (f.type === 'Y' || f.type === 'S' || f.type === 'P') return E.editedLength(f.len, f.dec, edtcde && String(edtcde.params[0]), edtwrd && edtwrd.params[0].q);
    return f.len;
  }

  /**
   * The 5250 attribute byte of a field: 0x20 plus RI 0x01, HI 0x02, UL 0x04,
   * BL 0x08, CS 0x10; HI+UL+RI (0x07) is non-display.  On a colour display
   * the colour is encoded in the HI, BL and CS bits (WHT = HI, RED = BL,
   * TRQ = CS, YLW = CS+HI, PNK = CS+BL, BLU = CS+BL+HI), so an active COLOR
   * replaces whatever DSPATR(HI/BL/CS) set, in any keyword order, and only
   * RI and UL are added to it (TLLOADD's SSTATO with DSPATR(HI) and
   * COLOR(RED) both on is 28, not 2A: checked on the RPG, differential
   * scenario draft-row-not-loadable).  ND keeps the colour bits and sets
   * the three low bits.  Input fields are underlined.
   */
  attrOf(f, ind) {
    let bits = 0;
    let color = null;
    let nd = false;
    let pc = false;
    for (const k of f.kw) {
      if (!indOn(ind, k.ind)) continue;
      if (k.kw === 'COLOR') color = COLORS[k.params[0]] ?? 0x20;
      if (k.kw === 'DSPATR') {
        for (const p of k.params) {
          if (p === 'RI') bits |= 0x01;
          if (p === 'HI') bits |= 0x02;
          if (p === 'UL') bits |= 0x04;
          if (p === 'BL') bits |= 0x08;
          if (p === 'CS') bits |= 0x10;
          if (p === 'ND') nd = true;
          if (p === 'PC') pc = true;
        }
      }
    }
    if (f.usage === 'B' || f.usage === 'I') bits |= 0x04;
    let a = color === null ? 0x20 | bits : (color & 0x3A) | (bits & 0x05);
    if (nd) a |= 0x07;
    return { attr: a, pc };
  }

  /** Fields of a record that are displayed under these indicators. */
  shown(rec, ind) {
    return rec.fields.filter((f) => f.row && f.usage !== 'H' && indOn(ind, f.ind));
  }

  // ------------------------------------------------------------------
  // painting
  // ------------------------------------------------------------------
  topWindow() { return this.windows.length ? this.windows[this.windows.length - 1] : null; }

  /** Remove the fields of the main screen on rows r1..r2. */
  /** A system screen (program messages) replaced the display: start blank. */
  clearScreen() {
    this.main = [];
    this.windows = [];
    this.error = '';
    this.mainShown = null;
  }

  eraseRows(r1, r2) {
    this.main = this.main.filter((f) => f.row < r1 || f.row > r2);
  }

  /**
   * OVERLAY: a record already on the screen whose lines overlap the new
   * record is deleted, all of its fields with it (also the ones outside the
   * new record's lines).
   */
  deleteOverlapped(rec, owned) {
    const names = new Set(this.main.map((f) => f.rec).filter(Boolean));
    for (const name of names) {
      const def = this.recs[name];
      if (!def || name === rec.name || def.isSfl) continue;
      const sflName = def.sfl ? def.sfl.name : null;
      const sflShown = !!sflName && !def.sflmsgrcd && this.main.some((f) => f.rec === sflName);
      const range = this.ownedRows(def, sflShown);
      if (!range || range[1] < owned[0] || range[0] > owned[1]) continue;
      this.main = this.main.filter((f) => f.rec !== name && (!sflName || f.rec !== sflName));
    }
  }

  paintMain(list) {
    for (const f of list) {
      this.main = this.main.filter((g) => !(g.row === f.row && g.col === f.col));
      this.main.push(f);
    }
  }

  makeField(f, rec, vals, ind, extra = {}) {
    const text = this.fieldText(f, vals);
    const { attr, pc } = this.attrOf(f, ind);
    return {
      row: f.row, col: f.col, len: this.fieldLen(f), attr, text, pc,
      input: f.usage === 'B' || f.usage === 'I' ? { rec: rec.name, name: f.name } : null,
      rec: rec.name, name: f.name, ...extra,
    };
  }

  /** Lines a record owns when written (OVERLAY erase area). */
  ownedRows(rec, sflShown) {
    let r1 = rec.minRow;
    let r2 = rec.maxRow;
    if (sflShown && rec.sfl) {
      const s = rec.sfl;
      const top = s.minRow;
      const bottom = top + (rec.sflpag || 1) * s.lines - 1;
      r1 = r1 === null ? top : Math.min(r1, top);
      r2 = r2 === null ? bottom : Math.max(r2, bottom);
    }
    if (rec.sflmsgrcd && sflShown) { r1 = r2 = rec.sflmsgrcd; }
    return r1 === null ? null : [r1, r2];
  }

  /** Subfile page fields (records topRrn.. on the page). */
  sflFields(ctl, topRrn, ind, cursorRrn) {
    const s = ctl.sfl;
    const sf = this.subfiles[s.name] || { recs: new Map() };
    const out = [];
    const pag = ctl.sflpag || 1;
    for (let i = 0; i < pag; i++) {
      const rrn = topRrn + i;
      const r = sf.recs.get(rrn);
      if (!r) break;
      for (const f of this.shown(s, r.ind)) {
        const fld = this.makeField({ ...f, row: f.row + i * s.lines }, s, (n) => r.vals[n], r.ind, { sfl: s.name, rrn });
        out.push(fld);
      }
    }
    return out;
  }

  sflCount(name) { const sf = this.subfiles[name]; return sf ? sf.recs.size : 0; }

  /** SFLEND indicator field ('+' when records follow the page). */
  sflEndField(ctl, topRrn, ind, width) {
    const k = ctl.cond('SFLEND').find((x) => indOn(ind, x.ind));
    if (!k) return null;
    const pag = ctl.sflpag || 1;
    const total = this.sflCount(ctl.sfl.name);
    const lastRow = ctl.sflmsgrcd ? ctl.sflmsgrcd + pag - 1 : ctl.sfl.minRow + pag * ctl.sfl.lines - 1;
    const more = total >= topRrn + pag;
    return { row: lastRow, col: width - 1, len: 1, attr: 0x22, text: more ? '+' : ' ', input: null, rec: ctl.name, name: null, sflend: true };
  }

  // ------------------------------------------------------------------
  // program operations
  // ------------------------------------------------------------------
  /** WRITE of a record format; vals(name) gives program field values. */
  write(name, vals, ind) {
    const rec = this.recs[name];
    if (!rec) throw new Error('record format not found: ' + name);
    if (rec.isSfl) throw new Error('use sflWrite for subfile records');
    this.error = '';
    this.state = ' ';
    this.alarm = false;
    // subfile control actions
    if (rec.sfl) {
      if (rec.cond('SFLCLR').some((k) => indOn(ind, k.ind))) {
        // clearing keeps a subfile active once a record has been written to it
        const old = this.subfiles[rec.sfl.name];
        this.subfiles[rec.sfl.name] = { recs: new Map(), readcPos: 0, active: !!(old && old.active) };
      }
      if (!this.subfiles[rec.sfl.name]) this.subfiles[rec.sfl.name] = { recs: new Map(), readcPos: 0 };
      if (rec.sflinz && rec.sfl.sflmsgrcd) {
        // message subfile: initialised from the program message queue
        const recs = new Map();
        this.msgq.forEach((m, i) => recs.set(i + 1, { vals: {}, ind: {}, mdt: false, msgText: m.text }));
        this.subfiles[rec.sfl.name] = { recs, readcPos: 0, active: true };
      }
    }
    const sflDsp = !!rec.sfl && rec.cond('SFLDSP').some((k) => indOn(ind, k.ind)) && this.sflCount(rec.sfl.name) > 0;
    const ctlDsp = !rec.sfl || rec.cond('SFLDSPCTL').some((k) => indOn(ind, k.ind));
    if (rec.sfl && !sflDsp && !ctlDsp) return; // nothing displayed (e.g. MSGCTL with SFLCLR)
    let topRrn = 1;
    let cursorRrn = null;
    if (rec.sflrcdnbr && sflDsp) {
      const n = D.toNumber(vals(rec.sflrcdnbr.name));
      const pag = rec.sflpag || 1;
      if (n >= 1 && n <= this.sflCount(rec.sfl.name)) {
        topRrn = Math.floor((n - 1) / pag) * pag + 1;
        if (rec.sflrcdnbr.kw.some((k) => k.kw === 'SFLRCDNBR' && k.params.includes('CURSOR'))) cursorRrn = n;
      }
    }
    // SFLMSGID(msgid [lib/]msgf ind): the message on the message line
    const mk = rec.cond('SFLMSGID').find((k) => indOn(ind, k.ind));
    let msg = null;
    if (mk) {
      const q = String(mk.params[1]);
      msg = this.msgText(mk.params[0], q.includes('/') ? q.split('/')[1] : q, '');
    }
    if (rec.window) this.writeWindow(rec, vals, ind, sflDsp, topRrn, cursorRrn, msg);
    else {
      this.writeMain(rec, vals, ind, sflDsp, topRrn, cursorRrn);
      if (msg !== null) this.error = msg;
    }
  }

  writeMain(rec, vals, ind, sflDsp, topRrn, cursorRrn) {
    if (this.windows.length) {
      // a full-screen record removes the windows: the saved screen comes back
      this.main = this.windows[0].saved;
      this.windows = [];
    }
    if (!rec.overlay) this.main = [];
    const owned = this.ownedRows(rec, sflDsp);
    if (owned) {
      this.deleteOverlapped(rec, owned);
      this.eraseRows(owned[0], owned[1]);
    }
    const list = [];
    for (const f of this.shown(rec, ind)) list.push(this.makeField(f, rec, vals, ind));
    if (sflDsp) {
      if (rec.sflmsgrcd) {
        list.push(...this.msgLine(rec, topRrn));
        this.msgShown = { ctl: rec.name, top: topRrn, ind: { ...ind } };
      } else {
        list.push(...this.sflFields(rec, topRrn, ind, cursorRrn));
      }
      const end = this.sflEndField(rec, topRrn, ind, COLS);
      if (end) list.push(end);
    }
    this.paintMain(list);
    this.mainShown = { rec: rec.name, topRrn: sflDsp ? topRrn : null, cursorRrn, sflDsp };
  }

  /** Message subfile line(s): first-level text, 76 characters, high intensity. */
  msgLine(ctl, topRrn) {
    const sf = this.subfiles[ctl.sfl.name];
    const out = [];
    const pag = ctl.sflpag || 1;
    for (let i = 0; i < pag; i++) {
      const r = sf && sf.recs.get(topRrn + i);
      if (!r) break;
      out.push({ row: ctl.sflmsgrcd + i, col: 2, len: 76, attr: 0x22, text: (r.msgText || '').padEnd(76, ' ').slice(0, 76), input: null, rec: ctl.sfl.name, name: null });
    }
    return out;
  }

  writeWindow(rec, vals, ind, sflDsp, topRrn, cursorRrn, msg) {
    const W = rec.window;
    let win = this.topWindow();
    if (!win || win.rec !== rec.name) {
      const saved = this.windows.length ? this.windows[0].saved : this.main.map((f) => ({ ...f }));
      // the frame clips what is under it (rows of the window, its columns plus attribute bytes)
      const p0 = W.col - 1;
      const p1 = W.col + W.w + 4;
      const clipped = [];
      for (const f of this.main) {
        if (f.row < W.row || f.row > W.row + W.h + 1) { clipped.push(f); continue; }
        const fa = f.col - 1;
        const fe = f.col + f.len - 1;
        if (fe < p0 || fa > p1) { clipped.push(f); continue; }
        if (fa < p0) {
          const len = p0 - f.col;
          if (len > 0) clipped.push({ ...f, len, text: f.text.slice(0, len), input: null, clippedInput: !!f.input || f.clippedInput });
        }
        if (fe > p1) {
          const start = p1 + 1;
          clipped.push({ ...f, col: start, len: fe - start + 1, text: f.text.slice(start - f.col), input: null, clippedInput: !!f.input || f.clippedInput });
        }
      }
      this.main = clipped;
      win = { rec: rec.name, W, saved, fields: [], top: null, shownBefore: false };
      this.windows.push(win);
    } else {
      win.shownBefore = true;
    }
    // window-relative content of this record
    const owned = this.ownedRows(rec, sflDsp);
    if (owned) win.fields = win.fields.filter((f) => f.row < owned[0] || f.row > owned[1]);
    const list = [];
    for (const f of this.shown(rec, ind)) list.push(this.makeField(f, rec, vals, ind));
    if (sflDsp) {
      list.push(...this.sflFields(rec, topRrn, ind, cursorRrn));
      const end = this.sflEndField(rec, topRrn, ind, W.w + 1);
      if (end) list.push(end);
    }
    // the window's message line (its last line): SFLMSGID of this write
    win.fields = win.fields.filter((f) => !f.msgLine);
    if (msg !== null && msg !== undefined) {
      list.push({ row: W.h, col: 1, len: W.w, attr: 0x22, text: msg.padEnd(W.w, ' ').slice(0, W.w), input: null, rec: rec.name, name: null, msgLine: true });
    }
    for (const f of list) {
      win.fields = win.fields.filter((g) => !(g.row === f.row && g.col === f.col));
      win.fields.push(f);
    }
    win.topRrn = sflDsp ? topRrn : null;
    win.sflDsp = sflDsp;
    win.cursorRrn = cursorRrn;
  }

  /** Write a subfile record (values and indicators as of now). */
  sflWrite(sflName, rrn, vals, ind) {
    const s = this.recs[sflName];
    const sf = this.subfiles[sflName] || (this.subfiles[sflName] = { recs: new Map(), readcPos: 0 });
    sf.active = true;
    const v = {};
    for (const f of s.fields) if (f.name) v[f.name] = vals(f.name);
    const rec = { vals: v, ind: { ...ind }, mdt: s.cond('SFLNXTCHG').some((k) => indOn(ind, k.ind)) };
    if (s.kw.some((k) => k.kw === 'SFLMSGRCD')) {
      // message subfile record: text of the message with this key
      const keyField = s.fields.find((f) => f.name && f.kw.some((k) => k.kw === 'SFLMSGKEY'));
      const m = keyField ? this.msgq.find((x) => x.key === String(vals(keyField.name))) : null;
      rec.msgText = m ? m.text : '';
    }
    sf.recs.set(rrn, rec);
  }

  /** CHAIN to a subfile record by relative record number: { vals } or null. */
  sflChain(sflName, rrn) {
    const sf = this.subfiles[sflName];
    const r = sf && sf.recs.get(rrn);
    if (!r) return null;
    sf.current = rrn;
    return { rrn, vals: r.vals };
  }

  /** UPDATE of the subfile record last read (READC / CHAIN). */
  sflUpdate(sflName, vals, ind) {
    const s = this.recs[sflName];
    const sf = this.subfiles[sflName];
    const r = sf && sf.recs.get(sf.current);
    if (!r) throw Object.assign(new Error(`UPDATE of ${sflName} without a record read (RNX1211)`), { rpgStatus: 1211 });
    for (const f of s.fields) if (f.name) r.vals[f.name] = vals(f.name);
    r.ind = { ...ind };
    r.mdt = s.cond('SFLNXTCHG').some((k) => indOn(ind, k.ind));
  }

  /** READC: next changed subfile record, or null. */
  readc(sflName) {
    const sf = this.subfiles[sflName];
    // a subfile no record has been written to yet in this job is not
    // active (clearing it does not make it active): READC fails with
    // CPF5013, major/minor 83/22 (RNX1255).  Once a record has been
    // written it stays active, also when cleared and empty.
    if (!sf || !sf.active) return { inactive: true };
    const rrns = [...sf.recs.keys()].sort((a, b) => a - b);
    for (const rrn of rrns) {
      if (rrn <= sf.readcPos) continue;
      const r = sf.recs.get(rrn);
      if (r.mdt) {
        sf.readcPos = rrn;
        sf.current = rrn;
        r.mdt = false;
        return { rrn, vals: r.vals };
      }
    }
    sf.readcPos = Number.MAX_SAFE_INTEGER;
    return null;
  }

  // program message queue (QMHSNDPM / QMHRMVPM)
  sendMsg(id, msgf, data) {
    const key = String(++this.msgKey).padStart(4, '0');
    this.msgq.push({ key, id, text: this.msgText(id, msgf, data) });
    return key;
  }

  removeAllMsgs() { this.msgq = []; }

  // ------------------------------------------------------------------
  // EXFMT: the record is displayed, then read
  // ------------------------------------------------------------------
  startRead(name, ind) {
    const rec = this.recs[name];
    this.pending = { rec, ind: { ...ind } };
    this.placeCursor(rec);
    const w = this.topWindow();
    if (w) w.readBefore = true;
    for (const sf of Object.values(this.subfiles)) sf.readcPos = 0;
  }

  /** Input-capable fields of the active layer in format-table (screen) order. */
  inputFields() {
    const win = this.topWindow();
    if (win) {
      return win.fields.filter((f) => f.input).sort((a, b) => key(a) - key(b))
        .map((f) => ({ f, abs: { row: win.W.row + f.row, col: win.W.col + 1 + f.col } }));
    }
    return this.main.filter((f) => f.input).sort((a, b) => key(a) - key(b)).map((f) => ({ f, abs: { row: f.row, col: f.col } }));
  }

  placeCursor(rec) {
    const inputs = this.inputFields();
    const win = this.topWindow();
    let target = null;
    // DSPATR(PC) first
    const pcs = (win ? win.fields : this.main).filter((f) => f.pc).sort((a, b) => key(a) - key(b));
    if (pcs.length) target = inputs.find((x) => x.f === pcs[0]) || { f: pcs[0], abs: win ? { row: win.W.row + pcs[0].row, col: win.W.col + 1 + pcs[0].col } : { row: pcs[0].row, col: pcs[0].col } };
    const cr = win ? win.cursorRrn : this.mainShown && this.mainShown.cursorRrn;
    if (!target && cr) target = inputs.find((x) => x.f.rrn === cr) || null;
    if (!target && inputs.length) target = inputs[0];
    if (!target) {
      this.cursor = { row: 1, col: 1 };
      this.cursorShown = { row: 1, col: 1 };
      return;
    }
    this.cursor = { ...target.abs };
    if (win && this.recognised(win)) this.cursorShown = { row: target.f.row, col: target.f.col };
    else if (win && !win.readBefore) this.cursorShown = { row: target.f.row, col: win.W.col + target.f.col };
    else this.cursorShown = { ...target.abs };
  }

  recognised(win) { return win.W.col + win.W.w + 3 < COLS; }

  // ------------------------------------------------------------------
  // input from the client (Genie POST string)
  // ------------------------------------------------------------------
  /**
   * Returns { toProgram: bool }.  When false the screen changed (or not)
   * without the program seeing anything: refused key, system paging.
   */
  input(post) {
    const p = parsePost(post);
    const rec = this.pending && this.pending.rec;
    if (!rec) return { toProgram: false };
    const name = aidName(p.aid);
    const win = this.topWindow();
    const crow = p.crow || 1;
    const ccol = p.ccol || 1;
    const roll = name === 'ROLLUP' || name === 'ROLLDOWN';
    if (!win && roll && this.msgShownOn(crow)) return this.rollMessages(name, p);
    if (win && this.recognised(win)) {
      const W = win.W;
      const inside = crow > W.row && crow <= W.row + W.h && ccol > W.col + 1 && ccol <= W.col + W.w + 2;
      if (!inside) return { toProgram: false, ignored: true }; // Genie does not send it
    }
    // typed data goes onto the screen whatever the key
    this.applyTyped(p.fields);
    this.cursor = { row: crow, col: ccol };
    this.error = '';
    this.state = ' ';
    this.alarm = false;
    const ind = this.pending.ind;
    let resp = null;     // { ind, returnsData }
    if (name === 'ENTER') resp = { ind: null, data: true };
    else if (/^F\d+$/.test(name)) {
      const k = rec.keys[name];
      if (k && indOn(ind, k.cond)) resp = { ind: k.ind, data: k.type === 'CF' };
    } else if (roll) {
      const n = name === 'ROLLUP' ? rec.rollup : rec.rolldown;
      if (n !== null) resp = { ind: n, data: true };
      else if (rec.sfl && (win ? win.sflDsp : this.mainShown && this.mainShown.sflDsp)) {
        return this.systemRoll(rec, name, win, p);
      } else if (!win && this.msgShownOn(null)) {
        return this.rollMessages(name, p);
      }
    } else if (name === 'PRINT' && this.dspf.fileKw.some((k) => k.kw === 'PRINT')) {
      return { toProgram: false };
    }
    if (!resp) {
      this.refuse('Function key not allowed.', crow, ccol);
      return { toProgram: false };
    }
    // response indicators of the record: the pressed one on, the others off
    const set = {};
    for (const k of Object.values(rec.keys)) set[k.ind] = false;
    if (rec.rollup !== null) set[rec.rollup] = false;
    if (rec.rolldown !== null) set[rec.rolldown] = false;
    if (resp.ind !== null) set[resp.ind] = true;
    const csr = this.cursorField(rec, crow, ccol);
    const result = { toProgram: true, aid: name, indicators: set, returnsData: resp.data, values: {}, csr };
    if (resp.data) {
      // the record's input fields and the subfile changes go to the program
      for (const x of this.inputFields()) {
        const f = x.f;
        if (f.rec === rec.name && !f.sfl) result.values[f.name] = f.text;
        if (f.sfl && f.mdt) {
          const r = this.subfiles[f.sfl].recs.get(f.rrn);
          if (r) { r.vals[f.name] = f.text; r.mdt = true; }
        }
      }
    }
    this.pending = null;
    return result;
  }

  cursorField(rec, crow, ccol) {
    if (!rec.rtncsrloc) return null;
    let fld = '';
    const win = this.topWindow();
    for (const f of win ? [] : this.main) {
      if (f.rec === rec.name && f.name && f.row === crow && ccol >= f.col && ccol < f.col + f.len) fld = f.name;
    }
    return { rcd: rec.name, fld, names: rec.rtncsrloc };
  }

  applyTyped(fields) {
    const inputs = this.inputFields();
    for (const [idx, val] of Object.entries(fields)) {
      const x = inputs[Number(idx)];
      if (!x) continue;
      const f = x.f;
      f.text = String(val).slice(0, f.len).padEnd(f.len, ' ');
      f.mdt = true;
    }
  }

  systemRoll(rec, name, win, p) {
    const pag = rec.sflpag || 1;
    const total = this.sflCount(rec.sfl.name);
    const holder = win || this.mainShown;
    let top = holder.topRrn || 1;
    // typed data on the page goes into the subfile before it scrolls
    for (const x of this.inputFields()) {
      const f = x.f;
      if (f.sfl && f.mdt) {
        const r = this.subfiles[f.sfl].recs.get(f.rrn);
        if (r) { r.vals[f.name] = f.text; r.mdt = true; }
      }
    }
    const next = name === 'ROLLUP' ? top + pag : top - pag;
    if (next < 1 || next > total) {
      this.refuse('Roll up or down past the first or last record in file.', p.crow || 1, p.ccol || 1);
      return { toProgram: false };
    }
    top = next;
    const ind = this.pending.ind;
    const s = rec.sfl;
    const r1 = s.minRow;
    const r2 = s.minRow + pag * s.lines - 1;
    const list = this.sflFields(rec, top, ind, null);
    const end = this.sflEndField(rec, top, ind, win ? win.W.w + 1 : COLS);
    if (end) list.push(end);
    if (win) {
      win.fields = win.fields.filter((f) => f.row < r1 || f.row > r2 || f.clear);
      win.pagedRows = true;
      win.fields.push(...list);
      win.topRrn = top;
    } else {
      this.eraseRows(r1, r2);
      this.paintMain(list);
      this.mainShown.topRrn = top;
    }
    this.cursorShown = this.shownPos(p.crow || 1, p.ccol || 1);
    return { toProgram: false };
  }

  /**
   * The message subfile showing at least one message, on this line (row
   * null: on any line), or null.
   */
  msgShownOn(row) {
    const m = this.msgShown;
    if (!m) return null;
    const ctl = this.recs[m.ctl];
    if ((row !== null && ctl.sflmsgrcd !== row) || !this.main.some((f) => f.rec === ctl.sfl.name)) return null;
    return this.sflCount(ctl.sfl.name) > 0 ? m : null;
  }

  /**
   * Page Down/Up with the cursor on the message line: the device shows the
   * next/previous message itself, the program does not see the key.
   */
  rollMessages(name, p) {
    const m = this.msgShown;
    const ctl = this.recs[m.ctl];
    this.applyTyped(p.fields);
    const total = this.sflCount(ctl.sfl.name);
    const pag = ctl.sflpag || 1;
    const next = name === 'ROLLUP' ? m.top + pag : m.top - pag;
    if (next < 1 || next > total) {
      this.refuse('Roll up or down past the first or last record in file.', p.crow || 1, p.ccol || 1);
      return { toProgram: false };
    }
    m.top = next;
    this.main = this.main.filter((f) => f.rec !== ctl.sfl.name && !(f.sflend && f.rec === ctl.name));
    const list = this.msgLine(ctl, next);
    const end = this.sflEndField(ctl, next, m.ind, COLS);
    if (end) list.push(end);
    this.paintMain(list);
    this.cursor = { row: p.crow || 1, col: p.ccol || 1 };
    this.cursorShown = this.shownPos(this.cursor.row, this.cursor.col);
    this.error = '';
    this.state = ' ';
    return { toProgram: false };
  }

  /** Genie reports positions inside a recognised window relative to it. */
  shownPos(row, col) {
    const win = this.topWindow();
    if (win && this.recognised(win)) return { row: row - win.W.row, col: col - win.W.col - 1 };
    return { row, col };
  }

  /**
   * The workstation refuses the key: error line, input inhibited, nothing
   * reaches the program.  In a window Genie keeps the error to the window
   * width ("..." when longer).
   */
  refuse(text, row, col) {
    const win = this.topWindow();
    let t = text;
    if (win && this.recognised(win) && t.length > win.W.w) t = t.slice(0, win.W.w - 3) + '...';
    this.error = t;
    this.state = 'P';
    this.cursorShown = this.shownPos(row, col);
  }

  // ------------------------------------------------------------------
  // capture in Genie's shape
  // ------------------------------------------------------------------
  capture() {
    const buf = Array.from({ length: ROWS }, () => Array(COLS).fill(' '));
    const put = (row, col, text) => {
      for (let i = 0; i < text.length; i++) {
        const c = col + i;
        if (row >= 1 && row <= ROWS && c >= 1 && c <= COLS) buf[row - 1][c - 1] = text[i];
      }
    };
    const out = (f, extra = {}) => {
      const o = { type: f.input && !extra.forceO ? 'I' : 'O', row: f.row, col: f.col, attr: hex(f.attr), data: rtrim(f.text.slice(0, f.len)), size: f.len };
      return o;
    };
    for (const f of this.main) put(f.row, f.col, f.text.slice(0, f.len));
    const main = this.main.filter((f) => !this.unreported(f, this.main));
    const layers = [];
    const win = this.topWindow();
    const sortLayer = (list) => {
      const pos = list.filter((x) => key(x) >= 0).sort((a, b) => key(a) - key(b));
      const negs = list.filter((x) => key(x) < 0);
      return pos.concat(negs);
    };
    if (!win) {
      const fl = sortLayer(main.map((f) => out(f)));
      let idx = 0;
      for (const o of fl) if (o.type === 'I') { o.idx = idx++; o.monocase = true; }
      layers.push({ width: COLS, height: ROWS, fields: fl });
    } else {
      const W = win.W;
      // window drawing in the buffer
      const hasContent = new Set(win.fields.filter((f) => !f.sflend).map((f) => f.row));
      put(W.row, W.col, '.'.repeat(W.w + 4));
      for (let r = 1; r <= W.h; r++) {
        put(W.row + r, W.col, ':' + ' '.repeat(W.w + 2) + ':');
      }
      put(W.row + W.h + 1, W.col, ':' + '.'.repeat(W.w + 2) + ':');
      for (const f of win.fields) put(W.row + f.row, W.col + 1 + f.col, f.text.slice(0, f.len));
      const content = win.fields.map((f) => out(f));
      if (this.recognised(win)) {
        layers.push({ width: COLS, height: ROWS, fields: sortLayer(main.map((f) => out(f, { forceO: true }))) });
        const border = [];
        border.push({ type: 'O', row: 0, col: -1, attr: '3A', data: '.'.repeat(W.w + 4), size: W.w + 4, noRender: true });
        for (let r = 1; r <= W.h; r++) {
          border.push({ type: 'O', row: r, col: -1, attr: '3A', data: ':', size: 1, noRender: true });
          border.push({ type: 'O', row: r, col: W.w + 2, attr: '3A', data: ':', size: 1, noRender: true });
        }
        border.push({ type: 'O', row: W.h + 1, col: -1, attr: '3A', data: ':' + '.'.repeat(W.w + 2) + ':', size: W.w + 4, noRender: true });
        const fl = sortLayer(content.concat(border));
        let idx = 0;
        for (const o of fl) if (o.type === 'I') { o.idx = idx++; o.monocase = true; }
        layers.push({ width: W.w, height: W.h, row: W.row, col: W.col, restrictcursor: true, fields: fl });
      } else {
        // flat: everything in layer 0 at absolute positions
        const all = main.map((f) => out(f, { forceO: true }));
        all.push({ type: 'O', row: W.row, col: W.col, attr: '3A', data: '.'.repeat(W.w + 4), size: W.w + 4 });
        for (let r = 1; r <= W.h; r++) {
          all.push({ type: 'O', row: W.row + r, col: W.col, attr: '3A', data: ':', size: 1 });
          if (!hasContent.has(r) && !(win.pagedRows && this.inSflRows(win, r))) {
            all.push({ type: 'O', row: W.row + r, col: W.col + 2, attr: '20', data: '', size: W.w });
          }
          all.push({ type: 'O', row: W.row + r, col: W.col + W.w + 3, attr: '3A', data: ':', size: 1 });
        }
        all.push({ type: 'O', row: W.row + W.h + 1, col: W.col, attr: '3A', data: ':' + '.'.repeat(W.w + 2) + ':', size: W.w + 4 });
        for (const o of content) { o.row += W.row; o.col += W.col + 1; all.push(o); }
        const fl = sortLayer(all);
        let idx = 0;
        for (const o of fl) if (o.type === 'I') { o.idx = idx++; o.monocase = true; }
        layers.push({ width: COLS, height: ROWS, fields: fl });
      }
    }
    const cur = this.cursorShown || this.cursor;
    return {
      buffer: buf.map((r) => r.join('')),
      layers,
      error: this.error || '',
      cursor: { row: cur.row, col: cur.col },
      crow: cur.row,
      ccol: cur.col,
      state: this.state,
      alarm: this.alarm,
    };
  }

  /**
   * Fields Genie does not list although the record writes them (observed
   * in every capture, see README "Display emulation"): a blank output
   * field of a record format that is not a subfile record, normal
   * attribute, that starts right after a blank output field with the same
   * attribute and ends right before another field's attribute byte (both
   * of its boundaries belong to its neighbours).  The screen text is the
   * same either way.  Subfile records keep such fields.
   */
  unreported(f, list) {
    const blankOut = (x) => !x.input && !x.sfl && !x.sflend && x.attr === 0x20 && /^ *$/.test(x.text.slice(0, x.len));
    if (!blankOut(f)) return false;
    const prev = list.find((x) => x !== f && x.row === f.row && x.col + x.len + 1 === f.col);
    if (!prev || !blankOut(prev)) return false;
    return list.some((x) => x !== f && x.row === f.row && x.col - 1 === f.col + f.len);
  }

  inSflRows(win, r) {
    const rec = this.recs[win.rec];
    if (!rec.sfl) return false;
    return r >= rec.sfl.minRow && r < rec.sfl.minRow + (rec.sflpag || 1) * rec.sfl.lines;
  }
}

/** Parse "crow=5&ccol=33&aid=241&0=abc" (URL-encoded) */
function parsePost(post) {
  const out = { crow: 1, ccol: 1, aid: 241, fields: {} };
  for (const part of String(post || '').split('&')) {
    if (!part) continue;
    const i = part.indexOf('=');
    const k = decodeURIComponent((i < 0 ? part : part.slice(0, i)).replace(/\+/g, ' '));
    const v = i < 0 ? '' : decodeURIComponent(part.slice(i + 1).replace(/\+/g, ' '));
    if (k === 'crow') out.crow = Number(v);
    else if (k === 'ccol') out.ccol = Number(v);
    else if (k === 'aid') out.aid = Number(v);
    else if (/^\d+$/.test(k)) out.fields[k] = v;
  }
  return out;
}

module.exports = { Display, parsePost, aidName, compileRecord };
