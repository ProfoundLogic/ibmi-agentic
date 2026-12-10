'use strict';
/*
 * RPG runtime for converted programs (see tools/rpg2js.js).
 *
 * Holds the program's storage (D-spec fields, data structures, arrays,
 * externally described file and display fields, indicators) and implements
 * each operation code with its RPG IV semantics:
 *
 *   MOVEL / MOVE   left / right adjusted character moves, (P) pads
 *   Z-ADD, MULT, DIV/MVR   fixed-form arithmetic: high-order digits that do
 *                  not fit are dropped (TRUNCNBR(*YES)), decimals truncated
 *                  unless half-adjust (H) is asked for
 *   EVAL           expression result into the target; a numeric result
 *                  that does not fit is an error (RNX0103), never truncated
 *   CAT            factor 1 + n blanks + factor 2; without (P) the rest of
 *                  the result field keeps its old characters
 *   comparisons    character: EBCDIC order, shorter operand blank padded;
 *                  numeric: exact decimal
 *   ADD / SUB      fixed form like Z-ADD (TRUNCNBR(*YES))
 *   MOVEA          array elements, one after the other, into a field
 *   LOOKUP         array search from the index, EQ indicator
 *   TESTN          numeric test of a character field (the last character
 *                  may carry a sign zone: A-I, {, } and J-R are numeric)
 *   TEST(D), MOVE *ISO, ADDDUR / SUBDUR *D   dates
 *   native file I/O (CHAIN, SETLL, SETGT, READ, READE, WRITE, UPDATE,
 *                  DELETE, UNLOCK, OPEN, CLOSE, COMMIT, ROLBK) through
 *                  lib/nativeio.js; USROPN files start closed
 *   WORKSTN I/O (WRITE, EXFMT, READC, CHAIN and UPDATE of a subfile
 *                  record) through lib/display.js
 *   CALL of the system APIs QMHSNDPM, QMHRMVPM and QCMDEXC (STRCMTCTL)
 */
const D = require('./decimal');
const { Dec } = D;
const EB = require('./ebcdic');
const E = require('./edit');

class Fig { constructor(f) { this.f = f; } }
const FIGS = {};
function fig(name) { return FIGS[name] || (FIGS[name] = new Fig(name)); }

class RpgError extends Error {
  constructor(msg, status) { super(msg); this.rpgStatus = status; }
}

const ZONE_NEG = '}JKLMNOPQR'; // EBCDIC x'D0'-x'D9' shown as characters

function zonedEncode(dec, digits, scale) {
  const v = D.fit(dec, digits, scale, 'trunc');
  const neg = v.m < 0n;
  let s = (neg ? -v.m : v.m).toString().padStart(digits, '0');
  if (neg) s = s.slice(0, -1) + ZONE_NEG[Number(s[s.length - 1])];
  return s;
}

function zonedDecode(s, scale) {
  // Each byte gives its EBCDIC digit portion (low nibble); the zone of the
  // last byte gives the sign (x'D' or x'B' negative).  So MOVE 'A12' gives
  // 112 like in RPG.  Blanks count as 0 (a never-set zoned subfield).
  let neg = false;
  let t = '';
  for (let i = 0; i < s.length; i++) {
    const c = s[i];
    if (c >= '0' && c <= '9') { t += c; continue; }
    if (c === ' ') { t += '0'; continue; }
    const e = EB.weight(c);
    const digit = e & 0x0f;
    if (digit > 9) throw new RpgError(`Decimal data error (RNX0907): "${s}".`, 907);
    t += String(digit);
    if (i === s.length - 1 && ((e >> 4) === 0x0d || (e >> 4) === 0x0b)) neg = true;
  }
  return new Dec(BigInt(t || '0') * (neg ? -1n : 1n), scale);
}

function withDigits(dec, digits) { const d = new Dec(dec.m, dec.s); d.digits = digits; return d; }

function isNum(def) { return def && ['P', 'S', 'Y', 'I', 'B', 'U', 'F'].includes(def.t); }

class Runtime {
  /**
   * @param prog    the converted module (FILES, DEFS, DSS, CONSTS, CTDATA, program)
   * @param opts    { display, nativeio, extDefs: {name: def}, formats: {fmt: {...}},
   *                  psds: { PGMNAM, USRPRF }, waitInput: async () => result }
   */
  constructor(prog, opts) {
    this.prog = prog;
    this.opts = opts;
    this.display = opts.display;
    this.io = opts.nativeio;
    this.defs = {};
    this.vals = new Map();
    this.dsStore = new Map();
    this.binStore = new Map();
    this.in = {};
    for (let i = 1; i <= 99; i++) this.in[String(i).padStart(2, '0')] = false;
    this.in.LR = false;
    this.fileState = {};  // per file: found, eof, equal
    this.lastError = false;
    this.lastDiv = null;
    this.cmtctl = false;   // commitment control started (STRCMTCTL)
    // files open at program start: every file except the USROPN ones
    this.open = new Set(Object.values(prog.FILES).filter((f) => !f.usropn).map((f) => f.name));
    this.setupStorage();
    const self = this;
    this.v = new Proxy({}, {
      get(_, name) {
        if (typeof name !== 'string') return undefined;
        const def = self.defs[name];
        if (!def) throw new RpgError(`field ${name} is not defined`, 0);
        if (def.dim) return (i) => self.get(name, self.index(def, i));
        return self.get(name);
      },
    });
    this.$ = this.ops();
  }

  // -------------------------------------------------------------- storage
  setupStorage() {
    const P = this.prog;
    for (const [n, d] of Object.entries(this.opts.extDefs || {})) this.defs[n] = { ...d, name: n };
    for (const [n, d] of Object.entries(P.DEFS)) this.defs[n] = { ...d, name: n };
    for (const [n, ds] of Object.entries(P.DSS)) {
      this.defs[n] = { name: n, t: 'DS', len: ds.len, dsDef: ds };
      this.dsStore.set(n, ' '.repeat(ds.len));
    }
    for (const [n, d] of Object.entries(this.defs)) {
      if (d.t === 'DS' || d.ds) continue;
      const init = () => this.initial(d);
      if (d.dim) {
        const a = [null];
        for (let i = 1; i <= d.dim; i++) a.push(init());
        if (d.ctdata && P.CTDATA[n]) {
          P.CTDATA[n].forEach((line, i) => { if (i + 1 <= d.dim) a[i + 1] = line.slice(0, d.len).padEnd(d.len, ' '); });
        }
        // ALT(array): the alternating array's elements follow the main
        // array's elements in each compile-time data record
        if (d.alt && P.CTDATA[d.alt] && this.defs[d.alt]) {
          const main = this.defs[d.alt];
          P.CTDATA[d.alt].forEach((line, i) => {
            if (i + 1 <= d.dim) a[i + 1] = line.padEnd(main.len + d.len, ' ').slice(main.len, main.len + d.len);
          });
        }
        this.vals.set(n, a);
      } else this.vals.set(n, init());
    }
    // DS subfield initial values (INZ)
    for (const [n, d] of Object.entries(this.defs)) {
      if (!d.ds) continue;
      if (d.t === 'I' || d.t === 'P' || d.t === 'B') this.binStore.set(n, d.dim ? Array(d.dim + 1).fill(D.dec(0)) : D.dec(d.inz || 0));
      if (d.inz !== undefined && d.t !== 'I') {
        if (isNum(d)) this.set(n, D.dec(d.inz)); else this.set(n, String(d.inz));
      }
    }
    // program status data structure
    const psds = Object.entries(P.DSS).find(([, ds]) => ds.sds);
    if (psds) {
      // by the subfield's position: 1-10 program (procedure) name, 254-263 user
      const ps = this.opts.psds || {};
      const byPos = { 1: ps.PGMNAM, 254: ps.USRPRF };
      for (const sub of psds[1].subs) {
        const val = ps[sub] !== undefined ? ps[sub] : byPos[this.defs[sub].from];
        if (val !== undefined) this.set(sub, val);
      }
    }
  }

  initial(d) {
    if (d.t === 'D') return d.inz ? d.inz : '0001-01-01';
    if (isNum(d)) return withDigits(D.rescale(D.dec(d.inz !== undefined ? d.inz : 0), d.dec || 0), d.len);
    return (d.inz !== undefined ? String(d.inz) : '').padEnd(d.len, ' ').slice(0, d.len);
  }

  index(def, i) {
    const n = Number(i instanceof Dec ? D.toNumber(i) : i);
    if (!Number.isInteger(n) || n < 1 || n > def.dim) throw new RpgError(`Array index ${i} not valid for ${def.name} (RNX0121).`, 121);
    return n;
  }

  get(name, idx) {
    const d = this.defs[name];
    if (d.t === 'DS') return this.dsStore.get(name);
    if (d.ds) {
      if (this.binStore.has(name)) { const b = this.binStore.get(name); return d.dim ? b[idx] : b; }
      const s = this.dsStore.get(d.ds);
      const off = d.from - 1 + (d.dim ? (idx - 1) * d.bytes : 0);
      const raw = s.slice(off, off + d.bytes);
      if (isNum(d)) return withDigits(zonedDecode(raw, d.dec), d.len);
      return raw;
    }
    const v = this.vals.get(name);
    return d.dim ? v[idx] : v;
  }

  /** Store an already converted value (string of any length / Dec / date). */
  set(name, value, idx) {
    const d = this.defs[name];
    if (!d) throw new RpgError(`field ${name} is not defined`, 0);
    if (d.t === 'DS') { this.dsStore.set(name, String(value).padEnd(d.len, ' ').slice(0, d.len)); return; }
    let val;
    if (d.t === 'D') val = value;
    else if (isNum(d)) val = withDigits(D.fit(value, d.len, d.dec, 'trunc'), d.len);
    else val = String(value).padEnd(d.len, ' ').slice(0, d.len);
    if (d.ds) {
      if (this.binStore.has(name)) { if (d.dim) this.binStore.get(name)[idx] = val; else this.binStore.set(name, val); return; }
      const s = this.dsStore.get(d.ds);
      const off = d.from - 1 + (d.dim ? (idx - 1) * d.bytes : 0);
      const raw = isNum(d) ? zonedEncode(val, d.len, d.dec) : val;
      this.dsStore.set(d.ds, s.slice(0, off) + raw + s.slice(off + d.bytes));
      return;
    }
    if (d.dim) this.vals.get(name)[idx] = val; else this.vals.set(name, val);
  }

  resolveTarget(t) {
    if (typeof t === 'string') return { name: t, def: this.defs[t], idx: undefined };
    if (Array.isArray(t)) { const def = this.defs[t[0]]; return { name: t[0], def, idx: this.index(def, t[1]) }; }
    return t; // { ind }
  }

  /** Character form of a value for MOVE/MOVEL/CAT. */
  charOf(v, len) {
    if (v instanceof Fig) {
      if (v.f === '*BLANKS' || v.f === '*BLANK') return ' '.repeat(len || 1);
      if (v.f === '*ON') return '1';
      if (v.f === '*OFF') return '0';
      if (v.f === '*HIVAL') return EB.HIVAL_CH.repeat(len || 1);
      if (v.f === '*LOVAL') return EB.LOVAL_CH.repeat(len || 1);
      if (v.f === '*ZERO' || v.f === '*ZEROS') return '0'.repeat(len || 1);
    }
    if (v instanceof Dec) return zonedEncode(v, v.digits || Math.max(1, D.intDigits(v) + v.s), v.s);
    if (typeof v === 'boolean') return v ? '1' : '0';
    return String(v);
  }

  // ---------------------------------------------------------- operations
  ops() {
    const rt = this;
    const num = (x) => (x instanceof Fig ? (x.f === '*ZERO' || x.f === '*ZEROS' ? D.dec(0) : x) : x);
    const cmp = (a, b) => {
      if (a instanceof Fig && b instanceof Fig) return 0;
      const isN = (x) => x instanceof Dec || typeof x === 'number' || typeof x === 'bigint';
      if (isN(a) || isN(b)) {
        const fa = a instanceof Fig ? (a.f === '*HIVAL' ? D.dec('9'.repeat(31)) : a.f === '*LOVAL' ? D.dec('-' + '9'.repeat(31)) : D.dec(0)) : a;
        const fb = b instanceof Fig ? (b.f === '*HIVAL' ? D.dec('9'.repeat(31)) : b.f === '*LOVAL' ? D.dec('-' + '9'.repeat(31)) : D.dec(0)) : b;
        return D.cmp(fa, fb);
      }
      const sa = a instanceof Fig ? rt.charOf(a, String(b).length) : String(a);
      const sb = b instanceof Fig ? rt.charOf(b, String(a).length) : String(b);
      return EB.compare(sa, sb);
    };
    const fs = (file) => rt.fileState[file] || (rt.fileState[file] = { found: false, eof: false, equal: false });
    const $ = {
      in: rt.in,
      fig,
      n: (t) => D.dec(t),
      eq: (a, b) => cmp(a, b) === 0,
      ne: (a, b) => cmp(a, b) !== 0,
      lt: (a, b) => cmp(a, b) < 0,
      gt: (a, b) => cmp(a, b) > 0,
      le: (a, b) => cmp(a, b) <= 0,
      ge: (a, b) => cmp(a, b) >= 0,
      // + on character operands concatenates
      add: (a, b) => (typeof a === 'string' || typeof b === 'string' ? String(a) + String(b) : D.add(num(a), num(b))),
      sub: (a, b) => D.sub(num(a), num(b)),
      mul: (a, b) => D.mul(num(a), num(b)),
      div: (a, b) => D.div(num(a), num(b), 25),
      neg: (a) => D.neg(num(a)),
      found: (f) => fs(f).found,
      eof: (f) => fs(f).eof,
      equal: (f) => fs(f).equal,
      error: () => rt.lastError,
      triml: (s) => String(s).replace(/^ +/, ''),
      trimr: (s) => String(s).replace(/ +$/, ''),
      trim: (s) => String(s).replace(/^ +| +$/g, ''),
      /** %CHAR of a number: no leading zeros, '-' sign, decimal point when it has decimals. */
      char: (x) => {
        if (!(x instanceof Dec)) return typeof x === 'string' ? x : rt.charOf(x, 0);
        const neg = x.m < 0n;
        let d = (neg ? -x.m : x.m).toString();
        if (x.s) {
          d = d.padStart(x.s + 1, '0');
          d = d.slice(0, -x.s).replace(/^0+/, '') + '.' + d.slice(-x.s);
        }
        return (neg ? '-' : '') + d;
      },
      isOpen: (file) => rt.open.has(file),
      editw: (name, word) => {
        const d = rt.defs[name];
        return E.editWord(rt.get(name), d.len, d.dec || 0, word);
      },

      /** MOVEL: left adjusted move; (P) pads the rest of the result with blanks. */
      movel(t, src, pad) {
        t = rt.resolveTarget(t);
        if (t.ind) { rt.in[t.ind] = rt.charOf(src, 1)[0] === '1'; return; }
        const d = t.def;
        if (isNum(d)) {
          if (src instanceof Fig) { rt.set(t.name, src.f === '*HIVAL' ? D.dec('9'.repeat(d.len - d.dec) + (d.dec ? '.' + '9'.repeat(d.dec) : '')) : D.dec(0), t.idx); return; }
          const old = zonedEncode(rt.get(t.name, t.idx), d.len, d.dec);
          const s = rt.charOf(src, d.len);
          let r = pad ? s.slice(0, d.len).padEnd(d.len, '0') : s.slice(0, d.len) + old.slice(Math.min(s.length, d.len));
          r = r.replace(/ /g, '0');
          rt.set(t.name, zonedDecode(r, d.dec), t.idx);
          return;
        }
        const len = d.t === 'DS' ? d.len : d.len;
        const s = rt.charOf(src, len);
        const old = rt.get(t.name, t.idx);
        const r = pad ? s.slice(0, len).padEnd(len, ' ') : s.slice(0, len) + old.slice(Math.min(s.length, len));
        rt.set(t.name, r, t.idx);
      },

      /** MOVE: right adjusted move; (P) pads on the left. */
      move(t, src, pad) {
        t = rt.resolveTarget(t);
        if (t.ind) { rt.in[t.ind] = rt.charOf(src, 1).slice(-1) === '1'; return; }
        const d = t.def;
        if (isNum(d) && (src instanceof Dec || typeof src === 'number')) { $.zadd(t.idx === undefined ? t.name : [t.name, t.idx], src); return; }
        const len = d.len;
        const s = rt.charOf(src, len);
        if (isNum(d)) {
          const old = zonedEncode(rt.get(t.name, t.idx), d.len, d.dec);
          const r = s.length >= len ? s.slice(-len) : (pad ? '0'.repeat(len - s.length) : old.slice(0, len - s.length)) + s;
          rt.set(t.name, zonedDecode(r.replace(/ /g, '0'), d.dec), t.idx);
          return;
        }
        const old = rt.get(t.name, t.idx);
        const r = s.length >= len ? s.slice(-len) : (pad ? ' '.repeat(len - s.length) : old.slice(0, len - s.length)) + s;
        rt.set(t.name, r, t.idx);
      },

      /** MOVEA: the array's elements, one after the other, into a field (left adjusted). */
      movea(t, arr, pad) {
        const d = rt.defs[arr];
        let s = '';
        for (let i = 1; i <= d.dim; i++) s += rt.charOf(rt.get(arr, i), d.len);
        $.movel(t, s, pad);
      },

      /** ADD / SUB: factor 1 (or the result) +/- factor 2, fixed form. */
      addop(t, a, b, half) {
        const cur = a === null ? rt.get(rt.resolveTarget(t).name, rt.resolveTarget(t).idx) : a;
        $.zadd(t, D.add(num(cur), num(b)), half);
      },
      subop(t, a, b, half) {
        const cur = a === null ? rt.get(rt.resolveTarget(t).name, rt.resolveTarget(t).idx) : a;
        $.zadd(t, D.sub(num(cur), num(b)), half);
      },

      /**
       * LOOKUP arg in an array from the index (1 without one).  Found: the
       * index points to the element, EQ on.  Not found: the index is 1.
       */
      lookup(arg, arr, idx, inds) {
        const d = rt.defs[arr];
        const start = idx ? Math.max(1, D.toNumber(rt.get(idx))) : 1;
        let at = 0;
        for (let i = start; i <= d.dim; i++) if (cmp(rt.get(arr, i), arg) === 0) { at = i; break; }
        if (idx) $.zadd(idx, at || 1);
        if (inds.eq) rt.in[inds.eq] = at > 0;
        if (inds.hi) rt.in[inds.hi] = false;
        if (inds.lo) rt.in[inds.lo] = false;
        return at > 0;
      },

      /**
       * TESTN: HI numeric (digits; the last character may also be a zoned
       * sign digit A-I, {, }, J-R), LO leading blanks then numeric, EQ blanks.
       */
      testn(value, inds) {
        const s = rt.charOf(value, 0);
        const digitsOk = (x) => x.length > 0 && /^[0-9]*$/.test(x.slice(0, -1)) && /[0-9A-R{}]/.test(x[x.length - 1]);
        const blanks = /^ *$/.test(s);
        const lead = /^ +[^ ]/.test(s) && digitsOk(s.replace(/^ +/, ''));
        const numeric = !blanks && !/^ /.test(s) && digitsOk(s);
        if (inds.hi) rt.in[inds.hi] = numeric;
        if (inds.lo) rt.in[inds.lo] = lead;
        if (inds.eq) rt.in[inds.eq] = blanks;
      },

      /** MOVE *ISO from a date field to a number: YYYYMMDD. */
      moveFromDate(t, src, fmt) {
        const iso = String(src);
        $.zadd(t, D.dec(iso.slice(0, 4) + iso.slice(5, 7) + iso.slice(8, 10)));
      },

      /** ADDDUR n:*D. */
      adddur(t, d1, n, unit) {
        if (unit !== '*D') throw new RpgError('ADDDUR unit not supported: ' + unit, 0);
        const iso = String(d1);
        const ms = Date.UTC(Number(iso.slice(0, 4)), Number(iso.slice(5, 7)) - 1, Number(iso.slice(8, 10))) + D.toNumber(num(n)) * 86400000;
        const dt = new Date(ms);
        const r = `${String(dt.getUTCFullYear()).padStart(4, '0')}-${String(dt.getUTCMonth() + 1).padStart(2, '0')}-${String(dt.getUTCDate()).padStart(2, '0')}`;
        if (dt.getUTCFullYear() < 1 || dt.getUTCFullYear() > 9999) throw new RpgError('Date result out of range (RNX0112).', 112);
        rt.set(rt.resolveTarget(t).name, r, rt.resolveTarget(t).idx);
      },

      /** MOVE with a date format in factor 1: numeric YYYYMMDD -> date field. */
      moveDate(t, src, fmt) {
        t = rt.resolveTarget(t);
        const s = zonedEncode(D.dec(src), 8, 0);
        if (!validIso0(s)) throw new RpgError(`Date, time or timestamp value is not valid (RNX0112): ${s}.`, 112);
        rt.set(t.name, `${s.slice(0, 4)}-${s.slice(4, 6)}-${s.slice(6, 8)}`, t.idx);
      },

      /** Z-ADD: fixed-form, excess high-order digits dropped. */
      zadd(t, src, half) {
        t = rt.resolveTarget(t);
        const d = t.def;
        rt.set(t.name, D.fit(num(src) instanceof Fig ? 0 : num(src), d.len, d.dec, 'trunc', !!half), t.idx);
      },

      mult(t, a, b, half) {
        t = rt.resolveTarget(t);
        const d = t.def;
        rt.set(t.name, D.fit(D.mul(num(a), num(b)), d.len, d.dec, 'trunc', !!half), t.idx);
      },

      /** DIV: quotient truncated to the result's decimals; remainder kept for MVR. */
      divop(t, a, b) {
        t = rt.resolveTarget(t);
        const d = t.def;
        a = D.dec(num(a)); b = D.dec(num(b));
        if (b.m === 0n) throw new RpgError('Attempt to divide by zero (RNX0102).', 102);
        const q = D.rescale(D.div(a, b, d.dec + 1), d.dec);
        rt.lastDiv = { rem: D.sub(a, D.mul(q, b)) };
        rt.set(t.name, D.fit(q, d.len, d.dec, 'trunc'), t.idx);
      },

      mvr(t) {
        t = rt.resolveTarget(t);
        const d = t.def;
        rt.set(t.name, D.fit(rt.lastDiv.rem, d.len, d.dec, 'trunc'), t.idx);
      },

      /** EVAL / EVAL(H). */
      eval(t, val, half) {
        t = rt.resolveTarget(t);
        if (t.ind) { rt.in[t.ind] = val instanceof Fig ? val.f === '*ON' : !!val; return; }
        const d = t.def;
        if (isNum(d)) {
          if (val instanceof Fig) { $.movel(t.idx === undefined ? t.name : [t.name, t.idx], val, true); return; }
          rt.set(t.name, D.fit(val, d.len, d.dec, 'eval', !!half), t.idx);
          return;
        }
        const len = d.len;
        rt.set(t.name, rt.charOf(val, len).padEnd(len, ' ').slice(0, len), t.idx);
      },

      /** CAT: factor 1 (or the result) + blanks + factor 2. */
      cat(t, f1, f2, blanks, pad) {
        t = rt.resolveTarget(t);
        const d = t.def;
        const old = rt.get(t.name, t.idx);
        let a = f1 === null ? old : rt.charOf(f1, 0);
        if (blanks !== null) a = a.replace(/ +$/, '') + ' '.repeat(blanks);
        const s = a + rt.charOf(f2, 0);
        const len = d.len;
        const r = pad ? s.slice(0, len).padEnd(len, ' ') : s.slice(0, len) + old.slice(Math.min(s.length, len));
        rt.set(t.name, r, t.idx);
      },

      xlate(t, from, to, src) {
        from = String(from); to = String(to);
        const s = [...rt.charOf(src, 0)].map((c) => { const i = from.indexOf(c); return i >= 0 && i < to.length ? to[i] : c; }).join('');
        $.movel(t, s, false);
      },

      /** CHECKR: position of the right-most character of base not in the comparator. */
      checkr(t, comparator, base) {
        const c = rt.charOf(comparator, 0);
        const s = rt.charOf(base, 0);
        let pos = 0;
        for (let i = s.length - 1; i >= 0; i--) if (!c.includes(s[i])) { pos = i + 1; break; }
        $.zadd(t, pos);
      },

      /**
       * CHECK: position of the first character of base not in the
       * comparator (0: none) into t when given; the EQ indicator is on when
       * such a character was found.
       */
      check(t, comparator, base, inds) {
        const c = rt.charOf(comparator, 0);
        const s = rt.charOf(base, 0);
        let pos = 0;
        for (let i = 0; i < s.length; i++) if (!c.includes(s[i])) { pos = i + 1; break; }
        if (t) $.zadd(t, pos);
        if (inds && inds.eq) rt.in[inds.eq] = pos > 0;
      },

      /** TEST(D): %ERROR (and the LO indicator) when the value is not a valid date. */
      testDate(value, fmt, inds) {
        let ok = false;
        if (value instanceof Dec && (fmt === '*ISO' || fmt === '*ISO0')) ok = validIso0(zonedEncode(value, 8, 0));
        else if (fmt === '*ISO0') ok = validIso0(rt.charOf(value, 0));
        rt.lastError = !ok;
        if (inds && inds.lo) rt.in[inds.lo] = !ok;
      },

      subdur(t, d1, d2, unit) {
        const days = (iso) => Date.UTC(Number(iso.slice(0, 4)), Number(iso.slice(5, 7)) - 1, Number(iso.slice(8, 10))) / 86400000;
        if (unit !== '*D') throw new RpgError('SUBDUR unit not supported: ' + unit, 0);
        $.zadd(t, days(String(d1)) - days(String(d2)));
      },

      sorta(name) {
        const d = rt.defs[name];
        const arr = [];
        for (let i = 1; i <= d.dim; i++) arr.push(rt.get(name, i));
        arr.sort((a, b) => cmp(a, b));
        arr.forEach((x, i) => rt.set(name, x, i + 1));
      },

      clearFormat(fmt) {
        for (const f of rt.opts.formats[fmt].fields) rt.set(f.name, isNum(rt.defs[f.name]) ? D.dec(0) : '');
      },

      // ---------------------------------------------------- native files
      async chain(key, fmt, ext) {
        if (rt.isSflFormat(fmt)) { rt.dspChain(key, fmt); return undefined; }
        rt.checkOpen(fmt);
        const r = await rt.io.chain(rt, key, fmt, ext);
        return r;
      },
      async setll(key, fmt) { rt.checkOpen(fmt); return rt.io.setll(rt, key, fmt); },
      async setgt(key, fmt) { rt.checkOpen(fmt); return rt.io.setgt(rt, key, fmt); },
      async reade(key, fmt) { rt.checkOpen(fmt); return rt.io.reade(rt, key, fmt); },
      async read(fmt) { rt.checkOpen(fmt); return rt.io.read(rt, fmt); },
      async dbWrite(fmt, ext) { rt.checkOpen(fmt); return rt.io.write(rt, fmt, ext); },
      async update(fmt, ext) {
        if (rt.isSflFormat(fmt)) { rt.dspUpdate(fmt); return undefined; }
        rt.checkOpen(fmt);
        return rt.io.update(rt, fmt, ext);
      },
      async delete(fmt, ext) { rt.checkOpen(fmt); return rt.io.del(rt, fmt, ext); },
      async unlock(file, ext) {
        if (ext && ext.includes('E')) rt.lastError = false;
        if (!rt.open.has(file)) { if (ext && ext.includes('E')) { rt.lastError = true; return undefined; } throw rt.notOpen(file); }
        return rt.io.unlock(rt, file, ext || '');
      },

      /**
       * OPEN: a COMMIT file is opened under commitment control when the
       * control has been started and its COMMIT(var) is '1'.  A file that
       * cannot be (not journaled, control not started) is not opened:
       * %ERROR with (E), otherwise the program ends.
       */
      async open(file, ext) {
        if (ext.includes('E')) rt.lastError = false;
        const f = rt.prog.FILES[file];
        const fail = (msg, status) => {
          if (ext.includes('E')) { rt.lastError = true; return; }
          throw new RpgError(msg, status);
        };
        if (rt.open.has(file)) return fail(`File ${file} is already open (RNX1215).`, 1215);
        const cmt = !!f.commit && (f.commit === true || String(rt.get(f.commit)) === '1');
        if (cmt) {
          if (!rt.cmtctl) return fail(`Commitment definition not found for file ${file} (CPF4293).`, 1216);
          let ok = false;
          try { ok = await rt.io.openCommit(file); } catch (e) { ok = false; }
          if (!ok) return fail(`File ${file} cannot be opened under commitment control: it is not journaled (CPF4326).`, 1216);
        } else rt.io.openPlain(file);
        rt.open.add(file);
        return undefined;
      },
      async close(file, ext) {
        if (ext.includes('E')) rt.lastError = false;
        if (!rt.open.has(file)) return undefined;
        rt.open.delete(file);
        await rt.io.closeFile(file);
        return undefined;
      },
      async commit(ext) { await rt.io.commit(); },
      async rolbk(ext) { await rt.io.rollback(); },

      // ---------------------------------------------------- workstation
      write(fmt) { rt.dspWrite(fmt); },
      async exfmt(fmt) { await rt.dspExfmt(fmt); },
      readc(sfl) { rt.dspReadc(sfl); },

      // ---------------------------------------------------- system APIs
      async call(pgm, parms, ext) {
        if (ext && ext.includes('E')) rt.lastError = false;
        try {
          rt.callApi(String(pgm).trim().toUpperCase(), parms);
        } catch (e) {
          if (ext && ext.includes('E') && e instanceof RpgError) { rt.lastError = true; return; }
          throw e;
        }
      },
    };
    return $;
  }

  isSflFormat(fmt) { return !!(this.display && this.display.recs[fmt] && this.display.recs[fmt].isSfl); }

  notOpen(file) { return new RpgError(`File ${file} is not open (RNX1211).`, 1211); }

  /** A file operation on a USROPN file that is closed ends the program (RNX1211). */
  checkOpen(fmt) {
    const file = this.io.fileOf(fmt);
    if (!this.open.has(file)) throw this.notOpen(file);
  }

  fileStateOf(file) { return this.fileState[file] || (this.fileState[file] = { found: false, eof: false, equal: false }); }

  // ------------------------------------------------------- display file
  valsFn() {
    return (name) => {
      const d = this.defs[name];
      if (!d) return '';
      return this.get(name);
    };
  }

  dspFile() { return Object.values(this.prog.FILES).find((f) => f.device === 'WORKSTN'); }

  dspWrite(fmt) {
    const file = this.dspFile();
    const rec = this.display.recs[fmt];
    if (rec.isSfl) {
      const rrnVar = file.sfile[fmt];
      const rrn = D.toNumber(this.get(rrnVar));
      this.display.sflWrite(fmt, rrn, this.valsFn(), this.in);
    } else {
      this.display.write(fmt, this.valsFn(), this.in);
    }
  }

  async dspExfmt(fmt) {
    this.display.write(fmt, this.valsFn(), this.in);
    this.display.startRead(fmt, this.in);
    const res = await this.opts.waitInput();
    for (const [ind, on] of Object.entries(res.indicators)) this.in[String(ind).padStart(2, '0')] = on;
    if (res.returnsData) {
      for (const [name, text] of Object.entries(res.values)) this.set(name, this.fromScreen(name, text));
    }
    if (res.csr && res.csr.names) {
      const [rcdVar, fldVar] = res.csr.names;
      if (rcdVar) this.set(rcdVar, res.csr.rcd);
      if (fldVar) this.set(fldVar, res.csr.fld);
    }
  }

  fromScreen(name, text) {
    const d = this.defs[name];
    if (isNum(d)) return D.dec(String(text).replace(/[^0-9-]/g, '') || '0');
    return String(text);
  }

  /** CHAIN to a subfile record by its relative record number. */
  dspChain(key, sfl) {
    const file = this.dspFile();
    const st = this.fileStateOf(file.name);
    const rrn = D.toNumber(Array.isArray(key) ? key[0] : key);
    const r = this.display.sflChain(sfl, rrn);
    st.found = !!r;
    if (!r) return;
    for (const [n, val] of Object.entries(r.vals)) {
      if (!this.defs[n]) continue;
      this.set(n, isNum(this.defs[n]) && typeof val === 'string' ? this.fromScreen(n, val) : val);
    }
  }

  /** UPDATE of the subfile record last read (READC or CHAIN). */
  dspUpdate(sfl) {
    this.display.sflUpdate(sfl, this.valsFn(), this.in);
  }

  dspReadc(sfl) {
    const file = this.dspFile();
    const st = this.fileStateOf(file.name);
    const r = this.display.readc(sfl);
    if (r && r.inactive) {
      const e = new RpgError(`Session or device error occurred in file ${file.name}.`, 1255);
      e.file = file.name;
      throw e;
    }
    if (!r) { st.eof = true; return; }
    st.eof = false;
    for (const [n, val] of Object.entries(r.vals)) {
      if (!this.defs[n]) continue;
      this.set(n, isNum(this.defs[n]) && typeof val === 'string' ? this.fromScreen(n, val) : val);
    }
    if (file.sfile[sfl]) this.set(file.sfile[sfl], r.rrn);
  }

  // ------------------------------------------------------- system APIs
  callApi(pgm, parms) {
    const g = (i) => this.get(parms[i]);
    if (pgm === 'QMHSNDPM') {
      const id = String(g(0)).trim();
      const msgf = String(g(1)).slice(0, 10).trim();
      const len = D.toNumber(g(3));
      const data = String(g(2)).slice(0, len);
      const key = this.display.sendMsg(id, msgf, data);
      this.set(parms[7], key);
      return;
    }
    if (pgm === 'QMHRMVPM') {
      this.display.removeAllMsgs();
      return;
    }
    if (pgm === 'QCMDEXC') {
      const cmd = String(g(0)).slice(0, D.toNumber(g(1))).trim().toUpperCase();
      if (/^STRCMTCTL\b/.test(cmd)) {
        if (this.cmtctl) throw new RpgError('Commitment definition already exists (CPF8351).', 202);
        this.cmtctl = true;
        return;
      }
      throw new RpgError(`Command not supported by the Node.js edition: ${cmd} (CPF0006).`, 202);
    }
    throw new RpgError(`Program ${pgm} not found (CPF0001).`, 211);
  }
}

function validIso0(s) {
  if (!/^\d{8}$/.test(s)) return false;
  const y = Number(s.slice(0, 4));
  const m = Number(s.slice(4, 6));
  const d = Number(s.slice(6, 8));
  if (y < 1 || m < 1 || m > 12 || d < 1) return false;
  const dim = [31, (y % 4 === 0 && (y % 100 !== 0 || y % 400 === 0)) ? 29 : 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31][m - 1];
  return d <= dim;
}

module.exports = { Runtime, RpgError, Fig, fig, zonedEncode, zonedDecode, validIso0, isNum };
