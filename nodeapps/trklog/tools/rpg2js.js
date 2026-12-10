#!/usr/bin/env node
'use strict';
/*
 * rpg2js - converts a fixed-form RPG IV program (the subset the trklog
 * programs TLLOADR and TLDEPTR use) statement by statement into a
 * JavaScript module for lib/rpg.js.
 *
 *   node tools/rpg2js.js [--subroutines] <source.rpgle> <out.js>
 *
 * --subroutines also exposes the subroutines as main.subroutines, so unit
 * tests can run one of them on a Runtime (test/tldeptr-calc.test.js).
 *
 * The output keeps the program's structure: one async function per BEGSR
 * with the same name, the same statements in the same order, the same
 * field names and indicators, and every RPG comment.  Each statement ends
 * with "// <source line>" so a line of JavaScript can be traced back to
 * the RPG.  The semantics of each operation code (MOVEL padding, Z-ADD
 * truncation, CAT blanks, EVAL overflow, native file I/O ...) live in
 * lib/rpg.js, not here: this tool only translates syntax.
 */
const fs = require('node:fs');
const path = require('node:path');

function col(line, a, b) { return line.slice(a - 1, b); }

// ---------------------------------------------------------------- F specs
function parseF(lines) {
  const files = {};
  let cur = null;
  for (const l of lines) {
    if (col(l, 7, 7) === '*') continue;
    const name = col(l, 7, 16).trim();
    const kw = col(l, 44, 80).trim();
    if (name) {
      cur = {
        name: name.toUpperCase(), type: col(l, 17, 17), desig: col(l, 18, 18).trim(), add: col(l, 20, 20) === 'A',
        ext: col(l, 22, 22) === 'E', keyed: col(l, 34, 34) === 'K', device: col(l, 36, 42).trim().toUpperCase(),
        rename: {}, sfile: {},
      };
      files[cur.name] = cur;
    }
    for (const m of kw.matchAll(/(RENAME|SFILE)\(\s*(\w+)\s*:\s*(\w+)\s*\)/gi)) {
      if (m[1].toUpperCase() === 'RENAME') cur.rename[m[2].toUpperCase()] = m[3].toUpperCase();
      else cur.sfile[m[2].toUpperCase()] = m[3].toUpperCase();
    }
    // keys only written when used, so a program without them converts as before
    const pm = /\bPREFIX\(\s*(\w+)\s*\)/i.exec(kw);
    if (pm) cur.prefix = pm[1].toUpperCase();
    if (/\bUSROPN\b/i.test(kw)) cur.usropn = true;
    const cm = /\bCOMMIT(?:\(\s*(\w+)\s*\))?/i.exec(kw);
    if (cm) cur.commit = cm[1] ? cm[1].toUpperCase() : true;
  }
  return files;
}

// ---------------------------------------------------------------- D specs
function parseD(lines) {
  const defs = {};      // standalone fields and DS subfields
  const dss = {};       // data structures
  const consts = {};
  let ds = null;
  for (const l of lines) {
    if (col(l, 7, 7) === '*') continue;
    const name = col(l, 7, 21).trim().toUpperCase();
    const dsType = col(l, 23, 23).trim();
    const decl = col(l, 24, 25).trim().toUpperCase();
    const from = col(l, 26, 32).trim();
    const to = col(l, 33, 39).trim();
    const type = col(l, 40, 40).trim().toUpperCase();
    const dec = col(l, 41, 42).trim();
    const kw = col(l, 44, 80).trim();
    const kws = {};
    for (const m of kw.matchAll(/(\w+)(?:\(((?:'(?:[^']|'')*'|[^)])*)\))?/g)) kws[m[1].toUpperCase()] = m[2] === undefined ? true : m[2];
    if (decl === 'C') {
      const c = String(kws.CONST);
      consts[name] = c.startsWith("'") ? { s: c.slice(1, -1).replace(/''/g, "'") } : { n: c };
      ds = null;
      continue;
    }
    if (decl === 'DS') {
      ds = { name, sds: dsType === 'S', subs: [], len: 0, inz: kws.INZ !== undefined };
      dss[name] = ds;
      continue;
    }
    const def = { name };
    if (decl === 'S') {
      ds = null;
      def.t = type || (dec ? 'P' : 'A');
      def.len = Number(to);
      def.dec = dec ? Number(dec) : 0;
    } else {
      // a subfield of the current data structure
      if (!ds) throw new Error('subfield outside a DS: ' + l);
      def.ds = ds.name;
      def.t = type || (dec ? 'S' : 'A');
      def.dec = dec ? Number(dec) : 0;
      if (from) {
        def.from = Number(from);
        def.bytes = Number(to) - Number(from) + 1;
        def.len = def.t === 'P' ? def.bytes * 2 - 1 : def.t === 'I' ? (def.bytes === 4 ? 10 : 5) : def.bytes;
      } else {
        def.len = Number(to);
        def.bytes = def.t === 'P' ? Math.floor(def.len / 2) + 1 : def.t === 'I' ? (def.len === 10 ? 4 : 2) : def.t === 'D' ? 10 : def.len;
        if (kws.OVERLAY) {
          const [ov, pos] = String(kws.OVERLAY).split(':').map((x) => x.trim().toUpperCase());
          def.from = defs[ov].from + (pos ? Number(pos) - 1 : 0);
        } else {
          def.from = ds.len + 1;
        }
      }
      ds.subs.push(name);
      const end = def.from - 1 + def.bytes * (kws.DIM ? Number(kws.DIM) : 1);
      ds.len = Math.max(ds.len, end);
    }
    if (kws.DIM) def.dim = Number(kws.DIM);
    if (kws.CTDATA) def.ctdata = true;
    if (kws.ALT) def.alt = String(kws.ALT).trim().toUpperCase();
    if (kws.INZ !== undefined && kws.INZ !== true) {
      const z = String(kws.INZ);
      if (z.startsWith("'")) def.inz = z.slice(1, -1).replace(/''/g, "'");
      else if (/^D'/i.test(z)) def.inz = z.slice(2, -1);
      else def.inz = z;
    }
    if (kws.DATFMT) def.datfmt = String(kws.DATFMT).toUpperCase();
    defs[name] = def;
  }
  return { defs, dss, consts };
}

// ------------------------------------------------------- expression parser
function tokenize(s) {
  const toks = [];
  let i = 0;
  const operandBefore = () => {
    const t = toks[toks.length - 1];
    return t && (t.k === 'name' || t.k === 'num' || t.k === 'str' || t.k === ')' || t.k === 'fig' || t.k === 'ind' || t.k === 'bif0');
  };
  while (i < s.length) {
    const c = s[i];
    if (c === ' ') { i++; continue; }
    if (c === "'") {
      let v = ''; let k = i + 1;
      for (; k < s.length; k++) { if (s[k] === "'") { if (s[k + 1] === "'") { v += "'"; k++; continue; } break; } v += s[k]; }
      toks.push({ k: 'str', v }); i = k + 1; continue;
    }
    if (/[0-9]/.test(c) || (c === '.' && /[0-9]/.test(s[i + 1] || ''))) {
      let k = i; while (k < s.length && /[0-9.]/.test(s[k])) k++;
      toks.push({ k: 'num', v: s.slice(i, k) }); i = k; continue;
    }
    if (c === '*' && /[A-Za-z]/.test(s[i + 1] || '') && !operandBefore()) {
      let k = i + 1; while (k < s.length && /[A-Za-z0-9]/.test(s[k])) k++;
      const w = s.slice(i, k).toUpperCase();
      if (/^\*IN(\d\d|LR)$/.test(w)) toks.push({ k: 'ind', v: w.slice(3) });
      else toks.push({ k: 'fig', v: w });
      i = k; continue;
    }
    if (c === '%') {
      let k = i + 1; while (k < s.length && /[A-Za-z]/.test(s[k])) k++;
      toks.push({ k: 'bif', v: s.slice(i, k).toUpperCase() }); i = k; continue;
    }
    if (/[A-Za-z_#@$]/.test(c)) {
      let k = i; while (k < s.length && /[A-Za-z0-9_#@$]/.test(s[k])) k++;
      const w = s.slice(i, k).toUpperCase();
      if (w === 'AND' || w === 'OR' || w === 'NOT') toks.push({ k: w });
      else toks.push({ k: 'name', v: w });
      i = k; continue;
    }
    const two = s.slice(i, i + 2);
    if (two === '<>' || two === '<=' || two === '>=') { toks.push({ k: two }); i += 2; continue; }
    if ('=<>+-*/():'.includes(c)) { toks.push({ k: c }); i++; continue; }
    throw new Error('cannot tokenize: ' + s.slice(i));
  }
  return toks;
}

class Expr {
  constructor(ctx, text) { this.ctx = ctx; this.t = tokenize(text); this.i = 0; this.text = text; }
  peek(k) { const t = this.t[this.i]; return t && (k === undefined || t.k === k) ? t : null; }
  take(k) { const t = this.t[this.i]; if (!t || (k && t.k !== k)) throw new Error(`expected ${k} in: ${this.text}`); this.i++; return t; }
  done() { return this.i >= this.t.length; }
  parse() { const e = this.or(); if (!this.done()) throw new Error('trailing tokens in: ' + this.text); return e; }
  or() { let a = this.and(); while (this.peek('OR')) { this.take(); a = `${a} || ${this.and()}`; } return a; }
  and() { let a = this.not(); while (this.peek('AND')) { this.take(); a = `${a} && ${this.not()}`; } return a; }
  not() { if (this.peek('NOT')) { this.take(); return `!${this.not()}`; } return this.cmp(); }
  cmp() {
    const a = this.add();
    const ops = { '=': 'eq', '<>': 'ne', '<': 'lt', '>': 'gt', '<=': 'le', '>=': 'ge' };
    const t = this.peek();
    if (t && ops[t.k]) { this.take(); return `$.${ops[t.k]}(${a}, ${this.add()})`; }
    return a;
  }
  add() {
    let a = this.mul();
    for (;;) {
      if (this.peek('+')) { this.take(); a = `$.add(${a}, ${this.mul()})`; } else if (this.peek('-')) { this.take(); a = `$.sub(${a}, ${this.mul()})`; } else return a;
    }
  }
  mul() {
    let a = this.unary();
    for (;;) {
      if (this.peek('*')) { this.take(); a = `$.mul(${a}, ${this.unary()})`; } else if (this.peek('/')) { this.take(); a = `$.div(${a}, ${this.unary()})`; } else return a;
    }
  }
  unary() { if (this.peek('-')) { this.take(); return `$.neg(${this.unary()})`; } return this.primary(); }
  primary() {
    const t = this.take();
    if (t.k === '(') { const e = this.or(); this.take(')'); return `(${e})`; }
    if (t.k === 'num') return /\./.test(t.v) ? `$.n('${t.v}')` : t.v;
    if (t.k === 'str') return JSON.stringify(t.v);
    if (t.k === 'fig') return `$.fig('${t.v}')`;
    if (t.k === 'ind') return `$.in['${t.v}']`;
    if (t.k === 'bif') return this.bif(t.v);
    if (t.k === 'name') return this.ctx.ref(t.v, this);
    throw new Error('unexpected token ' + t.k + ' in: ' + this.text);
  }
  args() {
    const out = [];
    if (!this.peek('(')) return out;
    this.take('(');
    if (this.peek(')')) { this.take(); return out; }
    for (;;) {
      out.push(this.or());
      if (this.peek(':')) { this.take(); continue; }
      this.take(')');
      return out;
    }
  }
  rawArgs() {
    // file names for %FOUND/%EOF/%EQUAL
    if (!this.peek('(')) return [];
    this.take('(');
    const n = this.take('name').v;
    this.take(')');
    return [n];
  }
  bif(b) {
    if (b === '%FOUND' || b === '%EOF' || b === '%EQUAL') { const a = this.rawArgs(); return `$.${b.slice(1).toLowerCase()}(${a.length ? `'${a[0]}'` : ''})`; }
    if (b === '%ERROR') { if (this.peek('(')) { this.take('('); this.take(')'); } return '$.error()'; }
    if (b === '%EDITW') {
      this.take('(');
      const save = this.i;
      const nameTok = this.peek('name');
      const val = this.or();
      const single = nameTok && this.i === save + 1;
      this.take(':');
      const w = this.take('str').v;
      this.take(')');
      if (!single) throw new Error('%EDITW of an expression is not supported');
      return `$.editw('${nameTok.v}', ${JSON.stringify(w)})`;
    }
    if (b === '%TRIML') { const a = this.args(); return `$.triml(${a[0]})`; }
    if (b === '%TRIMR') { const a = this.args(); return `$.trimr(${a[0]})`; }
    if (b === '%TRIM') { const a = this.args(); return `$.trim(${a[0]})`; }
    if (b === '%CHAR') { const a = this.args(); return `$.char(${a[0]})`; }
    if (b === '%OPEN') { const a = this.rawArgs(); return `$.isOpen('${a[0]}')`; }
    throw new Error('unsupported built-in ' + b);
  }
}

// ---------------------------------------------------------------- C specs
function convert(src, opts) {
  const lines = src.split(/\r?\n/);
  const fLines = [];
  const dLines = [];
  const cLines = [];
  const ctdata = {};
  let inCt = null;
  lines.forEach((l, n) => {
    if (inCt !== null || l.startsWith('**')) {
      if (l.startsWith('**')) { const m = /^\*\*\s*CTDATA\s+(\w+)/i.exec(l); inCt = m ? m[1].toUpperCase() : '?'; ctdata[inCt] = []; return; }
      ctdata[inCt].push(l);
      return;
    }
    const spec = col(l, 6, 6).toUpperCase();
    if (spec === 'F') fLines.push(l);
    else if (spec === 'D') dLines.push(l);
    else if (spec === 'C') cLines.push({ l, n: n + 1 });
  });
  const files = parseF(fLines);
  const { defs, dss, consts } = parseD(dLines);

  // record formats -> file, from the DDS of each externally described file
  const formats = {};
  for (const f of Object.values(files)) {
    if (!f.ext) continue;
    const fmt = opts.formatOf(f);
    for (const name of fmt) {
      const as = f.rename[name] || name;
      formats[as] = { file: f.name, format: name };
    }
  }

  const klists = {};
  const out = [];
  let indent = 1;
  const emit = (s) => out.push('  '.repeat(indent) + s);
  const selects = [];   // stack of 'first WHEN seen' flags
  const fors = [];      // FOR index names
  const ctx = {
    ref(name, ex) {
      if (consts[name]) return `C.${name}`;
      if (ex.peek('(')) {
        ex.take('(');
        const idx = ex.or();
        ex.take(')');
        return `v.${name}(${idx})`;
      }
      return `v.${name}`;
    },
  };
  const expr = (s) => new Expr(ctx, s).parse();
  /** factor/result operand: field, array element, literal, figurative, indicator. */
  const operand = (s) => {
    s = s.trim();
    if (!s) return 'undefined';
    if (klists[s.toUpperCase()]) return `[${klists[s.toUpperCase()].map((k) => `v.${k}`).join(', ')}]`;
    return expr(s);
  };
  /** target of an operation: 'NAME' or ['NAME', index] or {ind:'03'} */
  const target = (s) => {
    s = s.trim().toUpperCase();
    let m = /^\*IN(\d\d|LR)$/.exec(s);
    if (m) return `{ ind: '${m[1]}' }`;
    m = /^(\w+)\((.+)\)$/.exec(s);
    if (m) return `['${m[1]}', ${expr(m[2])}]`;
    return `'${s}'`;
  };
  /** Resulting indicators as an argument: '' when there are none. */
  const indArg = (st) => {
    const o = Object.entries(st.inds || {}).filter(([, x]) => x);
    return o.length ? `, { ${o.map(([k, x]) => `${k}: '${x.toUpperCase()}'`).join(', ')} }` : '';
  };
  const keyOf = (s) => {
    s = s.trim();
    if (klists[s.toUpperCase()]) return `[${klists[s.toUpperCase()].map((k) => `v.${k}`).join(', ')}]`;
    return `[${operand(s)}]`;
  };

  // first pass: KLISTs
  for (let i = 0; i < cLines.length; i++) {
    const l = cLines[i].l;
    if (col(l, 7, 7) === '*') continue;
    const op = col(l, 26, 35).trim().toUpperCase();
    if (op === 'KLIST') {
      const name = col(l, 12, 25).trim().toUpperCase();
      klists[name] = [];
      for (let j = i + 1; j < cLines.length && col(cLines[j].l, 26, 35).trim().toUpperCase() === 'KFLD'; j++) {
        klists[name].push(col(cLines[j].l, 50, 63).trim().toUpperCase());
      }
    }
  }

  // statements with continuation lines joined (extended factor 2)
  const stmts = [];
  for (let i = 0; i < cLines.length; i++) {
    const { l, n } = cLines[i];
    if (col(l, 7, 7) === '*') { stmts.push({ comment: col(l, 8, 80).replace(/ +$/, ''), n }); continue; }
    const op = col(l, 26, 35).trim();
    if (!op) {
      // continuation of the previous statement's extended factor 2
      const prev = [...stmts].reverse().find((s) => !s.comment);
      prev.x2 += ' ' + col(l, 36, 80).trim();
      continue;
    }
    stmts.push({
      n, f1: col(l, 12, 25).trim(), op: op.toUpperCase(), f2: col(l, 36, 49).trim(), res: col(l, 50, 63).trim(),
      x2: col(l, 36, 80).trim(),
      // resulting indicators (fixed-form operations only): HI, LO, EQ
      inds: { hi: col(l, 71, 72).trim(), lo: col(l, 73, 74).trim(), eq: col(l, 75, 76).trim() },
    });
  }

  let inSub = false;
  const mainBody = [];
  const subs = [];
  let curBody = mainBody;
  const pushLine = (s) => curBody.push(s);
  // emit helpers use `indent` and write to curBody
  const E = (s, n) => pushLine('  '.repeat(indent) + s + (n ? `  // ${n}` : ''));

  for (const s of stmts) {
    if (s.comment !== undefined) {
      const c = s.comment.trim();
      if (/^[=-]+$/.test(c)) { E('// ' + '-'.repeat(60)); continue; }
      E('// ' + s.comment.replace(/^ /, ''));
      continue;
    }
    const m = /^([A-Z-]+)(?:\((\w+)\))?$/.exec(s.op);
    if (!m) throw new Error(`line ${s.n}: bad opcode ${s.op}`);
    const op = m[1];
    const ext = (m[2] || '').toUpperCase();
    const n = s.n;
    switch (op) {
      case 'KLIST': case 'KFLD':
        E(`// ${op} ${s.f1 || s.res}`, n);
        break;
      case 'BEGSR': {
        // the comment block just above BEGSR belongs to the subroutine
        const lead = [];
        while (curBody.length && /^\s*\/\/(?!.*  \/\/ \d+$)/.test(curBody[curBody.length - 1])) lead.unshift(curBody.pop().trim());
        if (curBody !== mainBody) mainBody.push(...curBody);
        inSub = true;
        curBody = [];
        subs.push({ name: s.f1.toUpperCase(), body: curBody });
        for (const c of lead) curBody.push('  ' + c);
        indent = 1;
        E(`async function ${s.f1.toUpperCase()}() {`, n);
        indent++;
        break;
      }
      case 'ENDSR':
        indent--;
        E('}', n);
        break;
      case 'EXSR': E(`await ${s.f2.toUpperCase()}();`, n); break;
      case 'LEAVESR': E('return;', n); break;
      case 'RETURN': E('return;', n); break;
      case 'LEAVE': E('break;', n); break;
      case 'ITER': E('continue;', n); break;
      case 'IF': E(`if (${expr(s.x2)}) {`, n); indent++; break;
      case 'ELSEIF': indent--; E(`} else if (${expr(s.x2)}) {`, n); indent++; break;
      case 'ELSE': indent--; E('} else {', n); indent++; break;
      case 'ENDIF': case 'ENDDO': case 'ENDFOR': indent--; E('}', n); break;
      case 'DOW': E(`while (${expr(s.x2)}) {`, n); indent++; break;
      case 'FOR': {
        const fm = /^(\w+)\s*=\s*(.+?)\s+TO\s+(.+)$/i.exec(s.x2);
        if (!fm) throw new Error(`line ${n}: FOR form not supported: ${s.x2}`);
        const iv = fm[1].toUpperCase();
        E(`for ($.eval('${iv}', ${expr(fm[2])}); $.le(v.${iv}, ${expr(fm[3])}); $.eval('${iv}', $.add(v.${iv}, 1))) {`, n);
        indent++;
        break;
      }
      case 'SELECT': selects.push(false); E('// SELECT', n); break;
      case 'WHEN': {
        const first = !selects[selects.length - 1];
        if (first) { selects[selects.length - 1] = true; E(`if (${expr(s.x2)}) {`, n); indent++; } else { indent--; E(`} else if (${expr(s.x2)}) {`, n); indent++; }
        break;
      }
      case 'OTHER': indent--; E('} else {', n); indent++; break;
      case 'ENDSL': selects.pop(); indent--; E('}', n); break;
      case 'MOVEL': E(`$.movel(${target(s.res)}, ${operand(s.f2)}, ${ext === 'P'});`, n); break;
      case 'MOVE':
        if (/^\*ISO/i.test(s.f1) && defs[s.res.toUpperCase()] && defs[s.res.toUpperCase()].t !== 'D') {
          // date -> number (YYYYMMDD)
          E(`$.moveFromDate(${target(s.res)}, ${operand(s.f2)}, '${s.f1.toUpperCase()}');`, n);
        } else if (/^\*ISO/i.test(s.f1)) E(`$.moveDate(${target(s.res)}, ${operand(s.f2)}, '${s.f1.toUpperCase()}');`, n);
        else E(`$.move(${target(s.res)}, ${operand(s.f2)}, ${ext === 'P'});`, n);
        break;
      case 'MOVEA': E(`$.movea(${target(s.res)}, '${s.f2.toUpperCase()}', ${ext === 'P'});`, n); break;
      case 'ADD': case 'SUB':
        E(`$.${op === 'ADD' ? 'addop' : 'subop'}(${target(s.res)}, ${s.f1 ? operand(s.f1) : 'null'}, ${operand(s.f2)}${ext === 'H' ? ', true' : ''});`, n);
        break;
      case 'LOOKUP': {
        const lm = /^(\w+)(?:\((\w+)\))?$/.exec(s.f2.trim().toUpperCase());
        E(`$.lookup(${operand(s.f1)}, '${lm[1]}', ${lm[2] ? `'${lm[2]}'` : 'null'}${indArg(s) || ', {}'});`, n);
        break;
      }
      case 'TESTN': E(`$.testn(${operand(s.res)}${indArg(s) || ', {}'});`, n); break;
      case 'Z-ADD': E(`$.zadd(${target(s.res)}, ${operand(s.f2)}${ext === 'H' ? ', true' : ''});`, n); break;
      case 'MULT': E(`$.mult(${target(s.res)}, ${operand(s.f1)}, ${operand(s.f2)}${ext === 'H' ? ', true' : ''});`, n); break;
      case 'DIV': E(`$.divop(${target(s.res)}, ${operand(s.f1)}, ${operand(s.f2)});`, n); break;
      case 'MVR': E(`$.mvr(${target(s.res)});`, n); break;
      case 'EVAL': {
        const em = /^(\*?\w+(?:\([^=]*\))?)\s*=\s*(.+)$/.exec(s.x2);
        if (!em) throw new Error(`line ${n}: EVAL form: ${s.x2}`);
        E(`$.eval(${target(em[1])}, ${expr(em[2])}${ext === 'H' ? ', true' : ''});`, n);
        break;
      }
      case 'CAT': {
        const [f2, blanks] = s.f2.split(':');
        E(`$.cat(${target(s.res)}, ${s.f1 ? operand(s.f1) : 'null'}, ${operand(f2)}, ${blanks === undefined ? 'null' : Number(blanks)}, ${ext === 'P'});`, n);
        break;
      }
      case 'XLATE': {
        const [a, b] = s.f1.split(':');
        E(`$.xlate(${target(s.res)}, ${operand(a)}, ${operand(b)}, ${operand(s.f2)});`, n);
        break;
      }
      case 'CHECKR': E(`$.checkr(${target(s.res)}, ${operand(s.f1)}, ${operand(s.f2)});`, n); break;
      case 'CHECK':
        if (s.f2.includes(':')) throw new Error(`line ${n}: CHECK with a start position`);
        E(`$.check(${s.res ? target(s.res) : 'null'}, ${operand(s.f1)}, ${operand(s.f2)}${indArg(s) || ', {}'});`, n);
        break;
      case 'TEST': E(`$.testDate(${operand(s.res)}, '${s.f1.toUpperCase()}'${indArg(s)});`, n); break;
      case 'ADDDUR': {
        const [dv, unit] = s.f2.split(':');
        E(`$.adddur(${target(s.res)}, ${operand(s.f1)}, ${operand(dv)}, '${unit.trim().toUpperCase()}');`, n);
        break;
      }
      case 'SUBDUR': {
        const [r, unit] = s.res.split(':');
        E(`$.subdur(${target(r)}, ${operand(s.f1)}, ${operand(s.f2)}, '${unit.toUpperCase()}');`, n);
        break;
      }
      case 'SORTA': E(`$.sorta('${s.f2.toUpperCase()}');`, n); break;
      case 'CLEAR': E(`$.clearFormat('${s.res.toUpperCase()}');`, n); break;
      case 'CHAIN': E(`await $.chain(${keyOf(s.f1)}, '${s.f2.toUpperCase()}', '${ext}');`, n); break;
      case 'SETLL': E(`await $.setll(${/^\*LOVAL$/i.test(s.f1) ? "$.fig('*LOVAL')" : keyOf(s.f1)}, '${s.f2.toUpperCase()}');`, n); break;
      case 'SETGT': E(`await $.setgt(${keyOf(s.f1)}, '${s.f2.toUpperCase()}');`, n); break;
      case 'OPEN': E(`await $.open('${s.f2.toUpperCase()}', '${ext}');`, n); break;
      case 'CLOSE': E(`await $.close('${s.f2.toUpperCase()}', '${ext}');`, n); break;
      case 'COMMIT': E(`await $.commit('${ext}');`, n); break;
      case 'ROLBK': E(`await $.rolbk('${ext}');`, n); break;
      case 'READE': E(`await $.reade(${keyOf(s.f1)}, '${s.f2.toUpperCase()}');`, n); break;
      case 'READ': E(`await $.read('${s.f2.toUpperCase()}');`, n); break;
      case 'READC': E(`$.readc('${s.f2.toUpperCase()}');`, n); break;
      case 'EXFMT': E(`await $.exfmt('${s.f2.toUpperCase()}');`, n); break;
      case 'WRITE': {
        const fmt = s.f2.toUpperCase();
        if (formats[fmt] && files[formats[fmt].file].device === 'WORKSTN') E(`$.write('${fmt}');`, n);
        else E(`await $.dbWrite('${fmt}', '${ext}');`, n);
        break;
      }
      case 'UPDATE': E(`await $.update('${s.f2.toUpperCase()}', '${ext}');`, n); break;
      case 'DELETE': E(`await $.delete('${s.f2.toUpperCase()}', '${ext}');`, n); break;
      case 'UNLOCK': E(`await $.unlock('${s.f2.toUpperCase()}'${ext ? `, '${ext}'` : ''});`, n); break;
      case 'CALL': {
        s.parms = [];
        E(`await $.call(${operand(s.f2)}, []${ext ? `, '${ext}'` : ''});`, n);
        break;
      }
      case 'PARM': {
        // appended to the CALL's parameter list
        const last = curBody[curBody.length - 1];
        const pm = s.res.toUpperCase();
        curBody[curBody.length - 1] = last.replace(/\[(.*?)\](, '[A-Z]+')?\);(  \/\/ \d+)?$/, (all, inner, e, cmt) => `[${inner ? inner + ', ' : ''}'${pm}']${e || ''});${cmt || ''}`);
        break;
      }
      default:
        throw new Error(`line ${n}: opcode not supported by rpg2js: ${s.op}`);
    }
    if (inSub && op === 'ENDSR') { curBody = []; inSub = false; indent = 1; }
  }

  // ---------------------------------------------------------- assemble
  const o = [];
  o.push("'use strict';");
  o.push('/*');
  o.push(` * ${opts.title}`);
  o.push(' *');
  o.push(` * GENERATED from ${opts.srcRel} by nodeapps/trklog/tools/rpg2js.js.`);
  o.push(' * Do not edit: change the RPG (or the converter) and regenerate with');
  o.push(' *   npm run convert');
  o.push(' * Every statement carries its RPG source line number.  Operation code');
  o.push(' * semantics are implemented in lib/rpg.js.');
  o.push(' */');
  o.push('');
  o.push('/** Files (F specs). */');
  o.push(`const FILES = ${JSON.stringify(files, null, 2)};`);
  o.push('');
  o.push('/** Fields and arrays (D specs); ds = data structure the subfield belongs to. */');
  o.push('const DEFS = {');
  for (const [k, d] of Object.entries(defs)) o.push(`  ${k}: ${JSON.stringify(d)},`);
  o.push('};');
  o.push('');
  o.push('/** Data structures (D specs). */');
  o.push('const DSS = {');
  for (const [k, d] of Object.entries(dss)) o.push(`  ${k}: ${JSON.stringify(d)},`);
  o.push('};');
  o.push('');
  o.push('/** Named constants. */');
  o.push('const CONSTS = {');
  for (const [k, c] of Object.entries(consts)) o.push(`  ${k}: ${c.s !== undefined ? JSON.stringify(c.s) : c.n},`);
  o.push('};');
  o.push('');
  o.push('/** Compile-time array data (**CTDATA). */');
  o.push(`const CTDATA = ${JSON.stringify(ctdata, null, 2)};`);
  o.push('');
  o.push('/** Key lists. */');
  o.push(`const KLISTS = ${JSON.stringify(klists)};`);
  o.push('');
  o.push('function program(rt) {');
  o.push('  const { v, $ } = rt;');
  o.push('  const C = CONSTS;');
  o.push('');
  for (const sb of subs) {
    for (const l of sb.body) o.push(l);
    o.push('');
  }
  o.push('  // Main line');
  o.push('  async function main() {');
  for (const l of mainBody) o.push('  ' + l);
  o.push('  }');
  o.push('');
  if (opts.subroutines) {
    // for unit tests of single subroutines (npm run convert passes --subroutines)
    o.push('  main.subroutines = {');
    for (const sb of subs) o.push(`    ${sb.name},`);
    o.push('  };');
  }
  o.push('  return main;');
  o.push('}');
  o.push('');
  o.push('module.exports = { FILES, DEFS, DSS, CONSTS, CTDATA, KLISTS, program };');
  return o.join('\n') + '\n';
}

if (require.main === module) {
  const argv = process.argv.slice(2);
  const subroutines = argv.includes('--subroutines');
  const [src, dst] = argv.filter((a) => a !== '--subroutines');
  if (!src || !dst) { console.error('usage: rpg2js [--subroutines] <source.rpgle> <out.js>'); process.exit(2); }
  const repo = path.resolve(__dirname, '../../..');
  const lib = path.dirname(path.dirname(path.resolve(src)));
  const dds = require('../lib/dds');
  const formatOf = (f) => {
    const base = path.join(lib, 'qddssrc', f.name.toLowerCase());
    for (const ext of ['.dspf', '.pf', '.lf']) {
      if (fs.existsSync(base + ext)) {
        if (ext === '.dspf') return dds.loadDspf(base + ext).order;
        return [dds.loadDbf(base + ext).format];
      }
    }
    throw new Error('DDS not found for ' + f.name);
  };
  const text = fs.readFileSync(src, 'utf8');
  const title = (/^\s*[Hh]?\*\s*(\w+ - .+)$/m.exec(text) || [, path.basename(src)])[1].trim();
  const js = convert(text, { formatOf, srcRel: path.relative(repo, path.resolve(src)), title, subroutines });
  fs.writeFileSync(dst, js);
  console.log(`${dst}: ${js.split('\n').length} lines`);
}

module.exports = { convert, tokenize, Expr, parseD, parseF };
