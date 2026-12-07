'use strict';
/*
 * DDS source parser (fixed format) for display files, physical files and
 * logical files.  Nothing about TLLOADD is hard-coded: record formats,
 * fields, constants, positions, indicators and keywords all come from the
 * source member, exactly as CRTDSPF / CRTPF / CRTLF read it.
 *
 *   col 6      A
 *   col 7      '*' comment, or A/O for AND/OR conditioning lines
 *   col 8-16   up to three conditioning indicators  (N + 2 digits each)
 *   col 17     name type: R record, K key, S/O select-omit, blank field
 *   col 19-28  name
 *   col 30-34  length,  col 35 data type,  col 36-37 decimals
 *   col 38     usage (B O I H M P)
 *   col 39-41  line,  col 42-44 position
 *   col 45-80  keywords / constant
 */
const fs = require('node:fs');

function col(line, from, to) { return line.slice(from - 1, to); }

/** Join the keyword area of a statement with its '-' / '+' continuations. */
function readStatements(text) {
  const lines = text.split(/\r?\n/);
  const out = [];
  let cur = null;
  let cont = null; // '-' or '+' pending
  for (const raw of lines) {
    const line = raw.padEnd(80, ' ');
    if (col(line, 6, 6) !== 'A' && col(line, 6, 6) !== ' ' && col(line, 6, 6) !== 'a') continue;
    if (col(line, 7, 7) === '*') continue;
    if (line.trim() === '' || line.slice(5).trim() === '') continue;
    let kw = col(line, 45, 80);
    if (cont) {
      // a continued keyword: the next line's keyword area carries on
      const piece = cont === '+' ? kw.replace(/^ +/, '') : kw;
      cur.kw += piece;
      cont = null;
    } else {
      cur = {
        andOr: col(line, 7, 7).trim(),
        ind: col(line, 8, 16),
        nameType: col(line, 17, 17).trim(),
        name: col(line, 19, 28).trim(),
        ref: col(line, 29, 29).trim(),
        len: col(line, 30, 34).trim(),
        type: col(line, 35, 35).trim(),
        dec: col(line, 36, 37).trim(),
        usage: col(line, 38, 38).trim(),
        row: col(line, 39, 41).trim(),
        col: col(line, 42, 44).trim(),
        kw,
      };
      out.push(cur);
    }
    // trailing continuation character (ignoring trailing blanks)
    const t = cur.kw.replace(/ +$/, '');
    if (/[-+]$/.test(t)) {
      cont = t[t.length - 1];
      cur.kw = t.slice(0, -1);
    } else {
      cur.kw = cur.kw.replace(/ +$/, '');
    }
  }
  return out;
}

/** Indicators of one statement: [{n:31, not:false}, ...] */
function parseInd(s) {
  const out = [];
  for (let i = 0; i < 9; i += 3) {
    const t = s.slice(i, i + 3);
    const num = t.slice(1).trim();
    if (!num) continue;
    out.push({ n: Number(num), not: t[0] === 'N' });
  }
  return out;
}

/** Split a keyword area into keywords: NAME, NAME(args), or a quoted constant. */
function parseKeywords(text) {
  const out = [];
  let i = 0;
  while (i < text.length) {
    if (text[i] === ' ') { i++; continue; }
    if (text[i] === "'") {
      const { value, end } = readQuoted(text, i);
      out.push({ kw: "'", value });
      i = end;
      continue;
    }
    let j = i;
    while (j < text.length && /[A-Za-z0-9*]/.test(text[j])) j++;
    const kw = text.slice(i, j).toUpperCase();
    let args = null;
    if (text[j] === '(') {
      let depth = 0; let k = j; let inq = false;
      for (; k < text.length; k++) {
        const c = text[k];
        if (c === "'") { if (inq && text[k + 1] === "'") { k++; continue; } inq = !inq; }
        if (inq) continue;
        if (c === '(') depth++;
        if (c === ')') { depth--; if (depth === 0) break; }
      }
      args = text.slice(j + 1, k);
      j = k + 1;
    }
    if (j === i) { i++; continue; }
    out.push({ kw, args, params: args === null ? [] : splitArgs(args) });
    i = j;
  }
  return out;
}

function readQuoted(text, i) {
  let v = '';
  let k = i + 1;
  for (; k < text.length; k++) {
    if (text[k] === "'") {
      if (text[k + 1] === "'") { v += "'"; k++; continue; }
      break;
    }
    v += text[k];
  }
  return { value: v, end: k + 1 };
}

/** Arguments separated by blanks; quoted strings kept whole (unquoted). */
function splitArgs(a) {
  const out = [];
  let i = 0;
  while (i < a.length) {
    if (a[i] === ' ') { i++; continue; }
    if (a[i] === "'") { const q = readQuoted(a, i); out.push({ q: q.value }); i = q.end; continue; }
    let j = i;
    while (j < a.length && a[j] !== ' ') j++;
    out.push(a.slice(i, j));
    i = j;
  }
  return out;
}

/**
 * Display file: { fileKw: [...], records: { NAME: { name, kw:[{kw,params,ind}], fields:[...] } } }
 * A field: { name|null, constant|null, msgcon|null, len, type, dec, usage, row, col,
 *            ind:[...], kw:[{kw,params,ind}] }
 */
function parseDspf(text) {
  const st = readStatements(text);
  const file = { fileKw: [], records: {}, order: [] };
  let rec = null;
  let fld = null;
  for (const s of st) {
    const ind = parseInd(s.ind);
    if (s.nameType === 'R') {
      rec = { name: s.name.toUpperCase(), kw: [], fields: [] };
      file.records[rec.name] = rec;
      file.order.push(rec.name);
      fld = null;
      for (const k of parseKeywords(s.kw)) rec.kw.push({ ...k, ind });
      continue;
    }
    if (!rec) {
      for (const k of parseKeywords(s.kw)) file.fileKw.push({ ...k, ind });
      continue;
    }
    const kws = parseKeywords(s.kw);
    if (s.name) {
      fld = {
        name: s.name.toUpperCase(), constant: null, msgcon: null,
        len: s.len ? Number(s.len) : 0, type: s.type || (s.dec ? 'S' : 'A'), dec: s.dec ? Number(s.dec) : 0,
        usage: s.usage || 'B', row: s.row ? Number(s.row) : null, col: s.col ? Number(s.col) : null,
        ind, kw: [],
      };
      for (const k of kws) fld.kw.push({ ...k, ind: [] });
      rec.fields.push(fld);
      continue;
    }
    if (s.row && s.col) {
      // a constant: quoted text or MSGCON
      fld = { name: null, constant: null, msgcon: null, len: 0, type: 'A', dec: 0, usage: 'C', row: Number(s.row), col: Number(s.col), ind, kw: [] };
      for (const k of kws) {
        if (k.kw === "'") { fld.constant = k.value; fld.len = k.value.length; }
        else if (k.kw === 'MSGCON') {
          fld.msgcon = { len: Number(k.params[0]), id: k.params[1], msgf: k.params[2] };
          fld.len = fld.msgcon.len;
        } else fld.kw.push({ ...k, ind: [] });
      }
      rec.fields.push(fld);
      continue;
    }
    // keyword continuation line for the current field (or the record)
    const target = fld ? fld.kw : rec.kw;
    for (const k of kws) target.push({ ...k, ind });
  }
  return file;
}

/** Physical / logical file: { format, pfile, unique, fields:[{name,len,type,dec}], keys:[names] } */
function parseDbf(text) {
  const st = readStatements(text);
  const f = { format: null, pfile: null, unique: false, fields: [], keys: [] };
  for (const s of st) {
    const kws = parseKeywords(s.kw);
    if (s.nameType === 'R') {
      f.format = s.name.toUpperCase();
      for (const k of kws) if (k.kw === 'PFILE') f.pfile = String(k.params[0]).toUpperCase();
      continue;
    }
    if (s.nameType === 'K') { f.keys.push(s.name.toUpperCase()); continue; }
    if (!f.format) { for (const k of kws) if (k.kw === 'UNIQUE') f.unique = true; continue; }
    if (s.name && !s.nameType) {
      f.fields.push({ name: s.name.toUpperCase(), len: Number(s.len), type: s.type || (s.dec ? 'P' : 'A'), dec: s.dec ? Number(s.dec) : 0 });
    }
  }
  return f;
}

function loadDspf(path) { return parseDspf(fs.readFileSync(path, 'utf8')); }
function loadDbf(path) { return parseDbf(fs.readFileSync(path, 'utf8')); }

module.exports = { parseDspf, parseDbf, loadDspf, loadDbf, parseKeywords, readStatements };
