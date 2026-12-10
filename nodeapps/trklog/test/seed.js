'use strict';
// seed.js - the trklog pristine seed for the unit tests, read straight
// from trklog/sql/trklog-seed.sql (the script load-trklog.sh runs), so the
// tests never carry a second copy of the data.  Tables are keyed by the
// live file name (TLTRIPZ -> TLTRIP) and every value is converted to the
// storage form of its DDS field (character padded; numbers BigInt without
// decimals, lib/decimal Dec with them).

const fs = require('fs');
const path = require('path');
const D = require('../lib/decimal');
const { loadDbf } = require('../lib/dds');

const REPO = path.resolve(__dirname, '../../..');
const SQL = path.join(REPO, 'trklog/sql/trklog-seed.sql');

// split "(a, 'b''c', 1.5), (...)" into rows of raw tokens
function parseValues(text) {
  const rows = [];
  let i = 0;
  const n = text.length;
  while (i < n) {
    while (i < n && text[i] !== '(') i++;
    if (i >= n) break;
    i++;
    const row = [];
    for (;;) {
      while (text[i] === ' ' || text[i] === '\n' || text[i] === '\r') i++;
      if (text[i] === "'") {
        let s = '';
        i++;
        for (;;) {
          if (text[i] === "'" && text[i + 1] === "'") { s += "'"; i += 2; }
          else if (text[i] === "'") { i++; break; }
          else s += text[i++];
        }
        row.push({ str: s });
      } else {
        let t = '';
        while (text[i] !== ',' && text[i] !== ')') t += text[i++];
        t = t.trim();
        row.push(t.toUpperCase() === 'NULL' ? { nul: true } : { num: t });
      }
      while (text[i] === ' ') i++;
      if (text[i] === ',') { i++; continue; }
      if (text[i] === ')') { i++; break; }
      throw new Error(`seed parse error near ${text.slice(i, i + 40)}`);
    }
    rows.push(row);
  }
  return rows;
}

function ddsOf(table) {
  const f = loadDbf(path.join(REPO, 'trklog/qddssrc', table.toLowerCase() + '.pf'));
  return { format: f.format, fields: f.fields };
}

/** A number of a DDS field: BigInt without decimals, Dec with them; RNX0103 when it does not fit. */
function num(text, def) {
  const v = D.fit(D.dec(String(text)), def.len, def.dec, 'eval');
  return def.dec ? D.rescale(v, def.dec) : v.m;
}

function convert(def, v) {
  if (def.type === 'A') {
    if (!v.str && v.str !== '') throw new Error(`character value expected for ${def.name}`);
    return v.str.padEnd(def.len, ' ').slice(0, def.len);
  }
  if (v.num === undefined) throw new Error(`numeric value expected for ${def.name}`);
  return num(v.num, def);
}

let cache = null;
// { TLTRIP: { format, fields: [def...], rows: [{TPTRIP: 1000056n, ...}] }, ... }
function loadSeed() {
  if (cache) return cache;
  const sql = fs.readFileSync(SQL, 'utf8');
  const out = {};
  const re = /INSERT INTO @@LIB@@\.(\w+) \(([^)]*)\) VALUES\s*([\s\S]*?);\s*(?=\n(?:INSERT|CALL|--)|\s*$)/g;
  let m;
  while ((m = re.exec(sql))) {
    const table = m[1].replace(/Z$/, '');
    const cols = m[2].split(',').map((c) => c.trim());
    if (!out[table]) out[table] = { ...ddsOf(table), rows: [] };
    const t = out[table];
    for (const raw of parseValues(m[3])) {
      if (raw.length !== cols.length) throw new Error(`${table}: ${raw.length} values for ${cols.length} columns`);
      const row = {};
      for (const f of t.fields) row[f.name] = f.type === 'A' ? ' '.repeat(f.len) : num(0, f);
      cols.forEach((c, k) => {
        const def = t.fields.find((f) => f.name === c);
        if (!def) throw new Error(`${table}.${c} not in DDS`);
        row[c] = convert(def, raw[k]);
      });
      t.rows.push(row);
    }
  }
  cache = out;
  return out;
}

module.exports = { loadSeed, parseValues };
