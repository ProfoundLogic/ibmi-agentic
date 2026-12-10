'use strict';
/*
 * Message file source (the CL ADDMSGD commands codermake runs) parsed into
 * { MSGID: { text, sev, fmt:[{type,len}] } } and message text substitution
 * as QMHSNDPM does it: *CHAR n replacement data with trailing blanks
 * removed.
 */
const fs = require('node:fs');

function clString(s, i) {
  // s[i] === "'"; returns { value, end }
  let v = '';
  let k = i + 1;
  for (; k < s.length; k++) {
    if (s[k] === "'") { if (s[k + 1] === "'") { v += "'"; k++; continue; } break; }
    v += s[k];
  }
  return { value: v, end: k + 1 };
}

/** Value of keyword `kw(...)` in a CL command line (quoted strings unquoted). */
function param(line, kw) {
  const re = new RegExp('\\b' + kw + '\\(', 'i');
  const m = re.exec(line);
  if (!m) return null;
  let i = m.index + m[0].length;
  if (line[i] === "'") return clString(line, i).value;
  let depth = 1; let j = i;
  for (; j < line.length; j++) {
    if (line[j] === '(') depth++;
    if (line[j] === ')') { depth--; if (depth === 0) break; }
  }
  return line.slice(i, j);
}

function parseMsgf(text) {
  const out = {};
  for (const line of text.split(/\r?\n/)) {
    if (!/^\s*addmsgd\b/i.test(line)) continue;
    const id = String(param(line, 'msgid')).toUpperCase();
    const fmtText = param(line, 'fmt') || '';
    const fmt = [];
    const re = /\(\s*\*(\w+)\s+(\d+)\s*\)/g;
    let m;
    while ((m = re.exec(fmtText))) fmt.push({ type: m[1].toUpperCase(), len: Number(m[2]) });
    out[id] = { id, text: param(line, 'msg') || '', sev: Number(param(line, 'sev') || 0), fmt };
  }
  return out;
}

function loadMsgf(path) { return parseMsgf(fs.readFileSync(path, 'utf8')); }

/** First-level text with &1..&n replaced from the message data string. */
function format(msg, data) {
  if (!msg) return '';
  const vals = [];
  let pos = 0;
  for (const f of msg.fmt) {
    let v = (data || '').slice(pos, pos + f.len).padEnd(f.len, ' ');
    pos += f.len;
    if (f.type === 'CHAR') v = v.replace(/ +$/, '');
    vals.push(v);
  }
  return msg.text.replace(/&(\d+)/g, (all, n) => (Number(n) >= 1 && Number(n) <= vals.length ? vals[Number(n) - 1] : ''));
}

module.exports = { parseMsgf, loadMsgf, format };
