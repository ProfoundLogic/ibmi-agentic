'use strict';
/*
 * The IT/EN catalogue of the Departure Board (ui/web/i18n/tldeptr.json plus
 * the glossary) covers everything the board screens can show, and
 * translation never changes a value:
 *
 *   - every message of TLDEPTM has an English text with the same &n;
 *   - every constant and key text of the display file (TLDEPTD) translates;
 *   - every literal TLDEPTR moves into a displayed field, and the status and
 *     weekday names of its compile-time tables, translate;
 *   - every UI text of views/tldeptr.js (ctx.u('...')) has an English text;
 *   - composed texts (window titles) translate their literals and keep the
 *     data; message arguments that are screen texts translate, numbers are
 *     only re-punctuated; Italian is the screen text itself.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('fs');
const path = require('path');
const vm = require('vm');

const WEB = path.resolve(__dirname, '../web');
const TRK = path.resolve(__dirname, '../../../../trklog');
const cat = JSON.parse(fs.readFileSync(path.join(WEB, 'i18n/tldeptr.json'), 'utf8'));

function loadI18n(lang) {
  const store = {};
  const ctx = {
    window: {}, location: { search: '?lang=' + lang },
    localStorage: { getItem: (k) => store[k] || null, setItem: (k, v) => { store[k] = v; } },
    document: { documentElement: {}, querySelectorAll: () => [] },
    fetch: (url) => Promise.resolve({ ok: true, json: () => Promise.resolve(JSON.parse(fs.readFileSync(path.join(WEB, url), 'utf8'))) }),
    URLSearchParams, Intl, Promise, console,
  };
  vm.createContext(ctx);
  vm.runInContext(fs.readFileSync(path.join(WEB, 'i18n.js'), 'utf8'), ctx);
  return ctx.window.ArcoI18n.init('TLDEPTR').then(() => ctx.window.ArcoI18n);
}

/** Quoted texts of a DDS source: constants, CAnn/CFnn texts (continuations joined). */
function ddsTexts(file) {
  const lines = fs.readFileSync(file, 'utf8').split('\n').filter((l) => l[6] !== '*');
  const out = [];
  let cur = null;
  for (const l of lines) {
    let s = l.slice(44);
    if (cur !== null) {
      const end = s.indexOf("'");
      if (end < 0) { cur += s.replace(/-\s*$/, ''); continue; }
      out.push(cur + s.slice(0, end));
      cur = null;
      s = s.slice(end + 1);
    }
    const re = /'([^']*)('|-\s*$)/g;
    let m;
    while ((m = re.exec(s))) {
      if (m[2] === "'") out.push(m[1]);
      else { cur = m[1]; break; }
    }
  }
  return out.map((x) => x.trim()).filter(Boolean);
}

/** Display-file field names (TLDEPTD). */
function ddsFields(file) {
  const out = new Set();
  for (const l of fs.readFileSync(file, 'utf8').split('\n')) {
    const m = /^ {5}A.{12}([A-Z][A-Z0-9]+)\s/.exec(l);
    if (m) out.add(m[1]);
  }
  return out;
}

/**
 * Literals the RPG moves into displayed fields: every quoted text of an
 * EVAL whose target is a display-file field (continuation lines included),
 * plus the compile-time tables (status labels, weekday names).
 */
function rpgLiterals(file, fields) {
  const src = fs.readFileSync(file, 'utf8').split('\n');
  const out = new Set();
  let target = null;
  let ctdata = false;
  for (const l of src) {
    if (/^\*\*/.test(l)) { ctdata = true; continue; }
    if (ctdata) { const t = l.trim(); if (t && t !== '?') out.add(/^[CSDA][A-Z]/.test(t) ? t.slice(1) : t); continue; }
    if (l[6] === '*') continue;
    const op = l.slice(25, 35).trim();
    const f2 = l.slice(35);
    if (op.startsWith('EVAL')) {
      const m = /^\s*([A-Z][A-Z0-9]*)(\([^)]*\))?\s*=/.exec(f2);
      target = m && fields.has(m[1]) ? m[1] : null;
    } else if (op !== '') target = null;
    if (target) for (const q of f2.matchAll(/'([^']*)'/g)) if (q[1].trim()) out.add(q[1].trim());
  }
  return [...out];
}

// texts that read the same in both languages (codes, units, the program name, punctuation)
const SAME = new Set(['TLDEPTR', 'ADR', 'HACCP', 'ADR HACCP', 'Hub', 'Cut-off', 'km', 'kg', 'm3', 'min', 'Kg', 'Svc', 'S', ',', ':', '-', '(1)', '(2)', 'Min', 'No', 'pos.', 'Pal']);

function covered(I, t) {
  return SAME.has(t) || SAME.has(I.label(t)) || /^[\d .,]+$/.test(t) || I.t(t) !== t || t in cat.text || I.label(t) in cat.text;
}

test('every TLDEPTM message has an English text with the same substitution variables', () => {
  const src = fs.readFileSync(path.join(TRK, 'tldeptm.msgf'), 'utf8');
  const msgs = [...src.matchAll(/msgid\((tld\d{4})\)[^\n]*?msg\('((?:[^']|'')*)'\)/gi)].map((m) => ({ id: m[1].toUpperCase(), text: m[2].replace(/''/g, "'") }));
  assert.ok(msgs.length >= 50, `${msgs.length} messages`);
  const vars = (s) => (s.match(/&\d+/g) || []).sort().join(',');
  for (const m of msgs) {
    const en = cat.messages[m.id];
    assert.ok(en, `${m.id} has no English text`);
    assert.equal(vars(en), vars(m.text), `${m.id} substitution variables`);
  }
  assert.deepEqual(Object.keys(cat.messages).filter((id) => !msgs.find((m) => m.id === id)), [], 'catalogue messages that TLDEPTM does not have');
});

test('every constant and key text of TLDEPTD translates', async () => {
  const I = await loadI18n('en');
  const missing = [];
  for (const t of ddsTexts(path.join(TRK, 'qddssrc/tldeptd.dspf'))) {
    if (/^[ .0,]+$/.test(t)) continue;                             // edit words
    if (covered(I, t)) continue;
    // lines the views show in parts: keys, option legends, column headings
    for (const part of t.split(/\s{2,}/)) {
      const m = /^(?:F\d+|\d)=(.+)$/.exec(part);
      const text = m ? m[1] : part;
      if (covered(I, text)) continue;
      const words = text.split(' ').filter((w) => !covered(I, w));
      if (words.length) missing.push(`${text} (${t})`);
    }
  }
  assert.deepEqual(missing, []);
});

test('every literal TLDEPTR shows in a field translates', async () => {
  const I = await loadI18n('en');
  const lits = rpgLiterals(path.join(TRK, 'qrpglesrc/tldeptr.rpgle'), ddsFields(path.join(TRK, 'qddssrc/tldeptd.dspf')));
  assert.ok(lits.length >= 40, `${lits.length} literals`);
  for (const t of ['Confermato', 'Programmato', 'Partito', 'Arrivato', 'venerdì', 'Tutte le sedi', 'Entro il limite']) assert.ok(lits.includes(t), t);
  // built in work fields first (NFLG, BK1), then moved into the screen fields
  lits.push('INTERSECA', 'libero');
  const missing = lits.filter((t) => !covered(I, t));
  assert.deepEqual(missing, []);
});

test('every UI text of views/tldeptr.js has an English text', async () => {
  const I = await loadI18n('en');
  const src = fs.readFileSync(path.join(WEB, 'views/tldeptr.js'), 'utf8');
  const texts = new Set();
  for (const m of src.matchAll(/ctx\.u\((['"])((?:(?!\1).)+)\1(?:,\s*'([a-z]+)')?\)/g)) texts.add(m[2] + (m[3] ? '@' + m[3] : ''));
  for (const m of src.matchAll(/ctx\.t\('([^']+)'\)/g)) texts.add(m[1]);
  for (const m of src.matchAll(/label: '([^']+)'/g)) texts.add(m[1]);
  assert.ok(texts.size >= 60, `${texts.size} texts`);
  const missing = [...texts].filter((t) => {
    const [it, c] = t.split('@');
    if (SAME.has(it)) return false;
    return (c ? I.u(it, c) : I.u(it)) === it && I.t(it) === it;
  });
  assert.deepEqual(missing, []);
});

test('Italian is the screen text itself; English changes only what is shown', async () => {
  const it = await loadI18n('it');
  assert.equal(it.t('Quadro partenze linee'), 'Quadro partenze linee');
  assert.equal(it.t('Fine', 'more'), 'Fine');
  assert.equal(it.n('14.344'), '14.344');
  const en = await loadI18n('en');
  assert.equal(en.t('Quadro partenze linee'), 'Linehaul departure board');
  assert.equal(en.t('Fine', 'more'), 'Bottom');
  assert.equal(en.t('Sede origine  . . :'), 'Origin site');
  assert.equal(en.t('Partenza (HH:MM) . . . . .'), 'Departure (HH:MM)');
  assert.equal(en.t('1=Seleziona   F12=Annulla'), '1=Select   F12=Cancel');
  assert.equal(en.t('Programmato'), 'Scheduled');
  assert.equal(en.n('14.344'), '14,344');
  assert.equal(en.n(' 52,56'), '52.56');
});

test('messages: arguments that are screen texts translate, numbers are re-punctuated only', async () => {
  const I = await loadI18n('en');
  assert.equal(I.msg({ id: 'TLD0120', text: 'Ritardo: 1 sped. (prima 261200535 promessa 04/12/2026). F10=Conferma.', args: ['1', '261200535', '04/12/2026'] }),
    'Late: 1 shp. (first 261200535, promised 04/12/2026). F10=Confirm.');
  assert.equal(I.msg({ id: 'TLD0115', text: '', args: ['D0001', '1.093', '600'] }), 'Driver D0001: 1,093 min driving in the day, over the extended limit (600).');
  assert.equal(I.msg({ id: 'TLD0201', text: 'Opzione non valida: usare 1=Seleziona.', args: [] }), 'Option not valid: use 1=Select.');
  // the window message line is a screen text (the capture carries no id)
  assert.equal(I.t('Opzione non valida: usare 1=Seleziona.'), 'Option not valid: use 1=Select.');
});

test('composed window titles translate their literals and keep the data', async () => {
  // the view's parts(): literals of the RPG replaced inside the composed text
  const I = await loadI18n('en');
  const src = fs.readFileSync(path.join(WEB, 'views/tldeptr.js'), 'utf8');
  const phrases = JSON.parse(src.match(/var PHRASES = (\[[^\]]+\])/)[1].replace(/'/g, '"'));
  for (const p of phrases.filter((x) => !SAME.has(x))) assert.notEqual(I.t(p), p, `literal "${p}" has no English text`);
  const lits = rpgLiterals(path.join(TRK, 'qrpglesrc/tldeptr.rpgle'), ddsFields(path.join(TRK, 'qddssrc/tldeptd.dspf')));
  for (const t of ['Selezione trattore - sede', 'Selezione autista 1 - sede', 'Selezione ora di partenza - viaggio', 'Divieti del viaggio', 'Impegni dal', 'Viaggio non ADR.']) {
    assert.ok(lits.includes(t), `${t} is a literal of TLDEPTR`);
    assert.ok(phrases.includes(t), `${t} is translated inside composed titles`);
  }
});

test('the estimate is labelled as an estimate in both languages', async () => {
  const en = await loadI18n('en');
  assert.equal(en.u('stima'), 'estimate');
  assert.equal(en.u('Stima costo e CO2'), 'Cost and CO2 estimate');
  const src = fs.readFileSync(path.join(WEB, 'views/tldeptr.js'), 'utf8');
  assert.ok(src.includes("ctx.u('stima')"));
  assert.ok(src.includes("ctx.u('Non sono dati del programma: stima da')"));
});
