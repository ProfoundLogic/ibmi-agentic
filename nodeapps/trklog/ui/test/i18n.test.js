'use strict';
/*
 * The IT/EN catalogue of the branded UI (ui/web/i18n/tlloadr.json plus the
 * glossary built from trklog/brand/glossary.md) covers everything the
 * Load Builder screens can show, and translation never changes a value:
 *
 *   - every message of TLLOADM has an English text with the same &n;
 *   - every constant and key text of the display file (TLLOADD) and every
 *     literal the RPG moves into a displayed field translates;
 *   - message arguments that are screen texts (weekdays) translate, number
 *     arguments are only re-punctuated;
 *   - Italian is the screen text itself;
 *   - the glossary JSON is the one build-glossary.js makes from glossary.md.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('fs');
const path = require('path');
const vm = require('vm');
const { execFileSync } = require('child_process');

const WEB = path.resolve(__dirname, '../web');
const TRK = path.resolve(__dirname, '../../../../trklog');
const cat = JSON.parse(fs.readFileSync(path.join(WEB, 'i18n/tlloadr.json'), 'utf8'));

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
  return ctx.window.ArcoI18n.init('TLLOADR').then(() => ctx.window.ArcoI18n);
}

/** Quoted texts of a DDS source: constants, CAnn/CFnn texts (continuations joined). */
function ddsTexts(file) {
  const lines = fs.readFileSync(file, 'utf8').split('\n').filter((l) => l[6] !== '*');
  const out = [];
  let cur = null;
  for (const l of lines) {
    let s = l.slice(44);
    if (cur !== null) {
      // continuation of a quoted constant: the text goes on in column 45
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

/** Literals the RPG moves into displayed fields (MOVEL(P) 'x' FIELD). */
function rpgLiterals(file) {
  const out = new Set();
  for (const l of fs.readFileSync(file, 'utf8').split('\n')) {
    const m = /MOVEL?(?:\(P\))?\s+'([^']+)'\s+([SXVPW][A-Z0-9]+)\s*$/.exec(l.slice(5).trimEnd());
    if (m && m[1].trim() && !/^\*/.test(m[1])) out.add(m[1].trim());
  }
  return [...out];
}

// texts that read the same in both languages (codes, units, the program name)
const SAME = new Set(['TLLOADR', 'ADR', 'Hub', 'HACCP', 'OK', 'Kg', 'Svc', 'Pos', 'Express', 'Fix', 'Standard', 'No', 'Cut-off', 'm3', 'Op', 'Tp', '/', 'N', 'S', 'HV', 'O', 'Pl', 'Sv', 'Esito', 'Regola', 'ONU']);

test('every TLLOADM message has an English text with the same substitution variables', async () => {
  const src = fs.readFileSync(path.join(TRK, 'tlloadm.msgf'), 'utf8');
  const msgs = [...src.matchAll(/msgid\((tll\d{4})\)[^\n]*?msg\('((?:[^']|'')*)'\)/gi)].map((m) => ({ id: m[1].toUpperCase(), text: m[2].replace(/''/g, "'") }));
  assert.ok(msgs.length >= 50, `${msgs.length} messages`);
  for (const m of msgs) {
    if (/^TLL006\d$/.test(m.id)) continue;           // MSGCON texts on the screen: checked as screen texts
    const en = cat.messages[m.id];
    assert.ok(en, `${m.id} has no English text`);
    const vars = (s) => (s.match(/&\d+/g) || []).sort().join(',');
    assert.equal(vars(en), vars(m.text), `${m.id} substitution variables`);
  }
});

/** Translated, or listed in the catalogue as reading the same in English. */
function covered(I, t) {
  return SAME.has(t) || SAME.has(I.label(t)) || I.t(t) !== t || t in cat.text || I.label(t) in cat.text;
}

test('every constant and key text of TLLOADD translates', async () => {
  const I = await loadI18n('en');
  const missing = [];
  for (const t of ddsTexts(path.join(TRK, 'qddssrc/tlloadd.dspf'))) {
    if (/^[ .0,]+$/.test(t)) continue;                             // edit words
    if (covered(I, t)) continue;
    // lines the views show in parts: 'F3=Fine   F12=Annulla' as keys,
    // 'Op Fil  Nome' as column headings, one part (or word) at a time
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

test('every literal the RPG shows in a field translates', async () => {
  const I = await loadI18n('en');
  const missing = rpgLiterals(path.join(TRK, 'qrpglesrc/tlloadr.rpgle'))
    .filter((t) => !/^[A-Z]$/.test(t))                            // one-letter codes, not shown as text
    .filter((t) => !covered(I, t));
  assert.deepEqual(missing, []);
});

test('MSGCON texts on the review and the pool translate', async () => {
  const I = await loadI18n('en');
  const src = fs.readFileSync(path.join(TRK, 'tlloadm.msgf'), 'utf8');
  for (const id of ['TLL0060', 'TLL0061', 'TLL0062', 'TLL0063', 'TLL0064', 'TLL0065', 'TLL0066', 'TLL0067']) {
    const m = new RegExp(`msgid\\(${id.toLowerCase()}\\)[^\\n]*?msg\\('((?:[^']|'')*)'\\)`, 'i').exec(src);
    assert.ok(m, id);
    const it = m[1].replace(/''/g, "'");
    assert.notEqual(I.t(it), it, `${id} "${it}"`);
  }
});

test('messages: arguments that are screen texts translate, numbers are re-punctuated only', async () => {
  const I = await loadI18n('en');
  assert.equal(I.msg({ id: 'TLL0035', text: 'Carico automatico: 22 spedizioni aggiunte, 23 escluse.', args: ['22', '23'] }), 'Auto load: 22 shipments added, 23 skipped.');
  assert.equal(I.n('27.000'), '27,000');
  assert.equal(I.n('68,94'), '68.94');
  assert.equal(I.n('1.167'), '1,167');
  assert.equal(I.t('venerdì'), 'Friday');
  // a message without an id or without an English text stays as the program wrote it
  assert.equal(I.msg({ id: null, text: 'Function key not allowed.' }), 'Function key not allowed.');
});

test('Italian is the screen text itself; a context key never shows', async () => {
  const I = await loadI18n('it');
  assert.equal(I.t('Fine', 'more'), 'Fine');
  assert.equal(I.u('Hub', 'legend'), 'Hub');
  assert.equal(I.n('27.000'), '27.000');
  const E = await loadI18n('en');
  assert.equal(E.t('Fine', 'more'), 'Bottom');
  assert.equal(E.t('Fine'), 'Exit');
  assert.equal(E.t('Filiale di origine . . . . .'), 'Origin branch');
});

test('glossary.json is current with trklog/brand/glossary.md', () => {
  execFileSync(process.execPath, [path.resolve(__dirname, '../tools/build-glossary.js'), '--check'], { stdio: 'pipe' });
});

test('a screen text keeps its spacing and still translates', async () => {
  const en = await loadI18n('en');
  assert.equal(en.t('1=Scegli   F12=Annulla'), cat.text['1=Scegli   F12=Annulla']);
  assert.equal(en.t('1=Scegli F12=Annulla'), cat.text['1=Scegli   F12=Annulla']);
  // a title the RPG builds from its constant and the branch keeps the data part
  const rpg = fs.readFileSync(path.join(TRK, 'qrpglesrc/tlloadr.rpgle'), 'utf8');
  for (const c of ['Linee della filiale', 'Semirimorchi liberi:']) {
    assert.ok(rpg.includes("CONST('" + c + "')"), c);
    assert.notEqual(en.t(c), c, c);
  }
});
