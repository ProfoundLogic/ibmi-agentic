#!/usr/bin/env node
'use strict';
/*
 * trklog/brand/glossary.md -> ui/web/i18n/glossary.json
 *
 * The glossary is the shared Italian/English vocabulary of the 5250 screens
 * and the web UI.  Every table with an "Italiano" and an "English" column
 * becomes a list of { it, en, short, section } entries; the function-key
 * table gives keys.F3 = { it: 'Fine', en: 'Exit' } and so on.  The UI's
 * catalogues (ui/web/i18n/<program>.json) take their wording from here:
 * ui/test/i18n.test.js checks that every catalogue entry whose Italian is a
 * glossary term uses the glossary's English.
 *
 *   node ui/tools/build-glossary.js            write the JSON
 *   node ui/tools/build-glossary.js --check    exit 1 when the JSON is stale
 */
const fs = require('node:fs');
const path = require('node:path');

const SRC = path.resolve(__dirname, '../../../../trklog/brand/glossary.md');
const OUT = path.resolve(__dirname, '../web/i18n/glossary.json');

function cells(line) {
  return line.trim().replace(/^\|/, '').replace(/\|$/, '').split('|').map((c) => c.trim());
}
function clean(s) {
  return s.replace(/\*\*/g, '').replace(/`/g, '').trim();
}

function build() {
  const md = fs.readFileSync(SRC, 'utf8').split(/\r?\n/);
  const terms = [];
  const keys = {};
  let section = '';
  for (let i = 0; i < md.length; i++) {
    const h = /^##\s+(.*)$/.exec(md[i]);
    if (h) { section = h[1].trim(); continue; }
    if (!/^\|/.test(md[i]) || !/^\|[\s:-]+\|/.test(md[i + 1] || '')) continue;
    const head = cells(md[i]).map((c) => c.toLowerCase());
    const it = head.findIndex((c) => c.startsWith('italiano'));
    const en = head.indexOf('english');
    const key = head.indexOf('key');
    const short = head.findIndex((c) => c.startsWith('short'));
    if (it < 0 || en < 0) continue;
    for (i += 2; i < md.length && /^\|/.test(md[i]); i++) {
      const c = cells(md[i]);
      const entry = { it: clean(c[it]), en: clean(c[en]), section };
      if (short >= 0 && c[short]) entry.short = clean(c[short]);
      if (key >= 0) {
        entry.key = clean(c[key]);
        keys[entry.key] = { it: entry.it, en: entry.en };
      }
      terms.push(entry);
    }
    i--;
  }
  return { source: 'trklog/brand/glossary.md', generated: 'ui/tools/build-glossary.js', terms, keys };
}

const json = JSON.stringify(build(), null, 1) + '\n';
if (process.argv.includes('--check')) {
  const cur = fs.existsSync(OUT) ? fs.readFileSync(OUT, 'utf8') : '';
  if (cur !== json) { console.error('glossary.json is stale: run node ui/tools/build-glossary.js'); process.exit(1); }
  console.log('glossary.json is current');
} else {
  fs.mkdirSync(path.dirname(OUT), { recursive: true });
  fs.writeFileSync(OUT, json);
  console.log('wrote ' + path.relative(process.cwd(), OUT));
}
