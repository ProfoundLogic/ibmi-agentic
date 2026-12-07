#!/usr/bin/env node
'use strict';
/*
 * Screenshots of the branded UI for ui/docs: the Load Builder's key views
 * in Italian and English, with full and reduced motion, at 1280 x 800 (and
 * the pool in a 1024-wide frame), and the Departure Board drawn by the
 * shell's generic renderer (no board views yet).  Drives the running server
 * like an operator; nothing is confirmed, so no trip is written.
 *
 * The forbidden-pairs window needs a draft with prohibited pairs, which
 * the seed refuses at option time (TLL0030): the script makes the pairs the
 * way scenario LB-R02 does (ADR classes changed under the review) and puts
 * the three shipments back from the seed copy TLSHIPZ afterwards.
 *
 *   PLAYWRIGHT_CORE=/path/to/playwright-core [CHROME=/path/to/chrome] \
 *   node ui/tools/screenshots.js --lib LIB [--url http://127.0.0.1:8472] [--user AIDEMO] [--out ui/docs]
 *
 * The data is reset to the seed first (trklog/tools/reset-trklog.sh LIB).
 *
 * PNGs are kept exactly as Chromium writes them (full colour, so the
 * screenshots show the real brand tokens).
 */
const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const URL0 = opt('--url', 'http://127.0.0.1:8472');
const LIB = (opt('--lib', process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const USER = (opt('--user', 'AIDEMO')).toUpperCase();
const OUT = path.resolve(opt('--out', path.join(__dirname, '../docs')));
if (!LIB) { console.error('--lib LIB (or IBMI_BUILD_LIBRARY) is needed'); process.exit(2); }

function playwright() {
  for (const t of [process.env.PLAYWRIGHT_CORE, 'playwright-core', '/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core'].filter(Boolean)) {
    try { return require(t); } catch (e) { /* next */ }
  }
  throw new Error('playwright-core not found: set PLAYWRIGHT_CORE');
}
function chrome() {
  if (process.env.CHROME) return process.env.CHROME;
  const base = path.join(os.homedir(), '.cache/ms-playwright');
  const dirs = fs.existsSync(base) ? fs.readdirSync(base).filter((d) => /^chromium-\d+$/.test(d)).sort().reverse() : [];
  for (const d of dirs) { const p = path.join(base, d, 'chrome-linux64/chrome'); if (fs.existsSync(p)) return p; }
  return undefined;
}

async function sql(text) {
  const { Bridge } = require('../../lib/db');
  const b = new Bridge(LIB);
  try { await b.exec(text); } finally { b.close(); }
}

const written = [];
function record(file) {
  written.push(`${path.basename(file)} ${(fs.statSync(file).size / 1024).toFixed(0)} KB`);
}

(async () => {
  fs.mkdirSync(OUT, { recursive: true });
  const browser = await playwright().chromium.launch({ executablePath: chrome() });
  const errors = [];

  async function session(lang, motion, size, program) {
    const page = await browser.newPage({ viewport: size || { width: 1280, height: 800 }, reducedMotion: motion === 'reduce' ? 'reduce' : 'no-preference' });
    page.on('pageerror', (e) => errors.push(e.message));
    const q = new URLSearchParams({ program: program || 'TLLOADR', library: LIB, user: USER, lang, motion: motion === 'reduce' ? 'reduce' : 'full' });
    await page.goto(`${URL0}/?${q}`);
    const idle = () => page.waitForFunction(() => { const a = document.getElementById('trk-app'); return a && ['idle', 'ended'].includes(a.getAttribute('data-state')) && !window.ArcoShell.state.busy; }, null, { timeout: 60000 });
    await idle();
    const settle = (ms) => page.waitForTimeout(motion === 'reduce' ? 400 : ms);
    const shot = async (name) => { const f = path.join(OUT, `${name}-${lang}${motion === 'reduce' ? '-reduced' : ''}.png`); await page.screenshot({ path: f }); record(f); };
    const key = async (k) => { await page.keyboard.press(k); await idle(); };
    const type = async (sel, v) => { await page.click(sel); await page.keyboard.press('Control+A'); await page.keyboard.type(v); };
    const optOn = async (ship, v) => { await type(`tr[data-ship="${ship}"] input[data-idx]`, v); };
    return { page, idle, settle, shot, key, type, optOn };
  }

  async function mainFlow(lang, motion, full) {
    const s = await session(lang, motion);
    await s.type('input[data-field="SSITE"]', 'MI1');
    await s.type('input[data-field="SLINE"]', 'MI1-RM1');
    await s.settle(2200);
    if (full) await s.shot('01-header');
    if (full) {
      await s.key('F4');                                  // the cursor is in SLINE: line window
      await s.settle(900);
      await s.shot('02-line-window');
      await s.key('F12');
    }
    await s.page.focus('input[data-field="SSITE"]');
    await s.key('Enter');
    await s.key('F6');
    await s.settle(900);
    if (full) await s.shot('03-trailer-window');
    await s.type('[data-window] input[data-idx="0"]', '1');
    await s.key('Enter');
    await s.key('F9');
    await s.settle(2600);
    await s.shot('04-pool-autofill');
    await s.key('F10');
    await s.settle(2600);
    await s.shot('05-review');
    if (full) {
      await s.key('F12');
      await s.optOn('261201045', '5');
      await s.key('Enter');
      await s.settle(1500);
      await s.shot('06-shipment');
    }
    await s.key('F3');
    await s.page.close();
  }

  async function pairsFlow(lang) {
    const s = await session(lang, 'full');
    await s.type('input[data-field="SSITE"]', 'MI1');
    await s.type('input[data-field="SLINE"]', 'MI1-RM1');
    await s.key('Enter');
    // as scenario LB-R02: trailer XE226AA, five shipments on two pages, one Enter each
    await s.key('F6');
    await s.type('[data-window] input[data-idx="3"]', '1');
    await s.key('Enter');
    for (const ship of ['261200557', '261201045', '261200558']) { await s.optOn(ship, '1'); await s.key('Enter'); }
    await s.key('PageDown');
    for (const ship of ['261201057', '261201058']) { await s.optOn(ship, '1'); await s.key('Enter'); }
    await s.key('F10');
    try {
      await sql(`update ${LIB}/TLSHIP set SHADRCL = '6.1' where SHSHIP = 261201057`);
      await sql(`update ${LIB}/TLSHIP set SHADRCL = '8' where SHSHIP = 261201058`);
      await sql(`update ${LIB}/TLSHIP set SHADRCL = '1.4' where SHSHIP = 261200557`);
      await s.key('F10');
      await s.settle(2600);
      await s.shot('07-review-pairs');
      await s.key('F11');
      await s.settle(900);
      await s.shot('08-pairs-window');
      await s.key('F12');
      await s.key('F3');
    } finally {
      for (const ship of ['261201057', '261201058', '261200557']) {
        await sql(`update ${LIB}/TLSHIP set SHADRCL = (select z.SHADRCL from ${LIB}/TLSHIPZ z where z.SHSHIP = ${ship}) where SHSHIP = ${ship}`);
      }
    }
    await s.page.close();
  }

  async function narrow(lang) {
    const s = await session(lang, 'full', { width: 1024, height: 768 });
    await s.type('input[data-field="SSITE"]', 'MI1');
    await s.type('input[data-field="SLINE"]', 'MI1-RM1');
    await s.key('Enter');
    await s.key('F6');
    await s.type('[data-window] input[data-idx="0"]', '1');
    await s.key('Enter');
    await s.key('F9');
    await s.settle(2600);
    await s.shot('09-pool-1024');
    await s.key('F3');
    await s.page.close();
  }

  /** The Departure Board through the generic renderer: the board, then the tractor prompt of option 2. */
  async function board(lang) {
    const s = await session(lang, 'full', null, 'TLDEPTR');
    await s.settle(1200);
    await s.shot('10-board-generic');
    await s.type('input[data-idx="5"]', '2');               // option 2 on trip 1000061
    await s.key('Enter');
    await s.page.click('input[data-idx="1"]');              // the tractor field
    await s.key('F4');
    await s.settle(1200);
    await s.shot('11-board-prompt-generic');
    await s.key('F12');
    await s.key('F12');
    await s.key('F3');
    await s.page.close();
  }

  // the flows expect the seed data (a test run may have left trips or holds)
  execFileSync(path.resolve(__dirname, '../../../../trklog/tools/reset-trklog.sh'), [LIB], { stdio: 'inherit' });
  for (const lang of ['it', 'en']) {
    await mainFlow(lang, 'full', true);
    await mainFlow(lang, 'reduce', false);
    await pairsFlow(lang);
    await narrow(lang);
    await board(lang);
  }
  await browser.close();
  console.log(written.join('\n'));
  if (errors.length) { console.error('page errors:\n' + errors.join('\n')); process.exit(1); }
})().catch((e) => { console.error(e); process.exit(1); });
