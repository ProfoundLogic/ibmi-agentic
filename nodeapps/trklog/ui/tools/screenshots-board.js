#!/usr/bin/env node
'use strict';
/*
 * Screenshots of the Departure Board's branded views (ui/web/views/tldeptr.js)
 * for ui/docs, in Italian and English, plus the board with reduced motion.
 * Drives the running server like an operator; nothing is confirmed (no F10),
 * so no trip is written.
 *
 *   20-board          the split-flap board, cut-off countdown, timeline, rings, map (04/12)
 *   21-timeline-bans  the overnight timeline of Sunday 06/12 with the ban window shaded
 *   22-rings          the 561/2006 rings of the 04/12 crews
 *   23-schedule-ban   trip 1000068 refused by the ban rule (TLD0119): its
 *                     timeline crosses the Sunday ban window
 *   24-detail         trip 1000061: promise at risk, cost / CO2 estimate, route
 *   25-schedule-late  trip 1000061 scheduled at 22:00: the TLD0120 warning, F10, rings
 *   26-driver-prompt  the driver window (F4 on Autista 1)
 *   20-board-*-reduced the board with reduced motion
 *
 *   PLAYWRIGHT_CORE=/path/to/playwright-core [CHROME=/path/to/chrome] \
 *   node ui/tools/screenshots-board.js --lib LIB [--url http://127.0.0.1:8472] [--user AIDEMO] [--out ui/docs]
 *
 * The data is reset to the seed first (trklog/tools/reset-trklog.sh LIB).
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

const written = [];
function record(file) { written.push(`${path.basename(file)} ${(fs.statSync(file).size / 1024).toFixed(0)} KB`); }

(async () => {
  fs.mkdirSync(OUT, { recursive: true });
  const browser = await playwright().chromium.launch({ executablePath: chrome() });
  const errors = [];

  async function session(lang, motion, size) {
    const page = await browser.newPage({ viewport: size || { width: 1440, height: 900 }, reducedMotion: motion === 'reduce' ? 'reduce' : 'no-preference' });
    page.on('pageerror', (e) => errors.push(e.message));
    page.on('console', (m) => { if (m.type() === 'warning' && /check failed/.test(m.text())) errors.push(m.text()); });
    const q = new URLSearchParams({ program: 'TLDEPTR', library: LIB, user: USER, lang, motion: motion === 'reduce' ? 'reduce' : 'full' });
    await page.goto(`${URL0}/?${q}`);
    const idle = () => page.waitForFunction(() => {
      const a = document.getElementById('trk-app');
      return a && ['idle', 'ended'].includes(a.getAttribute('data-state')) && !window.ArcoShell.state.busy && !document.querySelector('[data-loading]');
    }, null, { timeout: 60000 });
    await idle();
    // the flaps, bars and rings settle within ~2 s; the map's arcs keep moving
    const settle = () => page.waitForTimeout(motion === 'reduce' ? 600 : 2600);
    const name = (n) => path.join(OUT, `${n}-${lang}${motion === 'reduce' ? '-reduced' : ''}.png`);
    const shot = async (n) => { const f = name(n); await page.screenshot({ path: f }); record(f); };
    const part = async (n, sel) => { const f = name(n); await page.locator(sel).first().screenshot({ path: f }); record(f); };
    const key = async (k) => { await page.keyboard.press(k); await idle(); };
    const type = async (sel, v) => { await page.click(sel); await page.keyboard.press('Control+A'); await page.keyboard.type(v); };
    const opt2 = async (trip, v) => { await type(`tr[data-trip="${trip}"] input[data-field="BOPT"]`, v); };
    return { page, idle, settle, shot, part, key, type, opt2 };
  }

  async function flow(lang) {
    const s = await session(lang, 'full');
    await s.settle();
    await s.shot('20-board');
    await s.part('22-rings', '.trk-rings-card');
    // Sunday: the ban window on the overnight timeline
    await s.key('F8');
    await s.key('F8');
    await s.settle();
    await s.part('21-timeline-bans', '.trk-tl-card');
    await s.key('F7');                                        // Saturday 05/12
    await s.settle();
    await s.opt2('1000068', '2');
    await s.key('Enter');
    await s.type('input[data-field="SCDEP"]', '18:00');
    await s.type('input[data-field="SCTRAC"]', 'GC438RA');
    await s.type('input[data-field="SCDR1"]', 'D0036');
    await s.key('Enter');
    await s.settle();
    await s.part('23-schedule-ban', '.trk-result-card');
    await s.key('F12');
    await s.key('F7');                                        // back to Friday 04/12
    await s.settle();
    await s.opt2('1000061', '5');
    await s.key('Enter');
    await s.settle();
    await s.page.setViewportSize({ width: 1440, height: 1240 });
    await s.settle();
    await s.shot('24-detail');
    await s.page.setViewportSize({ width: 1440, height: 900 });
    await s.key('F12');
    await s.settle();
    await s.opt2('1000061', '2');
    await s.key('Enter');
    await s.type('input[data-field="SCDEP"]', '22:00');
    await s.type('input[data-field="SCTRAC"]', 'GE531ZE');
    await s.type('input[data-field="SCDR1"]', 'D0005');
    await s.key('Enter');
    await s.settle();
    await s.shot('25-schedule-late');
    await s.page.click('input[data-field="SCDR1"]');
    await s.key('F4');
    await s.settle();
    await s.shot('26-driver-prompt');
    await s.key('F12');
    await s.key('F12');                                       // no F10: nothing is saved
    await s.key('F3');
    await s.page.close();
  }

  async function reduced(lang) {
    const s = await session(lang, 'reduce');
    await s.settle();
    await s.shot('20-board');
    await s.key('F3');
    await s.page.close();
  }

  execFileSync(path.resolve(__dirname, '../../../../trklog/tools/reset-trklog.sh'), [LIB], { stdio: 'inherit' });
  for (const lang of ['it', 'en']) {
    await flow(lang);
    await reduced(lang);
  }
  await browser.close();
  console.log(written.join('\n'));
  if (errors.length) { console.error('page errors:\n' + errors.join('\n')); process.exit(1); }
})().catch((e) => { console.error(e); process.exit(1); });
