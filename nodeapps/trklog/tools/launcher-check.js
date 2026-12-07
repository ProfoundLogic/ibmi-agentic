#!/usr/bin/env node
'use strict';
/*
 * Headless check of the TLLOADND launcher screen through tools/proxy-emulator.js.
 *
 *   1. proxy down   -> clear message, Retry and Back to menu shown, no iframe
 *   2. proxy up + Retry -> iframe on /tasks/<id>/vscode/proxy/8472/?...library=LIB
 *                          &user=<USRPRF>, the start request carries that user,
 *                          the TLLOADR header screen appears inside it
 *   3. a prefilled field erased, a longer value overtyped with a shorter one:
 *                          no old character shows under the input
 *   4. F3 inside the Node.js page -> launcher submits action EXIT, no error
 *   5. new display, Back to menu -> action EXIT, iframe removed, session ended
 *   5b. Back to menu while the first screen is still loading -> the abandoned
 *      start request ends its session at once (not at the idle timeout)
 *   6. an unhandled error (RNX0103 from a negative weight, set from SQL), the
 *      inquiry answered C -> action EXIT with the application error text in
 *      ERRMSG, which TLLOADND sends to the menu
 *
 * Needs the Node.js server (start.sh) and the emulator running, and
 * playwright-core with a Chromium build:
 *   PLAYWRIGHT_CORE=/path/to/node_modules/playwright-core \
 *   CHROME_PATH=/path/to/chrome-headless-shell \
 *   node tools/launcher-check.js [--emulator http://127.0.0.1:8479] [--lib LIB] [--shots DIR]
 */
const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const EMU = opt('--emulator', 'http://127.0.0.1:8479');
const LIB = (opt('--lib', process.env.TRKLOG_LIBRARY || process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const SHOTS = opt('--shots', '');
const USER = 'TLOPER1';
const { chromium } = require(process.env.PLAYWRIGHT_CORE || 'playwright-core');
const { Bridge } = require('../lib/db');
const { checkLibrary } = require('../lib/nativeio');

const TASK = 'emulated-task';
const results = [];
function check(name, ok, detail) { results.push({ name, ok: !!ok, detail }); console.log(`${ok ? 'PASS' : 'FAIL'} ${name}${detail ? ' - ' + detail : ''}`); }

async function health() { const r = await fetch('http://127.0.0.1:8472/api/health'); return r.json(); }

/** Text painted in the screen rows (not the inputs) at row r, columns c1..c2. */
function cellsUnder(frame, row, col, size) {
  return frame.evaluate(([r, c, n]) => {
    const rows = document.querySelectorAll('#screen .t5250-row');
    return rows[r - 1].textContent.slice(c - 1, c - 1 + n);
  }, [row, col, size]);
}

async function sql(text) {
  const b = new Bridge(LIB);
  try { await b.exec(text); } finally { b.close(); }
}

(async () => {
  checkLibrary(LIB);
  const browser = await chromium.launch(process.env.CHROME_PATH ? { executablePath: process.env.CHROME_PATH } : {});
  const page = await browser.newPage({ viewport: { width: 1000, height: 900 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  const shot = async (n) => { if (SHOTS) await page.screenshot({ path: `${SHOTS}/${n}.png`, fullPage: true }); };
  const before = (await health()).sessions;

  // 1. proxy down
  await fetch(EMU + '/__emulator/down');
  await page.goto(`${EMU}/tasks/${TASK}/genie?datalib=${LIB}&usrprf=${USER}`);
  await page.waitForSelector('#tlnd-msg.tlnd-error', { timeout: 15000 });
  const msg = await page.textContent('#tlnd-msg');
  check('server unreachable: message', /non risponde/.test(msg) && msg.includes(`/tasks/${TASK}/vscode/proxy/8472/`), msg.replace(/\s+/g, ' ').trim());
  check('server unreachable: Retry shown, no iframe', await page.isVisible('#tlnd-actions') && !(await page.$('#tlnd-frame iframe')));
  await shot('launcher-1-down');

  // 2. proxy up, Retry
  await fetch(EMU + '/__emulator/up');
  const starts = [];
  page.on('request', (r) => { if (/api\/5250\/start$/.test(r.url())) starts.push(r.postData()); });
  await page.click('#tlnd-actions .tlnd-primary');
  const frameEl = await page.waitForSelector('#tlnd-frame iframe', { timeout: 15000 });
  const src = await frameEl.getAttribute('src');
  check('iframe URL from the page path, with library and user', src.startsWith(`/tasks/${TASK}/vscode/proxy/8472/?program=TLLOADR&library=${LIB}&user=${USER}&t=`), src);
  const frame = await frameEl.contentFrame();
  await frame.waitForFunction(() => /Costruzione carico di linea/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
  check('TLLOADR header screen inside the iframe', true);
  check('start request carries the signed-on user', starts.length === 1 && JSON.parse(starts[0]).user === USER, starts.join(' '));
  check('message hidden while the program runs', !(await page.isVisible('#tlnd-msg')));
  await shot('launcher-2-running');

  // 3. erase the prefilled date (row 6, col 33), overtype the line with less
  const ins = await frame.$$('.t5250-input');
  const dateBefore = await ins[1].inputValue();
  const underBefore = await cellsUnder(frame, 6, 33, 10);
  await ins[1].fill('');
  check('erased date: no old characters under the field', dateBefore === '04/12/2026' && underBefore.trim() === '' && (await ins[1].inputValue()) === '',
    `prefilled "${dateBefore}", cells under the field "${underBefore}"`);
  await ins[0].fill('mi1');
  await ins[1].fill('04/12/2026');
  await ins[2].fill('mi1-ce1');
  await frame.focus('.t5250-input');
  await page.keyboard.press('Enter');
  await frame.waitForFunction(() => /Linea: MI1-CE1/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
  await page.keyboard.press('F12');
  await frame.waitForFunction(() => /Filiale di origine/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
  const ins2 = await frame.$$('.t5250-input');
  const lineBefore = await ins2[2].inputValue();
  await ins2[2].fill('BG1');
  const under = await cellsUnder(frame, 7, 33, 7);
  const shown = await frame.evaluate(() => document.getElementById('screen').textContent);
  check('overtyped line MI1-CE1 -> BG1: only the new value shows', lineBefore.trim() === 'MI1-CE1' && (await ins2[2].inputValue()) === 'BG1' && under.trim() === '' && !/MI1-CE1/.test(shown.replace(/Carpiano - Caserta/, '')),
    `before "${lineBefore}", cells under the field "${under}"`);
  await shot('launcher-3-overtyped');

  // 4. F3 inside the Node.js page
  await frame.focus('.t5250-input');
  await page.keyboard.press('F3');
  await page.waitForFunction(() => window.__submits.length > 0, null, { timeout: 30000 });
  check('F3 in the Node.js program -> action EXIT, no error', JSON.stringify(await page.evaluate(() => window.__submits)) === '[{"action":"EXIT","errmsg":""}]',
    JSON.stringify(await page.evaluate(() => window.__submits)));

  // 4. a new display, then Back to menu while the program runs
  await page.goto(`${EMU}/tasks/${TASK}/genie?datalib=${LIB}`);
  const f2 = await (await page.waitForSelector('#tlnd-frame iframe', { timeout: 15000 })).contentFrame();
  await f2.waitForFunction(() => /Costruzione carico di linea/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
  const during = (await health()).sessions;
  await page.click('.tlnd-bar .tlnd-btn');
  await page.waitForFunction(() => window.__submits.length > 0, null, { timeout: 10000 });
  check('Back to menu -> action EXIT, iframe removed', !(await page.$('#tlnd-frame iframe')) && JSON.stringify(await page.evaluate(() => window.__submits)) === '[{"action":"EXIT","errmsg":""}]');
  let after = during;
  for (let i = 0; i < 40 && after >= during; i++) { await new Promise((r) => setTimeout(r, 250)); after = (await health()).sessions; }
  check('leaving ends the Node.js session', after < during && after <= before, `sessions ${before} before, ${during} while running, ${after} after`);

  // 5b. Back to menu while the first screen is still loading: the start
  // request is abandoned, and the server must end that session at once
  // rather than at the idle timeout.
  let startDone = false;
  const onStart = (r) => { if (/\/api\/5250\/start$/.test(r.url())) startDone = true; };
  page.on('requestfinished', onStart);
  await page.goto(`${EMU}/tasks/${TASK}/genie?datalib=${LIB}`);
  await page.waitForSelector('#tlnd-frame iframe', { timeout: 15000 });
  let loading = (await health()).sessions;
  for (let i = 0; i < 200 && loading <= before; i++) { await new Promise((r) => setTimeout(r, 25)); loading = (await health()).sessions; }
  const earlyLeave = !startDone && loading > before;
  await page.click('.tlnd-bar .tlnd-btn');
  page.off('requestfinished', onStart);
  let gone = loading;
  for (let i = 0; i < 40 && gone > before; i++) { await new Promise((r) => setTimeout(r, 250)); gone = (await health()).sessions; }
  check('leaving before the first screen ends the Node.js session', earlyLeave && gone <= before,
    `sessions ${before} before, ${loading} while loading (first screen ${startDone ? 'already shown' : 'not yet shown'}), ${gone} after`);

  // 6. an unhandled error ends the program: its text goes back to the menu
  await sql(`update ${LIB}/TLSHIP set SHKG = -1 where SHSHIP = 261200934`);
  try {
    await page.goto(`${EMU}/tasks/${TASK}/genie?datalib=${LIB}&usrprf=${USER}`);
    const f3 = await (await page.waitForSelector('#tlnd-frame iframe', { timeout: 15000 })).contentFrame();
    await f3.waitForFunction(() => /Filiale di origine/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
    const h = await f3.$$('.t5250-input');
    await h[0].fill('mi1');
    await h[2].fill('mi1-ce1');
    await f3.focus('.t5250-input');
    await page.keyboard.press('Enter');
    await f3.waitForFunction(() => /Linea: MI1-CE1/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
    await page.keyboard.press('F6');
    await f3.waitForFunction(() => /XA189RN/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
    const w = await f3.$$('.t5250-input');
    await w[0].fill('1');
    await w[0].focus();
    await page.keyboard.press('Enter');
    await f3.waitForFunction(() => /scelto/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
    await page.keyboard.press('F9');
    await f3.waitForFunction(() => /Display Program Messages/.test(document.getElementById('screen').textContent), null, { timeout: 30000 });
    await shot('launcher-6-inquiry');
    const r = await f3.$$('.t5250-input');
    await r[0].fill('C');
    await r[0].focus();
    await page.keyboard.press('Enter');
    await page.waitForFunction(() => window.__submits.length > 0, null, { timeout: 30000 });
    const sub = await page.evaluate(() => window.__submits);
    check('error answered C -> action EXIT with the application error in ERRMSG',
      sub.length === 1 && sub[0].action === 'EXIT' && sub[0].errmsg === "Application error.  MCH1210 unmonitored by TLLOADR at statement 0000001750, instruction X'0000'.",
      JSON.stringify(sub));
  } finally {
    await sql(`update ${LIB}/TLSHIP set SHKG = (select SHKG from ${LIB}/TLSHIPZ z where z.SHSHIP = 261200934) where SHSHIP = 261200934`);
  }
  check('no JavaScript errors', errors.length === 0, errors.join(' | '));

  await browser.close();
  const failed = results.filter((r) => !r.ok).length;
  console.log(`\n${results.length - failed}/${results.length} checks passed`);
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(1); });
