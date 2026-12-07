#!/usr/bin/env node
'use strict';
/*
 * Headless check of a launcher screen through tools/proxy-emulator.js:
 * TLLOADND (the default) or, with --launcher tldeptnd, TLDEPTND (see
 * boardLauncher below).
 *
 * TLLOADND:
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
 *   node tools/launcher-check.js [--launcher tlloadnd|tldeptnd]
 *        [--emulator http://127.0.0.1:8479] [--lib LIB] [--shots DIR]
 */
const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const EMU = opt('--emulator', 'http://127.0.0.1:8479');
const LIB = (opt('--lib', process.env.TRKLOG_LIBRARY || process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const SHOTS = opt('--shots', '');
const LAUNCHER = opt('--launcher', 'tlloadnd').toLowerCase();
const USER = 'TLOPER1';
const { chromium } = require(process.env.PLAYWRIGHT_CORE || 'playwright-core');
const { execFileSync } = require('node:child_process');
const path = require('node:path');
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

async function query(text) {
  const b = new Bridge(LIB);
  try { return await b.query(text); } finally { b.close(); }
}

const screenText = (frame) => frame.evaluate(() => document.getElementById('screen').textContent);
const waitText = (frame, re) => frame.waitForFunction((src) => new RegExp(src).test(document.getElementById('screen').textContent), re.source, { timeout: 30000 });

/*
 * TLDEPTND (cfdemo option 15), the same rules as TLLOADND:
 *   1. proxy down   -> why and how to start the server, Retry and Torna al
 *                      menu, no program in the iframe
 *   2. proxy up + Retry -> iframe on /tasks/<id>/vscode/proxy/8472/
 *                      ?program=TLDEPTR&library=LIB&user=<USRPRF>, the start
 *                      request carries that user, the board appears
 *   3. a schedule saved in the iframe records the launcher's user (TPSCHU)
 *   4. F3 inside the Node.js page -> action EXIT, no error
 *   5. new display, Torna al menu -> action EXIT, iframe emptied, session ended
 *   5b. Torna al menu while the first screen is still loading -> the
 *      abandoned start request ends its session at once
 *   6. an unhandled error (divide by zero: TLCTL CTBRKAF 0, set from SQL),
 *      the inquiry answered C -> action EXIT with the application error text
 *      in ERRMSG, which TLDEPTND sends to the menu
 * The database is put back with trklog/tools/reset-trklog.sh.
 */
async function boardLauncher(page, errors, shot, before) {
  const url = (user) => `${EMU}/tasks/${TASK}/genie?screen=tldeptnd&datalib=${LIB}${user ? '&usrprf=' + user : ''}`;
  const frameOf = async () => (await page.waitForSelector('#tdn-app[src*="program="]', { timeout: 15000 })).contentFrame();

  // 1. proxy down
  await fetch(EMU + '/__emulator/down');
  await page.goto(url(USER));
  await page.waitForSelector('#tdn-down:not([hidden])', { timeout: 15000 });
  const msg = (await page.textContent('#tdn-down')).replace(/\s+/g, ' ').trim();
  check('server unreachable: message', /non risponde/.test(msg) && msg.includes(`/tasks/${TASK}/vscode/proxy/8472/`) && /start\.sh/.test(msg), msg);
  const src0 = await page.getAttribute('#tdn-app', 'src');
  check('server unreachable: Retry shown, no program in the iframe', await page.isVisible('#tdn-down .tdn-btn') && !(src0 && /program=/.test(src0)), `src ${src0}`);
  await shot('board-launcher-1-down');

  // 2. proxy up, Retry
  await fetch(EMU + '/__emulator/up');
  const starts = [];
  page.on('request', (r) => { if (/api\/5250\/start$/.test(r.url())) starts.push(r.postData()); });
  await page.click('#tdn-down .tdn-btn');
  const frame = await frameOf();
  const src = await page.getAttribute('#tdn-app', 'src');
  check('iframe URL from the page path, with program, library and user', src.startsWith(`/tasks/${TASK}/vscode/proxy/8472/?program=TLDEPTR&library=${LIB}&user=${USER}&t=`), src);
  await waitText(frame, /Quadro partenze linee/);
  check('TLDEPTR board inside the iframe', /Viaggi:\s+11/.test(await screenText(frame)));
  check('start request carries the signed-on user', starts.length === 1 && JSON.parse(starts[0]).user === USER, starts.join(' '));
  check('status panels hidden while the program runs', !(await page.isVisible('#tdn-check')) && !(await page.isVisible('#tdn-down')));
  await shot('board-launcher-2-running');

  // 3. option 2 on 1000061 (6th input: site, date, 1000056, 1000057, 1000060, 1000061)
  let ins = await frame.$$('.t5250-input');
  await ins[5].fill('2');
  await ins[5].focus();
  await page.keyboard.press('Enter');
  await waitText(frame, /Programmazione viaggio/);
  ins = await frame.$$('.t5250-input');
  await ins[1].fill('GE531ZE');
  await ins[2].fill('D0005');
  await ins[0].focus();
  await page.keyboard.press('Enter');
  await waitText(frame, /F10=Conferma\./);
  await page.keyboard.press('F10');
  await waitText(frame, /Viaggio 1000061 programmato/);
  const trip = (await query(`select TPSTAT, TPSCHU from ${LIB}/TLTRIP where TPTRIP = 1000061 with nc`))[0];
  check('schedule saved with the launcher user', trip.TPSTAT === 'S' && trip.TPSCHU.trim() === USER, JSON.stringify(trip));
  await shot('board-launcher-3-saved');

  // 4. F3 inside the Node.js page
  await page.keyboard.press('F3');
  await page.waitForFunction(() => window.__submits.length > 0, null, { timeout: 30000 });
  check('F3 in the Node.js program -> action EXIT, no error', JSON.stringify(await page.evaluate(() => window.__submits)) === '[{"action":"EXIT","errmsg":""}]',
    JSON.stringify(await page.evaluate(() => window.__submits)));

  // 5. a new display, then Torna al menu while the program runs
  await page.goto(url(''));
  const f2 = await frameOf();
  await waitText(f2, /Quadro partenze linee/);
  const during = (await health()).sessions;
  await page.click('.tdn-head .tdn-btn');
  await page.waitForFunction(() => window.__submits.length > 0, null, { timeout: 10000 });
  const srcAfter = await page.getAttribute('#tdn-app', 'src');
  check('Torna al menu -> action EXIT, iframe emptied', !/program=/.test(srcAfter || '') && JSON.stringify(await page.evaluate(() => window.__submits)) === '[{"action":"EXIT","errmsg":""}]', `src ${srcAfter}`);
  let after = during;
  for (let i = 0; i < 40 && after >= during; i++) { await new Promise((r) => setTimeout(r, 250)); after = (await health()).sessions; }
  check('leaving ends the Node.js session', after < during && after <= before, `sessions ${before} before, ${during} while running, ${after} after`);

  // 5b. Torna al menu while the first screen is still loading
  let startDone = false;
  const onStart = (rq) => { if (/\/api\/5250\/start$/.test(rq.url())) startDone = true; };
  page.on('requestfinished', onStart);
  await page.goto(url(''));
  await page.waitForSelector('#tdn-app[src*="program="]', { timeout: 15000 });
  let loading = (await health()).sessions;
  for (let i = 0; i < 200 && loading <= before; i++) { await new Promise((r) => setTimeout(r, 25)); loading = (await health()).sessions; }
  const earlyLeave = !startDone && loading > before;
  await page.click('.tdn-head .tdn-btn');
  page.off('requestfinished', onStart);
  let gone = loading;
  for (let i = 0; i < 40 && gone > before; i++) { await new Promise((r) => setTimeout(r, 250)); gone = (await health()).sessions; }
  check('leaving before the first screen ends the Node.js session', earlyLeave && gone <= before,
    `sessions ${before} before, ${loading} while loading (first screen ${startDone ? 'already shown' : 'not yet shown'}), ${gone} after`);

  // 6. an unhandled error ends the program: its text goes back to the menu
  await page.evaluate(() => { window.__submits.length = 0; });
  await sql(`update ${LIB}/TLCTL set CTBRKAF = 0 where CTKEY = '1'`);
  await page.goto(url(USER));
  const f3 = await frameOf();
  await waitText(f3, /Quadro partenze linee/);
  let h = await f3.$$('.t5250-input');
  await h[5].fill('2');
  await h[5].focus();
  await page.keyboard.press('Enter');
  await waitText(f3, /Programmazione viaggio/);
  h = await f3.$$('.t5250-input');
  await h[1].fill('GE531ZE');
  await h[2].fill('D0005');
  await h[0].focus();
  await page.keyboard.press('Enter');
  await waitText(f3, /Display Program Messages/);
  await shot('board-launcher-6-inquiry');
  const r = await f3.$$('.t5250-input');
  await r[0].fill('C');
  await r[0].focus();
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => window.__submits.length > 0, null, { timeout: 30000 });
  const sub = await page.evaluate(() => window.__submits);
  check('error answered C -> action EXIT with the application error in ERRMSG',
    sub.length === 1 && sub[0].action === 'EXIT' && sub[0].errmsg === "Application error.  RNX0102 unmonitored by TLDEPTR at statement 0000002035, instruction X'0000'.",
    JSON.stringify(sub));
  check('no JavaScript errors', errors.length === 0, errors.join(' | '));
}

(async () => {
  checkLibrary(LIB);
  const browser = await chromium.launch(process.env.CHROME_PATH ? { executablePath: process.env.CHROME_PATH } : {});
  const page = await browser.newPage({ viewport: { width: 1000, height: 900 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  const shot = async (n) => { if (SHOTS) await page.screenshot({ path: `${SHOTS}/${n}.png`, fullPage: true }); };
  const before = (await health()).sessions;

  if (LAUNCHER === 'tldeptnd') {
    try {
      await boardLauncher(page, errors, shot, before);
    } finally {
      execFileSync(path.resolve(__dirname, '../../../trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });
    }
    await browser.close();
    const failed = results.filter((x) => !x.ok).length;
    console.log(`\n${results.length - failed}/${results.length} checks passed`);
    process.exit(failed ? 1 : 0);
  }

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
