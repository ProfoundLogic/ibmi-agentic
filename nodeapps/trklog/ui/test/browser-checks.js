'use strict';
/*
 * Behaviour checks of the branded UI in headless Chromium, against a
 * running server (the Load Builder on the task library):
 *
 *   lock      after an accepted key the keys stay locked until the screen
 *             is current: the view read after F10 fails, F10 is pressed
 *             again (keyboard and button), nothing more is posted; the
 *             read is retried in a "reconnecting" state and the review
 *             appears;
 *   caret     a language switch mid-edit keeps the caret: caret at offset 2
 *             in MI1-RM1, IT -> EN, Delete, Enter posts exactly what the
 *             same edit posts without the switch;
 *   f9        the F9 counts come from TLL0035 (added / skipped), survive a
 *             language switch, are not re-applied, and are gone on the next
 *             screen; the new floor positions fill in one after the other,
 *             starting after the positions the previous screen showed;
 *   msgroll   a click on the program's message (TLL0035) puts the cursor on
 *             the message line: Page Down posts that cursor and rolls the
 *             messages, so the pool stays on its page (with the cursor in
 *             the pool, Page Down pages the pool);
 *   still     while the draft read is held open, the pool floor (after F9,
 *             then IT -> EN) shows the screen's counts with every tile
 *             still; when the draft arrives, only the newly occupied
 *             positions fill in, once, and the redraw for the language
 *             switch fills in nothing.
 *
 *   node ui/test/browser-checks.js [--url http://127.0.0.1:8472] [--only lock,caret,f9,msgroll,still]
 *
 * playwright-core and Chromium as ui/test/browser-agent.js finds them.
 * Each check starts its own session and ends it with F3 (nothing is
 * confirmed, the database is not changed).
 */
const fs = require('fs');
const os = require('os');
const path = require('path');

function arg(name, dflt) {
  const i = process.argv.indexOf('--' + name);
  return i > 0 ? process.argv[i + 1] : dflt;
}
const URL = arg('url', 'http://127.0.0.1:8472').replace(/\/$/, '');
const ONLY = (arg('only', '') || '').split(',').filter(Boolean);

function loadPlaywright() {
  for (const t of [process.env.PLAYWRIGHT_CORE, 'playwright-core', '/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core'].filter(Boolean)) {
    try { return require(t); } catch (e) { /* next */ }
  }
  throw new Error('playwright-core not found: set PLAYWRIGHT_CORE');
}
function chromePath() {
  if (process.env.CHROME) return process.env.CHROME;
  const base = path.join(os.homedir(), '.cache/ms-playwright');
  const dirs = fs.existsSync(base) ? fs.readdirSync(base).filter((d) => /^chromium-\d+$/.test(d)).sort().reverse() : [];
  for (const d of dirs) {
    const p = path.join(base, d, 'chrome-linux64/chrome');
    if (fs.existsSync(p)) return p;
  }
  return undefined;
}

let browser;
const results = [];
function check(name, ok, detail) {
  results.push({ name, ok: !!ok, detail });
  console.log((ok ? 'PASS ' : 'FAIL ') + name + (detail ? '  ' + detail : ''));
}

async function open(lang) {
  const page = await browser.newPage({ viewport: { width: 1280, height: 800 } });
  page.__errors = [];
  page.on('pageerror', (e) => page.__errors.push(e.message));
  page.__puts = [];
  page.on('request', (r) => { if (r.method() === 'POST' && /\/api\/5250\/[^/]+\/put$/.test(r.url())) page.__puts.push(r.postData()); });
  await page.goto(URL + '/?program=TLLOADR&user=AIDEMO&lang=' + (lang || 'it'));
  await idle(page);
  return page;
}
async function idle(page) {
  await page.waitForFunction(() => {
    const a = document.getElementById('trk-app');
    const st = a && a.getAttribute('data-state');
    return (st === 'idle' || st === 'ended') && window.ArcoShell && !window.ArcoShell.state.busy;
  }, null, { timeout: 60000 });
  await page.waitForTimeout(400);
}
async function key(page, k) { await page.keyboard.press(k); await idle(page); }
async function toPool(page, trailer) {
  await page.fill('input[data-field="SSITE"]', 'MI1');
  await page.fill('input[data-field="SLINE"]', 'MI1-RM1');
  await key(page, 'Enter');
  if (trailer) {
    await key(page, 'F6');
    await page.fill('[data-window] input[data-idx="0"]', '1');
    await key(page, 'Enter');
  }
}
async function finish(page) {
  try {
    const st = await page.evaluate(() => window.ArcoShell.state);
    if (!st.ended) {
      if (await page.$('[data-window]')) await key(page, 'F12');
      await key(page, 'F3');
    }
  } finally {
    await page.close();
  }
}
const screenName = (page) => page.evaluate(() => { const e = document.querySelector('[data-screen]'); return e ? e.getAttribute('data-screen') : null; });

// ---------------------------------------------------------------- lock
async function lockCheck() {
  const page = await open('it');
  try {
    await toPool(page, true);
    await key(page, 'F9');
    const before = page.__puts.length;
    let failures = 2;
    let reads = 0;
    await page.route(/\/api\/ui\/[^/]+\/view$/, (route) => {
      reads++;
      if (failures > 0) { failures--; return route.abort('connectionfailed'); }
      return route.continue();
    });
    let sawReconnecting = false;
    let keyDisabled = false;
    let secondPressPosted = null;
    await page.keyboard.press('F10');
    // the first read fails: the UI says so and waits to read again
    await page.waitForFunction(() => document.getElementById('trk-app').getAttribute('data-state') === 'reconnecting', null, { timeout: 15000 });
    sawReconnecting = true;
    keyDisabled = await page.evaluate(() => [...document.querySelectorAll('#trk-fkeys button.trk-key')].every((b) => b.disabled));
    const putsDuring = page.__puts.length;
    // F10 again, from the keyboard and from its button
    await page.keyboard.press('F10');
    await page.evaluate(() => { const b = [...document.querySelectorAll('#trk-fkeys button.trk-key')].find((x) => /F10/.test(x.textContent)); if (b) b.click(); });
    await page.waitForTimeout(300);
    secondPressPosted = page.__puts.length - putsDuring;
    const msg = await page.evaluate(() => document.getElementById('trk-msg').textContent);
    await idle(page);
    await page.unroute(/\/api\/ui\/[^/]+\/view$/);
    const after = page.__puts.length - before;
    const scr = await screenName(page);
    check('lock: keys disabled while the screen is not current', keyDisabled);
    check('lock: a failed view read shows "reconnecting"', sawReconnecting && /Riconnessione in corso/.test(msg), msg.trim().slice(0, 80));
    check('lock: F10 pressed again (keyboard + button) posts nothing', secondPressPosted === 0, `${secondPressPosted} extra`);
    check('lock: one put in all, the read retried until it worked', after === 1 && reads >= 3, `puts ${after}, view reads ${reads}`);
    check('lock: the review appears after reconnecting', scr === 'REVIEW', scr);
    check('lock: no page errors', !page.__errors.length, page.__errors.join('; '));
    await key(page, 'F12');
  } finally {
    await finish(page);
  }
}

// ---------------------------------------------------------------- caret
async function caretRun(switchLang) {
  const page = await open('it');
  try {
    await page.fill('input[data-field="SSITE"]', 'MI1');
    const line = page.locator('input[data-field="SLINE"]');
    await line.click();
    await line.fill('MI1-RM1');
    await line.evaluate((e) => e.setSelectionRange(2, 2));
    let sel = null;
    if (switchLang) {
      await page.click('.arco-lang button[data-lang="en"]');
      await page.waitForTimeout(300);
      sel = await page.evaluate(() => { const a = document.activeElement; return { field: a.getAttribute('data-field'), start: a.selectionStart, end: a.selectionEnd, lang: document.documentElement.lang || '' }; });
    }
    await page.keyboard.press('Delete');
    const value = await line.inputValue();
    await key(page, 'Enter');
    return { post: page.__puts[page.__puts.length - 1], value, sel };
  } finally {
    await finish(page);
  }
}
async function caretCheck() {
  const plain = await caretRun(false);
  const switched = await caretRun(true);
  check('caret: focus and caret kept across IT -> EN', switched.sel && switched.sel.field === 'SLINE' && switched.sel.start === 2 && switched.sel.end === 2, JSON.stringify(switched.sel));
  check('caret: Delete edits the same character', switched.value === plain.value && plain.value === 'MI-RM1', `${plain.value} / ${switched.value}`);
  check('caret: the post is identical with and without the switch', switched.post === plain.post, `${plain.post} | ${switched.post}`);
}

// ---------------------------------------------------------------- f9
async function f9Check() {
  const page = await open('it');
  try {
    await toPool(page, true);
    // one shipment by hand first: the fill starts after its positions
    await page.fill('input[data-field="SOPT"] >> nth=0', '1');
    await key(page, 'Enter');
    await page.waitForTimeout(800);
    const pre = await page.evaluate(() => Number(document.querySelector('[data-pnshp]').getAttribute('data-pnshp')));
    const usedBefore = await page.evaluate(() => Number(document.querySelector('.trk-floor-card').getAttribute('data-used')));
    await key(page, 'F9');
    await page.waitForFunction(() => document.querySelector('[data-composition]'), null, { timeout: 15000 });
    await page.waitForTimeout(500);
    const s1 = await page.evaluate(() => {
      const a = document.querySelector('[data-added]');
      const fc = document.querySelector('.trk-floor-card');
      const fresh = [...fc.querySelectorAll('.is-new')].map((c) => ({ p: Number((c.title.match(/^#(\d+)/) || [])[1]), d: parseFloat(c.style.animationDelay) }));
      return {
        msg: document.getElementById('trk-msg').textContent, added: a && a.getAttribute('data-added'), skipped: a && a.getAttribute('data-skipped'),
        text: a && a.textContent, pnshp: Number(document.querySelector('[data-pnshp]').getAttribute('data-pnshp')), used: Number(fc.getAttribute('data-used')), fresh,
      };
    });
    const m = /(\d+) spedizioni aggiunte, (\d+) escluse/.exec(s1.msg) || [];
    check('f9: added / skipped are TLL0035\'s arguments', s1.added === m[1] && s1.skipped === m[2], `${s1.added}/${s1.skipped} vs "${s1.msg.trim()}"`);
    check('f9: PNSHP is the screen\'s draft count (hand-picked + added)', s1.pnshp === pre + Number(s1.added), `${pre} + ${s1.added} = ${s1.pnshp}`);
    const ps = s1.fresh.map((x) => x.p);
    const inOrder = s1.fresh.slice().sort((a, b) => a.p - b.p).every((x, i, arr) => i === 0 || x.d > arr[i - 1].d);
    check('f9: fill starts after the positions shown before', ps.length === s1.used - usedBefore && Math.min(...ps) === usedBefore + 1 && Math.max(...ps) === s1.used, `before ${usedBefore}, now ${s1.used}, fresh ${ps.length}`);
    check('f9: the new positions fill in sequence', inOrder);
    const puts = page.__puts.length;
    await page.click('.arco-lang button[data-lang="en"]');
    await page.waitForTimeout(800);
    const s2 = await page.evaluate(() => {
      const a = document.querySelector('[data-added]');
      const fc = document.querySelector('.trk-floor-card');
      return { added: a && a.getAttribute('data-added'), skipped: a && a.getAttribute('data-skipped'), text: a && a.textContent, used: Number(fc.getAttribute('data-used')), fresh: fc.querySelectorAll('.is-new').length, pnshp: Number(document.querySelector('[data-pnshp]').getAttribute('data-pnshp')) };
    });
    check('f9: both counts kept after IT -> EN', s2.added === s1.added && s2.skipped === s1.skipped && /added/.test(s2.text) && /skipped/.test(s2.text), s2.text);
    check('f9: the switch applies nothing again (no post, no new positions, same draft)', page.__puts.length === puts && s2.fresh === 0 && s2.used === s1.used && s2.pnshp === s1.pnshp);
    await key(page, 'Enter');
    const s3 = await page.evaluate(() => !!document.querySelector('[data-added]'));
    check('f9: the result is shown once (gone on the next screen)', !s3);
    check('f9: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
  }
}

// ---------------------------------------------------------------- msgroll
const firstShip = (page) => page.evaluate(() => { const r = document.querySelector('tr[data-ship]'); return r ? r.getAttribute('data-ship') : null; });
async function msgrollCheck() {
  const page = await open('it');
  try {
    await toPool(page, true);
    await key(page, 'F9');
    const msg = await page.evaluate(() => document.getElementById('trk-msg').textContent);
    const ship0 = await firstShip(page);
    await page.click('#trk-msg');
    const cur = await page.evaluate(() => ({ s: window.ArcoShell.state.cursor, marked: document.getElementById('trk-msg').classList.contains('is-cursor') }));
    check('msgroll: clicking TLL0035 puts the cursor on the message line', /TLL0035/.test(msg) && cur.s.row === 24 && cur.s.col === 2 && cur.marked, JSON.stringify(cur));
    const n = page.__puts.length;
    await key(page, 'PageDown');
    const posted = page.__puts.slice(n);
    const ship1 = await firstShip(page);
    const after = await page.evaluate(() => ({ screen: (document.querySelector('[data-screen]') || {}).getAttribute ? document.querySelector('[data-screen]').getAttribute('data-screen') : null, msg: document.getElementById('trk-msg').textContent }));
    check('msgroll: Page Down posts the message-line cursor', posted.length === 1 && posted[0] === 'crow=24&ccol=2&aid=245', posted.join(' | '));
    check('msgroll: the pool stays on the same page', after.screen === 'POOL' && ship1 === ship0, `${ship0} -> ${ship1}; ${after.msg.trim().slice(0, 80)}`);
    // the control: with the cursor in the pool, Page Down pages the pool
    await page.click('tr[data-ship] td.arco-code');
    await key(page, 'PageDown');
    const ship2 = await firstShip(page);
    const last = page.__puts[page.__puts.length - 1];
    check('msgroll: with the cursor in the pool, Page Down pages the pool', ship2 && ship2 !== ship0 && !/crow=24&/.test(last), `${ship0} -> ${ship2} (${last})`);
    check('msgroll: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
  }
}

// ---------------------------------------------------------------- still
async function stillCheck() {
  const page = await open('it');
  const held = [];
  const DRAFT = /\/api\/ui\/[^/]+\/data\/draft/;
  const tiles = () => page.evaluate(() => {
    const fc = document.querySelector('.trk-floor-card');
    const all = fc ? [...fc.querySelectorAll('[title^="#"]')] : [];
    const p = (c) => Number((c.title.match(/^#(\d+)/) || [])[1]);
    const occupied = all.filter((c) => /pallet/.test(c.title) && !/posto libero|free/.test(c.title));
    return {
      used: fc ? Number(fc.getAttribute('data-used')) : null,
      fresh: all.filter((c) => c.classList.contains('is-new')).map(p).sort((a, b) => a - b),
      moving: occupied.filter((c) => c.getAnimations().length).map(p),
      composition: (document.querySelector('.trk-pool') || { getAttribute: () => null }).getAttribute('data-composition'),
    };
  });
  const release = async () => { while (held.length) await held.shift().continue(); };
  try {
    await toPool(page, true);
    await page.fill('input[data-field="SOPT"] >> nth=0', '1');
    await key(page, 'Enter');
    await page.waitForFunction(() => document.querySelector('.trk-pool[data-composition]'), null, { timeout: 15000 });
    await page.waitForTimeout(1500);
    const start = await tiles();
    await page.route(DRAFT, (route) => { held.push(route); });
    await key(page, 'F9');
    await page.waitForTimeout(600);
    const during = await tiles();
    check('still: while the draft is read, the floor shows the counts with every tile still',
      held.length >= 1 && during.composition === null && during.used > start.used && during.fresh.length === 0 && during.moving.length === 0, JSON.stringify({ held: held.length, during }));
    await release();
    await page.waitForFunction(() => document.querySelector('.trk-pool[data-composition]'), null, { timeout: 15000 });
    const filled = await tiles();
    const want = [];
    for (let i = start.used + 1; i <= filled.used; i++) want.push(i);
    check('still: when the draft arrives, only the new positions fill in, once',
      JSON.stringify(filled.fresh) === JSON.stringify(want) && !filled.fresh.includes(1), `before ${start.used}, fresh ${filled.fresh[0]}..${filled.fresh[filled.fresh.length - 1]} (${filled.fresh.length})`);
    await page.waitForTimeout(2500);
    await page.click('.arco-lang button[data-lang="en"]');
    await page.waitForTimeout(400);
    const switching = await tiles();
    await release();
    await page.waitForFunction(() => document.querySelector('.trk-pool[data-composition]'), null, { timeout: 15000 });
    await page.waitForTimeout(300);
    const switched = await tiles();
    check('still: IT -> EN redraws the floor with no tile moving, before and after the draft',
      switching.fresh.length === 0 && switching.moving.length === 0 && switched.fresh.length === 0 && switched.moving.length === 0 && switched.used === filled.used,
      JSON.stringify({ switching: switching.fresh.length + '/' + switching.moving.length, switched: switched.fresh.length + '/' + switched.moving.length }));
    check('still: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await release();
    await page.unroute(DRAFT).catch(() => {});
    await finish(page);
  }
}

(async () => {
  const { chromium } = loadPlaywright();
  browser = await chromium.launch({ executablePath: chromePath() });
  try {
    const all = { lock: lockCheck, caret: caretCheck, f9: f9Check, msgroll: msgrollCheck, still: stillCheck };
    for (const [name, fn] of Object.entries(all)) {
      if (ONLY.length && !ONLY.includes(name)) continue;
      try { await fn(); } catch (e) { check(name + ': ran to the end', false, e.message.split('\n')[0]); }
    }
  } finally {
    await browser.close();
  }
  const failed = results.filter((r) => !r.ok).length;
  console.log(`${results.length - failed}/${results.length} checks passed`);
  process.exit(failed ? 1 : 0);
})();
