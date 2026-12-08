'use strict';
/*
 * Browser agent for the parity replay through the branded UI
 * (ui/test/browser-parity.py).  Drives one headless Chromium page the way an
 * operator does: clicks a field, selects its text and types the value,
 * moves the 5250 cursor with the arrow keys, presses the key on the
 * keyboard or clicks its button in the function-key bar.  Nothing is posted
 * to the server except by the UI itself.
 *
 * Protocol: one JSON object per line on stdin, one JSON answer per line on
 * stdout.
 *   {"cmd":"open","url":"http://127.0.0.1:8472/?program=TLLOADR&library=L&user=U"}
 *        -> {"ok":true,"session":"...","state":"idle"}
 *   {"cmd":"act","fields":[[idx,"value"],...],"crow":9,"ccol":2,"aid":241,"click":true}
 *        -> {"ok":true,"posted":"0=1&crow=9&ccol=2&aid=241","state":"idle"|"ended","how":"click"|"keyboard"}
 *   {"cmd":"shot","path":"/tmp/x.png"}  -> {"ok":true}
 *   {"cmd":"close"}                     -> {"ok":true}
 *   {"cmd":"quit"}
 *
 * playwright-core comes from PLAYWRIGHT_CORE (a directory) or the normal
 * module resolution; Chromium from CHROME or the newest
 * ~/.cache/ms-playwright/chromium-*.
 */
const fs = require('fs');
const os = require('os');
const path = require('path');
const readline = require('readline');

function loadPlaywright() {
  const tries = [process.env.PLAYWRIGHT_CORE, 'playwright-core', '/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core'].filter(Boolean);
  for (const t of tries) {
    try { return require(t); } catch (e) { /* next */ }
  }
  throw new Error('playwright-core not found: set PLAYWRIGHT_CORE');
}
function chromePath() {
  if (process.env.CHROME) return process.env.CHROME;
  const base = path.join(os.homedir(), '.cache/ms-playwright');
  const dirs = fs.existsSync(base) ? fs.readdirSync(base).filter((d) => /^chromium-\d+$/.test(d)).sort() : [];
  for (const d of dirs.reverse()) {
    const p = path.join(base, d, 'chrome-linux64/chrome');
    if (fs.existsSync(p)) return p;
  }
  return undefined;
}

const KEYS = { 241: 'Enter', 244: 'PageUp', 245: 'PageDown' };
for (let i = 1; i <= 12; i++) KEYS[48 + i] = 'F' + i;
for (let i = 13; i <= 24; i++) KEYS[164 + i] = 'F' + i;

let browser = null;
let page = null;
const consoleErrors = [];

// The next screen can take a record wait (WAITRCD, 60 s) plus the round trip:
// wait as long as the harness's Node.js transport does (120 s).
async function idle(timeout) {
  await page.waitForFunction(() => {
    const a = document.getElementById('trk-app');
    const st = a && a.getAttribute('data-state');
    return (st === 'idle' || st === 'ended') && window.ArcoShell && !window.ArcoShell.state.busy;
  }, null, { timeout: timeout || 120000 });
}

async function state() {
  return page.evaluate(() => ({ s: window.ArcoShell.state, app: document.getElementById('trk-app').getAttribute('data-state') }));
}

async function cursor() {
  return page.evaluate(() => {
    const c = document.getElementById('trk-cursor');
    return { row: Number(c.getAttribute('data-row')), col: Number(c.getAttribute('data-col')) };
  });
}

async function open(cmd) {
  if (!browser) {
    const pw = loadPlaywright();
    browser = await pw.chromium.launch({ executablePath: chromePath() });
  }
  if (page) await page.close().catch(() => {});
  page = await browser.newPage({ viewport: { width: cmd.width || 1280, height: cmd.height || 800 }, reducedMotion: cmd.reducedMotion ? 'reduce' : 'no-preference' });
  page.on('pageerror', (e) => consoleErrors.push('pageerror: ' + e.message));
  page.on('console', (m) => { if (m.type() === 'error') consoleErrors.push('console: ' + m.text()); });
  // a failed response names its request, which the console line does not
  const tag = cmd.tag ? cmd.tag + ' ' : '';
  page.on('response', (r) => {
    if (r.status() < 500) return;
    let where = r.url();
    try { const u = new URL(r.url()); where = u.pathname + u.search; } catch (e) { /* keep the url */ }
    consoleErrors.push(`response: ${tag}HTTP ${r.status()} ${r.request().method()} ${where}`);
  });
  await page.goto(cmd.url);
  await page.waitForFunction(() => { const a = document.getElementById('trk-app'); return a && a.getAttribute('data-session'); }, null, { timeout: 60000 });
  await idle();
  const st = await state();
  return { session: st.s.session, state: st.app, pending: st.s.pending };
}

async function act(cmd) {
  await idle();
  const before = (await state()).s.posts.length;
  // 1. the fields: click, select what is there, type the new value
  for (const [idx, value] of cmd.fields || []) {
    const sel = `input[data-idx="${idx}"]`;
    const loc = page.locator(sel);
    if (await loc.count() !== 1) throw new Error(`input field idx ${idx} is not on the page (${await loc.count()})`);
    await loc.click();
    await page.keyboard.press('Control+A');
    if (value === '') await page.keyboard.press('Backspace');
    else await page.keyboard.type(value);
    const v = await loc.inputValue();
    if (v !== value) throw new Error(`field idx ${idx}: typed ${JSON.stringify(value)}, field holds ${JSON.stringify(v)}`);
  }
  // 2. the cursor: arrow keys to the posted position
  if (cmd.crow && cmd.ccol) {
    for (let guard = 0; guard < 4; guard++) {
      const c = await cursor();
      const dr = cmd.crow - c.row;
      const dc = cmd.ccol - c.col;
      if (!dr && !dc) break;
      for (let i = 0; i < Math.abs(dr); i++) await page.keyboard.press(dr > 0 ? 'ArrowDown' : 'ArrowUp');
      for (let i = 0; i < Math.abs(dc); i++) await page.keyboard.press(dc > 0 ? 'ArrowRight' : 'ArrowLeft');
    }
    const c = await cursor();
    if (c.row !== cmd.crow || c.col !== cmd.ccol) throw new Error(`cursor at ${c.row}/${c.col}, wanted ${cmd.crow}/${cmd.ccol}`);
  }
  // 3. the key: its button in the function-key bar when there is one, else the keyboard
  const key = KEYS[cmd.aid];
  if (!key) throw new Error('no key for aid ' + cmd.aid);
  let how = 'keyboard';
  const btn = page.locator(`#trk-fkeys button[data-key="${key}"]:not([disabled])`);
  if (cmd.click && await btn.count() === 1) {
    await btn.click();
    how = 'click';
  } else {
    const n = Number(key.slice(1));
    if (/^F\d+$/.test(key) && n > 12) await page.keyboard.press('Shift+F' + (n - 12));
    else await page.keyboard.press(key);
  }
  await page.waitForFunction((b) => window.ArcoShell.state.posts.length > b, before, { timeout: 30000 });
  await idle();
  const st = await state();
  return { posted: st.s.posts[st.s.posts.length - 1], state: st.app, pending: st.s.pending, how };
}

async function handle(cmd) {
  switch (cmd.cmd) {
    case 'open': return open(cmd);
    case 'act': return act(cmd);
    case 'shot': await page.screenshot({ path: cmd.path, fullPage: !!cmd.fullPage }); return {};
    case 'eval': return { value: await page.evaluate(cmd.expr) };
    case 'close': if (page) { await page.close().catch(() => {}); page = null; } return {};
    case 'errors': return { errors: consoleErrors.splice(0) };
    default: throw new Error('unknown command ' + cmd.cmd);
  }
}

const rl = readline.createInterface({ input: process.stdin });
let chain = Promise.resolve();
rl.on('line', (line) => {
  chain = chain.then(async () => {
    let cmd;
    try { cmd = JSON.parse(line); } catch (e) { process.stdout.write(JSON.stringify({ ok: false, error: 'bad json' }) + '\n'); return; }
    if (cmd.cmd === 'quit') {
      if (browser) await browser.close().catch(() => {});
      process.stdout.write(JSON.stringify({ ok: true }) + '\n');
      process.exit(0);
    }
    try {
      const r = await handle(cmd);
      process.stdout.write(JSON.stringify(Object.assign({ ok: true }, r)) + '\n');
    } catch (e) {
      process.stdout.write(JSON.stringify({ ok: false, error: String(e && e.message || e).split('\n')[0] }) + '\n');
    }
  });
});
rl.on('close', () => { chain.then(() => (browser ? browser.close() : null)).then(() => process.exit(0)); });
