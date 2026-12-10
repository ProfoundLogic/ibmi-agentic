#!/usr/bin/env node
'use strict';
/*
 * Geometry check of the launcher screens of options 14 and 15 (TLLOADND,
 * TLDEPTND): the iframe fills the browser window from the launcher bar down
 * to the bottom edge, the page around it never scrolls, and the branded UI
 * inside fills the iframe with its F-key bar at the bottom.
 *
 * Runs headless Chromium against the proxy emulator (tools/proxy-emulator.js)
 * with the page layout of the real Genie skins (skin=pls, skin=classic, as
 * measured on IDEV), at 1280x720, 1366x768, 1920x1080, 2560x1440, 1024x768
 * and 768x900, plus the window that leaves the iframe exactly its 480 px
 * minimum, a smaller one, live resizes (the window, and dev tools opening
 * and closing at the bottom), the widths where a page scrollbar wraps the
 * launcher heading (1280x720 resized to 760x812 and to 685x812), a 280x800
 * pane, and the Retry panel showing and going away again.  Scrollbars are visible (classic, not overlay; Playwright hides
 * them unless told otherwise), so a horizontal page scrollbar would show.
 *
 * Every check, at every size and skin:
 *   - the iframe's bottom edge is the window's bottom edge (+-4 px), or the
 *     iframe is exactly 480 px high in a window too small for that;
 *   - nothing around the launcher scrolls, down or across (the document,
 *     unless the skin has turned its scrolling off, and every scrolling
 *     ancestor);
 *   - the launcher bar is above the iframe, at the top of the window, and
 *     fits its width (nothing in it pushed out or clipped);
 *   - inside the iframe: the shell is exactly the iframe's height, the
 *     F-key bar's bottom edge is the iframe's bottom edge (+-1 px) and the
 *     iframe's own document does not scroll.
 *
 * Read-only: the launchers open the first screen of each program and close
 * it again; with --shots the Load Builder goes as far as the pool with
 * automatic fill (in the program's memory, nothing confirmed) and the
 * Departure Board shows its first page.  Nothing is written to the data.
 *
 *   node tools/proxy-emulator.js --port 8479 --remap 8472:8473 &   (a second server on 8473)
 *   node tools/launcher-fit-check.js --lib LIB [--emulator http://127.0.0.1:8479]
 *        [--shots ui/docs] [--skins pls,classic] [--screens tlloadnd,tldeptnd]
 *   node tools/launcher-fit-check.js --stub      no trklog server: the iframe gets a
 *                                                small full-height page (used by npm test)
 *
 * playwright-core and a Chromium: PLAYWRIGHT_CORE=/path/to/playwright-core,
 * CHROME_PATH or CHROME=/path/to/chrome (defaults: playwright-core on the
 * module path, the newest ~/.cache/ms-playwright/chromium-*).
 * Exit code 0 when every check passes, 1 otherwise, 2 for bad arguments.
 */
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const STUB = args.includes('--stub');
const EMU = opt('--emulator', 'http://127.0.0.1:8479').replace(/\/$/, '');
const LIB = String(opt('--lib', STUB ? 'STUBLIB' : '')).toUpperCase();
const SHOTS = opt('--shots', '');
const SKINS = opt('--skins', 'pls,classic').split(',');
const SCREENS = opt('--screens', 'tlloadnd,tldeptnd').split(',');
const SIZES = [[1280, 720], [1366, 768], [1920, 1080], [2560, 1440], [1024, 768], [768, 900]];
const TOL = 4;
const MIN_HEIGHT = 480;
if (!LIB) { console.error('--lib LIB (the data library the launchers name) or --stub'); process.exit(2); }
if (LIB === 'AIDEMOBASE') { console.error('refusing AIDEMOBASE'); process.exit(2); }

function playwright() {
  for (const t of [process.env.PLAYWRIGHT_CORE, 'playwright-core', '/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core'].filter(Boolean)) {
    try { return require(t); } catch (e) { /* next */ }
  }
  return null;
}
function chrome() {
  if (process.env.CHROME_PATH) return process.env.CHROME_PATH;
  if (process.env.CHROME) return process.env.CHROME;
  const base = path.join(os.homedir(), '.cache/ms-playwright');
  const dirs = fs.existsSync(base) ? fs.readdirSync(base).filter((d) => /^chromium-\d+$/.test(d)).sort().reverse() : [];
  for (const d of dirs) { const p = path.join(base, d, 'chrome-linux64/chrome'); if (fs.existsSync(p)) return p; }
  return undefined;
}

// the iframe's page in --stub mode: a shell as tall as its window, F-key bar at the bottom
const STUB_PAGE = `<!doctype html><html><head><meta charset="utf-8"><style>
html, body { margin: 0; height: 100%; }
#trk-app { display: grid; grid-template-rows: auto minmax(0, 1fr) auto; height: 100vh; min-height: 420px; overflow: hidden; font: 14px sans-serif; }
header { padding: 12px; background: #fff; border-bottom: 1px solid #ccc; }
main { overflow: auto; padding: 12px; } main div { height: 1500px; background: linear-gradient(#e8f4fb, #fff); }
.trk-footer { padding: 8px 12px; background: #f1f4f8; border-top: 1px solid #ccc; }
</style></head><body><div id="trk-app" data-state="idle"><header>stub</header><main id="trk-main"><div></div></main>
<footer class="trk-footer">F3=Fine</footer></div></body></html>`;

const results = [];
function check(name, ok, detail) {
  results.push({ name, ok, detail });
  console.log(`${ok ? 'PASS' : 'FAIL'} ${name}${detail ? ' - ' + detail : ''}`);
}

async function outer(page, rootSel) {
  return page.evaluate((rootSel) => {
    const root = document.querySelector(rootSel);
    const f = root && root.querySelector('iframe:not([hidden])');
    const bar = root && root.querySelector('.tlnd-bar, .tdn-head');
    const list = [];
    for (let e = root; e && e !== document.body && e !== document.documentElement; e = e.parentElement) {
      const oy = getComputedStyle(e).overflowY;
      if (oy === 'auto' || oy === 'scroll') list.push({ who: e.id || e.className, over: e.scrollHeight - e.clientHeight, across: getComputedStyle(e).overflowX === 'hidden' ? 0 : e.scrollWidth - e.clientWidth });
    }
    const html = getComputedStyle(document.documentElement).overflowY;
    const view = html === 'visible' ? getComputedStyle(document.body).overflowY : html;
    if (view !== 'hidden' && view !== 'clip') list.push({ who: 'document', over: document.scrollingElement.scrollHeight - document.scrollingElement.clientHeight, across: document.scrollingElement.scrollWidth - document.scrollingElement.clientWidth });
    const r = f ? f.getBoundingClientRect() : null;
    const b = bar ? bar.getBoundingClientRect() : null;
    // the widest right edge inside the bar, and the bar's own overflow
    let right = 0;
    if (bar) for (const e of bar.querySelectorAll('*')) { const x = e.getBoundingClientRect(); if (x.width) right = Math.max(right, x.right); }
    return {
      vh: innerHeight, vw: innerWidth,
      frame: r ? { top: r.top, bottom: r.bottom, h: r.height } : null,
      bar: b ? { top: b.top, bottom: b.bottom, right: b.right, contentRight: right, across: bar.scrollWidth - bar.clientWidth } : null,
      scrollers: list,
    };
  }, rootSel);
}

async function inner(page) {
  const fr = page.frames().find((f) => f !== page.mainFrame() && /[?&]program=/.test(f.url()));
  if (!fr) return null;
  try {
    await fr.waitForSelector('.trk-footer', { timeout: 30000 });
    return await fr.evaluate(() => {
      const app = document.getElementById('trk-app').getBoundingClientRect();
      const ft = document.querySelector('.trk-footer').getBoundingClientRect();
      const se = document.scrollingElement;
      return { ih: innerHeight, app: app.height, footerBottom: ft.bottom, docOver: se.scrollHeight - se.clientHeight };
    });
  } catch (e) { return { error: e.message }; }
}

async function settle(page) {
  await page.evaluate(() => new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r))));
  await page.waitForTimeout(350);
}

async function assertFit(page, rootSel, label, wantInner) {
  await settle(page);
  const g = await outer(page, rootSel);
  if (!g.frame) { check(`${label}: iframe shown`, false, 'no iframe'); return g; }
  const tiny = g.vh - g.frame.top < MIN_HEIGHT;
  if (tiny) check(`${label}: minimum height`, Math.abs(g.frame.h - MIN_HEIGHT) <= 1, `iframe ${g.frame.h.toFixed(0)} px in a ${g.vh} px window`);
  else check(`${label}: iframe bottom = window bottom`, Math.abs(g.frame.bottom - g.vh) <= TOL, `bottom ${g.frame.bottom.toFixed(1)}, window ${g.vh}, height ${g.frame.h.toFixed(0)}`);
  if (!tiny) {
    const worst = g.scrollers.reduce((m, s) => (s.over > m.over ? s : m), { who: '-', over: 0 });
    const wide = g.scrollers.reduce((m, s) => (s.across > m.across ? s : m), { who: '-', across: 0 });
    check(`${label}: no outer scroll`, worst.over <= 0 && wide.across <= 0,
      worst.over > 0 ? `${worst.who} overflows down by ${worst.over} px` : wide.across > 0 ? `${wide.who} overflows across by ${wide.across} px` : `${g.scrollers.length} scroller(s) checked, down and across`);
  }
  check(`${label}: launcher bar on top`, g.bar && g.bar.top >= 0 && g.bar.top < 40 && g.bar.bottom <= g.frame.top + 0.5, g.bar ? `bar ${g.bar.top.toFixed(0)}-${g.bar.bottom.toFixed(0)}, iframe from ${g.frame.top.toFixed(0)}` : 'no bar');
  if (g.bar) {
    check(`${label}: launcher bar fits its width`, g.bar.across <= 0 && g.bar.contentRight <= g.bar.right + 0.5 && g.bar.right <= g.vw,
      `bar right ${g.bar.right.toFixed(1)}, content right ${g.bar.contentRight.toFixed(1)}, bar overflow ${g.bar.across}, window ${g.vw}`);
  }
  if (wantInner) {
    const i = await inner(page);
    if (!i || i.error) check(`${label}: inside the iframe`, false, i ? i.error : 'frame not found');
    else {
      check(`${label}: F-key bar at the iframe bottom`, Math.abs(i.footerBottom - i.ih) <= 1 && Math.abs(i.app - i.ih) <= 1 && i.docOver <= 0,
        `footer bottom ${i.footerBottom.toFixed(1)}, iframe window ${i.ih}, shell ${i.app.toFixed(0)}, inner overflow ${i.docOver}`);
    }
  }
  return g;
}

// the narrowest window width (at height h) at which the launcher heading is
// still on one line, found by bisection; just above it a 15 px page
// scrollbar is enough to wrap the heading
async function wrapWidth(page, rootSel, h) {
  const barHeight = () => page.evaluate((s) => document.querySelector(s).querySelector('.tlnd-bar, .tdn-head').getBoundingClientRect().height, rootSel);
  await page.setViewportSize({ width: 1600, height: h });
  await settle(page);
  const one = await barHeight();
  let lo = 300; let hi = 1600;
  while (hi - lo > 1) {
    const mid = Math.floor((lo + hi) / 2);
    await page.setViewportSize({ width: mid, height: h });
    await settle(page);
    if (await barHeight() > one + 1) lo = mid; else hi = mid;
  }
  return hi;
}

async function openLauncher(ctx, skin, screen) {
  const page = await ctx.newPage();
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) errors.push(m.text()); });
  await page.goto(`${EMU}/tasks/fitcheck/genie?datalib=${encodeURIComponent(LIB)}&usrprf=AIDEMO&screen=${screen}&skin=${skin}`);
  const rootSel = screen === 'tlloadnd' ? '#tlnd-root' : '#tdn-root';
  await page.waitForSelector(`${rootSel} iframe:not([hidden])`, { timeout: 30000 });
  return { page, rootSel, errors };
}

// the program's frame may not be attached yet when the launcher has rendered
async function programFrame(page, program) {
  const re = new RegExp(`[?&]program=${program}\\b`);
  for (let i = 0; i < 300; i++) {
    const fr = page.frames().find((f) => re.test(f.url()));
    if (fr) return fr;
    await page.waitForTimeout(100);
  }
  throw new Error(`the ${program} frame never appeared`);
}

// Load Builder: header -> pool -> trailer -> automatic fill (no F10, nothing written)
async function tourLoadBuilder(page) {
  const fr = await programFrame(page, 'TLLOADR');
  const idle = () => fr.waitForFunction(() => { const a = document.getElementById('trk-app'); return a && ['idle', 'ended'].includes(a.getAttribute('data-state')) && !window.ArcoShell.state.busy; }, null, { timeout: 60000 });
  const key = async (k) => { await fr.page().keyboard.press(k); await idle(); };
  const type = async (sel, v) => { await fr.click(sel); await fr.page().keyboard.press('Control+A'); await fr.page().keyboard.type(v); };
  await idle();
  await type('input[data-field="SSITE"]', 'MI1');
  await type('input[data-field="SLINE"]', 'MI1-RM1');
  await fr.focus('input[data-field="SSITE"]');
  await key('Enter');
  await key('F6');
  await type('[data-window] input[data-idx="0"]', '1');
  await key('Enter');
  await key('F9');
  await page.waitForTimeout(900);
}

async function boardReady(page) {
  const fr = await programFrame(page, 'TLDEPTR');
  await fr.waitForFunction(() => { const a = document.getElementById('trk-app'); return a && a.getAttribute('data-state') === 'idle' && document.querySelector('.trk-departures'); }, null, { timeout: 60000 });
  await page.waitForTimeout(900);
}

(async () => {
  const pw = playwright();
  if (!pw) { console.log('SKIP playwright-core not found (set PLAYWRIGHT_CORE)'); process.exit(STUB ? 0 : 2); }
  // visible scrollbars, as on a desktop browser (Playwright passes --hide-scrollbars)
  const browser = await pw.chromium.launch({ executablePath: chrome(), ignoreDefaultArgs: ['--hide-scrollbars'] });
  let down = false;
  const newCtx = async (w, h) => {
    const ctx = await browser.newContext({ viewport: { width: w, height: h }, reducedMotion: 'reduce' });
    // the Retry panel: the proxy answers 502 while "down"
    await ctx.route('**/vscode/proxy/8472/**', async (route) => {
      const u = new URL(route.request().url());
      if (down) return route.fulfill({ status: 502, contentType: 'text/plain', body: 'Bad Gateway' });
      if (!STUB) return route.continue();
      if (/\/api\/health$/.test(u.pathname)) return route.fulfill({ status: 200, contentType: 'application/json', body: JSON.stringify({ ok: true, app: 'trklog-node', port: 8472, library: LIB }) });
      return route.fulfill({ status: 200, contentType: 'text/html', body: STUB_PAGE });
    });
    return ctx;
  };
  try {
    for (const skin of SKINS) {
      for (const screen of SCREENS) {
        const tag = `${skin} ${screen}`;
        // the fixed sizes, in one window resized live from one to the next
        const ctx = await newCtx(SIZES[0][0], SIZES[0][1]);
        const L = await openLauncher(ctx, skin, screen);
        for (const [w, h] of SIZES) {
          await L.page.setViewportSize({ width: w, height: h });
          await assertFit(L.page, L.rootSel, `${tag} ${w}x${h}`, true);
        }
        // the widths where Classic's page scrollbar (15 px) wraps the launcher
        // heading: 1280x720 resized straight to each of them, then a narrow pane
        const wrapAt = await wrapWidth(L.page, L.rootSel, 812);
        for (const [w, h] of [[wrapAt + 7, 812], [760, 812], [685, 812], [280, 800]]) {
          await L.page.setViewportSize({ width: 1280, height: 720 });
          await settle(L.page);
          await L.page.setViewportSize({ width: w, height: h });
          await assertFit(L.page, L.rootSel, `${tag} 1280x720 -> ${w}x${h}`, true);
        }
        // dev tools docked at the bottom: open (the window loses 380 px), then closed again
        await L.page.setViewportSize({ width: 1920, height: 1080 });
        await settle(L.page);
        await L.page.setViewportSize({ width: 1920, height: 700 });
        await assertFit(L.page, L.rootSel, `${tag} dev tools open (1920x700)`, true);
        await L.page.setViewportSize({ width: 1920, height: 1080 });
        await assertFit(L.page, L.rootSel, `${tag} dev tools closed (1920x1080)`, true);
        // the window that leaves the iframe exactly its 480 px minimum: still
        // no outer scroll (Classic's body margin taken back as well)
        await L.page.setViewportSize({ width: 1280, height: 720 });
        await settle(L.page);
        const top = (await outer(L.page, L.rootSel)).frame.top;
        const edge = Math.ceil(top) + MIN_HEIGHT;
        await L.page.setViewportSize({ width: 1280, height: edge });
        const g = await assertFit(L.page, L.rootSel, `${tag} 1280x${edge} (exactly the minimum)`, true);
        check(`${tag} 1280x${edge}: iframe is the 480 px minimum`, g.frame && Math.abs(g.frame.h - MIN_HEIGHT) <= 1, g.frame ? `iframe ${g.frame.h.toFixed(1)} px` : 'no iframe');
        // a very small window: the 480 px minimum, the page may scroll then
        await L.page.setViewportSize({ width: 1280, height: 420 });
        await assertFit(L.page, L.rootSel, `${tag} 1280x420`, false);
        await L.page.setViewportSize({ width: 1280, height: 720 });
        await assertFit(L.page, L.rootSel, `${tag} back to 1280x720`, true);
        // the Retry panel shows (server down) and goes away again (Retry)
        down = true;
        await L.page.evaluate((s) => (s === 'tlloadnd' ? window.tlndRetry() : window.tdnRetry()), screen);
        await L.page.waitForSelector(screen === 'tlloadnd' ? '#tlnd-actions:not([style*="none"])' : '#tdn-down:not([hidden])', { timeout: 15000 });
        await settle(L.page);
        const panel = await outer(L.page, L.rootSel);
        const over = panel.scrollers.reduce((m, s) => Math.max(m, s.over), 0);
        check(`${tag} Retry panel: no outer scroll, no iframe`, over <= 0 && !panel.frame, `overflow ${over}, iframe ${panel.frame ? 'shown' : 'gone'}`);
        down = false;
        await L.page.evaluate((s) => (s === 'tlloadnd' ? window.tlndRetry() : window.tdnRetry()), screen);
        await L.page.waitForSelector(`${L.rootSel} iframe:not([hidden])`, { timeout: 30000 });
        await assertFit(L.page, L.rootSel, `${tag} after Retry`, true);
        check(`${tag} no page errors`, L.errors.length === 0, L.errors.slice(0, 3).join(' | '));
        await ctx.close();
      }
    }
    // screenshots on the default skin, with the real screens behind them
    if (SHOTS && !STUB) {
      fs.mkdirSync(SHOTS, { recursive: true });
      for (const screen of SCREENS) {
        for (const [w, h] of [[1920, 1080], [1280, 720]]) {
          const ctx = await newCtx(w, h);
          const L = await openLauncher(ctx, 'pls', screen);
          if (screen === 'tlloadnd') await tourLoadBuilder(L.page); else await boardReady(L.page);
          await assertFit(L.page, L.rootSel, `screenshot ${screen} ${w}x${h}`, true);
          const file = path.join(SHOTS, `30-launcher-${screen === 'tlloadnd' ? 'load-builder' : 'board'}-${w}x${h}.png`);
          await L.page.screenshot({ path: file });
          console.log(`wrote ${file}`);
          await ctx.close();
        }
      }
    }
  } finally {
    await browser.close();
  }
  const failed = results.filter((r) => !r.ok);
  console.log(`${results.length - failed.length} of ${results.length} checks passed`);
  process.exit(failed.length ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(1); });
