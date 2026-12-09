#!/usr/bin/env node
'use strict';
/*
 * The "after" screenshots of the showcase: replays the presenter script's
 * main path in the Arco-branded UI (the Node.js editions, options 14 and 15)
 * with exactly the posts the RPG run recorded (captures/rpg-path.json, from
 * tools/run-rpg-path.py), and at every step marked "shot" takes the screen in
 * Italian, switches the UI to English with its header switch, takes it again
 * and switches back.  The switch keeps typed values, modified tags and the
 * cursor, so the next post is unchanged: each post the UI makes is compared
 * with the RPG's post (same fields, values, cursor and AID) and any
 * difference stops the run.
 *
 *   PLAYWRIGHT_CORE=<dir>/playwright-core [CHROME=<chrome>] \
 *   node trklog/docs/showcase/tools/capture-after.js [--url http://127.0.0.1:8472] \
 *        [--lib LIB] [--user AIDEMO] [--out trklog/docs/showcase/captures/after] [--width 1440 --height 900]
 *
 * The library must be IBMI_BUILD_LIBRARY (a different --lib is refused, as
 * nothing is reset outside the task library).  The data is reset to the seed
 * before the run and after it
 * (trklog/tools/reset-trklog.sh).  The run confirms and schedules trips, as the
 * presenter script does.  The boxes of the UI's panels at every moment go to
 * captures/after/regions.json, cut to what is really on screen (the viewport and
 * any panel that scrolls), so the page can crop a panel and set it next
 * to the 5250 field it comes from.  Screens are kept as WebP at quality 0.92 (encoded
 * by Chromium), about half the size of PNG; the page generator re-encodes
 * them at its own quality.
 */
const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const HERE = __dirname;
const ROOT = path.resolve(HERE, '../../../..');
const URL0 = opt('--url', 'http://127.0.0.1:8472');
// the run resets trklog data: only ever in the task library named by IBMI_BUILD_LIBRARY
const TASKLIB = (process.env.IBMI_BUILD_LIBRARY || '').trim().toUpperCase();
const LIB = (opt('--lib', TASKLIB) || '').trim().toUpperCase();
const USER = (opt('--user', 'AIDEMO')).toUpperCase();
const OUT = path.resolve(opt('--out', path.join(HERE, '../captures/after')));
const W = Number(opt('--width', 1440));
const H = Number(opt('--height', 900));
const SETTLE = Number(opt('--settle', 2800));
const KEEP_Q = 0.92;
/** Panels whose box is recorded at every moment, so the page can point at them (captures/after/regions.json). */
const REGIONS = ['.trk-insight', '.trk-gauges', '.trk-gauge', '.trk-cap-card', '.trk-map-card', '.trk-floor-card', '.trk-tl-card',
  '.trk-rings-card', '.trk-ring', '.trk-promise-card', '.trk-est-card', '.trk-result-card', '.trk-pool-card', '.trk-checks-card',
  '.trk-detail-card', '.trk-form-card', '.trk-dialog', '.trk-board-table', '.trk-departures', '.trk-db-grid', '.arco-countdown',
  '.arco-timeline', '.arco-floor', '.arco-msg', '.trk-warn', '.trk-route-band', '.trk-rings',
  '.trk-pool-table tbody tr', '.trk-board-table tbody tr', '.trk-dialog tbody tr', '#trk-fkeys'];
if (!TASKLIB || TASKLIB === 'AIDEMOBASE') { console.error('IBMI_BUILD_LIBRARY must name the task library; the run resets trklog data there'); process.exit(2); }
if (LIB !== TASKLIB) { console.error(`--lib ${LIB} is not IBMI_BUILD_LIBRARY (${TASKLIB}): refusing to reset another library's data`); process.exit(2); }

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
const reset = () => execFileSync(path.join(ROOT, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: 'inherit' });

const KEYS = { 241: 'Enter', 244: 'PageUp', 245: 'PageDown' };
for (let i = 1; i <= 12; i++) KEYS[48 + i] = 'F' + i;

/** A post as {fields:[[idx,value]], crow, ccol, aid}. */
function parsePost(p) {
  const q = new URLSearchParams(p);
  const out = { fields: [], crow: 0, ccol: 0, aid: 0 };
  for (const [k, v] of q) {
    if (k === 'crow') out.crow = Number(v);
    else if (k === 'ccol') out.ccol = Number(v);
    else if (k === 'aid') out.aid = Number(v);
    else out.fields.push([Number(k), v]);
  }
  return out;
}
const canon = (p) => { const x = parsePost(p); x.fields.sort((a, b) => a[0] - b[0]); return JSON.stringify(x); };

(async () => {
  const rec = JSON.parse(fs.readFileSync(path.join(HERE, '../captures/rpg-path.json'), 'utf8'));
  fs.mkdirSync(OUT, { recursive: true });
  const browser = await playwright().chromium.launch({ executablePath: chrome() });
  const enc = await browser.newPage();
  /** Write a screenshot as WebP, encoded by Chromium's canvas. */
  const save = async (buf, file) => {
    const url = await enc.evaluate(async ({ src, q }) => {
      const img = new Image(); img.src = src; await img.decode();
      const cv = document.createElement('canvas'); cv.width = img.naturalWidth; cv.height = img.naturalHeight;
      cv.getContext('2d').drawImage(img, 0, 0);
      return cv.toDataURL('image/webp', q);
    }, { src: 'data:image/png;base64,' + buf.toString('base64'), q: KEEP_Q });
    if (!url.startsWith('data:image/webp;base64,')) throw new Error('Chromium did not encode WebP');
    fs.writeFileSync(file, Buffer.from(url.slice(23), 'base64'));
  };
  const errors = [];
  const written = [];
  const regions = {};
  /** Boxes (viewport px, the screenshot's own coordinates) of every visible REGIONS match, with its class and first words. */
  const measure = () => page0.evaluate((sels) => {
    const out = {};
    for (const s of sels) {
      const list = [];
      for (const e of document.querySelectorAll(s)) {
        const r = e.getBoundingClientRect();
        if (r.width < 4 || r.height < 4) continue;
        // what is actually on screen: the box cut by the viewport and by every ancestor that clips or scrolls
        let x0 = Math.max(r.left, 0); let y0 = Math.max(r.top, 0); let x1 = Math.min(r.right, innerWidth); let y1 = Math.min(r.bottom, innerHeight);
        for (let a = e.parentElement; a && a !== document.documentElement; a = a.parentElement) {
          const cs = getComputedStyle(a);
          if (cs.overflowX === 'visible' && cs.overflowY === 'visible') continue;
          const q = a.getBoundingClientRect();
          x0 = Math.max(x0, q.left); y0 = Math.max(y0, q.top); x1 = Math.min(x1, q.right); y1 = Math.min(y1, q.bottom);
        }
        if (x1 - x0 < 4 || y1 - y0 < 4) continue;
        list.push({ x: Math.round(x0), y: Math.round(y0), w: Math.round(x1 - x0), h: Math.round(y1 - y0),
          cut: +(1 - ((x1 - x0) * (y1 - y0)) / (r.width * r.height)).toFixed(3),
          cls: String(e.className || ''), text: (e.innerText || '').replace(/\s+/g, ' ').trim().slice(0, 80) });
        if (list.length >= 14) break;
      }
      if (list.length) out[s] = list;
    }
    return out;
  }, REGIONS);
  let page0 = null;
  let posts = 0;
  reset();
  try {
    for (const prog of rec.programs) {
      const page = await browser.newPage({ viewport: { width: W, height: H } });
      page.on('pageerror', (e) => errors.push(`${prog.program}: pageerror ${e.message}`));
      page.on('console', (m) => { if (m.type() === 'error' || (m.type() === 'warning' && /check failed/.test(m.text()))) errors.push(`${prog.program}: console ${m.text()}`); });
      const idle = () => page.waitForFunction(() => {
        const a = document.getElementById('trk-app');
        return a && ['idle', 'ended'].includes(a.getAttribute('data-state')) && window.ArcoShell && !window.ArcoShell.state.busy && !document.querySelector('[data-loading]');
      }, null, { timeout: 120000 });
      const cursor = () => page.evaluate(() => { const c = document.getElementById('trk-cursor'); return { row: Number(c.getAttribute('data-row')), col: Number(c.getAttribute('data-col')) }; });
      const lang = async (l) => {
        await page.click(`.arco-lang button[data-lang="${l}"]`);
        await page.waitForFunction((x) => document.documentElement.lang === x, l, { timeout: 10000 });
        await idle();
      };
      const q = new URLSearchParams({ program: prog.program, library: LIB, user: USER, lang: 'it', motion: 'full' });
      await page.goto(`${URL0}/?${q}`);
      await page.waitForFunction(() => { const a = document.getElementById('trk-app'); return a && a.getAttribute('data-session'); }, null, { timeout: 60000 });
      await idle();
      for (const st of prog.steps) {
        if (st.post) {
          const p = parsePost(st.post);
          const before = await page.evaluate(() => window.ArcoShell.state.posts.length);
          for (const [idx, value] of p.fields) {
            const loc = page.locator(`input[data-idx="${idx}"]`);
            if (await loc.count() !== 1) throw new Error(`step ${st.n} (${st.say}): input idx ${idx} not on the page`);
            await loc.click();
            await page.keyboard.press('Control+A');
            await page.keyboard.type(value);
          }
          for (let guard = 0; guard < 4; guard++) {
            const c = await cursor();
            const dr = p.crow - c.row; const dc = p.ccol - c.col;
            if (!dr && !dc) break;
            for (let i = 0; i < Math.abs(dr); i++) await page.keyboard.press(dr > 0 ? 'ArrowDown' : 'ArrowUp');
            for (let i = 0; i < Math.abs(dc); i++) await page.keyboard.press(dc > 0 ? 'ArrowRight' : 'ArrowLeft');
          }
          const key = KEYS[p.aid];
          const btn = page.locator(`#trk-fkeys button[data-key="${key}"]:not([disabled])`);
          if (await btn.count() === 1) await btn.click(); else await page.keyboard.press(key);
          await page.waitForFunction((b) => window.ArcoShell.state.posts.length > b, before, { timeout: 30000 });
          await idle();
          const posted = await page.evaluate(() => window.ArcoShell.state.posts[window.ArcoShell.state.posts.length - 1]);
          posts++;
          if (canon(posted) !== canon(st.post)) throw new Error(`step ${st.n} (${st.say}): the UI posted ${posted}, the RPG run posted ${st.post}`);
        }
        console.log(`${prog.program} ${String(st.n).padStart(2)} ${st.say}${st.shot ? '  -> ' + st.shot : ''}`);
        if (st.shot) {
          await page.waitForTimeout(SETTLE);
          page0 = page;
          regions[st.shot] = { it: await measure() };
          await save(await page.screenshot(), path.join(OUT, `${st.shot}-it.webp`));
          await lang('en');
          await page.waitForTimeout(900);
          regions[st.shot].en = await measure();
          await save(await page.screenshot(), path.join(OUT, `${st.shot}-en.webp`));
          await lang('it');
          written.push(st.shot);
        }
      }
      await page.close();
    }
  } finally {
    await browser.close();
    reset();
  }
  fs.writeFileSync(path.join(OUT, 'regions.json'), JSON.stringify({ width: W, height: H, shots: regions }, null, 1) + '\n');
  console.log(`${written.length} moments x 2 languages written to ${OUT}; ${posts} posts, each identical to the RPG run's`);
  if (errors.length) { console.error('page errors:\n' + errors.join('\n')); process.exit(1); }
})().catch((e) => { console.error(e); try { reset(); } catch (x) { /* already reported */ } process.exit(1); });
