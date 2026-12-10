'use strict';
/*
 * Behaviour checks of the Departure Board's branded views in headless
 * Chromium, against a running server on the task library:
 *
 *   cursor    a click on an output text next to an input puts the cursor on
 *             that output field, as on a 5250: the origin's description
 *             (HSNAM, row 2 col 26) then F4 posts crow=2&ccol=26&aid=52 and
 *             gets TLD0010 (no prompt); every output text next to an input
 *             (HSNAM, HWDAY, SCTRN, SCD1N, SCD2N) is bound to its DDS position;
 *   promise   the promise card is read again on every screen the program
 *             sends: 1000061 shows 1 / 18, its only late shipment's promise
 *             moves after the ETA, option 5 again shows 0 / 18;
 *   capacity  a trailer capacity of zero (TLTRLR.TVM3 = 0 for XH453PB) keeps
 *             the load and the capacity on screen (43,66 / 0), with no
 *             percentage bar;
 *   crew503   the crew lookup failing (HTTP 503) on the detail of 1000059:
 *             the drivers, shares and day totals are still shown, from the
 *             screen (D0001 363 / 363, D0006 362 / 452); the night lookup
 *             failing on the schedule result: the drivers and totals are
 *             still shown (D0035 338);
 *   minutes   in English the minute quantities inside the program's composed
 *             texts use the English separator (1,200 and 1,583 on the
 *             schedule of 1000068 and its time prompt), the Italian ones
 *             stay as the program wrote them, and the posts are the
 *             recorded ones in both languages;
 *   dialog    a language switch with the site prompt open (motion on) draws
 *             the dialog with no entrance animation;
 *   segment   a board row whose trip runs wholly outside 16:00-08:00
 *             (09:00-10:00, all-dots BBAR; the view model is rewritten in
 *             the browser, no seed trip is like that) draws no segment on
 *             the overnight timeline, the night trips still do;
 *
 *   node ui/test/browser-board-checks.js [--lib LIB] [--url http://127.0.0.1:8472]
 *        [--only segment,cursor,promise,capacity,crew503,minutes,dialog]
 *
 * --lib defaults to IBMI_BUILD_LIBRARY.  promise and capacity change one
 * row with SQL (aitool sql, connection "dev") and reset the trklog data
 * afterwards (trklog/tools/reset-trklog.sh); every check ends its session
 * with F3 first.  playwright-core and Chromium as ui/test/browser-agent.js
 * finds them.
 */
const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');

function arg(name, dflt) {
  const i = process.argv.indexOf('--' + name);
  return i > 0 ? process.argv[i + 1] : dflt;
}
const URL = arg('url', 'http://127.0.0.1:8472').replace(/\/$/, '');
const LIB = String(arg('lib', process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const ONLY = (arg('only', '') || '').split(',').filter(Boolean);
const REPO = path.resolve(__dirname, '../../../..');
const SCEN = path.join(REPO, 'trklog/tests/scenarios/tldeptr');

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

// ---------------------------------------------------------------- database
function sql(statement) {
  const file = path.join(os.tmpdir(), 'tldeptr-check-' + process.pid + '.json');
  fs.writeFileSync(file, JSON.stringify({ connection: process.env.TRKLOG_SQL_CONNECTION || 'dev', quiet: true, sql: statement.replace(/@@LIB@@/g, LIB) }));
  const out = path.join(os.tmpdir(), 'tldeptr-check-' + process.pid + '.out');
  try {
    execFileSync('bash', ['-c', 'aitool sql --input "@$1" > "$2" 2>&1 || true', 'sql', file, out]);
    const res = JSON.parse(fs.readFileSync(out, 'utf8'));
    if (!res.success) throw new Error('SQL failed: ' + JSON.stringify(res.error).slice(0, 300));
    return res.data || {};
  } finally {
    try { fs.unlinkSync(file); } catch (e) { /* gone */ }
    try { fs.unlinkSync(out); } catch (e) { /* gone */ }
  }
}
function reset() {
  execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });
}

// ---------------------------------------------------------------- browser
let browser;
const results = [];
function check(name, ok, detail) {
  results.push({ name, ok: !!ok, detail });
  console.log((ok ? 'PASS ' : 'FAIL ') + name + (detail ? '  ' + detail : ''));
}
async function open(lang, setup) {
  const page = await browser.newPage({ viewport: { width: 1280, height: 900 }, reducedMotion: 'no-preference' });
  page.__errors = [];
  page.on('pageerror', (e) => page.__errors.push(e.message));
  page.__puts = [];
  page.on('request', (r) => { if (r.method() === 'POST' && /\/api\/5250\/[^/]+\/put$/.test(r.url())) page.__puts.push(r.postData()); });
  if (setup) await setup(page);
  await page.goto(URL + '/?program=TLDEPTR&user=AIDEMO&lang=' + (lang || 'it'));
  await idle(page);
  return page;
}
async function idle(page) {
  await page.waitForFunction(() => {
    const a = document.getElementById('trk-app');
    const st = a && a.getAttribute('data-state');
    return (st === 'idle' || st === 'ended') && window.ArcoShell && !window.ArcoShell.state.busy;
  }, null, { timeout: 120000 });
  await page.waitForTimeout(400);
}
/** Wait for the view's read-only data (no card still loading). */
async function settled(page) {
  await page.waitForFunction(() => !document.querySelector('#trk-view [data-loading]'), null, { timeout: 30000 }).catch(() => {});
  await page.waitForTimeout(300);
}
async function key(page, k) { await page.keyboard.press(k); await idle(page); }
async function finish(page) {
  try {
    for (let i = 0; i < 4; i++) {
      const st = await page.evaluate(() => window.ArcoShell.state);
      if (st.ended) break;
      if (await page.$('[data-window]')) await key(page, 'F12');
      else await key(page, 'F3');
    }
  } finally {
    await page.close();
  }
}
const screenName = (page) => page.evaluate(() => { const e = document.querySelector('[data-screen]'); return e ? e.getAttribute('data-screen') : null; });
async function viewOf(page) {
  return page.evaluate(async () => (await fetch('/api/ui/' + window.ArcoShell.state.session + '/view')).json());
}

/** One recorded post, the way an operator types it: fields, arrow keys to the cursor, the key. */
const AIDKEY = { 241: 'Enter', 244: 'PageUp', 245: 'PageDown' };
for (let i = 1; i <= 24; i++) AIDKEY[i <= 12 ? 48 + i : 164 + i] = "F" + i;
async function play(page, post) {
  const p = { fields: [] };
  for (const part of post.split('&')) {
    const k = part.slice(0, part.indexOf('=')); const v = part.slice(part.indexOf('=') + 1);
    if (k === 'crow' || k === 'ccol' || k === 'aid') p[k] = Number(v); else p.fields.push([k, decodeURIComponent(v)]);
  }
  for (const [idx, v] of p.fields) {
    const loc = page.locator(`#trk-view input[data-idx="${idx}"]`);
    await loc.click();
    await page.keyboard.press('Control+A');
    if (v) await page.keyboard.type(v);
    else { await page.keyboard.type('x'); await page.keyboard.press('Backspace'); }
  }
  for (let guard = 0; guard < 4; guard++) {
    const c = await page.evaluate(() => window.ArcoShell.state.cursor);
    const dr = p.crow - c.row; const dc = p.ccol - c.col;
    if (!dr && !dc) break;
    for (let i = 0; i < Math.abs(dr); i++) await page.keyboard.press(dr > 0 ? 'ArrowDown' : 'ArrowUp');
    for (let i = 0; i < Math.abs(dc); i++) await page.keyboard.press(dc > 0 ? 'ArrowRight' : 'ArrowLeft');
  }
  const n = page.__puts.length;
  await key(page, AIDKEY[p.aid]);
  const canon = (x) => String(x).split('&').sort().join('&');
  const got = page.__puts.slice(n);
  if (got.length !== 1 || canon(got[0]) !== canon(post)) throw new Error(`posted ${got.join(' | ')}, recorded ${post}`);
}
function steps(id) {
  return JSON.parse(fs.readFileSync(path.join(SCEN, id + '.json'), 'utf8')).steps.filter((s) => s.post).map((s) => s.post);
}
const outs = (page) => page.evaluate(() => Array.from(document.querySelectorAll('#trk-view .trk-form__out')).map((e) => ({
  text: e.textContent, r: e.getAttribute('data-r'), c: e.getAttribute('data-c'), len: e.getAttribute('data-len'),
})));

// ---------------------------------------------------------------- cursor
async function cursorCheck() {
  const page = await open('it');
  try {
    const o = await outs(page);
    const v = await viewOf(page);
    const at = (name, rec) => { const f = v.formats.find((x) => x.name === rec).fields[name]; return f.post.row + ',' + f.post.col; };
    check('cursor: HSNAM and HWDAY texts sit on their DDS positions (2,26 and 3,33)',
      o.length === 2 && o[0].r + ',' + o[0].c === '2,26' && o[1].r + ',' + o[1].c === '3,33' && at('HSNAM', 'BRDCTL') === '2,26' && at('HWDAY', 'BRDCTL') === '3,33', JSON.stringify(o));
    await page.click('#trk-view .trk-form__out >> nth=0');
    const cur = await page.evaluate(() => window.ArcoShell.state.cursor);
    const n = page.__puts.length;
    await key(page, 'F4');
    const posted = page.__puts.slice(n);
    const after = await viewOf(page);
    check('cursor: click on the origin description + F4 posts crow=2&ccol=26&aid=52 (as the 5250 at HSNAM)',
      posted.length === 1 && posted[0] === 'crow=2&ccol=26&aid=52', `cursor ${JSON.stringify(cur)}, posted ${posted.join(' | ')}`);
    check('cursor: ... and gets TLD0010, no prompt', after.message && after.message.id === 'TLD0010' && !after.window,
      JSON.stringify({ msg: after.message && after.message.id, window: after.window && after.window.rec }));
    // the schedule screen of 1000068 with a tractor and driver 1 accepted (DB-S11 up to Enter)
    const s = steps('DB-S11');
    for (const p of s.slice(0, 3)) await play(page, p);
    const so = await outs(page);
    const sv = await viewOf(page);
    const want = ['SCTRN', 'SCD1N', 'SCD2N'].map((n) => { const f = sv.formats.find((x) => x.name === 'SCHREC').fields[n]; return f && String(f.text).trim() ? f.post.row + ',' + f.post.col : null; }).filter(Boolean);
    const got = so.map((x) => x.r + ',' + x.c);
    check('cursor: SCTRN / SCD1N / SCD2N texts sit on their DDS positions (12,40 / 13,40 / 14,40)',
      want.length >= 2 && JSON.stringify(got) === JSON.stringify(want) && want[0] === '12,40' && want[1] === '13,40', JSON.stringify({ got, want }));
    check('cursor: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
  }
}

// ---------------------------------------------------------------- promise
const promiseOf = (page) => page.evaluate(() => {
  const c = document.querySelector('.trk-promise-card');
  return c ? { late: c.getAttribute('data-late'), n: c.getAttribute('data-shipments'), big: (c.querySelector('.trk-promise__big') || {}).textContent, check: c.querySelector('[data-check="fail"]') ? 'fail' : 'pass' } : null;
});
async function promiseCheck() {
  const page = await open('it');
  const five = steps('DB-D03')[0];          // 5 on 1000061
  try {
    await play(page, five);
    await settled(page);
    const before = await promiseOf(page);
    check('promise: 1000061 shows 1 / 18 late', before && before.late === '1' && before.n === '18', JSON.stringify(before));
    await key(page, 'F12');
    sql("UPDATE @@LIB@@.TLSHIP SET SHPROM = 20261210 WHERE SHSHIP = 261200535");
    await play(page, five);
    await settled(page);
    const after = await promiseOf(page);
    const rit = await page.evaluate(() => Array.from(document.querySelectorAll('#trk-view tr')).filter((tr) => /261200535/.test(tr.textContent)).map((tr) => /Sì/.test(tr.textContent)));
    check('promise: after the promise moves past the ETA, option 5 again shows 0 / 18 (the program shows no Rit.)',
      after && after.late === '0' && after.n === '18' && after.big === '0 / 18' && after.check === 'pass' && rit.length === 1 && rit[0] === false, JSON.stringify({ after, rit }));
    check('promise: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
    reset();
  }
}

// ---------------------------------------------------------------- capacity
async function capacityCheck() {
  sql("UPDATE @@LIB@@.TLTRLR SET TVM3 = 0 WHERE TVPLATE = 'XH453PB'");
  const page = await open('it');
  try {
    await play(page, steps('DB-D03')[0]);
    await settled(page);
    const bars = await page.evaluate(() => Array.from(document.querySelectorAll('.trk-capbar')).map((b) => ({ text: b.textContent, meter: !!b.querySelector('.arco-meter') })));
    const m3 = bars.find((b) => /m3/i.test(b.text));
    check('capacity: zero m3 capacity still shows the load against it (43,66 / 0), without a percentage bar',
      bars.length === 3 && m3 && /43,66\s*\/\s*0\b/.test(m3.text) && !m3.meter && bars.filter((b) => b.meter).length === 2, JSON.stringify(bars));
    check('capacity: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
    reset();
  }
}

// ---------------------------------------------------------------- crew503
const ringsOf = (page, sel) => page.evaluate((s) => Array.from(document.querySelectorAll(s + ' .trk-ring')).map((r) => ({
  driver: r.getAttribute('data-driver'), total: r.getAttribute('data-total'), share: r.getAttribute('data-share'), text: r.textContent,
})), sel);
async function crew503Check() {
  let failed = 0;
  const page = await open('it', (p) => p.route(/\/api\/ui\/[^/]+\/data\/crews/, (route) => { failed++; return route.fulfill({ status: 503, contentType: 'application/json', body: '{"error":"unavailable"}' }); }));
  try {
    await play(page, steps('DB-D02')[0]);    // 5 on 1000059
    await settled(page);
    const r = await ringsOf(page, '.trk-db--detail');
    const d1 = r.find((x) => x.driver === 'D0001'); const d6 = r.find((x) => x.driver === 'D0006');
    check('crew503: detail of 1000059 with the crew lookup failing shows D0001 363 / 363 and D0006 362 / 452',
      failed > 0 && d1 && d6 && d1.share === '363' && d1.total === '363' && d6.share === '362' && d6.total === '452' && /363/.test(d1.text) && /452/.test(d6.text) && /362/.test(d6.text),
      JSON.stringify({ failed, rings: r.map((x) => [x.driver, x.share, x.total]) }));
  } finally {
    await finish(page);
  }
  let nfailed = 0;
  const page2 = await open('it', (p) => p.route(/\/api\/ui\/[^/]+\/data\/night/, (route) => { nfailed++; return route.fulfill({ status: 503, contentType: 'application/json', body: '{"error":"unavailable"}' }); }));
  try {
    for (const p of steps('DB-S11').slice(0, 3)) await play(page2, p);
    await settled(page2);
    const r = await ringsOf(page2, '.trk-result-card');
    const d = r.find((x) => x.driver === 'D0035');
    check('crew503: schedule result with the night lookup failing still shows driver D0035, 338 min, Entro il limite',
      nfailed > 0 && d && d.total === '338' && d.share === '338' && /Entro il limite/.test(d.text), JSON.stringify({ nfailed, rings: r }));
    check('crew503: no page errors', !page.__errors.length && !page2.__errors.length, page.__errors.concat(page2.__errors).join('; '));
  } finally {
    await finish(page2);
  }
}

// ---------------------------------------------------------------- minutes
async function minutesRun(lang) {
  const page = await open(lang);
  try {
    const s = steps('DB-S11');
    for (const p of s.slice(0, 3)) await play(page, p);
    const facts = await page.evaluate(() => { const g = document.querySelector('.trk-facts-grid'); return g ? g.textContent : ''; });
    await play(page, s[3]);                  // F4 on the departure: the time prompt
    const sub = await page.evaluate(() => { const e = document.querySelector('[data-window] .trk-win-sub'); return e ? e.textContent : ''; });
    return { facts, sub, errors: page.__errors.slice() };
  } finally {
    await finish(page);
  }
}
async function minutesCheck() {
  const en = await minutesRun('en');
  const it = await minutesRun('it');
  check('minutes: English ferry line reads 1,200 min', /Genova - Palermo, 1,200 min/.test(en.facts), (en.facts.match(/Genova[^,]*,[^n]*min/) || [en.facts.slice(0, 200)])[0]);
  check('minutes: English time prompt subtitle reads 1,583 min', /Duration 1,583 min, 1 driver\s+Cut-off 17:00/.test(en.sub), en.sub);
  check('minutes: Italian texts as the program wrote them (1.200 / 1.583)', /Genova - Palermo, 1\.200 min/.test(it.facts) && /Durata 1\.583 min, 1 autista\s+Cut-off 17:00/.test(it.sub), it.sub);
  check('minutes: the recorded posts in both languages (play compares each post), no page errors', !en.errors.length && !it.errors.length, en.errors.concat(it.errors).join('; '));
}

// ---------------------------------------------------------------- dialog
async function dialogCheck() {
  const page = await open('it');
  try {
    await page.click('#trk-view input[data-field="HSITE"]');
    await key(page, 'F4');
    const first = await page.evaluate(() => { const d = document.querySelector('.trk-dialog[data-window]'); return d ? getComputedStyle(d).animationName : null; });
    await page.waitForTimeout(800);
    await page.click('.arco-lang button[data-lang="en"]');
    const running = await page.evaluate(() => {
      const d = document.querySelector('.trk-dialog[data-window]');
      const anims = document.getAnimations().filter((a) => a.effect && a.effect.target && a.effect.target.classList && a.effect.target.classList.contains('trk-dialog') && a.playState === 'running');
      return { open: !!d, name: d ? getComputedStyle(d).animationName : null, running: anims.length };
    });
    check('dialog: the site prompt opens with its entrance animation (motion on)', first === 'trk-dialog', String(first));
    check('dialog: after IT -> EN the redrawn prompt has no running entrance animation', running.open && running.running === 0, JSON.stringify(running));
    check('dialog: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
  }
}

// ---------------------------------------------------------------- segment
/**
 * No seed trip runs wholly outside the night on the 04/12 board, so the
 * board's view model is rewritten in the browser for one row (1000057):
 * departure 09:00, arrival 04/12/2026 10:00 and the all-dots bar the
 * program draws for such a trip.  Nothing is posted.
 */
async function segmentCheck() {
  const page = await open('it', (p) => p.route(/\/api\/ui\/[^/]+\/view$/, async (route) => {
    const res = await route.fetch();
    const v = await res.json();
    for (const f of v.formats || []) {
      for (const r of (f.subfile && f.subfile.rows) || []) {
        if (r.fields.BTRP && r.fields.BTRP.text === '1000057') {
          r.fields.BDEP.text = '09:00'; r.fields.BETA.text = '04/12/2026 10:00'; r.fields.BBAR.text = '.'.repeat(32);
        }
      }
    }
    return route.fulfill({ response: res, json: v });
  }));
  try {
    await settled(page);
    const rows = await page.evaluate(() => Array.from(document.querySelectorAll('.trk-tl__row[data-trip]')).map((r) => ({
      trip: r.getAttribute('data-trip'), segs: r.querySelectorAll('.arco-timeline__seg').length, check: r.getAttribute('data-check'),
    })));
    const day = rows.find((r) => r.trip === '1000057');
    const night = rows.filter((r) => r.trip !== '1000057');
    check('segment: a 09:00-10:00 trip (all-dots BBAR) draws no running segment',
      day && day.segs === 0 && day.check === 'pass', JSON.stringify(day));
    check('segment: the night trips of the page still draw theirs', night.length > 0 && night.every((r) => r.segs > 0 && r.check === 'pass'), JSON.stringify(night));
    check('segment: no page errors', !page.__errors.length, page.__errors.join('; '));
  } finally {
    await finish(page);
  }
}

const CHECKS = { segment: segmentCheck, cursor: cursorCheck, promise: promiseCheck, capacity: capacityCheck, crew503: crew503Check, minutes: minutesCheck, dialog: dialogCheck };

(async () => {
  if (!/^[A-Z$#@][A-Z0-9_$#@]{0,9}$/.test(LIB) || LIB === 'AIDEMOBASE') { console.error('--lib LIB (the task library) is required'); process.exit(2); }
  const { chromium } = loadPlaywright();
  browser = await chromium.launch({ executablePath: chromePath(), headless: true });
  try {
    for (const [name, fn] of Object.entries(CHECKS)) {
      if (ONLY.length && !ONLY.includes(name)) continue;
      try { await fn(); } catch (e) { check(name + ': ran to the end', false, e.message); }
    }
  } finally {
    await browser.close();
  }
  const bad = results.filter((r) => !r.ok);
  console.log(`\n${results.length - bad.length}/${results.length} checks passed`);
  process.exit(bad.length ? 1 : 0);
})();
