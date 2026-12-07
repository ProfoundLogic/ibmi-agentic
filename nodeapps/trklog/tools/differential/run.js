#!/usr/bin/env node
'use strict';
/*
 * Differential self-check: the RPG TLLOADR (through Genie, the
 * ibmi-interactive-session scripts) against the Node.js edition (through
 * its HTTP API), scenario by scenario, each side from a fresh
 * trklog/tools/reset-trklog.sh.  Compares every screen (buffer, fields,
 * error, cursor) and the end state of TLTRIP, TLTRPL, TLSHIP and TLCTL.
 *
 *   node tools/differential/run.js [--lib LIB] [--url http://localhost:8472]
 *        [--out DIR] [--fresh-rpg] [scenario ...]
 *
 * A scenario step is a Genie POST (string or function of the screen), or
 *   { post, expect }  the RPG screen after the post must show `expect`
 *                     (text or RegExp over the buffer and the error line),
 *                     otherwise the scenario FAILS whatever Node shows;
 *   { sql }           an SQL statement run between two keys on both sides
 *                     ({LIB} is replaced by the library).
 * The Node session is started with the user profile of the RPG's Genie job,
 * so TLTRIP.TPCRTU compares like any other column; a separate check runs a
 * confirm with a different profile (see userCheck).
 *
 * Captures are kept as compact JSON in DIR (default test/differential):
 * <scenario>.rpg.json, <scenario>.node.json and summary.json.  The RPG
 * capture is reused until --fresh-rpg (or a changed scenario).  Database
 * end states are stored per table as the row count, a digest of every row,
 * the rows that differ from the freshly reset seed and the seed rows that
 * are gone.
 */
const { execFileSync } = require('node:child_process');
const crypto = require('node:crypto');
const fs = require('node:fs');
const path = require('node:path');
const { GenieSession } = require('./genie-driver');
const { reduceGenie, reduceNode, diff } = require('./screen');
const { Bridge } = require('../../lib/db');
const { checkLibrary } = require('../../lib/nativeio');
const scenarios = require('./scenarios');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); if (i < 0) return d; const v = args[i + 1]; args.splice(i, 2); return v; };
const flag = (n) => { const i = args.indexOf(n); if (i < 0) return false; args.splice(i, 1); return true; };
const LIB_ARG = opt('--lib', process.env.IBMI_BUILD_LIBRARY || '');
const URL_ = opt('--url', 'http://localhost:8472');
const OUT = path.resolve(opt('--out', opt('--rpg-cache', path.join(__dirname, '../../test/differential'))));
const FRESH = flag('--fresh-rpg');
const ONLY = args;
const REPO = path.resolve(__dirname, '../../../..');
const TABLES = ['TLCTL', 'TLTRIP', 'TLTRPL', 'TLSHIP'];
let LIB;

function reset() {
  checkLibrary(LIB);
  execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });
}

const rowText = (r) => JSON.stringify(Object.keys(r).sort().map((k) => [k, String(r[k])]));

async function dumpDb(seed) {
  const b = new Bridge(LIB);
  try {
    const out = {};
    for (const t of TABLES) {
      const rows = await b.query(`select rrn(t) as RRN__, t.* from ${LIB}/${t} t order by 1 with nc`);
      for (const r of rows) for (const k of Object.keys(r)) if (typeof r[k] === 'string') r[k] = r[k].trimEnd();
      out[t] = rows;
    }
    if (!seed) return out;
    // each table: row count, digest, and only the rows not exactly as in the seed
    for (const t of TABLES) {
      const all = out[t];
      const base = new Set(seed[t].map(rowText));
      const now = new Set(all.map(rowText));
      out[t] = {
        rows: all.length,
        digest: crypto.createHash('sha256').update(all.map(rowText).join('\n')).digest('hex').slice(0, 16),
        changed: all.filter((r) => !base.has(rowText(r))),
        gone: seed[t].filter((r) => !now.has(rowText(r))).map((r) => r.RRN__),
      };
    }
    return out;
  } finally { b.close(); }
}

async function sqlStep(text) {
  const b = new Bridge(LIB);
  try { await b.exec(text.replace(/\{LIB\}/g, LIB)); } finally { b.close(); }
}

function rowsDiff(t, ra, rb, out) {
  if (ra.length !== rb.length) out.push(`${t}: ${ra.length} rows (rpg) vs ${rb.length} (node)`);
  for (let i = 0; i < Math.min(ra.length, rb.length); i++) {
    for (const c of Object.keys(ra[i])) {
      if (String(ra[i][c]) !== String(rb[i][c])) out.push(`${t} row ${i + 1} ${c}: rpg "${ra[i][c]}" node "${rb[i][c]}"`);
    }
  }
}

function dbDiff(a, b) {
  const out = [];
  for (const t of TABLES) {
    if (a[t].rows !== b[t].rows) out.push(`${t}: ${a[t].rows} rows (rpg) vs ${b[t].rows} (node)`);
    if (a[t].digest !== b[t].digest) out.push(`${t}: content digest rpg ${a[t].digest} node ${b[t].digest}`);
    if (JSON.stringify(a[t].gone) !== JSON.stringify(b[t].gone)) out.push(`${t}: seed rows gone rpg ${JSON.stringify(a[t].gone)} node ${JSON.stringify(b[t].gone)}`);
    rowsDiff(`${t} changed`, a[t].changed, b[t].changed, out);
  }
  return out;
}

const norm = (step) => (step && typeof step === 'object' && !(step instanceof RegExp) ? step : { post: step });
const resolveStep = (p, screen) => (typeof p === 'function' ? p(screen) : p);
const shown = (scr) => (scr ? scr.buffer.join('\n') + '\n' + (scr.error || '') : '');
function expectOk(expect, scr) {
  if (expect === undefined) return true;
  if (typeof expect === 'function') return !!expect(scr);
  if (expect instanceof RegExp) return expect.test(shown(scr));
  return shown(scr).includes(expect);
}
const ended = (scr) => !scr || /Agentic Coding Demo Menu/.test(scr.buffer.join('\n'));
const fingerprint = (sc) => crypto.createHash('sha256').update(sc.steps.map((s) => {
  const n = norm(s);
  return [String(n.post), String(n.sql), String(n.expect)].join('|');
}).join('\n')).digest('hex').slice(0, 16);

async function runRpg(sc, seed) {
  const file = path.join(OUT, `${sc.name}.rpg.json`);
  const fp = fingerprint(sc);
  if (!FRESH && fs.existsSync(file)) {
    const cached = JSON.parse(fs.readFileSync(file, 'utf8'));
    if (cached.fingerprint === fp && cached.library === LIB) return cached;
  }
  reset();
  const g = new GenieSession(`TLD-${sc.name}`.slice(0, 30));
  const res = { scenario: sc.name, library: LIB, fingerprint: fp, captured: new Date().toISOString(), screens: [], posts: [], steps: 0, expectations: [] };
  try {
    const raw = g.startProgram('call tlloadr');
    if (raw.appJob) res.job = { user: raw.appJob.user, name: raw.appJob.name, number: raw.appJob.number };
    let scr = reduceGenie(raw['5250']);
    res.screens.push(scr);
    for (const s of sc.steps) {
      const step = norm(s);
      if (step.sql) { await sqlStep(step.sql); res.steps++; continue; }
      if (ended(scr)) break;
      let p;
      try { p = resolveStep(step.post, scr); } catch (e) { res.stepError = e.message; break; }
      res.posts.push(p);
      const r = g.put(p);
      scr = reduceGenie(r['5250']);
      if (ended(scr)) {
        // program ended: the message it left on the menu's message line
        if (scr) res.endMessage = (scr.buffer[23] || '').trim();
        scr = null;
      }
      res.screens.push(scr);
      res.steps++;
      if (step.expect !== undefined) {
        res.expectations.push({ screen: res.screens.length - 1, expect: String(step.expect), ok: expectOk(step.expect, scr) });
      }
      if (!scr) break;
    }
  } finally {
    g.signOff();
  }
  res.db = await dumpDb(seed);
  fs.writeFileSync(file, JSON.stringify(res));
  return res;
}

async function api(pathname, body, raw) {
  const r = await fetch(URL_ + pathname, { method: body === undefined ? 'GET' : 'POST', body: raw ? body : JSON.stringify(body), headers: { 'Content-Type': raw ? 'text/plain' : 'application/json' } });
  return r.json();
}

async function runNode(sc, rpg, seed) {
  reset();
  const res = { scenario: sc.name, library: LIB, captured: new Date().toISOString(), screens: [], posts: [], steps: 0 };
  const user = rpg.job ? rpg.job.user : undefined;
  if (user) res.user = user;
  const st = await api('/api/5250/start', { program: 'TLLOADR', library: LIB, ...(user ? { user } : {}) });
  if (st.error) throw new Error(st.error);
  let scr = reduceNode(st.screen);
  res.screens.push(scr);
  let over = false;
  for (let i = 0; i < sc.steps.length && i < rpg.steps; i++) {
    const step = norm(sc.steps[i]);
    if (step.sql) { await sqlStep(step.sql); res.steps++; continue; }
    let p;
    try { p = resolveStep(step.post, scr); } catch (e) { res.stepError = e.message; break; }
    res.posts.push(p);
    const r = await api(`/api/5250/${st.session}/put`, p, true);
    if (r.error && !r.ended) throw new Error(JSON.stringify(r.error));
    if (r.error) res.error = r.error;
    scr = r.ended ? null : reduceNode(r.screen);
    res.screens.push(scr);
    res.steps++;
    if (r.ended) { over = true; break; }
  }
  if (!over) await api(`/api/5250/${st.session}/end`, {});
  res.db = await dumpDb(seed);
  return res;
}

/*
 * TPCRTU follows the `user` of /api/5250/start, not the profile the
 * database bridge signs on with: a confirm as a profile that is neither.
 */
async function userCheck(seed) {
  const sc = scenarios.find((s) => s.name === 'auto-fill-confirm');
  const bridge = new Bridge(LIB);
  let bridgeUser;
  try { bridgeUser = (await bridge.start()).user; } finally { bridge.close(); }
  const results = [];
  for (const user of ['TLOPER1', undefined]) {
    const r = await runNode(sc, { steps: sc.steps.length, job: user ? { user } : undefined }, seed);
    // the trip this confirm wrote: the one row that is not in the seed
    const before = new Set(seed.TLTRIP.map((t) => String(t.TPTRIP)));
    const added = r.db.TLTRIP.changed.filter((t) => !before.has(String(t.TPTRIP)));
    const trip = added.length === 1 ? added[0] : null;
    const want = user || bridgeUser;
    results.push({ user: user || '(none)', bridgeUser, trip: trip ? trip.TPTRIP : null, tpcrtu: trip ? trip.TPCRTU : null, ok: !!trip && trip.TPCRTU === want });
  }
  return results;
}

(async () => {
  if (!LIB_ARG) throw new Error('library: --lib or IBMI_BUILD_LIBRARY');
  LIB = checkLibrary(LIB_ARG);
  fs.mkdirSync(OUT, { recursive: true });
  const list = scenarios.filter((s) => !ONLY.length || ONLY.includes(s.name));
  reset();
  const seed = await dumpDb();
  const summary = [];
  for (const sc of list) {
    const t0 = Date.now();
    const rpg = await runRpg(sc, seed);
    const node = await runNode(sc, rpg, seed);
    fs.writeFileSync(path.join(OUT, `${sc.name}.node.json`), JSON.stringify(node));
    const problems = [];
    const n = Math.max(rpg.screens.length, node.screens.length);
    let screensOk = 0;
    for (let i = 0; i < n; i++) {
      const d = diff(rpg.screens[i] || null, node.screens[i] || null);
      if (rpg.posts[i - 1] !== undefined && node.posts[i - 1] !== rpg.posts[i - 1]) d.unshift(`post differs: rpg "${rpg.posts[i - 1]}" node "${node.posts[i - 1]}"`);
      if (d.length) problems.push(`screen ${i} (after ${i === 0 ? 'CALL' : rpg.posts[i - 1]}):\n  ${d.join('\n  ')}`);
      else screensOk++;
    }
    // how the program ended: the RPG's message on the menu line is the
    // start of the Node error text (the text TLLOADND sends to the menu)
    if (rpg.endMessage !== undefined) {
      const nodeMsg = node.error && node.error.message ? node.error.message : '';
      const same = rpg.endMessage === '' ? nodeMsg === '' : nodeMsg.startsWith(rpg.endMessage);
      if (!same) problems.push(`end message: rpg menu line "${rpg.endMessage}" node "${nodeMsg}"`);
    }
    if (rpg.stepError) problems.push('scenario step could not run on the RPG side: ' + rpg.stepError);
    if (rpg.steps < sc.steps.length) problems.push(`the RPG ended after ${rpg.steps} of ${sc.steps.length} steps`);
    const missed = rpg.expectations.filter((e) => !e.ok);
    for (const e of missed) problems.push(`expected on the RPG screen ${e.screen}: ${e.expect}`);
    const dd = dbDiff(rpg.db, node.db);
    if (dd.length) problems.push('database:\n  ' + dd.slice(0, 20).join('\n  ') + (dd.length > 20 ? `\n  ... ${dd.length - 20} more` : ''));
    const trips = rpg.db.TLTRIP.rows;
    const ok = problems.length === 0;
    summary.push({
      name: sc.name, title: sc.title, screens: n, screensOk, db: dd.length === 0,
      expectations: `${rpg.expectations.length - missed.length}/${rpg.expectations.length}`,
      trips, tripLines: rpg.db.TLTRPL.rows, shipmentsChanged: rpg.db.TLSHIP.changed.length,
      ok, seconds: Math.round((Date.now() - t0) / 1000),
    });
    console.log(`${ok ? 'PASS' : 'FAIL'} ${sc.name}: ${screensOk}/${n} screens identical, expectations ${rpg.expectations.length - missed.length}/${rpg.expectations.length}, database ${dd.length ? 'DIFFERS' : 'identical'} (TLTRIP ${trips} rows, TLTRPL ${rpg.db.TLTRPL.rows}, TLSHIP ${rpg.db.TLSHIP.changed.length} changed)`);
    if (!ok) console.log('  ' + problems.slice(0, 4).join('\n  ') + (problems.length > 4 ? `\n  ... ${problems.length - 4} more problems` : ''));
  }
  let users = null;
  if (!ONLY.length || ONLY.includes('user-check')) {
    users = await userCheck(seed);
    for (const u of users) console.log(`${u.ok ? 'PASS' : 'FAIL'} user-check: start user ${u.user}, bridge profile ${u.bridgeUser} -> trip ${u.trip} TPCRTU ${u.tpcrtu}`);
  }
  reset();
  const failed = summary.filter((s) => !s.ok).length + (users ? users.filter((u) => !u.ok).length : 0);
  const prev = fs.existsSync(path.join(OUT, 'summary.json')) ? JSON.parse(fs.readFileSync(path.join(OUT, 'summary.json'), 'utf8')) : null;
  const merged = ONLY.length && prev ? prev.scenarios.filter((s) => !summary.some((x) => x.name === s.name)).concat(summary) : summary;
  const order = scenarios.map((s) => s.name);
  merged.sort((a, b) => order.indexOf(a.name) - order.indexOf(b.name));
  fs.writeFileSync(path.join(OUT, 'summary.json'), JSON.stringify({
    library: LIB, run: new Date().toISOString(),
    passed: merged.filter((s) => s.ok).length, total: merged.length,
    scenarios: merged, userCheck: users || (prev && prev.userCheck) || null,
  }, null, 1));
  console.log(`\n${summary.length - summary.filter((s) => !s.ok).length}/${summary.length} scenarios identical`);
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(2); });
