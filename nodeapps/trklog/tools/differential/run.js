#!/usr/bin/env node
'use strict';
/*
 * Differential self-check: an RPG program (through Genie, the
 * ibmi-interactive-session scripts) against its Node.js edition (through
 * the HTTP API), scenario by scenario, each side from a fresh
 * trklog/tools/reset-trklog.sh.  Compares every screen (buffer, fields,
 * error, cursor) and the end state of the program's tables.
 *
 *   node tools/differential/run.js [--program TLLOADR|TLDEPTR] [--lib LIB]
 *        [--tables T1,T2,...] [--url http://localhost:8472] [--out DIR]
 *        [--fresh-rpg] [scenario ...]
 *
 * --program picks the scenario set (SETS below: the program is CALLed from
 * the menu command line on the RPG side and started by name on the Node
 * side); --tables overrides the set's table list.
 *
 * A scenario step is a Genie POST (string or function of the screen), or
 *   { post, expect }  the RPG screen after the post must show `expect`
 *                     (text or RegExp over the buffer and the error line),
 *                     otherwise the scenario FAILS whatever Node shows;
 *   { sql }           an SQL statement run between two keys on both sides
 *                     ({LIB} is replaced by the library);
 *   { hold, where }   another job takes an exclusive record lock on the
 *                     rows of table `hold` selected by `where` and keeps it
 *                     until { release: true } or the end of the scenario.
 * Before any reset, a Genie job must be seen to run against --lib: --lib on
 * its library list and no TL* program or file ahead of it (genie-libl.js);
 * otherwise the run stops before either library is touched.
 * The Node session is started with the user profile of the RPG's Genie job,
 * so a column holding the job user compares like any other column; for
 * TLLOADR a separate check runs a confirm with a different profile
 * (see userCheck).
 *
 * Captures are kept as compact JSON in DIR (default test/differential for
 * TLLOADR, test/differential/<program> otherwise): <scenario>.rpg.json,
 * <scenario>.node.json and summary.json.  The RPG capture is reused until
 * --fresh-rpg or a changed scenario: its key is a digest of the steps with
 * every closure's helper and arguments (fingerprint.js); a capture whose
 * database end state lacks one of the tables of this run (it was recorded
 * with a narrower --tables) is recorded again.  Database end
 * states are stored per table as the row count, a digest of every row, the
 * rows that differ from the freshly reset seed and the seed rows that are
 * gone.
 */
const { execFileSync } = require('node:child_process');
const crypto = require('node:crypto');
const fs = require('node:fs');
const path = require('node:path');
const { GenieSession } = require('./genie-driver');
const { reduceGenie, reduceNode, diff } = require('./screen');
const { fingerprint, captureReusable } = require('./fingerprint');
const { Bridge } = require('../../lib/db');
const { checkLibrary } = require('../../lib/nativeio');

const SETS = { TLLOADR: './scenarios', TLDEPTR: './scenarios-tldeptr' };

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); if (i < 0) return d; const v = args[i + 1]; args.splice(i, 2); return v; };
const flag = (n) => { const i = args.indexOf(n); if (i < 0) return false; args.splice(i, 1); return true; };
const PROGRAM = opt('--program', 'TLLOADR').toUpperCase();
if (!SETS[PROGRAM]) throw new Error(`--program: one of ${Object.keys(SETS).join(', ')}`);
const scenarios = require(SETS[PROGRAM]);
const LIB_ARG = opt('--lib', process.env.IBMI_BUILD_LIBRARY || '');
const URL_ = opt('--url', 'http://localhost:8472');
const OUT = path.resolve(opt('--out', opt('--rpg-cache', path.join(__dirname, '../../test/differential', PROGRAM === 'TLLOADR' ? '' : PROGRAM.toLowerCase()))));
const TABLES = (opt('--tables', '') || scenarios.tables.join(',')).toUpperCase().split(',').filter(Boolean);
const FRESH = flag('--fresh-rpg');
const ONLY = args;
const REPO = path.resolve(__dirname, '../../../..');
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

/** Another job holding an exclusive lock on the selected rows until release(). */
async function hold(step) {
  if (!/^\w+$/.test(step.hold)) throw new Error('hold: a table name');
  const b = new Bridge(LIB);
  await b.start();
  const rows = await b.query(`select rrn(t) as RRN__ from ${LIB}/${step.hold} t where ${step.where} with rs use and keep exclusive locks`, [], 'L:HOLD');
  if (!rows.length) { b.close(); throw new Error(`hold: no ${step.hold} row where ${step.where}`); }
  return { release: async () => { try { await b.rollback('L:HOLD'); } finally { b.close(); } } };
}

/** The non-key steps (sql, hold, release); true when `step` was one. */
async function sideStep(step, held) {
  if (step.sql) { await sqlStep(step.sql); return true; }
  if (step.hold) { held.push(await hold(step)); return true; }
  if (step.release) { while (held.length) await held.pop().release(); return true; }
  return false;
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

async function runRpg(sc, seed) {
  const file = path.join(OUT, `${sc.name}.rpg.json`);
  const fp = fingerprint(sc);
  if (!FRESH && fs.existsSync(file)) {
    const cached = JSON.parse(fs.readFileSync(file, 'utf8'));
    const use = captureReusable(cached, { fingerprint: fp, library: LIB, tables: TABLES });
    if (use.ok) return cached;
    if (use.missing.length) console.log(`${sc.name}: the RPG capture has no ${use.missing.join(', ')}: recording it again`);
  }
  const g = new GenieSession(`TLD-${sc.name}`.slice(0, 30));
  const res = { scenario: sc.name, library: LIB, fingerprint: fp, captured: new Date().toISOString(), screens: [], posts: [], steps: 0, expectations: [] };
  const held = [];
  try {
    // the Genie job must run against LIB before LIB is reset
    g.toMenu();
    await g.checkLibrary(LIB);
    reset();
    const raw = g.call('call ' + PROGRAM.toLowerCase());
    if (raw.appJob) res.job = { user: raw.appJob.user, name: raw.appJob.name, number: raw.appJob.number };
    let scr = reduceGenie(raw['5250']);
    res.screens.push(scr);
    for (const s of sc.steps) {
      const step = norm(s);
      if (await sideStep(step, held)) { res.steps++; continue; }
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
    while (held.length) await held.pop().release();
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
  const st = await api('/api/5250/start', { program: PROGRAM, library: LIB, ...(user ? { user } : {}) });
  if (st.error) throw new Error(typeof st.error === 'string' ? st.error : JSON.stringify(st.error));
  let scr = reduceNode(st.screen);
  res.screens.push(scr);
  let over = false;
  const held = [];
  try {
    for (let i = 0; i < sc.steps.length && i < rpg.steps; i++) {
      const step = norm(sc.steps[i]);
      if (await sideStep(step, held)) { res.steps++; continue; }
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
  } finally { while (held.length) await held.pop().release(); }
  if (!over) await api(`/api/5250/${st.session}/end`, {});
  res.db = await dumpDb(seed);
  return res;
}

/*
 * TPCRTU follows the `user` of /api/5250/start, not the profile the
 * database bridge signs on with: a confirm as a profile that is neither.
 * It reads TLTRIP itself, whatever --tables compares.
 */
async function tripsNow() {
  const b = new Bridge(LIB);
  try { return await b.query(`select tptrip as TPTRIP, tpcrtu as TPCRTU from ${LIB}/TLTRIP with nc`); } finally { b.close(); }
}

async function userCheck(seed) {
  const sc = scenarios.find((s) => s.name === 'auto-fill-confirm');
  const bridge = new Bridge(LIB);
  let bridgeUser;
  try { bridgeUser = (await bridge.start()).user; } finally { bridge.close(); }
  reset();
  const before = new Set((await tripsNow()).map((t) => String(t.TPTRIP)));
  const results = [];
  for (const user of ['TLOPER1', undefined]) {
    await runNode(sc, { steps: sc.steps.length, job: user ? { user } : undefined }, seed);
    // the trip this confirm wrote: the one row that is not in the seed
    const added = (await tripsNow()).filter((t) => !before.has(String(t.TPTRIP)))
      .map((t) => ({ TPTRIP: t.TPTRIP, TPCRTU: String(t.TPCRTU).trimEnd() }));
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
  // nothing is reset until a Genie job is seen to run against LIB
  const probe = new GenieSession('TLD-LIBL-CHECK');
  try {
    probe.toMenu();
    const at = await probe.checkLibrary(LIB);
    console.log(`Genie job library list: ${LIB} at position ${at.position}, nothing ahead of it holds a TL* program or file`);
  } finally { probe.signOff(); }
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
    // start of the Node error text (the text the launcher sends to the menu)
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
    const ok = problems.length === 0;
    const tables = Object.fromEntries(TABLES.map((t) => [t, { rows: rpg.db[t].rows, changed: rpg.db[t].changed.length }]));
    summary.push({
      name: sc.name, title: sc.title, screens: n, screensOk, db: dd.length === 0,
      expectations: `${rpg.expectations.length - missed.length}/${rpg.expectations.length}`,
      tables, ok, seconds: Math.round((Date.now() - t0) / 1000),
    });
    const tableNote = TABLES.map((t) => `${t} ${tables[t].rows} rows/${tables[t].changed} changed`).join(', ');
    console.log(`${ok ? 'PASS' : 'FAIL'} ${sc.name}: ${screensOk}/${n} screens identical, expectations ${rpg.expectations.length - missed.length}/${rpg.expectations.length}, database ${dd.length ? 'DIFFERS' : 'identical'} (${tableNote})`);
    if (!ok) console.log('  ' + problems.slice(0, 4).join('\n  ') + (problems.length > 4 ? `\n  ... ${problems.length - 4} more problems` : ''));
  }
  let users = null;
  if (scenarios.userCheck && (!ONLY.length || ONLY.includes('user-check'))) {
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
    program: PROGRAM, tables: TABLES, library: LIB, run: new Date().toISOString(),
    passed: merged.filter((s) => s.ok).length, total: merged.length,
    scenarios: merged, userCheck: users || (prev && prev.userCheck) || null,
  }, null, 1));
  console.log(`\n${summary.length - summary.filter((s) => !s.ok).length}/${summary.length} scenarios identical`);
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(2); });
