#!/usr/bin/env node
'use strict';
// lock-release-check.js - two board sessions and a third job on the IBM i,
// against the RPG (Genie) and the Node.js edition (HTTP API):
//
//   1. sessions A and B show the board (TLDEPTR) of the business date;
//   2. job X holds trip 1000057 (an exclusive record lock);
//   3. A types 7 on 1000057: pass 1 (no lock) accepts it, then its CHAIN
//      for update waits for X;
//   4. X departs the trip as option 7 would (shipments T, trip D) and
//      commits: A gets the record, finds D, UNLOCKs it and shows TLD0024;
//   5. B types 9 on 1000057 straight away: the record A UNLOCKed must be
//      free at once (TLD0023, trip and shipments A), not held until A's
//      next COMMIT or ROLBK (a 60 s record wait, then TLD0027).
//
//   node tools/lock-release-check.js --lib LIB [--edition node|rpg|both]
//        [--url http://localhost:8472]
// Exit status 0 when every edition run passes.  Each run starts and ends
// with trklog/tools/reset-trklog.sh LIB; Genie sessions are signed off.
// The RPG run first checks that both Genie jobs run against LIB
// (genie-libl.js) and stops before any reset when they do not.

const path = require('node:path');
const { execFile, execFileSync } = require('node:child_process');
const { promisify } = require('node:util');
const { Bridge } = require('../lib/db');
const { checkLibrary } = require('../lib/nativeio');
const { GenieSession } = require('./differential/genie-driver');

const run = promisify(execFile);
const argv = process.argv.slice(2);
const arg = (n, d) => { const i = argv.indexOf('--' + n); return i < 0 ? d : argv[i + 1]; };
const LIB = checkLibrary(String(arg('lib', process.env.IBMI_BUILD_LIBRARY || '')));
const URL_ = arg('url', 'http://localhost:8472');
const EDITIONS = arg('edition', 'both') === 'both' ? ['rpg', 'node'] : [arg('edition')];
const REPO = path.resolve(__dirname, '../../..');
const SKILL = process.env.GENIE_SKILL_DIR || path.join(process.env.HOME, '.claude/skills/ibmi-interactive-session');
const TRIP = 1000057;
const WAIT_MS = 3000;        // how long A waits for X before X commits
const FREE_MS = 15000;       // B's option 9 must finish well inside the 60 s record wait

const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const reset = () => execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });

/** The POST for option `opt` on the board row of `trip`. */
function option(scr, trip, opt) {
  const r = scr.buffer.findIndex((l) => l.slice(4, 11) === String(trip)) + 1;
  const f = scr.layers[0].fields.find((x) => x.type === 'I' && x.row === r && x.col === 2);
  if (!f) throw new Error(`no option field for trip ${trip}`);
  return `crow=${f.row}&ccol=${f.col}&aid=241&${f.idx}=${opt}`;
}

// --- the two editions behind one interface: start() -> screen, put(post) -> screen, close()
function rpgSession(name) {
  const g = new GenieSession(name);
  let started = false;
  return {
    // signed on at the menu, and this job runs against LIB (else it throws)
    async prepare() { started = true; g.toMenu(); await g.checkLibrary(LIB); },
    async start() { return g.call('call tldeptr')['5250']; },
    async put(post) {
      await run(path.join(SKILL, 'genie_put.sh'), [name, post], { cwd: SKILL, timeout: 180000 });
      const { stdout } = await run(path.join(SKILL, 'genie_get.sh'), [name], { cwd: SKILL, maxBuffer: 64 << 20 });
      return JSON.parse(stdout)['5250'];
    },
    async close() { if (started) g.signOff(); },
  };
}

async function api(p, body, raw) {
  const r = await fetch(URL_ + p, { method: 'POST', body: raw ? body : JSON.stringify(body), headers: { 'Content-Type': raw ? 'text/plain' : 'application/json' } });
  return r.json();
}
function nodeSession(user) {
  let id = null;
  return {
    async prepare() { /* the API session is started on LIB itself */ },
    async start() {
      const st = await api('/api/5250/start', { program: 'TLDEPTR', library: LIB, user });
      if (st.error) throw new Error(JSON.stringify(st.error));
      id = st.session;
      return st.screen;
    },
    async put(post) {
      const r = await api(`/api/5250/${id}/put`, post, true);
      if (r.error && !r.ended) throw new Error(JSON.stringify(r.error));
      return r.screen;
    },
    async close() { if (id) await api(`/api/5250/${id}/end`, {}); },
  };
}

async function tripState(b) {
  const t = await b.query(`select tpstat as S from ${LIB}/TLTRIP where tptrip = ? with nc`, [TRIP]);
  const s = await b.query(`select s.shstat as S, count(*) as N from ${LIB}/TLSHIP s join ${LIB}/TLTRPL l on l.tdship = s.shship where l.tdtrip = ? group by s.shstat with nc`, [TRIP]);
  return { trip: t[0] && t[0].S, shipments: Object.fromEntries(s.map((r) => [r.S, Number(r.N)])) };
}

async function check(edition) {
  const out = { edition, checks: [] };
  const ok = (name, pass, detail) => { out.checks.push({ name, pass: !!pass, detail }); };
  const a = edition === 'rpg' ? rpgSession('TLD-LOCK-A') : nodeSession('AIDEMO');
  const b = edition === 'rpg' ? rpgSession('TLD-LOCK-B') : nodeSession('AIDEMO');
  const x = new Bridge(LIB);
  const db = new Bridge(LIB);
  let touched = false;
  try {
    // both Genie jobs must run against LIB before LIB is reset
    await a.prepare();
    await b.prepare();
    touched = true;
    reset();
    const scrA = await a.start();
    const scrB = await b.start();
    await x.start();
    const held = await x.query(`select rrn(t) as R from ${LIB}/TLTRIP t where tptrip = ? with rs use and keep exclusive locks`, [TRIP], 'L:X');
    ok('job X holds the trip', held.length === 1);
    // A's option 7 waits for the record
    let aDone = null;
    const t0 = Date.now();
    const aPut = a.put(option(scrA, TRIP, '7')).then((s) => { aDone = Date.now() - t0; return s; });
    await sleep(WAIT_MS);
    ok('A is waiting for the record', aDone === null, aDone === null ? `still waiting after ${WAIT_MS} ms` : `answered after ${aDone} ms`);
    // X departs the trip as option 7 does and commits
    await x.exec(`update ${LIB}/TLSHIP set shstat = 'T' where shship in (select tdship from ${LIB}/TLTRPL where tdtrip = ?)`, [TRIP], 'L:X');
    await x.exec(`update ${LIB}/TLTRIP set tpstat = 'D' where tptrip = ?`, [TRIP], 'L:X');
    await x.commit('L:X');
    const sa = await aPut;
    const lineA = sa.buffer[23];
    ok('A: TLD0024, the trip changed under it', /cambiato da un altro lavoro \(stato D\)/.test(lineA), `${aDone} ms: ${lineA.trim()}`);
    // B's option 9 at once
    const t1 = Date.now();
    const sb = await b.put(option(scrB, TRIP, '9'));
    const bMs = Date.now() - t1;
    const lineB = sb.buffer[23];
    ok('B: option 9 completes (TLD0023), no TLD0027', /arrivato/i.test(lineB) && !/in uso da un altro lavoro/.test(lineB), lineB.trim());
    ok(`B: answered inside ${FREE_MS / 1000} s (record wait is 60 s)`, bMs < FREE_MS, `${bMs} ms`);
    const st = await tripState(db);
    ok('trip and every shipment now A', st.trip === 'A' && Object.keys(st.shipments).join() === 'A', JSON.stringify(st));
  } catch (e) {
    ok('ran to the end', false, e.message);
  } finally {
    x.close();
    db.close();
    for (const s of [a, b]) { try { await s.close(); } catch (e) { /* ended */ } }
    if (touched) reset();
  }
  return out;
}

(async () => {
  let failed = 0;
  for (const ed of EDITIONS) {
    const r = await check(ed);
    for (const c of r.checks) {
      if (!c.pass) failed++;
      console.log(`${c.pass ? 'PASS' : 'FAIL'} ${ed.padEnd(4)} ${c.name}${c.detail ? ' - ' + c.detail : ''}`);
    }
  }
  console.log(failed ? `${failed} check(s) failed` : 'all checks passed');
  process.exit(failed ? 1 : 0);
})();
