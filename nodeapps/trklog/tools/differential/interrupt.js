#!/usr/bin/env node
'use strict';
/*
 * Interrupted confirm: the RPG TLLOADR and the Node.js edition are each
 * stopped in the middle of a confirm, right after the first shipment claim,
 * and the rows they leave behind are compared, then the trip number the
 * next confirm takes.
 *
 *   node tools/differential/interrupt.js [--lib LIB] [--url http://localhost:8472]
 *
 * Each edition: reset, MI1-RM1 04/12, trailer XE108JP, draft 261201043 +
 * 261201044, F10 review.  A blocker job then holds 261201044 with an update
 * lock and F10 confirms: the confirm locks TLCTL, writes the trip header,
 * claims 261201043 and waits for 261201044.  During that wait the job is
 * ended (RPG: ENDJOB *IMMED of the Genie job; Node: /end, which ends the
 * bridge process).  The blocker lets go, the end state of TLCTL, TLTRIP,
 * TLTRPL and TLSHIP is recorded, and one more confirm (MI1-CE1, XA189RN,
 * F9) shows which trip number comes next and that TLCTL is not left locked.
 * Results: test/differential/interrupt.json.
 */
const { execFileSync, spawn } = require('node:child_process');
const fs = require('node:fs');
const path = require('node:path');
const { GenieSession } = require('./genie-driver');
const { reduceGenie, reduceNode } = require('./screen');
const { Bridge } = require('../../lib/db');
const { checkLibrary } = require('../../lib/nativeio');
const { AID, helpers: { hdr, key, opts, toPool, trailer } } = require('./scenarios');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i < 0 ? d : args[i + 1]; };
const LIB = checkLibrary(opt('--lib', process.env.IBMI_BUILD_LIBRARY || ''));
const URL_ = opt('--url', 'http://localhost:8472');
const OUT = path.join(__dirname, '../../test/differential');
const REPO = path.resolve(__dirname, '../../../..');
const SKILL = process.env.GENIE_SKILL_DIR || path.join(process.env.HOME, '.claude/skills/ibmi-interactive-session');
const WAIT_MS = 10000; // well inside the 60 s record wait of TLSHIP

const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const reset = () => execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });

const BEFORE = [
  ...toPool('mi1', '04/12/2026', 'mi1-rm1'),
  ...trailer('XE108JP'),
  opts([['261201043', '1'], ['261201044', '1']]),
  key(AID.F10),
];
const NEXT = [
  hdr('mi1', '04/12/2026', 'mi1-ce1'),
  ...trailer('XA189RN'),
  key(AID.F9),
  key(AID.F10),
  key(AID.F10),
];
const CONFIRM = key(AID.F10);

async function snapshot() {
  const b = new Bridge(LIB);
  try {
    const q = (sql) => b.query(sql + ' with nc');
    const trim = (rows) => rows.map((r) => Object.fromEntries(Object.entries(r).map(([k, v]) => [k, typeof v === 'string' ? v.trimEnd() : v])));
    return {
      TLCTL: trim(await q(`select CTNXTRP from ${LIB}/TLCTL`)),
      TLTRIP: trim(await q(`select TPTRIP, TPSTAT, TPLINE, TPTRLR, TPCRTU from ${LIB}/TLTRIP where TPTRIP >= 1000071 order by TPTRIP`)),
      TLTRPL: trim(await q(`select * from ${LIB}/TLTRPL where TDTRIP >= 1000071 order by TDTRIP, TDSEQ`)).length,
      TLSHIP: trim(await q(`select SHSHIP, SHSTAT, SHTRIP from ${LIB}/TLSHIP where SHSHIP in (261201043, 261201044) or SHTRIP >= 1000071 order by SHSHIP`)),
    };
  } finally { b.close(); }
}

/** A second job holding 261201044 with an update lock until release(). */
async function blocker() {
  const b = new Bridge(LIB);
  await b.start();
  await b.query(`select SHSHIP from ${LIB}/TLSHIP where SHSHIP = 261201044 with rs use and keep exclusive locks`, [], 'L:BLOCK');
  return { release: async () => { try { await b.rollback('L:BLOCK'); } finally { b.close(); } } };
}

const lastLine = (scr) => (scr ? (scr.buffer[23] || '').trim() : '(no screen)');

async function rpgSide() {
  const out = {};
  const g = new GenieSession('TLD-interrupt');
  try {
    // the Genie job must run against LIB before LIB is reset
    g.toMenu();
    await g.checkLibrary(LIB);
    reset();
    let raw = g.call('call tlloadr');
    const job = raw.appJob;
    let scr = reduceGenie(raw['5250']);
    for (const s of BEFORE) { raw = g.put(s(scr)); scr = reduceGenie(raw['5250']); }
    out.review = lastLine(scr);
    const blk = await blocker();
    // F10 confirm: genie_put returns only when a screen comes back
    const put = spawn(path.join(SKILL, 'genie_put.sh'), [g.name, CONFIRM(scr)], { cwd: SKILL, stdio: 'ignore' });
    const done = new Promise((r) => put.on('exit', r));
    await sleep(WAIT_MS);
    out.during = await snapshot();
    execFileSync('ssh', ['dev', `system "ENDJOB JOB(${job.number}/${job.user}/${job.name}) OPTION(*IMMED)"`], { stdio: ['ignore', 'pipe', 'pipe'] });
    out.ended = `ENDJOB ${job.number}/${job.user}/${job.name} OPTION(*IMMED)`;
    await done;
    await blk.release();
    await sleep(2000);
    out.after = await snapshot();
  } finally { if (out.ended) g.end(); else g.signOff(); }
  // the next confirm, in a new job
  const g2 = new GenieSession('TLD-interrupt2');
  try {
    g2.toMenu();
    await g2.checkLibrary(LIB);
    let raw = g2.call('call tlloadr');
    let scr = reduceGenie(raw['5250']);
    for (const s of NEXT) { raw = g2.put(s(scr)); scr = reduceGenie(raw['5250']); }
    out.next = lastLine(scr);
  } finally { g2.signOff(); }
  out.final = await snapshot();
  return out;
}

async function api(p, body, raw) {
  const r = await fetch(URL_ + p, { method: 'POST', body: raw ? body : JSON.stringify(body), headers: { 'Content-Type': raw ? 'text/plain' : 'application/json' } });
  return r.json();
}

async function nodeSide(user) {
  reset();
  const out = {};
  let st = await api('/api/5250/start', { program: 'TLLOADR', library: LIB, user });
  let scr = reduceNode(st.screen);
  for (const s of BEFORE) { const r = await api(`/api/5250/${st.session}/put`, s(scr), true); scr = reduceNode(r.screen); }
  out.review = lastLine(scr);
  const blk = await blocker();
  const pending = api(`/api/5250/${st.session}/put`, CONFIRM(scr), true).catch((e) => ({ error: e.message }));
  await sleep(WAIT_MS);
  out.during = await snapshot();
  await api(`/api/5250/${st.session}/end`, {});
  out.ended = 'POST /api/5250/<session>/end';
  await blk.release();
  await pending;
  await sleep(2000);
  out.after = await snapshot();
  st = await api('/api/5250/start', { program: 'TLLOADR', library: LIB, user });
  scr = reduceNode(st.screen);
  for (const s of NEXT) { const r = await api(`/api/5250/${st.session}/put`, s(scr), true); scr = r.ended ? null : reduceNode(r.screen); }
  out.next = lastLine(scr);
  await api(`/api/5250/${st.session}/end`, {});
  out.final = await snapshot();
  return out;
}

(async () => {
  const rpg = await rpgSide();
  const node = await nodeSide('AIDEMO');
  reset();
  const same = (k) => JSON.stringify(rpg[k]) === JSON.stringify(node[k]);
  const result = {
    library: LIB, run: new Date().toISOString(),
    identical: { during: same('during'), after: same('after'), next: rpg.next === node.next, final: same('final') },
    rpg, node,
  };
  fs.writeFileSync(path.join(OUT, 'interrupt.json'), JSON.stringify(result, null, 1));
  console.log(JSON.stringify(result, null, 1));
  const ok = Object.values(result.identical).every(Boolean);
  console.log(ok ? 'PASS interrupted confirm: identical' : 'FAIL interrupted confirm');
  process.exit(ok ? 0 : 1);
})().catch((e) => { console.error(e); process.exit(2); });
