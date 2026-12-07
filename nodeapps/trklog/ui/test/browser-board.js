'use strict';
/*
 * The Departure Board (TLDEPTR) through the branded UI, which has no board
 * views yet: every screen is drawn by the shell's generic renderer from the
 * capture.  Flows recorded from the RPG (test/golden/tldeptr/<id>.json) are
 * replayed the way an operator works the page (ui/test/browser-agent.js:
 * click a field, type, arrow keys to the cursor, press the key or click its
 * button), and for every step:
 *
 *   - the UI posts the recorded RPG post: the same fields with the same
 *     values, cursor and AID (parameter order aside, see samePost);
 *   - the session's screen after it is the RPG's (tools/differential/screen.js);
 *   - the board renders as the generic screen, with no page errors;
 *
 * and the database end state of the flow is the RPG's (TLTRIP, TLTRPL,
 * TLSHIP, TLDRVR, TLCTL against the recording's seed, as
 * test/golden/tools/replay-node.js compares it).
 *
 *   node ui/test/browser-board.js --lib LIB [--flow F01,F02] [--url http://127.0.0.1:8472]
 *        [--user AIDEMO] [--shots DIR]
 *
 * Each flow starts from trklog/tools/reset-trklog.sh LIB.
 */
const fs = require('fs');
const path = require('path');
const http = require('http');
const readline = require('readline');
const { spawn, execFileSync } = require('child_process');
const { diff } = require('../../tools/differential/screen');

const REPO = path.resolve(__dirname, '../../../..');
const GOLD = path.resolve(__dirname, '../../test/golden/tldeptr');
const argv = process.argv.slice(2);
const arg = (n, d) => { const i = argv.indexOf('--' + n); return i < 0 ? d : argv[i + 1]; };
const LIB = String(arg('lib', process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const URL_ = String(arg('url', 'http://127.0.0.1:8472')).replace(/\/$/, '');
const USER = String(arg('user', 'AIDEMO')).toUpperCase();
const FLOWS = String(arg('flow', 'F01,F02,F04,F06,F10,F12,F13,F18')).split(',');
const SHOTS = arg('shots', null);

// ------------------------------------------------------------ the browser agent
const agent = spawn(process.execPath, [path.join(__dirname, 'browser-agent.js')], { stdio: ['pipe', 'pipe', 'inherit'] });
const answers = [];
let waiting = null;
readline.createInterface({ input: agent.stdout }).on('line', (l) => { const a = JSON.parse(l); if (waiting) { const w = waiting; waiting = null; w(a); } else answers.push(a); });
function call(cmd) {
  return new Promise((resolve, reject) => {
    const done = (a) => (a.ok ? resolve(a) : reject(new Error(a.error)));
    if (answers.length) done(answers.shift()); else waiting = done;
    agent.stdin.write(JSON.stringify(cmd) + '\n');
  });
}

// ------------------------------------------------------------ server and database
function get(p) {
  return new Promise((resolve, reject) => {
    http.get(URL_ + p, { agent: false }, (res) => {
      let t = '';
      res.setEncoding('utf8');
      res.on('data', (c) => { t += c; });
      res.on('end', () => { try { resolve(JSON.parse(t)); } catch (e) { reject(new Error(p + ': ' + t.slice(0, 200))); } });
    }).on('error', reject);
  });
}
const FIELD_KEYS = ['type', 'row', 'col', 'size', 'data', 'attr', 'idx', 'bypass', 'noRender'];
const pick = (o, keys) => { const r = {}; for (const k of keys) if (o[k] !== undefined) r[k] = o[k]; return r; };
function norm(s) {
  if (!s) return null;
  return {
    buffer: s.buffer,
    layers: s.layers.map((l, i) => ({ ...(i ? { row: l.row, col: l.col } : {}), width: l.width, height: l.height, fields: l.fields.map((f) => pick(f, FIELD_KEYS)) })),
    error: s.error || '',
    cursor: { row: s.cursor.row, col: s.cursor.col },
  };
}
const KEYS = { TLTRIP: ['TPTRIP'], TLTRPL: ['TDTRIP', 'TDSEQ'], TLSHIP: ['SHSHIP'], TLDRVR: ['DRDRVR'], TLCTL: ['CTKEY'] };
function dbState() {
  const j = JSON.parse(execFileSync(path.resolve(__dirname, '../../test/golden/tools/db-state.sh'), [LIB], { encoding: 'utf8', maxBuffer: 64 << 20 }));
  const out = {};
  for (const t of Object.keys(KEYS)) out[t] = j[t].records;
  return out;
}
function keyed(rows, keys) { const m = new Map(); for (const r of rows) m.set(keys.map((k) => String(r[k]).trimEnd()).join('|'), r); return m; }
function dbDiff(seed, now) {
  const d = {};
  for (const [t, keys] of Object.entries(KEYS)) {
    const a = keyed(seed[t], keys);
    const b = keyed(now[t], keys);
    const changed = []; const added = []; const deleted = [];
    for (const [k, r] of b) {
      if (!a.has(k)) added.push(r);
      else {
        const o = a.get(k);
        const cols = Object.keys(r).filter((c) => JSON.stringify(r[c]) !== JSON.stringify(o[c]));
        if (cols.length) changed.push({ key: k, columns: Object.fromEntries(cols.map((c) => [c, { before: o[c], after: r[c] }])) });
      }
    }
    for (const k of a.keys()) if (!b.has(k)) deleted.push(k);
    d[t] = { rows: now[t].length, changed, added, deleted };
  }
  return d;
}
function dbCompare(rpg, node) {
  const out = [];
  for (const t of Object.keys(KEYS)) {
    const a = JSON.stringify(rpg[t]);
    const b = JSON.stringify(node[t]);
    if (a !== b) out.push(`${t}: rpg ${a.slice(0, 400)} | ui ${b.slice(0, 400)}`);
  }
  return out;
}

function parsePost(post) {
  const fields = []; let crow = null; let ccol = null; let aid = null;
  for (const part of post.split('&')) {
    const i = part.indexOf('=');
    const k = part.slice(0, i); const v = part.slice(i + 1);
    if (k === 'crow') crow = Number(v); else if (k === 'ccol') ccol = Number(v); else if (k === 'aid') aid = Number(v);
    else fields.push([Number(k), decodeURIComponent(v)]);
  }
  return { fields, crow, ccol, aid };
}

/**
 * The same post: the same parameters with the same values.  The board's
 * recordings list the fields after the AID (the order Genie sent them in),
 * the UI lists them first; the server reads parameters by name.
 */
function samePost(a, b) {
  const canon = (p) => String(p).split('&').sort().join('&');
  return canon(a) === canon(b);
}

async function flow(id, seed) {
  const cap = JSON.parse(fs.readFileSync(path.join(GOLD, id + '.json'), 'utf8'));
  execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });
  const problems = [];
  let posts = 0; let postsSame = 0; let screens = 0; let screensSame = 0;
  const op = await call({ cmd: 'open', url: `${URL_}/?program=TLDEPTR&library=${LIB}&user=${USER}` });
  const sid = op.session;
  const look = async (label, want) => {
    screens++;
    const got = await get(`/api/5250/${sid}/screen`);
    const d = diff(norm(want), norm(got.screen));
    const ui = (await call({ cmd: 'eval', expr: '(() => { const s = document.querySelector("[data-screen]"); return s ? s.getAttribute("data-screen") : null; })()' })).value;
    if (d.length) problems.push(`${label}: screen differs\n    ${d.slice(0, 4).join('\n    ')}`);
    else if (ui !== 'generic') problems.push(`${label}: drawn as ${ui}, not the generic screen`);
    else screensSame++;
  };
  await look('start', cap.start.screen);
  let n = 0;
  for (const step of cap.steps) {
    const p = parsePost(step.post);
    const r = await call({ cmd: 'act', fields: p.fields, crow: p.crow, ccol: p.ccol, aid: p.aid, click: (n++ % 2) === 1 });
    posts++;
    const label = `step ${step.n} (${step.post}${step.note ? ' - ' + step.note : ''})`;
    if (samePost(r.posted, step.post)) postsSame++; else problems.push(`${label}: posted ${r.posted}`);
    if (step.ended || r.state === 'ended') {
      screens++;
      if (step.ended && r.state === 'ended') screensSame++;
      else problems.push(`${label}: ${step.ended ? 'the RPG ended, the UI session did not' : 'the UI session ended, the RPG did not'}`);
      break;
    }
    if (SHOTS) await call({ cmd: 'shot', path: path.join(SHOTS, `board-${id}-${step.n}.png`) });
    await look(label, step.screen);
  }
  const errs = (await call({ cmd: 'errors' })).errors;
  if (errs.length) problems.push('page errors: ' + errs.join('; '));
  await call({ cmd: 'close' });
  let db = 'not compared';
  if (cap.db) {
    // the session has ended (F3) or was ended by closing the page
    await new Promise((r) => setTimeout(r, 1500));
    const d = dbCompare(cap.db, dbDiff(seed, dbState()));
    db = d.length ? 'DIFFERS' : 'identical';
    if (d.length) problems.push('database: ' + d.join('\n  '));
  }
  return { id, title: cap.title, posts, postsSame, screens, screensSame, db, problems };
}

(async () => {
  if (!LIB) throw new Error('--lib or IBMI_BUILD_LIBRARY');
  if (SHOTS) fs.mkdirSync(SHOTS, { recursive: true });
  const seed = JSON.parse(fs.readFileSync(path.join(GOLD, 'db-seed.json'), 'utf8'));
  let failed = 0;
  for (const id of FLOWS) {
    const r = await flow(id, seed);
    const ok = !r.problems.length;
    if (!ok) failed++;
    console.log(`${ok ? 'PASS' : 'FAIL'} ${id} ${r.title}: posts ${r.postsSame}/${r.posts} identical, screens ${r.screensSame}/${r.screens} identical, database ${r.db}`);
    if (!ok) console.log('  ' + r.problems.slice(0, 4).join('\n  '));
  }
  console.log(`\n${FLOWS.length - failed}/${FLOWS.length} board flows identical through the branded UI`);
  await call({ cmd: 'quit' }).catch(() => {});
  execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); agent.kill(); process.exit(2); });
