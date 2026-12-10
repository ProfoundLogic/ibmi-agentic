#!/usr/bin/env node
'use strict';
// replay-node.js - replays recorded RPG flows (test/golden/<dir>/<id>.json)
// against the Node.js edition through its HTTP API and compares, step by
// step, every screen with the RPG screen Genie captured (buffer, every
// field with its type, position, size, data, attribute and input index,
// the error line and the cursor: tools/differential/screen.js) and the
// database end state (TLTRIP, TLTRPL, TLSHIP, TLDRVR, TLCTL, through the
// same db-state.sh the recorder used) with the RPG's.
//
//   node test/golden/tools/replay-node.js --lib LIB [--dir DIR[,DIR]]
//        [--flow F01,F02] [--url http://localhost:8472] [--user AIDEMO]
//        [--no-db] [--quiet]
//
// Each flow starts from trklog/tools/reset-trklog.sh LIB, like the
// recording.  The session's user is the Genie user of the recording, so
// a schedule stamp (TPSCHU) compares like any other column.
// Exit status 0 when every screen and every database end state matches.

const fs = require('node:fs');
const path = require('node:path');
const zlib = require('node:zlib');
const { execFileSync } = require('node:child_process');
const { diff } = require('../../../tools/differential/screen');

const REPO = path.resolve(__dirname, '../../../../..');
const argv = process.argv.slice(2);
const arg = (n, d) => { const i = argv.indexOf('--' + n); if (i < 0) return d; const v = argv[i + 1]; return v === undefined || v.startsWith('--') ? true : v; };
const LIB = String(arg('lib', process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const URL_ = arg('url', 'http://localhost:8472');
const USER = String(arg('user', 'AIDEMO')).toUpperCase();
const DIRS = String(arg('dir', 'tldeptr,tldeptr-sweep')).split(',').map((d) => path.resolve(__dirname, '..', d));
const ONLY = arg('flow', null);
const NO_DB = !!arg('no-db', false);
const QUIET = !!arg('quiet', false);
const PROGRAM = String(arg('program', 'TLDEPTR')).toUpperCase();

const FIELD_KEYS = ['type', 'row', 'col', 'size', 'data', 'attr', 'idx', 'bypass', 'noRender'];
const pick = (o, keys) => { const r = {}; for (const k of keys) if (o[k] !== undefined) r[k] = o[k]; return r; };
/** Both sides in one shape: layer 0 without an origin, windows with theirs. */
function norm(s) {
  if (!s) return null;
  return {
    buffer: s.buffer,
    layers: s.layers.map((l, i) => ({
      ...(i ? { row: l.row, col: l.col } : {}), width: l.width, height: l.height,
      fields: l.fields.map((f) => pick(f, FIELD_KEYS)),
    })),
    error: s.error || '',
    cursor: { row: s.cursor.row, col: s.cursor.col },
  };
}

function load(file) {
  const b = fs.readFileSync(file);
  return JSON.parse(file.endsWith('.gz') ? zlib.gunzipSync(b).toString('utf8') : b.toString('utf8'));
}

const KEYS = { TLTRIP: ['TPTRIP'], TLTRPL: ['TDTRIP', 'TDSEQ'], TLSHIP: ['SHSHIP'], TLDRVR: ['DRDRVR'], TLCTL: ['CTKEY'] };
function dbState() {
  const j = JSON.parse(execFileSync(path.join(__dirname, 'db-state.sh'), [LIB], { encoding: 'utf8', maxBuffer: 64 << 20 }));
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
/** Columns left out of the comparison (none: the board stamps with the business clock). */
const CLOCK = new Set([]);
function dbCompare(rpg, node) {
  const out = [];
  for (const t of Object.keys(KEYS)) {
    const strip = (x) => JSON.stringify({
      rows: x.rows,
      changed: x.changed.map((c) => ({ key: c.key, columns: Object.fromEntries(Object.entries(c.columns).filter(([k]) => !CLOCK.has(k))) })),
      added: x.added.map((r) => Object.fromEntries(Object.entries(r).filter(([k]) => !CLOCK.has(k)))),
      deleted: x.deleted,
    });
    const a = strip(rpg[t]); const b = strip(node[t]);
    if (a !== b) out.push(`${t}:\n   rpg  ${a.slice(0, 900)}\n   node ${b.slice(0, 900)}`);
  }
  return out;
}

/** POST on a fresh connection (a kept-alive one may be closed by the server while a reset runs). */
function api(p, body, raw) {
  const http = require('node:http');
  const data = raw ? body : JSON.stringify(body);
  return new Promise((resolve, reject) => {
    const req = http.request(URL_ + p, { method: 'POST', agent: false, headers: { 'Content-Type': raw ? 'text/plain' : 'application/json', 'Content-Length': Buffer.byteLength(data) } }, (res) => {
      let t = '';
      res.setEncoding('utf8');
      res.on('data', (c) => { t += c; });
      res.on('end', () => { try { resolve(JSON.parse(t)); } catch (e) { reject(new Error(`${p}: ${t.slice(0, 200)}`)); } });
    });
    req.on('error', reject);
    req.end(data);
  });
}

async function replay(dir, id, seed) {
  const cap = load(fs.existsSync(path.join(dir, id + '.json')) ? path.join(dir, id + '.json') : path.join(dir, id + '.json.gz'));
  execFileSync(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [LIB], { stdio: ['ignore', 'pipe', 'pipe'] });
  const problems = [];
  let same = 0; let total = 0;
  const check = (label, want, got) => {
    total++;
    const d = diff(norm(want), norm(got));
    if (d.length) problems.push(`${label}:\n  ${d.join('\n  ')}`); else same++;
  };
  const st = await api('/api/5250/start', { program: PROGRAM, library: LIB, user: USER });
  if (st.error) throw new Error(`${id}: start: ${st.error}`);
  check('start', cap.start.screen, st.screen);
  let ended = false;
  for (const step of cap.steps) {
    const r = await api(`/api/5250/${st.session}/put`, step.post, true);
    if (r.error && !r.ended) throw new Error(`${id} step ${step.n}: ${JSON.stringify(r.error)}`);
    const label = `step ${step.n} (${step.post}${step.note ? ' - ' + step.note : ''})`;
    if (step.ended || r.ended) {
      total++;
      if (step.ended && r.ended) same++;
      else problems.push(`${label}: ${step.ended ? 'the RPG ended, the Node program did not' : 'the Node program ended, the RPG did not'}${r.error ? ' ' + JSON.stringify(r.error) : ''}`);
      ended = true;
      break;
    }
    check(label, step.screen, r.screen);
  }
  if (!ended) await api(`/api/5250/${st.session}/end`, {});
  let db = 'not compared';
  if (!NO_DB && cap.db) {
    const d = dbCompare(cap.db, dbDiff(seed, dbState()));
    db = d.length ? 'DIFFERS' : 'identical';
    if (d.length) problems.push('database:\n  ' + d.join('\n  '));
  }
  return { id, same, total, db, problems };
}

(async () => {
  if (!LIB) throw new Error('--lib or IBMI_BUILD_LIBRARY');
  let failed = 0; let screens = 0; let screensOk = 0; let flows = 0;
  for (const dir of DIRS) {
    const seed = JSON.parse(fs.readFileSync(fs.existsSync(path.join(dir, 'db-seed.json')) ? path.join(dir, 'db-seed.json') : path.join(dir, '../tldeptr/db-seed.json'), 'utf8'));
    const ids = fs.readdirSync(dir).filter((f) => /^[A-Z]\d+\.json(\.gz)?$/.test(f)).map((f) => f.replace(/\.json(\.gz)?$/, '')).sort()
      .filter((id) => !ONLY || String(ONLY).split(',').includes(id));
    for (const id of ids) {
      const t0 = Date.now();
      const r = await replay(dir, id, seed);
      flows++; screens += r.total; screensOk += r.same;
      const ok = !r.problems.length;
      if (!ok) failed++;
      console.log(`${ok ? 'PASS' : 'FAIL'} ${path.basename(dir)}/${id}: ${r.same}/${r.total} screens identical, database ${r.db} (${Math.round((Date.now() - t0) / 1000)} s)`);
      if (!ok && !QUIET) console.log('  ' + r.problems.slice(0, 3).join('\n  ') + (r.problems.length > 3 ? `\n  ... ${r.problems.length - 3} more` : ''));
    }
  }
  console.log(`\n${flows - failed}/${flows} flows identical, ${screensOk}/${screens} screens`);
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(2); });
