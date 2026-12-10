#!/usr/bin/env node
'use strict';
// Record golden captures of an RPG program through Genie (the CoderFlow
// ibmi-interactive-session skill), in the format of the shared parity
// contract, so that the Node.js edition can be replayed against them.
//
//   node nodeapps/trklog/test/golden/tools/record-rpg.js \
//        --lib AITSK00163 --dir nodeapps/trklog/test/golden/tldeptr [--flow F01] [--no-reset]
//
// Every flow file <dir>/flows/<id>.json is
//   { "id", "title", "spec": [...], "steps": [ step, ... ] }
// and a step is
//   { "key": "enter|f1..f24|pgup|pgdn",            the AID
//     "cursor": [row, col],                           absolute screen position
//     "fields": { "row,col": "value", ... },          input fields by absolute
//                                                     position (top-most layer)
//     "expect": ["text", ...],                        must appear in the buffer
//                                                     or the error line (checked,
//                                                     reported, never fatal)
//     "note": "..." }
// The recorder turns the symbolic step into the exact POST data string
// (crow=..&ccol=..&aid=..&<idx>=<value>) and records it, so a replay needs
// nothing but the strings.
//
// For every flow it:
//   1. starts a Genie session (named G<id>) and passes Display Program
//      Messages; on the cfdemo menu it checks that the job runs against
//      --lib (DSPLIBL: --lib on the library list, no TL* program or file
//      ahead of it, tools/genie-libl.js) and stops before touching any
//      library when it does not;
//   2. resets the library with trklog/tools/reset-trklog.sh (unless
//      --no-reset) and calls the program from the menu (selection 13: CALL
//      TLDEPTR); the first capture ("start") is the program's first screen;
//   3. sends every step and records post + capture; a step that brings the
//      menu back marks the program as ended (screen null, ended true);
//   4. dumps the database end state (tools/db-state.sh) and stores its
//      difference from the seed state (db-seed.json in <dir>);
//   5. unwinds (F12 out of windows and prompts, F3 out of the program),
//      signs off (menu option 90) and ends the session - in a finally, so
//      also after a failed step, capture or snapshot (the flow is then
//      reported FAILED and the next one runs).
// Output: <dir>/<id>.json.  Session histories stay in /tmp/genie-sessions/G<id>
// for HTML renderings.
const fs = require('fs');
const path = require('path');
const { execFileSync } = require('child_process');

const SKILL = process.env.GENIE_SKILL_DIR ||
  path.join(process.env.HOME, '.claude/skills/ibmi-interactive-session');
const REPO = path.resolve(__dirname, '../../../../..');
const AID = { enter: 241, help: 243, pgup: 244, pgdn: 245, print: 246, clear: 189 };
for (let i = 1; i <= 12; i++) AID['f' + i] = 48 + i;
for (let i = 13; i <= 24; i++) AID['f' + i] = 164 + i;

function arg(name, dflt) {
  const i = process.argv.indexOf('--' + name);
  if (i < 0) return dflt;
  const v = process.argv[i + 1];
  return v === undefined || v.startsWith('--') ? true : v;
}

function sh(cmd, args, opts = {}) {
  return execFileSync(cmd, args, { encoding: 'utf8', stdio: ['ignore', 'pipe', 'pipe'], maxBuffer: 64 << 20, ...opts });
}
function genie(script, ...args) {
  return sh(path.join(SKILL, script), args, { cwd: SKILL });
}
function screenOf(sess) {
  const j = JSON.parse(genie('genie_get.sh', sess));
  if (!j['5250']) throw new Error('not a 5250 screen: ' + Object.keys(j).join(','));
  return j['5250'];
}

// The contract capture: buffer, layers (origin, size, every field with the
// properties Genie returns), error line, cursor.  Normalisation done here
// (documented in README.md): the main layer's null origin becomes 1/1.
function reduce(s) {
  return {
    buffer: s.buffer,
    layers: s.layers.map((l, i) => ({
      row: l.row == null && i === 0 ? 1 : l.row,
      col: l.col == null && i === 0 ? 1 : l.col,
      width: l.width, height: l.height,
      fields: l.fields,
    })),
    error: s.error == null ? '' : s.error,
    cursor: { row: s.crow, col: s.ccol },
  };
}

const { libraryList, checkJobLibrary } = require('../../../tools/genie-libl');

const isMenu = (s) => s.buffer.some((r) => r.includes('Agentic Coding Demo Menu'));
const isSignOn = (s) => s.buffer.some((r) => /Sign On/.test(r));
const isMsgScreen = (s) => s.buffer.some((r) => r.includes('Display Program Messages'));

function topLayer(s) {
  const i = s.layers.length - 1;
  const l = s.layers[i];
  return { l, row0: i === 0 || l.row == null ? 1 : l.row, col0: i === 0 || l.col == null ? 1 : l.col, i };
}

function buildPost(s, step) {
  const { l, row0, col0 } = topLayer(s);
  const parts = [];
  for (const [pos, value] of Object.entries(step.fields || {})) {
    const [r, c] = pos.split(',').map(Number);
    // field row/col are relative to the layer origin (main layer: absolute)
    const rr = row0 === 1 && col0 === 1 ? r : r - row0;
    const cc = row0 === 1 && col0 === 1 ? c : c - col0;
    const f = l.fields.find((x) => x.type === 'I' && x.row === rr && x.col === cc);
    if (!f) throw new Error(`no input field at ${pos} (layer-relative ${rr},${cc})`);
    parts.push(`${f.idx}=${encodeURIComponent(value)}`);
  }
  // Default cursor: where Genie says it is.  Genie reports it relative to the
  // top-most layer; for a window it is made absolute, and when it falls on
  // the window's border or attribute column (a window without input fields
  // reports 1,1) a cell inside the window is used instead: the device ignores
  // an AID key whose cursor is outside the top-most window.
  let cur = step.cursor;
  if (!cur) {
    if (row0 === 1 && col0 === 1) cur = [s.crow, s.ccol];
    else if (s.crow >= 1 && s.ccol >= 2) cur = [row0 + s.crow, col0 + s.ccol];
    else cur = [row0 + 2, col0 + 10];
  }
  const aid = AID[(step.key || 'enter').toLowerCase()];
  if (!aid) throw new Error('unknown key ' + step.key);
  return [`crow=${cur[0]}`, `ccol=${cur[1]}`, `aid=${aid}`, ...parts].join('&');
}

function put(sess, post) {
  const out = genie('genie_put.sh', sess, post);
  const m = out.match(/Screen history: (screen-\d+\.json)/);
  return m ? m[1] : null;
}

function keyed(rows, keys) {
  const m = new Map();
  for (const r of rows) m.set(keys.map((k) => String(r[k]).trimEnd()).join('|'), r);
  return m;
}
const KEYS = { TLTRIP: ['TPTRIP'], TLTRPL: ['TDTRIP', 'TDSEQ'], TLSHIP: ['SHSHIP'], TLDRVR: ['DRDRVR'], TLCTL: ['CTKEY'] };

function dbState(lib) {
  const raw = sh(path.join(__dirname, 'db-state.sh'), [lib]);
  const j = JSON.parse(raw);
  const out = {};
  for (const t of Object.keys(KEYS)) out[t] = j[t].records;
  return out;
}

function dbDiff(seed, now) {
  const d = {};
  for (const [t, keys] of Object.entries(KEYS)) {
    const a = keyed(seed[t], keys);
    const b = keyed(now[t], keys);
    const changed = [], added = [], deleted = [];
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

/** Back to the menu (F12 for a window or prompt, F3 otherwise), sign off, end; never throws. */
function cleanup(sess) {
  try {
    let s = screenOf(sess);
    for (let i = 0; i < 8 && !isMenu(s) && !isSignOn(s); i++) {
      const { row0, col0, i: top } = topLayer(s);
      const win = top > 0;
      put(sess, `crow=${win ? row0 + 1 : 1}&ccol=${win ? col0 + 2 : 1}&aid=${win || i % 2 ? AID.f12 : AID.f3}`);
      s = screenOf(sess);
    }
    if (isMenu(s)) put(sess, 'crow=22&ccol=7&aid=241&0=90');
  } catch (e) {
    console.log(`  cleanup: ${e.message}`);
  }
  try { genie('genie_end.sh', sess); } catch (e) { /* already ended */ }
}

async function recordFlow(id, ctx) {
  const { lib, dir, flowsDir, seedFile, noReset } = ctx;
  const flow = JSON.parse(fs.readFileSync(path.join(flowsDir, id + '.json'), 'utf8'));
  const sess = 'G' + id;
  console.log(`== ${id} ${flow.title}`);
  try { genie('genie_end.sh', sess); } catch (e) { /* not running */ }
  genie('genie_start.sh', sess);
  try {
    let s = screenOf(sess);
    if (isMsgScreen(s)) { put(sess, 'crow=1&ccol=1&aid=241'); s = screenOf(sess); }
    if (!isMenu(s)) throw new Error('menu expected after sign-on:\n' + s.buffer.join('\n'));
    // nothing is reset or written before this job is seen to run against lib
    await checkJobLibrary(libraryList((post) => { put(sess, post); return screenOf(sess); }), lib);
    // the seed state: db-seed.json, or db-seed.json.gz as the sweep stores it
    if (!fs.existsSync(seedFile) && !fs.existsSync(seedFile + '.gz')) {
      sh(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [lib]);
      fs.writeFileSync(seedFile, JSON.stringify(dbState(lib), null, 0) + '\n');
    }
    const seed = JSON.parse(fs.existsSync(seedFile) ? fs.readFileSync(seedFile, 'utf8')
      : require('zlib').gunzipSync(fs.readFileSync(seedFile + '.gz')).toString('utf8'));
    if (!noReset) sh(path.join(REPO, 'trklog/tools/reset-trklog.sh'), [lib]);
    const callPost = 'crow=22&ccol=7&aid=241&0=13';
    let file = put(sess, callPost);
    s = screenOf(sess);
    const rec = { id, title: flow.title, spec: flow.spec || [], library: lib, recorded: new Date().toISOString(),
      call: callPost, start: { screen: reduce(s), history: file }, steps: [] };
    let ended = isMenu(s);
    let n = 0;
    let missing = 0;
    for (const step of flow.steps) {
      n++;
      if (ended) throw new Error(`${id} step ${n}: program already ended`);
      const post = buildPost(s, step);
      file = put(sess, post);
      s = screenOf(sess);
      ended = isMenu(s);
      const r = { n, post, note: step.note || '', history: file, ended, screen: ended ? null : reduce(s) };
      const text = s.buffer.join('\n') + '\n' + (s.error || '');
      const miss = (step.expect || []).filter((t) => !text.includes(t));
      if (miss.length) { missing++; r.expectMissing = miss; console.log(`  step ${n} MISSING ${JSON.stringify(miss)}`); }
      rec.steps.push(r);
      console.log(`  ${String(n).padStart(2)} ${post.padEnd(40)} ${ended ? '(ended)' : (s.buffer[23].trim() || s.error || '').slice(0, 70)}`);
    }
    if (!ended) console.log('  WARNING: program still running at the end of the flow');
    rec.ended = ended;
    rec.db = dbDiff(seed, dbState(lib));
    fs.writeFileSync(path.join(dir, id + '.json'), JSON.stringify(rec, null, 1) + '\n');
    const ch = Object.entries(rec.db).map(([t, v]) => `${t}:${v.changed.length}/${v.added.length}/${v.deleted.length}`).join(' ');
    console.log(`  db changed/added/deleted ${ch}`);
    return missing;
  } finally {
    cleanup(sess);
  }
}

async function main() {
  const lib = String(arg('lib', process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
  const dir = path.resolve(arg('dir', path.join(__dirname, '../tldeptr')));
  const only = arg('flow', null);
  const noReset = arg('no-reset', false);
  if (!lib) throw new Error('--lib required');
  const seedFile = path.join(dir, 'db-seed.json');
  const flowsDir = path.join(dir, 'flows');
  const ids = fs.readdirSync(flowsDir).filter((f) => f.endsWith('.json')).map((f) => f.slice(0, -5)).sort()
    .filter((id) => !only || String(only).split(',').includes(id));
  let failures = 0;
  for (const id of ids) {
    try {
      failures += await recordFlow(id, { lib, dir, flowsDir, seedFile, noReset });
    } catch (e) {
      failures++;
      console.log(`  FAILED ${id}: ${e.message}`);
      // a job that does not run against lib: stop before anything else is touched
      if (/does not run against|would not run against/.test(e.message)) break;
    }
  }
  if (failures) { console.log(`${failures} failure(s) or missing expectation(s)`); process.exitCode = 1; }
}

main().catch((e) => { console.error(e); process.exitCode = 2; });

