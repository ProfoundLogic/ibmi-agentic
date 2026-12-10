'use strict';
/*
 * Screen helpers shared by the differential runner and the scenarios:
 * reduce a Genie "5250" object to the parity-contract shape, compare two
 * reduced screens, and build Genie POST strings from what is on a screen.
 */

const FIELD_KEYS = ['type', 'row', 'col', 'size', 'data', 'attr', 'idx', 'bypass', 'noRender'];
const LAYER_KEYS = ['row', 'col', 'width', 'height', 'restrictcursor'];

function pick(o, keys) {
  const out = {};
  for (const k of keys) if (o[k] !== undefined) out[k] = o[k];
  return out;
}

/** Genie "5250" object -> { buffer, layers, error, cursor } */
function reduceGenie(s) {
  if (!s) return null;
  return {
    buffer: s.buffer,
    layers: s.layers.map((l) => ({ ...pick(l, LAYER_KEYS), fields: l.fields.map((f) => pick(f, FIELD_KEYS)) })),
    error: s.error || '',
    cursor: { row: s.crow, col: s.ccol },
  };
}

/** Node API screen -> same shape */
function reduceNode(s) {
  if (!s) return null;
  return {
    buffer: s.buffer,
    layers: s.layers.map((l) => ({ ...pick(l, LAYER_KEYS), fields: l.fields.map((f) => pick(f, FIELD_KEYS)) })),
    error: s.error || '',
    cursor: s.cursor,
  };
}

/*
 * Display Program Messages: the messages that belong to the job rather
 * than to the program can never match - the job identity line ("Job
 * 587572/AIDEMO/QPADEV003H started on ...") and, when another session of
 * the shared user profile is signed on, "Message queue AIDEMO is allocated
 * to another job.".  Both sides drop those lines and lay the remaining
 * message lines out again from line 3; everything else is compared.
 */
const JOB_NOTICES = [
  /^Job \d{6}\/\S+\/\S+ started on \d\d\/\d\d\/\d\d at \d\d:\d\d:\d\d in subsystem .*$/,
  /^Message queue \S+ is allocated to another job\.$/,
];
function maskJob(s) {
  if (!s || !/^\s+Display Program Messages\s*$/.test(s.buffer[0] || '')) return s;
  const isMsg = (f) => f.type === 'O' && f.col === 2 && f.size === 76 && f.row >= 3 && f.row <= 18;
  const fields = s.layers[0].fields;
  const kept = fields.filter((f) => isMsg(f) && !JOB_NOTICES.some((re) => re.test(f.data)));
  const others = fields.filter((f) => !isMsg(f));
  const relaid = kept.map((f, i) => ({ ...f, row: 3 + i }));
  const buffer = s.buffer.slice();
  for (let r = 3; r <= 18; r++) buffer[r - 1] = ' '.repeat(80);
  for (const f of relaid) buffer[f.row - 1] = (' ' + f.data).padEnd(80, ' ').slice(0, 80);
  const all = relaid.concat(others).sort((a, b) => (a.row - b.row) || (a.col - b.col));
  return { ...s, buffer, layers: [{ ...s.layers[0], fields: all }].concat(s.layers.slice(1)) };
}

/** Differences between two reduced screens (empty array = identical). */
function diff(a, b) {
  const out = [];
  if (!a || !b) { if (a !== b) out.push(`screen ${a ? 'present' : 'none'} vs ${b ? 'present' : 'none'}`); return out; }
  a = maskJob(a);
  b = maskJob(b);
  for (let i = 0; i < 24; i++) if (a.buffer[i] !== b.buffer[i]) out.push(`buffer row ${i + 1}:\n   rpg  |${a.buffer[i]}|\n   node |${b.buffer[i]}|`);
  if (a.error !== b.error) out.push(`error: rpg "${a.error}" node "${b.error}"`);
  if (JSON.stringify(a.cursor) !== JSON.stringify(b.cursor)) out.push(`cursor: rpg ${JSON.stringify(a.cursor)} node ${JSON.stringify(b.cursor)}`);
  if (a.layers.length !== b.layers.length) out.push(`layers: rpg ${a.layers.length} node ${b.layers.length}`);
  for (let li = 0; li < Math.min(a.layers.length, b.layers.length); li++) {
    const la = a.layers[li];
    const lb = b.layers[li];
    const pa = JSON.stringify(pick(la, LAYER_KEYS));
    const pb = JSON.stringify(pick(lb, LAYER_KEYS));
    if (pa !== pb) out.push(`layer ${li}: rpg ${pa} node ${pb}`);
    const n = Math.max(la.fields.length, lb.fields.length);
    let shown = 0;
    for (let i = 0; i < n; i++) {
      const fa = JSON.stringify(la.fields[i] || null);
      const fb = JSON.stringify(lb.fields[i] || null);
      if (fa !== fb) {
        if (shown++ < 6) out.push(`layer ${li} field ${i}:\n   rpg  ${fa}\n   node ${fb}`);
      }
    }
    if (shown > 6) out.push(`layer ${li}: ${shown - 6} more field differences`);
    if (la.fields.length !== lb.fields.length) out.push(`layer ${li}: ${la.fields.length} fields (rpg) vs ${lb.fields.length} (node)`);
  }
  return out;
}

/** Input-capable fields of the top layer with absolute positions. */
function inputs(s) {
  const li = s.layers.length - 1;
  const l = s.layers[li];
  const recognised = li > 0;
  return l.fields.filter((f) => f.type === 'I').map((f) => ({
    ...f,
    absRow: recognised ? l.row + f.row : f.row,
    absCol: recognised ? l.col + 1 + f.col : f.col,
  }));
}

/** A position inside the top layer (for keys that do not need a field). */
function home(s) {
  const li = s.layers.length - 1;
  if (li > 0) { const l = s.layers[li]; return { row: l.row + 1, col: l.col + 2 }; }
  const ins = inputs(s);
  return ins.length ? { row: ins[0].absRow, col: ins[0].absCol } : { row: 1, col: 1 };
}

function post(fields, at, aid) {
  const parts = [];
  for (const [k, v] of Object.entries(fields || {})) parts.push(`${k}=${encodeURIComponent(v)}`);
  parts.push(`crow=${at.row}`, `ccol=${at.col}`, `aid=${aid}`);
  return parts.join('&');
}

/** Row (absolute) on which `text` appears in the screen buffer, inside the top layer. */
function rowOf(s, text) {
  const i = s.buffer.findIndex((l) => l.includes(text));
  return i < 0 ? null : i + 1;
}

module.exports = { reduceGenie, reduceNode, diff, inputs, home, post, rowOf };
