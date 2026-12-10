'use strict';
/*
 * Read-only view model of a 5250 session, for the branded web UI.
 *
 * The parity contract (/api/5250/...) gives the browser Genie's screen
 * capture: characters, fields and attributes by position.  A designed UI
 * needs to know more: which record formats are on the screen, the value of
 * each named field, which input field (capture idx) belongs to which DDS
 * field or subfile row, the function keys the record being read enables,
 * and the message on line 24 with its message id.  All of it is already in
 * the virtual display (lib/display.js); this module only reads it.
 *
 *   buildView(session) -> {
 *     state: 'screen' | 'inquiry' | 'ended' | 'starting',
 *     program, library, user,
 *     pending: record format being read (EXFMT),
 *     window: { rec, row, col, h, w, layer } of the top window, or null,
 *     formats: [ { name, layer, window, background, fields:{NAME:field},
 *                  constants:[field], subfile:{ name, top, page, total, rows:[{rrn, fields}] } } ],
 *     inputs:  [ { idx, rec, name, rrn, len, value, post:{row,col} } ]   (idx = capture idx)
 *     keys:    [ { key:'F3', aid:51, text:'Fine', type:'CA' } ... ]
 *     cursor:  the cursor Genie reports (as in the capture),
 *     postCursor: the cursor in the coordinates a 5250 client posts,
 *     error:   operator error (e.g. "Function key not allowed."),
 *     message: { text, id, sev, args, row, col } on line 24, or null
 *              (row/col: the cursor on the message line, where Page
 *              Down/Up roll the messages instead of the screen),
 *     capture: the same object GET /api/5250/<s>/screen returns
 *   }
 *
 * Coordinates.  A field's `row`/`col` are those of the DDS (window-relative
 * inside a window).  `post` is where a 5250 client puts the cursor for that
 * field when it posts: the screen position on the main screen, and
 * (window row + row, window col + col) inside a window, the convention of
 * every Genie capture in trklog/tests/golden (the trailer window option of
 * row k is posted as crow=9+k&ccol=32).
 *
 * Nothing here changes the display, the program or the session: capture()
 * and the getters are pure.  Calling buildView never affects what the
 * contract API returns.
 */

const ROWS = 24;
const COLS = 80;

function hex(a) { return a.toString(16).toUpperCase().padStart(2, '0'); }
function rtrim(s) { return String(s || '').replace(/ +$/, ''); }

function indOn(ind, conds) {
  for (const c of conds || []) {
    const v = !!ind[c.n];
    if (c.not ? v : !v) return false;
  }
  return true;
}

/** Decoded attribute byte: colour and display attributes. */
function decodeAttr(a) {
  if (typeof a === 'string') a = parseInt(a, 16);
  const nd = (a & 0x07) === 0x07;
  const group = a & 0x18;
  const alt = (a & 0x02) !== 0;
  const color = group === 0x00 ? (alt ? 'white' : 'green')
    : group === 0x08 ? 'red'
      : group === 0x10 ? (alt ? 'yellow' : 'turquoise')
        : (alt ? 'blue' : 'pink');
  return { color, ri: !nd && !!(a & 0x01), ul: !nd && !!(a & 0x04), hi: !nd && color === 'white', nd };
}

const AIDS = { ENTER: 241, PAGEUP: 244, PAGEDOWN: 245 };
function aidOf(key) {
  const m = /^F(\d+)$/.exec(key);
  if (!m) return AIDS[key.toUpperCase()];
  const n = Number(m[1]);
  return n <= 12 ? 48 + n : 164 + n;
}

/** Message id, severity and arguments of a line-24 text (template match). */
function messageInfo(display, text) {
  if (!text) return null;
  const q = display.msgq.slice().reverse().find((m) => m.text.slice(0, 76).replace(/ +$/, '') === text);
  if (!q) return { text, id: null, sev: null, args: [] };
  let sev = null;
  let args = [];
  for (const mf of Object.values(display.msgfs)) {
    const def = mf[String(q.id).toUpperCase()];
    if (!def) continue;
    sev = def.sev;
    // &1..&n become capture groups; the rest of the template is literal
    const order = [];
    const re = new RegExp('^' + def.text.split(/(&\d+)/).map((part) => {
      const m = /^&(\d+)$/.exec(part);
      if (m) { order.push(Number(m[1])); return '(.*?)'; }
      return part.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    }).join('') + '$', 's');
    const mm = re.exec(q.text);
    if (mm) {
      args = [];
      order.forEach((n, i) => { args[n - 1] = mm[i + 1]; });
    }
    break;
  }
  return { text, full: q.text, id: String(q.id).toUpperCase(), sev, args };
}

function fieldEntry(f, post) {
  const at = decodeAttr(f.attr);
  const e = {
    name: f.name || null,
    row: f.row,
    col: f.col,
    len: f.len,
    text: rtrim(String(f.text).slice(0, f.len)),
    attr: hex(f.attr),
    color: at.color,
  };
  if (at.ri) e.ri = true;
  if (at.hi) e.hi = true;
  if (at.nd) e.nd = true;
  if (f.input) e.input = true;
  if (f.rrn !== undefined) e.rrn = f.rrn;
  if (post) e.post = post;
  return e;
}

/** Keys the record being read accepts (DDS CAnn/CFnn with their text). */
function keysOf(display) {
  const p = display.pending;
  if (!p) return [];
  const rec = p.rec;
  const out = [{ key: 'Enter', aid: AIDS.ENTER, text: null, type: 'ENTER' }];
  for (const k of rec.src.kw) {
    const m = /^C([AF])(\d\d)$/.exec(k.kw);
    if (!m || !indOn(p.ind, k.ind)) continue;
    const q = k.params.find((x) => x && typeof x === 'object' && 'q' in x);
    const key = 'F' + Number(m[2]);
    out.push({ key, aid: aidOf(key), text: q ? q.q : null, type: 'C' + m[1] });
  }
  const win = display.topWindow();
  const sflShown = rec.sfl && (win ? win.sflDsp : display.mainShown && display.mainShown.sflDsp);
  const sysPaging = sflShown && rec.sflsiz && rec.sflpag && rec.sflsiz > rec.sflpag;
  if (rec.rolldown !== null || sysPaging) out.push({ key: 'PageUp', aid: AIDS.PAGEUP, text: null, type: rec.rolldown !== null ? 'ROLL' : 'SYSTEM' });
  if (rec.rollup !== null || sysPaging) out.push({ key: 'PageDown', aid: AIDS.PAGEDOWN, text: null, type: rec.rollup !== null ? 'ROLL' : 'SYSTEM' });
  return out;
}

/** Group painted fields into record formats (subfile rows under their control record). */
function formatsOf(display, list, layer, win, background) {
  const byRec = new Map();
  const post = (f) => (win ? { row: win.W.row + f.row, col: win.W.col + f.col } : { row: f.row, col: f.col });
  const get = (name) => {
    if (!byRec.has(name)) {
      byRec.set(name, { name, layer, window: win ? { row: win.W.row, col: win.W.col, h: win.W.h, w: win.W.w } : null, background: !!background, fields: {}, constants: [] });
    }
    return byRec.get(name);
  };
  const sorted = list.slice().sort((a, b) => (a.row - b.row) || (a.col - b.col));
  for (const f of sorted) {
    if (!f.rec || f.sflend) continue;
    const def = display.recs[f.rec];
    if (def && def.isSfl) {
      if (def.sflmsgrcd) continue;              // message subfile: see message
      const ctlName = def.ctl ? def.ctl.name : f.rec;
      const ctl = get(ctlName);
      ctl.subfile = ctl.subfile || { name: f.rec, rows: [] };
      let row = ctl.subfile.rows.find((r) => r.rrn === f.rrn);
      if (!row) { row = { rrn: f.rrn, line: f.row, fields: {} }; ctl.subfile.rows.push(row); }
      if (f.name) row.fields[f.name] = fieldEntry(f, background ? null : post(f));
      continue;
    }
    const r = get(f.rec);
    const e = fieldEntry(f, background ? null : post(f));
    if (f.name) r.fields[f.name] = e;
    else r.constants.push(e);
  }
  for (const r of byRec.values()) {
    if (!r.subfile) continue;
    const def = display.recs[r.name];
    const holder = win || display.mainShown;
    r.subfile.page = def ? def.sflpag : null;
    r.subfile.top = holder && holder.topRrn ? holder.topRrn : 1;
    r.subfile.total = display.sflCount(r.subfile.name);
    r.subfile.rows.sort((a, b) => a.rrn - b.rrn);
  }
  return [...byRec.values()];
}

function screenView(session) {
  const d = session.display;
  const capture = d.capture();
  const win = d.topWindow();
  const recognised = win ? d.recognised(win) : false;
  const formats = [];
  formats.push(...formatsOf(d, d.main, 0, null, !!win));
  if (win) formats.push(...formatsOf(d, win.fields, recognised ? 1 : 0, win, false));

  // input fields: index = capture idx (same order as display.inputFields)
  const inputs = d.inputFields().map((x, idx) => {
    const f = x.f;
    const post = win ? { row: win.W.row + f.row, col: win.W.col + f.col } : { row: f.row, col: f.col };
    return {
      idx,
      rec: f.sfl ? (d.recs[f.sfl] && d.recs[f.sfl].ctl ? d.recs[f.sfl].ctl.name : f.rec) : f.rec,
      sfl: f.sfl || null,
      name: f.name,
      rrn: f.rrn === undefined ? null : f.rrn,
      len: f.len,
      value: rtrim(f.text),
      attr: hex(f.attr),
      ri: !!(f.attr & 0x01) && (f.attr & 0x07) !== 0x07,
      post,
      abs: x.abs,
    };
  });

  // the cursor as a client would post it
  let postCursor = { row: capture.cursor.row, col: capture.cursor.col };
  if (win) {
    const at = inputs.find((i) => i.abs.row === d.cursor.row && d.cursor.col >= i.abs.col && d.cursor.col < i.abs.col + i.len);
    if (at) postCursor = { row: at.post.row, col: at.post.col + (d.cursor.col - at.abs.col) };
    else if (!inputs.length && d.cursor.row === 1 && d.cursor.col === 1) {
      // a window without input fields: the cursor goes inside it (restricted cursor)
      postCursor = { row: win.W.row + 1, col: win.W.col + 2 };
    } else postCursor = { row: d.cursor.row, col: d.cursor.col };
  }
  inputs.forEach((i) => { delete i.abs; });

  const top = capture.layers[capture.layers.length - 1];
  const line24 = capture.buffer[ROWS - 1].slice(1, 77).replace(/ +$/, '');
  const msgShown = d.main.some((f) => f.row === ROWS && f.rec && d.recs[f.rec] && d.recs[f.rec].sflmsgrcd);
  return {
    state: 'screen',
    pending: d.pending ? d.pending.rec.name : null,
    window: win ? { rec: win.rec, row: win.W.row, col: win.W.col, h: win.W.h, w: win.W.w, layer: recognised ? 1 : 0 } : null,
    formats,
    inputs,
    keys: keysOf(d),
    cursor: capture.cursor,
    postCursor,
    error: capture.error || '',
    message: msgShown ? withRow(messageInfo(d, line24)) : null,
    layers: capture.layers.length,
    topLayer: { row: top.row || 1, col: top.col || 1, width: top.width, height: top.height },
    capture,
  };
}

/** The message line's position, where a client puts the cursor to roll the messages. */
function withRow(m) { return m ? Object.assign(m, { row: ROWS, col: 2 }) : null; }

/** The Display Program Messages inquiry (an unhandled RPG error). */
function inquiryView(session) {
  const capture = session.progmsg.capture();
  const top = capture.layers[capture.layers.length - 1];
  const inputs = top.fields.filter((f) => f.type === 'I').map((f) => ({ idx: f.idx, rec: null, name: null, rrn: null, len: f.size, value: f.data || '', post: { row: f.row, col: f.col } }));
  return {
    state: 'inquiry',
    pending: null,
    window: null,
    formats: [],
    inputs,
    keys: [{ key: 'Enter', aid: 241, text: null, type: 'ENTER' }, { key: 'F3', aid: 51, text: null, type: 'CA' }, { key: 'F12', aid: 60, text: null, type: 'CA' }],
    cursor: capture.cursor,
    postCursor: { row: capture.cursor.row, col: capture.cursor.col },
    error: capture.error || '',
    message: null,
    capture,
  };
}

function buildView(session) {
  const base = { program: session.program, library: session.library, user: session.userName || session.user || null };
  if (session.ended) return { ...base, state: 'ended', error: session.error ? session.error.message : null };
  if (!session.display) return { ...base, state: 'starting' };
  if (session.inquiry && session.progmsg) return { ...base, ...inquiryView(session) };
  return { ...base, ...screenView(session) };
}

module.exports = { buildView, decodeAttr, messageInfo, ROWS, COLS };
