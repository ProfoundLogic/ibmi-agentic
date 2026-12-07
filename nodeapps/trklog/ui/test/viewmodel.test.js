'use strict';
/*
 * lib/viewmodel.js on the real TLLOADD display file: the view model is a
 * read-only description of the virtual display, consistent with the
 * capture the contract API returns.
 *
 *   - building it never changes the capture;
 *   - inputs[] is the capture's input fields, same idx, same order, same
 *     value, with the DDS field name and subfile rrn;
 *   - window fields are posted at (window row + row, window col + col), the
 *     convention of the Genie captures in the golden files;
 *   - the keys are the record's CAnn/CFnn with their texts, plus paging;
 *   - the line-24 message carries its id, severity and arguments.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const { loadDspf } = require('../../lib/dds');
const { loadMsgf } = require('../../lib/msgf');
const { Display } = require('../../lib/display');
const { buildView, decodeAttr } = require('../../lib/viewmodel');
const P = require('../../programs').TLLOADR;

const vals = (o) => (n) => (o[n] !== undefined ? o[n] : '');
const display = () => new Display(loadDspf(P.dspf), { TLLOADM: loadMsgf(P.msgfs.TLLOADM) });
const session = (d) => ({ program: 'TLLOADR', library: 'LIB', userName: 'AIDEMO', display: d, ended: false });

function selhdr() {
  const d = display();
  d.write('SELHDR', vals({ SCLOCK: '04/12/2026 18:30', SSITE: 'MI1', SDEPDT: '04/12/2026', SCUTOF: '17:00' }), { 31: true });
  d.startRead('SELHDR', {});
  return d;
}

test('building the view never changes the capture', () => {
  const d = selhdr();
  const before = JSON.stringify(d.capture());
  const v = buildView(session(d));
  assert.equal(JSON.stringify(d.capture()), before);
  assert.deepEqual(v.capture, JSON.parse(before));
});

test('inputs are the capture input fields: same idx, order and value, with their DDS names', () => {
  const d = selhdr();
  const v = buildView(session(d));
  const cap = v.capture.layers[0].fields.filter((f) => f.type === 'I');
  assert.deepEqual(v.inputs.map((i) => [i.idx, i.post.row, i.post.col, i.len, i.value]), cap.map((f) => [f.idx, f.row, f.col, f.size, f.data]));
  assert.deepEqual(v.inputs.map((i) => i.name), ['SSITE', 'SDEPDT', 'SLINE']);
  assert.equal(v.inputs[0].ri, true);                // indicator 31: DSPATR(RI PC)
  assert.equal(v.pending, 'SELHDR');
  assert.equal(v.formats[0].fields.SCLOCK.text, '04/12/2026 18:30');
});

test('keys: the CAnn/CFnn of the record being read, with their texts', () => {
  const v = buildView(session(selhdr()));
  assert.deepEqual(v.keys.map((k) => [k.key, k.aid, k.text]), [['Enter', 241, null], ['F3', 51, 'Fine'], ['F4', 52, 'Richiesta'], ['F12', 60, 'Annulla']]);
});

test('a window: its fields are posted at window row + row, window col + col', () => {
  const d = selhdr();
  d.sflWrite('TRLSFL', 1, vals({ WTPLATE: 'XA189RN', WTTYPE: 'SR', WTPLTS: 33 }), {});
  d.sflWrite('TRLSFL', 2, vals({ WTPLATE: 'XE103MV', WTTYPE: 'SR', WTPLTS: 33 }), {});
  d.write('TRLCTL', vals({ WTTITL: 'Semirimorchi liberi: MI1' }), { 65: true });
  d.startRead('TRLCTL', { 65: true });
  const v = buildView(session(d));
  assert.deepEqual(v.window && [v.window.rec, v.window.row, v.window.col], ['TRLCTL', 5, 30]);
  const opts = v.inputs.filter((i) => i.name === 'WTOPT');
  // trailer row k is posted as crow=9+k&ccol=32 in every golden capture
  assert.deepEqual(opts.map((i) => [i.rrn, i.post.row, i.post.col]), [[1, 9, 32], [2, 10, 32]]);
  const ctl = v.formats.find((f) => f.name === 'TRLCTL');
  assert.equal(ctl.subfile.rows.length, 2);
  assert.equal(ctl.subfile.rows[0].fields.WTPLATE.text, 'XA189RN');
  // the screen under the window is there, as background without positions
  const bg = v.formats.find((f) => f.name === 'SELHDR');
  assert.equal(bg.background, true);
  assert.equal(bg.fields.SCLOCK.text, '04/12/2026 18:30');
  assert.equal(bg.fields.SCLOCK.post, undefined);
  assert.equal(v.inputs.some((i) => i.name === 'SSITE'), false);   // only the window's fields take input
  // CA12 of the window, and system paging (SFLSIZ 50 > SFLPAG 12)
  assert.deepEqual(v.keys.map((k) => [k.key, k.type]), [['Enter', 'ENTER'], ['F12', 'CA'], ['PageUp', 'SYSTEM'], ['PageDown', 'SYSTEM']]);
});

test('the line-24 message: id, severity and arguments from TLLOADM', () => {
  const d = selhdr();
  // as the program does it: QMHSNDPM, a MSGSFL record with the key, MSGCTL with 40 on
  const key = d.sendMsg('TLL0035', 'TLLOADM', '22'.padEnd(20) + '23'.padEnd(20));   // message data: two *CHAR 20
  d.sflWrite('MSGSFL', 1, vals({ MSGKEY: key }), {});
  d.write('MSGCTL', vals({}), { 40: true });
  d.startRead('SELHDR', {});
  const v = buildView(session(d));
  assert.ok(v.message, 'a message is shown');
  assert.equal(v.message.id, 'TLL0035');
  assert.equal(v.message.sev, 0);
  assert.deepEqual(v.message.args.map((a) => a.trim()), ['22', '23']);
});

test('attribute bytes decode to colour and display attributes', () => {
  assert.deepEqual(decodeAttr('28'), { color: 'red', ri: false, ul: false, hi: false, nd: false });
  assert.deepEqual(decodeAttr('22'), { color: 'white', ri: false, ul: false, hi: true, nd: false });
  assert.equal(decodeAttr('25').ri, true);
  assert.equal(decodeAttr('27').nd, true);
});

test('an ended session and a session still starting', () => {
  assert.equal(buildView({ program: 'TLLOADR', library: 'L', ended: true, error: { message: 'x' } }).state, 'ended');
  assert.equal(buildView({ program: 'TLLOADR', library: 'L', ended: false }).state, 'starting');
});
