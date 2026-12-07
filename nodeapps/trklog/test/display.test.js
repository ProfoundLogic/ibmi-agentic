'use strict';
// DDS parsing and the virtual 5250 display, on the real TLLOADD/TLLOADM sources.
const test = require('node:test');
const assert = require('node:assert/strict');
const { loadDspf } = require('../lib/dds');
const { loadMsgf } = require('../lib/msgf');
const { Display, parsePost } = require('../lib/display');
const { ProgramMessages } = require('../lib/progmsg');
const P = require('../programs').TLLOADR;

const vals = (o) => (n) => (o[n] !== undefined ? o[n] : '');
const display = () => new Display(loadDspf(P.dspf), { TLLOADM: loadMsgf(P.msgfs.TLLOADM) });

test('DDS parser reads every record format and keyword', () => {
  const d = loadDspf(P.dspf);
  assert.deepEqual(d.order.slice(0, 3), ['SELHDR', 'SITESFL', 'SITECTL']);
  const ctl = d.records.POOLCTL;
  assert.ok(ctl.kw.some((k) => k.kw === 'SFLCTL'));
  const sopt = d.records.POOLSFL.fields.find((f) => f.name === 'SOPT');
  assert.equal(sopt.row, 9);
  assert.equal(sopt.col, 2);
  assert.equal(sopt.usage, 'B');
});

test('message file: first-level text of TLLOADM', () => {
  const m = loadMsgf(P.msgfs.TLLOADM);
  assert.equal(m.TLL0060.text, 'Nessuna spedizione su questa linea.');
});

test('a record renders like Genie reports it: buffer, input fields, idx', () => {
  const d = display();
  d.write('SELHDR', vals({ SCLOCK: '04/12/2026 18:30', SSITE: 'MI1', SDEPDT: '04/12/2026', SCUTOF: '17:00' }), {});
  const c = d.capture();
  assert.equal(c.buffer[0], ' TLLOADR                 Costruzione carico di linea           04/12/2026 18:30 ');
  const ins = c.layers[0].fields.filter((f) => f.type === 'I');
  assert.deepEqual(ins.map((f) => [f.row, f.col, f.size, f.idx, f.attr, f.data]), [
    [5, 33, 3, 0, '24', 'MI1'], [6, 33, 10, 1, '24', '04/12/2026'], [7, 33, 7, 2, '24', ''],
  ]);
});

test('OVERLAY deletes a record it overlaps, also its lines outside the new record', () => {
  const d = display();
  d.write('SELHDR', vals({ SCUTOF: '17:00' }), {});
  d.write('POOLFTR', vals({}), {});   // lines 21-23 overlap SELHDR (1-23)
  d.write('NOROWS', vals({}), {});
  const c = d.capture();
  assert.equal(c.buffer[8].trim(), '');  // SELHDR "Cut-off Express" on line 9 is gone
  assert.equal(c.buffer[9].trim(), 'Nessuna spedizione su questa linea.');
});

test('READC on a subfile with no records is an inactive subfile', () => {
  assert.deepEqual(display().readc('POOLSFL'), { inactive: true });
});

test('parsePost reads the Genie POST string', () => {
  assert.deepEqual(parsePost('0=mi1&2=a%20b&crow=5&ccol=33&aid=241'), { crow: 5, ccol: 33, aid: 241, fields: { 0: 'mi1', 2: 'a b' } });
});

test('unhandled error: Display Program Messages inquiry and its replies', () => {
  const pm = new ProgramMessages({ jobNumber: '000001', user: 'AIDEMO', device: 'NODEJS', started: new Date(2026, 11, 7, 11, 48, 3) });
  pm.inquiry({ rpgStatus: 1255, file: 'TLLOADD' }, 'TLLOADR', 1251);
  let c = pm.capture();
  assert.equal(c.buffer[0].trim(), 'Display Program Messages');
  assert.equal(c.buffer[3], ' Session or device error occurred in file TLLOADD (C G D F).                    ');
  assert.equal(pm.input(parsePost('0=X&crow=20&ccol=18&aid=241')), null);
  c = pm.capture();
  assert.equal(c.buffer[23].trim(), 'Reply value entered is not valid.                                            +'.trim());
  assert.deepEqual(pm.input(parsePost('0=g&crow=20&ccol=18&aid=241')), { getin: true });
  pm.inquiry({ rpgStatus: 1255, file: 'TLLOADD' }, 'TLLOADR', 1251);
  assert.deepEqual(pm.input(parsePost('0=C&crow=20&ccol=18&aid=241')), {
    cancel: "Application error.  RNX1255 unmonitored by TLLOADR at statement 0000001251, instruction X'0000'.",
  });
});

test('a subfile stays active after SFLCLR once a record was written to it', () => {
  const d = display();
  d.write('POOLCTL', vals({}), { 51: true });          // SFLCLR on a never-written subfile
  assert.deepEqual(d.readc('POOLSFL'), { inactive: true });
  d.sflWrite('POOLSFL', 1, vals({ SIDX: 1 }), {});
  d.write('POOLCTL', vals({}), { 51: true });          // cleared again: active, empty
  assert.equal(d.readc('POOLSFL'), null);
});
