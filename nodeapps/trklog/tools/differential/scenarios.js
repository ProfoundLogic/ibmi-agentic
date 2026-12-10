'use strict';
/*
 * Differential scenarios of the Load Builder (run.js --program TLLOADR,
 * the default): each starts from trklog/tools/reset-trklog.sh,
 * calls TLLOADR and replays the same keys on the RPG (Genie) and the
 * Node.js edition (API).  A step is either a Genie POST string or a
 * function of the current screen that returns one, so "option 1 on the
 * row of shipment X" is resolved on each side from its own screen.
 * expect(step, text): the RPG screen after the step must show the text,
 * or the scenario fails (a scenario must reach what its name claims).
 * sql(text): a data change between two keys, made on both sides.
 * Seed archetypes: trklog/docs/TLLOADR-SPEC.md section 15.
 */
const { inputs, home, post, rowOf } = require('./screen');
const { describe } = require('./fingerprint');

const AID = { ENTER: 241, F3: 51, F4: 52, F5: 53, F6: 54, F7: 55, F9: 57, F10: 58, F11: 59, F12: 60, PGUP: 244, PGDN: 245 };

/** Header: fill site, date, line (any omitted value is left as on screen) and press a key. */
const hdr = (...a) => describe('hdr', a, hdrStep(...a));
const hdrStep = (site, date, line, aid = AID.ENTER, at) => (s) => {
  const f = {};
  if (site !== undefined) f[0] = site;
  if (date !== undefined) f[1] = date;
  if (line !== undefined) f[2] = line;
  return post(f, at || { row: 5, col: 33 }, aid);
};
const key = (aid, at) => describe('key', [aid, at], (s) => post({}, at || home(s), aid));
/** Option `opt` on the row showing `text` (pool, windows). */
const pick = (...a) => describe('pick', a, pickStep(...a));
const pickStep = (text, opt = '1', aid = AID.ENTER) => (s) => {
  const r = rowOf(s, text);
  if (!r) throw new Error(`"${text}" not on screen`);
  const f = inputs(s).find((x) => x.absRow === r);
  if (!f) throw new Error(`no input field on the row of "${text}"`);
  return post({ [f.idx]: opt }, { row: f.absRow, col: f.absCol }, aid);
};
/** Option on the first row of the top layer. */
const first = (...a) => describe('first', a, firstStep(...a));
const firstStep = (opt = '1') => (s) => {
  const f = inputs(s)[0];
  return post({ [f.idx]: opt }, { row: f.absRow, col: f.absCol }, AID.ENTER);
};
/** Several options at once on the pool page. */
const opts = (...a) => describe('opts', a, optsStep(...a));
const optsStep = (pairs, aid = AID.ENTER) => (s) => {
  const fields = {};
  let at = home(s);
  for (const [text, opt] of pairs) {
    const r = rowOf(s, text);
    if (!r) throw new Error(`"${text}" not on screen`);
    const f = inputs(s).find((x) => x.absRow === r);
    fields[f.idx] = opt;
    at = { row: f.absRow, col: f.absCol };
  }
  return post(fields, at, aid);
};
/** A step whose RPG screen must show `text` (string or RegExp). */
const expect = (step, text) => ({ post: step, expect: text });
/** An SQL statement between two keys, on both sides ({LIB}: the library). */
const sql = (text) => ({ sql: text });
/** Reply to the Display Program Messages inquiry. */
const reply = (value) => describe('reply', [value], () => post({ 0: value }, { row: 20, col: 18 }, AID.ENTER));
const ADDED1 = 'Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.';
const toPool = (site, date, line) => [hdr(site, date, line)];
const trailer = (plate) => [key(AID.F6), pick(plate)];

module.exports = [
  {
    name: 'header-errors',
    title: 'Header validation: every error in order, F4 on a field without prompt',
    steps: [
      hdr('', '', ''),
      hdr('xx1'),
      hdr('rm2'),
      hdr('mi1', ''),
      hdr('mi1', '32/13/2026'),
      hdr('mi1', '4/12/2026'),
      hdr('mi1', '01/12/2026'),
      hdr('mi1', '04/12/2026', ''),
      hdr('mi1', '04/12/2026', 'ZZZ-ZZZ'),
      hdr('mi1', '04/12/2026', 'BO1-RM1'),
      hdr('mi1', '06/12/2026', 'MI1-CE1'),
      hdr(undefined, undefined, undefined, AID.F4, { row: 6, col: 35 }),
      key(AID.F7, { row: 5, col: 33 }),
      key(AID.F3, { row: 5, col: 33 }),
    ],
  },
  {
    name: 'site-window',
    title: 'F4 site window: select, F12, Enter without a choice, roll keys',
    steps: [
      hdr(undefined, undefined, undefined, AID.F4, { row: 5, col: 33 }),
      key(AID.PGDN),
      key(AID.ENTER),
      pick('Bologna'),
      hdr(undefined, undefined, undefined, AID.F4, { row: 5, col: 33 }),
      key(AID.F12),
      key(AID.F12, { row: 5, col: 33 }),
    ],
  },
  {
    name: 'line-window',
    title: 'F4 line window (flat in Genie): paging, roll error, select, then the pool',
    steps: [
      hdr('mi1', undefined, undefined, AID.F4, { row: 7, col: 33 }),
      key(AID.PGDN, { row: 7, col: 23 }),
      key(AID.PGDN, { row: 7, col: 23 }),
      key(AID.PGUP, { row: 7, col: 23 }),
      key(AID.PGUP, { row: 7, col: 23 }),
      pick('MI1-CE1'),
      hdr(undefined, undefined, undefined, AID.ENTER),
      key(AID.F3, { row: 9, col: 2 }),
    ],
  },
  {
    name: 'line-window-f12',
    title: 'Line window for a site without the F4 site check, F12, site error on F4',
    steps: [
      hdr('', undefined, undefined, AID.F4, { row: 7, col: 33 }),
      hdr('bg1', undefined, undefined, AID.F4, { row: 7, col: 33 }),
      key(AID.ENTER, { row: 7, col: 23 }),
      key(AID.F12, { row: 7, col: 23 }),
      key(AID.F12, { row: 5, col: 33 }),
    ],
  },
  {
    name: 'pool-paging',
    title: 'Pool: invalid key, page down/up and their limits, F12 back, F3',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      key(AID.F7),
      key(AID.PGDN),
      key(AID.PGDN),
      key(AID.PGDN),
      key(AID.PGDN),
      key(AID.PGUP),
      key(AID.PGUP),
      key(AID.PGUP),
      key(AID.PGUP),
      key(AID.PGUP),
      key(AID.F12),
      key(AID.ENTER),
      key(AID.F3),
    ],
  },
  {
    name: 'options-no-trailer',
    title: 'Options without a trailer: 1 (TLL0026), invalid option, 4 not in load, 5 detail',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      pick('261200934', '1'),
      opts([['261200934', ' '], ['261200935', 'x']]),
      opts([['261200935', ' '], ['261200936', '4']]),
      opts([['261200936', ' '], ['261200938', '5']]),
      key(AID.ENTER),
      pick('261200937', '5'),
      key(AID.F12),
      key(AID.F10),
      key(AID.F9),
      pick('261200939', '5'),
      key(AID.F3),
    ],
  },
  {
    name: 'trailer-add-remove',
    title: 'F6 trailer window, add/remove by hand, Express cut-off refusal (TLL0025), review, F12, Booked 261201297 refused (TLL0023)',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      key(AID.F6),
      key(AID.ENTER),
      pick('XE226AA'),
      opts([['261200934', '1'], ['261200935', '1'], ['261200936', '1']]),
      expect(pick('261200937', '1'), 'Spedizione 261200937 Express: cut-off 17:00 passato per la partenza di oggi.'),
      pick('261200937', ' '),
      pick('261200935', '4'),
      pick('261200934', '5'),
      key(AID.ENTER),
      key(AID.F10),
      key(AID.F11),
      key(AID.ENTER),
      key(AID.F12),
      key(AID.PGDN),
      key(AID.PGDN),
      expect(pick('261201297'), 'Spedizione 261201297 prenotata: non è ancora pronta in filiale.'),
      key(AID.F3),
    ],
  },
  {
    name: 'auto-fill-confirm',
    title: 'F9 automatic fill, review, F10 confirm: trip 1000071 written',
    confirm: true,
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      ...trailer('XA189RN'),
      key(AID.F9),
      key(AID.PGDN),
      key(AID.F10),
      expect(key(AID.F10), 'Viaggio 1000071 confermato'),
      key(AID.F3),
    ],
  },
  {
    name: 'positions-limit',
    title: 'Positions: F9 fills MI1-RM1 to exactly 33/33 on XA189RN, option 1 on 261201044 is the 34th (TLL0027); F5 refresh',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-rm1'),
      ...trailer('XA189RN'),
      expect(key(AID.F9), 'Pos. pallet  33 / 33'),
      expect(pick('261201044'), 'Spedizione 261201044: posti pallet 34 oltre il massimo di 33.'),
      key(AID.F5),
      key(AID.F10),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'weight-limit',
    title: 'Weight: XE935TM on BO1-RM1, F9 to 26.841 kg, option 1 on 261200777 = 28.868 kg (TLL0028)',
    steps: [
      ...toPool('bo1', '04/12/2026', 'bo1-rm1'),
      ...trailer('XE935TM'),
      expect(key(AID.F9), 'Peso kg    26.841 / 27.000'),
      expect(pick('261200777'), 'Spedizione 261200777: peso 28.868 kg oltre la portata di 27.000 kg.'),
      key(AID.F10),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'adr-points',
    title: 'ADR points: 261200717 (990) accepted under the 1.000 limit, 261200718 (1.050) on non-ADR XE317ED refused (TLL0031); review, F11 with no pair',
    steps: [
      ...toPool('bo1', '04/12/2026', 'bo1-ce1'),
      ...trailer('XE317ED'),
      expect(pick('261200717'), ADDED1),
      expect(pick('261200718'), 'Spedizione 261200718: 1.050 punti ADR, oltre 1.000: XE317ED non è ADR.'),
      key(AID.F9),
      key(AID.F10),
      expect(key(AID.F11), 'Nel carico non ci sono coppie di etichette vietate.'),
      key(AID.F12),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'category-zero',
    title: 'Category 0: 261200867 on non-ADR XC119HY refused (TLL0032), F9 skips it, accepted on ADR XE129SB, confirm',
    confirm: true,
    steps: [
      ...toPool('fi1', '04/12/2026', 'fi1-rm1'),
      ...trailer('XC119HY'),
      expect(pick('261200867'), 'Spedizione 261200867: categoria ADR 0, il semirimorchio XC119HY non è ADR.'),
      expect(key(AID.F9), 'Carico automatico: 5 spedizioni aggiunte, 1 escluse.'),
      key(AID.F6),
      pick('XE129SB'),
      expect(pick('261200867'), ADDED1),
      key(AID.F10),
      expect(key(AID.F10), 'Viaggio 1000071 confermato: 6 spedizioni sul semirimorchio XE129SB.'),
      key(AID.F3),
    ],
  },
  {
    name: 'mixed-loading',
    title: 'Mixed loading food + class 8: 261201147 (HACC) then 261201150 refused (TLL0030 HACCP); F9/F10/F11 without a trailer first',
    steps: [
      ...toPool('pd1', '04/12/2026', 'pd1-rm1'),
      expect(key(AID.F9), 'Scegliere prima un semirimorchio con F6.'),
      expect(pick('261201147'), 'Scegliere prima un semirimorchio con F6.'),
      key(AID.F6),
      key(AID.PGDN),
      first(),
      expect(pick('261201147'), ADDED1),
      expect(pick('261201150'), /Spedizione 261201150: carico in comune vietato \S+ con \S+ \(HACCP\)\./),
      key(AID.F10),
      expect(key(AID.F11), 'Nel carico non ci sono coppie di etichette vietate.'),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'mixed-loading-adr',
    title: 'Mixed loading 1.4 + 3: 261201286 then 261201287 refused (TLL0030 ADR 7.5.2.1); 261201288 (1.4S) accepted',
    steps: [
      ...toPool('vr1', '04/12/2026', 'vr1-rm1'),
      key(AID.F6),
      first(),
      expect(pick('261201286'), ADDED1),
      expect(pick('261201287'), /Spedizione 261201287: carico in comune vietato \S+ con \S+ \(ADR 7\.5\.2\.1\)\./),
      expect(opts([['261201287', ' '], ['261201288', '1']]), ADDED1),
      key(AID.F10),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'prohibited-pairs',
    title: 'Prohibited pairs in the draft (classes changed from SQL, F5): review row 19, F11 window, confirm refused (TLL0045), then five pairs',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-rm1'),
      ...trailer('XE226AA'),
      opts([['261200557', '1'], ['261201045', '1'], ['261200558', '1']]),
      key(AID.PGDN),
      opts([['261201057', '1'], ['261201058', '1']]),
      sql("update {LIB}/TLSHIP set SHADRCL = '6.1' where SHSHIP = 261201057"),
      sql("update {LIB}/TLSHIP set SHADRCL = '8' where SHSHIP = 261201058"),
      expect(key(AID.F5), 'Elenco aggiornato.'),
      expect(key(AID.F10), 'HACC+6.1, HACC+8'),
      expect(key(AID.F11), 'Coppie vietate nel carico'),
      key(AID.ENTER),
      expect(key(AID.F10), 'Il carico non rispetta le regole: impossibile confermare.'),
      sql("update {LIB}/TLSHIP set SHADRCL = '1.4' where SHSHIP = 261200557"),
      key(AID.F12),
      key(AID.F5),
      expect(key(AID.F10), '1.4+9, 1.4+6.1, 1.4+8 (+2)'),
      expect(key(AID.F11), /1\.4 +9 +ADR 7\.5\.2\.1/),
      key(AID.F12),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'error-inquiry',
    title: 'Unhandled error: a negative weight overflows the F9 sort key (RNX0103), RNQ0103 inquiry, invalid reply, G retries, C cancels',
    steps: [
      sql('update {LIB}/TLSHIP set SHKG = -1 where SHSHIP = 261200934'),
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      ...trailer('XA189RN'),
      expect(key(AID.F9), 'The target for a numeric operation is too small to hold the result (C G D F)'),
      reply('X'),
      expect(reply('G'), 'Costruzione carico di linea'),
      hdr('mi1', '04/12/2026', 'mi1-ce1'),
      ...trailer('XA189RN'),
      expect(key(AID.F9), 'The target for a numeric operation is too small to hold the result (C G D F)'),
      reply('C'),
    ],
  },
  {
    name: 'empty-pool',
    title: 'Empty line BG1-PE1: every key on the empty pool (TLL0041, TLL0040, TLL0026, TLL0036), review TLL0063, confirm TLL0044',
    steps: [
      ...toPool('bg1', '04/12/2026', 'bg1-pe1'),
      key(AID.ENTER),
      expect(key(AID.PGDN), "Si è già alla fine dell'elenco."),
      expect(key(AID.PGUP), "Si è già all'inizio dell'elenco."),
      expect(key(AID.F9), 'Scegliere prima un semirimorchio con F6.'),
      expect(key(AID.F10), 'Scegliere prima un semirimorchio con F6.'),
      key(AID.F5),
      key(AID.F6),
      expect(first(), 'scelto.'),
      expect(key(AID.F9), 'Nessuna spedizione caricabile da aggiungere.'),
      expect(key(AID.F10), 'Il carico è vuoto: aggiungere spedizioni prima di confermare.'),
      expect(key(AID.F10), "Il carico è vuoto: non c'è niente da confermare."),
      key(AID.F12),
      key(AID.ENTER),
      key(AID.F3),
    ],
  },
  {
    name: 'empty-pool-f12',
    title: 'Empty line BG1-PE1 as the first pool of the job: F12 back to the header, F3',
    steps: [
      ...toPool('bg1', '04/12/2026', 'bg1-pe1'),
      expect(key(AID.PGDN), "Si è già alla fine dell'elenco."),
      key(AID.F12),
      hdr('mi1', undefined, 'mi1-ce1'),
      key(AID.F3),
    ],
  },
  {
    name: 'empty-after-pool',
    title: 'Empty line BG1-PE1 after a pool with rows: the subfile is active, keys work (no inquiry)',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      key(AID.F12),
      hdr('bg1', undefined, 'bg1-pe1'),
      key(AID.ENTER),
      key(AID.F9),
      key(AID.PGDN),
      key(AID.PGUP),
      key(AID.F10),
      key(AID.F6),
      first(),
      key(AID.F10),
      key(AID.F12),
      key(AID.F3),
    ],
  },
  {
    name: 'held-booked-saturday',
    title: 'Held 261201085 refused on MI1-RM1 (TLL0022); Saturday MI1-CE1: Express 261200937 accepted, Booked 261201297 refused (TLL0023), F9, confirm',
    confirm: true,
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-rm1'),
      ...trailer('XE226AA'),
      key(AID.PGDN),
      key(AID.PGDN),
      key(AID.PGDN),
      expect(pick('261201085'), 'Spedizione 261201085 bloccata: non può essere caricata.'),
      key(AID.F12),
      hdr('mi1', '05/12/2026', 'mi1-ce1'),
      ...trailer('XE226AA'),
      expect(pick('261200937', '1'), ADDED1),
      key(AID.PGDN),
      key(AID.PGDN),
      expect(pick('261201297'), 'Spedizione 261201297 prenotata: non è ancora pronta in filiale.'),
      key(AID.F9),
      key(AID.F10),
      expect(key(AID.F10), /Viaggio 1000071 confermato/),
      key(AID.F3),
    ],
  },
  {
    name: 'volume-limit-ferry',
    title: 'Volume: F9 fills PD1-BO1 to 86,63 m3 on XD871XV, option 1 on 261201111 = 90,43 m3 (TLL0029); ferry line MI1-CA1 confirm',
    confirm: true,
    steps: [
      ...toPool('pd1', '04/12/2026', 'pd1-bo1'),
      ...trailer('XD871XV'),
      expect(key(AID.F9), 'Vol. m3  86,63 /  88,0'),
      expect(pick('261201111'), 'Spedizione 261201111: volume 90,43 m3 oltre il massimo di 88,0 m3.'),
      key(AID.F12),
      hdr('mi1', '04/12/2026', 'mi1-ca1'),
      ...trailer('XG774WC'),
      key(AID.F9),
      key(AID.F10),
      key(AID.F10),
      key(AID.F3),
    ],
  },
  {
    name: 'two-confirms',
    title: 'Two confirms in a row: trip numbers 1000071 and 1000072',
    confirm: true,
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      ...trailer('XE103MV'),
      key(AID.F9),
      key(AID.F10),
      key(AID.F10),
      hdr('mi1', '04/12/2026', 'mi1-rm1'),
      ...trailer('XE108JP'),
      key(AID.F9),
      key(AID.F10),
      key(AID.F10),
      key(AID.F3),
    ],
  },
  {
    // SSTATO with DSPATR(HI) (53, in the draft) and COLOR(RED) (54, not
    // loadable) both on: the colour replaces the high-intensity bit
    name: 'draft-row-not-loadable',
    title: 'A draft shipment held from SQL, then option 5: the row is "In carico" (53) and not loadable (54), red',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-rm1'),
      ...trailer('XE108JP'),
      opts([['261201043', '1']]),
      sql("update {LIB}/TLSHIP set SHSTAT = 'H' where SHSHIP = 261201043"),
      pick('261201043', '5'),
      expect(key(AID.F12), /261201043.*In carico/),
      key(AID.F3),
    ],
  },
  {
    // REVIEW has no ROLLUP/ROLLDOWN and no subfile: with a message on line
    // 24 the device rolls the message subfile wherever the cursor is (one
    // message: past its end), as TLDEPTR's schedule screen does
    name: 'review-message-roll',
    title: 'Review with one message (F11, no prohibited pair): Page Down/Up in the body and on line 24, Enter clears it',
    steps: [
      ...toPool('mi1', '04/12/2026', 'mi1-ce1'),
      ...trailer('XE226AA'),
      opts([['261200934', '1'], ['261200935', '1']]),
      key(AID.F10),
      expect(key(AID.F11), 'Nel carico non ci sono coppie di etichette vietate'),
      key(AID.PGDN, { row: 9, col: 2 }),
      key(AID.PGUP, { row: 9, col: 2 }),
      key(AID.PGDN, { row: 24, col: 2 }),
      key(AID.ENTER),
      key(AID.PGDN, { row: 9, col: 2 }),
      key(AID.F12),
      key(AID.F3),
    ],
  },
];

module.exports.tables = ['TLCTL', 'TLTRIP', 'TLTRPL', 'TLSHIP'];
module.exports.userCheck = true;
module.exports.AID = AID;
module.exports.helpers = { hdr, key, pick, first, opts, expect, sql, reply, toPool, trailer };
