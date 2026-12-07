'use strict';
// Unit tests of the generated board program (programs/tldeptr.js) on the
// shared runtime (lib/rpg.js): its subroutines that only compute
// (main.subroutines, see tools/rpg2js.js --subroutines) and the RPG rules
// the board depends on.  Expected values come from the worked examples of
// trklog/docs/TLDEPTR-SPEC.md section 12 (all run on the live program) and
// from the RPG screens recorded in test/golden/tldeptr.
//   node --test test/*.test.js

const test = require('node:test');
const assert = require('node:assert/strict');
const D = require('../lib/decimal');
const { Runtime } = require('../lib/rpg');
const { sources } = require('../lib/session');
const { Display } = require('../lib/display');
const { loadSeed } = require('./seed.js');

const seed = loadSeed();
const trimR = (s) => String(s).replace(/ +$/, '');
const find = (t, k, v) => seed[t].rows.find((r) => trimR(String(r[k])) === String(v));

/** A board job with no database: storage, display, and the subroutines. */
function fresh() {
  const src = sources('TLDEPTR');
  const noDb = new Proxy({}, { get: () => () => { throw new Error('no database in this test'); } });
  const rt = new Runtime(src.p.module, {
    display: new Display(src.dspf, src.msgfs),
    nativeio: noDb,
    extDefs: src.meta.extDefs,
    formats: src.meta.formatFields,
    psds: { PGMNAM: 'TLDEPTR', USRPRF: 'AIDEMO' },
    waitInput: () => { throw new Error('no EXFMT in this test'); },
  });
  const S = src.p.module.program(rt).subroutines;
  // G: the program's fields; numbers read as BigInt (no decimals) or Dec,
  // assignments are EVALs (RNX0103 when a number does not fit)
  const G = new Proxy({}, {
    get(_, n) {
      const v = rt.get(n);
      return v instanceof D.Dec && v.s === 0 ? v.m : v;
    },
    set(_, n, val) {
      rt.$.eval(n, typeof val === 'bigint' || typeof val === 'number' ? D.dec(String(val)) : val);
      return true;
    },
  });
  const A = (n, i) => { const v = rt.get(n, i); return v instanceof D.Dec && v.s === 0 ? v.m : v; };
  const setA = (n, i, val) => rt.$.eval([n, i], typeof val === 'bigint' ? D.dec(String(val)) : val);
  // TLCTL fields as RDCTL reads them
  for (const [k, v] of Object.entries(seed.TLCTL.rows[0])) if (k !== '_rrn') G[k] = v;
  return { rt, G, S, A, setA, IN: rt.in };
}
/** A row of the seed into the program's fields. */
function load(G, row) { for (const [k, v] of Object.entries(row)) if (k !== '_rrn') G[k] = v; }

// ---------------------------------------------------------------------------
test('storage: character fields pad and truncate, numbers are exact', () => {
  const { G, rt } = fresh();
  G.FDATE = 'abc';
  assert.equal(G.FDATE, 'abc       ');
  G.BKN = '+1234';
  assert.equal(G.BKN, '+12');
  assert.throws(() => { G.XHH = 100n; }, (e) => e.rpgStatus === 103);
  rt.$.zadd('XHH', D.dec(123));                 // fixed-form result: high digits dropped
  assert.equal(G.XHH, 23n);
  rt.$.addop('XHH', D.dec(99), D.dec(2));       // ADD: 101 -> 01
  assert.equal(G.XHH, 1n);
  assert.throws(() => rt.$.divop('XQ', D.dec(5), D.dec(0)), (e) => e.rpgStatus === 102);
  assert.equal(rt.$.char(rt.get('QLEN')), '80.00000');
  assert.equal(rt.$.char(D.dec(-1234)), '-1234');
});

test('MSGDTA: subfields overlay the 60-byte structure', () => {
  const { G } = fresh();
  G.MSGDTA = ' ';
  G.MD1 = '1000061';
  G.MD3 = '04/12 19:00';
  assert.equal(G.MSGDTA, '1000061     ' + ' '.repeat(12) + '04/12 19:00 ' + ' '.repeat(24));
});

test('PSDS: procedure name and user by position', () => {
  const { G } = fresh();
  assert.equal(trimR(G.PSPROC), 'TLDEPTR');
  assert.equal(trimR(G.PSUSER), 'AIDEMO');
});

// ---------------------------------------------------------------------------
test('DT2ABS / ABS2DT / WKDAY: minute clock from Monday 1900-01-01', async () => {
  const { G, S } = fresh();
  G.XDATE = 19000101n; G.XTIME = 0n; await S.DT2ABS();
  assert.equal(G.XABS, 0n);
  G.XDATE = 20261204n; G.XTIME = 1830n; await S.DT2ABS();
  assert.equal(G.XDAYS, 46358n);
  assert.equal(G.XABS, 46358n * 1440n + 1110n);
  for (const [d, wd] of [[20261204n, 'venerdì'], [20000101n, 'sabato'], [20991231n, 'giovedì'],
    [20261206n, 'domenica'], [20261207n, 'lunedì'], [20261208n, 'martedì'], [20261202n, 'mercoledì']]) {
    G.XDATE = d; await S.WKDAY();
    assert.equal(trimR(G.FWDAY), wd, String(d));
  }
  // round trip over the business week, every 7 minutes
  G.XDATE = 20261130n; G.XTIME = 0n; await S.DT2ABS();
  const start = G.XABS;
  for (let a = start; a < start + 10080n; a += 7n) {
    G.XABS = a; await S.ABS2DT();
    const d = G.XDATE; const t = G.XTIME;
    await S.DT2ABS();
    assert.equal(G.XABS, a);
    assert.ok(t % 100n < 60n && d >= 20261130n);
  }
  // an invalid date in DT2ABS is RNX0112, as the MOVE to a date field
  G.XDATE = 20261232n;
  await assert.rejects(() => S.DT2ABS(), (e) => e.rpgStatus === 112);
});

test('FMTD / FMTT / FMTS / FMTN', async () => {
  const { G, S } = fresh();
  G.XDATE = 20261205n; await S.FMTD(); assert.equal(G.FDATE, '05/12/2026');
  G.XDATE = 0n; await S.FMTD(); assert.equal(G.FDATE, ' '.repeat(10));
  G.XTIME = 542n; await S.FMTT(); assert.equal(G.FTIME, '05:42');
  G.XTIME = 0n; await S.FMTT(); assert.equal(G.FTIME, '00:00');
  G.XDATE = 20261204n; G.XTIME = 1900n; await S.FMTS(); assert.equal(G.FDTS, '04/12 19:00');
  const fmtn = async (n) => { G.NUMV = n; await S.FMTN(); return trimR(G.NUMC); };
  // Italian quantities: no leading zeros, '.' every three digits; the zero
  // of the edit word is the last suppressed position (TLD0116 shows "2/2",
  // the board "Viaggi: 0" with the same kind of edit word)
  assert.equal(await fmtn(0n), '0');
  assert.equal(await fmtn(2n), '2');
  assert.equal(await fmtn(45n), '45');
  assert.equal(await fmtn(545n), '545');
  assert.equal(await fmtn(1161n), '1.161');
  assert.equal(await fmtn(1583n), '1.583');
  assert.equal(await fmtn(10000n), '10.000');
  assert.equal(await fmtn(123456789n), '123.456.789');
  assert.equal(await fmtn(-5n), '5');                // no sign
});

test('PARSTM: HH:MM or HHMM, digits only (CHECK)', async () => {
  const { G, S } = fresh();
  const p = async (s) => { G.TIN = s; await S.PARSTM(); return G.PTOK === 'Y' ? G.PTNUM : null; };
  assert.equal(await p('22:15'), 2215n);
  assert.equal(await p('2215'), 2215n);
  assert.equal(await p('00:00'), 0n);
  assert.equal(await p('23:59'), 2359n);
  assert.equal(await p('24:00'), null);
  assert.equal(await p('12:60'), null);
  assert.equal(await p('9:00'), null);
  assert.equal(await p('22.15'), null);
  assert.equal(await p('22155'), null);
  assert.equal(await p(''), null);
  // a letter in a digit position is refused, sign zones (A-I, J-R, {, })
  // included (flow F19)
  for (const bad of ['1A:00', '2A:00', '213B', '2}:00', 'A1:00', ' 9:00', '21: 0']) assert.equal(await p(bad), null, bad);
});

test('PARSDT: GG/MM/AAAA or GGMMAAAA, years 2000-2099, digits only (CHECK, TEST(D))', async () => {
  const { G, S } = fresh();
  const p = async (s) => { G.DIN = s; await S.PARSDT(); return G.PDOK === 'Y' ? G.PDNUM : null; };
  assert.equal(await p('04/12/2026'), 20261204n);
  assert.equal(await p('04122026'), 20261204n);
  assert.equal(await p('01/01/2000'), 20000101n);
  assert.equal(await p('31/12/2099'), 20991231n);
  assert.equal(await p('01012100'), null);           // TLD0003 (spec 12)
  assert.equal(await p('32/12/2026'), null);         // TLD0003 (spec 12)
  assert.equal(await p('29/02/2028'), 20280229n);
  assert.equal(await p('29/02/2027'), null);
  assert.equal(await p('31/12/1999'), null);
  assert.equal(await p('4/12/2026'), null);
  assert.equal(await p('041220'), null);
  assert.equal(await p('04-12-2026'), null);
  // a letter in a digit position is refused (flow F19)
  for (const bad of ['0B/12/2026', '1D122026', '04/12/202I', '04/1B/2026', '0412202}']) assert.equal(await p(bad), null, bad);
});

test('STLABEL: status labels of CTDATA STC/STL (LOOKUP, ALT)', async () => {
  const { G, S, A } = fresh();
  for (const [st, ix, label] of [['C', 1n, 'Confermato'], ['S', 2n, 'Programmato'], ['D', 3n, 'Partito'],
    ['A', 4n, 'Arrivato'], ['?', 5n, ''], ['X', 5n, ''], [' ', 5n, '']]) {
    G.TPSTAT = st; await S.STLABEL();
    assert.equal(G.IX, ix, st);
    assert.equal(trimR(A('STL', Number(G.IX))), label);
  }
});

// ---------------------------------------------------------------------------
// CALC: the schedule-screen computation, set up as SCHVAL sets it up
async function calc(f, { trip, dep, dr1, dr2 = '' }) {
  const { G, S, IN } = f;
  const t = find('TLTRIP', 'TPTRIP', trip);
  const l = find('TLLINE', 'LNLINE', trimR(t.TPLINE));
  G.TRDATE = t.TPDATE;
  G.WDEP = BigInt(dep);
  G.WDRVM = l.LNDRVM;
  G.WFRY = l.LNFERRY === 'Y' ? l.LNFRYMN : 0n;
  G.WDR1 = dr1; G.WDR2 = dr2;
  const d1 = find('TLDRVR', 'DRDRVR', dr1);
  const d2 = dr2 ? find('TLDRVR', 'DRDRVR', dr2) : null;
  G.D1MIN = d1.DRDRVMN; G.D1EXT = d1.DREXTUS;
  G.D2MIN = d2 ? d2.DRDRVMN : 0n; G.D2EXT = d2 ? d2.DREXTUS : 0n;
  IN['60'] = IN['61'] = IN['62'] = false;
  await S.CALC();
  return {
    brk: G.SCBRK, fry: G.SCFRY, dur: G.SCDUR,
    eta: `${G.SCETD} ${G.SCETT}`, wday: trimR(G.SCEWD),
    r1: [G.R1SH, G.R1DM, G.R1TT, trimR(G.R1EX), trimR(G.R1ES)],
    r2: G.WCREW === 2n ? [G.R2SH, G.R2DM, G.R2TT, trimR(G.R2EX), trimR(G.R2ES)] : null,
    stints: trimR(G.SCSTN), wx1: G.WX1, wx2: G.WX2, crew: G.WCREW,
  };
}

test('CALC: spec section 12 worked examples', async () => {
  const f = fresh();
  let r = await calc(f, { trip: 1000062, dep: 2000, dr1: 'D0009' });
  assert.equal(r.brk, 45n); assert.equal(r.dur, 582n);
  assert.equal(r.eta, '05/12/2026 05:42');
  assert.equal(r.stints, '270(1) 267(1)');

  r = await calc(f, { trip: 1000061, dep: 2200, dr1: 'D0005' });
  assert.equal(r.eta, '05/12/2026 01:58');
  assert.deepEqual(r.r1, [238n, 307n, 545n, '0/2', 'Con estensione 10 h']);
  assert.equal(r.wx1, 'Y');

  r = await calc(f, { trip: 1000061, dep: 2200, dr1: 'D0012', dr2: 'D0009' });
  assert.deepEqual(r.r1.slice(0, 3), [119n, 480n, 599n]);
  assert.equal(r.r1[4], 'Estensioni esaurite');
  assert.equal(r.r1[3], '2/2');
  assert.equal(r.wx1, 'N');

  r = await calc(f, { trip: 1000061, dep: 2200, dr1: 'D0011' });
  assert.deepEqual(r.r1.slice(0, 3), [238n, 500n, 738n]);
  assert.equal(r.r1[4], 'Oltre limite esteso');

  r = await calc(f, { trip: 1000060, dep: 1830, dr1: 'D0009' });
  assert.equal(r.brk, 45n); assert.equal(r.fry, 1200n); assert.equal(r.dur, 1563n);
  assert.equal(r.eta, '05/12/2026 20:33');

  r = await calc(f, { trip: 1000067, dep: 2055, dr1: 'D0010', dr2: 'D0008' });
  assert.equal(r.brk, 0n);
  assert.equal(r.eta, '06/12/2026 09:00');
  assert.equal(r.stints, '182(1) 181(2) 181(1) 181(2)');
  assert.equal(r.r1[1], 0n);                   // Saturday trip: no "today" minutes

  r = await calc(f, { trip: 1000067, dep: 1800, dr1: 'D0010', dr2: 'D0008' });
  assert.equal(r.eta, '06/12/2026 06:05'); assert.equal(r.wday, 'domenica');

  r = await calc(f, { trip: 1000068, dep: 1800, dr1: 'D0035' });
  assert.equal(r.brk, 45n); assert.equal(r.fry, 1200n); assert.equal(r.dur, 1583n);
  assert.equal(r.eta, '06/12/2026 20:23'); assert.equal(r.wday, 'domenica');
  assert.equal(r.stints, '270(1) 68(1)');

  r = await calc(f, { trip: 1000056, dep: 2000, dr1: 'D0060' });
  assert.equal(r.r1[2], 609n); assert.equal(r.r1[4], 'Oltre limite esteso');
  r = await calc(f, { trip: 1000056, dep: 2000, dr1: 'D0060', dr2: 'D0055' });
  assert.deepEqual(r.r1.slice(0, 3), [57n, 495n, 552n]);
  assert.equal(r.r1[4], 'Con estensione 10 h');

  r = await calc(f, { trip: 1000070, dep: 1732, dr1: 'D0010', dr2: 'D0008' });
  assert.equal(r.eta, '08/12/2026 09:00');
  r = await calc(f, { trip: 1000070, dep: 1733, dr1: 'D0010', dr2: 'D0008' });
  assert.equal(r.eta, '08/12/2026 09:01');
});

test('CALC: indicators, crew 2 rows, zero driving minutes', async () => {
  const f = fresh();
  const { G, S, IN } = f;
  await calc(f, { trip: 1000062, dep: 2000, dr1: 'D0009' });
  assert.deepEqual([IN['60'], IN['61'], IN['62']], [true, true, false]);
  assert.equal(G.WX2, 'N');
  await calc(f, { trip: 1000067, dep: 2055, dr1: 'D0010', dr2: 'D0008' });
  assert.equal(IN['62'], true);
  // LNDRVM 0: no breaks, no stints
  G.WDRVM = 0n; G.WFRY = 0n; G.WDR2 = ' ';
  await S.CALC();
  assert.equal(G.WBRK, 0n); assert.equal(trimR(G.SCSTN), '');
  // CTBRKAF 0 is a divide by zero in the RPG (RNX0102)
  G.WDRVM = 10n; G.CTBRKAF = 0n;
  await assert.rejects(() => S.CALC(), (e) => e.rpgStatus === 102);
});

test('LIMTXT: boundaries 540 / 541 / 600 / 601 and extensions', async () => {
  const { G, S } = fresh();
  const v = async (utt, xq) => { G.UTT = BigInt(utt); G.XQ = BigInt(xq); await S.LIMTXT(); return [trimR(G.SCSTN), G.WX2]; };
  assert.deepEqual(await v(540, 0), ['Entro il limite', 'N']);
  assert.deepEqual(await v(541, 0), ['Con estensione 10 h', 'Y']);
  assert.deepEqual(await v(600, 1), ['Con estensione 10 h', 'Y']);
  assert.deepEqual(await v(601, 0), ['Oltre limite esteso', 'N']);
  assert.deepEqual(await v(541, 2), ['Estensioni esaurite', 'N']);
  assert.deepEqual(await v(540, 2), ['Entro il limite', 'N']);
});

test('STINTS: crew 1 and crew 2 splits', async () => {
  const { G, S } = fresh();
  const st = async (drvm, crew) => {
    G.WDRVM = BigInt(drvm); G.WCREW = BigInt(crew);
    if (crew === 2) { G.WSH1 = (G.WDRVM + 1n) / 2n; G.WSH2 = G.WDRVM / 2n; }
    await S.STINTS(); return trimR(G.SCSTN);
  };
  assert.equal(await st(537, 1), '270(1) 267(1)');
  assert.equal(await st(270, 1), '270(1)');
  assert.equal(await st(271, 1), '270(1) 1(1)');
  assert.equal(await st(1, 1), '1(1)');
  assert.equal(await st(725, 2), '182(1) 181(2) 181(1) 181(2)');
  assert.equal(await st(540, 2), '270(1) 270(2)');
  assert.equal(await st(541, 2), '136(1) 135(2) 135(1) 135(2)');
  assert.equal(await st(1161, 2), '194(1) 194(2) 194(1) 193(2) 193(1) 193(2)');
});

test('OVMSG and BOOKADD', async () => {
  const { G, S, A } = fresh();
  const abs = async (d, t) => { G.XDATE = BigInt(d); G.XTIME = BigInt(t); await S.DT2ABS(); return G.XABS; };
  G.OVTRP = 1000059n; G.OVS = await abs(20261204, 1900); G.OVE = await abs(20261205, 705);
  G.MSGDTA = ' '; await S.OVMSG();
  assert.equal(trimR(G.MD2), '1000059');
  assert.equal(trimR(G.MD3), '04/12 19:00');
  assert.equal(trimR(G.MD4), '05/12 07:05');
  // BOOKADD keeps a booking only when it overlaps [BWS, BWE), at most 20
  G.BKC = 0n; G.BWS = await abs(20261204, 1800); G.BWE = await abs(20261205, 1800);
  G.SS = await abs(20261205, 1800); G.SE = await abs(20261205, 1900); await S.BOOKADD();   // touches the end
  assert.equal(G.BKC, 0n);
  G.SS = await abs(20261204, 1000); G.SE = await abs(20261204, 1800); await S.BOOKADD();   // touches the start
  assert.equal(G.BKC, 0n);
  for (let i = 0; i < 25; i++) { G.OVTRP = BigInt(1000000 + i); G.SS = await abs(20261204, 1759); G.SE = await abs(20261204, 1801); await S.BOOKADD(); }
  assert.equal(G.BKC, 20n);
  assert.equal(A('BKT', 20), 1000019n);
});

// ---------------------------------------------------------------------------
// DRAWBAR for every trip of the seed that has a departure (S, D, A): the
// bar of the trip's own board date, with no ban slots, matches an
// independent computation; the bar of 1000057 matches the live program.
test('DRAWBAR: every scheduled seed trip', async () => {
  const { G, S, setA } = fresh();
  const abs = async (d, t) => { G.XDATE = d; G.XTIME = t; await S.DT2ABS(); return G.XABS; };
  let n = 0;
  for (const t of seed.TLTRIP.rows) {
    if (!['S', 'D', 'A'].includes(t.TPSTAT)) continue;
    load(G, t);
    const w0 = await abs(t.TPDATE, 1600n);
    G.W0 = w0; G.WEND = w0 + 960n;
    for (let i = 1; i <= 32; i++) setA('BANS', i, '.');
    await S.DRAWBAR();
    const ss = await abs(t.TPDATE, t.TPDEPT); const se = await abs(t.TPETAD, t.TPETAT);
    let want = '';
    for (let i = 0; i < 32; i++) {
      const bs = w0 + BigInt(i) * 30n;
      want += ss < bs + 30n && bs < se ? '=' : '.';
    }
    if (ss < w0 && se > w0) want = '<' + want.slice(1);
    if (se > w0 + 960n && ss < w0 + 960n) want = want.slice(0, 31) + '>';
    assert.equal(G.BBAR, want, String(t.TPTRIP));
    n++;
  }
  assert.ok(n >= 40, `${n} trips`);
  // spec 12: 1000057 second line
  load(G, find('TLTRIP', 'TPTRIP', 1000057));
  G.W0 = await abs(20261204n, 1600n); G.WEND = G.W0 + 960n;
  for (let i = 1; i <= 32; i++) setA('BANS', i, '.');
  await S.DRAWBAR();
  assert.equal(G.BBAR, '.........==============.........');
  // a ban slot under the trip shows '!'
  setA('BANS', 12, '#'); await S.DRAWBAR();
  assert.equal(G.BBAR, '.........==!===========.........');
});
