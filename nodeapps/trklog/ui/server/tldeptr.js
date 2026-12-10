'use strict';
/*
 * Read-only data for the Departure Board views (GET /api/ui/<s>/data/<name>).
 *
 * Everything the board screens show comes from the view model; this is
 * only what an insight needs and the screen does not carry:
 *
 *   network                sites and lines for the map (the Load Builder's provider)
 *   night                  the board's date (the program's WDATE: the list's
 *                          date even when the header shows a date typed and
 *                          not yet accepted), the rule parameters of TLCTL,
 *                          and the TLBAN windows of that date and the next
 *                          (spec 3.5: the ban line and the bars)
 *   bans?from=&to=         TLBAN windows between two dates (at most 10 days):
 *                          a trip's own window on the schedule and detail screens
 *   crews?trips=           for up to 12 trips of the page: their date, line,
 *                          drivers and stored minutes, the line's current
 *                          driving minutes, and each driver's DRDRVMN and
 *                          DREXTUS, so the 561/2006 rings compute the detail
 *                          screen's day totals (spec 6.1)
 *   transit?line=          the promised transit hours (TLTRNS) from the line's
 *                          origin area to its destination area (24/48/72/96 h)
 *   promises?trip=         every shipment line of a trip in TLTRPL order,
 *                          all of them (CHKLATE reads every line, with no
 *                          limit), with its promise date SHPROM (null when
 *                          the shipment has no TLSHIP record), so the promise
 *                          card counts late shipments over the whole trip by
 *                          the program's rule, not just the page on screen
 *
 * Plain SELECTs on the session's own bridge, qualified with the session's
 * library, isolation NC (no record lock taken or waited for); `select`
 * (ui/server/routes.js) refuses anything else.  The program's variables are
 * read (WDATE), never written.
 */

const loader = require('./tlloadr');

const CODE = /^[A-Z0-9-]{1,7}$/;
function lib(ctx) { return ctx.library; }
function num(v) { return v === null || v === undefined || v === '' ? 0 : Number(v); }
function str(v) { return v === null || v === undefined ? '' : String(v).replace(/ +$/, ''); }
function bad(msg) { return Object.assign(new Error(msg), { status: 400 }); }
function dateArg(ctx, name) {
  const v = String(ctx.query.get(name) || '').trim();
  if (!/^(19|20|21)\d{6}$/.test(v)) throw bad(`parameter ${name} missing or not a date YYYYMMDD`);
  return Number(v);
}
function addDays(date, n) {
  const d = new Date(Date.UTC(Math.floor(date / 10000), Math.floor(date / 100) % 100 - 1, date % 100) + n * 86400000);
  return d.getUTCFullYear() * 10000 + (d.getUTCMonth() + 1) * 100 + d.getUTCDate();
}

async function control(ctx) {
  const rows = await ctx.select(`select CTBUSDT, CTBUSTM, CTDRVMX, CTDRVEX, CTEXTMX, CTBRKAF, CTBRKMN from ${lib(ctx)}/TLCTL where CTKEY = '1' with nc`);
  const r = rows[0] || {};
  return {
    busDate: num(r.CTBUSDT), busTime: num(r.CTBUSTM), drvmx: num(r.CTDRVMX), drvex: num(r.CTDRVEX),
    extmx: num(r.CTEXTMX), brkaf: num(r.CTBRKAF), brkmn: num(r.CTBRKMN),
  };
}

async function bansBetween(ctx, from, to) {
  const rows = await ctx.select(`select BNDATE, BNFROM, BNTO, BNDESC from ${lib(ctx)}/TLBAN where BNDATE between ? and ? order by BNDATE, BNFROM with nc`, [from, to]);
  return rows.map((r) => ({ date: num(r.BNDATE), from: num(r.BNFROM), to: num(r.BNTO), desc: str(r.BNDESC) }));
}

/** The running board's date (WDATE), read only; 0 when it cannot be read. */
function boardDate(ctx) {
  const rt = ctx.session.rt;
  if (!rt || ctx.session.program !== 'TLDEPTR') return 0;
  try {
    const v = Number(String(rt.get('WDATE')));
    return v >= 20000101 && v <= 20991231 ? v : 0;
  } catch (e) { return 0; }
}

const data = {
  network: loader.data.network,

  async night(ctx) {
    const ctl = await control(ctx);
    const wdate = boardDate(ctx);
    const bans = wdate ? await bansBetween(ctx, wdate, addDays(wdate, 1)) : [];
    return { wdate, ctl, bans };
  },

  async bans(ctx) {
    const from = dateArg(ctx, 'from');
    const to = dateArg(ctx, 'to');
    if (to < from || to > addDays(from, 10)) throw bad('from..to must be 0 to 10 days');
    return { bans: await bansBetween(ctx, from, to) };
  },

  async crews(ctx) {
    const list = String(ctx.query.get('trips') || '').split(',').map((s) => s.trim()).filter(Boolean);
    if (!list.length || list.length > 12 || list.some((t) => !/^\d{1,7}$/.test(t))) throw bad('trips: 1 to 12 trip numbers');
    const L = lib(ctx);
    const marks = list.map(() => '?').join(', ');
    const trips = await ctx.select(`select T.TPTRIP, T.TPDATE, T.TPLINE, T.TPSTAT, T.TPDRV1, T.TPDRV2, T.TPDRVM, L.LNDRVM from ${L}/TLTRIP T left join ${L}/TLLINE L on L.LNLINE = T.TPLINE where T.TPTRIP in (${marks}) with nc`, list.map(Number));
    const codes = [...new Set(trips.flatMap((t) => [str(t.TPDRV1), str(t.TPDRV2)]).filter(Boolean))];
    let drivers = [];
    if (codes.length) {
      drivers = await ctx.select(`select DRDRVR, DRSURN, DRNAME, DRDRVMN, DREXTUS, DRADR from ${L}/TLDRVR where DRDRVR in (${codes.map(() => '?').join(', ')}) with nc`, codes);
    }
    return {
      ctl: await control(ctx),
      trips: trips.map((t) => ({ trip: num(t.TPTRIP), date: num(t.TPDATE), line: str(t.TPLINE), status: str(t.TPSTAT), drv1: str(t.TPDRV1), drv2: str(t.TPDRV2), tripDrvm: num(t.TPDRVM), drvm: t.LNDRVM === null || t.LNDRVM === undefined ? null : num(t.LNDRVM) })),
      drivers: Object.fromEntries(drivers.map((d) => [str(d.DRDRVR), { name: (str(d.DRSURN) + ' ' + str(d.DRNAME)).trim(), drvmn: num(d.DRDRVMN), extUsed: num(d.DREXTUS), adr: str(d.DRADR) === 'Y' }])),
    };
  },

  async promises(ctx) {
    const trip = String(ctx.query.get('trip') || '').trim();
    if (!/^\d{1,7}$/.test(trip)) throw bad('parameter trip missing or not a trip number');
    const L = lib(ctx);
    const rows = await ctx.select(`select D.TDSHIP, S.SHPROM from ${L}/TLTRPL D left join ${L}/TLSHIP S on S.SHSHIP = D.TDSHIP where D.TDTRIP = ? order by D.TDSEQ with nc`, [Number(trip)]);
    return { shipments: rows.map((r) => ({ ship: num(r.TDSHIP), prom: r.SHPROM === null || r.SHPROM === undefined ? null : num(r.SHPROM) })) };
  },

  async transit(ctx) {
    const line = String(ctx.query.get('line') || '').trim().toUpperCase();
    if (!CODE.test(line)) throw bad('parameter line missing or not valid');
    const L = lib(ctx);
    const rows = await ctx.select(`select O.STAREA as OAREA, D.STAREA as DAREA, X.TTHOURS, X.TTDAYS from ${L}/TLLINE N join ${L}/TLSITE O on O.STSITE = N.LNORIG join ${L}/TLSITE D on D.STSITE = N.LNDEST left join ${L}/TLTRNS X on X.TTFROM = O.STAREA and X.TTTO = D.STAREA where N.LNLINE = ? with nc`, [line]);
    if (!rows.length) return { transit: null };
    const r = rows[0];
    return { transit: { from: str(r.OAREA), to: str(r.DAREA), hours: r.TTHOURS === null ? null : num(r.TTHOURS), days: r.TTDAYS === null ? null : num(r.TTDAYS) } };
  },
};

module.exports = { data };
