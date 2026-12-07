'use strict';
/*
 * Read-only data for the Load Builder views (GET /api/ui/<s>/data/<name>).
 *
 * Everything the screens already show comes from the view model; this is
 * only what an insight needs and the screen does not carry:
 *
 *   network            sites (TLSITE: code, name, type, coordinates, hub)
 *                      and lines (TLLINE: origin, hub, ferry leg) for the map
 *   trailer?plate=     one trailer (TLTRLR) for the floor plan: type,
 *                      description, length, positions, limits, ADR / HACCP
 *   draft              the pool and the draft load as the running program
 *                      holds them in memory (read only, see below), with
 *                      the ADR categories (TLADRM) and the prohibited
 *                      pairs (TLADRX)
 *
 * The tables are read with plain SELECTs on the session's own bridge,
 * qualified with the session's library, isolation NC (no record lock taken
 * or waited for).
 * `select` (ui/server/routes.js) refuses anything else.
 */

const CODE = /^[A-Z0-9-]{1,7}$/;

function lib(ctx) { return ctx.library; }            // checked by the session (checkLibrary)
function num(v) { return v === null || v === undefined || v === '' ? 0 : Number(v); }
function str(v) { return v === null || v === undefined ? '' : String(v).replace(/ +$/, ''); }
function arg(ctx, name) {
  const v = String(ctx.query.get(name) || '').trim().toUpperCase();
  if (!CODE.test(v)) throw Object.assign(new Error(`parameter ${name} missing or not valid`), { status: 400 });
  return v;
}

const data = {
  async network(ctx) {
    const L = lib(ctx);
    const sites = await ctx.select(`select STSITE, STNAME, STTYPE, STTIER, STCITY, STPROV, STAREA, STLAT, STLNG, STHUB, STORIG from ${L}/TLSITE order by STSITE with nc`);
    const lines = await ctx.select(`select LNLINE, LNORIG, LNDEST, LNDESC, LNKM, LNDRVM, LNCUTOF, LNSTDDP, LNFERRY, LNFRYMN, LNFRYRT, LNDAYS from ${L}/TLLINE order by LNLINE with nc`);
    return {
      sites: sites.map((r) => ({
        code: str(r.STSITE), name: str(r.STNAME), type: str(r.STTYPE), tier: num(r.STTIER), city: str(r.STCITY),
        prov: str(r.STPROV), area: str(r.STAREA), lat: num(r.STLAT), lng: num(r.STLNG), hub: str(r.STHUB), origin: str(r.STORIG) === 'Y',
      })),
      lines: lines.map((r) => ({
        code: str(r.LNLINE), orig: str(r.LNORIG), dest: str(r.LNDEST), desc: str(r.LNDESC), km: num(r.LNKM), driveMin: num(r.LNDRVM),
        cutoff: num(r.LNCUTOF), stdDep: num(r.LNSTDDP), ferry: str(r.LNFERRY) === 'Y', ferryMin: num(r.LNFRYMN), ferryRoute: str(r.LNFRYRT), days: str(r.LNDAYS),
      })),
    };
  },

  async trailer(ctx) {
    const plate = arg(ctx, 'plate');
    const rows = await ctx.select(`select TVPLATE, TVTYPE, TVDESC, TVLENM, TVPLTS, TVKG, TVM3, TVADR, TVHACC, TVHOME from ${lib(ctx)}/TLTRLR where TVPLATE = ? with nc`, [plate]);
    if (!rows.length) return { trailer: null };
    const r = rows[0];
    return {
      trailer: {
        plate: str(r.TVPLATE), type: str(r.TVTYPE), desc: str(r.TVDESC), lengthM: num(r.TVLENM), positions: num(r.TVPLTS),
        kg: num(r.TVKG), m3: num(r.TVM3), adr: str(r.TVADR) === 'Y', haccp: str(r.TVHACC) === 'Y', home: str(r.TVHOME),
      },
    };
  },
};

/** The ADR categories (TLADRM) and the prohibited pairs (TLADRX). */
async function rules(ctx) {
  const L = lib(ctx);
  const adrm = await ctx.select(`select AMTCAT, AMMULT, AMNOEX from ${L}/TLADRM with nc`);
  const pairs = await ctx.select(`select AXCLS1, AXCLS2, AXRULE from ${L}/TLADRX with nc`);
  return {
    adrm: adrm.map((r) => ({ cat: str(r.AMTCAT), mult: num(r.AMMULT), noex: str(r.AMNOEX) === 'Y' })),
    pairs: pairs.map((r) => ({ a: str(r.AXCLS1), b: str(r.AXCLS2), rule: str(r.AXRULE) })),
  };
}

/*
 * draft: the line's pool and the draft load as the running program holds
 * them (TLLOADR keeps the draft only in its memory: pool arrays PSHIP...,
 * draft DRF(1..NDRF) = pool indexes in the order they were added).  Read
 * from the session's runtime after its input queue is idle (routes.js), so
 * it is the state behind the screen being shown.  Nothing is written, and
 * the program's rules are never re-run here or in the browser.
 */
data.draft = async function draft(ctx) {
  const rt = ctx.session.rt;
  if (!rt || ctx.session.program !== 'TLLOADR') return { pool: [], draft: [], adrm: [], pairs: [] };
  const n = (name, i) => Number(String(rt.get(name, i)));
  const a = (name, i) => String(rt.get(name, i) || '').replace(/ +$/, '');
  const npool = Math.min(n('NPOOL'), 999);
  const pool = [];
  for (let i = 1; i <= npool; i++) {
    pool.push({
      i, ship: n('PSHIP', i), sender: a('PSNDR', i), dest: a('PDEST', i), svc: a('PSVC', i),
      plt: n('PPLT', i), stk: n('PSTK', i), kg: n('PKG', i), m3: n('PM3', i), cls: a('PCL', i), un: a('PUN', i),
      tcat: a('PTCAT', i), adrq: n('PADQ', i), pts: n('PAPTS', i), cat0: a('PCAT0', i) === 'Y',
      haccp: a('PHACC', i) === 'Y', wine: a('PWINE', i) === 'Y', promise: n('PPROM', i),
      reason: a('PRSN', i), inDraft: a('PINDR', i) === 'Y',
    });
  }
  const ndrf = Math.min(n('NDRF'), 999);
  const draftShips = [];
  for (let k = 1; k <= ndrf; k++) {
    const i = n('DRF', k);
    if (i >= 1 && i <= npool) draftShips.push(pool[i - 1].ship);
  }
  return { pool, draft: draftShips, ...(await rules(ctx)) };
};

module.exports = { data };
