/*
 * Load Builder insight model: the rules of trklog/docs/TLLOADR-SPEC.md the
 * branded views need to draw the draft (floor plan colours, totals), and
 * the parsing of the numbers the RPG screen shows.  The draft itself is the
 * program's (ui/server/tlloadr.js, provider `draft`): no rule that decides
 * what goes into the load (option 1, F9) is re-run in the browser.
 *
 * The screen is always the authority.  The views show the numbers the
 * screen shows (parsed from its fields, see num()/dec()); this model only
 * adds what the screen cannot show, for example which pallet of which
 * shipment stands on which floor position.  Whatever it computes is checked
 * against the screen first (verify()): when the totals of the program's
 * draft differ in any way from PNSHP/PPOSU/PKGU/PM3U/PPTS/PLBL, the views
 * fall back to the screen's own counts and draw no per-shipment colours.
 *
 * Plain browser script (window.TLLoadModel) and CommonJS module (tests).
 */
(function (root, factory) {
  if (typeof module === 'object' && module.exports) module.exports = factory();
  else root.TLLoadModel = factory();
}(typeof self !== 'undefined' ? self : this, function () {
  'use strict';

  // ------------------------------------------------------------ parsing
  /** Integer shown with '.' thousands (EDTCDE(3), EDTWRD): '15.973' -> 15973, '' -> 0 */
  function num(text) {
    const t = String(text || '').trim().replace(/\./g, '');
    if (!t) return 0;
    const neg = /-$/.test(t) || /^-/.test(t);
    const v = Number(t.replace(/-/g, ''));
    return isNaN(v) ? null : (neg ? -v : v);
  }
  /** Decimal shown with ',' (EDTWRD ' 0 ,  '): '54,74' -> 54.74 */
  function dec(text) {
    const t = String(text || '').trim().replace(/\./g, '').replace(',', '.');
    if (!t) return 0;
    const v = Number(t);
    return isNaN(v) ? null : v;
  }
  /** '04/12/2026' -> 20261204 */
  function ymd(text) {
    const m = /^(\d\d)\/(\d\d)\/(\d{4})$/.exec(String(text || '').trim());
    return m ? Number(m[3] + m[2] + m[1]) : 0;
  }
  /** '17:00' -> 1700 */
  function hhmm(text) {
    const m = /^(\d\d):(\d\d)$/.exec(String(text || '').trim());
    return m ? Number(m[1] + m[2]) : null;
  }
  /** Business clock field '04/12/2026 18:30' -> { date: 20261204, time: 1830 } */
  function clock(text) {
    const m = /^(\d\d\/\d\d\/\d{4})\s+(\d\d:\d\d)$/.exec(String(text || '').trim());
    return m ? { date: ymd(m[1]), time: hhmm(m[2]) } : null;
  }
  /** Minutes since 0001-01-01-ish for a YYYYMMDD + HHMM pair (differences only). */
  function minutes(date, time) {
    const y = Math.floor(date / 10000);
    const mo = Math.floor(date / 100) % 100;
    const d = date % 100;
    const days = Date.UTC(y, mo - 1, d) / 86400000;
    return days * 1440 + Math.floor(time / 100) * 60 + (time % 100);
  }

  /**
   * Express cut-off against the business clock (spec 5.3): minutes left
   * until departure date + cut-off, negative once passed.  "not loadable
   * when now > cut-off", so 0 is still in time.
   */
  function cutoffLeft(clockText, depText, cutText) {
    const c = clock(clockText);
    const dep = ymd(depText);
    const cut = hhmm(cutText);
    if (!c || !dep || cut === null) return null;
    return minutes(dep, cut) - minutes(c.date, c.time);
  }

  /**
   * Satur.% as the review computes it (spec 9.3): value x 100 / limit,
   * half-adjusted, capped at 9999; limit 0 gives 0.  Exact for the decimals
   * on the screen (value and limit may have different decimals).
   */
  function pct(value, limit) {
    if (!limit) return 0;
    // scale both to integers (at most 2 decimals on this screen)
    const sv = Math.round(value * 100);
    const sl = Math.round(limit * 100);
    const n = sv * 100;
    let q = Math.floor((2 * Math.abs(n) + sl) / (2 * sl));   // half-adjust away from zero
    if (n < 0) q = -q;
    return Math.min(q, 9999);
  }

  // -------------------------------------------------------------- rules
  function category(el, adrm) {
    if (!el.tcat) return { points: 0, cat0: false, unknown: false };
    const row = adrm.find((a) => a.cat === el.tcat);
    if (!row) return { points: 0, cat0: false, unknown: true };
    return { points: el.adrq * row.mult, cat0: row.noex, unknown: false };
  }

  /**
   * Why a pool element is not loadable (spec 3.4): X, H, B, A, U, C or ''.
   * ctx: { site, hub, sites (code -> {hub}), adrm, now: {date,time}, depDate, cutoff }
   */
  function reason(el, ctx) {
    if (el.orig !== ctx.site || el.trip !== 0 || el.hub !== ctx.hub || 'RHB'.indexOf(el.status) < 0 || !el.status) return 'X';
    if (el.status === 'H') return 'H';
    if (el.status === 'B') return 'B';
    if (category(el, ctx.adrm).unknown) return 'A';
    const dest = ctx.sites[el.dest];
    if (!dest || dest.hub !== ctx.hub) return 'U';
    if (el.svc === 'EXP' && ctx.now && (ctx.now.date * 10000 + ctx.now.time) > (ctx.depDate * 10000 + ctx.cutoff)) return 'C';
    return '';
  }

  /** Totals of a list of pool elements in draft order (spec 5.2, 5.4). */
  function totals(list, ctx) {
    const t = { n: 0, nonstack: 0, stack: 0, pallets: 0, kg: 0, m3c: 0, points: 0, cat0: false, haccp: false, labels: [] };
    const add = (l) => { if (t.labels.indexOf(l) < 0 && t.labels.length < 60) t.labels.push(l); };
    for (const el of list) {
      t.n += 1;
      t.nonstack += el.plt - el.stk;
      t.stack += el.stk;
      t.pallets += el.plt;
      t.kg += el.kg;
      t.m3c += Math.round(el.m3 * 100);
      // the program's own points and category-0 flag when it gives them (draft provider)
      const c = el.pts !== undefined ? { points: el.pts, cat0: !!el.cat0 } : category(el, ctx.adrm);
      t.points += c.points;
      if (c.cat0) t.cat0 = true;
      if (el.cls) add(el.cls);
      if (el.haccp) { t.haccp = true; add('HACC'); }
    }
    t.positions = t.nonstack + Math.floor((t.stack + 1) / 2);
    t.m3 = t.m3c / 100;
    t.adrNeeded = t.points > ctx.adrMax || t.cat0;
    t.pairs = prohibitedPairs(t.labels, ctx.pairs);
    return t;
  }

  /** Every prohibited pair of a label set, in pair order (spec 5.4). */
  function prohibitedPairs(labels, pairs) {
    const out = [];
    for (let a = 0; a < labels.length - 1; a++) {
      for (let b = a + 1; b < labels.length; b++) {
        const p = (pairs || []).find((x) => x.a === labels[a] && x.b === labels[b]);
        if (p) out.push({ a: labels[a], b: labels[b], rule: p.rule });
      }
    }
    return out;
  }

  /** Label set as the screen shows it: one blank between labels, cut at `width`. */
  function labelText(labels, width) {
    return labels.join(' ').slice(0, width).replace(/ +$/, '');
  }

  /**
   * Check the program's draft against the pool header fields (strings as
   * shown).  Returns { ok, diffs:[name] }.
   */
  function verifyPool(t, f) {
    const diffs = [];
    const eq = (name, a, b) => { if (a !== b) diffs.push(name + ' ' + a + '<>' + b); };
    eq('PNSHP', t.n, num(f.PNSHP));
    eq('PPOSU', Math.min(t.positions, 999), num(f.PPOSU));
    eq('PKGU', t.kg, num(f.PKGU));
    eq('PM3U', t.m3c, Math.round(dec(f.PM3U) * 100));
    eq('PPTS', Math.min(t.points, 99999), num(f.PPTS));
    eq('PLBL', labelText(t.labels, 23), String(f.PLBL || '').replace(/ +$/, ''));
    return { ok: !diffs.length, diffs };
  }

  function verifyReview(t, f) {
    const diffs = [];
    const eq = (name, a, b) => { if (a !== b) diffs.push(name + ' ' + a + '<>' + b); };
    eq('VNSHP', t.n, num(f.VNSHP));
    eq('VPOSU', t.positions, num(f.VPOSU));
    eq('VKGU', t.kg, num(f.VKGU));
    eq('VM3U', t.m3c, Math.round(dec(f.VM3U) * 100));
    eq('VPTS', t.points, num(f.VPTS));
    eq('VPLTS', t.pallets, num(f.VPLTS));
    eq('VLBL', labelText(t.labels, 60), String(f.VLBL || '').replace(/ +$/, ''));
    return { ok: !diffs.length, diffs };
  }

  // --------------------------------------------------------- floor plan
  function kindOf(el) {
    if (!el) return 'standard';
    if (el.cls) return 'adr';
    if (el.haccp) return 'haccp';
    if (el.wine) return 'wine';
    return 'standard';
  }

  /**
   * Floor positions (spec 9.2): the first `nonstack` positions hold single
   * pallets, the next (stack+1)/2 hold two stacked pallets, the rest are
   * free.  With a draft (elements in draft order) each position also says
   * whose pallet stands there: single pallets in draft order, stackable
   * pallets pooled across shipments two high.
   * Returns [{ p, col, lane, state:'N'|'S'|'.', over, kind, ships:[], kinds:[] }]
   */
  function floor(positionsMax, nonstack, stack, draft) {
    const singles = [];
    const stacked = [];
    (draft || []).forEach((el) => {
      for (let i = 0; i < el.plt - el.stk; i++) singles.push(el);
      for (let i = 0; i < el.stk; i++) stacked.push(el);
    });
    const sPos = Math.floor((stack + 1) / 2);
    const used = nonstack + sPos;
    const n = Math.max(positionsMax, used);
    const out = [];
    for (let p = 1; p <= n; p++) {
      const cell = { p, col: Math.floor((p - 1) / 3) + 1, lane: ((p - 1) % 3) + 1, over: p > positionsMax, state: '.', ships: [], kinds: [] };
      if (p <= nonstack) {
        cell.state = 'N';
        const el = singles[p - 1];
        if (el) { cell.ships = [el.ship]; cell.kinds = [kindOf(el)]; }
      } else if (p <= used) {
        cell.state = 'S';
        const k = p - nonstack - 1;
        const bottom = stacked[2 * k];
        const top = stacked[2 * k + 1];
        [bottom, top].forEach((el) => { if (el) { cell.ships.push(el.ship); cell.kinds.push(kindOf(el)); } });
      }
      cell.kind = cell.kinds[0] || (cell.state === '.' ? 'empty' : null);
      out.push(cell);
    }
    return out;
  }

  /** The review's own floor plan: lanes VLAN1..3 ('[N][S][.]...') -> cells by position. */
  function floorFromLanes(lanes, type) {
    const cells = [];
    const per = lanes.map((l) => (String(l || '').match(/\[(.)\]/g) || []).map((x) => x[1]));
    const cols = Math.max(per[0].length, per[1].length, per[2].length);
    for (let c = 0; c < cols; c++) {
      for (let lane = 0; lane < 3; lane++) {
        const s = per[lane][c];
        if (s === undefined) continue;
        cells.push({ p: c * 3 + lane + 1, col: c + 1, lane: lane + 1, state: s === ' ' ? '.' : s });
      }
    }
    cells.sort((a, b) => a.p - b.p);
    return { cells, cols, roadTrain: type === 'AT' };
  }

  return {
    num, dec, ymd, hhmm, clock, minutes, cutoffLeft, pct,
    category, reason, totals, prohibitedPairs, labelText,
    verifyPool, verifyReview, kindOf, floor, floorFromLanes,
  };
}));
