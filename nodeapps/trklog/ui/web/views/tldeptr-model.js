/*
 * Departure Board insight model: the rules of trklog/docs/TLDEPTR-SPEC.md
 * the branded views need for their insights, and the parsing of the texts
 * the RPG screen shows.
 *
 * The screen is always the authority.  Every number a view shows as the
 * program's number is the screen's own text.  What this model computes is
 * either
 *   - a picture of a screen figure (the overnight bar of a row as a
 *     timeline, the ban line as shaded windows), which the views draw only
 *     when the model gives back exactly the screen's text (banLine(),
 *     tripBar() against HBAN / BBAR); or
 *   - a figure the screen does not show, computed with the program's own
 *     rules and its integer arithmetic (dayTotals() = the detail screen's
 *     Quota / Tot.giorno, stints() = the schedule's Turni line, late() =
 *     the detail's Rit. column), each unit-tested against the recorded RPG
 *     screens (ui/test/tldeptr-model.test.js); or
 *   - an estimate that is not program data at all (estimate(): fuel, cost,
 *     CO2 from the screen's km), always labelled "stima" / "estimate".
 *
 * Plain browser script (window.TLDeptModel) and CommonJS module (tests).
 */
(function (root, factory) {
  if (typeof module === 'object' && module.exports) module.exports = factory();
  else root.TLDeptModel = factory();
}(typeof self !== 'undefined' ? self : this, function () {
  'use strict';

  // ------------------------------------------------------------ estimate constants
  /**
   * Cost and CO2 of a trip are ESTIMATES, never program data.  One place for
   * every factor, with its source or derivation:
   *   dieselEurPerLitre  Arco Spedizioni's published diesel price for the
   *                      week 12-18 January 2026 (EUR 1.661 per litre).
   *   litresPer100km     31: the fleet-wide tractor-trailer consumption of a
   *                      study done for the European Commission, "roughly
   *                      31 L/100 km", as reported in ICCT, "Literature
   *                      review: Real-world fuel consumption of heavy-duty
   *                      vehicles in the United States, China, and the
   *                      European Union" (Sharpe and Muncrief, February 2015,
   *                      theicct.org).  Single-truck magazine tests in the same
   *                      review run higher (about 36-38 L/100 km), so the
   *                      figure is a fleet average, not a worst case.
   *   kgCo2PerLitre      2.65: tank-to-wheel CO2 of road diesel, derived
   *                      from the IPCC 2006 Guidelines defaults (Vol. 2):
   *                      74,100 kg CO2/TJ for gas/diesel oil (ch. 3, table
   *                      3.2.1) x net calorific value 43.0 TJ/Gg (ch. 1,
   *                      table 1.2) = 3.186 kg CO2 per kg, x density
   *                      0.832 kg/l (inside the EN 590 range 0.820-0.845)
   *                      = 2.651 kg per litre.  ESTIMATE_DERIVATION holds the
   *                      inputs; tldeptr-model.test.js recomputes it.
   */
  const ESTIMATE_DERIVATION = Object.freeze({
    co2KgPerTJ: 74100, ncvTJPerGg: 43.0, densityKgPerLitre: 0.832,
    litresPer100kmSource: 'ICCT 2015 literature review: EU fleet-wide tractor-trailers roughly 31 L/100 km',
  });
  const ESTIMATE = Object.freeze({
    dieselEurPerLitre: 1.661,
    dieselPriceWeek: '12-18/01/2026',
    litresPer100km: 31,
    kgCo2PerLitre: 2.65,
  });

  // ------------------------------------------------------------ parsing
  /** Integer shown with '.' thousands (edit words, edit code 3): '1.583' -> 1583, '' -> 0 */
  function num(text) {
    const t = String(text == null ? '' : text).trim().replace(/\./g, '');
    if (!t) return 0;
    const v = Number(t);
    return isNaN(v) ? null : v;
  }
  /** Number with ',' decimals and '.' thousands (edit words ' 0 ,  '): ' 52,56' -> 52.56, '27.000' -> 27000 */
  function dec(text) {
    const t = String(text == null ? '' : text).trim().replace(/\./g, '').replace(',', '.');
    if (!t) return 0;
    const v = Number(t);
    return isNaN(v) ? null : v;
  }
  /** '04/12/2026' -> 20261204 (0 when not a date) */
  function ymd(text) {
    const m = /^(\d\d)\/(\d\d)\/(\d{4})$/.exec(String(text || '').trim());
    return m ? Number(m[3] + m[2] + m[1]) : 0;
  }
  /** '20:30' -> 2030 (null when not a time) */
  function hhmm(text) {
    const m = /^(\d\d):(\d\d)$/.exec(String(text || '').trim());
    return m ? Number(m[1] + m[2]) : null;
  }
  /** '05/12/2026 03:29' -> { date: 20261205, time: 329 } */
  function dateTime(text) {
    const m = /^(\d\d\/\d\d\/\d{4})\s+(\d\d:\d\d)$/.exec(String(text || '').trim());
    return m ? { date: ymd(m[1]), time: hhmm(m[2]) } : null;
  }
  /** 20261204 -> '04/12/2026' */
  function dmy(date) {
    const s = String(date).padStart(8, '0');
    return s.slice(6, 8) + '/' + s.slice(4, 6) + '/' + s.slice(0, 4);
  }
  /** 1830 -> '18:30' */
  function hm(time) {
    const s = String(time).padStart(4, '0');
    return s.slice(0, 2) + ':' + s.slice(2);
  }

  // ------------------------------------------------------------ minute clock (spec 1.2)
  const DAY0 = Date.UTC(1900, 0, 1);
  /** days(date - 1900-01-01) */
  function days(date) {
    const y = Math.floor(date / 10000);
    const mo = Math.floor(date / 100) % 100;
    const d = date % 100;
    return Math.round((Date.UTC(y, mo - 1, d) - DAY0) / 86400000);
  }
  /** abs(date, time) = days * 1440 + HH * 60 + MM */
  function abs(date, time) {
    return days(date) * 1440 + Math.floor(time / 100) * 60 + (time % 100);
  }
  /** The date that is `n` days after `date` (YYYYMMDD). */
  function addDays(date, n) {
    const t = new Date(DAY0 + (days(date) + n) * 86400000);
    return t.getUTCFullYear() * 10000 + (t.getUTCMonth() + 1) * 100 + t.getUTCDate();
  }
  /** minute number -> { date, time } */
  function fromAbs(a) {
    const q = Math.floor(a / 1440);
    const r = a % 1440;
    return { date: addDays(19000101, q), time: Math.floor(r / 60) * 100 + (r % 60) };
  }
  /** 0 = Monday (1900-01-01 is a Monday) */
  function weekday(date) { return days(date) % 7; }

  // ------------------------------------------------------------ overnight window (spec 3.5)
  const SLOTS = 32;
  const SLOT_MIN = 30;
  const WINDOW_MIN = SLOTS * SLOT_MIN;      // 960: 16:00 to 08:00
  function w0(wdate) { return abs(wdate, 1600); }

  /**
   * The bans that concern the board of `wdate`: TLBAN read from key WDATE
   * while BNDATE <= WDATE + 1.  bans: [{ date, from, to }]
   */
  function nightBans(wdate, bans) {
    const next = addDays(wdate, 1);
    return (bans || []).filter((b) => b.date >= wdate && b.date <= next)
      .sort((a, b) => (a.date - b.date) || (a.from - b.from));
  }

  /** Slots (1..32) each ban window overlaps: [bool x 33], index 0 unused. */
  function banSlots(wdate, bans) {
    const W0 = w0(wdate);
    const out = new Array(SLOTS + 1).fill(false);
    for (const b of nightBans(wdate, bans)) {
      const bs = abs(b.date, b.from);
      const be = abs(b.date, b.to);
      for (let i = 1; i <= SLOTS; i++) {
        const ss = W0 + SLOT_MIN * (i - 1);
        const se = ss + SLOT_MIN;
        if (ss < be && bs < se) out[i] = true;
      }
    }
    return out;
  }

  /** HBAN: 'nessuno', or 32 characters '#' (banned slot) / '.' */
  function banLine(wdate, bans) {
    const s = banSlots(wdate, bans);
    if (!s.some(Boolean)) return 'nessuno';
    let t = '';
    for (let i = 1; i <= SLOTS; i++) t += s[i] ? '#' : '.';
    return t;
  }

  /**
   * BBAR of a Scheduled/Departed/Arrived trip: '=' running, '!' running in a
   * ban slot, '.' not running; '<' in slot 1 when it started before 16:00 and
   * still runs at 16:00, '>' in slot 32 when it still runs at 08:00.
   * dep/eta: minute numbers; slots: banSlots()
   */
  function tripBar(wdate, dep, eta, slots) {
    const W0 = w0(wdate);
    const c = [];
    for (let i = 1; i <= SLOTS; i++) {
      const ss = W0 + SLOT_MIN * (i - 1);
      const se = ss + SLOT_MIN;
      c.push(ss < eta && dep < se ? (slots && slots[i] ? '!' : '=') : '.');
    }
    if (dep < W0 && eta > W0) c[0] = '<';
    if (eta > W0 + WINDOW_MIN && dep < W0 + WINDOW_MIN) c[SLOTS - 1] = '>';
    return c.join('');
  }

  /** A minute number as a percentage of the overnight window, clamped to 0..100. */
  function pct(wdate, a) {
    const p = (a - w0(wdate)) * 100 / WINDOW_MIN;
    return Math.max(0, Math.min(100, p));
  }

  /**
   * The timeline of one board row from the screen's own texts: the
   * departure (BDEP) on the board date, the ETA (BETA).  Only a row that
   * shows both (status S, D, A).  Returns { dep, eta, from, to, before, after, runs }
   * (from/to in % of the window) or null.
   */
  function rowSpan(wdate, bdep, beta) {
    const t = hhmm(bdep);
    const e = dateTime(beta);
    if (t === null || !e || !e.date) return null;
    const dep = abs(wdate, t);
    const eta = abs(e.date, e.time);
    const W0 = w0(wdate);
    // runs: the trip is on the road at some point of the night (the bar
    // BBAR then has a mark; a trip wholly outside it is all dots)
    return { dep, eta, from: pct(wdate, dep), to: pct(wdate, eta), before: dep < W0, after: eta > W0 + WINDOW_MIN, runs: dep < W0 + WINDOW_MIN && eta > W0 };
  }

  /** Ban windows of the night as % spans: [{ from, to, ban }] */
  function banSpans(wdate, bans) {
    const W0 = w0(wdate);
    return nightBans(wdate, bans).map((b) => ({ ban: b, from: pct(wdate, abs(b.date, b.from)), to: pct(wdate, abs(b.date, b.to)) }))
      .filter((x) => x.to > x.from && abs(x.ban.date, x.ban.to) > W0 && abs(x.ban.date, x.ban.from) < W0 + WINDOW_MIN);
  }

  // ------------------------------------------------------------ the Express cut-off on the business clock
  /**
   * Minutes from the business clock (the screen's HBDAT/HBTIM, never the
   * browser's clock) to the cut-off of a line on the board date; negative
   * once passed (rule 2: a departure at the cut-off is still allowed).
   */
  function cutoffLeft(busDate, busTime, wdate, cutoff) {
    if (!busDate || busTime === null || !wdate || cutoff === null || cutoff === undefined) return null;
    return abs(wdate, cutoff) - abs(busDate, busTime);
  }

  /** Minutes split into whole days and the minutes left over (4230 -> 2 days, 1350). */
  function daysLeft(mins) {
    var m = Math.max(0, Math.floor(mins));
    return { days: Math.floor(m / 1440), rest: m % 1440 };
  }

  // ------------------------------------------------------------ Regulation (EC) 561/2006 day totals (spec 5.4, 6.1)
  /** Integer quotient of non-negative values (fixed-form DIV). */
  function div(a, b) { return Math.floor(a / b); }

  /**
   * The share of the line's driving minutes of each driver: crew 1 all,
   * crew 2 (LNDRVM + 1) DIV 2 and LNDRVM DIV 2.
   */
  function shares(drvm, crew) {
    return crew === 2 ? [div(drvm + 1, 2), div(drvm, 2)] : [drvm, 0];
  }

  /**
   * Day total of a driver: share + DRDRVMN when the trip date is the
   * business date, else the share alone (the detail screen's Tot.giorno,
   * the schedule's Totale).
   */
  function dayTotal(share, drvmn, tripDate, busDate) {
    return share + (tripDate === busDate ? drvmn : 0);
  }

  /**
   * The detail screen's crew rows (6.1) for a trip with its drivers:
   *   trip: { date, drv1, drv2 }  line: { drvm }  drivers: { code: { drvmn, extUsed } }
   * -> [{ code, share, today, total }] for each driver the trip has (and that exists)
   */
  function dayTotals(trip, line, drivers, busDate) {
    const crew = String(trip.drv2 || '').trim() ? 2 : 1;
    const sh = shares(line.drvm, crew);
    const out = [];
    [trip.drv1, trip.drv2].forEach((code, i) => {
      const c = String(code || '').trim();
      const d = c ? drivers[c] : null;
      if (!d) return;
      const today = trip.date === busDate ? d.drvmn : 0;
      out.push({ code: c, n: i + 1, share: sh[i], today, total: sh[i] + today, extUsed: d.extUsed, crew });
    });
    return out;
  }

  /**
   * The verdict of a day total (5.4, in order) and the limit its ring is
   * drawn against: 9 h (CTDRVMX), or 10 h (CTDRVEX) when the total needs one
   * of the weekly extensions.
   *   ctl: { drvmx, drvex, extmx }; extUsed: DREXTUS
   * -> { key: 'within'|'over'|'ext'|'exhausted', text (the schedule's Esito), limit }
   */
  function verdict(total, ctl, extUsed) {
    if (total <= ctl.drvmx) return { key: 'within', text: 'Entro il limite', limit: ctl.drvmx };
    if (total > ctl.drvex) return { key: 'over', text: 'Oltre limite esteso', limit: ctl.drvex };
    if (extUsed < ctl.extmx) return { key: 'ext', text: 'Con estensione 10 h', limit: ctl.drvex };
    return { key: 'exhausted', text: 'Estensioni esaurite', limit: ctl.drvmx };
  }

  /** The limit and state from the schedule screen's own Esito text (R1ES / R2ES). */
  function verdictOfText(text, ctl) {
    const t = String(text || '').trim();
    if (t === 'Entro il limite') return { key: 'within', text: t, limit: ctl.drvmx };
    if (t === 'Con estensione 10 h') return { key: 'ext', text: t, limit: ctl.drvex };
    if (t === 'Oltre limite esteso') return { key: 'over', text: t, limit: ctl.drvex };
    if (t === 'Estensioni esaurite') return { key: 'exhausted', text: t, limit: ctl.drvmx };
    return null;
  }

  /**
   * The state of a day total already validated by a schedule (trip detail,
   * board): within 9 h, or a 10 h day (an extension), or over 10 h.
   */
  function dayState(total, ctl) {
    if (total <= ctl.drvmx) return { key: 'within', limit: ctl.drvmx };
    if (total <= ctl.drvex) return { key: 'ext', limit: ctl.drvex };
    return { key: 'over', limit: ctl.drvex };
  }

  /** "n/m" (R1EX, Est. sett.) -> { used, max } */
  function extOf(text) {
    const m = /^(\d+)\/(\d+)$/.exec(String(text || '').trim());
    return m ? { used: Number(m[1]), max: Number(m[2]) } : null;
  }

  /** Ring fill in % (0..100) of a total against its limit. */
  function ringPct(total, limit) {
    if (!limit) return 0;
    return Math.max(0, Math.min(100, Math.round(total * 1000 / limit) / 10));
  }

  /** Minutes as hours: 545 -> '9 h 05', 60 -> '1 h 00', 45 -> '0 h 45' */
  function hours(min) {
    const m = Math.max(0, Math.round(min));
    return Math.floor(m / 60) + ' h ' + String(m % 60).padStart(2, '0');
  }

  // ------------------------------------------------------------ stints (spec 5.4) and the schedule's arithmetic
  /**
   * The Turni line: crew 1 n = (LNDRVM - 1) DIV CTBRKAF + 1 stints, all of
   * CTBRKAF but the last; crew 2 k = (LNDRVM + 2 CTBRKAF - 1) DIV (2 CTBRKAF)
   * stints per driver, each share split in k parts (DIV, +1 for the first
   * share MOD k), alternating driver 1, driver 2.  LNDRVM 0: ''.
   * Minutes in the Italian format (fmtn).
   */
  function stints(drvm, crew, brkaf) {
    if (drvm <= 0) return '';
    const out = [];
    if (crew !== 2) {
      const n = div(drvm - 1, brkaf) + 1;
      for (let i = 1; i < n; i++) out.push(fmtn(brkaf) + '(1)');
      out.push(fmtn(drvm - (n - 1) * brkaf) + '(1)');
      return out.join(' ');
    }
    const k = div(div(drvm + 2 * brkaf - 1, 2), brkaf);
    const sh = shares(drvm, 2);
    const parts = sh.map((s) => {
      const p = [];
      for (let i = 1; i <= k; i++) p.push(div(s, k) + (i <= s % k ? 1 : 0));
      return p;
    });
    for (let i = 0; i < k; i++) { out.push(fmtn(parts[0][i]) + '(1)'); out.push(fmtn(parts[1][i]) + '(2)'); }
    return out.join(' ');
  }

  /** Breaks of a single driver: CTBRKMN * ((LNDRVM - 1) DIV CTBRKAF), 0 for LNDRVM 0 or a double crew. */
  function breaks(drvm, crew, ctl) {
    return crew === 1 && drvm > 0 ? ctl.brkmn * div(drvm - 1, ctl.brkaf) : 0;
  }

  /** The Italian quantity format of FMTN: '1.200', '45', '0' */
  function fmtn(n) {
    return String(Math.max(0, Math.trunc(n))).replace(/\B(?=(\d{3})+(?!\d))/g, '.');
  }

  /**
   * Driving stints as segments of the trip [dep, eta) for the trip
   * timeline: [{ from, to, kind: 'drive'|'break'|'ferry', driver }] in
   * minutes from the departure.  Display only; the screen's Turni line is
   * the authority (stints() reproduces it).
   */
  function segments(drvm, crew, ctl, ferryMin) {
    const seg = [];
    let t = 0;
    if (drvm > 0) {
      if (crew !== 2) {
        const n = div(drvm - 1, ctl.brkaf) + 1;
        for (let i = 1; i <= n; i++) {
          const len = i < n ? ctl.brkaf : drvm - (n - 1) * ctl.brkaf;
          seg.push({ from: t, to: t + len, kind: 'drive', driver: 1 });
          t += len;
          if (i < n) { seg.push({ from: t, to: t + ctl.brkmn, kind: 'break' }); t += ctl.brkmn; }
        }
      } else {
        const k = div(div(drvm + 2 * ctl.brkaf - 1, 2), ctl.brkaf);
        const sh = shares(drvm, 2);
        for (let i = 1; i <= k; i++) {
          for (let d = 0; d < 2; d++) {
            const len = div(sh[d], k) + (i <= sh[d] % k ? 1 : 0);
            seg.push({ from: t, to: t + len, kind: 'drive', driver: d + 1 });
            t += len;
          }
        }
      }
    }
    if (ferryMin > 0) seg.push({ from: t, to: t + ferryMin, kind: 'ferry' });
    return seg;
  }

  // ------------------------------------------------------------ promise (spec 5.5, 6.4)
  /** A shipment is late when its promise date is before the ETA date (the Rit. column, TLD0120). */
  function late(promDate, etaDate) {
    return !!promDate && !!etaDate && promDate < etaDate;
  }
  /**
   * Late shipments over a whole trip ([{ship, prom}] from the promises
   * provider): the program's rule, a shipment found with SHPROM before the
   * ETA date (a missing shipment has prom null and is not late).
   */
  function lateCount(list, etaDate) {
    if (!etaDate) return 0;
    return (list || []).filter(function (s) { return s && s.prom !== null && s.prom !== undefined && Number(s.prom) < etaDate; }).length;
  }
  /** Calendar days of margin: promise date - ETA date (negative = late). */
  function marginDays(promDate, etaDate) {
    if (!promDate || !etaDate) return null;
    return days(promDate) - days(etaDate);
  }

  // ------------------------------------------------------------ estimate (not program data)
  /**
   * Fuel, cost and CO2 of `km` kilometres with the ESTIMATE factors.
   * -> { km, litres, eur, kgCo2 } (litres and kg rounded to whole units,
   *    euros to the cent)
   */
  function estimate(km) {
    const l = km * ESTIMATE.litresPer100km / 100;
    return {
      km,
      litres: Math.round(l),
      eur: Math.round(l * ESTIMATE.dieselEurPerLitre * 100) / 100,
      kgCo2: Math.round(l * ESTIMATE.kgCo2PerLitre),
    };
  }

  // ------------------------------------------------------------ ban lines of the detail (spec 6.3)
  /**
   * A 68-character ban line 'GG/MM/AAAA HH:MM-HH:MM <desc 35> INTERSECA'
   * -> { date, from, to, desc, hits } or null ('nessuno', blank)
   */
  function banLineOf(text) {
    const t = String(text || '');
    const m = /^(\d\d\/\d\d\/\d{4}) (\d\d:\d\d)-(\d\d:\d\d)/.exec(t);
    if (!m) return null;
    return { date: ymd(m[1]), from: hhmm(m[2]), to: hhmm(m[3]), dateText: m[1], fromText: m[2], toText: m[3], desc: t.slice(23, 58).trim(), hits: t.slice(59).trim() === 'INTERSECA' };
  }

  return {
    ESTIMATE, ESTIMATE_DERIVATION, SLOTS, WINDOW_MIN,
    num, dec, ymd, hhmm, dateTime, dmy, hm,
    days, abs, addDays, fromAbs, weekday,
    w0, nightBans, banSlots, banLine, tripBar, pct, rowSpan, banSpans,
    cutoffLeft,
    shares, dayTotal, dayTotals, verdict, verdictOfText, dayState, extOf, ringPct, hours,
    stints, breaks, fmtn, segments,
    late, lateCount, marginDays, daysLeft,
    estimate, banLineOf,
  };
}));
