/*
 * Departure Schedule Board (TLDEPTR): branded views.
 *
 * Presentation only.  Every screen is the RPG screen: the same record
 * formats, the same input fields (posted by the shell exactly as the 5250
 * would), the same function keys, the same messages.  Every number the
 * program shows is shown as the program shows it (re-punctuated for
 * English only).  What the views add is drawn from what the screen already
 * shows, plus read-only data (ui/server/tldeptr.js) for what it cannot show:
 *
 *   - the board as a split-flap "Partenze" board: a row whose content
 *     changed flips in (line, destination, departure, status)
 *   - the next Express cut-off, counted down on the business clock (the
 *     screen's clock and TLCTL, never the browser's clock)
 *   - the overnight timeline 16:00-08:00: the page's trips as bars, the
 *     heavy-vehicle ban windows of TLBAN shaded
 *   - a 561/2006 ring per driver: the day total against the 9 h limit
 *     (10 h with an extension), with the program's own rules (spec 5.4/6.1)
 *   - the promise at risk on the trip detail (ETA against the promises,
 *     exactly the Rit. column of the program) and the line's 24/48/72/96 h
 *     standard promise
 *   - an estimate (labelled "stima") of fuel cost and CO2 from the screen's
 *     km and the constants of tldeptr-model.js: never program data
 *   - the Italy map with the page's lines as arcs
 *
 * Every derived figure is computed by tldeptr-model.js (unit tested against
 * the golden screens) and, where the screen shows the same thing, checked
 * against it: the element carries data-check="pass" or "fail" (the browser
 * replay fails on any "fail").  No rule that decides what the program does
 * runs in the browser.
 *
 * Forms, subfiles and windows are the shared components (components.js).
 * No animation runs on a redraw of the same screen (ctx.replay: the language
 * switch), on a screen behind a window, or with reduced motion.
 */
(function () {
  'use strict';
  var Shell = window.ArcoShell;
  var W = window.ArcoWidgets;
  var C = window.ArcoComponents;
  var M = null;                                    // TLDeptModel, loaded by `ready`

  // what the last board showed: trip -> row signature (a changed row flips in)
  var S = { session: null, rows: {} };

  // ------------------------------------------------------------ helpers
  function h() { return Shell.h.apply(Shell, arguments); }
  function el(tag, cls, text) { return Shell.h(tag, { class: cls || null, text: text === undefined ? null : text }); }
  function txt(ctx, name, rec) { var f = ctx.field(name, rec); return f ? String(f.text == null ? '' : f.text).replace(/\s+$/, '') : ''; }
  function shown(ctx, name, rec) { var f = ctx.field(name, rec); return !!f && !f.nd; }
  /**
   * An output field shown next to an input (HSNAM, HWDAY, SCTRN, SCD1N,
   * SCD2N): the text bound to the field's own screen position, so a click
   * on it puts the cursor there, as on a 5250 (F4 then answers TLD0010).
   */
  function outField(ctx, name, rec) {
    var f = ctx.field(name, rec);
    var t = f && !f.nd ? String(f.text == null ? '' : f.text).replace(/\s+$/, '') : '';
    if (!t) return null;
    return ctx.pos(h('span', { class: 'trk-form__out', text: ctx.t(t) }), { post: f.post, len: f.len || t.length });
  }
  function rowText(r, name) { var f = r.fields[name]; return f ? String(f.text == null ? '' : f.text).replace(/\s+$/, '') : ''; }
  function card(title, opts) { return C.card(title, opts); }
  function kv(label, value, opts) { return C.kv(label, value, opts); }
  function app() { return document.getElementById('trk-app'); }

  /** A read-only lookup that may fail: null instead of an error (the view keeps the screen's data). */
  function soft(p) {
    return p.catch(function (e) { if (window.console) console.warn('trklog ui data:', e && e.message); return null; });
  }

  /** Mark a derived figure as agreeing (or not) with what the screen shows. */
  function check(node, ok, what) {
    node.setAttribute('data-check', ok ? 'pass' : 'fail');
    if (!ok) {
      node.setAttribute('data-check-what', what);
      if (window.console) console.warn('TLDEPTR view check failed:', what);
    }
    return node;
  }

  // composed RPG texts: the literals the program builds titles and notes from
  var PHRASES = ['Selezione ora di partenza - viaggio', 'Selezione autista 1 - sede', 'Selezione autista 2 - sede', 'Selezione trattore - sede',
    'ADR: serve un trattore ADR.', 'ADR: serve il patentino ADR.', 'Viaggio non ADR.', 'Impegni dal', 'Divieti del viaggio', 'Partenza standard',
    'min, 1 autista', 'min, 2 autisti', '(obbligatorio: doppio equipaggio)', 'Partenza', 'Arrivo', 'Durata', 'Cut-off', 'Divieto', 'al']
    .sort(function (a, b) { return b.length - a.length; });
  var PHRASE_RE = new RegExp('(^|\\s)(' + PHRASES.map(function (p) { return p.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); }).join('|') + ')(?=\\s|:|,|$)', 'g');
  /** A text the RPG composes from its literals and data: translate the literals only. */
  function parts(ctx, text) {
    var s = String(text == null ? '' : text).replace(/\s+$/, '');
    if (ctx.lang !== 'en' || !s) return s;
    var whole = ctx.t(s);
    if (whole !== s) return whole;
    // and the minute quantities in the UI language's number format
    // (SCFRT "..., 1.200 min", PMSUB "Durata 1.583 min, ...")
    return s.replace(PHRASE_RE, function (all, pre, p) { return pre + ctx.t(p); })
      .replace(/(^|[\s,(])(\d{1,3}(?:\.\d{3})+|\d+)(?= min\b)/g, function (all, pre, n) { return pre + ctx.n(n); });
  }

  /** TLBAN description ('Divieto mezzi pesanti - Natale', cut at 35 characters on the screen). */
  function banDesc(ctx, d) {
    var s = String(d || '').trim();
    if (ctx.lang !== 'en' || !s) return s;
    var full = ctx.u(s);
    if (full !== s) return full;
    var pre = 'Divieto mezzi pesanti -';
    if (s.indexOf(pre) === 0) {
      var rest = s.slice(pre.length).trim();
      return ctx.u(pre) + (rest ? ' ' + ctx.u(rest) : '');
    }
    return s;
  }

  var STATUS_TONE = { C: 'info', S: 'warning', D: 'ok', A: 'standard' };
  function statusBadge(ctx, code, label) {
    return h('span', { class: 'arco-badge arco-badge--' + (STATUS_TONE[code] || 'standard') }, h('b', { text: code }), label ? ' ' + ctx.t(label) : null);
  }
  function yesBadge(ctx, t, kind, ic) {
    return t === 'Sì' ? h('span', { class: 'arco-badge arco-badge--' + kind }, Shell.icon(ic, 'arco-icon--sm'), ctx.t('Sì')) : h('span', { text: ctx.t(t) });
  }
  function flagBadges(ctx, adr, haccp, ferry) {
    var box = el('span', 'trk-db-flags');
    if (adr) box.appendChild(h('span', { class: 'arco-badge arco-badge--adr' }, Shell.icon('adr', 'arco-icon--sm'), 'ADR'));
    if (haccp) box.appendChild(h('span', { class: 'arco-badge arco-badge--haccp' }, Shell.icon('food', 'arco-icon--sm'), 'HACCP'));
    if (ferry) box.appendChild(h('span', { class: 'arco-badge arco-badge--info' }, Shell.icon('ferry', 'arco-icon--sm'), ctx.t(ferry)));
    return box;
  }

  function screenName(v) {
    if (!v.formats) return null;
    var main = v.formats.filter(function (f) { return !f.window; }).map(function (f) { return f.name; });
    if (main.indexOf('BRDCTL') >= 0) return 'BOARD';
    if (main.indexOf('SCHREC') >= 0) return 'SCHEDULE';
    if (main.indexOf('DETCTL') >= 0) return 'DETAIL';
    return null;
  }

  function constText(ctx, rec, row) {
    var f = ctx.format(rec);
    var k = f && (f.constants || []).find(function (c) { return c.row === row; });
    return k ? k.text : '';
  }

  // ------------------------------------------------------------ split-flap
  var CHARSET = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';
  /** Text as split-flap characters (each in its own .arco-flap__c). */
  function flap(text, opts) {
    opts = opts || {};
    var s = String(text == null ? '' : text).replace(/\s+$/, '');
    var n = Math.max(opts.min || 0, s.length);
    var box = h('span', { class: 'arco-flap trk-flap' + (opts.cls ? ' ' + opts.cls : ''), role: 'img', 'aria-label': s || '—' });
    for (var i = 0; i < n; i++) {
      var ch = s.charAt(i) || ' ';
      box.appendChild(h('span', { class: 'arco-flap__c' + (ch === ' ' ? ' trk-flap__c--space' : ''), 'aria-hidden': 'true', 'data-ch': ch, text: ch === ' ' ? ' ' : ch }));
    }
    return box;
  }
  /** Flip every character in: a few turns through the alphabet, left to right. */
  function flipIn(ctx, box, delay) {
    var step = ctx.dur('flap');
    if (!step) return;
    Array.prototype.forEach.call(box.querySelectorAll('.arco-flap__c'), function (c, i) {
      var fin = c.getAttribute('data-ch');
      if (!fin || fin === ' ') return;
      var turns = 2 + (i * 5 + fin.charCodeAt(0)) % 4;
      var k = 0;
      // settle on the final character, for good: motion switched off or
      // reduced meanwhile, or the screen redrawn
      var settle = function () { k = turns; c.classList.remove('is-flipping'); c.textContent = fin; };
      var spin = function () {
        if (!c.isConnected || k >= turns) return;
        if (!ctx.dur('flap') || !ctx.motion() || !ctx.current()) { settle(); return; }
        k += 1;
        c.classList.remove('is-flipping');
        void c.offsetWidth;
        c.classList.add('is-flipping');
        c.textContent = k >= turns ? fin : CHARSET.charAt((fin.charCodeAt(0) * 7 + k * 13 + i) % CHARSET.length);
        if (k < turns) setTimeout(spin, step * 1.5);
      };
      c.textContent = CHARSET.charAt((fin.charCodeAt(0) + i * 3) % CHARSET.length);
      setTimeout(spin, delay + i * step * 0.5);
    });
  }

  /** The screen's 32-character overnight bar (BBAR) as cells, character by character. */
  function miniBar(ctx, bar) {
    var s = String(bar || '');
    var box = h('span', { class: 'trk-minibar', role: 'img', 'aria-label': ctx.u('Notte 16-08') + ': ' + (s.trim() || '—'), title: s });
    if (!s.trim()) { box.style.visibility = 'hidden'; }
    for (var i = 0; i < 32; i++) {
      var c = s.charAt(i);
      box.appendChild(h('i', { class: [c === '=' ? 'is-run' : c === '!' ? 'is-ban' : c === '<' ? 'is-edge' : c === '>' ? 'is-edge-r' : '', i % 4 === 0 ? 'is-hour' : ''].join(' ').trim() || null }));
    }
    return box;
  }

  // ------------------------------------------------------------ timelines
  var TICKS = ['16', '18', '20', '22', '00', '02', '04', '06', '08'];
  function ticks(list) {
    var t = el('div', 'arco-timeline__ticks');
    list.forEach(function (x) { t.appendChild(el('span', null, x)); });
    return t;
  }
  function tlBan(span, label) {
    var b = h('span', { class: 'arco-timeline__ban', style: { '--from': span.from.toFixed(2), '--to': span.to.toFixed(2) }, title: label || null });
    return b;
  }
  function tlSeg(from, to, cls, title) {
    return h('span', { class: 'arco-timeline__seg' + (cls ? ' ' + cls : ''), style: { '--from': from.toFixed(2), '--to': to.toFixed(2) }, title: title || null });
  }
  /** The parts of [a, b] (percent) that fall in the ban spans. */
  function overlaps(a, b, spans) {
    var out = [];
    spans.forEach(function (s) { var x = Math.max(a, s.from), y = Math.min(b, s.to); if (y > x) out.push([x, y]); });
    return out;
  }

  // ------------------------------------------------------------ rings (561/2006)
  /**
   * o: { code, name, total, share, today, crew, extUsed, ctl, key, limit,
   *      verdict (the screen's Esito, translated), big }
   * Without ctl/limit (TLCTL not read yet, or not available) the ring shows
   * the screen's own numbers only: driver, share, day total, Esito.
   */
  function ring(ctx, o, animate) {
    var pending = !o.ctl || !o.limit;
    var pct = pending ? 0 : M.ringPct(o.total, o.limit);
    var g = h('div', { class: 'arco-gauge' + (o.big ? '' : ' arco-gauge--sm'), style: { '--arco-value': String(pct) } },
      h('div', { class: 'arco-gauge__value', text: M.hours(o.total) }));
    var limitText = o.key === 'within' ? ctx.u('Limite 9 h') : o.key === 'ext' ? ctx.u('Limite esteso 10 h') : o.key === 'over' ? ctx.u('Oltre 10 h') : ctx.u('Limite 9 h');
    var ext = !pending && o.extUsed !== null && o.extUsed !== undefined ? ctx.u('Estensioni') + ' ' + o.extUsed + '/' + o.ctl.extmx : '';
    var box = h('div', {
      class: 'trk-ring trk-ring--' + (o.key || 'pending') + (pending ? ' trk-ring--pending' : '') + (o.big ? ' trk-ring--big' : ''), role: pending ? null : 'meter',
      'aria-valuemin': pending ? null : '0', 'aria-valuemax': pending ? null : String(o.limit), 'aria-valuenow': pending ? null : String(o.total),
      'aria-label': ctx.u('Autista') + ' ' + o.code + ': ' + M.hours(o.total) + (pending ? '' : ' / ' + M.hours(o.limit)),
      'data-driver': o.code, 'data-total': String(o.total), 'data-share': String(o.share), 'data-limit': pending ? null : String(o.limit),
    },
    g,
    h('div', { class: 'trk-ring__body' },
      h('div', { class: 'trk-ring__who' }, h('b', { text: o.code }), ' ', o.name || ''),
      h('div', { class: 'trk-ring__nums' }, h('b', { text: ctx.n(String(o.total)) }), pending ? ' min' + (o.verdict ? ' · ' + o.verdict : '') : ' / ' + ctx.n(String(o.limit)) + ' min · ' + (o.verdict || limitText)),
      o.context ? h('span', { class: 'trk-ring__note', text: o.context }) : null,
      h('span', { class: 'trk-ring__note', text: ctx.t('Quota') + ' ' + ctx.n(String(o.share)) + ' + ' + ctx.t('Già oggi') + ' ' + ctx.n(String(o.today)) + (ext ? ' · ' + ext : '') }),
      o.crew === 2 ? h('span', { class: 'trk-ring__crew' }, Shell.icon('driver'), Shell.icon('driver'), ctx.u('Doppio equipaggio')) : null));
    if (animate) ctx.later(function () { W.sweep(app(), { __ring: g }, 0); });
    return box;
  }

  // ------------------------------------------------------------ cost / CO2 estimate (not program data)
  function estimateCard(ctx, kmText) {
    var km = M.num(kmText);
    var e = M.estimate(km);
    var c = card(ctx.u('Stima costo e CO2'), { icon: 'leaf', sub: ctx.n(kmText) + ' km', cls: 'trk-est-card' });
    c.setAttribute('data-estimate', JSON.stringify(e));
    var tag = function () { return h('span', { class: 'trk-est__tag', text: ctx.u('stima') }); };
    var fig = function (label, value, cls) { return h('div', { class: 'trk-est__fig' + (cls ? ' ' + cls : '') }, h('span', { class: 'arco-label', text: label }), h('strong', { text: value }), tag()); };
    var eur = ctx.fmt(e.eur, 2);
    c.body.appendChild(h('div', { class: 'trk-est' },
      fig(ctx.u('Gasolio'), ctx.fmt(e.litres, 0) + ' l'),
      fig(ctx.u('Costo carburante'), (ctx.lang === 'en' ? '€' + eur : eur + ' €')),
      fig(ctx.u('CO2 allo scarico'), ctx.fmt(e.kgCo2, 0) + ' kg', 'trk-est__leaf')));
    var E = M.ESTIMATE;
    c.body.appendChild(h('p', { class: 'trk-est__note', text: ctx.u('Non sono dati del programma: stima da') + ' ' + ctx.n(kmText) + ' km × ' + ctx.u('consumo') + ' ' + E.litresPer100km + ' l/100 km × ' + ctx.u('prezzo gasolio Arco') + ' ' + ctx.fmt(E.dieselEurPerLitre, 3) + ' €/l (' + ctx.u('settimana') + ' ' + E.dieselPriceWeek + ') · ' + ctx.fmt(E.kgCo2PerLitre, 2) + ' kg CO2/l.' }));
    return c;
  }

  // ------------------------------------------------------------ map
  function sitesMap(net) { var m = {}; (net.sites || []).forEach(function (s) { m[s.code] = s; }); return m; }
  function lineOf(net, code) { return (net.lines || []).find(function (l) { return l.code === code; }) || null; }

  function svgEl(tag, attrs, parent) {
    var e = document.createElementNS('http://www.w3.org/2000/svg', tag);
    Object.keys(attrs || {}).forEach(function (k) { e.setAttribute(k, attrs[k]); });
    if (parent) parent.appendChild(e);
    return e;
  }

  /** Arcs of several lines at once: [{ line, tone }] (ferry lines via their ports). */
  function drawArcs(m, net, list) {
    var A = window.ArcoMap;
    var sites = sitesMap(net);
    var g = svgEl('g', { class: 'trk-map__focus trk-map__lines' }, m.overlay);
    var P = function (s) { return A.project(s.lat, s.lng); };
    var seen = {};
    list.forEach(function (x, i) {
      var l = x.line;
      var o = sites[l.orig], d = sites[l.dest];
      if (!o || !d || seen[l.code]) return;
      seen[l.code] = true;
      var legs = [];
      var route = l.ferry && l.ferryRoute ? l.ferryRoute.split(/\s+-\s+/) : null;
      var pa = route && W.PORTS[route[0]], pb = route && W.PORTS[route[1]];
      if (pa && pb) {
        legs.push({ a: P(o), b: P({ lat: pa[0], lng: pa[1] }), ferry: false });
        legs.push({ a: P({ lat: pa[0], lng: pa[1] }), b: P({ lat: pb[0], lng: pb[1] }), ferry: true });
        legs.push({ a: P({ lat: pb[0], lng: pb[1] }), b: P(d), ferry: false });
      } else legs.push({ a: P(o), b: P(d), ferry: false });
      legs.forEach(function (lg) {
        if (Math.hypot(lg.b.x - lg.a.x, lg.b.y - lg.a.y) < 1) return;
        var path = A.arc(lg.a, lg.b, lg.ferry ? 0.12 : 0.18);
        svgEl('path', { d: path, class: 'trk-map__arc-under' }, g);
        if (!lg.ferry) svgEl('path', { d: path, class: 'trk-map__arc-base' }, g);
        svgEl('path', { d: path, class: 'arco-map__arc trk-map__arc' + (lg.ferry ? ' trk-map__arc--ferry' : ' arco-map__arc--moving'), pathLength: 100, style: 'animation-delay:' + (i * 150) + 'ms' + (x.color ? ';--arco-arc-color:' + x.color : ''), 'data-line': l.code }, g);
      });
      [[o, 'orig'], [d, 'dest']].forEach(function (pr) {
        var p = P(pr[0]);
        svgEl('circle', { cx: p.x.toFixed(1), cy: p.y.toFixed(1), r: pr[1] === 'dest' ? 9 : 7, class: 'trk-map__mark trk-map__mark--' + pr[1] }, g);
      });
      var pd = P(d);
      var t = svgEl('text', { x: (pd.x + (d.lng > 15.5 ? -14 : 14)).toFixed(1), y: (pd.y + 7).toFixed(1), class: 'arco-map__label trk-map__label', 'text-anchor': d.lng > 15.5 ? 'end' : 'start' }, g);
      t.textContent = d.code;
    });
    return Object.keys(seen);
  }

  function mapLegend(ctx) {
    var legend = el('div', 'arco-legend trk-map__legend');
    legend.appendChild(h('span', null, h('i', { class: 'arco-swatch trk-swatch--hub' }), ctx.u('Hub', 'legend')));
    legend.appendChild(h('span', null, h('i', { class: 'arco-swatch trk-swatch--branch' }), ctx.u('Filiale')));
    legend.appendChild(h('span', null, h('i', { class: 'trk-swatch-line' }), ctx.u('su strada')));
    legend.appendChild(h('span', null, h('i', { class: 'trk-swatch-line trk-swatch-line--ferry' }), ctx.t('Traghetto')));
    return legend;
  }

  /** opts: { title, sub, lines: function (net) -> [{ line, color }], single: line code (zoomed, via W.setLine) } */
  function mapCard(ctx, opts) {
    var c = card(opts.title, { icon: 'route', sky: true, sub: opts.sub || null, cls: 'trk-map-card' + (opts.single ? ' trk-map-card--compact' : '') + (ctx.replay ? ' trk-still' : '') });
    var holder = el('div', 'trk-map-holder');
    c.body.appendChild(holder);
    ctx.async(ctx.data('network'), function (net) {
      var m = W.map({ sites: net.sites, title: ctx.u('Rete Arco'), attribution: ctx.u('Confini amministrativi: © ISTAT, CC BY 4.0 (via openpolis)') });
      holder.appendChild(m.el);
      if (opts.single) {
        var l = lineOf(net, opts.single);
        if (l) W.setLine(m, { orig: l.orig, dest: l.dest, ferry: l.ferry, ferryRoute: l.ferryRoute, zoom: true }, { sites: net.sites });
        return;
      }
      m.ready.then(function () {
        if (!ctx.current()) return;
        var drawn = drawArcs(m, net, opts.lines(net));
        c.setAttribute('data-lines', drawn.join(' '));
      });
    });
    c.body.appendChild(mapLegend(ctx));
    return c;
  }

  // ================================================================ BOARD
  var STATUS_COLOR = { C: 'var(--arco-sky)', S: 'var(--arco-warning)', D: 'var(--arco-ok)', A: 'var(--arco-text-secondary)' };

  function boardOptions(ctx) {
    var out = [];
    [5, 6].forEach(function (row) {
      var f = ctx.format('BRDCTL');
      (f && f.constants || []).filter(function (k) { return k.row === row; }).forEach(function (k) {
        k.text.split(/\s{2,}/).forEach(function (p) { var m = /^(\d)=(.+)$/.exec(p.trim()); if (m) out.push([m[1], m[2]]); });
      });
    });
    return out;
  }

  function rowSig(r) { return Object.keys(r.fields).filter(function (k) { return k !== 'BOPT'; }).map(function (k) { return k + '=' + rowText(r, k); }).join('|'); }

  function viewBoard(ctx, bg) {
    var fmt = ctx.format('BRDCTL');
    var rows = fmt && fmt.subfile ? fmt.subfile.rows : [];
    var animate = !bg && !ctx.replay && ctx.motion();
    var hban = txt(ctx, 'HBAN', 'BRDCTL');
    var viewC = txt(ctx, 'HVIEW', 'BRDCTL') === 'Da programmare (C)';
    var root = el('div', 'trk-db trk-db--board');

    // ---- header (the selection) and insight tiles
    var top = el('div', 'trk-db-top');
    var form = C.form(ctx, {
      rec: 'BRDCTL', title: ctx.t('Quadro partenze linee'), icon: 'truck', sub: ctx.t(constText(ctx, 'BRDCTL', 4)),
      rows: [{ label: 'Sede origine', name: 'HSITE', after: [outField(ctx, 'HSNAM', 'BRDCTL')] }, { label: 'Data partenza', name: 'HDAT', after: [outField(ctx, 'HWDAY', 'BRDCTL')], prompt: false }],
    });
    var facts = el('div', 'trk-form__facts');
    facts.appendChild(kv(ctx.t('Vista'), ctx.t(txt(ctx, 'HVIEW', 'BRDCTL')) || '—'));
    facts.appendChild(kv(ctx.t('Viaggi'), ctx.n(txt(ctx, 'HCNT', 'BRDCTL')) || '0', { code: true }));
    form.querySelector('.trk-form').appendChild(facts);
    top.appendChild(form);

    var strip = el('div', 'trk-strip' + (ctx.replay ? ' trk-still' : ''));
    var cut = h('div', { class: 'trk-insight trk-insight--night trk-insight--cutoff', 'data-loading': '1' },
      h('span', { class: 'arco-chip-icon arco-chip-icon--sky' }, Shell.icon('cutoff')),
      h('div', { class: 'trk-insight__text' },
        h('span', { class: 'trk-insight__label', text: ctx.u('Prossimo cut-off Express') }),
        h('strong', { class: 'arco-countdown trk-insight__value', text: '—' }),
        h('span', { class: 'trk-insight__sub', text: ctx.u("secondo l'orologio operativo") })));
    strip.appendChild(cut);
    strip.appendChild(tripsTile(ctx, rows));
    strip.appendChild(bansTile(ctx, hban));
    top.appendChild(strip);
    root.appendChild(top);

    // ---- the departures board, then the insights under it
    var none = ctx.format('BRDNONE');
    var noneText = none && none.constants && none.constants[0] ? none.constants[0].text : '';
    var rIndex = 0;
    var sigs = {};
    var sub = ctx.t(txt(ctx, 'HVIEW', 'BRDCTL')) + ' · ' + txt(ctx, 'HDAT', 'BRDCTL') + ' ' + ctx.t(txt(ctx, 'HWDAY', 'BRDCTL'));
    var board = C.subfile(ctx, {
      rec: 'BRDCTL', title: viewC ? ctx.u('Da programmare') : ctx.u('Partenze'), icon: 'truck', sub: sub, cls: 'trk-departures arco-night',
      tableCls: 'trk-board-table', options: boardOptions(ctx), opt: 'BOPT', optHead: 'Op',
      optLabel: function (r) { return ctx.t('Op') + ' ' + ctx.t('Viaggio') + ' ' + rowText(r, 'BTRP'); },
      more: { name: 'HMORE', rec: 'BRDFTR' }, background: bg,
      empty: h('p', { class: 'trk-empty', text: ctx.t(noneText) }),
      cols: [
        { name: 'BTRP', label: 'Viaggio', kind: 'code', cls: 'trk-db-trip' },
        { name: 'BLIN', label: 'Linea', render: function (f) { return flap(f && f.text, { min: 7 }); } },
        { name: 'BHUB', label: 'Hub destinazione', render: function (f) { return flap(f && f.text, { cls: 'trk-flap--sm' }); } },
        { name: 'BDEP', label: 'Part.', render: function (f) { return flap(f && f.text, { min: 5, cls: 'arco-flap--amber' + (f && f.text ? '' : ' trk-flap--blank') }); } },
        { name: 'BSTL', label: 'Stato', render: function (f, r) {
          var code = rowText(r, 'BSTA');
          return flap(ctx.t(f ? f.text : ''), { cls: 'trk-flap--sm' + (code === 'D' ? ' trk-flap--ok' : code === 'A' ? ' trk-flap--muted' : code === 'C' ? ' arco-flap--sky' : '') });
        } },
        { name: 'BETA', label: 'Arrivo previsto', render: function (f) { return h('span', { class: 'trk-db-eta', text: f ? f.text : '' }); } },
        { name: 'BBAR', label: 'Notte 16-08', render: function (f) { return miniBar(ctx, f ? f.text : ''); } },
        { name: 'BTRL', label: 'Mezzi', render: function (f, r) {
          return h('span', { class: 'trk-db-veh' },
            h('span', null, Shell.icon('trailer'), rowText(r, 'BTRL') || '—'),
            h('span', null, Shell.icon('truck'), rowText(r, 'BTRC') || '—'));
        } },
        { name: 'BDR1', label: 'Autisti', render: function (f, r) {
          var d1 = rowText(r, 'BDR1'), d2 = rowText(r, 'BDR2');
          return h('span', { class: 'trk-db-crew', title: d2 ? ctx.u('Doppio equipaggio') : null },
            h('span', null, Shell.icon('driver'), d1 || '—'),
            d2 ? h('span', null, Shell.icon('driver'), d2) : null);
        } },
        { name: 'BADR', label: 'Note', render: function (f, r) { return flagBadges(ctx, rowText(r, 'BADR'), rowText(r, 'BHAC'), rowText(r, 'BFRY')); } },
      ],
      row: function (tr, r) {
        var code = rowText(r, 'BSTA');
        var trip = rowText(r, 'BTRP');
        var sig = rowSig(r);
        tr.classList.add('is-' + (code || 'x').toLowerCase());
        tr.setAttribute('data-trip', trip);
        sigs[trip] = sig;
        var isNew = S.rows[trip] !== sig;
        var i = rIndex++;
        if (animate && isNew) {
          tr.classList.add('is-new');
          tr.style.setProperty('animation-delay', (i * 90) + 'ms');
          ctx.later(function () { Array.prototype.forEach.call(tr.querySelectorAll('.trk-flap'), function (b, j) { flipIn(ctx, b, i * 110 + j * 60); }); });
        }
      },
    });
    if (!bg && !ctx.replay) S.rows = sigs;
    root.appendChild(board);

    var grid = el('div', 'trk-db-grid');
    var main = el('div', 'trk-db-main');
    var night = ctx.data('night', null, { fresh: !ctx.replay });
    main.appendChild(timelineCard(ctx, night, rows, hban, animate));
    grid.appendChild(main);
    var side = el('div', 'trk-db-side');
    side.appendChild(ringsCard(ctx, rows, animate));
    side.appendChild(mapCard(ctx, {
      title: ctx.u('Linee di questa pagina'), sub: rows.length ? rows.map(function (r) { return rowText(r, 'BLIN'); }).join(' · ') : null,
      lines: function (net) {
        return rows.map(function (r) { var l = lineOf(net, rowText(r, 'BLIN')); return l ? { line: l, color: STATUS_COLOR[rowText(r, 'BSTA')] } : null; }).filter(Boolean);
      },
    }));
    grid.appendChild(side);
    root.appendChild(grid);

    // ---- the next Express cut-off on the business clock (lines + board date)
    ctx.async(Promise.all([ctx.data('network'), night]), function (res) {
      fillCutoff(ctx, cut, res[0], res[1], rows);
    });
    return root;
  }

  function tripsTile(ctx, rows) {
    var n = { C: 0, S: 0, D: 0, A: 0 };
    rows.forEach(function (r) { var c = rowText(r, 'BSTA'); if (c in n) n[c] += 1; });
    var bar = el('div', 'trk-statusbar');
    var total = rows.length || 1;
    ['C', 'S', 'D', 'A'].forEach(function (c) { if (n[c]) bar.appendChild(h('span', { class: 'is-' + c.toLowerCase(), style: { width: (n[c] * 100 / total) + '%' }, title: n[c] + ' ' + ctx.t({ C: 'Confermato', S: 'Programmato', D: 'Partito', A: 'Arrivato' }[c]) })); });
    var legend = ['C', 'S', 'D', 'A'].filter(function (c) { return n[c]; }).map(function (c) { return n[c] + ' ' + ctx.t({ C: 'Confermato', S: 'Programmato', D: 'Partito', A: 'Arrivato' }[c]).toLowerCase(); }).join(' · ');
    return h('div', { class: 'trk-insight trk-insight--trips' },
      h('span', { class: 'arco-chip-icon' }, Shell.icon('route')),
      h('div', { class: 'trk-insight__text' },
        h('span', { class: 'trk-insight__label', text: ctx.u('Viaggi sul quadro') }),
        h('strong', { class: 'trk-insight__value arco-tnum', text: ctx.n(txt(ctx, 'HCNT', 'BRDCTL')) || '0' }),
        h('span', { class: 'trk-insight__sub', text: legend ? legend + ' ' + ctx.u('in questa pagina') : '' }),
        rows.length ? bar : null));
  }

  function bansTile(ctx, hban) {
    var none = !hban || hban === 'nessuno';
    var slots = none ? 0 : hban.split('').filter(function (c) { return c === '#'; }).length;
    var dots = el('div', 'trk-bandots');
    if (!none) for (var i = 0; i < 32; i++) dots.appendChild(h('i', { class: hban.charAt(i) === '#' ? 'is-ban' : null }));
    var tile = h('div', { class: 'trk-insight trk-insight--bans' + (none ? '' : ' is-missing'), 'data-hban': hban },
      h('span', { class: 'arco-chip-icon' + (none ? ' arco-chip-icon--sky' : '') }, Shell.icon(none ? 'route' : 'ban')),
      h('div', { class: 'trk-insight__text' },
        h('span', { class: 'trk-insight__label', text: ctx.u('Divieti mezzi pesanti') }),
        h('strong', { class: 'trk-insight__value', text: none ? ctx.u('Nessun divieto stanotte') : W.hm(slots * 30) }),
        h('span', { class: 'trk-insight__sub', text: none ? ctx.t('Divieti') + ': ' + ctx.t('nessuno') : ctx.u('fasce di divieto nella notte') }),
        none ? null : dots));
    return tile;
  }

  function fillCutoff(ctx, tile, net, night, rows) {
    tile.removeAttribute('data-loading');
    var ctl = night.ctl;
    var wdate = night.wdate;
    var best = null;
    rows.forEach(function (r) {
      var st = rowText(r, 'BSTA');
      if (st !== 'C' && st !== 'S') return;
      var l = lineOf(net, rowText(r, 'BLIN'));
      if (!l || !wdate) return;
      var left = M.cutoffLeft(ctl.busDate, ctl.busTime, wdate, l.cutoff);
      if (left === null || left < 0) return;
      if (!best || left < best.left) best = { left: left, line: l };
    });
    var value = tile.querySelector('.arco-countdown');
    var sub = tile.querySelector('.trk-insight__sub');
    if (!best) {
      value.textContent = ctx.u('Nessun cut-off da attendere');
      tile.setAttribute('data-minutes', '');
      return;
    }
    var big = best.left > 24 * 60;
    // the time left on the business clock, in days as well when over 24 h
    var dl = M.daysLeft(best.left);
    value.textContent = big ? dl.days + ' ' + ctx.u('g', 'days') + ' ' + W.hm(dl.rest) : W.hm(best.left);
    value.classList.toggle('is-closing', best.left <= 60);
    if (!ctx.replay && ctx.motion() && best.left <= 60) value.classList.add('is-ticking');
    tile.setAttribute('data-minutes', String(best.left));
    tile.setAttribute('data-line', best.line.code);
    sub.textContent = ctx.u('linea') + ' ' + best.line.code + ' · ' + ctx.t('Cut-off') + ' ' + M.hm(best.line.cutoff) + (big ? ' ' + ctx.u('del', 'date') + ' ' + M.dmy(wdate) : '') + ' · ' + ctx.u("secondo l'orologio operativo") + ' ' + M.dmy(ctl.busDate) + ' ' + M.hm(ctl.busTime);
    if (!big) {
      var bar = el('div', 'arco-meter trk-insight__meter' + (best.left <= 60 ? ' arco-meter--warning' : ''));
      bar.appendChild(h('span', { class: 'arco-meter__fill', style: { '--arco-value': String(Math.max(0, Math.min(100, Math.round(best.left * 100 / 240)))) } }));
      tile.querySelector('.trk-insight__text').appendChild(bar);
    }
  }

  function slotsOfHban(hban) {
    var s = [false];
    for (var i = 0; i < 32; i++) s.push(String(hban || '').charAt(i) === '#');
    return s;
  }

  function timelineCard(ctx, nightP, rows, hban, animate) {
    var c = card(ctx.u('Viaggi e divieti di circolazione'), { icon: 'ban', sub: ctx.u('Notte operativa 16:00 - 08:00'), cls: 'trk-tl-card' });
    c.setAttribute('data-loading', '1');
    var holder = el('div', 'trk-tl');
    c.body.appendChild(holder);
    ctx.async(nightP, function (night) {
      c.removeAttribute('data-loading');
      var wdate = night.wdate || M.ymd(txt(ctx, 'HDAT', 'BRDCTL'));
      if (!wdate) return;
      // the ban line: TLBAN windows against the screen's HBAN
      check(c, M.banLine(wdate, night.bans) === (hban || 'nessuno'), 'HBAN ' + hban);
      var spans = M.banSpans(wdate, night.bans);
      var head = el('div', 'trk-tl__row trk-tl__head');
      head.appendChild(h('span', { class: 'trk-tl__label', text: ctx.t('Divieti') }));
      var hl = el('div', 'arco-timeline');
      spans.forEach(function (s) {
        var label = M.dmy(s.ban.date) + ' ' + M.hm(s.ban.from) + '-' + M.hm(s.ban.to) + ' ' + banDesc(ctx, s.ban.desc);
        hl.appendChild(tlBan(s, label));
        hl.appendChild(h('span', { class: 'trk-tl__banlabel', style: { '--from': s.from.toFixed(2) }, text: M.hm(s.ban.from) + '-' + M.hm(s.ban.to) }));
      });
      var nowAbs = M.abs(night.ctl.busDate, night.ctl.busTime);
      var nowPct = (nowAbs - M.w0(wdate)) * 100 / M.WINDOW_MIN;
      if (nowPct >= 0 && nowPct <= 100) hl.appendChild(h('span', { class: 'arco-timeline__now', style: { '--at': nowPct.toFixed(2) }, title: ctx.u('Ora operativa') + ' ' + M.hm(night.ctl.busTime) }));
      head.appendChild(hl);
      holder.appendChild(head);
      var slots = slotsOfHban(hban);
      var drawn = 0;
      rows.forEach(function (r, i) {
        var dep = rowText(r, 'BDEP');
        if (!dep) return;
        var sp = M.rowSpan(wdate, dep, rowText(r, 'BETA'));
        if (!sp) return;
        drawn += 1;
        var row = el('div', 'trk-tl__row');
        row.setAttribute('data-trip', rowText(r, 'BTRP'));
        row.appendChild(h('span', { class: 'trk-tl__label' }, rowText(r, 'BLIN'), h('small', { text: dep + ' → ' + rowText(r, 'BETA').slice(-5) })));
        var line = el('div', 'arco-timeline');
        spans.forEach(function (s) { line.appendChild(tlBan(s)); });
        var title = rowText(r, 'BLIN') + ' ' + dep + ' → ' + rowText(r, 'BETA') + (sp.before ? ' · ' + ctx.u('partito prima delle 16:00') : '') + (sp.after ? ' · ' + ctx.u('arriva dopo le 08:00') : '');
        // a trip wholly outside 16:00-08:00 has no segment (its BBAR is all dots)
        if (sp.runs) {
          var seg = tlSeg(sp.from, Math.max(sp.to, sp.from + 0.6), (sp.before ? 'is-before ' : '') + (sp.after ? 'is-after' : ''), title);
          if (animate) { seg.classList.add('is-growing'); seg.style.animationDelay = (i * 80) + 'ms'; }
          line.appendChild(seg);
        } else {
          line.setAttribute('title', title + ' · ' + ctx.u('fuori dalla notte operativa'));
        }
        overlaps(sp.from, sp.to, spans).forEach(function (o) {
          var x = tlSeg(o[0], o[1], 'is-over', ctx.u('In viaggio durante un divieto'));
          if (animate) { x.classList.add('is-growing'); x.style.animationDelay = (i * 80 + 120) + 'ms'; }
          line.appendChild(x);
        });
        if (nowPct >= 0 && nowPct <= 100) line.appendChild(h('span', { class: 'arco-timeline__now', style: { '--at': nowPct.toFixed(2) } }));
        row.appendChild(line);
        // the bar the program drew (BBAR) from the same minutes
        check(row, M.tripBar(wdate, sp.dep, sp.eta, slots) === rowText(r, 'BBAR'), 'BBAR ' + rowText(r, 'BTRP'));
        holder.appendChild(row);
      });
      if (!drawn) holder.appendChild(h('p', { class: 'arco-hint', text: ctx.u('Nessun viaggio programmato in questa pagina') }));
      var scale = el('div', 'trk-tl__scale');
      scale.appendChild(el('span'));
      scale.appendChild(ticks(TICKS));
      holder.appendChild(scale);
      var lg = el('div', 'trk-legend-row');
      lg.appendChild(h('span', null, h('i', { class: 'trk-sw-run' }), ctx.u('In viaggio')));
      lg.appendChild(h('span', null, h('i', { class: 'trk-sw-over' }), ctx.u('In viaggio durante un divieto')));
      lg.appendChild(h('span', null, h('i', { class: 'trk-sw-ban' }), ctx.u('Divieto di circolazione')));
      lg.appendChild(h('span', null, h('i', { class: 'trk-sw-now' }), ctx.u('Ora operativa') + ' ' + M.hm(night.ctl.busTime)));
      holder.appendChild(lg);
    });
    return c;
  }

  function ringsCard(ctx, rows, animate) {
    var c = card(ctx.u('Ore di guida (Reg. CE 561/2006)'), { icon: 'steering', sub: ctx.u('Tot.giorno come nel Dettaglio viaggio'), cls: 'trk-rings-card' });
    var trips = [];
    rows.forEach(function (r) { var t = rowText(r, 'BTRP'); if (rowText(r, 'BDR1') && trips.indexOf(t) < 0) trips.push(t); });
    var box = el('div', 'trk-rings');
    c.body.appendChild(box);
    if (!trips.length) { box.appendChild(h('p', { class: 'arco-hint', text: ctx.u('Nessun autista sui viaggi di questa pagina') })); return c; }
    c.setAttribute('data-loading', '1');
    ctx.async(soft(ctx.data('crews', { trips: trips.join(',') }, { fresh: !ctx.replay })), function (cr) {
      c.removeAttribute('data-loading');
      if (!cr) { box.appendChild(h('p', { class: 'arco-hint', text: ctx.u('Dati non disponibili') })); return; }
      var ctl = cr.ctl;
      rows.forEach(function (r) {
        var trip = cr.trips.find(function (t) { return String(t.trip) === rowText(r, 'BTRP'); });
        if (!trip || !rowText(r, 'BDR1')) return;
        // the board's crew is the trip's crew
        var same = trip.drv1 === rowText(r, 'BDR1') && trip.drv2 === rowText(r, 'BDR2');
        var totals = M.dayTotals(trip, { drvm: trip.drvm !== null ? trip.drvm : trip.tripDrvm }, cr.drivers, ctl.busDate);
        totals.forEach(function (d) {
          var st = M.dayState(d.total, ctl);
          var item = ring(ctx, {
            code: d.code, name: (cr.drivers[d.code] || {}).name, total: d.total, share: d.share, today: d.today, crew: d.crew, extUsed: d.extUsed, ctl: ctl,
            key: st.key, limit: st.limit, context: ctx.t('Viaggio') + ' ' + trip.trip + ' · ' + rowText(r, 'BLIN'),
          }, animate);
          box.appendChild(check(item, same, 'crew ' + trip.trip));
        });
      });
      if (!box.children.length) box.appendChild(h('p', { class: 'arco-hint', text: ctx.u('Nessun autista sui viaggi di questa pagina') }));
    });
    return c;
  }

  // ================================================================ SCHEDULE (option 2)
  function viewSchedule(ctx, bg) {
    var R = 'SCHREC';
    var T = function (n) { return txt(ctx, n, R); };
    var animate = !bg && !ctx.replay && ctx.motion();
    var root = el('div', 'trk-db trk-db--schedule');
    var v = ctx.view;
    // also behind a window (an F4 list opened after the warning): the
    // warning stays readable on the screen underneath
    var mid = v.message ? v.message.id : null;

    // warning / ready panel: the program's own message, and F10 next to it
    if (mid === 'TLD0120' || mid === 'TLD0121') {
      var late = mid === 'TLD0120';
      var p = h('div', { class: 'trk-warn' + (late ? '' : ' trk-warn--ok') + (animate ? ' is-new' : ''), 'data-msg': mid },
        h('span', { class: 'arco-chip-icon' }, Shell.icon(late ? 'warning' : 'route')),
        h('div', null,
          h('strong', { text: late ? ctx.u('Promessa a rischio') : ctx.u('Programmazione valida') }),
          h('p', { text: ctx.msg(v.message) }),
          h('p', { class: 'arco-hint', text: late ? ctx.u('Premere F10 per confermare comunque la programmazione.') : ctx.u('Premere F10 per salvare.') })),
        ctx.hasKey('F10') ? ctx.keyButton('F10', { cls: 'arco-btn--secondary' }) : null);
      root.appendChild(p);
    }

    // route band
    root.appendChild(routeBand(ctx, {
      line: T('SCLINE'), desc: T('SCLDS'),
      left: [ctx.t('Partenza'), (T('SCDATE') + ' ' + (T('SCDEP') || '--:--'))],
      right: [ctx.t('Arrivo previsto'), shown(ctx, 'SCDUR', R) && T('SCETD') ? T('SCETD') + ' ' + T('SCETT') : '—'],
      mid: ctx.n(T('SCKM')) + ' km · ' + ctx.n(T('SCDRVM')) + ' ' + ctx.t('min di guida'),
    }));

    var cols = el('div', 'trk-db-cols');
    var form = C.form(ctx, {
      rec: R, title: ctx.t('Programmazione viaggio'), icon: 'steering', sub: ctx.t('Viaggio') + ' ' + T('SCTRIP') + ' · ' + T('SCLINE'),
      rows: [
        { label: 'Partenza (HH:MM)', name: 'SCDEP' },
        { label: 'Trattore', name: 'SCTRAC', after: [outField(ctx, 'SCTRN', R)] },
        { label: 'Autista 1', name: 'SCDR1', after: [outField(ctx, 'SCD1N', R)] },
        { label: 'Autista 2', name: 'SCDR2', after: [outField(ctx, 'SCD2N', R)] },
      ],
    });
    form.body.appendChild(h('p', { class: 'arco-hint', text: ctx.u('Premere Invio per calcolare arrivo, pause e ore di guida.') }));
    cols.appendChild(form);

    var facts = card(ctx.u('Dati del viaggio'), { icon: 'trailer', sky: true, sub: T('SCLDS') });
    var g = el('div', 'trk-facts-grid');
    g.appendChild(kv(ctx.t('Stato'), statusBadge(ctx, T('SCSTA'), T('SCSTL'))));
    g.appendChild(kv(ctx.t('Data partenza'), T('SCDATE') + ' ' + ctx.t(T('SCWDAY'))));
    g.appendChild(kv(ctx.t('Cut-off'), T('SCCUT'), { code: true }));
    g.appendChild(kv(ctx.t('Partenza standard'), T('SCSTD'), { code: true }));
    g.appendChild(kv(ctx.t('ADR richiesto'), yesBadge(ctx, T('SCADR'), 'adr', 'adr')));
    g.appendChild(kv('HACCP', yesBadge(ctx, T('SCHAC'), 'haccp', 'food')));
    g.appendChild(kv(ctx.t('Traghetto'), parts(ctx, ctx.t(T('SCFRT')))));
    g.appendChild(kv(ctx.t('Semirimorchio'), T('SCTRLR'), { code: true }));
    g.appendChild(kv(ctx.t('Carico'), ctx.n(T('SCSHPS')) + ' ' + ctx.t('sped.') + ' · ' + ctx.n(T('SCPLTP')) + ' ' + ctx.t('pos.') + ' · ' + ctx.n(T('SCKG')) + ' kg'));
    g.appendChild(kv(ctx.t('punti ADR'), ctx.n(T('SCADRP'))));
    facts.body.appendChild(g);
    cols.appendChild(facts);
    root.appendChild(cols);

    // calculation result (shown by the program from the computation on)
    var cols2 = el('div', 'trk-db-cols trk-db-cols--3');
    var res = card(ctx.u('Esito del calcolo'), { icon: 'cutoff', sub: shown(ctx, 'SCDUR', R) ? T('SCETD') + ' ' + T('SCETT') + ' ' + ctx.t(T('SCEWD')) : ctx.t(constText(ctx, R, 16)), cls: 'trk-result-card' });
    if (shown(ctx, 'SCDUR', R)) {
      var nums = el('div', 'trk-result-nums');
      nums.appendChild(kv(ctx.t('Pause'), ctx.n(T('SCBRK')) + ' min', { code: true }));
      nums.appendChild(kv(ctx.t('Traghetto'), ctx.n(T('SCFRY')) + ' min', { code: true }));
      nums.appendChild(kv(ctx.t('Durata'), ctx.n(T('SCDUR')) + ' min', { code: true }));
      nums.appendChild(kv(ctx.t('Arrivo previsto'), T('SCETD') + ' ' + T('SCETT'), { code: true }));
      res.body.appendChild(nums);
      var rings = el('div', 'trk-rings');
      res.body.appendChild(rings);
      var st = el('div', 'trk-stints');
      T('SCSTN').split(/\s+/).filter(Boolean).forEach(function (x) {
        var m = /^(.+)\((\d)\)$/.exec(x);
        st.appendChild(h('span', { class: 'trk-stint' + (m && m[2] === '2' ? ' trk-stint--2' : '') }, Shell.icon('steering', 'arco-icon--sm'), m ? ctx.n(m[1]) + ' min · ' + ctx.u('Autista') + ' ' + m[2] : x));
      });
      res.body.appendChild(kv(ctx.t('Turni'), st));
      var tl = el('div', 'trk-tl');
      res.body.appendChild(tl);
      res.setAttribute('data-loading', '1');
      // the drivers, totals and Esito are the screen's: drawn now; TLCTL
      // (the night lookup) completes the rings, the checks and the timeline
      scheduleRings(ctx, rings, null, false);
      ctx.async(soft(ctx.data('night', null, { fresh: !ctx.replay })), function (night) {
        res.removeAttribute('data-loading');
        if (night) scheduleResult(ctx, res, rings, tl, night.ctl, animate);
      });
    } else {
      res.body.appendChild(h('p', { class: 'trk-empty', text: ctx.u('Premere Invio per calcolare arrivo, pause e ore di guida.') }));
    }
    cols2.appendChild(res);
    cols2.appendChild(estimateCard(ctx, T('SCKM')));
    cols2.appendChild(mapCard(ctx, { title: ctx.u('Linea del viaggio'), sub: T('SCLINE') + ' · ' + T('SCLDS'), single: T('SCLINE') }));
    root.appendChild(cols2);
    return root;
  }

  function routeBand(ctx, o) {
    // a redraw of the same screen (language switch): the marker stays still
    return h('div', { class: 'trk-route-band' + (ctx.replay ? ' trk-still' : '') },
      h('div', null, h('small', { text: o.left[0] }), h('strong', { text: o.left[1] })),
      h('div', null,
        h('div', { class: 'trk-route-band__mid', text: o.line + ' · ' + o.desc }),
        h('div', { class: 'trk-route-band__line' }),
        h('div', { class: 'trk-route-band__mid', text: o.mid + (o.note ? ' · ' + o.note : '') })),
      h('div', { class: 'trk-route-band__right' }, h('small', { text: o.right[0] }), h('strong', { text: o.right[1] })));
  }

  /**
   * The schedule screen's driver rings (R1xx / R2xx).  ctl null: the
   * screen's numbers and Esito only (no limit, nothing checked); with TLCTL
   * the rings are drawn in full and checked against the model.
   */
  function scheduleRings(ctx, rings, ctl, animate) {
    var R = 'SCHREC';
    var T = function (n) { return txt(ctx, n, R); };
    var drvm = M.num(T('SCDRVM'));
    var crew = shown(ctx, 'R2TT', R) ? 2 : 1;
    var sh = M.shares(drvm, crew);
    rings.replaceChildren();
    [['1', 'SCDR1', 'SCD1N'], ['2', 'SCDR2', 'SCD2N']].forEach(function (d, i) {
      if (!shown(ctx, 'R' + d[0] + 'TT', R)) return;
      var total = M.num(T('R' + d[0] + 'TT')), share = M.num(T('R' + d[0] + 'SH')), today = M.num(T('R' + d[0] + 'DM'));
      var esito = T('R' + d[0] + 'ES');
      var ext = M.extOf(T('R' + d[0] + 'EX'));
      var o = { code: T(d[1]), name: T(d[2]), total: total, share: share, today: today, crew: crew, extUsed: ext ? ext.used : null, verdict: ctx.t(esito), big: true };
      if (!ctl) {
        var known = M.verdictOfText(esito, { drvmx: null, drvex: null });
        o.key = known ? known.key : null;
        rings.appendChild(ring(ctx, o, false));
        return;
      }
      var vt = M.verdictOfText(esito, ctl) || M.verdict(total, ctl, ext ? ext.used : 0);
      o.ctl = ctl; o.key = vt.key; o.limit = vt.limit;
      var item = ring(ctx, o, animate);
      var calc = M.verdict(total, ctl, ext ? ext.used : 0);
      rings.appendChild(check(item, share === sh[i] && total === share + today && calc.text === esito, 'driver ' + d[0] + ' share/total/verdict'));
    });
  }

  /** Rings in full, stints check and the trip's own timeline of the schedule screen. */
  function scheduleResult(ctx, res, rings, tl, ctl, animate) {
    var R = 'SCHREC';
    var T = function (n) { return txt(ctx, n, R); };
    var drvm = M.num(T('SCDRVM'));
    var crew = shown(ctx, 'R2TT', R) ? 2 : 1;
    scheduleRings(ctx, rings, ctl, animate);
    check(res.querySelector('.trk-stints'), M.stints(drvm, crew, ctl.brkaf) === T('SCSTN'), 'Turni');
    // the trip over time: departure .. ETA, driving stints and breaks, the bans it meets
    var dd = M.ymd(T('SCDATE')), dt = M.hhmm(T('SCDEP')), ed = M.ymd(T('SCETD')), et = M.hhmm(T('SCETT'));
    if (!dd || dt === null || !ed || et === null) return;
    var dep = M.abs(dd, dt), eta = M.abs(ed, et);
    var dur = eta - dep;
    check(tl, dur === M.num(T('SCDUR')), 'Durata');
    var seg = M.segments(drvm, crew, ctl, M.num(T('SCFRY')));
    var head = el('div', 'trk-tl__row');
    head.appendChild(h('span', { class: 'trk-tl__label', title: ctx.u('Viaggio nel tempo') }, T('SCLINE'), h('small', { text: T('SCDEP') + ' → ' + T('SCETT') })));
    var line = el('div', 'arco-timeline');
    head.appendChild(line);
    tl.appendChild(head);
    var scale = el('div', 'trk-tl__scale');
    scale.appendChild(el('span'));
    scale.appendChild(ticks([T('SCDEP'), M.hm(M.fromAbs(dep + Math.round(dur / 2)).time), T('SCETT')]));
    tl.appendChild(scale);
    var P = function (m) { return dur > 0 ? Math.max(0, Math.min(100, m * 100 / dur)) : 0; };
    ctx.async(ctx.data('bans', { from: String(dd), to: String(Math.max(dd, ed)) }), function (b) {
      (b.bans || []).forEach(function (x) {
        var a = M.abs(x.date, x.from) - dep, z = M.abs(x.date, x.to) - dep;
        if (z <= 0 || a >= dur) return;
        line.insertBefore(tlBan({ from: P(a), to: P(z) }, M.dmy(x.date) + ' ' + M.hm(x.from) + '-' + M.hm(x.to) + ' ' + banDesc(ctx, x.desc)), line.firstChild);
      });
    });
    seg.forEach(function (s, i) {
      var cls = s.kind === 'break' ? 'arco-timeline__seg--break' : s.kind === 'ferry' ? 'arco-timeline__seg--ferry' : (s.driver === 2 ? 'arco-timeline__seg--d2' : '');
      var title = s.kind === 'break' ? ctx.u('pausa') + ' ' + (s.to - s.from) + ' min' : s.kind === 'ferry' ? ctx.t('Traghetto') + ' ' + (s.to - s.from) + ' min' : ctx.u('guida') + ' ' + (s.to - s.from) + ' min · ' + ctx.u('Autista') + ' ' + s.driver;
      var x = tlSeg(P(s.from), P(s.to), cls, title);
      if (animate) { x.classList.add('is-growing'); x.style.animationDelay = (i * 90) + 'ms'; }
      line.appendChild(x);
    });
    var lg = el('div', 'trk-legend-row');
    lg.appendChild(h('span', null, h('i', { class: 'trk-sw-run' }), ctx.u('guida') + ' · ' + ctx.u('Autista') + ' 1'));
    if (crew === 2) lg.appendChild(h('span', null, h('i', { class: 'trk-sw-d2' }), ctx.u('guida') + ' · ' + ctx.u('Autista') + ' 2'));
    else lg.appendChild(h('span', null, h('i', { class: 'trk-sw-break' }), ctx.u('pausa')));
    lg.appendChild(h('span', null, h('i', { class: 'trk-sw-ban' }), ctx.u('Divieto di circolazione')));
    tl.appendChild(lg);
  }

  // ================================================================ DETAIL (option 5)
  function viewDetail(ctx, bg) {
    var R = 'DETCTL';
    var T = function (n) { return txt(ctx, n, R); };
    var animate = !bg && !ctx.replay && ctx.motion();
    var root = el('div', 'trk-db trk-db--detail');
    var proj = T('DTPRJ');
    root.appendChild(routeBand(ctx, {
      line: T('DTLINE'), desc: T('DTLDS'),
      left: [ctx.t('Partenza'), T('DTDPD') + ' ' + T('DTDPT')],
      right: [ctx.t('Arrivo previsto'), T('DTETD') + ' ' + T('DTETT')],
      mid: ctx.n(T('DTKM')) + ' km · ' + ctx.n(T('DTDRVM')) + ' ' + ctx.t('min di guida'),
      note: proj ? ctx.t(proj) : '',
    }));

    var cols = el('div', 'trk-db-cols trk-db-cols--3');
    // trip data
    var facts = card(ctx.t('Dettaglio viaggio'), { icon: 'route', sub: ctx.t('Viaggio') + ' ' + T('DTTRIP') + ' · ' + T('DTDATE') + ' ' + ctx.t(T('DTWDAY')) });
    var g = el('div', 'trk-facts-grid');
    g.appendChild(kv(ctx.t('Stato'), statusBadge(ctx, T('DTSTA'), T('DTSTL'))));
    g.appendChild(kv(ctx.t('Linea'), T('DTLINE') + ' ' + T('DTLDS')));
    g.appendChild(kv(ctx.t('Cut-off'), T('DTCUT'), { code: true }));
    g.appendChild(kv(ctx.t('Partenza standard'), T('DTSTD'), { code: true }));
    g.appendChild(kv(ctx.t('Distanza'), ctx.n(T('DTKM')) + ' km', { code: true }));
    g.appendChild(kv(ctx.t('Guida'), ctx.n(T('DTDRVM')) + ' min', { code: true }));
    g.appendChild(kv(ctx.t('Pause'), ctx.n(T('DTBRK')) + ' min', { code: true }));
    g.appendChild(kv(ctx.t('Traghetto'), (T('DTFRT') === 'No' ? ctx.t('No') : T('DTFRT')) + ' · ' + ctx.n(T('DTFRYM')) + ' min'));
    if (proj) g.appendChild(h('p', { class: 'arco-hint', style: { 'grid-column': '1 / -1' }, text: ctx.t(proj) + ' ' + ctx.u('= viaggio confermato, non ancora programmato: orari dalla partenza standard o, se già passata oggi, dall\'ora operativa') }));
    facts.body.appendChild(g);
    cols.appendChild(facts);

    // crew and vehicle: rings from the screen's Quota and Tot.giorno
    var crew = card(ctx.u('Equipaggio e mezzo'), { icon: 'driver', sky: true, sub: T('DTTRAC') ? T('DTTRAC') + ' ' + T('DTTRMK') : '' });
    var veh = el('div', 'trk-facts-grid');
    veh.appendChild(kv(ctx.t('Trattore'), h('span', null, T('DTTRAC') || '—', ' ', T('DTTRMK'), T('DTTRAD') ? ' ' : null, T('DTTRAD') ? h('span', { class: 'arco-badge arco-badge--adr' }, Shell.icon('adr', 'arco-icon--sm'), 'ADR') : null)));
    veh.appendChild(kv(ctx.t('Semirim.'), h('span', null, T('DTTRLR') + ' ' + T('DTTVT') + ' ', flagBadges(ctx, T('DTTVA'), T('DTTVH'), ''))));
    crew.body.appendChild(veh);
    var rings = el('div', 'trk-rings');
    crew.body.appendChild(rings);
    var drivers = [['1', 'DTDR1', 'DTD1N', 'DTSH1', 'DTTT1'], ['2', 'DTDR2', 'DTD2N', 'DTSH2', 'DTTT2']].filter(function (d) { return shown(ctx, d[4], R) && T(d[1]); });
    if (drivers.length) {
      // the drivers, shares and day totals are the screen's: drawn now; the
      // crew lookup (TLCTL limits, DREXTUS) only completes the rings
      var drawn = drivers.map(function (d) {
        var total = M.num(T(d[4])), share = M.num(T(d[3]));
        var item = ring(ctx, { code: T(d[1]), name: T(d[2]), total: total, share: share, today: total - share, crew: drivers.length === 2 ? 2 : 1, extUsed: null, ctl: null, key: null, limit: null }, false);
        rings.appendChild(item);
        return item;
      });
      crew.setAttribute('data-loading', '1');
      ctx.async(soft(ctx.data('crews', { trips: String(M.num(T('DTTRIP'))) }, { fresh: !ctx.replay })), function (cr) {
        crew.removeAttribute('data-loading');
        if (!cr) return;
        var ctl = cr.ctl;
        var trip = cr.trips[0];
        var calc = trip ? M.dayTotals(trip, { drvm: trip.drvm !== null ? trip.drvm : trip.tripDrvm }, cr.drivers, ctl.busDate) : [];
        drivers.forEach(function (d, i) {
          var total = M.num(T(d[4])), share = M.num(T(d[3]));
          var st = M.dayState(total, ctl);
          var dc = cr.drivers[T(d[1])] || {};
          var mine = calc.find(function (x) { return x.code === T(d[1]); });
          var item = ring(ctx, { code: T(d[1]), name: T(d[2]), total: total, share: share, today: total - share, crew: drivers.length === 2 || (trip && trip.drv2) ? 2 : 1, extUsed: dc.extUsed !== undefined ? dc.extUsed : null, ctl: ctl, key: st.key, limit: st.limit }, animate);
          rings.replaceChild(check(item, !!mine && mine.share === share && mine.total === total, 'Quota/Tot.giorno ' + T(d[1])), drawn[i]);
        });
      });
    }
    // capacity of the semi-trailer: the screen's load against the trailer
    var bars = el('div', 'trk-capbars');
    [['Pos. pallet', 'DTPLTP', 'DTTVP'], ['Peso kg', 'DTKG', 'DTTVK'], ['Vol. m3', 'DTM3', 'DTTVM']].forEach(function (b) {
      var used = M.dec(T(b[1])) || 0;
      var cap = M.dec(T(b[2])) || 0;
      if (!T(b[1]) && !T(b[2])) return;
      // a capacity of zero: the screen's two numbers, no percentage to draw
      var pct = cap ? M.ringPct(used, cap) : null;
      bars.appendChild(h('div', { class: 'trk-capbar' + (cap ? '' : ' trk-capbar--nocap'), 'data-pct': pct === null ? null : String(pct) },
        h('span', { class: 'arco-label', text: ctx.u(b[0]) }),
        cap ? h('div', { class: 'arco-meter' + (pct >= 100 ? ' arco-meter--danger' : pct >= 95 ? ' arco-meter--warning' : '') }, h('span', { class: 'arco-meter__fill', style: { '--arco-value': String(pct) } })) : h('span', { class: 'trk-capbar__none', 'aria-hidden': 'true' }),
        h('span', { text: ctx.n(T(b[1])) + ' / ' + ctx.n(T(b[2])) })));
    });
    if (bars.children.length) crew.body.appendChild(kv(ctx.u('Capacità del semirimorchio'), bars));
    // the load's ADR points (row 11 "pt ADR"), as the program shows them
    var adrRow = el('div', 'trk-db-adr');
    adrRow.appendChild(kv(ctx.t('punti ADR'), ctx.n(T('DTADRP')), { cls: 'trk-db-adrpts' }));
    if (T('DTFLG')) adrRow.appendChild(flagBadges(ctx, /ADR/.test(T('DTFLG')), /HACCP/.test(T('DTFLG')), ''));
    crew.body.appendChild(adrRow);
    cols.appendChild(crew);

    // bans of the trip (rows 12-13) and F9
    cols.appendChild(bansCard(ctx, animate));
    root.appendChild(cols);

    var cols2 = el('div', 'trk-db-cols trk-db-cols--3');
    cols2.appendChild(promiseCard(ctx));
    cols2.appendChild(estimateCard(ctx, T('DTKM')));
    cols2.appendChild(mapCard(ctx, { title: ctx.u('Percorso'), sub: T('DTLINE') + ' · ' + T('DTLDS'), single: T('DTLINE') }));
    root.appendChild(cols2);

    // shipments
    var none = ctx.format('DETNONE');
    var noneText = none && none.constants && none.constants[0] ? none.constants[0].text : '';
    root.appendChild(C.subfile(ctx, {
      rec: R, title: ctx.u('Spedizioni'), icon: 'pallet', sub: ctx.n(T('DTSHPS')) + ' ' + ctx.t('sped.') + ' · ' + ctx.n(T('DTPLTP')) + ' ' + ctx.t('pos.') + ' · ' + ctx.n(T('DTKG')) + ' kg',
      more: { name: 'DTMORE', rec: 'DETFTR' }, background: bg,
      empty: h('p', { class: 'trk-empty', text: ctx.t(noneText) }),
      cols: [
        { name: 'DSSHIP', label: 'Spediz.', kind: 'code' },
        { name: 'DSCNE', label: 'Destinatario', kind: 'raw' },
        { name: 'DSCIT', label: 'Città', kind: 'raw' },
        { name: 'DSDST', label: 'Dst', kind: 'code' },
        { name: 'DSSVC', label: 'Svc', render: function (f) { var s = f ? f.text : ''; return s ? h('span', { class: 'arco-badge arco-badge--' + ({ EXP: 'express', FIX: 'fix' }[s] || 'standard') }, s) : ''; } },
        { name: 'DSPLT', label: 'Pal', kind: 'num' },
        { name: 'DSKG', label: 'Kg', kind: 'num' },
        { name: 'DSPRM', label: 'Promessa', kind: 'code' },
        { name: 'DSLAT', label: 'Rit.', render: function (f) { return f && f.text === 'Sì' ? h('span', { class: 'arco-badge arco-badge--danger arco-badge--solid' }, Shell.icon('warning', 'arco-icon--sm'), ctx.t('Sì')) : ''; } },
      ],
    }));
    return root;
  }

  function bansCard(ctx, animate) {
    var R = 'DETCTL';
    var T = function (n) { return txt(ctx, n, R); };
    var c = card(ctx.u('Divieti del viaggio', 'card'), { icon: 'ban', sub: '' });
    var lines = [T('DTBAN1'), T('DTBAN2')].map(M.banLineOf).filter(Boolean);
    var dep = M.ymd(T('DTDPD')) ? M.abs(M.ymd(T('DTDPD')), M.hhmm(T('DTDPT'))) : null;
    var eta = M.ymd(T('DTETD')) ? M.abs(M.ymd(T('DTETD')), M.hhmm(T('DTETT'))) : null;
    if (!lines.length) {
      c.body.appendChild(h('p', { class: 'trk-empty trk-empty--sm', text: ctx.u('Nessun divieto sul viaggio') + ' (' + ctx.t(T('DTBAN1') || 'nessuno') + ')' }));
    } else {
      var ul = el('ul', 'trk-banlist');
      lines.forEach(function (b, i) {
        var hit = dep !== null && eta !== null && M.abs(b.date, b.from) < eta && dep < M.abs(b.date, b.to);
        var li = h('li', { class: b.hits ? 'is-hit' : null },
          h('time', { text: b.dateText + ' ' + b.fromText + '-' + b.toText }),
          h('span', { text: banDesc(ctx, b.desc) }),
          b.hits ? h('span', { class: 'arco-badge arco-badge--danger' }, Shell.icon('no-entry', 'arco-icon--sm'), ctx.u('Interseca il viaggio')) : h('span'));
        // INTERSECA is the program's: the same overlap of [departure, ETA)
        ul.appendChild(check(li, hit === b.hits, 'INTERSECA line ' + (i + 1)));
      });
      c.body.appendChild(ul);
      // the trip's window with the listed bans
      if (dep !== null && eta !== null && eta > dep) {
        var line = el('div', 'arco-timeline');
        var P = function (m) { return Math.max(0, Math.min(100, (m - dep) * 100 / (eta - dep))); };
        lines.forEach(function (b) {
          var a = M.abs(b.date, b.from), z = M.abs(b.date, b.to);
          if (z > dep && a < eta) line.appendChild(tlBan({ from: P(a), to: P(z) }, b.dateText + ' ' + b.fromText + '-' + b.toText));
        });
        var s = tlSeg(0, 100, '', T('DTDPT') + ' → ' + T('DTETT'));
        if (animate) s.classList.add('is-growing');
        line.appendChild(s);
        lines.forEach(function (b) {
          var a = Math.max(M.abs(b.date, b.from), dep), z = Math.min(M.abs(b.date, b.to), eta);
          if (z > a) line.appendChild(tlSeg(P(a), P(z), 'is-over'));
        });
        var tlw = el('div', 'trk-tl');
        var row = el('div', 'trk-tl__row');
        row.appendChild(h('span', { class: 'trk-tl__label' }, T('DTLINE'), h('small', { text: T('DTDPT') + ' → ' + T('DTETT') })));
        row.appendChild(line);
        tlw.appendChild(row);
        c.body.appendChild(tlw);
      }
    }
    if (T('DTBANX') && ctx.hasKey('F9')) c.body.appendChild(ctx.keyButton('F9', { cls: 'arco-btn--ghost arco-btn--sm', text: ctx.u('Mostra tutti (F9)') }));
    else if (ctx.hasKey('F9') && lines.length) c.body.appendChild(ctx.keyButton('F9', { cls: 'arco-btn--ghost arco-btn--sm' }));
    return c;
  }

  function promiseCard(ctx) {
    var R = 'DETCTL';
    var T = function (n) { return txt(ctx, n, R); };
    var fmt = ctx.format(R);
    var rows = fmt && fmt.subfile ? fmt.subfile.rows : [];
    var eta = M.ymd(T('DTETD'));
    // The headline covers every shipment of the trip (the program's rule:
    // promise date SHPROM before the ETA date), whichever page is on screen;
    // the page's own rows are checked against it.
    var c = card(ctx.u('Promesse delle spedizioni'), { icon: 'cutoff', sub: ctx.u('Arrivo previsto del viaggio') + ' ' + T('DTETD') + ' ' + T('DTETT'), cls: 'trk-promise-card' });
    c.setAttribute('data-loading', '1');
    var head = el('div', 'trk-promise__head');
    var big = h('span', { class: 'trk-promise__big', text: '…' });
    head.appendChild(big);
    head.appendChild(h('span', { text: ctx.u('spedizioni in ritardo') + ' · ' + ctx.u("sull'intero viaggio") }));
    var std = h('span', { class: 'arco-hint' });
    head.appendChild(std);
    c.body.appendChild(head);
    // read again on every screen the program sends (a promise may have moved
    // since the last time this trip was shown); a redraw reuses the answer
    ctx.async(ctx.data('promises', { trip: T('DTTRIP') }, { fresh: !ctx.replay }), function (x) {
      c.removeAttribute('data-loading');
      var list = (x && x.shipments) || [];
      var lateN = M.lateCount(list, eta);
      var byShip = {};
      list.forEach(function (sh) { byShip[String(sh.ship)] = sh; });
      big.textContent = String(lateN) + ' / ' + String(list.length);
      big.classList.add(lateN ? 'is-late' : 'is-ok');
      var title = c.querySelector('.arco-card__title');
      if (title) title.textContent = lateN ? ctx.u('Promessa a rischio') : ctx.u('Promesse rispettate');
      var chip = c.querySelector('.arco-card__head .arco-chip-icon');
      if (chip && lateN) chip.replaceChildren(Shell.icon('warning'));
      c.setAttribute('data-late', String(lateN));
      c.setAttribute('data-shipments', String(list.length));
      // every row on this page: the program's Rit. agrees with the whole-trip list
      var pageOk = rows.every(function (r) {
        var sh = byShip[String(Number(rowText(r, 'DSSHIP')))];
        return !!sh && M.lateCount([sh], eta) === (rowText(r, 'DSLAT') === 'Sì' ? 1 : 0);
      });
      check(head, pageOk && list.length >= rows.length, 'whole-trip promises vs page');
    });
    if (rows.length && eta) {
      var proms = rows.map(function (r) { return M.ymd(rowText(r, 'DSPRM')); }).filter(Boolean);
      var lo = Math.min.apply(null, [M.days(eta)].concat(proms.map(M.days))) - 1;
      var hi = Math.max.apply(null, [M.days(eta)].concat(proms.map(M.days))) + 1;
      var P = function (d) { return ((M.days(d) - lo) * 100 / Math.max(1, hi - lo)).toFixed(2) + '%'; };
      var list = el('div', 'trk-promise');
      rows.forEach(function (r) {
        var prom = M.ymd(rowText(r, 'DSPRM'));
        var late = rowText(r, 'DSLAT') === 'Sì';
        var margin = M.marginDays(prom, eta);
        var mtext = margin === null ? '' : margin < 0 ? ctx.u('in ritardo di') + ' ' + (-margin) + ' ' + (margin === -1 ? ctx.u('giorno') : ctx.u('giorni')) : '+' + margin + ' ' + (margin === 1 ? ctx.u('giorno') : ctx.u('giorni'));
        var row = h('div', { class: 'trk-promise__row' + (late ? ' is-late' : ''), title: rowText(r, 'DSSHIP') + ' · ' + ctx.u('promessa') + ' ' + rowText(r, 'DSPRM') },
          h('span', { class: 'arco-code', text: rowText(r, 'DSSHIP') }),
          h('div', { class: 'trk-promise__track' },
            h('span', { class: 'trk-promise__eta', style: { '--eta': P(eta) } }),
            prom ? h('span', { class: 'trk-promise__dot', style: { '--at': P(prom) } }) : null),
          h('span', { class: 'trk-promise__margin', text: mtext }));
        // the program's Rit. column: promise date before the ETA date
        list.appendChild(check(row, M.late(prom, eta) === late, 'Rit. ' + rowText(r, 'DSSHIP')));
      });
      c.body.appendChild(list);
    }
    ctx.async(ctx.data('transit', { line: T('DTLINE') }), function (x) {
      if (!x.transit || x.transit.hours === null) return;
      std.textContent = ctx.u('Promessa standard') + ' ' + x.transit.from + ' → ' + x.transit.to + ': ' + x.transit.hours + ' h';
      c.setAttribute('data-transit-hours', String(x.transit.hours));
    });
    return c;
  }

  // ================================================================ windows (F4 prompts, F9 ban list)
  function books(ctx, r, a, b, n) {
    var box = el('span', 'trk-books');
    // "libero" is the program's own text for a free resource (BK1)
    [rowText(r, a), rowText(r, b)].filter(Boolean).forEach(function (x) { box.appendChild(h('span', { class: 'trk-book' + (x === 'libero' ? ' trk-book--free' : ''), text: ctx.t(x) })); });
    if (rowText(r, n)) box.appendChild(h('span', { class: 'trk-book', text: rowText(r, n) }));
    if (!box.children.length) box.appendChild(h('span', { class: 'trk-book trk-book--free', text: ctx.u('Libero nella finestra') }));
    return box;
  }
  function noteBadge(ctx, t) {
    var s = String(t || '').trim();
    if (!s) return '';
    var kind = /^Divieto/.test(s) ? 'danger' : /^Partenza standard/.test(s) ? 'info' : 'warning';
    return h('span', { class: 'arco-badge arco-badge--' + kind }, kind === 'danger' ? Shell.icon('ban', 'arco-icon--sm') : null, parts(ctx, s));
  }

  var WIN = {
    STPCTL: { icon: 'pin', title: 'Selezione sede origine', opt: 'PSOPT',
      // the "*" row's name is the program's literal "Tutte le sedi": translated; site names are data
      cols: [{ name: 'PSSITE', label: 'Sede', kind: 'code' }, { name: 'PSNAME', label: 'Nome', render: function (f, r, ctx) { var t = f ? f.text : ''; return rowText(r, 'PSSITE') === '*' ? ctx.t(t) : t; } }], more: 'PSMORE' },
    TRPCTL: { icon: 'truck', wide: true, sub: 'PTSUB', more: 'PTMORE', title: function (ctx, f) { return parts(ctx, f.PTTIT && f.PTTIT.text); }, opt: 'PTOPT',
      cols: [{ name: 'PTPLT', label: 'Trattore', kind: 'code' }, { name: 'PTMAK', label: 'Marca e modello', kind: 'raw' },
        { name: 'PTADR', label: 'ADR', render: function (f, r, ctx) { return yesBadge(ctx, f ? f.text : '', 'adr', 'adr'); } },
        { name: 'PTBK1', label: 'Impegni', render: function (f, r, ctx) { return books(ctx, r, 'PTBK1', 'PTBK2', 'PTBKN'); } }] },
    DRPCTL: { icon: 'driver', wide: true, sub: 'PDSUB', more: 'PDMORE', title: function (ctx, f) { return parts(ctx, f.PDTIT && f.PDTIT.text); }, opt: 'PDOPT',
      cols: [{ name: 'PDDRV', label: 'Aut.', kind: 'code' }, { name: 'PDNAM', label: 'Cognome e nome', kind: 'raw' },
        { name: 'PDADR', label: 'ADR', render: function (f, r, ctx) { return yesBadge(ctx, f ? f.text : '', 'adr', 'adr'); } },
        { name: 'PDEXP', label: 'Scadenza', render: function (f, r, ctx) { var x = rowText(r, 'PDEXS'); return h('span', null, f ? f.text : '', x ? ' ' : null, x ? h('span', { class: 'arco-badge arco-badge--danger', text: ctx.t(x) }) : null); } },
        { name: 'PDMIN', label: 'Min oggi', kind: 'num' },
        { name: 'PDEXT', label: 'Est.', kind: 'code' },
        { name: 'PDBK1', label: 'Impegni', render: function (f, r, ctx) { return books(ctx, r, 'PDBK1', 'PDBK2', 'PDBKN'); } }] },
    TMPCTL: { icon: 'cutoff', sub: 'PMSUB', more: 'PMMORE', title: function (ctx, f) { return parts(ctx, f.PMTIT && f.PMTIT.text); }, opt: 'PMOPT',
      cols: [{ name: 'PMTIM', label: 'Ora', render: function (f) { return flap(f ? f.text : '', { cls: 'trk-flap--sm' }); } },
        { name: 'PMETA', label: 'Arrivo previsto', kind: 'code' },
        { name: 'PMNOTE', label: 'Note', render: function (f, r, ctx) { return noteBadge(ctx, f ? f.text : ''); } }] },
    BNPCTL: { icon: 'ban', wide: true, sub: 'BNSUB', more: 'BNMORE', title: function (ctx, f) { return parts(ctx, f.BNTIT && f.BNTIT.text); },
      body: function (ctx, fmt, rows) { return banWindowList(ctx, rows); } },
  };

  function banWindowList(ctx, rows) {
    var ul = el('ul', 'trk-banlist');
    rows.forEach(function (r) {
      var t = rowText(r, 'BNLIN');
      var b = M.banLineOf(t);
      var li = b ? h('li', { class: b.hits ? 'is-hit' : null },
        h('time', { text: b.dateText + ' ' + b.fromText + '-' + b.toText }),
        h('span', { text: banDesc(ctx, b.desc) }),
        b.hits ? h('span', { class: 'arco-badge arco-badge--danger' }, Shell.icon('no-entry', 'arco-icon--sm'), ctx.t('INTERSECA')) : h('span'))
        : h('li', null, h('span', { text: t }));
      if (r.fields.BNLIN && r.fields.BNLIN.post) ctx.pos(li, { post: r.fields.BNLIN.post, len: 68 });
      ul.appendChild(li);
    });
    return ul;
  }

  /** The window's message line (SFLMSGID on its last line), from the capture. */
  function windowMessage(ctx) {
    var v = ctx.view;
    var cap = v.capture;
    if (!cap || !cap.layers || cap.layers.length < 2 || !v.window) return null;
    var L = cap.layers[cap.layers.length - 1];
    var hgt = v.window.h || L.height;
    var f = L.fields.find(function (x) { return x.type === 'O' && !x.noRender && x.row === hgt && x.col >= 1 && String(x.data || '').trim(); });
    if (!f) return null;
    return h('div', { class: 'arco-msg arco-msg--danger trk-win-msg', role: 'alert', 'aria-label': ctx.u('Messaggio della finestra') }, Shell.icon('warning'), h('span', { text: ctx.t(String(f.data).trim()) }));
  }

  function windowDialog(ctx) {
    var rec = ctx.view.window.rec;
    var spec = WIN[rec];
    var node = C.prompt(ctx, spec);
    if (!node) return null;
    var fmt = ctx.format(rec);
    var bodyEl = node.querySelector('.trk-dialog__body');
    var headEl = node.querySelector('.trk-dialog__head');
    // the help line is row 3 on these windows (row 2 is the program's sub-title)
    if (headEl && !headEl.querySelector('.arco-card__sub')) {
      var help = (fmt.constants || []).find(function (k) { return k.row === 3 || k.row === 2; });
      if (help) headEl.appendChild(h('span', { class: 'arco-card__sub', text: ctx.t(help.text) }));
    }
    if (spec.sub && bodyEl) {
      var s = fmt.fields[spec.sub] ? fmt.fields[spec.sub].text : '';
      if (String(s).trim()) bodyEl.insertBefore(h('p', { class: 'trk-win-sub', text: parts(ctx, s) }), bodyEl.firstChild);
    }
    var box = node.classList && node.classList.contains('trk-dialog') ? node : node.querySelector('.trk-dialog');
    if (box && (rec === 'DRPCTL' || rec === 'TRPCTL')) box.classList.add('trk-dialog--xwide');
    // the same window drawn again (language switch): no entrance animation
    if (box && ctx.replay) box.classList.add('trk-db-still');
    // the program's continuation field (PMORE: "Altro..." / "Fine") in the UI language
    var more = spec.more && fmt.fields[spec.more] ? String(fmt.fields[spec.more].text || '').trim() : '';
    var foot = node.querySelector('.trk-dialog__foot');
    if (more && foot) foot.insertBefore(h('span', { class: 'trk-more trk-win-more', 'data-more': more, text: ctx.t(more, 'more') }), foot.firstChild);
    var msg = windowMessage(ctx);
    if (msg && bodyEl) bodyEl.appendChild(msg);
    return node;
  }

  // ================================================================ dispatcher
  /**
   * A message still on line 24 after the program removed it from its queue
   * (an F4 window opened over the screen) reaches the view without its id,
   * so the message bar would show it in Italian only.  When the text is
   * exactly the one last shown with its id, it is that message: give it its
   * id, arguments and severity back (display only; nothing is posted).
   */
  function knownMessage(v) {
    var m = v.message;
    if (!m || !m.text) return;
    if (m.id) { S.lastMsg = { text: m.text, id: m.id, args: (m.args || []).slice(), sev: m.sev }; return; }
    if (S.lastMsg && S.lastMsg.text === m.text) {
      m.id = S.lastMsg.id;
      m.args = S.lastMsg.args.slice();
      if (m.sev === null || m.sev === undefined) m.sev = S.lastMsg.sev;
    }
  }

  function render(ctx) {
    var v = ctx.view;
    if (v.state !== 'screen' || !M) return null;
    if (S.session !== ctx.session) { S.session = ctx.session; S.rows = {}; S.lastMsg = null; }
    knownMessage(v);
    var name = screenName(v);
    if (!name) return null;
    var win = v.window ? v.window.rec : null;
    if (win && !WIN[win]) return null;
    var bg = !!win;
    var base = name === 'BOARD' ? viewBoard(ctx, bg) : name === 'SCHEDULE' ? viewSchedule(ctx, bg) : viewDetail(ctx, bg);
    if (!base) return null;
    base.setAttribute('data-screen', name);
    var out = h('div', { class: 'trk-layer' + (bg ? ' has-dialog' : '') }, base);
    if (bg) {
      base.setAttribute('inert', '');
      base.setAttribute('aria-hidden', 'true');
      var d = windowDialog(ctx);
      if (!d) return null;
      out.appendChild(d);
    }
    return out;
  }

  function title(ctx) {
    var name = screenName(ctx.view);
    var t = { BOARD: 'Quadro partenze linee', SCHEDULE: 'Programmazione viaggio', DETAIL: 'Dettaglio viaggio' }[name] || 'Quadro partenze linee';
    var sub = name === 'BOARD' ? txt(ctx, 'HSITE', 'BRDCTL') + ' ' + txt(ctx, 'HDAT', 'BRDCTL') : name === 'SCHEDULE' ? txt(ctx, 'SCTRIP', 'SCHREC') : name === 'DETAIL' ? txt(ctx, 'DTTRIP', 'DETCTL') : '';
    var d = txt(ctx, 'HBDAT'), tm = txt(ctx, 'HBTIM');
    return { title: ctx.t(t), sub: sub.trim() ? ' · ' + sub.trim() : '', clock: d ? d + ' ' + tm : null };
  }

  function primaryKey(ctx) {
    var v = ctx.view;
    if (v.window) return 'Enter';
    if (screenName(v) === 'SCHEDULE' && v.message && (v.message.id === 'TLD0120' || v.message.id === 'TLD0121') && ctx.hasKey('F10')) return 'F10';
    return 'Enter';
  }

  function loadCss(href) {
    return new Promise(function (resolve) {
      if (document.querySelector('link[data-trk-view="tldeptr"]')) { resolve(); return; }
      var l = document.createElement('link');
      l.rel = 'stylesheet';
      l.href = href;
      l.setAttribute('data-trk-view', 'tldeptr');
      l.onload = function () { resolve(); };
      l.onerror = function () { resolve(); };
      document.head.appendChild(l);
    });
  }

  var ready = Promise.all([
    window.TLDeptModel ? Promise.resolve() : Shell.loadScript('views/tldeptr-model.js'),
    loadCss('views/tldeptr.css'),
  ]).then(function () { M = window.TLDeptModel; });

  Shell.register('TLDEPTR', { ready: ready, render: render, title: title, primaryKey: primaryKey });
}());
