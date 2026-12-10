/*
 * Linehaul Load Builder (TLLOADR): branded views.
 *
 * Presentation only.  Every screen is the RPG screen: the same record
 * formats, the same input fields (posted by the shell exactly as the 5250
 * would), the same function keys, the same messages.  What the views add is
 * drawn from what the screen already shows, plus read-only data
 * (ui/server/tlloadr.js) for what it cannot show:
 *
 *   - the Italy map with the network and the selected line (ferry legs dashed)
 *   - the trailer floor plan, coloured by the goods on each position
 *   - gauges for pallet positions, kg, m3 and ADR points against the limits
 *   - the Express cut-off countdown on the business clock (the screen's
 *     clock field, never the browser's clock) and the fill efficiency
 *
 * Every number shown is the screen's own number.  The draft's composition
 * (which shipment stands where) is not on the screen: it is the program's
 * own draft, read (read only) from the running program (data provider
 * `draft`, ui/server/tlloadr.js), and used only when its totals equal the
 * screen's totals field by field; otherwise the floor plan shows the
 * screen's counts without colours.  No rule that decides what goes into
 * the load (option 1, F9) runs in the browser; the F9 counts are the
 * arguments of the program's message TLL0035.
 *
 * Forms, subfiles and windows are the shared components (components.js);
 * this file supplies their labels and column mappings.
 */
(function () {
  'use strict';
  var Shell = window.ArcoShell;
  var W = window.ArcoWidgets;
  var C = window.ArcoComponents;
  var M = null;                                    // TLLoadModel, loaded by `ready`

  // ------------------------------------------------------------ what the last pool screen showed
  // key = line|date of the pool; used = occupied positions drawn last (the
  // F9 fill animates the positions after it); gauges = last gauge values
  var D = { session: null, key: null, used: 0, gauges: null };
  function resetDraft(key) { D.key = key || null; D.used = 0; D.gauges = null; }

  // ------------------------------------------------------------ helpers
  function F(ctx, name, rec) { return ctx.field(name, rec) || { text: '' }; }
  function txt(ctx, name, rec) { return F(ctx, name, rec).text || ''; }
  function isRed(ctx, name, rec) { var f = ctx.field(name, rec); return !!(f && f.color === 'red'); }
  function el(tag, cls, text) { return Shell.h(tag, { class: cls || null, text: text === undefined ? null : text }); }

  var fieldOrText = function (ctx, spec, opts) { return C.fieldOrText(ctx, spec, opts); };

  function badgeSvc(ctx, svc) {
    var cls = { EXP: 'express', FIX: 'fix', SDY: 'express', STD: 'standard' }[svc] || 'standard';
    var ic = { EXP: 'express', FIX: 'fix', SDY: 'express' }[svc];
    return Shell.h('span', { class: 'arco-badge arco-badge--' + cls, title: ctx.t({ EXP: 'Express', FIX: 'Fix', SDY: 'Same Day', STD: 'Standard' }[svc] || svc) }, ic ? ctx.icon(ic, 'arco-icon--sm') : null, svc);
  }

  function statusBadge(ctx, f) {
    var s = (f && f.text) || '';
    var tone = s === 'In carico' ? 'info' : s === 'Pronta' ? 'ok' : s === 'Prenotata' ? 'warning' : s ? 'danger' : 'standard';
    if (f && f.color === 'red') tone = 'danger';
    return Shell.h('span', { class: 'arco-badge arco-badge--' + tone + (s === 'In carico' ? ' arco-badge--solid' : '') }, ctx.t(s));
  }

  function adrPlate(cls, un) {
    if (!cls) return null;
    return Shell.h('span', { class: 'arco-adr-plate trk-plate', title: 'ADR ' + cls + (un ? ' UN ' + un : '') }, Shell.h('span', { text: cls }), un ? Shell.h('span', { text: un }) : null);
  }

  function card(title, opts) { return C.card(title, opts); }
  function kv(label, value, opts) { return C.kv(label, value, opts); }

  function sitesMap(net) { var m = {}; (net.sites || []).forEach(function (s) { m[s.code] = s; }); return m; }
  function lineOf(net, code) { return (net.lines || []).find(function (l) { return l.code === code; }) || null; }

  function screenName(v) {
    if (!v.formats) return null;
    var main = v.formats.filter(function (f) { return !f.window; }).map(function (f) { return f.name; });
    if (main.indexOf('POOLCTL') >= 0) return 'POOL';
    if (main.indexOf('REVIEW') >= 0) return 'REVIEW';
    if (main.indexOf('SHPDSP') >= 0) return 'SHPDSP';
    if (main.indexOf('SELHDR') >= 0) return 'SELHDR';
    return null;
  }

  // ------------------------------------------------------------ countdown / insights
  function cutoffInsight(ctx, clockText, depText, cutText) {
    if (!cutText) return null;
    var left = M.cutoffLeft(clockText, depText, cutText);
    if (left === null) return null;
    var cls = left < 0 ? ' is-closed' : left <= 60 ? ' is-closing' : '';
    var big = left > 24 * 60;
    var head = left < 0 ? ctx.u('Cut-off Express passato da') : ctx.u('Cut-off Express tra');
    var value = big ? ctx.u('partenza di un giorno successivo') : W.hm(left);
    var box = Shell.h('div', { class: 'trk-insight trk-insight--cutoff' + cls, 'data-minutes': left },
      Shell.h('span', { class: 'arco-chip-icon arco-chip-icon--sky' }, Shell.icon('cutoff')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: head }),
        Shell.h('strong', { class: 'arco-countdown trk-insight__value' + cls, text: value }),
        Shell.h('span', { class: 'trk-insight__sub', text: ctx.u('Cut-off Express alle') + ' ' + cutText + ' · ' + ctx.u("secondo l'orologio operativo") })));
    if (left >= 0 && left <= 24 * 60) {
      var bar = el('div', 'arco-meter trk-insight__meter' + (left <= 60 ? ' arco-meter--warning' : ''));
      // the last 4 hours before the cut-off as a draining bar
      bar.appendChild(Shell.h('span', { class: 'arco-meter__fill', style: { '--arco-value': String(Math.max(0, Math.min(100, Math.round(left * 100 / 240)))) } }));
      box.querySelector('.trk-insight__text').appendChild(bar);
    }
    return box;
  }

  // ------------------------------------------------------------ gauges from screen fields
  /**
   * rows: [{ key, label, usedText, maxText (screen texts), used(), max() (their numbers),
   *          pct, red, redWord, adr }]
   * opts: { animate, prev: { key: { pct, value } } } - with `prev` the ring
   * sweeps and the number counts from the previous screen's value, at the
   * field's own precision; the last frame is the screen's text.
   */
  function gaugeSet(ctx, rows, opts) {
    var wrap = el('div', 'trk-gauges');
    var app = document.getElementById('trk-app');
    rows.forEach(function (r) {
      var used = r.used(), max = r.max();
      var pct = r.pct !== undefined ? r.pct : M.pct(used, max);
      var tone = r.red ? 'danger' : (max && pct >= 95 ? 'warning' : (r.adr ? 'adr' : ''));
      var g = W.gauge({
        label: r.label, value: ctx.n(r.usedText), limit: ctx.n(r.maxText), unit: r.unit || '', pct: Math.min(pct, 9999), pctText: ctx.n(String(pct)),
        tone: tone, note: r.red ? (r.redWord || ctx.u('Oltre il limite')) : (tone === 'warning' ? ctx.u('Vicino al limite') : null),
        noteIcon: r.red ? 'warning' : tone === 'warning' ? 'warning' : null,
      });
      g.setAttribute('data-gauge', r.key);
      g.setAttribute('data-pct', String(pct));
      g.setAttribute('data-value', String(used));
      wrap.appendChild(g);
      if (!opts || !opts.animate) return;
      var prev = opts.prev ? opts.prev[r.key] : null;
      ctx.later(function () {
        W.sweep(app, g, prev ? Math.min(100, prev.pct) : 0);
        if (prev && prev.value !== used) W.countTo(app, g.__value, prev.value, used, ctx.n(r.usedText), { dec: W.decimalsOf(r.usedText, 'it'), lang: ctx.lang });
      });
    });
    return wrap;
  }

  /** The values a gauge set shows, for the next screen's count-up. */
  function gaugeValues(wrap) {
    var out = {};
    wrap.querySelectorAll('[data-gauge]').forEach(function (g) {
      out[g.getAttribute('data-gauge')] = { pct: Number(g.getAttribute('data-pct')), value: Number(g.getAttribute('data-value')) };
    });
    return out;
  }

  // ------------------------------------------------------------ floor plan
  function floorCard(ctx, cells, opts) {
    var c = card(ctx.u('Piano di carico'), { icon: 'trailer', sky: true, sub: opts.sub, cls: 'trk-floor-card' });
    var app = document.getElementById('trk-app');
    var step = W.dur(app, 'fill');
    var fresh = new Set(opts.fresh || []);
    var order = Array.from(fresh).sort(function (a, b) { return a - b; });
    var f = W.floor(cells, {
      cols: opts.cols, roadTrain: opts.roadTrain, fresh: fresh,
      // the fill is staggered position by position, at most ~10 fill steps in all
      delay: function (cell) { return Math.round(order.indexOf(cell.p) * Math.min(step, step * 10 / Math.max(1, order.length))); },
      label: function (cell) {
        var s = cell.state === 'N' ? ctx.t('pallet singolo') : cell.state === 'S' ? ctx.t('pallet sovrapposti') : ctx.t('posto libero');
        return '#' + cell.p + ' · ' + s + (cell.ships && cell.ships.length ? ' · ' + cell.ships.join(' + ') : '') + (cell.over ? ' · ' + ctx.u('Oltre il limite') : '');
      },
    });
    c.body.appendChild(f);
    var legend = el('div', 'arco-legend trk-floor__legend');
    [['standard', ctx.u('Standard')], ['adr', ctx.u('ADR')], ['haccp', ctx.u('Alimentare')], ['wine', ctx.u('Vino')], ['empty', ctx.u('Libero')]].forEach(function (k) {
      legend.appendChild(Shell.h('span', null, Shell.h('i', { class: 'arco-swatch arco-floor__pos--' + k[0] }), k[1]));
    });
    legend.appendChild(Shell.h('span', null, Shell.h('i', { class: 'arco-swatch trk-swatch--stacked' }), ctx.u('Pallet sovrapposti')));
    c.body.appendChild(legend);
    if (opts.note) c.body.appendChild(Shell.h('p', { class: 'arco-hint trk-floor__note', text: opts.note }));
    return c;
  }

  // ------------------------------------------------------------ map card
  function mapCard(ctx, focus, opts) {
    opts = opts || {};
    var c = card(opts.title || ctx.u('Rete Arco'), { icon: 'route', sky: true, cls: 'trk-map-card' + (opts.cls ? ' ' + opts.cls : ''), sub: opts.sub });
    var holder = el('div', 'trk-map-holder');
    c.body.appendChild(holder);
    ctx.async(ctx.data('network'), function (net) {
      var m = W.map({ sites: net.sites, title: ctx.u('Rete Arco'), attribution: ctx.u('Confini amministrativi: © ISTAT, CC BY 4.0 (via openpolis)') });
      holder.appendChild(m.el);
      var f = typeof focus === 'function' ? focus(net) : focus;
      m.ready.then(function () { if (f) W.setLine(m, f, { sites: net.sites }); });
      var facts = null;
      if (opts.facts) { facts = opts.facts(net); if (facts) c.body.appendChild(facts); }
      if (opts.onMap) opts.onMap(m, net, { card: c, facts: facts });
    });
    var legend = el('div', 'arco-legend trk-map__legend');
    legend.appendChild(Shell.h('span', null, Shell.h('i', { class: 'arco-swatch trk-swatch--hub' }), ctx.u('Hub', 'legend')));
    legend.appendChild(Shell.h('span', null, Shell.h('i', { class: 'arco-swatch trk-swatch--branch' }), ctx.u('Filiale')));
    legend.appendChild(Shell.h('span', null, Shell.h('i', { class: 'trk-swatch-line' }), ctx.u('su strada')));
    legend.appendChild(Shell.h('span', null, Shell.h('i', { class: 'trk-swatch-line trk-swatch-line--ferry' }), ctx.u('Traghetto')));
    c.body.appendChild(legend);
    return c;
  }

  function lineFacts(ctx, line) {
    if (!line) return null;
    var wrap = el('div', 'trk-facts');
    wrap.appendChild(kv(ctx.u('km'), ctx.n(ctx.fmt(line.km, 0)).replace(/,/g, ctx.lang === 'en' ? ',' : '.')));
    wrap.appendChild(kv(ctx.u('Guida'), W.hm(line.driveMin)));
    if (line.ferry) wrap.appendChild(kv(ctx.u('Traghetto'), Shell.h('span', null, Shell.icon('ferry', 'arco-icon--sm'), ' ', line.ferryRoute + ' · ' + W.hm(line.ferryMin))));
    return wrap;
  }

  // ------------------------------------------------------------ SELHDR
  function viewSelhdr(ctx) {
    var root = el('div', 'trk-grid trk-grid--selhdr');
    var form = C.form(ctx, {
      rec: 'SELHDR', title: ctx.t('Costruzione carico di linea'), icon: 'truck', sub: ctx.t('Immettere i valori e premere Invio.'),
      rows: [
        { label: 'Filiale di origine', name: 'SSITE', after: ['SSITENM'] },
        { label: 'Data di partenza', name: 'SDEPDT', after: ['SDOW'], hint: '(GG/MM/AAAA)' },
        { label: 'Linea', name: 'SLINE', after: ['SLNDSC'] },
      ],
      facts: [{ label: 'Cut-off Express', name: 'SCUTOF' }, { label: 'Partenza standard', name: 'SSTDDP' }],
    });
    var ins = cutoffInsight(ctx, txt(ctx, 'SCLOCK', 'SELHDR'), F(ctx, 'SDEPDT', 'SELHDR').text, txt(ctx, 'SCUTOF', 'SELHDR'));
    if (ins) form.body.appendChild(ins);
    root.appendChild(form);

    var site = (txt(ctx, 'SSITE', 'SELHDR') || '').toUpperCase();
    var lineCode = (txt(ctx, 'SLINE', 'SELHDR') || '').toUpperCase();
    root.appendChild(mapCard(ctx, function (net) {
      var l = lineOf(net, lineCode);
      if (l) return { orig: l.orig, dest: l.dest, ferry: l.ferry, ferryRoute: l.ferryRoute, showCatchment: true };
      return site ? { orig: site } : null;
    }, {
      title: lineCode ? ctx.u('Linea selezionata') : ctx.u('Rete Arco'),
      sub: lineCode || site || null,
      facts: function (net) { return lineFacts(ctx, lineOf(net, lineCode)); },
      // the map follows what is typed in the branch and line fields (display only)
      onMap: function (m, net, parts) {
        var siteIn = root.querySelector('input[data-field="SSITE"]');
        var lineIn = root.querySelector('input[data-field="SLINE"]');
        if (!siteIn && !lineIn) return;
        var sites = sitesMap(net);
        var follow = function () {
          var lc = lineIn ? lineIn.value.trim().toUpperCase() : lineCode;
          var sc = siteIn ? siteIn.value.trim().toUpperCase() : site;
          var l = lineOf(net, lc);
          var f = l ? { orig: l.orig, dest: l.dest, ferry: l.ferry, ferryRoute: l.ferryRoute, showCatchment: true } : (sites[sc] ? { orig: sc } : {});
          W.setLine(m, f, { sites: net.sites });
          var title = parts.card.querySelector('.arco-card__title');
          var sub = parts.card.querySelector('.arco-card__sub');
          if (title) title.textContent = l ? ctx.u('Linea selezionata') : ctx.u('Rete Arco');
          if (sub) sub.textContent = l ? l.code + ' \u00B7 ' + l.desc : (sites[sc] ? sc + ' ' + sites[sc].name : '');
          var old = parts.card.querySelector('.trk-facts');
          var nf = lineFacts(ctx, l);
          if (old) old.remove();
          if (nf) parts.card.querySelector('.trk-map-holder').after(nf);
        };
        [siteIn, lineIn].forEach(function (i) { if (i) i.addEventListener('input', follow); });
      },
    }));
    return root;
  }

  // ------------------------------------------------------------ POOL
  function poolFields(ctx) {
    var o = {};
    ['PNSHP', 'PPOSU', 'PPOSM', 'PKGU', 'PKGM', 'PM3U', 'PM3M', 'PPTS', 'PPTSM', 'PLBL', 'PADRQ', 'PTRL', 'PLINE', 'PDEPDT', 'PCUTOF', 'PCLOCK'].forEach(function (n) { o[n] = txt(ctx, n, 'POOLCTL'); });
    return o;
  }

  /** The program's draft, in draft order, as pool elements: [{ ship, plt, stk, kg, m3, cls, pts, cat0, haccp, wine, ... }] */
  function draftEls(dr) {
    var byShip = {};
    dr.pool.forEach(function (e) { byShip[e.ship] = e; });
    return dr.draft.map(function (s) { return byShip[s]; }).filter(Boolean);
  }

  function viewPool(ctx, bg) {
    var v = ctx.view;
    var P = poolFields(ctx);
    var fmt = ctx.format('POOLCTL');
    var key = P.PLINE + '|' + P.PDEPDT;
    if (D.key !== key) resetDraft(key);
    var action = ctx.action || {};
    // the F9 result: the program's own message and its arguments (added, skipped)
    var f9 = !bg && action.key === 'F9' && action.pending === 'POOLCTL' && v.message && v.message.id === 'TLL0035';
    var auto = f9 ? autoCounts(v.message) : null;
    // positions drawn before this screen: a fill animates the ones after
    var before = D.used;
    var animate = !bg && !ctx.replay;

    var root = el('div', 'trk-pool');
    // ---- insight strip
    var strip = el('div', 'trk-strip');
    strip.appendChild(Shell.h('div', { class: 'trk-insight trk-insight--line' },
      Shell.h('span', { class: 'arco-chip-icon' }, Shell.icon('route')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: ctx.t('Linea') }),
        Shell.h('strong', { class: 'trk-insight__value arco-code', text: P.PLINE }),
        Shell.h('span', { class: 'trk-insight__sub', text: txt(ctx, 'PLNDSC', 'POOLCTL') + ' · ' + ctx.t('Partenza') + ' ' + P.PDEPDT + ' ' + ctx.t(txt(ctx, 'PDOW', 'POOLCTL')) }))));
    var trlNone = !P.PTRL;
    var tcon = (fmt && fmt.constants || []).find(function (c) { return c.row === 3 && c.col === 20; });
    strip.appendChild(Shell.h('div', { class: 'trk-insight trk-insight--trailer' + (trlNone ? ' is-missing' : '') },
      Shell.h('span', { class: 'arco-chip-icon' + (trlNone ? '' : ' arco-chip-icon--sky') }, Shell.icon('trailer')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: ctx.t('Semirimorchio') }),
        Shell.h('strong', { class: 'trk-insight__value arco-code', text: trlNone ? ctx.u('Nessun semirimorchio') : P.PTRL }),
        Shell.h('span', { class: 'trk-insight__sub', text: trlNone ? ctx.t(tcon ? tcon.text : 'nessuno: premere F6') : txt(ctx, 'PTRLD', 'POOLCTL') }))));
    var cut = cutoffInsight(ctx, P.PCLOCK, P.PDEPDT, P.PCUTOF);
    if (cut) strip.appendChild(cut);
    var eff = effInsight(ctx, P);
    if (eff) strip.appendChild(eff);
    if (auto) strip.appendChild(autoInsight(ctx, auto));
    root.appendChild(strip);

    // ---- body: subfile (left), capacity + floor + map (right)
    var grid = el('div', 'trk-grid trk-grid--pool');
    grid.appendChild(poolTable(ctx, bg));
    var side = el('div', 'trk-side');
    var gl = gaugeSet(ctx, [
      { key: 'pos', label: ctx.t('Pos. pallet'), usedText: P.PPOSU, maxText: P.PPOSM, used: function () { return M.num(P.PPOSU); }, max: function () { return M.num(P.PPOSM); }, red: isRed(ctx, 'PPOSU', 'POOLCTL') },
      { key: 'kg', label: ctx.t('Peso kg'), usedText: P.PKGU, maxText: P.PKGM, used: function () { return M.num(P.PKGU); }, max: function () { return M.num(P.PKGM); }, red: isRed(ctx, 'PKGU', 'POOLCTL') },
      { key: 'm3', label: ctx.t('Vol. m3'), usedText: P.PM3U, maxText: P.PM3M, used: function () { return M.dec(P.PM3U); }, max: function () { return M.dec(P.PM3M); }, red: isRed(ctx, 'PM3U', 'POOLCTL') },
      { key: 'adr', label: ctx.t('Punti ADR'), usedText: P.PPTS, maxText: P.PPTSM, used: function () { return M.num(P.PPTS); }, max: function () { return M.num(P.PPTSM); }, red: isRed(ctx, 'PADRQ', 'POOLCTL'), adr: true, redWord: ctx.t('Veicolo ADR richiesto') },
    ], { animate: animate, prev: D.gauges });
    if (!bg) D.gauges = gaugeValues(gl);
    // the screen's own draft count (PNSHP, "Spedizioni:") and ADR vehicle flag
    var cap = card(ctx.u('Capacità del semirimorchio'), { icon: 'weight', cls: 'trk-cap-card',
      sub: ctx.t('Spedizioni') + ': ' + ctx.n(P.PNSHP || '0') + ' · ' + ctx.t('Veicolo ADR') + ': ' + ctx.t(P.PADRQ || 'No') });
    cap.setAttribute('data-pnshp', String(M.num(P.PNSHP)));
    cap.body.appendChild(gl);
    var lbl = labelsRow(ctx, P.PLBL);
    if (lbl) cap.body.appendChild(lbl);
    side.appendChild(cap);
    var mapC = mapCard(ctx, function (net) {
      var l = lineOf(net, P.PLINE);
      return l ? { orig: l.orig, dest: l.dest, ferry: l.ferry, ferryRoute: l.ferryRoute, zoom: true } : null;
    }, { title: ctx.u('Linea selezionata'), sub: P.PLINE, cls: 'trk-map-card--compact', facts: function (net) { return lineFacts(ctx, lineOf(net, P.PLINE)); } });
    side.appendChild(mapC);
    var floorHolder = el('div', 'trk-floor-holder');
    // until the draft arrives: the screen's counts, every tile still (the fill runs once, below)
    floorHolder.appendChild(poolFloor(ctx, P, null, null, M.num(P.PPOSU), false));
    side.appendChild(floorHolder);
    grid.appendChild(side);
    root.appendChild(grid);

    // ---- the program's draft: floor colours, F9 fill, Express waiting
    if (!bg) {
      var used = M.num(P.PPOSU);
      D.used = used;
      ctx.async(Promise.all([ctx.data('draft', {}, { fresh: true }), P.PTRL ? ctx.data('trailer', { plate: P.PTRL }) : Promise.resolve({ trailer: null })]), function (r) {
        var dr = r[0], trl = r[1].trailer;
        var els = draftEls(dr);
        var t = M.totals(els, { adrm: dr.adrm, pairs: dr.pairs, adrMax: M.num(P.PPTSM) || 1000 });
        var check = M.verifyPool(t, P);
        root.setAttribute('data-composition', check.ok ? 'verified' : 'counts');
        if (!check.ok) root.setAttribute('data-composition-diff', check.diffs.join(';'));
        floorHolder.innerHTML = '';
        floorHolder.appendChild(poolFloor(ctx, P, check.ok ? { t: t, els: els } : null, trl, animate ? before : used, f9));
        if (cut) {
          var exp = dr.pool.filter(function (e) { return e.svc === 'EXP' && !e.inDraft && e.reason === ''; }).length;
          cut.querySelector('.trk-insight__sub').textContent += ' · ' + exp + ' ' + ctx.u('Express in attesa');
          cut.setAttribute('data-express', String(exp));
        }
      });
    }
    return root;
  }

  /** TLL0035 "Carico automatico: &1 spedizioni aggiunte, &2 escluse." -> { added, skipped } */
  function autoCounts(msg) {
    var a = msg.args || [];
    return { added: M.num(String(a[0] || '').trim()), skipped: M.num(String(a[1] || '').trim()) };
  }

  function autoInsight(ctx, auto) {
    return Shell.h('div', { class: 'trk-insight trk-insight--auto', 'data-added': String(auto.added), 'data-skipped': String(auto.skipped) },
      Shell.h('span', { class: 'arco-chip-icon arco-chip-icon--sky' }, Shell.icon('truck')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: ctx.t('Carico automatico') }),
        Shell.h('strong', { class: 'trk-insight__value arco-tnum', text: '+' + auto.added }),
        Shell.h('span', { class: 'trk-insight__sub', text: auto.added + ' ' + ctx.u('aggiunte') + ' · ' + auto.skipped + ' ' + ctx.u('escluse') })));
  }

  function effInsight(ctx, P) {
    var limits = [
      ['Pos. pallet', M.num(P.PPOSU), M.num(P.PPOSM)],
      ['Peso kg', M.num(P.PKGU), M.num(P.PKGM)],
      ['Vol. m3', M.dec(P.PM3U), M.dec(P.PM3M)],
    ].filter(function (x) { return x[2]; });
    if (!limits.length) return null;
    var best = limits.map(function (x) { return { label: x[0], pct: M.pct(x[1], x[2]) }; }).sort(function (a, b) { return b.pct - a.pct; })[0];
    var free = Math.max(0, M.num(P.PPOSM) - M.num(P.PPOSU));
    return Shell.h('div', { class: 'trk-insight trk-insight--eff', 'data-pct': best.pct },
      Shell.h('span', { class: 'arco-chip-icon arco-chip-icon--sky' }, Shell.icon('pallet')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: ctx.u('Efficienza di riempimento') }),
        Shell.h('strong', { class: 'trk-insight__value arco-tnum', text: ctx.n(String(best.pct)) + '%' }),
        Shell.h('span', { class: 'trk-insight__sub', text: ctx.u('vincolo') + ': ' + ctx.t(best.label) + ' · ' + free + ' ' + ctx.u('posti pallet liberi') })));
  }

  function labelsRow(ctx, text) {
    var labels = String(text || '').trim().split(/\s+/).filter(Boolean);
    if (!labels.length) return null;
    var row = el('div', 'trk-labels');
    row.appendChild(Shell.h('span', { class: 'arco-label', text: ctx.t('Etichette') }));
    labels.forEach(function (l) {
      row.appendChild(l === 'HACC' ? Shell.h('span', { class: 'arco-badge arco-badge--haccp' }, Shell.icon('food', 'arco-icon--sm'), 'HACCP')
        : Shell.h('span', { class: 'arco-badge arco-badge--adr', title: 'ADR ' + l }, Shell.icon('adr', 'arco-icon--sm'), l));
    });
    return row;
  }

  /**
   * The pool's floor plan: with the program's draft (comp) coloured by goods,
   * else the screen's counts.  Positions after `from` (the positions drawn
   * on the previous screen) fill in one after the other.
   */
  function poolFloor(ctx, P, comp, trl, from, f9) {
    var max = M.num(P.PPOSM);
    var used = M.num(P.PPOSU);
    var cells = comp ? M.floor(max, comp.t.nonstack, comp.t.stack, comp.els) : M.floor(max, used, 0, null);
    var n = cells.length;
    var fresh = [];
    for (var p = (from || 0) + 1; p <= used; p++) fresh.push(p);
    var note = null;
    if (!comp && used) note = ctx.u('Composizione non verificata: colori non disponibili, conteggi dal programma.');
    var sub = ctx.n(P.PPOSU) + ' / ' + ctx.n(P.PPOSM) + ' ' + ctx.t('posti');
    if (!n) {
      var empty = card(ctx.u('Piano di carico'), { icon: 'trailer', sky: true, cls: 'trk-floor-card' });
      empty.body.appendChild(Shell.h('div', { class: 'trk-empty trk-empty--sm' }, Shell.icon('trailer', 'arco-icon--lg'), Shell.h('p', { text: ctx.u('Nessun semirimorchio') + '. ' + ctx.u('Premere F6 per sceglierne uno') + '.' })));
      empty.setAttribute('data-used', '0');
      return empty;
    }
    var fc = floorCard(ctx, cells, { cols: Math.max(1, Math.ceil(n / 3)), roadTrain: !!(trl && trl.type === 'AT'), fresh: fresh, note: note, sub: sub });
    fc.setAttribute('data-used', String(used));
    fc.setAttribute('data-fresh', String(fresh.length));
    if (f9) fc.classList.add('is-autofill');
    return fc;
  }

  function poolTable(ctx, bg) {
    var noRows = ctx.format('NOROWS');
    var nr = noRows ? noRows.constants.find(function (k) { return k.row === 10; }) : null;
    return C.subfile(ctx, {
      rec: 'POOLCTL', title: ctx.t('Spedizioni'), icon: 'pallet', cls: 'trk-pool-card', tableCls: 'trk-pool-table', sub: ctx.t('Immettere le opzioni e premere Invio.'),
      options: [['1', 'Aggiungi al carico'], ['4', 'Togli dal carico'], ['5', 'Visualizza spedizione']],
      opt: 'SOPT', optHead: 'O',
      cols: [
        { name: 'SSHIP', label: 'Spediz.', kind: 'code' },
        { name: 'SSNDR', label: 'Mittente', kind: 'raw', cls: 'trk-sender' },
        { name: 'SDEST', label: 'Dst', kind: 'code' },
        { name: 'SSVC', label: 'Svc', render: function (f) { return f && f.text ? badgeSvc(ctx, f.text) : ''; } },
        { name: 'SPLT', label: 'Pl', kind: 'num' },
        { name: 'SSTK', label: 'Sv', kind: 'num' },
        { name: 'SKG', label: 'Kg', kind: 'num' },
        { name: 'SM3', label: 'm3', kind: 'num' },
        { name: 'SCL', label: 'ADR', render: function (f, r) { return f && f.text ? adrPlate(f.text, r.fields.SUN ? r.fields.SUN.text : '') : ''; } },
        { name: 'SFLG', label: 'HV', cls: 'trk-flags', render: function (f) {
          var flg = f ? f.text : '';
          return Shell.h('span', null,
            flg.indexOf('H') >= 0 ? Shell.h('span', { class: 'arco-badge arco-badge--haccp', title: 'HACCP' }, Shell.icon('food', 'arco-icon--sm'), 'H') : null,
            flg.indexOf('V') >= 0 ? Shell.h('span', { class: 'arco-badge arco-badge--wine', title: ctx.u('Vino') }, Shell.icon('wine', 'arco-icon--sm'), 'V') : null);
        } },
        { name: 'SPROM', label: 'Cons.', kind: 'code' },
        { name: 'SSTATO', label: 'Stato', render: function (f) { return statusBadge(ctx, f); } },
      ],
      row: function (tr, r) {
        var fx = r.fields;
        if (fx.SSHIP && fx.SSHIP.hi) tr.classList.add('is-selected');
        if (fx.SSTATO && fx.SSTATO.color === 'red') tr.classList.add('is-rejected');
        tr.setAttribute('data-ship', fx.SSHIP ? fx.SSHIP.text : '');
      },
      empty: Shell.h('div', { class: 'trk-empty' }, Shell.icon('pallet', 'arco-icon--lg'), Shell.h('p', { text: ctx.t(nr ? nr.text : 'Nessuna spedizione su questa linea.') })),
      more: { name: 'PMORE', rec: 'POOLFTR' },
      background: bg,
    });
  }

  // ------------------------------------------------------------ REVIEW
  function viewReview(ctx, bg) {
    var R = function (n) { return txt(ctx, n, 'REVIEW'); };
    var root = el('div', 'trk-review');
    var strip = el('div', 'trk-strip');
    strip.appendChild(Shell.h('div', { class: 'trk-insight trk-insight--line' },
      Shell.h('span', { class: 'arco-chip-icon' }, Shell.icon('route')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: ctx.t('Linea') }),
        Shell.h('strong', { class: 'trk-insight__value arco-code', text: R('VLINE') }),
        Shell.h('span', { class: 'trk-insight__sub', text: R('VLNDSC') + ' · ' + ctx.t('Partenza') + ' ' + R('VDEPDT') + ' ' + ctx.t(R('VDOW')) }))));
    strip.appendChild(Shell.h('div', { class: 'trk-insight trk-insight--trailer' },
      Shell.h('span', { class: 'arco-chip-icon arco-chip-icon--sky' }, Shell.icon('trailer')),
      Shell.h('div', { class: 'trk-insight__text' },
        Shell.h('span', { class: 'trk-insight__label', text: ctx.t('Semirimorchio') }),
        Shell.h('strong', { class: 'trk-insight__value arco-code', text: R('VTRL') || '—' }),
        Shell.h('span', { class: 'trk-insight__sub' }, R('VTRLD') + ' ',
          R('VTADR') === 'Sì' ? Shell.h('span', { class: 'arco-badge arco-badge--adr' }, Shell.icon('adr-plate', 'arco-icon--sm'), 'ADR') : null, ' ',
          R('VTHACC') === 'Sì' ? Shell.h('span', { class: 'arco-badge arco-badge--haccp' }, Shell.icon('food', 'arco-icon--sm'), 'HACCP') : null))));
    // outcome banner (row 22 MSGCON)
    var out = (ctx.format('REVIEW').constants || []).find(function (k) { return k.row === 22; });
    if (out) {
      var bad = out.color === 'red';
      strip.appendChild(Shell.h('div', { class: 'trk-insight trk-insight--outcome ' + (bad ? 'is-bad' : 'is-good'), 'data-outcome': bad ? 'blocked' : 'ok' },
        Shell.h('span', { class: 'arco-chip-icon' + (bad ? '' : ' arco-chip-icon--sky') }, Shell.icon(bad ? 'no-entry' : 'route')),
        Shell.h('div', { class: 'trk-insight__text' },
          Shell.h('span', { class: 'trk-insight__label', text: bad ? ctx.u('Non confermabile') : ctx.u('Pronta per la conferma') }),
          Shell.h('span', { class: 'trk-insight__outcome', text: ctx.t(out.text) }))));
    }
    root.appendChild(strip);

    var grid = el('div', 'trk-grid trk-grid--review');
    // floor plan from the screen's lanes
    var lanes = [R('VLAN1'), R('VLAN2'), R('VLAN3')];
    var lf = M.floorFromLanes(lanes, null);
    var cells = lf.cells.map(function (c) { return { p: c.p, col: c.col, lane: c.lane, state: c.state, kind: c.state === '.' ? 'empty' : null, ships: [], kinds: [] }; });
    var exc = R('VEXC');
    var floorHolder = el('div', 'trk-floor-holder');
    // drawn twice: first from the screen's lanes with every tile still, then
    // once the draft arrives, when the positions fill in (once)
    var drawFloor = function (cs, trl, note, fill) {
      floorHolder.innerHTML = '';
      var fresh = !fill || bg || ctx.replay ? [] : cs.filter(function (c) { return c.state !== '.'; }).map(function (c) { return c.p; });
      var fc = floorCard(ctx, cs, { cols: lf.cols, roadTrain: !!(trl && trl.type === 'AT'), fresh: fresh, note: note, sub: ctx.u('visto da sopra, cabina a sinistra') });
      if (exc) fc.body.appendChild(Shell.h('p', { class: 'arco-error trk-floor__over' }, Shell.icon('warning', 'arco-icon--sm'), ' ' + ctx.t('Oltre:') + ' ' + exc + ' ' + ctx.t('posti')));
      floorHolder.appendChild(fc);
    };
    drawFloor(cells, null, null);
    grid.appendChild(floorHolder);

    // checks
    var checks = card(ctx.u('Esito controlli'), { icon: 'weight', cls: 'trk-checks-card' });
    var gl = gaugeSet(ctx, [
      { key: 'pos', label: ctx.t('Posti pallet'), usedText: R('VPOSU'), maxText: R('VPOSM'), used: function () { return M.num(R('VPOSU')); }, max: function () { return M.num(R('VPOSM')); }, pct: M.num(R('VPOSP')), red: isRed(ctx, 'VPOSE', 'REVIEW'), redWord: ctx.t(R('VPOSE')) },
      { key: 'kg', label: ctx.t('Peso kg'), usedText: R('VKGU'), maxText: R('VKGM'), used: function () { return M.num(R('VKGU')); }, max: function () { return M.num(R('VKGM')); }, pct: M.num(R('VKGP')), red: isRed(ctx, 'VKGE', 'REVIEW'), redWord: ctx.t(R('VKGE')) },
      { key: 'm3', label: ctx.t('Volume m3'), usedText: R('VM3U'), maxText: R('VM3M'), used: function () { return M.dec(R('VM3U')); }, max: function () { return M.dec(R('VM3M')); }, pct: M.num(R('VM3P')), red: isRed(ctx, 'VM3E', 'REVIEW'), redWord: ctx.t(R('VM3E')) },
      { key: 'adr', label: ctx.t('Punti ADR (1.1.3.6)'), usedText: R('VPTS'), maxText: R('VPTSM'), used: function () { return M.num(R('VPTS')); }, max: function () { return M.num(R('VPTSM')); }, pct: M.num(R('VPTSP')), adr: true, red: false },
    ], { animate: !bg && !ctx.replay });
    checks.body.appendChild(gl);
    var tbl = Shell.h('table', { class: 'arco-table arco-table--dense trk-checks' });
    tbl.appendChild(Shell.h('thead', null, Shell.h('tr', null, ['Controllo', 'Carico', 'Limite', 'Satur.%', 'Esito'].map(function (x, i) { return Shell.h('th', { class: i && i < 4 ? 'arco-num' : null, scope: 'col', text: ctx.t(x) }); }))));
    var tb = Shell.h('tbody');
    var esito = function (name) {
      var f = ctx.field(name, 'REVIEW');
      if (!f || !f.text) return '';
      var red = f.color === 'red';
      return Shell.h('span', { class: 'arco-badge ' + (red ? 'arco-badge--danger arco-badge--solid' : 'arco-badge--ok') }, Shell.icon(red ? 'warning' : 'route', 'arco-icon--sm'), ctx.t(f.text));
    };
    var row = function (label, u, m, p, e) {
      tb.appendChild(Shell.h('tr', { class: ctx.field(e, 'REVIEW') && ctx.field(e, 'REVIEW').color === 'red' ? 'is-rejected' : null },
        Shell.h('th', { scope: 'row', text: ctx.t(label) }),
        Shell.h('td', { class: 'arco-num', text: u }), Shell.h('td', { class: 'arco-num', text: m }), Shell.h('td', { class: 'arco-num', text: p }),
        Shell.h('td', null, esito(e))));
    };
    row('Posti pallet', ctx.n(R('VPOSU')), ctx.n(R('VPOSM')), ctx.n(R('VPOSP')), 'VPOSE');
    row('Peso kg', ctx.n(R('VKGU')), ctx.n(R('VKGM')), ctx.n(R('VKGP')), 'VKGE');
    row('Volume m3', ctx.n(R('VM3U')), ctx.n(R('VM3M')), ctx.n(R('VM3P')), 'VM3E');
    row('Punti ADR (1.1.3.6)', ctx.n(R('VPTS')), ctx.n(R('VPTSM')), ctx.n(R('VPTSP')), 'VPTSE');
    row('Veicolo ADR richiesto', ctx.t(R('VADRR')), ctx.t(R('VTADR2')), '', 'VADRE');
    row('Carico in comune', ctx.t(R('VMIX')), '', '', 'VMIXE');
    tbl.appendChild(tb);
    checks.body.appendChild(el('div', 'arco-table-wrap')).appendChild(tbl);
    var lbl = labelsRow(ctx, R('VLBL'));
    if (lbl) checks.body.appendChild(lbl);
    var tot = el('div', 'trk-facts');
    tot.appendChild(kv(ctx.t('Spedizioni'), ctx.n(R('VNSHP'))));
    tot.appendChild(kv(ctx.t('Pallet'), ctx.n(R('VPLTS'))));
    tot.appendChild(kv(ctx.t('Alimentare (HACCP)'), ctx.t(R('VHACC'))));
    checks.body.appendChild(tot);
    grid.appendChild(checks);
    root.appendChild(grid);

    // colours of the floor plan: the program's own draft, when its totals agree with the screen
    if (!bg) {
      ctx.async(Promise.all([ctx.data('draft', {}, { fresh: true }), R('VTRL') ? ctx.data('trailer', { plate: R('VTRL') }) : Promise.resolve({ trailer: null })]), function (r) {
        var dr = r[0], trl = r[1].trailer;
        var els = draftEls(dr);
        var t = M.totals(els, { adrm: dr.adrm, pairs: dr.pairs, adrMax: M.num(R('VPTSM')) || 1000 });
        var ok = !!els.length && M.verifyReview(t, { VNSHP: R('VNSHP'), VPOSU: R('VPOSU'), VKGU: R('VKGU'), VM3U: R('VM3U'), VPTS: R('VPTS'), VPLTS: R('VPLTS'), VLBL: R('VLBL') }).ok;
        var cs = cells;
        if (ok) {
          var mc = M.floor(M.num(R('VPOSM')), t.nonstack, t.stack, els);
          var agree = cells.every(function (c) { var m = mc.find(function (x) { return x.p === c.p; }); return m && m.state === c.state; });
          if (agree) cs = cells.map(function (c) { var m = mc.find(function (x) { return x.p === c.p; }); return Object.assign({}, c, { kind: m.kind || c.kind, kinds: m.kinds, ships: m.ships }); });
          else ok = false;
        }
        root.setAttribute('data-composition', ok ? 'verified' : 'counts');
        drawFloor(cs, trl, ok ? null : ctx.u('Piano di carico del programma'), true);
      });
    }
    return root;
  }

  // ------------------------------------------------------------ SHPDSP
  function viewShpdsp(ctx) {
    var X = function (n) { return txt(ctx, n, 'SHPDSP'); };
    var root = el('div', 'trk-grid trk-grid--detail');
    var main = card(ctx.t('Spedizione') + ' ' + X('XSHIP'), { icon: 'pallet', sub: ctx.t(X('XSTATD')) + ' (' + X('XSTAT') + ')', cls: 'trk-detail-card' });
    var sec = function (title, items) {
      var s = Shell.h('section', { class: 'trk-detail__sec' }, Shell.h('h3', { class: 'trk-detail__title', text: title }));
      var g = el('div', 'trk-facts trk-facts--grid');
      items.forEach(function (i) { if (i) g.appendChild(i); });
      s.appendChild(g);
      return s;
    };
    main.body.appendChild(sec(ctx.u('Dettaglio'), [
      kv(ctx.t('Mittente', 'detail'), X('XSNDR')), kv(ctx.t('Destinatario'), X('XCNEE')), kv(ctx.t('Città destinatario'), X('XCCITY')), kv(ctx.t('Merce'), X('XDESC')),
    ]));
    main.body.appendChild(sec(ctx.u('Percorso'), [
      kv(ctx.t('Origine'), X('XORIG') + ' ' + X('XORIGN'), { code: false }), kv(ctx.t('Filiale di destino'), X('XDEST') + ' ' + X('XDESTN')),
      kv(ctx.t('Hub di instradamento'), X('XHUB') + ' ' + X('XHUBN')), kv(ctx.t('Servizio'), Shell.h('span', null, X('XSVC') ? badgeSvc(ctx, X('XSVC')) : null, ' ', ctx.t(X('XSVCD')))),
    ]));
    main.body.appendChild(sec(ctx.u('Carico'), [
      kv(ctx.t('Colli'), ctx.n(X('XCOLLI'))), kv(ctx.t('Peso kg'), ctx.n(X('XKG'))), kv(ctx.t('Pallet'), ctx.n(X('XPLT'))), kv(ctx.t('Volume m3'), ctx.n(X('XM3'))),
      kv(ctx.t('Pallet sovrapponibili'), ctx.n(X('XSTK'))),
      kv(ctx.t('Alimentare (HACCP)'), X('XHACC') === 'Sì' ? Shell.h('span', { class: 'arco-badge arco-badge--haccp' }, Shell.icon('food', 'arco-icon--sm'), ctx.t('Sì')) : ctx.t(X('XHACC'))),
      kv(ctx.t('Vino (Linea Verde)'), X('XWINE') === 'Sì' ? Shell.h('span', { class: 'arco-badge arco-badge--wine' }, Shell.icon('wine', 'arco-icon--sm'), ctx.t('Sì')) : ctx.t(X('XWINE'))),
    ]));
    main.body.appendChild(sec(ctx.u('Merce pericolosa'), [
      kv(ctx.t('Classe ADR'), X('XCL') ? Shell.h('span', { class: 'trk-adr' }, adrPlate(X('XCL'), X('XUN')), ' ', ctx.t(X('XCLD'))) : '—'),
      kv(ctx.t('Numero ONU'), X('XUN') || '—'), kv(ctx.t('Categoria trasporto'), X('XTCAT') || '—'),
      kv(ctx.t('Quantità ADR'), ctx.n(X('XADRQ'))), kv(ctx.t('Punti ADR'), ctx.n(X('XPTS'))),
    ]));
    main.body.appendChild(sec(ctx.u('Date'), [
      kv(ctx.t('Data pronta'), X('XRDY')), kv(ctx.t('Consegna promessa'), X('XPROM')), kv(ctx.t('Viaggio'), ctx.n(X('XTRIP'))),
    ]));
    var load = X('XLOAD');
    var status = Shell.h('div', { class: 'trk-detail__status' },
      Shell.h('span', { class: 'arco-badge ' + (load === 'Sì' ? 'arco-badge--ok' : 'arco-badge--danger') + ' arco-badge--solid' }, ctx.t('Caricabile') + ': ' + ctx.t(load)),
      X('XRSN') ? Shell.h('span', { class: 'arco-badge arco-badge--danger' }, Shell.icon('warning', 'arco-icon--sm'), ctx.t(X('XRSN'))) : null,
      Shell.h('span', { class: 'arco-badge ' + (X('XINDR') === 'Sì' ? 'arco-badge--info arco-badge--solid' : 'arco-badge--standard') }, ctx.t('Nel carico') + ': ' + ctx.t(X('XINDR'))));
    main.body.insertBefore(status, main.body.firstChild);
    main.body.appendChild(Shell.h('p', { class: 'arco-hint', text: ctx.t('Premere Invio per continuare.') }));
    root.appendChild(main);
    root.appendChild(mapCard(ctx, function () {
      return { orig: X('XORIG'), dest: X('XDEST'), zoom: true };
    }, { title: ctx.u('Percorso'), sub: X('XORIG') + ' → ' + X('XDEST') + ' (' + X('XHUB') + ')', cls: 'trk-map-card--compact' }));
    return root;
  }

  // ------------------------------------------------------------ windows (shared prompt renderer)
  function yesBadge(kind, icon) {
    return function (f, r, ctx) {
      var t = f ? f.text : '';
      return t === 'Sì' ? Shell.h('span', { class: 'arco-badge arco-badge--' + kind }, Shell.icon(icon, 'arco-icon--sm'), ctx.t('Sì')) : ctx.t(t);
    };
  }
  function days(f, r, ctx) {
    var t = f ? f.text : '';
    var letters = ctx.t('LMMGVSD');
    // the screen shows the day's letter when the line runs that day, '.' when not (LMMGV..)
    return Shell.h('span', { class: 'trk-days', title: t, 'aria-label': t }, t.split('').map(function (ch, i) { return Shell.h('span', { class: 'trk-day' + (ch !== '.' && ch !== ' ' ? ' is-on' : ''), text: letters[i] || ch }); }));
  }

  var WIN = {
    SITECTL: { icon: 'pin', title: 'Filiali di origine', opt: 'WSOPT',
      cols: [{ name: 'WSSITE', label: 'Fil', kind: 'code' }, { name: 'WSNAME', label: 'Nome' }] },
    LINECTL: { icon: 'route', wide: true, title: function (ctx, f) { return prefixed(ctx, f.WLTITL, 'Linee della filiale'); }, opt: 'WLOPT',
      cols: [{ name: 'WLLINE', label: 'Linea', kind: 'code' }, { name: 'WLHUB', label: 'Hub', kind: 'code' }, { name: 'WLHUBN', label: 'Nome hub' },
        { name: 'WLCUT', label: 'Cut-off', kind: 'code' }, { name: 'WLSTD', label: 'Partenza', kind: 'code' }, { name: 'WLDAYS', label: 'LMMGVSD', render: days }, { name: 'WLRDY', label: 'Pronte', kind: 'num' }] },
    TRLCTL: { icon: 'trailer', wide: true, title: function (ctx, f) { return prefixed(ctx, f.WTTITL, 'Semirimorchi liberi:'); }, opt: 'WTOPT',
      cols: [{ name: 'WTPLATE', label: 'Targa', kind: 'code' }, { name: 'WTTYPE', label: 'Tp', kind: 'code' }, { name: 'WTPLTS', label: 'Pos', kind: 'num' },
        { name: 'WTKG', label: 'Kg', kind: 'num' }, { name: 'WTM3', label: 'm3', kind: 'num' }, { name: 'WTADR', label: 'ADR', render: yesBadge('adr', 'adr-plate') }, { name: 'WTHACC', label: 'HACCP', render: yesBadge('haccp', 'food') }] },
    PAIRCTL: { icon: 'ban', title: 'Coppie vietate nel carico', body: function (ctx, fmt, rows) { return pairsList(ctx, rows); } },
  };

  function windowDialog(ctx) {
    var spec = WIN[ctx.view.window.rec];
    return spec ? C.prompt(ctx, spec) : null;
  }

  /** A title the RPG builds as constant + data ('Linee della filiale MI1 Carpiano'): translate the constant only. */
  function prefixed(ctx, fld, constant) {
    var text = fld ? String(fld.text).trim() : '';
    if (!text) return ctx.t(constant);
    return text.indexOf(constant) === 0 ? ctx.t(constant) + text.slice(constant.length) : text;
  }

  function labelChip(l) {
    return l === 'HACC' ? Shell.h('span', { class: 'arco-badge arco-badge--haccp' }, Shell.icon('food', 'arco-icon--sm'), 'HACCP')
      : Shell.h('span', { class: 'arco-badge arco-badge--adr', title: 'ADR ' + l }, Shell.icon('adr', 'arco-icon--sm'), 'ADR ' + l);
  }

  function pairsList(ctx, rows) {
    if (!rows.length) return Shell.h('p', { class: 'trk-empty', text: ctx.u('Nessuna coppia vietata') });
    var list = Shell.h('ul', { class: 'trk-pairs' });
    rows.forEach(function (r) {
      var a = r.fields.WPL1 ? r.fields.WPL1.text : '';
      var b = r.fields.WPL2 ? r.fields.WPL2.text : '';
      var rule = r.fields.WPRUL ? r.fields.WPRUL.text : '';
      var li = Shell.h('li', { class: 'trk-pair' },
        labelChip(a),
        Shell.h('span', { class: 'trk-pair__ban' }, Shell.icon('ban')),
        labelChip(b),
        Shell.h('span', { class: 'trk-pair__rule', text: ctx.t(rule) }));
      if (r.fields.WPL1 && r.fields.WPL1.post) ctx.pos(li, { post: r.fields.WPL1.post, len: 30 });
      list.appendChild(li);
    });
    return list;
  }

  // ------------------------------------------------------------ dispatcher
  function render(ctx) {
    var v = ctx.view;
    if (v.state !== 'screen') return null;
    if (D.session !== ctx.session) { D.session = ctx.session; resetDraft(null); }
    var name = screenName(v);
    var win = v.window && WIN[v.window.rec] ? v.window.rec : null;
    if (!name) return null;
    if (v.window && !win) return null;
    var bg = !!win;
    var base;
    if (name === 'SELHDR') { if (!bg) resetDraft(null); base = viewSelhdr(ctx); }
    else if (name === 'POOL') base = viewPool(ctx, bg);
    else if (name === 'REVIEW') base = viewReview(ctx, bg);
    else if (name === 'SHPDSP') base = viewShpdsp(ctx);
    if (!base) return null;
    base.setAttribute('data-screen', name);
    var out = Shell.h('div', { class: 'trk-layer' + (bg ? ' has-dialog' : '') }, base);
    if (bg) {
      base.setAttribute('inert', '');
      base.setAttribute('aria-hidden', 'true');
      out.appendChild(windowDialog(ctx));
    }
    return out;
  }

  function title(ctx) {
    var v = ctx.view;
    var name = screenName(v);
    var clocks = { SELHDR: ['SCLOCK', 'SELHDR'], POOL: ['PCLOCK', 'POOLCTL'], REVIEW: ['VCLOCK', 'REVIEW'], SHPDSP: ['XCLOCK', 'SHPDSP'] };
    var c = clocks[name];
    var t = { SELHDR: 'Costruzione carico di linea', POOL: 'Costruzione carico di linea', REVIEW: 'Riepilogo carico', SHPDSP: 'Visualizza spedizione' }[name] || 'Costruzione carico di linea';
    var sub = name === 'POOL' ? txt(ctx, 'PLINE', 'POOLCTL') : name === 'REVIEW' ? txt(ctx, 'VLINE', 'REVIEW') : name === 'SHPDSP' ? txt(ctx, 'XSHIP', 'SHPDSP') : '';
    return { title: ctx.t(t), sub: sub ? ' · ' + sub : '', clock: c ? txt(ctx, c[0], c[1]) : null };
  }

  function primaryKey(ctx) {
    var v = ctx.view;
    if (v.window) return 'Enter';
    var name = screenName(v);
    if (name === 'REVIEW') {
      var out = (ctx.format('REVIEW').constants || []).find(function (k) { return k.row === 22; });
      return out && out.color !== 'red' ? 'F10' : 'F12';
    }
    return 'Enter';
  }

  var ready = (window.TLLoadModel ? Promise.resolve() : Shell.loadScript('views/tlloadr-model.js')).then(function () { M = window.TLLoadModel; });

  Shell.register('TLLOADR', { ready: ready, render: render, title: title, primaryKey: primaryKey, _draft: D });
}());
