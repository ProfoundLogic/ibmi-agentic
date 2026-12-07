/*
 * Arco components: the reusable screen parts of the branded UI.
 *
 * A program's views (views/<program>.js) describe their screens with these
 * and supply only labels and field/column mappings; a screen no view
 * handles is drawn by screen() straight from the capture.
 *
 *   card(title, opts)                  branded card with an icon and a sub-title
 *   kv(label, value, opts)             label over a value
 *   form(ctx, spec)                    record with input fields (F4 next to a field)
 *   subfile(ctx, spec)                 subfile with an option column, paging, "More..."
 *   prompt(ctx, spec)                  the 5250 window on top (F4 list) as a dialog
 *   screen(ctx)                        any screen, from the capture (24x80 grid)
 *   screenTitle(view)                  the screen's title line, for the header
 *   keyLabels(view)                    "F3=Fine  F5=Aggiorna" texts of the screen
 *
 * Every input is made by the shell (ctx.input), so what is posted stays the
 * shell's business: field values with the 5250 modified-data tag, the
 * cursor and the AID.  Components only draw.
 */
(function () {
  'use strict';

  function Sh() { return window.ArcoShell; }
  function h() { var s = Sh(); return s.h.apply(s, arguments); }
  function icon(name, cls) { return Sh().icon(name, cls); }
  function div(cls, text) { return h('div', { class: cls || null, text: text === undefined ? null : text }); }

  // ------------------------------------------------------------------ cards
  /** opts: { icon, sky, sub, cls, flat, actions } -> section with .body */
  function card(title, opts) {
    opts = opts || {};
    var body = div('trk-card__body');
    var c = h('section', { class: 'arco-card trk-card' + (opts.cls ? ' ' + opts.cls : '') + (opts.flat ? ' arco-card--flat' : '') },
      title ? h('header', { class: 'arco-card__head' },
        opts.icon ? h('span', { class: 'arco-chip-icon' + (opts.sky ? ' arco-chip-icon--sky' : '') }, icon(opts.icon)) : null,
        h('h2', { class: 'arco-card__title', text: title }),
        h('span', { class: 'arco-card__sub', text: opts.sub || '' }),
        opts.actions ? h('div', { class: 'arco-card__actions' }, opts.actions) : null) : null,
      body);
    c.body = body;
    return c;
  }

  /** opts: { cls, code, red } */
  function kv(label, value, opts) {
    opts = opts || {};
    return h('div', { class: 'trk-kv' + (opts.cls ? ' ' + opts.cls : '') },
      h('span', { class: 'arco-label trk-kv__k', text: label }),
      h('span', { class: 'trk-kv__v' + (opts.code ? ' arco-code' : '') + (opts.red ? ' is-red' : '') }, value));
  }

  function text(ctx, name, rec) { var f = ctx.field(name, rec); return f ? f.text : ''; }

  /** The input of a field, or its text when it is not an input now. */
  function fieldOrText(ctx, spec, opts) {
    var i = ctx.input(spec, opts);
    if (i) return i;
    return h('span', { class: 'trk-ro arco-code', text: text(ctx, spec.name, spec.rec) });
  }

  // ------------------------------------------------------------------ form
  /**
   * A record with input fields, one row per field:
   *   spec: { rec, title, icon, sub, cls,
   *           rows: [{ label, name, after: [output field name | node], hint, prompt: false }],
   *           facts: [{ label, name }] }
   * A row's F4 button (when the record accepts F4 and the field is an
   * input) puts the cursor in that field first, as a 5250 operator would.
   * Labels are screen texts: they go through ctx.t.
   */
  function form(ctx, spec) {
    var c = card(spec.title, { icon: spec.icon, sub: spec.sub, cls: 'trk-form-card' + (spec.cls ? ' ' + spec.cls : '') });
    var rows = div('trk-form');
    (spec.rows || []).forEach(function (r) {
      var f = ctx.field(r.name, spec.rec);
      var fs = { name: r.name, rec: spec.rec };
      var promptBtn = r.prompt !== false && ctx.hasKey('F4') && ctx.input(fs)
        ? ctx.keyButton('F4', { cls: 'arco-btn--ghost arco-btn--sm trk-f4', focus: fs, text: ctx.t(spec.promptText || 'Richiesta'), title: ctx.u('Richiesta (F4)') })
        : null;
      var after = (r.after || []).map(function (a) {
        if (typeof a !== 'string') return a;
        var t = text(ctx, a, spec.rec);
        return t ? h('span', { class: 'trk-form__out', text: ctx.t(t) }) : null;
      });
      var row = h('div', { class: 'arco-field trk-form__row' + (f && f.ri ? ' is-invalid' : '') },
        h('label', { class: 'arco-label', text: ctx.t(r.label) }),
        h('div', { class: 'trk-form__ctl' }, fieldOrText(ctx, fs, { label: ctx.t(r.label) }), promptBtn, after));
      if (r.hint) row.appendChild(h('span', { class: 'arco-hint', text: ctx.t(r.hint) }));
      rows.appendChild(row);
    });
    if (spec.facts && spec.facts.length) {
      var facts = div('trk-form__facts');
      spec.facts.forEach(function (x) { facts.appendChild(kv(ctx.t(x.label), text(ctx, x.name, spec.rec) || '—', { code: true })); });
      rows.appendChild(facts);
    }
    c.body.appendChild(rows);
    return c;
  }

  // ------------------------------------------------------------------ tables
  /** A cell's content by kind: num (re-punctuated), code / raw (as is), text (translated). */
  function cell(ctx, kind, f) {
    var t = f ? f.text : '';
    if (kind === 'num') return ctx.n(t);
    if (kind === 'code' || kind === 'raw') return t;
    return ctx.t(t);
  }

  /**
   * The rows of a subfile as a table.
   *   spec.cols: [{ name, label, kind: 'num'|'code'|'text'|'raw', cls, render(f, row, ctx) }]
   *   spec.opt:  option input field name (first column), spec.optLabel(row) its label
   *   spec.row(tr, row): extra classes and attributes of a row
   *   spec.cls: table class
   * Each cell is a screen position (a click puts the cursor there); a click
   * on a row that has an option input focuses that input.
   */
  function rowsTable(ctx, fmt, spec) {
    var rows = fmt && fmt.subfile ? fmt.subfile.rows : [];
    var table = h('table', { class: 'arco-table arco-table--dense ' + (spec.cls || 'trk-sfl-table') });
    var head = [];
    if (spec.opt) head.push(h('th', { scope: 'col', text: ctx.t(spec.optHead || 'Op') }));
    spec.cols.forEach(function (c) { head.push(h('th', { class: c.kind === 'num' ? 'arco-num' : null, scope: 'col', text: ctx.t(c.label) })); });
    table.appendChild(h('thead', null, h('tr', null, head)));
    var tb = h('tbody');
    rows.forEach(function (r) {
      var tr = h('tr');
      if (spec.opt) {
        var key = spec.cols[0] ? r.fields[spec.cols[0].name] : null;
        var label = spec.optLabel ? spec.optLabel(r) : ctx.t(spec.optHead || 'Op') + ' ' + (key ? key.text : r.rrn);
        var inp = ctx.input({ name: spec.opt, sfl: fmt.subfile.name, rrn: r.rrn }, { label: label, cls: 'trk-opt' });
        var of = r.fields[spec.opt];
        tr.appendChild(h('td', { class: 'arco-opt' }, inp || h('span', { class: 'trk-ro', text: of ? of.text : '' })));
        if (inp) tr.setAttribute('data-row-input', inp.getAttribute('data-idx'));
      }
      spec.cols.forEach(function (c) {
        var f = r.fields[c.name];
        var content = c.render ? c.render(f, r, ctx) : cell(ctx, c.kind, f);
        var td = h('td', { class: [c.kind === 'num' ? 'arco-num' : c.kind === 'code' ? 'arco-code' : '', c.cls || '', f && f.color === 'red' ? 'is-red' : ''].join(' ').trim() || null }, content);
        if (f && f.post) ctx.pos(td, { post: f.post, len: f.len });
        tr.appendChild(td);
      });
      if (spec.row) spec.row(tr, r);
      tb.appendChild(tr);
    });
    table.appendChild(tb);
    return h('div', { class: 'arco-table-wrap trk-table-wrap' }, table);
  }

  function pager(ctx) {
    var pg = div('trk-pager');
    if (ctx.hasKey('PageUp')) pg.appendChild(ctx.keyButton('PageUp', { cls: 'arco-btn--ghost arco-btn--sm' }));
    if (ctx.hasKey('PageDown')) pg.appendChild(ctx.keyButton('PageDown', { cls: 'arco-btn--ghost arco-btn--sm' }));
    return pg;
  }

  function pageOf(ctx, fmt) {
    var sf = fmt && fmt.subfile;
    if (!sf || !sf.page || sf.total <= sf.page) return '';
    return ctx.u('Pagina') + ' ' + (Math.floor(((sf.top || 1) - 1) / sf.page) + 1) + ' ' + ctx.u('di') + ' ' + Math.ceil(sf.total / sf.page);
  }

  /**
   * A subfile on the main screen, in a card:
   *   spec: { rec (control record), title, icon, sub, cls, tableCls,
   *           options: [[code, label]], opt, optHead, optLabel(row),
   *           cols, row(tr, row), empty: node (no rows), more: { name, rec } (the "More..." field),
   *           pager: true, background: true when a window is on top }
   */
  function subfile(ctx, spec) {
    var fmt = ctx.format(spec.rec);
    var c = card(spec.title, { icon: spec.icon, sub: spec.sub, cls: spec.cls });
    if (spec.options && spec.options.length) {
      var opts = div('arco-legend-opts trk-opts');
      spec.options.forEach(function (o) { opts.appendChild(h('span', null, h('b', { text: o[0] }), '=' + ctx.t(o[1]))); });
      c.body.appendChild(opts);
    }
    var rows = fmt && fmt.subfile ? fmt.subfile.rows : [];
    if (!rows.length && spec.empty) { c.body.appendChild(spec.empty); return c; }
    c.body.appendChild(rowsTable(ctx, fmt, { cols: spec.cols, opt: spec.opt, optHead: spec.optHead, optLabel: spec.optLabel, row: spec.row, cls: spec.tableCls }));
    var foot = div('trk-table-foot');
    var more = spec.more ? text(ctx, spec.more.name, spec.more.rec) : '';
    foot.appendChild(h('span', { class: 'trk-more', text: more ? ctx.t(more, 'more') : pageOf(ctx, fmt) }));
    if (spec.pager !== false && !spec.background) foot.appendChild(pager(ctx));
    c.body.appendChild(foot);
    return c;
  }

  /**
   * The window on top of the screen (an F4 list, a confirmation), as a dialog:
   *   spec: { icon, wide, title: text | function (ctx, controlFields),
   *           cols, opt, optHead, optLabel, row, tableCls,
   *           body: function (ctx, fmt, rows) -> node   (instead of the table) }
   * The help line (the window's row 2 constant: "1=Scegli  F12=Annulla") is
   * the sub-title; the page number, PageUp/PageDown, F12 and Enter close it.
   */
  function prompt(ctx, spec) {
    var v = ctx.view;
    var fmt = v.window ? ctx.format(v.window.rec) : null;
    if (!fmt) return null;
    var help = (fmt.constants || []).find(function (k) { return k.row === 2; });
    var title = typeof spec.title === 'function' ? spec.title(ctx, fmt.fields) : ctx.t(spec.title || '');
    var d = ctx.dialog(ctx, title, { icon: spec.icon, wide: spec.wide, sub: help ? ctx.t(help.text) : null });
    d.box.setAttribute('data-window', v.window.rec);
    var rows = fmt.subfile ? fmt.subfile.rows : [];
    if (spec.body) d.body.appendChild(spec.body(ctx, fmt, rows));
    else d.body.appendChild(rowsTable(ctx, fmt, { cols: spec.cols, opt: spec.opt, optHead: spec.optHead, optLabel: spec.optLabel, row: spec.row, cls: spec.tableCls || 'trk-win-table' }));
    var foot = div('trk-dialog__foot');
    var page = pageOf(ctx, fmt);
    if (page) foot.appendChild(h('span', { class: 'trk-more', text: page }));
    var keys = div('trk-dialog__keys');
    ['PageUp', 'PageDown'].forEach(function (k) { if (ctx.hasKey(k)) keys.appendChild(ctx.keyButton(k, { cls: 'arco-btn--ghost arco-btn--sm' })); });
    if (ctx.hasKey('F12')) keys.appendChild(ctx.keyButton('F12', { cls: 'arco-btn--quiet arco-btn--sm' }));
    keys.appendChild(ctx.keyButton('Enter', { cls: 'arco-btn--secondary arco-btn--sm', text: ctx.t('Invio') }));
    foot.appendChild(keys);
    d.body.appendChild(foot);
    return d.el;
  }

  // ------------------------------------------------------------------ generic screen
  /**
   * 5250 attribute byte -> { color, ri, ul, nd }.  Colours of a colour
   * display: 20-27 green (22/23/26 white), 28-2F red, 30-37 turquoise (32/33/36
   * yellow), 38-3F pink (3A/3B/3E blue); xF/x7 non-display.
   */
  function decodeAttr(a) {
    var n = typeof a === 'number' ? a : parseInt(String(a || '20'), 16);
    if (isNaN(n)) n = 0x20;
    var low = n & 7;
    if (low === 7) return { color: 'green', ri: false, ul: false, nd: true };
    var g = n & 0x38;
    var two = (low & 2) !== 0;
    var color = g === 0x28 ? 'red' : g === 0x30 ? (two ? 'yellow' : 'turquoise') : g === 0x38 ? (two ? 'blue' : 'pink') : (two ? 'white' : 'green');
    return { color: color, ri: (low & 1) === 1, ul: (low & 4) === 4, nd: false };
  }

  /** The title of a screen: the longest white text on its first line. */
  function screenTitle(view) {
    var cap = view && view.capture;
    if (!cap || !cap.layers || !cap.layers.length) return '';
    var best = '';
    cap.layers[0].fields.forEach(function (f) {
      if (f.type !== 'O' || f.row !== 1 || f.noRender) return;
      var t = String(f.data || '').trim();
      if (decodeAttr(f.attr).color === 'white' && t.length > best.length && !/^\d/.test(t)) best = t;
    });
    return best;
  }

  /** Function-key texts the screen shows: "F3=Fine  F7=Giorno prec." -> { F3: 'Fine', F7: 'Giorno prec.' } */
  function keyLabels(view) {
    var out = {};
    var cap = view && view.capture;
    if (!cap || !cap.layers) return out;
    var lines = [];
    cap.layers.forEach(function (L) { L.fields.forEach(function (f) { if (f.type === 'O' && !f.noRender) lines.push(String(f.data || '')); }); });
    lines.forEach(function (line) {
      var re = /\b(F\d{1,2})=(.+?)(?=\s{2,}|\s+F\d{1,2}=|$)/g;
      var m;
      while ((m = re.exec(line))) { var k = m[1]; if (!out[k]) out[k] = m[2].trim(); }
    });
    return out;
  }

  /**
   * A screen text in the generic renderer: through the program's catalogue
   * when it has one, else exactly as the program shows it (a glossary term
   * alone would translate single cells and leave a screen half Italian).
   */
  function screenWords(ctx, t) { return ctx.catalogue ? ctx.t(t) : t; }

  function gridOf(ctx, L, li, isTop, skipTitleRow) {
    var W = L.width || 80;
    var H = L.height || 24;
    var oR = li ? L.row : 0;
    var oC = li ? L.col : 0;
    var grid = h('div', { class: 'trk-g' + (isTop ? '' : ' is-under'), style: { '--w': String(W + (li ? 2 : 0)), '--h': String(H + (li ? 1 : 0)) }, role: 'presentation' });
    L.fields.forEach(function (f) {
      if (f.noRender) return;
      if (skipTitleRow && f.row === 1 && f.type === 'O') return;
      var a = decodeAttr(f.attr);
      var r = f.row;
      var c = Math.max(1, f.col);
      var size = Math.max(1, Math.min(f.size || String(f.data || '').length || 1, (li ? W + 2 : 80) - c + 1));
      var place = { 'grid-row': String(r), 'grid-column': c + ' / span ' + size };
      if (f.type === 'I' && isTop) {
        var e = ctx.input(f.idx, { cls: 'trk-g__input', code: true, label: '' });
        if (e) { Object.keys(place).forEach(function (k) { e.style.setProperty(k, place[k]); }); grid.appendChild(e); return; }
      }
      if (a.nd) return;
      var t = String(f.data || '');
      if (!t.trim() && !a.ri && !a.ul && f.type !== 'I') return;
      var span = h('span', {
        class: 'trk-g__f is-' + a.color + (a.ri ? ' is-ri' : '') + (a.ul || f.type === 'I' ? ' is-ul' : ''),
        style: place, text: screenWords(ctx, t.replace(/\s+$/, '')),
        'data-r': oR + r, 'data-c': oC + c, 'data-len': size,
      });
      grid.appendChild(span);
    });
    return grid;
  }

  /**
   * Any screen, drawn from the capture: each layer as a grid of its fields
   * at their 5250 positions (texts translated where the catalogue knows
   * them), the main screen in a card, a window as a dialog over it.
   */
  function screen(ctx) {
    var v = ctx.view;
    var cap = v.capture;
    if (!cap || !cap.layers) return null;
    var top = cap.layers.length - 1;
    var main = card(null, { cls: 'trk-g-card' });
    main.body.appendChild(gridOf(ctx, cap.layers[0], 0, top === 0, false));
    var out = h('div', { class: 'trk-layer' + (top > 0 ? ' has-dialog' : ''), 'data-screen': 'generic', 'data-pending': v.pending || '' }, main);
    if (top > 0) {
      main.setAttribute('inert', '');
      main.setAttribute('aria-hidden', 'true');
      var L = cap.layers[top];
      var tf = L.fields.find(function (f) { return f.type === 'O' && f.row === 1 && !f.noRender && String(f.data || '').trim(); });
      var d = ctx.dialog(ctx, tf ? screenWords(ctx, String(tf.data).trim()) : '', { wide: (L.width || 0) > 44 });
      d.box.setAttribute('data-window', v.window ? v.window.rec : 'window');
      d.box.classList.add('trk-dialog--generic');
      d.body.appendChild(gridOf(ctx, L, top, true, !!tf));
      out.appendChild(d.el);
    }
    return out;
  }

  window.ArcoComponents = {
    card: card, kv: kv, fieldOrText: fieldOrText, form: form, cell: cell,
    rowsTable: rowsTable, subfile: subfile, prompt: prompt, pager: pager,
    screen: screen, screenTitle: screenTitle, keyLabels: keyLabels, decodeAttr: decodeAttr,
  };
}());
