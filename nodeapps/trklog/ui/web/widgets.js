/*
 * Arco widgets for the branded UI: Italy map, trailer floor plan, gauges,
 * count-up numbers and the cut-off countdown.  Presentation only: every
 * number a widget shows is handed to it by a view, which takes it from the
 * screen.
 *
 * Motion follows the brand kit: every duration is a --arco-dur-* token read
 * from the wrapper, so prefers-reduced-motion or data-motion="reduce" (both
 * turn the tokens to 0 ms) stops scripted animation too.
 */
(function () {
  'use strict';
  var NS = 'http://www.w3.org/2000/svg';

  function dur(app, name) {
    var v = getComputedStyle(app || document.documentElement).getPropertyValue('--arco-dur-' + name).trim();
    var n = parseFloat(v);
    if (isNaN(n)) return 0;
    return /ms$/.test(v) ? n : n * 1000;
  }
  function motion(app) { return dur(app, 'base') > 0; }

  function svg(tag, attrs, parent) {
    var e = document.createElementNS(NS, tag);
    Object.keys(attrs || {}).forEach(function (k) { if (attrs[k] !== null && attrs[k] !== undefined) e.setAttribute(k, attrs[k]); });
    if (parent) parent.appendChild(e);
    return e;
  }
  function div(cls, text) {
    var e = document.createElement('div');
    if (cls) e.className = cls;
    if (text !== undefined && text !== null) e.textContent = text;
    return e;
  }

  // ------------------------------------------------------------------ count-up
  /**
   * The value between `from` and `to` at progress k (0..1), at `dec`
   * decimals (the screen field's precision), never outside [from, to].
   */
  function tween(from, to, k, dec) {
    var f = Math.pow(10, dec || 0);
    var kk = Math.max(0, Math.min(1, Number(k) || 0));
    var v = Math.round((from + (to - from) * kk) * f) / f;
    var lo = Math.min(from, to);
    var hi = Math.max(from, to);
    return Math.min(hi, Math.max(lo, v));
  }

  /**
   * A number as the screen writes it: fixed decimals, thousands always
   * grouped (EDTCDE style).  Italian 19.878 / 70,49; English 19,878 / 70.49.
   */
  function numText(n, dec, lang) {
    var neg = n < 0;
    var parts = Math.abs(n).toFixed(dec || 0).split('.');
    var g = lang === 'en' ? ',' : '.';
    var d = lang === 'en' ? '.' : ',';
    var int = parts[0].replace(/\B(?=(\d{3})+(?!\d))/g, g);
    return (neg ? '-' : '') + int + (parts[1] ? d + parts[1] : '');
  }

  /** Decimals of a screen number text ('70,49' -> 2, '19.878' -> 0, '70.49' in English -> 2). */
  function decimalsOf(text, lang) {
    var t = String(text || '').trim();
    var m = (lang === 'en' ? /\.(\d+)$/ : /,(\d+)$/).exec(t);
    return m ? m[1].length : 0;
  }

  /**
   * Count `el` from the number `from` to the number `to` when motion is on.
   * The frames between show tween() values written the screen's way
   * (numText); the last frame is exactly `text`, the screen's own string.
   * opts: { dec, lang }
   */
  function countTo(app, el, from, to, text, opts) {
    el.textContent = text;
    var ms = dur(app, 'slow') * 2;
    if (!ms || from === null || to === null || isNaN(from) || isNaN(to) || from === to) return;
    var dec = opts && opts.dec || 0;
    var lang = opts && opts.lang;
    var t0 = null;
    var step = function (t) {
      if (!el.isConnected) return;
      if (t0 === null) t0 = t;
      var k = Math.min(1, (t - t0) / ms);
      if (k >= 1) { el.textContent = text; return; }
      el.textContent = numText(tween(from, to, 1 - Math.pow(1 - k, 3), dec), dec, lang);
      requestAnimationFrame(step);
    };
    el.textContent = numText(from, dec, lang);
    requestAnimationFrame(step);
  }

  // ------------------------------------------------------------------ gauges
  /**
   * Ring gauge: { label, value (text as on screen), limit (text), unit, pct
   * (0..9999 as the review computes it), tone: ''|'warning'|'danger'|'adr',
   * note (word shown with a warning/danger), icon }
   */
  function gauge(o) {
    var box = div('trk-gauge' + (o.tone ? ' trk-gauge--' + o.tone : ''));
    box.setAttribute('role', 'meter');
    box.setAttribute('aria-label', o.label);
    box.setAttribute('aria-valuemin', '0');
    box.setAttribute('aria-valuemax', '100');
    box.setAttribute('aria-valuenow', String(Math.min(100, o.pct || 0)));
    box.setAttribute('aria-valuetext', o.value + ' / ' + o.limit + (o.unit ? ' ' + o.unit : ''));
    var ring = div('arco-gauge arco-gauge--sm' + (o.tone ? ' arco-gauge--' + o.tone : ''));
    ring.style.setProperty('--arco-value', String(Math.max(0, Math.min(100, o.pct || 0))));
    var val = div('arco-gauge__value');
    var pctEl = document.createElement('span');
    pctEl.className = 'trk-gauge__pct';
    pctEl.textContent = (o.pctText !== undefined ? o.pctText : String(o.pct)) + '%';
    val.appendChild(pctEl);
    ring.appendChild(val);
    box.appendChild(ring);
    var cap = div('trk-gauge__cap');
    var lab = div('trk-gauge__label', o.label);
    cap.appendChild(lab);
    var nums = div('trk-gauge__nums arco-tnum');
    var v = document.createElement('strong');
    v.textContent = o.value;
    nums.appendChild(v);
    nums.appendChild(document.createTextNode(' / ' + o.limit + (o.unit ? ' ' + o.unit : '')));
    cap.appendChild(nums);
    if (o.note) {
      var note = div('trk-gauge__note');
      if (o.noteIcon) note.appendChild(icon(o.noteIcon));
      note.appendChild(document.createTextNode(o.note));
      cap.appendChild(note);
    }
    box.appendChild(cap);
    box.__value = v;
    box.__ring = ring;
    return box;
  }

  /** Animate a gauge ring from 0 (or `from`) to its value. */
  function sweep(app, g, from) {
    var ring = g.__ring;
    var to = Number(ring.style.getPropertyValue('--arco-value')) || 0;
    var ms = dur(app, 'slow') * 2;
    if (!ms || from === to) return;
    var t0 = null;
    var f = from || 0;
    ring.style.setProperty('--arco-value', String(f));
    var step = function (t) {
      if (!ring.isConnected) return;
      if (t0 === null) t0 = t;
      var k = Math.min(1, (t - t0) / ms);
      ring.style.setProperty('--arco-value', String(tween(f, to, 1 - Math.pow(1 - k, 3), 2)));
      if (k < 1) requestAnimationFrame(step);
    };
    requestAnimationFrame(step);
  }

  function icon(name, cls) {
    var s = document.createElementNS(NS, 'svg');
    s.setAttribute('class', 'arco-icon' + (cls ? ' ' + cls : ''));
    s.setAttribute('aria-hidden', 'true');
    var u = document.createElementNS(NS, 'use');
    u.setAttribute('href', '#arco-i-' + name);
    s.appendChild(u);
    return s;
  }

  // ------------------------------------------------------------------ floor plan
  var KIND_ICON = { adr: 'adr', haccp: 'food', wine: 'wine' };
  /**
   * Trailer floor plan, top view, cab on the left.
   *   cells: [{ p, col, lane, state:'N'|'S'|'.', over, kind, kinds, ships }]
   *   opts:  { cols, roadTrain (AT: two bodies, gap after cols/2), fresh:Set of
   *            positions to animate in, label(cell) -> title, t (i18n) }
   */
  function floor(cells, opts) {
    opts = opts || {};
    var cols = opts.cols || Math.max(1, Math.ceil(cells.length / 3));
    var wrap = div('trk-floor' + (opts.roadTrain ? ' trk-floor--at' : ''));
    var cab = div('trk-floor__cab');
    cab.appendChild(icon('steering'));
    wrap.appendChild(cab);
    var bodies = opts.roadTrain ? [Math.ceil(cols / 2), cols - Math.ceil(cols / 2)] : [cols];
    var start = 0;
    bodies.forEach(function (n, b) {
      var grid = div('arco-floor trk-floor__body');
      grid.style.setProperty('--arco-floor-cols', String(Math.max(1, n)));
      for (var c = start + 1; c <= start + n; c++) {
        for (var lane = 1; lane <= 3; lane++) {
          var cell = cells.find(function (x) { return x.col === c && x.lane === lane; });
          grid.appendChild(floorCell(cell, opts));
        }
      }
      wrap.appendChild(grid);
      if (b === 0 && bodies.length > 1) wrap.appendChild(div('trk-floor__coupling'));
      start += n;
    });
    return wrap;
  }

  function floorCell(cell, opts) {
    var kind = !cell || cell.state === '.' ? 'empty' : (cell.kind || 'standard');
    var e = div('arco-floor__pos arco-floor__pos--' + (kind === 'mixed' ? 'standard' : kind) + ' trk-floor__pos');
    if (!cell) { e.classList.add('trk-floor__pos--none'); return e; }
    e.setAttribute('data-p', String(cell.p));
    e.setAttribute('data-state', cell.state);
    if (cell.over) e.classList.add('is-over');
    if (cell.state === 'S') {
      e.classList.add('is-stacked');
      // two pallets, one on the other: when the top one carries other goods
      // it is drawn as a corner tile in its own colour
      if (cell.kinds && cell.kinds.length === 2 && cell.kinds[1] !== cell.kinds[0]) {
        var top = div('trk-floor__top arco-floor__pos--' + cell.kinds[1]);
        top.title = cell.kinds[1];
        e.appendChild(top);
      }
    }
    var ic = KIND_ICON[kind];
    if (ic) e.appendChild(icon(ic));
    else if (cell.state === 'N' || cell.state === 'S') e.appendChild(document.createTextNode(cell.state));
    if (opts.fresh && opts.fresh.has(cell.p)) {
      e.classList.add('is-new');
      e.style.animationDelay = (opts.delay ? opts.delay(cell) : 0) + 'ms';
    }
    if (opts.label) e.title = opts.label(cell);
    return e;
  }

  // ------------------------------------------------------------------ map
  var mapText = null;
  var mapPromise = null;
  function loadMap() {
    if (mapPromise) return mapPromise;
    mapPromise = Promise.all([
      fetch('brand/map/italy.svg').then(function (r) { return r.text(); }),
      window.ArcoMap ? Promise.resolve() : window.ArcoShell.loadScript('brand/map/projection.js'),
    ]).then(function (r) { mapText = r[0]; return mapText; });
    return mapPromise;
  }

  // ferry ports of the lines' ferry routes (TLLINE.LNFRYRT 'Genova - Palermo')
  var PORTS = {
    'Genova': [44.405, 8.917], 'Palermo': [38.128, 13.367], 'Civitavecchia': [42.093, 11.787],
    'Olbia': [40.923, 9.517], 'Livorno': [43.558, 10.302], 'Messina': [38.193, 15.556], 'Villa S.G.': [38.220, 15.637],
  };

  /**
   * Italy map with the network.  opts: { sites, focus: {orig, dest, line},
   * height, title, attribution, t }
   * Returns { el, setLine(line, sites) }.
   */
  function map(opts) {
    var box = div('trk-map');
    var holder = div('arco-map trk-map__svg');
    box.appendChild(holder);
    var att = div('trk-map__att', opts.attribution || 'Confini amministrativi: © ISTAT, CC BY 4.0 (via openpolis)');
    box.appendChild(att);
    var api = { el: box, ready: null };
    api.ready = loadMap().then(function (text) {
      holder.innerHTML = text;
      var root = holder.querySelector('svg');
      root.removeAttribute('width');
      root.removeAttribute('height');
      root.setAttribute('preserveAspectRatio', 'xMidYMid meet');
      root.setAttribute('aria-label', opts.title || 'Italia');
      var title = root.querySelector('title');
      if (title && opts.title) title.textContent = opts.title;
      var ov = root.querySelector('#overlay');
      api.svg = root;
      api.overlay = ov;
      drawSites(api, opts);
      if (opts.focus) setLine(api, opts.focus, opts);
      return api;
    });
    return api;
  }

  function P(s) { return window.ArcoMap.project(s.lat, s.lng); }

  function drawSites(api, opts) {
    var g = svg('g', { class: 'trk-map__sites' }, api.overlay);
    (opts.sites || []).forEach(function (s) {
      if (!s.lat || !s.lng) return;
      var p = P(s);
      var hub = s.type === 'H';
      var c = svg('circle', { cx: p.x.toFixed(1), cy: p.y.toFixed(1), r: hub ? 7 : 4.5, class: hub ? 'arco-map__hub' : 'arco-map__branch', 'data-site': s.code }, g);
      var t = svg('title', {}, c);
      t.textContent = s.code + ' ' + s.name + (hub ? ' (hub)' : '');
    });
    api.sitesLayer = g;
  }

  /** Draw the line orig -> dest (via the ferry route when it has one). */
  function setLine(api, focus, opts) {
    var ov = api.overlay;
    var old = ov.querySelector('.trk-map__focus');
    if (old) old.remove();
    var g = svg('g', { class: 'trk-map__focus' }, ov);
    var sites = {};
    (opts.sites || []).forEach(function (s) { sites[s.code] = s; });
    var o = sites[focus.orig];
    var d = sites[focus.dest];
    var marks = [];
    if (o) marks.push({ s: o, role: 'orig' });
    if (d) marks.push({ s: d, role: 'dest' });
    // the origin's catchment (branches routed through the destination hub) faintly
    if (d && focus.showCatchment) {
      (opts.sites || []).forEach(function (s) {
        if (s.hub === d.code && s.code !== d.code && s.lat) {
          var p = P(s);
          svg('circle', { cx: p.x.toFixed(1), cy: p.y.toFixed(1), r: 6, class: 'trk-map__catch' }, g);
        }
      });
    }
    var legs = [];
    if (o && d) {
      var route = focus.ferryRoute && focus.ferryRoute.split(/\s+-\s+/);
      var pa = route && PORTS[route[0]];
      var pb = route && PORTS[route[1]];
      if (focus.ferry && pa && pb) {
        legs.push({ a: P(o), b: P({ lat: pa[0], lng: pa[1] }), ferry: false });
        legs.push({ a: P({ lat: pa[0], lng: pa[1] }), b: P({ lat: pb[0], lng: pb[1] }), ferry: true });
        legs.push({ a: P({ lat: pb[0], lng: pb[1] }), b: P(d), ferry: false });
      } else legs.push({ a: P(o), b: P(d), ferry: false });
    }
    legs.forEach(function (l, i) {
      var len = Math.hypot(l.b.x - l.a.x, l.b.y - l.a.y);
      if (len < 1) return;
      var path = window.ArcoMap.arc(l.a, l.b, l.ferry ? 0.12 : 0.18);
      svg('path', { d: path, class: 'trk-map__arc-under' }, g);
      // a road leg is a solid line with the kit's moving dashes running along it
      if (!l.ferry) svg('path', { d: path, class: 'trk-map__arc-base' }, g);
      var arc = svg('path', { d: path, class: 'arco-map__arc trk-map__arc' + (l.ferry ? ' trk-map__arc--ferry' : ' arco-map__arc--moving'), pathLength: 100, style: 'animation-delay:' + (i * 120) + 'ms' }, g);
      arc.setAttribute('data-leg', l.ferry ? 'ferry' : 'road');
    });
    if (legs.length > 1) {
      // the ferry legs' ports
      [legs[1].a, legs[1].b].forEach(function (p) { svg('rect', { x: (p.x - 5).toFixed(1), y: (p.y - 5).toFixed(1), width: 10, height: 10, rx: 2, class: 'trk-map__port' }, g); });
    }
    marks.forEach(function (m) {
      var p = P(m.s);
      if (m.role === 'dest') svg('circle', { cx: p.x.toFixed(1), cy: p.y.toFixed(1), r: 9, class: 'arco-map__pulse' }, g);
      svg('circle', { cx: p.x.toFixed(1), cy: p.y.toFixed(1), r: 10, class: 'trk-map__mark trk-map__mark--' + m.role }, g);
      var lx = p.x + (m.s.lng > 15.5 ? -16 : 16);
      var t = svg('text', { x: lx.toFixed(1), y: (p.y + 7).toFixed(1), class: 'arco-map__label trk-map__label', 'text-anchor': m.s.lng > 15.5 ? 'end' : 'start' }, g);
      t.textContent = m.s.code + ' ' + m.s.name;
    });
    // frame the line: zoom the viewBox to the legs with a margin (whole Italy otherwise)
    if (focus.zoom && (o || d)) {
      var pts = [];
      legs.forEach(function (l) { pts.push(l.a, l.b); });
      if (!pts.length) pts.push(P(o || d));
      var xs = pts.map(function (p) { return p.x; });
      var ys = pts.map(function (p) { return p.y; });
      var minX = Math.min.apply(null, xs), maxX = Math.max.apply(null, xs);
      var minY = Math.min.apply(null, ys), maxY = Math.max.apply(null, ys);
      var w = Math.max(maxX - minX, 260), hgt = Math.max(maxY - minY, 300);
      var cx = (minX + maxX) / 2, cy = (minY + maxY) / 2;
      w *= 1.45; hgt *= 1.35;
      // keep the map's aspect
      var asp = 1000 / 1255.2;
      if (w / hgt > asp) hgt = w / asp; else w = hgt * asp;
      var x0 = Math.max(0, Math.min(1000 - w, cx - w / 2));
      var y0 = Math.max(0, Math.min(1255.2 - hgt, cy - hgt / 2));
      if (w >= 1000) { x0 = 0; w = 1000; hgt = 1255.2; y0 = 0; }
      api.svg.setAttribute('viewBox', [x0, y0, w, hgt].map(function (n) { return n.toFixed(1); }).join(' '));
    } else api.svg.setAttribute('viewBox', '0 0 1000 1255.2');
  }

  // ------------------------------------------------------------------ countdown
  /** "2 h 05 min" / "-35 min" style text for minutes. */
  function hm(mins, lang) {
    var neg = mins < 0;
    var m = Math.abs(mins);
    var h = Math.floor(m / 60);
    var r = m % 60;
    var s = h ? h + ' h ' + String(r).padStart(2, '0') + ' min' : r + ' min';
    return (neg ? '−' : '') + s;
  }

  window.ArcoWidgets = {
    dur: dur, motion: motion, tween: tween, numText: numText, decimalsOf: decimalsOf, countTo: countTo, gauge: gauge, sweep: sweep, floor: floor, map: map,
    setLine: function (api, focus, opts) { return api.ready.then(function () { setLine(api, focus, opts); }); },
    hm: hm, icon: icon, PORTS: PORTS,
  };
}());
