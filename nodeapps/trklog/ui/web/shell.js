/*
 * Arco shell: the branded web UI of a 5250 session of the Node.js edition.
 *
 * Talks to the server exactly as the plain view and the parity harness do,
 * plus one read-only request per screen:
 *   POST api/5250/start              {"program","library","user"}
 *   POST api/5250/<s>/put            "<idx>=<value>&...&crow=<r>&ccol=<c>&aid=<aid>"
 *   POST api/5250/<s>/end
 *   GET  api/ui/<s>/view             view model (lib/viewmodel.js)
 *   GET  api/ui/<s>/data/<name>      read-only program data (ui/server/<program>.js)
 *
 * The 5250 contract, kept exactly:
 *   - an action posts the AID of its key, the input fields the operator
 *     typed or erased in (modified data tag) by capture idx with their value, and
 *     the cursor position; nothing else, and nothing is ever posted without
 *     the operator pressing a key (no automatic Enter, no extra step);
 *   - the cursor is a 5250 cursor: it starts where the program put it, moves
 *     with the field the operator types in (caret position included), with a
 *     click on any field of the screen and with the arrow keys, and is shown
 *     in the status bar as row/column;
 *   - Tab and Shift+Tab move through the input fields in 5250 order; Enter,
 *     F1-F24 (Shift+F1-F12 = F13-F24), Page Up and Page Down are the keys.
 *   - translation (IT/EN) only changes what is displayed.
 *
 * Program views (views/<program>.js) draw the screens from the view model;
 * a screen no view handles is drawn by the generic 24x80 renderer.
 */
(function () {
  'use strict';

  var AID = { Enter: 241, PageUp: 244, PageDown: 245, Help: 243, Print: 246, Clear: 189 };
  for (var i = 1; i <= 12; i++) AID['F' + i] = 48 + i;
  for (var j = 13; j <= 24; j++) AID['F' + j] = 164 + j;
  var KEYNAME = {};
  Object.keys(AID).forEach(function (k) { KEYNAME[AID[k]] = k; });

  var qs = new URLSearchParams(location.search);
  var program = (qs.get('program') || 'TLLOADR').toUpperCase();
  var library = (qs.get('library') || '').trim().toUpperCase();
  var user = (qs.get('user') || '').trim().toUpperCase();
  var embedded = window.parent && window.parent !== window;

  var I18N = window.ArcoI18n;
  var W = window.ArcoWidgets;
  var el = {};
  var programs = {};
  var S = {
    session: null, view: null, prev: null, action: null, cursor: { row: 1, col: 1 },
    inputs: [], busy: false, ended: false, gen: 0, cache: {}, mod: null, posts: [],
  };

  // ------------------------------------------------------------------ DOM
  function h(tag, attrs) {
    var e = document.createElement(tag);
    if (attrs) {
      Object.keys(attrs).forEach(function (k) {
        var v = attrs[k];
        if (v === null || v === undefined || v === false) return;
        if (k === 'class') e.className = v;
        else if (k === 'text') e.textContent = v;
        else if (k === 'html') e.innerHTML = v;
        else if (k === 'style' && typeof v === 'object') Object.keys(v).forEach(function (p) { e.style.setProperty(p, v[p]); });
        else if (k.slice(0, 2) === 'on' && typeof v === 'function') e.addEventListener(k.slice(2), v);
        else e.setAttribute(k, v === true ? '' : v);
      });
    }
    for (var a = 2; a < arguments.length; a++) add(e, arguments[a]);
    return e;
  }
  function add(e, c) {
    if (c === null || c === undefined || c === false) return;
    if (Array.isArray(c)) { c.forEach(function (x) { add(e, x); }); return; }
    e.appendChild(typeof c === 'string' || typeof c === 'number' ? document.createTextNode(String(c)) : c);
  }
  function icon(name, cls) {
    var ns = 'http://www.w3.org/2000/svg';
    var s = document.createElementNS(ns, 'svg');
    s.setAttribute('class', 'arco-icon' + (cls ? ' ' + cls : ''));
    s.setAttribute('aria-hidden', 'true');
    var u = document.createElementNS(ns, 'use');
    u.setAttribute('href', '#arco-i-' + name);
    s.appendChild(u);
    return s;
  }

  // ------------------------------------------------------------------ API
  function api(path, body, raw) {
    return fetch(path, {
      method: body === undefined ? 'GET' : 'POST',
      headers: body === undefined ? undefined : { 'Content-Type': raw ? 'application/x-www-form-urlencoded' : 'application/json' },
      body: body === undefined ? undefined : (raw ? body : JSON.stringify(body)),
      cache: 'no-store',
    }).then(function (r) {
      return r.json().then(function (j) {
        if (!r.ok) throw Object.assign(new Error(j && j.error ? (j.error.message || j.error) : 'HTTP ' + r.status), { status: r.status });
        return j;
      }, function () { throw Object.assign(new Error('HTTP ' + r.status), { status: r.status }); });
    });
  }

  function data(name, params, opts) {
    var q = new URLSearchParams(params || {}).toString();
    var url = 'api/ui/' + S.session + '/data/' + name + (q ? '?' + q : '');
    if (!(opts && opts.fresh) && S.cache[url]) return S.cache[url];
    var p = api(url).catch(function (e) { delete S.cache[url]; throw e; });
    S.cache[url] = p;
    return p;
  }

  // ------------------------------------------------------------------ session
  function setState(st) {
    var waiting = st === 'busy' || st === 'starting' || st === 'reconnecting';
    el.app.setAttribute('data-state', st);
    el.app.setAttribute('aria-busy', waiting ? 'true' : 'false');
    lockKeys(st !== 'idle');
    freezeView(waiting);
  }

  /**
   * While a key is being processed or the next screen is being read, the
   * screen on the page is stale: it takes no typing, no clicks and no focus
   * (inert), so nothing typed then can change a value or a modified tag.
   * The next render puts the focus where the program put the cursor.
   */
  function freezeView(on) {
    if (!el.view) return;
    if (on) {
      var ae = document.activeElement;
      if (ae && ae !== document.body && el.view.contains(ae)) { ae.blur(); el.main.focus({ preventScroll: true }); }
      el.view.inert = true;
      el.view.setAttribute('inert', '');
    } else {
      el.view.inert = false;
      el.view.removeAttribute('inert');
    }
  }

  /** Every key button is disabled from the moment a key is sent until the next screen is drawn. */
  function lockKeys(on) {
    el.app.querySelectorAll('button.trk-key').forEach(function (b) {
      if (on) { if (!('trkWas' in b.dataset)) b.dataset.trkWas = b.disabled ? '1' : '0'; b.disabled = true; }
      else if ('trkWas' in b.dataset) { b.disabled = b.dataset.trkWas === '1'; delete b.dataset.trkWas; }
    });
  }

  function start() {
    S.ended = false;
    S.busy = true;
    S.cache = {};
    S.full = {};
    setState('starting');
    showMessage({ tone: 'info', text: I18N.u('Avvio di') + ' ' + program + '...' });
    var body = { program: program };
    if (library) body.library = library;
    if (user) body.user = user;
    api('api/5250/start', body).then(function (r) {
      S.session = r.session;
      el.app.setAttribute('data-session', r.session);
      if (r.ended || !r.screen) return ended(r);
      return readView(0);
    }).catch(function (e) {
      S.busy = false;
      setState('ended');
      showMessage({ tone: 'danger', text: I18N.u('Avvio non riuscito') + ': ' + e.message });
      showEnd(null, true);
    });
  }

  /**
   * Read the screen the session shows now and draw it; only then do the keys
   * work again.  When the read fails, it is retried (a read never changes the
   * session) with a "reconnecting" state; the key that was sent is never sent
   * again.
   */
  function readView(attempt) {
    var sid = S.session;
    return api('api/ui/' + sid + '/view').then(function (v) {
      if (sid !== S.session) return undefined;
      if (v.state === 'ended') return ended({ error: v.error ? { message: v.error } : null });
      S.prev = S.view;
      S.view = underlay(v);
      S.reconnecting = false;
      render();
      S.busy = false;
      setState('idle');
      return undefined;
    }, function (e) {
      if (sid !== S.session || S.ended) return undefined;
      if (e.status === 404) return ended({ error: { message: e.message } });
      S.reconnecting = true;
      setState('reconnecting');
      showMessage({ tone: 'warning', text: I18N.u('Riconnessione in corso: lettura dello schermo') + ' (' + e.message + ')', id: null });
      var wait = Math.min(5000, 400 * Math.pow(2, Math.min(attempt, 4)));
      return new Promise(function (res) { setTimeout(res, wait); }).then(function () { return readView(attempt + 1); });
    });
  }

  /**
   * A 5250 window overwrites the screen under its rectangle, so the fields
   * there are gone from the view. The dialog covers the whole page, so the
   * screen behind it is drawn whole: a field the window covers comes from the
   * last full view of the same record, marked `covered` and with no post
   * position. Fields still on the screen keep their current values, and
   * nothing here reaches a post.
   */
  function underlay(v) {
    var memo = S.full || (S.full = {});
    if (!v || v.state !== 'screen' || !v.formats) return v;
    if (!v.window) {
      v.formats.forEach(function (f) { memo[f.name] = f; });
      return v;
    }
    v.formats.forEach(function (f) {
      var m = f.background ? memo[f.name] : null;
      if (!m) return;
      fill(f.fields, m.fields);
      if (m.subfile && (!f.subfile || f.subfile.top === m.subfile.top)) {
        f.subfile = f.subfile || { name: m.subfile.name, rows: [], page: m.subfile.page, top: m.subfile.top, total: m.subfile.total };
        m.subfile.rows.forEach(function (mr) {
          var r = f.subfile.rows.find(function (x) { return x.rrn === mr.rrn; });
          if (!r) { r = { rrn: mr.rrn, line: mr.line, fields: {} }; f.subfile.rows.push(r); }
          fill(r.fields, mr.fields);
        });
        f.subfile.rows.sort(function (a, b) { return a.rrn - b.rrn; });
      }
      var seen = {};
      (f.constants || []).forEach(function (k) { seen[k.row + ':' + k.col] = true; });
      (m.constants || []).forEach(function (k) {
        if (!seen[k.row + ':' + k.col]) (f.constants = f.constants || []).push(copy(k));
      });
    });
    return v;
    function fill(to, from) {
      Object.keys(from || {}).forEach(function (n) {
        var cur = to[n], m = from[n];
        if (!cur) { to[n] = copy(m); return; }
        // a field the frame clipped keeps only its visible part: whole again
        // when that part is still what the full view showed there
        if (cur.len < m.len && cur.row === m.row && cur.col >= m.col) {
          var part = String(m.text).padEnd(m.len).slice(cur.col - m.col, cur.col - m.col + cur.len).replace(/\s+$/, '');
          if (part === String(cur.text).replace(/\s+$/, '')) to[n] = copy(m);
        }
      });
    }
    function copy(x) {
      var c = {};
      Object.keys(x).forEach(function (k) { if (k !== 'post') c[k] = x[k]; });
      c.covered = true;
      return c;
    }
  }

  /** Press a key: the 5250 sends the AID, the changed fields and the cursor. */
  function send(keyName) {
    var aid = AID[keyName];
    if (!aid || S.busy || S.ended || !S.session || !S.view) return;
    var post = buildPost(aid);
    S.busy = true;
    S.action = { key: keyName, aid: aid, pending: S.view.pending, window: S.view.window ? S.view.window.rec : null, post: post, typed: typedValues() };
    S.posts.push(post);
    setState('busy');
    api('api/5250/' + S.session + '/put', post, true).then(function (r) {
      if (r.ended || !r.screen) return ended(r);
      return readView(0);
    }, function (e) {
      // the key may or may not have reached the program: never send it
      // again, read what the session shows now
      if (S.ended) return undefined;
      if (e.status === 404) return ended({ error: { message: e.message } });
      showMessage({ tone: 'danger', text: I18N.u('Errore') + ': ' + e.message });
      return readView(0);
    });
  }

  function ended(r) {
    S.ended = true;
    S.busy = false;
    S.inputs = [];
    var msg = r && r.error && r.error.message ? r.error.message : '';
    setState('ended');
    var sid = S.session;
    S.session = null;
    S.view = null;
    showEnd(msg, false);
    if (embedded) {
      try { window.parent.postMessage({ type: 'trklog:ended', program: program, error: msg || null }, '*'); } catch (e) { /* no parent */ }
    }
    return sid;
  }

  function endSession() {
    if (!S.session || S.ended) return;
    var url = 'api/5250/' + S.session + '/end';
    S.session = null;
    try { if (navigator.sendBeacon) { navigator.sendBeacon(url, ''); return; } } catch (e) { /* fall through */ }
    fetch(url, { method: 'POST', keepalive: true }).catch(function () {});
  }

  // ------------------------------------------------------------------ input fields
  /** A field is modified (5250 MDT) once the operator typed or erased in it. */
  function modified(x) { return x.mdt || x.el.value !== x.original; }

  function typedValues() {
    var o = {};
    S.inputs.forEach(function (x) { if (modified(x)) o[x.idx] = x.el.value; });
    return o;
  }

  /** Genie POST string: modified fields (MDT) in idx order, cursor, AID. */
  function buildPost(aid) {
    var parts = [];
    S.inputs.slice().sort(function (a, b) { return a.idx - b.idx; }).forEach(function (x) {
      if (!modified(x)) return;
      parts.push(x.idx + '=' + encodeURIComponent(x.el.value.replace(/\s+$/, '')));
    });
    parts.push('crow=' + S.cursor.row, 'ccol=' + S.cursor.col, 'aid=' + aid);
    return parts.join('&');
  }

  function inputDesc(spec) {
    var v = S.view;
    if (!v) return null;
    if (typeof spec === 'number') return v.inputs[spec] || null;
    return v.inputs.find(function (x) {
      if (spec.sfl && x.sfl !== spec.sfl) return false;
      if (spec.rec && x.rec !== spec.rec && x.sfl !== spec.rec) return false;
      if (spec.rrn !== undefined && x.rrn !== spec.rrn) return false;
      return x.name === spec.name;
    }) || null;
  }

  /**
   * An input element for a view-model input field (the shell owns it: its
   * value is what gets posted).  opts: { label, cls, code, size, placeholder }
   */
  function makeInput(spec, opts) {
    opts = opts || {};
    var d = inputDesc(spec);
    if (!d) return null;
    var e = h('input', {
      type: 'text', class: 'arco-input trk-input' + (opts.code !== false ? ' arco-input--code' : '') + (opts.cls ? ' ' + opts.cls : '') + (d.ri ? ' is-error' : ''),
      maxlength: d.len, spellcheck: 'false', autocomplete: 'off', autocapitalize: 'off',
      'data-idx': d.idx, 'data-r': d.post.row, 'data-c': d.post.col, 'data-len': d.len,
      'data-field': d.name, 'aria-label': opts.label || d.name, 'aria-invalid': d.ri ? 'true' : null,
      size: opts.size || Math.max(2, d.len), placeholder: opts.placeholder || null,
    });
    e.value = d.value || '';
    e.__trk = { idx: d.idx, post: d.post, len: d.len };
    return e;
  }

  function bindInputs(root) {
    S.inputs = [];
    var seen = {};
    root.querySelectorAll('input[data-idx]').forEach(function (e) {
      var idx = Number(e.getAttribute('data-idx'));
      if (seen[idx]) return;
      seen[idx] = true;
      var entry = { idx: idx, el: e, original: e.value, post: e.__trk.post, len: e.__trk.len, mdt: false };
      S.inputs.push(entry);
      // the 5250 cursor follows the caret when the operator types, clicks or
      // uses Home/End/Backspace in a field; arrow keys move the cursor itself
      // (onKey), and a focus the shell makes leaves the cursor where it put it.
      // Every read is synchronous: a deferred read could land after later
      // keys (the browser runs input before timers) and move the cursor back.
      var upd = function () { setCursorFromInput(e); };
      e.addEventListener('click', upd);
      e.addEventListener('input', function () { entry.mdt = true; upd(); });
      e.addEventListener('keydown', function (ev) { if (ev.key === 'Backspace' || ev.key === 'Delete') entry.mdt = true; });
      e.addEventListener('keyup', function (ev) { if (/^(Home|End|Backspace|Delete)$/.test(ev.key)) upd(); });
    });
    // every input field of the screen must be on the page, or its typed
    // value could never be posted: the ones a view did not place go into
    // a generic "other fields" group
    var missing = (S.view.inputs || []).filter(function (x) { return !seen[x.idx]; });
    if (missing.length) {
      var box = h('fieldset', { class: 'trk-other arco-card arco-card--flat' }, h('legend', { class: 'arco-label', text: I18N.u('Altri campi') }));
      missing.forEach(function (x) {
        var e = makeInput(x.idx, { label: x.name });
        box.appendChild(h('label', { class: 'arco-field' }, h('span', { class: 'arco-label', text: (x.name || '') + (x.rrn ? ' ' + x.rrn : '') }), e));
      });
      root.appendChild(box);
      bindInputs(root);
    }
  }

  // ------------------------------------------------------------------ cursor
  function setCursor(row, col, fromKeyboard) {
    S.cursor = { row: Math.max(1, Math.min(24, row)), col: Math.max(1, Math.min(80, col)) };
    el.cursor.textContent = String(S.cursor.row).padStart(2, '0') + '/' + String(S.cursor.col).padStart(3, '0');
    el.cursor.setAttribute('data-row', S.cursor.row);
    el.cursor.setAttribute('data-col', S.cursor.col);
    markCursor();
    if (fromKeyboard) {
      var x = inputAt(S.cursor.row, S.cursor.col);
      if (x) {
        S.progFocus = true;
        x.el.focus({ preventScroll: false });
        S.progFocus = false;
        var off = Math.min(S.cursor.col - x.post.col, x.el.value.length);
        try { x.el.setSelectionRange(off, off); } catch (e) { /* not a text field */ }
      } else if (document.activeElement && document.activeElement.hasAttribute && document.activeElement.hasAttribute('data-idx')) {
        document.activeElement.blur();
        el.main.focus({ preventScroll: true });
      }
    }
  }
  function setCursorFromInput(e) {
    var t = e.__trk;
    if (!t) return;
    var caret = Math.min(e.selectionStart || 0, t.len - 1);
    setCursor(t.post.row, t.post.col + caret);
  }
  function inputAt(row, col) {
    return S.inputs.find(function (x) { return x.post.row === row && col >= x.post.col && col < x.post.col + x.len; }) || null;
  }
  /** The element drawn for the screen position under the cursor gets .is-cursor. */
  function markCursor() {
    var old = el.app.querySelectorAll('.is-cursor');
    old.forEach(function (o) { o.classList.remove('is-cursor'); });
    var best = null;
    var spots = Array.prototype.slice.call(el.view.querySelectorAll('[data-r]'));
    if (el.msg && !el.msg.hidden && el.msg.hasAttribute('data-r')) spots.push(el.msg);
    spots.forEach(function (e) {
      if (Number(e.getAttribute('data-r')) !== S.cursor.row) return;
      var c = Number(e.getAttribute('data-c'));
      var len = Number(e.getAttribute('data-len') || 1);
      if (S.cursor.col >= c && S.cursor.col < c + Math.max(1, len)) best = e;
    });
    if (best && best.tagName !== 'INPUT') best.classList.add('is-cursor');
  }

  /** Make an element a screen position: a click puts the cursor there. */
  function pos(e, entry, len) {
    if (!e || !entry || !entry.post) return e;
    e.setAttribute('data-r', entry.post.row);
    e.setAttribute('data-c', entry.post.col);
    e.setAttribute('data-len', len || entry.len || 1);
    return e;
  }

  // ------------------------------------------------------------------ rendering
  function fieldOf(name, rec) {
    var v = S.view;
    if (!v || !v.formats) return null;
    for (var i = v.formats.length - 1; i >= 0; i--) {
      var f = v.formats[i];
      if (rec && f.name !== rec) continue;
      if (f.fields && f.fields[name]) return f.fields[name];
    }
    return null;
  }
  function formatOf(name) {
    var v = S.view;
    return v && v.formats ? v.formats.filter(function (f) { return f.name === name; }).pop() || null : null;
  }

  function context(gen) {
    var later = [];
    return {
      view: S.view, prev: S.prev, action: S.action, program: program, library: library, gen: gen,
      // true when the same screen is drawn again (language switch): no
      // entrance animation, nothing counted twice
      replay: !!S.replay, ui: C(),
      // the program has a reviewed catalogue (i18n/<program>.json): without
      // one, the generic renderer shows the screen's own words untranslated
      catalogue: !!S.catalogue,
      session: S.session, h: h, icon: icon, t: I18N.t, u: I18N.u, msg: I18N.msg, n: I18N.n, fmt: I18N.fmt, lang: I18N.lang,
      field: fieldOf, format: formatOf,
      value: function (name, rec) { var f = fieldOf(name, rec); return f ? f.text : ''; },
      input: makeInput, pos: pos,
      hasKey: function (k) { return !!(S.view.keys || []).find(function (x) { return x.key === k; }); },
      keyButton: keyButton,
      press: function (k, focusSpec) { pressWithCursor(k, focusSpec); },
      data: data,
      later: function (fn) { later.push(fn); },
      async: function (promise, fn) {
        promise.then(function (r) { if (S.gen === gen && !S.ended) fn(r); }).catch(function (e) {
          if (window.console) console.warn('trklog ui data:', e && e.message);
        });
      },
      current: function () { return S.gen === gen && !S.ended; },
      motion: function () { return W.motion(el.app); },
      dur: function (name) { return W.dur(el.app, name); },
      dialog: dialog,
      setClock: function (text) {
        el.clock.hidden = !text;
        el.clockValue.textContent = text || '';
      },
      __later: later,
    };
  }

  function render() {
    var v = S.view;
    S.gen += 1;
    var ctx = context(S.gen);
    var root = h('div', { class: 'trk-screen' });
    var out = null;
    if (v.state === 'screen' && S.mod && S.mod.render) {
      try { out = S.mod.render(ctx); } catch (e) { if (window.console) console.error(e); out = null; }
    }
    if (!out) out = genericScreen(ctx);
    add(root, out);
    el.view.innerHTML = '';
    el.view.appendChild(root);
    bindInputs(root);
    // titles
    var title = S.mod && S.mod.title ? S.mod.title(ctx) : null;
    var heading = title && title.title ? title.title : (S.catalogue ? I18N.t : String)(C().screenTitle(S.view) || program);
    el.title.firstChild.textContent = heading;
    document.title = 'Arco Spedizioni - ' + heading;
    el.sub.textContent = title && title.sub ? title.sub : '';
    if (!(title && title.clock)) ctx.setClock(null); else ctx.setClock(title.clock);
    renderKeys(ctx);
    renderMessage(ctx);
    // cursor where the program put it (in posting coordinates)
    var pc = v.postCursor || v.cursor || { row: 1, col: 1 };
    setCursor(pc.row, pc.col, false);
    var x = inputAt(pc.row, pc.col);
    if (x) {
      S.progFocus = true;
      x.el.focus({ preventScroll: true });
      S.progFocus = false;
      var off = Math.min(pc.col - x.post.col, x.el.value.length);
      try { x.el.setSelectionRange(off, off); } catch (e) { /* ignore */ }
    } else {
      if (document.activeElement && document.activeElement !== document.body && el.view.contains(document.activeElement)) document.activeElement.blur();
      el.main.focus({ preventScroll: true });
    }
    ctx.__later.forEach(function (fn) { try { fn(); } catch (e) { if (window.console) console.error(e); } });
    I18N.apply(el.app);
  }

  /** A dialog (5250 window) over the screen; returns the dialog body. */
  function dialog(ctx, title, opts) {
    opts = opts || {};
    var body = h('div', { class: 'trk-dialog__body' });
    var box = h('section', { class: 'arco-card arco-card--feature trk-dialog' + (opts.wide ? ' trk-dialog--wide' : ''), role: 'dialog', 'aria-modal': 'true', 'aria-label': title },
      h('header', { class: 'arco-card__head trk-dialog__head' },
        opts.icon ? h('span', { class: 'arco-chip-icon arco-chip-icon--sky' }, icon(opts.icon)) : null,
        h('h2', { class: 'arco-card__title', text: title }),
        opts.sub ? h('span', { class: 'arco-card__sub', text: opts.sub }) : null),
      body);
    var back = h('div', { class: 'trk-dialog-backdrop' }, box);
    return { el: back, body: body, box: box };
  }

  function keyButton(k, opts) {
    opts = opts || {};
    var def = (S.view.keys || []).find(function (x) { return x.key === k; });
    var text = opts.text || (def && def.text ? I18N.t(def.text) : keyText(k));
    var b = h('button', {
      type: 'button', class: 'arco-btn ' + (opts.cls || 'arco-btn--ghost') + ' trk-key', 'data-key': k,
      'aria-keyshortcuts': k === 'Enter' ? 'Enter' : k, disabled: def ? null : (opts.allowDisabled ? null : true),
      title: opts.title || null,
    }, h('kbd', { class: 'arco-key', text: keyCap(k) }), h('span', { text: text }));
    b.addEventListener('mousedown', function (e) { e.preventDefault(); });   // keep the field focus and the cursor
    b.addEventListener('click', function () { if (opts.focus) pressWithCursor(k, opts.focus); else send(k); });
    return b;
  }

  /** A key pressed from a control beside a field (F4 next to it): cursor on that field first. */
  function pressWithCursor(k, spec) {
    var d = spec ? inputDesc(spec) : null;
    if (d) {
      var x = S.inputs.find(function (i) { return i.idx === d.idx; });
      if (!x) { send(k); return; }
      // the cursor stays where it is when it is in that field, otherwise it goes to the field's start
      var inField = S.cursor.row === x.post.row && S.cursor.col >= x.post.col && S.cursor.col < x.post.col + x.len;
      if (x && !inField) { S.progFocus = true; x.el.focus(); S.progFocus = false; try { x.el.setSelectionRange(0, 0); } catch (e) { /* ignore */ } setCursor(x.post.row, x.post.col); }
    }
    send(k);
  }

  function keyCap(k) {
    if (k === 'Enter') return '↵';
    if (k === 'PageUp') return I18N.lang === 'en' ? 'PgUp' : 'Pag↑';
    if (k === 'PageDown') return I18N.lang === 'en' ? 'PgDn' : 'Pag↓';
    return k;
  }
  function keyText(k) {
    if (k === 'Enter') return I18N.t('Invio');
    if (k === 'PageUp') return I18N.t('Pagina su');
    if (k === 'PageDown') return I18N.t('Pagina giù');
    // no CAnn/CFnn text in the DDS: the "F7=Giorno prec." the screen shows
    var labels = S.view ? (S.keyLabelsFor === S.view ? S.keyLabels : (S.keyLabelsFor = S.view, S.keyLabels = C().keyLabels(S.view))) : {};
    return labels[k] ? I18N.t(labels[k]) : '';
  }

  function renderKeys(ctx) {
    el.fkeys.innerHTML = '';
    var keys = (S.view.keys || []).slice();
    var primary = S.mod && S.mod.primaryKey ? S.mod.primaryKey(ctx) : 'Enter';
    keys.forEach(function (k) {
      var cls = k.key === primary ? 'arco-btn--secondary' : (k.key === 'F3' || k.key === 'F12' ? 'arco-btn--quiet' : 'arco-btn--ghost');
      el.fkeys.appendChild(keyButton(k.key, { cls: cls + ' arco-btn--sm' }));
    });
  }

  function renderMessage() {
    var v = S.view;
    if (v.error) return showMessage({ tone: 'danger', text: I18N.t(v.error), id: null, operator: true });
    if (v.message && v.message.text) {
      var sev = v.message.sev;
      var tone = sev === null || sev === undefined ? 'info' : sev >= 20 ? 'danger' : sev >= 10 ? 'warning' : 'ok';
      if (v.message.id === 'TLL0043' || v.message.id === 'TLL0040' || v.message.id === 'TLL0041' || v.message.id === 'TLL0036' || v.message.id === 'TLL0056') tone = 'info';
      // the message line is a cursor position only when no window is open over the screen
      return showMessage({ tone: tone, text: I18N.msg(v.message), id: v.message.id, row: v.window ? null : v.message.row, col: v.message.col });
    }
    return showMessage(null);
  }

  function showMessage(m) {
    var box = el.msg;
    box.innerHTML = '';
    if (!m) { box.hidden = true; box.className = 'arco-msg trk-msg'; return; }
    box.hidden = false;
    box.className = 'arco-msg trk-msg arco-msg--' + (m.tone === 'info' ? 'info' : m.tone) + (m.operator ? ' trk-msg--operator' : '');
    // the program's message line is a screen position: a click puts the
    // cursor on it, where Page Down/Up roll the messages (as on a 5250)
    if (m.row) {
      box.setAttribute('data-r', String(m.row));
      box.setAttribute('data-c', String(m.col || 2));
      box.setAttribute('data-len', '76');
      box.title = I18N.u('Clic: cursore sulla riga dei messaggi (Pagina giù/su scorrono i messaggi)');
    } else {
      ['data-r', 'data-c', 'data-len', 'title'].forEach(function (a) { box.removeAttribute(a); });
    }
    var ic = { ok: 'route', warning: 'warning', danger: m.operator ? 'no-entry' : 'warning', info: 'pin' }[m.tone] || 'pin';
    box.appendChild(icon(ic));
    var t = h('span', { class: 'trk-msg__text' }, m.id ? h('span', { class: 'arco-msg__id', text: m.id }) : null, m.id ? ' ' : null, m.text);
    box.appendChild(t);
    // replay the entrance animation for each new message
    box.classList.remove('is-new');
    void box.offsetWidth;
    box.classList.add('is-new');
    markCursor();
  }

  function showEnd(errorText, failedStart) {
    el.fkeys.innerHTML = '';
    el.view.innerHTML = '';
    var card = h('section', { class: 'arco-card arco-card--feature trk-ended' },
      h('span', { class: 'arco-chip-icon' }, icon('route')),
      h('h2', { class: 'arco-card__title', text: failedStart ? I18N.u('Avvio non riuscito') : I18N.u('Programma terminato.') }),
      errorText ? h('p', { class: 'arco-error', text: errorText }) : null);
    if (!embedded) {
      card.appendChild(h('button', { type: 'button', class: 'arco-btn', onclick: function () { start(); } }, I18N.u('Riavvia') + ' ' + program));
    }
    el.view.appendChild(card);
    if (!failedStart) showMessage(errorText ? { tone: 'danger', text: errorText } : null);
  }

  // ------------------------------------------------------------------ generic screen
  function C() { return window.ArcoComponents; }
  function genericScreen(ctx) { return C().screen(ctx); }

  // ------------------------------------------------------------------ keyboard and mouse
  function onKey(e) {
    var k = e.key;
    if (S.busy && !S.ended) {
      // the screen is stale until the next one is drawn: no key moves the cursor or the focus
      if (/^(F\d{1,2}|Enter|Tab|PageUp|PageDown|Arrow\w+)$/.test(k) && el.app.contains(e.target === document.body ? el.app : e.target)) e.preventDefault();
      return;
    }
    var inInput = e.target && e.target.tagName === 'INPUT' && e.target.hasAttribute('data-idx');
    if (/^F\d{1,2}$/.test(k)) {
      var n = Number(k.slice(1)) + (e.shiftKey ? 12 : 0);
      if (n >= 1 && n <= 24) { e.preventDefault(); send('F' + n); }
      return;
    }
    if (k === 'Enter') {
      if (e.target && e.target.tagName === 'BUTTON') return;      // a focused button acts on Enter
      e.preventDefault();
      send('Enter');
      return;
    }
    if (k === 'PageUp' || k === 'PageDown') { e.preventDefault(); send(k); return; }
    if (k === 'Tab') {
      if (!S.inputs.length || (e.target && !el.app.contains(e.target))) return;
      if (!inInput && e.target !== el.main && !(e.target && el.view.contains(e.target))) return;
      e.preventDefault();
      var list = S.inputs.slice().sort(function (a, b) { return a.idx - b.idx; });
      var cur = inInput ? list.findIndex(function (x) { return x.el === e.target; }) : -1;
      var next = list[(cur + (e.shiftKey ? -1 : 1) + list.length) % list.length];
      if (cur < 0) next = e.shiftKey ? list[list.length - 1] : nextAfterCursor(list);
      S.progFocus = true;
      next.el.focus();
      S.progFocus = false;
      try { next.el.setSelectionRange(0, 0); } catch (x) { /* ignore */ }
      setCursor(next.post.row, next.post.col);
      return;
    }
    if (/^Arrow/.test(k)) {
      // arrow keys move the 5250 cursor one position (in or out of a field)
      if (!inInput && !(e.target === el.main || e.target === document.body || (e.target && el.view.contains(e.target)))) return;
      e.preventDefault();
      var dr = k === 'ArrowUp' ? -1 : k === 'ArrowDown' ? 1 : 0;
      var dc = k === 'ArrowLeft' ? -1 : k === 'ArrowRight' ? 1 : 0;
      setCursor(S.cursor.row + dr, S.cursor.col + dc, true);
    }
  }
  function nextAfterCursor(list) {
    for (var i = 0; i < list.length; i++) {
      var p = list[i].post;
      if (p.row > S.cursor.row || (p.row === S.cursor.row && p.col >= S.cursor.col)) return list[i];
    }
    return list[0];
  }

  /** A click on the program's message line puts the cursor on it. */
  function onMessageClick() {
    // behind an open window the screen, and its message line, are out of reach
    if (!el.msg.hasAttribute('data-r') || S.busy || S.ended || (S.view && S.view.window)) return;
    if (document.activeElement && document.activeElement.tagName === 'INPUT') document.activeElement.blur();
    el.main.focus({ preventScroll: true });
    setCursor(Number(el.msg.getAttribute('data-r')), Number(el.msg.getAttribute('data-c')), false);
  }

  function onClick(e) {
    var t = e.target;
    if (!t || !el.view.contains(t)) return;
    if (t.tagName === 'INPUT' || t.closest('button')) return;
    var row = t.closest('[data-row-input]');
    if (row) {
      var x = S.inputs.find(function (i) { return i.idx === Number(row.getAttribute('data-row-input')); });
      if (x) { x.el.focus(); setCursorFromInput(x.el); return; }
    }
    var p = t.closest('[data-r]');
    if (p) {
      if (document.activeElement && document.activeElement.tagName === 'INPUT') document.activeElement.blur();
      el.main.focus({ preventScroll: true });
      setCursor(Number(p.getAttribute('data-r')), Number(p.getAttribute('data-c')), false);
    }
  }

  // ------------------------------------------------------------------ boot
  function loadScript(src) {
    return new Promise(function (resolve, reject) {
      var s = document.createElement('script');
      s.src = src;
      s.onload = function () { resolve(); };
      s.onerror = function () { reject(new Error('cannot load ' + src)); };
      document.body.appendChild(s);
    });
  }

  function inlineSprite() {
    return fetch('brand/icons/arco-icons.svg').then(function (r) { return r.ok ? r.text() : ''; }).then(function (svg) {
      if (!svg) return;
      var d = document.createElement('div');
      d.hidden = true;
      d.innerHTML = svg;
      document.body.insertBefore(d, document.body.firstChild);
    }).catch(function () {});
  }

  function boot() {
    el.app = document.getElementById('trk-app');
    el.main = document.getElementById('trk-main');
    el.view = document.getElementById('trk-view');
    el.msg = document.getElementById('trk-msg');
    el.fkeys = document.getElementById('trk-fkeys');
    el.title = document.getElementById('trk-title');
    el.sub = document.getElementById('trk-sub');
    el.clock = document.getElementById('trk-clock');
    el.clockValue = document.getElementById('trk-clock-value');
    el.cursor = document.getElementById('trk-cursor');
    document.getElementById('trk-st-pgm').textContent = program;
    document.getElementById('trk-st-lib').textContent = library || '';
    document.getElementById('trk-st-user').textContent = user || '';

    // motion: the OS setting, ?motion=reduce, or the header toggle (remembered)
    var mbtn = document.getElementById('trk-motion');
    var reduce = qs.get('motion') === 'reduce';
    try { if (!qs.get('motion') && localStorage.getItem('arco-trklog-motion') === 'reduce') reduce = true; } catch (e) { /* ignore */ }
    var applyMotion = function () {
      if (reduce) el.app.setAttribute('data-motion', 'reduce'); else el.app.removeAttribute('data-motion');
      mbtn.setAttribute('aria-pressed', reduce ? 'true' : 'false');
    };
    applyMotion();
    mbtn.addEventListener('click', function () {
      reduce = !reduce;
      try { localStorage.setItem('arco-trklog-motion', reduce ? 'reduce' : 'full'); } catch (e) { /* ignore */ }
      applyMotion();
    });

    // language
    var langBtns = el.app.querySelectorAll('.arco-lang button');
    var showLang = function () { langBtns.forEach(function (b) { b.setAttribute('aria-pressed', b.getAttribute('data-lang') === I18N.lang ? 'true' : 'false'); }); };
    langBtns.forEach(function (b) {
      b.addEventListener('mousedown', function (e) { e.preventDefault(); });
      b.addEventListener('click', function () { I18N.set(b.getAttribute('data-lang')); });
    });
    I18N.on(function () {
      showLang();
      // the same screen again in the other language: values typed so far stay
      if (S.view && !S.ended && !S.busy) {
        var typed = typedValues();
        var mdt = {};
        S.inputs.forEach(function (x) { if (x.mdt) mdt[x.idx] = true; });
        var cursor = S.cursor;
        var ae = document.activeElement;
        var focus = ae && ae.hasAttribute && ae.hasAttribute('data-idx')
          ? { idx: Number(ae.getAttribute('data-idx')), start: ae.selectionStart, end: ae.selectionEnd, dir: ae.selectionDirection || 'none' } : null;
        var origs = {};
        S.inputs.forEach(function (x) { origs[x.idx] = x.original; });
        S.replay = true;
        try { render(); } finally { S.replay = false; }
        S.inputs.forEach(function (x) {
          if (x.idx in origs) x.original = origs[x.idx];
          if (x.idx in typed) x.el.value = typed[x.idx];
          if (mdt[x.idx] || x.idx in typed) x.mdt = true;
        });
        setCursor(cursor.row, cursor.col, false);
        // the field being edited keeps its caret and selection
        var f = focus ? S.inputs.find(function (x) { return x.idx === focus.idx; }) : null;
        if (f) {
          S.progFocus = true;
          f.el.focus({ preventScroll: true });
          S.progFocus = false;
          try { f.el.setSelectionRange(focus.start, focus.end, focus.dir); } catch (e) { /* not a text field */ }
        } else {
          // the cursor was not in a field (an output field, the message line):
          // render() focused the field at the program's cursor, so give the
          // focus back to the screen, or the next keystroke would type into it
          var a = document.activeElement;
          if (a && a !== document.body && el.view.contains(a)) a.blur();
          el.main.focus({ preventScroll: true });
          markCursor();
        }
      } else I18N.apply(el.app);
    });
    showLang();

    document.addEventListener('keydown', onKey);
    el.view.addEventListener('click', onClick);
    el.msg.addEventListener('click', onMessageClick);
    window.addEventListener('pagehide', endSession);

    // which programs have branded views and a catalogue (nothing is requested that is not there)
    var known = api('api/ui/programs').catch(function () { return {}; });
    known.then(function (list) {
      var p = list[program] || {};
      S.catalogue = !!p.i18n;
      return Promise.all([inlineSprite(), I18N.init(program, { catalogue: S.catalogue })]).then(function () {
        I18N.apply(el.app);
        return p.views ? loadScript('views/' + program.toLowerCase() + '.js').catch(function () { return null; }) : null;
      });
    }).then(function () {
      S.mod = programs[program] || null;
      return S.mod && S.mod.ready ? S.mod.ready.catch(function () { S.mod = null; }) : null;
    }).then(function () {
      start();
    });
  }

  window.ArcoShell = {
    boot: boot,
    register: function (name, mod) { programs[String(name).toUpperCase()] = mod; },
    loadScript: loadScript,
    h: h,
    icon: icon,
    AID: AID,
    /** Read-only state for tests and diagnostics. */
    get state() {
      return {
        session: S.session, pending: S.view && S.view.pending, cursor: S.cursor, busy: S.busy, ended: S.ended, posts: S.posts.slice(), gen: S.gen,
        // the input fields as the next post would see them: value and 5250 modified tag
        fields: S.inputs.map(function (x) { return { idx: x.idx, value: x.el.value, mdt: !!x.mdt }; }),
      };
    },
  };
}());
