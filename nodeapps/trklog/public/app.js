/*
 * Browser view of the Node.js edition: a plain 24x80 5250 terminal.
 *
 * It only talks to the API, exactly like the parity harness does:
 *   POST api/5250/start  {"program":"TLLOADR","library":"<lib>","user":"<usrprf>"}
 *   POST api/5250/<id>/put   "crow=..&ccol=..&aid=..&<idx>=<value>"
 *   POST api/5250/<id>/end
 * and draws the screen JSON (Genie's "5250" shape).  Like a real terminal it
 * sends only the input fields the user changed.
 *
 * When the program ends (F3) the page tells its parent window
 * ({type:'trklog:ended'}) so the IBM i launcher (TLLOADND) can go back to
 * the menu.  Every load starts a new session; leaving the page ends it.
 */
(function () {
  'use strict';

  var ROWS = 24;
  var COLS = 80;
  var AID = { Enter: 241, PageUp: 244, PageDown: 245, Help: 243, Print: 246, Clear: 189 };
  for (var n = 1; n <= 12; n++) AID['F' + n] = 48 + n;
  for (var m = 13; m <= 24; m++) AID['F' + m] = 164 + m;

  var qs = new URLSearchParams(location.search);
  var program = (qs.get('program') || 'TLLOADR').toUpperCase();
  var library = (qs.get('library') || '').trim().toUpperCase();
  var user = (qs.get('user') || '').trim().toUpperCase();   // job user profile (TLLOADND: PSDS)
  var embedded = window.parent && window.parent !== window;
  // served at /plain/ (the branded UI owns /): the API is one level up
  var API = /\/plain\/(index\.html)?$/.test(location.pathname) ? '../api/' : 'api/';

  var el = {
    screen: document.getElementById('screen'),
    status: document.getElementById('status'),
    keys: document.getElementById('keys'),
  };

  var session = null;
  var current = null;     // last screen JSON
  var inputs = [];        // [{el, idx, part, size, row, col, original}]
  var cursor = { row: 1, col: 1 };
  var busy = false;
  var ended = false;

  // ---------------------------------------------------------------- API
  function api(path, body, raw) {
    return fetch(path, {
      method: 'POST',
      headers: { 'Content-Type': raw ? 'text/plain' : 'application/json' },
      body: raw ? body : JSON.stringify(body || {}),
      cache: 'no-store',
    }).then(function (r) {
      return r.json().then(function (j) {
        if (!r.ok) throw new Error(j && j.error ? (j.error.message || j.error) : 'HTTP ' + r.status);
        return j;
      });
    });
  }

  function start() {
    ended = false;
    setStatus('Avvio di ' + program + '...');
    var body = { program: program };
    if (library) body.library = library;
    if (user) body.user = user;
    busy = true;
    api(API + '5250/start', body).then(function (r) {
      session = r.session;
      busy = false;
      show(r);
    }).catch(function (e) {
      busy = false;
      setStatus('Avvio non riuscito: ' + e.message);
      showRestart();
    });
  }

  function send(aid) {
    if (busy || ended || !session || !current) return;
    var post = buildPost(aid);
    busy = true;
    api(API + '5250/' + session + '/put', post, true).then(function (r) {
      busy = false;
      show(r);
    }).catch(function (e) {
      busy = false;
      setStatus('Errore: ' + e.message);
    });
  }

  function endSession() {
    if (!session || ended) return;
    var url = API + '5250/' + session + '/end';
    session = null;
    try {
      if (navigator.sendBeacon) { navigator.sendBeacon(url, ''); return; }
    } catch (e) { /* fall through */ }
    fetch(url, { method: 'POST', keepalive: true }).catch(function () {});
  }

  // ------------------------------------------------------------- screen
  function show(r) {
    if (r.ended || !r.screen) {
      ended = true;
      current = null;
      inputs = [];
      el.screen.innerHTML = '';
      var msg = r.error && r.error.message ? r.error.message : '';
      setStatus('Programma terminato.' + (msg ? '  ' + msg : ''), true);
      session = null;
      if (embedded) {
        try { window.parent.postMessage({ type: 'trklog:ended', program: program, error: msg || null }, '*'); } catch (e) { /* no parent */ }
      }
      showRestart();
      return;
    }
    current = r.screen;
    draw(current);
    setStatus(current.error || '');
  }

  /** 5250 attribute byte (hex) -> CSS classes */
  function attrClasses(hex) {
    var a = parseInt(hex, 16);
    if (isNaN(a) || a < 0x20 || a > 0x3f) return 'a-green';
    if ((a & 0x07) === 0x07) return 'a-nd';
    var group = a & 0x18;      // 20, 28, 30, 38
    var alt = (a & 0x02) !== 0;
    var color = group === 0x00 ? (alt ? 'a-white' : 'a-green')
      : group === 0x08 ? 'a-red'
      : group === 0x10 ? (alt ? 'a-yellow' : 'a-turquoise')
      : (alt ? 'a-blue' : 'a-pink');
    var cls = [color];
    if (a & 0x01) cls.push('a-ri');
    if (a & 0x04) cls.push('a-ul');
    return cls.join(' ');
  }

  /** absolute position of a field of layer li */
  function absPos(screen, li, f) {
    if (li === 0) return { row: f.row, col: f.col };
    var l = screen.layers[li];
    return { row: l.row + f.row, col: l.col + 1 + f.col };
  }

  function draw(s) {
    var cells = [];
    for (var r = 0; r < ROWS; r++) {
      var line = s.buffer[r] || '';
      var row = [];
      for (var c = 0; c < COLS; c++) row.push({ ch: line.charAt(c) || ' ', cls: 'a-green', fkey: null });
      cells.push(row);
    }
    // colours from the fields of every layer (top layer last)
    s.layers.forEach(function (layer, li) {
      layer.fields.forEach(function (f) {
        if (f.type === 'I') return;
        var p = absPos(s, li, f);
        var cls = attrClasses(f.attr);
        for (var i = 0; i < f.size; i++) {
          var rr = p.row - 1;
          var cc = p.col - 1 + i;
          if (rr >= 0 && rr < ROWS && cc >= 0 && cc < COLS) cells[rr][cc].cls = cls;
        }
      });
    });
    // The input fields of the top layer are drawn once, by their <input>
    // elements (placeInputs): their cells stay blank underneath, or a
    // cleared or overtyped field would still show its old characters.
    var top = s.layers.length - 1;
    s.layers[top].fields.forEach(function (f) {
      if (f.type !== 'I') return;
      var p = absPos(s, top, f);
      for (var i = 0; i < f.size; i++) {
        var rr = p.row - 1;
        var cc = p.col - 1 + i;
        if (rr >= 0 && rr < ROWS && cc >= 0 && cc < COLS) cells[rr][cc].ch = ' ';
      }
    });
    // F-key labels ("F3=Fine") are clickable
    for (var fr = 0; fr < ROWS; fr++) {
      var text = cells[fr].map(function (x) { return x.ch; }).join('');
      var re = /\bF(\d{1,2})=\S+/g;
      var mt;
      while ((mt = re.exec(text))) {
        var k = Number(mt[1]);
        if (k < 1 || k > 24) continue;
        for (var j = mt.index; j < mt.index + mt[0].length; j++) cells[fr][j].fkey = 'F' + k;
      }
    }
    var html = [];
    for (var hr = 0; hr < ROWS; hr++) {
      html.push('<div class="t5250-row" style="top:calc(8px + ' + hr + ' * var(--cell-h))">');
      var run = null;
      for (var hc = 0; hc <= COLS; hc++) {
        var cell = cells[hr][hc];
        var key = cell ? cell.cls + '|' + (cell.fkey || '') : null;
        if (run && run.key !== key) {
          var t = esc(run.text);
          var cls = run.cls + (run.fkey ? ' fkey' : '');
          html.push('<span class="' + cls + '"' + (run.fkey ? ' data-fkey="' + run.fkey + '"' : '') + '>' +
            (run.cls.indexOf('a-ri') >= 0 ? '<i>' + t + '</i>' : t) + '</span>');
          run = null;
        }
        if (!cell) break;
        if (!run) run = { key: key, cls: cell.cls, fkey: cell.fkey, text: '' };
        run.text += cell.ch;
      }
      html.push('</div>');
    }
    el.screen.innerHTML = html.join('');
    placeInputs(s);
    placeCursor(s);
  }

  function esc(t) {
    return t.replace(/[&<>"]/g, function (ch) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[ch]; });
  }

  function placeInputs(s) {
    inputs = [];
    var li = s.layers.length - 1;
    var layer = s.layers[li];
    var parts = {};
    layer.fields.forEach(function (f) {
      if (f.type !== 'I') return;
      var p = absPos(s, li, f);
      var input = document.createElement('input');
      input.type = 'text';
      input.className = 't5250-input ' + attrClasses(f.attr) + (f.monocase ? ' mono' : '');
      input.maxLength = f.size;
      input.spellcheck = false;
      input.autocomplete = 'off';
      input.value = f.data || '';
      input.style.left = 'calc(10px + ' + (p.col - 1) + ' * var(--cell-w))';
      input.style.top = 'calc(8px + ' + (p.row - 1) + ' * var(--cell-h))';
      input.style.width = 'calc(' + f.size + ' * var(--cell-w))';
      input.setAttribute('aria-label', 'Campo ' + p.row + ',' + p.col);
      el.screen.appendChild(input);
      var part = parts[f.idx] = (parts[f.idx] || 0) + 1;
      var rec = { el: input, idx: f.idx, part: part, size: f.size, row: p.row, col: p.col, mono: !!f.monocase };
      input.addEventListener('focus', function () { cursor = { row: rec.row, col: rec.col + (input.selectionStart || 0) }; hideCursor(); });
      input.addEventListener('keyup', function () { cursor = { row: rec.row, col: rec.col + Math.min(input.selectionStart || 0, rec.size - 1) }; });
      input.addEventListener('click', function () { cursor = { row: rec.row, col: rec.col + Math.min(input.selectionStart || 0, rec.size - 1) }; });
      inputs.push(rec);
    });
    inputs.forEach(function (x) { x.original = x.el.value; });
  }

  /** The screen cursor: relative to the window in a window layer. */
  function placeCursor(s) {
    var li = s.layers.length - 1;
    var c = s.cursor || { row: 1, col: 1 };
    var abs = li > 0 ? { row: s.layers[li].row + c.row, col: s.layers[li].col + 1 + c.col } : { row: c.row, col: c.col };
    cursor = abs;
    var target = null;
    inputs.forEach(function (x) {
      if (!target && x.row === abs.row && abs.col >= x.col && abs.col < x.col + x.size) target = x;
    });
    if (target) {
      target.el.focus({ preventScroll: true });
      var off = abs.col - target.col;
      try { target.el.setSelectionRange(off, off); } catch (e) { /* not a text field */ }
      cursor = abs;
    } else {
      if (document.activeElement && document.activeElement.blur) document.activeElement.blur();
      showCursor(abs);
    }
  }

  function showCursor(p) {
    hideCursor();
    var d = document.createElement('div');
    d.className = 't5250-cursor';
    d.id = 'cursor';
    d.style.left = 'calc(10px + ' + (p.col - 1) + ' * var(--cell-w))';
    d.style.top = 'calc(8px + ' + (p.row - 1) + ' * var(--cell-h))';
    el.screen.appendChild(d);
  }
  function hideCursor() { var d = document.getElementById('cursor'); if (d) d.remove(); }

  /** Genie POST string: changed fields only (modified data tag), cursor, AID. */
  function buildPost(aid) {
    var byIdx = {};
    inputs.forEach(function (x) { (byIdx[x.idx] = byIdx[x.idx] || []).push(x); });
    var parts = [];
    Object.keys(byIdx).forEach(function (idx) {
      var list = byIdx[idx];
      var changed = list.some(function (x) { return x.el.value !== x.original; });
      if (!changed) return;
      var value = list.map(function (x, i) {
        var v = x.mono ? x.el.value.toUpperCase() : x.el.value;
        return i < list.length - 1 ? v.padEnd(x.size, ' ') : v;
      }).join('').replace(/\s+$/, '');
      parts.push(idx + '=' + encodeURIComponent(value));
    });
    parts.push('crow=' + cursor.row, 'ccol=' + cursor.col, 'aid=' + aid);
    return parts.join('&');
  }

  // ------------------------------------------------------------- input
  function setStatus(text, isEnd) {
    el.status.textContent = text || '';
    el.status.className = 't5250-status' + (isEnd ? ' ended' : '');
  }

  function showRestart() {
    el.keys.innerHTML = '';
    if (embedded) return;
    var b = document.createElement('button');
    b.type = 'button';
    b.textContent = 'Riavvia ' + program;
    b.onclick = function () { buildKeys(); start(); };
    el.keys.appendChild(b);
  }

  function buildKeys() {
    el.keys.innerHTML = '';
    ['Enter', 'F1', 'F2', 'F3', 'F4', 'F5', 'F6', 'F7', 'F8', 'F9', 'F10', 'F11', 'F12', 'PageUp', 'PageDown'].forEach(function (k) {
      var b = document.createElement('button');
      b.type = 'button';
      b.textContent = k === 'Enter' ? 'Invio' : k === 'PageUp' ? 'Pag Su' : k === 'PageDown' ? 'Pag Giù' : k;
      b.addEventListener('mousedown', function (e) { e.preventDefault(); }); // keep the field focus / cursor
      b.addEventListener('click', function () { send(AID[k]); });
      el.keys.appendChild(b);
    });
  }

  document.addEventListener('keydown', function (e) {
    var name = e.key;
    if (/^F\d{1,2}$/.test(name)) {
      var num = Number(name.slice(1)) + (e.shiftKey ? 12 : 0);
      if (num >= 1 && num <= 24) { e.preventDefault(); send(AID['F' + num]); }
      return;
    }
    if (name === 'Enter') { e.preventDefault(); send(AID.Enter); return; }
    if (name === 'PageUp' || name === 'PageDown') { e.preventDefault(); send(AID[name]); }
  });

  el.screen.addEventListener('click', function (e) {
    var fk = e.target.closest && e.target.closest('[data-fkey]');
    if (fk) { send(AID[fk.getAttribute('data-fkey')]); return; }
    if (e.target.tagName === 'INPUT') return;
    var box = el.screen.getBoundingClientRect();
    var probe = document.createElement('span');
    probe.textContent = 'MMMMMMMMMM';
    probe.style.visibility = 'hidden';
    probe.style.position = 'absolute';
    el.screen.appendChild(probe);
    var cw = probe.getBoundingClientRect().width / 10;
    probe.remove();
    var firstRow = el.screen.querySelector('.t5250-row');
    var ch = firstRow ? firstRow.getBoundingClientRect().height : 23;
    var col = Math.floor((e.clientX - box.left - 10) / cw) + 1;
    var row = Math.floor((e.clientY - box.top - 8) / ch) + 1;
    if (row >= 1 && row <= ROWS && col >= 1 && col <= COLS) { cursor = { row: row, col: col }; showCursor(cursor); }
  });

  window.addEventListener('pagehide', endSession);

  buildKeys();
  start();
}());
