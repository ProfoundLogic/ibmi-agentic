/*
 * TLLOADND launcher screen JavaScript.
 *
 * Embeds the Node.js edition of TLLOADR (nodeapps/trklog, port 8472) in an
 * iframe.  The Node.js server runs in the CoderFlow task container, which a
 * browser reaches through the task proxy:
 *     /tasks/<task id>/vscode/proxy/<port>/
 * The task id is taken from this page's own path, so nothing is hard-coded.
 * Outside a CoderFlow task page the server is expected on the same host at
 * the same port.
 *
 * Flow: health check -> iframe (a new session on every load, data library
 * and the signed-on user profile from the screen) -> when the Node.js
 * program ends it posts {type:'trklog:ended', error} and the launcher sends
 * action EXIT with the error text (if any) in ERRMSG, so TLLOADND ends and
 * the menu comes back, showing the error on its message line.  If the server does not answer, a message
 * says how to start it, with Retry and Back to menu.
 *
 * Profound UI runs this file before the template is rendered, so the code
 * waits for #tlnd-root, and the handlers are global functions called from
 * inline attributes.  Each display replaces the previous handlers (no
 * "already registered" guards).
 */
(function () {
  'use strict';

  var PORT = 8472;
  var HEALTH_TIMEOUT_MS = 6000;

  function baseUrl() {
    var m = /^(.*?\/tasks\/[^/]+)\//.exec(window.location.pathname);
    if (m) return m[1] + '/vscode/proxy/' + PORT + '/';
    return window.location.protocol + '//' + window.location.hostname + ':' + PORT + '/';
  }

  function $(id) { return document.getElementById(id); }

  function setMessage(html, isError) {
    var msg = $('tlnd-msg');
    if (!msg) return;
    msg.innerHTML = html;
    msg.className = 'tlnd-msg' + (isError ? ' tlnd-error' : '');
    msg.style.display = html ? '' : 'none';
    var actions = $('tlnd-actions');
    if (actions) actions.style.display = isError ? '' : 'none';
  }

  function frameEl() {
    var holder = $('tlnd-frame');
    return holder ? holder.querySelector('iframe') : null;
  }

  function dropFrame() {
    // removing the iframe unloads the Node.js page, which ends its session
    var f = frameEl();
    if (f && f.parentNode) f.parentNode.removeChild(f);
  }

  function exit(error) {
    dropFrame();
    // the text as the program gave it (the menu shows it as it would show
    // the RPG's own message); only line breaks become blanks
    var text = typeof error === 'string' ? error.replace(/[\r\n\t]/g, ' ').trim().slice(0, 256) : '';
    if (window.pui && typeof window.pui.submit === 'function') window.pui.submit({ action: 'EXIT', errmsg: text });
  }

  function esc(t) {
    return String(t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; });
  }

  function fail(reason) {
    dropFrame();
    setMessage(
      'Il server Node.js del Load Builder non risponde su ' + esc(baseUrl()) + '.<br>' +
      'Avviarlo nel container del task con <code>nodeapps/trklog/start.sh</code> e premere <b>Riprova</b>.' +
      (reason ? '<br><small>Dettaglio: ' + esc(reason) + '</small>' : ''),
      true
    );
  }

  function load(lib, user) {
    var holder = $('tlnd-frame');
    if (!holder) return;
    dropFrame();
    var f = document.createElement('iframe');
    f.title = 'TLLOADR - Node.js';
    f.src = baseUrl() + '?program=TLLOADR' + (lib ? '&library=' + encodeURIComponent(lib) : '') +
      (user ? '&user=' + encodeURIComponent(user) : '') + '&t=' + Date.now();
    f.addEventListener('load', function () { try { f.focus(); } catch (e) { /* cross-origin */ } });
    holder.appendChild(f);
    setMessage('', false);
  }

  function check() {
    var root = $('tlnd-root');
    if (!root) return;
    var lib = (root.getAttribute('data-lib') || '').trim();
    var user = (root.getAttribute('data-user') || '').trim();
    setMessage('Connessione al server Node.js...', false);
    var ctl = window.AbortController ? new AbortController() : null;
    var timer = setTimeout(function () { if (ctl) ctl.abort(); }, HEALTH_TIMEOUT_MS);
    fetch(baseUrl() + 'api/health', { cache: 'no-store', credentials: 'same-origin', signal: ctl ? ctl.signal : undefined })
      .then(function (r) {
        if (!r.ok) throw new Error('HTTP ' + r.status);
        return r.json();
      })
      .then(function (j) {
        clearTimeout(timer);
        if (!j || j.ok !== true || j.app !== 'trklog-node') throw new Error('risposta inattesa');
        load(lib, user);
      })
      .catch(function (e) {
        clearTimeout(timer);
        fail(e && e.name === 'AbortError' ? 'nessuna risposta entro ' + (HEALTH_TIMEOUT_MS / 1000) + ' s' : (e && e.message) || String(e));
      });
  }

  // globals for the inline handlers of the template (replaced on every display)
  window.tlndExit = function () { exit(''); };
  window.tlndRetry = check;

  // the Node.js page tells us when the program has ended (F3)
  if (window.tlndOnMessage) window.removeEventListener('message', window.tlndOnMessage);
  window.tlndOnMessage = function (e) {
    var f = frameEl();
    if (!f || e.source !== f.contentWindow) return;
    if (e.data && e.data.type === 'trklog:ended') exit(e.data.error || '');
  };
  window.addEventListener('message', window.tlndOnMessage);

  // wait for the freshly rendered template (a previous display's root may
  // still be in the page when this runs), then boot it once
  var tries = 0;
  (function boot() {
    var root = $('tlnd-root');
    if (root && !root.getAttribute('data-booted')) {
      root.setAttribute('data-booted', '1');
      check();
      return;
    }
    if (++tries > 400) return; // 10 seconds
    setTimeout(boot, 25);
  }());
}());
