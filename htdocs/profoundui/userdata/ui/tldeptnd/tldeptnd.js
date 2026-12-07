/*
 * TLDEPTND - launcher of the Departure Schedule Board, Node.js edition
 * (cfdemo menu option 15). Page script of display file TLDEPTND.
 *
 * Embeds the Node.js edition of TLDEPTR (nodeapps/trklog, port 8472) in an
 * iframe.  The Node.js server runs in the CoderFlow task container, which a
 * browser reaches through the task proxy:
 *     /tasks/<task id>/vscode/proxy/<port>/
 * The task id is taken from this page's own path, so nothing is hard-coded.
 * Outside a CoderFlow task page the server is expected on the same host at
 * the same port.  The same rules as the Load Builder's launcher (TLLOADND,
 * tlloadnd/launch.js):
 *
 * Flow: health check -> iframe (a new session on every load, data library
 * and the signed-on user profile from the screen) -> when the Node.js
 * program ends it posts {type:'trklog:ended', error} and the launcher sends
 * action EXIT with the error text (if any) in ERRMSG, so TLDEPTND ends and
 * the menu comes back, showing the error on its message line.  If the
 * server does not answer, the page says why and how to start it, with
 * Riprova (Retry) and Torna al menu (Back to menu).  Leaving drops the
 * iframe first, which ends the Node.js session.
 *
 * Profound UI loads this file once and renders the template on every
 * display, so the page is set up per render (MutationObserver), handlers
 * are inline attributes calling the window functions below, and a newer
 * copy of this file replaces an older one instead of registering once.
 */
(function () {
  'use strict';

  var PORT = 8472;
  var PROGRAM = 'TLDEPTR';
  var HEALTH_TIMEOUT_MS = 6000;
  var VERSION = 2;

  function baseUrl() {
    var m = /^(.*?\/tasks\/[^/]+)\//.exec(window.location.pathname);
    if (m) return m[1] + '/vscode/proxy/' + PORT + '/';
    return window.location.protocol + '//' + window.location.hostname + ':' + PORT + '/';
  }

  function $(root, id) { return root.querySelector('#' + id); }

  function currentRoot() {
    var all = document.querySelectorAll('#tdn-root');
    return all.length ? all[all.length - 1] : null;
  }

  function show(root, which) {
    $(root, 'tdn-check').hidden = which !== 'check';
    $(root, 'tdn-down').hidden = which !== 'down';
    $(root, 'tdn-app').hidden = which !== 'app';
  }

  function dropFrame(root) {
    // unloading the Node.js page ends its session
    var frame = root ? $(root, 'tdn-app') : null;
    if (frame) { frame.removeAttribute('src'); frame.src = 'about:blank'; }
  }

  function exit(error) {
    dropFrame(currentRoot());
    // the text as the program gave it (the menu shows it as it would show
    // the RPG's own message); only line breaks become blanks
    var text = typeof error === 'string' ? error.replace(/[\r\n\t]/g, ' ').trim().slice(0, 256) : '';
    if (window.pui && typeof window.pui.submit === 'function') { window.pui.submit({ action: 'EXIT', errmsg: text }); }
  }

  function fail(root, why) {
    dropFrame(root);
    $(root, 'tdn-why').textContent = why ? 'Dettaglio / Detail: ' + why : '';
    $(root, 'tdn-url').textContent = baseUrl();
    show(root, 'down');
  }

  function load(root) {
    var frame = $(root, 'tdn-app');
    var lib = (root.getAttribute('data-lib') || '').trim();
    var user = (root.getAttribute('data-user') || '').trim();
    frame.src = baseUrl() + '?program=' + PROGRAM + (lib ? '&library=' + encodeURIComponent(lib) : '') +
      (user ? '&user=' + encodeURIComponent(user) : '') + '&t=' + Date.now();
    frame.onload = function () { try { frame.focus(); } catch (e) { /* cross-origin */ } };
    show(root, 'app');
  }

  function check(root) {
    dropFrame(root);
    show(root, 'check');
    var ctl = typeof AbortController === 'function' ? new AbortController() : null;
    var timer = setTimeout(function () { if (ctl) { ctl.abort(); } }, HEALTH_TIMEOUT_MS);
    fetch(baseUrl() + 'api/health', { cache: 'no-store', credentials: 'same-origin', signal: ctl ? ctl.signal : undefined })
      .then(function (r) {
        if (!r.ok) { throw new Error('HTTP ' + r.status); }
        return r.json();
      })
      .then(function (j) {
        clearTimeout(timer);
        if (!root.isConnected) { return; }
        if (!j || j.ok !== true || j.app !== 'trklog-node') { throw new Error('risposta inattesa / unexpected answer'); }
        load(root);
      })
      .catch(function (e) {
        clearTimeout(timer);
        if (!root.isConnected) { return; }
        fail(root, e && e.name === 'AbortError'
          ? 'nessuna risposta entro ' + (HEALTH_TIMEOUT_MS / 1000) + ' s / no answer within ' + (HEALTH_TIMEOUT_MS / 1000) + ' s'
          : (e && e.message) || String(e));
      });
  }

  // ---- window functions called by the template's inline handlers ----
  window.tdnExit = function () { exit(''); };
  window.tdnRetry = function () {
    var root = currentRoot();
    if (root) { check(root); }
  };

  // ---- end of the Node.js program (F3 in it, or an error) ----
  if (window.__tdnOnMessage) { window.removeEventListener('message', window.__tdnOnMessage); }
  window.__tdnOnMessage = function (e) {
    var root = currentRoot();
    var frame = root ? $(root, 'tdn-app') : null;
    if (!frame || e.source !== frame.contentWindow) { return; }
    if (e.data && e.data.type === 'trklog:ended') { exit(e.data.error || ''); }
  };
  window.addEventListener('message', window.__tdnOnMessage);

  // ---- per render set-up ----
  function boot(root) {
    root.setAttribute('data-booted', String(VERSION));
    // Enter typed on the launcher chrome must not submit the screen (that
    // would redisplay it and restart the board); keys typed in the frame
    // never reach this document anyway.
    root.addEventListener('keydown', function (e) {
      if (e.key === 'Enter') { e.stopPropagation(); }
    });
    // Profound UI focuses the first control after a render; keep the page at the top.
    try { root.focus({ preventScroll: true }); } catch (err) { /* old browsers */ }
    check(root);
  }

  function scan() {
    var roots = document.querySelectorAll('#tdn-root:not([data-booted])');
    for (var i = 0; i < roots.length; i++) { boot(roots[i]); }
  }

  if (window.__tdnObserver) { window.__tdnObserver.disconnect(); }
  window.__tdnObserver = new MutationObserver(scan);
  window.__tdnObserver.observe(document.documentElement, { childList: true, subtree: true });
  scan();
})();
