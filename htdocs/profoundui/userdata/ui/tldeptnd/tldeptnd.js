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
 * Height: the frame fills the browser window from its own top edge down
 * to the bottom of the window (at least MIN_HEIGHT), so the page around it
 * never scrolls.  fit() measures the frame's top with every scroller at
 * the top and sets its height in px (no position:fixed, no vh: the Genie
 * skins own the page).  Space the skin keeps below the screen (Classic's
 * body margin) is taken back first, with a negative bottom margin on the
 * root, so that the page never overflows for a moment (a page scrollbar
 * would wrap the heading); the top is measured again until it stays put;
 * whatever still overflows comes off the frame.  fit() runs when a panel
 * or the frame shows, on window resize (dev tools opening or closing
 * included) and when the root changes size.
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
  var VERSION = 3;
  var MIN_HEIGHT = 480;      // frame height in a very small window
  var MAX_TAKE_BACK = 64;    // px below the screen the root may take back
  var MAX_PASSES = 4;        // fit() passes until the frame's top stays put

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
    fit(root);
  }

  // ---- height: from the frame's top edge to the bottom of the window ----

  // elements that scroll the page around the board: the root and its
  // ancestors with overflow auto/scroll (pls: the Genie container) and the
  // document itself unless the skin has turned its scrolling off
  function scrollers(el) {
    var list = [];
    for (var e = el; e && e !== document.body && e !== document.documentElement; e = e.parentElement) {
      var oy = window.getComputedStyle(e).overflowY;
      if (oy === 'auto' || oy === 'scroll') { list.push(e); }
    }
    if (pageScrolls()) { list.push(document.scrollingElement || document.documentElement); }
    return list;
  }

  // does the document itself scroll (Classic), or has the skin turned that off (pls)?
  function pageScrolls() {
    var html = window.getComputedStyle(document.documentElement).overflowY;
    var view = html === 'visible' ? window.getComputedStyle(document.body).overflowY : html;
    return view !== 'hidden' && view !== 'clip';
  }

  // the space the page keeps below the frame (Classic: the body's bottom
  // margin, #5250's padding), measured from the boxes, so that it can be
  // taken back before the frame grows into it; the frame's height does not
  // change it
  function trailing(frame) {
    return document.documentElement.getBoundingClientRect().bottom - frame.getBoundingClientRect().bottom;
  }

  function overflowOf(list) {
    var most = 0;
    for (var i = 0; i < list.length; i++) { most = Math.max(most, list[i].scrollHeight - list[i].clientHeight); }
    return most;
  }

  // top of the frame in page coordinates, as if nothing were scrolled
  function frameTop(frame) {
    var top = frame.getBoundingClientRect().top;
    for (var e = frame.parentElement; e && e !== document.body && e !== document.documentElement; e = e.parentElement) { top += e.scrollTop; }
    return top + (window.pageYOffset || 0);
  }

  function fit(root) {
    if (!root || !root.isConnected) { return; }
    var frame = $(root, 'tdn-app');
    if (!frame || frame.hidden) { root.style.marginBottom = ''; return; }
    var list = scrollers(root);
    var page = pageScrolls();
    var margin = parseFloat(root.style.marginBottom) || 0;
    var top = frameTop(frame);
    var h = MIN_HEIGHT;
    // The page must never overflow, not even for a moment: a page scrollbar
    // narrows the page, which can wrap the heading and move the frame down
    // (and the scrollbar goes again once it has moved).  So the space below
    // the frame is taken back first, then the frame gets its height, then its
    // top is measured again; a scrollbar that came or went anyway moves the
    // top, and the next pass sizes from the new top.
    for (var pass = 0; pass < MAX_PASSES; pass++) {
      if (page) {
        margin = Math.max(-MAX_TAKE_BACK, Math.min(0, Math.round(margin - trailing(frame))));
        root.style.marginBottom = margin ? margin + 'px' : '';
      }
      h = Math.max(MIN_HEIGHT, Math.floor(window.innerHeight - top));
      frame.style.height = h + 'px';
      var now = frameTop(frame);
      if (Math.abs(now - top) < 0.5) { break; }
      top = now;
    }
    // whatever still overflows (beyond the part of a minimum-height frame
    // that is below the window, which scrolls) comes off the frame
    var below = Math.max(0, Math.ceil(top + h - window.innerHeight));
    var extra = overflowOf(list) - below;
    if (extra > 0 && h > MIN_HEIGHT) { frame.style.height = Math.max(MIN_HEIGHT, h - extra) + 'px'; }
  }

  var fitQueued = false;
  function scheduleFit() {
    if (fitQueued) { return; }
    fitQueued = true;
    window.requestAnimationFrame(function () { fitQueued = false; fit(currentRoot()); });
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

  // ---- window resize (dev tools opening or closing too); the skin may lay
  // itself out after this handler, so fit once more a moment later ----
  if (window.__tdnOnResize) { window.removeEventListener('resize', window.__tdnOnResize); }
  window.__tdnOnResize = function () { scheduleFit(); setTimeout(scheduleFit, 150); };
  window.addEventListener('resize', window.__tdnOnResize);
  window.tdnFit = scheduleFit;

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
    // the heading wrapping, a panel changing: the root changes size
    if (window.__tdnSizeObserver) { window.__tdnSizeObserver.disconnect(); }
    if (window.ResizeObserver) {
      window.__tdnSizeObserver = new ResizeObserver(scheduleFit);
      window.__tdnSizeObserver.observe(root);
    }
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
