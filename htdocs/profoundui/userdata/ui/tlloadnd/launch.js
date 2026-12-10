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
 * Height: the iframe fills the browser window from its own top edge down
 * to the bottom of the window (at least MIN_HEIGHT), so the launcher bar
 * stays on top and the page itself never scrolls.  fit() measures the
 * iframe's top with every scroller at the top and sets its height in px
 * (no position:fixed, no vh: the Genie skins own the page).  Space the
 * skin keeps below the screen (Classic's body margin) is taken back first,
 * with a negative bottom margin on #tlnd-root, so that the page never
 * overflows for a moment (a page scrollbar would wrap the heading); the top
 * is measured again until it stays put; whatever still overflows comes off
 * the iframe.  fit() runs when the iframe is added, when the message or
 * the Retry panel shows or hides, on window resize (dev tools opening or
 * closing included) and when the launcher root changes size.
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
  var MIN_HEIGHT = 480;      // iframe height in a very small window
  var MAX_TAKE_BACK = 64;    // px below the screen the root may take back
  var MAX_PASSES = 4;        // fit() passes until the iframe's top stays put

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
    scheduleFit();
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
    fit();
  }

  // ---- height: from the iframe's top edge to the bottom of the window ----

  // elements that scroll the page around the launcher: the root and its
  // ancestors with overflow auto/scroll (pls: the Genie container) and the document itself
  // unless the skin has turned its scrolling off
  function scrollers(el) {
    var list = [];
    for (var e = el; e && e !== document.body && e !== document.documentElement; e = e.parentElement) {
      var oy = window.getComputedStyle(e).overflowY;
      if (oy === 'auto' || oy === 'scroll') list.push(e);
    }
    if (pageScrolls()) list.push(document.scrollingElement || document.documentElement);
    return list;
  }

  // does the document itself scroll (Classic), or has the skin turned that off (pls)?
  function pageScrolls() {
    var html = window.getComputedStyle(document.documentElement).overflowY;
    var view = html === 'visible' ? window.getComputedStyle(document.body).overflowY : html;
    return view !== 'hidden' && view !== 'clip';
  }

  // the space the page keeps below the iframe (Classic: the body's bottom
  // margin, #5250's padding), measured from the boxes, so that it can be
  // taken back before the iframe grows into it; the iframe's height does not
  // change it
  function trailing(f) {
    return document.documentElement.getBoundingClientRect().bottom - f.getBoundingClientRect().bottom;
  }

  function overflowOf(list) {
    var most = 0;
    for (var i = 0; i < list.length; i++) most = Math.max(most, list[i].scrollHeight - list[i].clientHeight);
    return most;
  }

  // top of the iframe in page coordinates, as if nothing were scrolled
  function frameTop(f) {
    var top = f.getBoundingClientRect().top;
    for (var e = f.parentElement; e && e !== document.body && e !== document.documentElement; e = e.parentElement) top += e.scrollTop;
    return top + (window.pageYOffset || 0);
  }

  function fit() {
    var root = $('tlnd-root');
    if (!root) return;
    var f = frameEl();
    if (!f) { root.style.marginBottom = ''; return; }
    var list = scrollers(root);
    var page = pageScrolls();
    var margin = parseFloat(root.style.marginBottom) || 0;
    var top = frameTop(f);
    var h = MIN_HEIGHT;
    // The page must never overflow, not even for a moment: a page scrollbar
    // narrows the page, which can wrap the launcher heading and move the
    // iframe down (and the scrollbar goes again once it has moved).  So the
    // space below the iframe is taken back first, then the iframe gets its
    // height, then its top is measured again; a scrollbar that came or went
    // anyway moves the top, and the next pass sizes from the new top.
    for (var pass = 0; pass < MAX_PASSES; pass++) {
      if (page) {
        margin = Math.max(-MAX_TAKE_BACK, Math.min(0, Math.round(margin - trailing(f))));
        root.style.marginBottom = margin ? margin + 'px' : '';
      }
      h = Math.max(MIN_HEIGHT, Math.floor(window.innerHeight - top));
      f.style.height = h + 'px';
      var now = frameTop(f);
      if (Math.abs(now - top) < 0.5) break;
      top = now;
    }
    // whatever still overflows (beyond the part of a minimum-height iframe
    // that is below the window, which scrolls) comes off the iframe
    var below = Math.max(0, Math.ceil(top + h - window.innerHeight));
    var extra = overflowOf(list) - below;
    if (extra > 0 && h > MIN_HEIGHT) f.style.height = Math.max(MIN_HEIGHT, h - extra) + 'px';
  }

  var fitQueued = false;
  function scheduleFit() {
    if (fitQueued) return;
    fitQueued = true;
    window.requestAnimationFrame(function () { fitQueued = false; fit(); });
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

  // window resize (dev tools opening or closing too); the skin may lay
  // itself out after this handler, so fit once more a moment later
  if (window.tlndOnResize) window.removeEventListener('resize', window.tlndOnResize);
  window.tlndOnResize = function () { scheduleFit(); setTimeout(scheduleFit, 150); };
  window.addEventListener('resize', window.tlndOnResize);
  window.tlndFit = fit;

  // wait for the freshly rendered template (a previous display's root may
  // still be in the page when this runs), then boot it once
  var tries = 0;
  (function boot() {
    var root = $('tlnd-root');
    if (root && !root.getAttribute('data-booted')) {
      root.setAttribute('data-booted', '1');
      // the bar wrapping, the message changing: the root changes size
      if (window.tlndObserver) window.tlndObserver.disconnect();
      if (window.ResizeObserver) {
        window.tlndObserver = new ResizeObserver(scheduleFit);
        window.tlndObserver.observe(root);
      }
      check();
      return;
    }
    if (++tries > 400) return; // 10 seconds
    setTimeout(boot, 25);
  }());
}());
