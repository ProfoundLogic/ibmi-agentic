/* The showcase page's behaviour: language, motion, the before/after stages, chapters,
   the translations picker, presenter mode and print.  No network, no dependencies. */
(function () {
  'use strict';
  var doc = document;
  var root = doc.documentElement;
  var app = doc.getElementById('app');
  var LANG_KEY = 'arco-showcase-lang';
  var MOTION_KEY = 'arco-showcase-motion';
  var $ = function (s, el) { return (el || doc).querySelector(s); };
  var $$ = function (s, el) { return Array.prototype.slice.call((el || doc).querySelectorAll(s)); };
  var store = {
    get: function (k) { try { return window.localStorage.getItem(k); } catch (e) { return null; } },
    set: function (k, v) { try { window.localStorage.setItem(k, v); } catch (e) { /* private mode: not remembered */ } },
  };
  root.classList.add('js');

  // images shown in two places carry the data of the first one only
  $$('img[data-from]').forEach(function (im) { var src = $(im.getAttribute('data-from')); if (src) im.src = src.src; });

  // ------------------------------------------------------------------ language
  var lang = 'it';
  function applyLang(l) {
    lang = l === 'en' ? 'en' : 'it';
    root.lang = lang;
    $$('[data-aria-label-it]').forEach(function (e) { e.setAttribute('aria-label', e.getAttribute('data-aria-label-' + lang)); });
    $$('[data-title-it]').forEach(function (e) { if (e.tagName === 'TITLE') doc.title = e.getAttribute('data-title-' + lang); else e.setAttribute('title', e.getAttribute('data-title-' + lang)); });
    $$('[data-alt-it]').forEach(function (e) { e.setAttribute('alt', e.getAttribute('data-alt-' + lang)); });
    $$('.top [data-lang]').forEach(function (b) { b.setAttribute('aria-pressed', b.getAttribute('data-lang') === lang ? 'true' : 'false'); });
    $$('.stage').forEach(function (st) { setScreenLang(st, lang); });
    motionLabel();
  }
  $$('.top [data-lang]').forEach(function (b) {
    b.addEventListener('click', function () { store.set(LANG_KEY, b.getAttribute('data-lang')); applyLang(b.getAttribute('data-lang')); });
  });

  // ------------------------------------------------------------------ motion
  var mq = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var mbtn = $('#motion-btn');
  function reduced() { return app.getAttribute('data-motion') === 'reduce' || mq.matches; }
  function setMotion(reduce) {
    if (reduce) { app.setAttribute('data-motion', 'reduce'); root.setAttribute('data-motion', 'reduce'); }
    else { app.removeAttribute('data-motion'); root.removeAttribute('data-motion'); }
    mbtn.setAttribute('aria-pressed', reduce ? 'true' : 'false');
    motionLabel();
  }
  function motionLabel() {
    var t = UI[mbtn.getAttribute('aria-pressed') === 'true' ? 'motionOff' : 'motionOn'][lang];
    mbtn.setAttribute('title', t);
    mbtn.setAttribute('aria-label', t);
  }
  mbtn.addEventListener('click', function () {
    var reduce = mbtn.getAttribute('aria-pressed') !== 'true';
    store.set(MOTION_KEY, reduce ? 'reduce' : 'full');
    setMotion(reduce);
  });
  var savedMotion = store.get(MOTION_KEY);
  setMotion(savedMotion ? savedMotion === 'reduce' : mq.matches);

  // ------------------------------------------------------------------ stages
  function setMode(st, mode) {
    st.setAttribute('data-mode', mode);
    $$('[data-set-mode]', st).forEach(function (b) { b.setAttribute('aria-checked', b.getAttribute('data-set-mode') === mode ? 'true' : 'false'); });
    exposeLayers(st);
  }
  function setScreenLang(st, l) {
    st.setAttribute('data-screen-lang', l);
    $$('[data-set-screen]', st).forEach(function (b) { b.setAttribute('aria-pressed', b.getAttribute('data-set-screen') === l ? 'true' : 'false'); });
    // the scene's glance crops show the same language as its screenshot
    var sc = st.closest('.scene');
    if (sc) sc.setAttribute('data-screen-lang', l);
    exposeLayers(st);
  }
  // assistive technology gets only the layers on show: Before the 5250, After the web screen in the
  // chosen language, Compare both
  function exposeLayers(st) {
    var mode = st.getAttribute('data-mode');
    var l = st.getAttribute('data-screen-lang');
    var set = function (el, shown) { if (!el) return; if (shown) el.removeAttribute('aria-hidden'); else el.setAttribute('aria-hidden', 'true'); };
    set($('.frame__before', st), mode !== 'after');
    set($('.shot--it', st), mode !== 'before' && l === 'it');
    set($('.shot--en', st), mode !== 'before' && l === 'en');
  }
  function setPos(st, v) {
    var fr = $('.frame', st);
    fr.style.setProperty('--pos', v + '%');
    $('.frame__range', st).value = v;
  }
  $$('.stage').forEach(function (st) {
    $$('[data-set-mode]', st).forEach(function (b) { b.addEventListener('click', function () { setMode(st, b.getAttribute('data-set-mode')); }); });
    $$('[data-set-screen]', st).forEach(function (b) { b.addEventListener('click', function () { setScreenLang(st, b.getAttribute('data-set-screen')); }); });
    var fr = $('.frame', st);
    var rg = $('.frame__range', st);
    rg.addEventListener('input', function () { fr.classList.add('is-dragging'); fr.style.setProperty('--pos', rg.value + '%'); });
    rg.addEventListener('change', function () { fr.classList.remove('is-dragging'); });
    rg.addEventListener('pointerup', function () { fr.classList.remove('is-dragging'); });
  });

  // a compare stage, the first time it is seen, sweeps its divider once to show it can be dragged
  var hinted = typeof WeakSet === 'function' ? new WeakSet() : null;
  function hint(st) {
    if (!hinted || hinted.has(st) || reduced() || st.getAttribute('data-mode') !== 'compare') return;
    hinted.add(st);
    setTimeout(function () { setPos(st, 34); }, 250);
    setTimeout(function () { setPos(st, 50); }, 900);
  }

  // ------------------------------------------------------------------ chapters and reveal
  var navLinks = $$('.chapters a');
  var sections = navLinks.map(function (a) { return doc.getElementById(a.getAttribute('data-nav')); });
  function current() {
    var y = window.scrollY + 160;
    var cur = sections[0];
    sections.forEach(function (s) { if (s && s.offsetTop <= y) cur = s; });
    navLinks.forEach(function (a) { a.setAttribute('aria-current', doc.getElementById(a.getAttribute('data-nav')) === cur ? 'true' : 'false'); });
  }
  window.addEventListener('scroll', function () { if (!presenting) current(); }, { passive: true });
  current();
  var reveal = $$('.scene, .pr, .stat, .act__intro');
  if ('IntersectionObserver' in window) {
    reveal.forEach(function (e) { e.classList.add('reveal'); });
    var io = new IntersectionObserver(function (es) {
      es.forEach(function (en) {
        if (!en.isIntersecting) return;
        en.target.classList.add('in');
        var st = en.target.querySelector('.stage');
        if (st) hint(st);
        io.unobserve(en.target);
      });
    }, { rootMargin: '0px 0px -8% 0px' });
    reveal.forEach(function (e) { io.observe(e); });
  }

  // ------------------------------------------------------------------ seen, not remembered: a glance or a pin lights its boxes
  function lightUp(scope, attr, v, on) {
    $$('.hl[' + attr + '="' + v + '"]', scope).forEach(function (h) { h.classList.toggle('is-on', on); });
  }
  $$('.glance[data-g]').forEach(function (g) {
    var sc = g.closest('.scene');
    var v = g.getAttribute('data-g');
    var on = function () { g.classList.add('is-on'); lightUp(sc, 'data-g', v, true); };
    var off = function () { if (doc.activeElement === g) return; g.classList.remove('is-on'); lightUp(sc, 'data-g', v, false); };
    g.addEventListener('mouseenter', on);
    g.addEventListener('focus', on);
    g.addEventListener('mouseleave', off);
    g.addEventListener('blur', function () { g.classList.remove('is-on'); lightUp(sc, 'data-g', v, false); });
  });
  $$('.pins li[data-p]').forEach(function (li) {
    var scope = li.closest('.before__intro');
    var v = li.getAttribute('data-p');
    var on = function () { li.classList.add('is-on'); lightUp(scope, 'data-p', v, true); };
    var off = function () { if (doc.activeElement === li) return; li.classList.remove('is-on'); lightUp(scope, 'data-p', v, false); };
    li.addEventListener('mouseenter', on);
    li.addEventListener('focus', on);
    li.addEventListener('mouseleave', off);
    li.addEventListener('blur', function () { li.classList.remove('is-on'); lightUp(scope, 'data-p', v, false); });
  });

  // ------------------------------------------------------------------ translations picker
  $$('[data-pick]').forEach(function (b) {
    b.addEventListener('click', function () {
      var id = b.getAttribute('data-pick');
      $('#pair-it').src = $('#' + id + ' .shot--it').src;
      $('#pair-en').src = $('#' + id + ' .shot--en').src;
      $$('[data-pick]').forEach(function (x) { x.setAttribute('aria-pressed', x === b ? 'true' : 'false'); });
    });
  });

  // ------------------------------------------------------------------ presenter mode
  var presenting = false;
  var slides = $$('.slide');
  var idx = 0;
  var pbar = $('#pbar');
  function show(i, mode) {
    idx = Math.max(0, Math.min(slides.length - 1, i));
    slides.forEach(function (s, k) { s.classList.toggle('is-current', k === idx); s.classList.remove('is-seen'); });
    var s = slides[idx];
    if (mode === 'seen' && hasSeen(s)) { s.classList.add('is-seen'); mode = 'after'; }
    var st = s.classList.contains('scene') ? $('.stage', s) : null;
    if (st) { setMode(st, mode || 'before'); setScreenLang(st, lang); setPos(st, 50); }
    $('#p-count').textContent = (idx + 1) + ' / ' + slides.length;
    window.scrollTo(0, 0);
  }
  // a scene with glances has a third step after the web screen: the same facts, seen instead of remembered
  function hasSeen(s) { return !!(s && $('.glances', s)); }
  function setSeen(s, on) { s.classList.toggle('is-seen', on); window.scrollTo(0, 0); }
  function step(dir) {
    var s = slides[idx];
    var st = s.classList.contains('scene') ? $('.stage', s) : null;
    var m = st && st.getAttribute('data-mode');
    var seen = s.classList.contains('is-seen');
    if (st && dir > 0 && m === 'before') { setMode(st, 'after'); return; }
    if (st && dir > 0 && !seen && hasSeen(s)) { setSeen(s, true); return; }
    if (st && dir < 0 && seen) { setSeen(s, false); setMode(st, 'after'); return; }
    if (st && dir < 0 && m !== 'before') { setMode(st, 'before'); return; }
    if (dir < 0) {
      var prev = slides[idx - 1];
      show(idx - 1, prev && prev.classList.contains('scene') ? (hasSeen(prev) ? 'seen' : 'after') : null);
    } else show(idx + 1);
  }
  function enter() {
    // start at the slide nearest to where the reader is (measured before the slides are hidden)
    var y = window.scrollY + 200;
    var start = 0;
    slides.forEach(function (s, k) { if (s.getBoundingClientRect().top + window.scrollY <= y) start = k; });
    presenting = true;
    root.classList.add('presenting');
    pbar.hidden = false;
    show(start);
    if (root.requestFullscreen && !doc.fullscreenElement) { try { root.requestFullscreen().catch(function () {}); } catch (e) { /* not allowed */ } }
    $('#p-next').focus({ preventScroll: true });
  }
  function leave() {
    var s = slides[idx];
    presenting = false;
    root.classList.remove('presenting');
    pbar.hidden = true;
    slides.forEach(function (x) { x.classList.remove('is-current'); x.classList.remove('is-seen'); });
    $$('.scene .stage').forEach(function (st) { setMode(st, 'compare'); });
    if (doc.fullscreenElement && doc.exitFullscreen) { try { doc.exitFullscreen().catch(function () {}); } catch (e) { /* ignore */ } }
    s.scrollIntoView({ behavior: 'auto' });
    $('#present-btn').focus({ preventScroll: true });
    current();
  }
  $('#present-btn').addEventListener('click', function () { if (presenting) leave(); else enter(); });
  $('#p-next').addEventListener('click', function () { step(1); });
  $('#p-prev').addEventListener('click', function () { step(-1); });
  $('#p-exit').addEventListener('click', leave);
  doc.addEventListener('fullscreenchange', function () { if (!doc.fullscreenElement && presenting && fsWasOn) leave(); fsWasOn = !!doc.fullscreenElement; });
  var fsWasOn = false;
  doc.addEventListener('keydown', function (e) {
    if (!presenting || e.altKey || e.ctrlKey || e.metaKey) return;
    var k = e.key;
    var s = slides[idx];
    var st = s.classList.contains('scene') ? $('.stage', s) : null;
    if (k === 'ArrowRight' || k === 'PageDown' || k === ' ' || k === 'ArrowDown') { e.preventDefault(); step(1); }
    else if (k === 'ArrowLeft' || k === 'PageUp' || k === 'ArrowUp' || k === 'Backspace') { e.preventDefault(); step(-1); }
    else if (k === 'Home') { e.preventDefault(); show(0); }
    else if (k === 'End') { e.preventDefault(); show(slides.length - 1); }
    else if (k === 'Escape') { e.preventDefault(); leave(); }
    else if (st && (k === 'b' || k === 'B')) { s.classList.remove('is-seen'); setMode(st, 'before'); }
    else if (st && (k === 'a' || k === 'A' || k === 'd' || k === 'D')) { s.classList.remove('is-seen'); setMode(st, 'after'); }
    else if (st && (k === 'c' || k === 'C')) { s.classList.remove('is-seen'); setMode(st, 'compare'); }
    else if (st && hasSeen(s) && (k === 'v' || k === 'V')) { setMode(st, 'after'); setSeen(s, !s.classList.contains('is-seen')); }
    else if (st && (k === 'l' || k === 'L')) setScreenLang(st, st.getAttribute('data-screen-lang') === 'it' ? 'en' : 'it');
  });

  // ------------------------------------------------------------------ print
  // printing during a presentation prints the whole page, then the slide being shown comes back
  var opened = [];
  var printFrom = null;
  window.addEventListener('beforeprint', function () {
    opened = $$('details:not([open])');
    opened.forEach(function (d) { d.open = true; });
    $$('.reveal').forEach(function (e) { e.classList.add('in'); });
    if (presenting) {
      printFrom = { idx: idx, seen: slides[idx].classList.contains('is-seen') };
      root.classList.remove('presenting');
      pbar.hidden = true;
    }
  });
  window.addEventListener('afterprint', function () {
    opened.forEach(function (d) { d.open = false; });
    opened = [];
    if (!printFrom) return;
    var s = slides[printFrom.idx];
    var st = s.classList.contains('scene') ? $('.stage', s) : null;
    var mode = st && st.getAttribute('data-mode');
    root.classList.add('presenting');
    pbar.hidden = false;
    show(printFrom.idx, mode);
    if (printFrom.seen) s.classList.add('is-seen');
    printFrom = null;
  });

  // ------------------------------------------------------------------ start: ?lang= wins, then the remembered choice, then Italian
  var q = (window.location.search.match(/[?&]lang=(it|en)\b/) || [])[1];
  applyLang(q || store.get(LANG_KEY) || 'it');
  window.ArcoShowcase = { lang: function () { return lang; }, present: enter, leave: leave, step: step, show: show, setMode: setMode, slides: slides.length };
}());
