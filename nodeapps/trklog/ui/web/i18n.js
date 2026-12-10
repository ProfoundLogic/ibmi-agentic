/*
 * Italian / English for the branded UI.
 *
 * Italian is the master language: every text on the 5250 screens is Italian
 * and is shown as it is.  English is a switch (persisted in localStorage).
 * Lookups, in order:
 *   1. the program catalogue (i18n/<program>.json): screen texts ("text"),
 *      UI texts ("ui") and messages by id ("messages", with &1..&n);
 *   2. the glossary (i18n/glossary.json, generated from
 *      trklog/brand/glossary.md): terms, function keys, panel texts.
 * A text that is in neither is shown untranslated (Italian), never blank.
 *
 * Translation is for display only: values typed into fields and posted to
 * the program are never translated.
 */
(function () {
  'use strict';
  var KEY = 'arco-trklog-lang';
  var cats = [];          // program catalogues
  var glossary = { terms: [], keys: {} };
  var glossaryMap = {};
  var listeners = [];
  var lang = 'it';
  try {
    var q = new URLSearchParams(location.search).get('lang');
    lang = q === 'en' || q === 'it' ? q : (localStorage.getItem(KEY) === 'en' ? 'en' : 'it');
  } catch (e) { /* no storage */ }

  function norm(s) { return String(s == null ? '' : s).replace(/\s+/g, ' ').trim(); }
  /** 'Filiale di origine . . . . .' / 'Cut-off Express  . . . . . :' -> core label */
  function label(s) { return norm(s).replace(/(\s*\.)+\s*:?$/, '').replace(/\s*:$/, '').trim(); }
  function firstTerm(en) { return norm(String(en).split(' / ')[0].replace(/\s*\([^)]*\)\s*$/, '')); }

  function lookup(section, it, ctx) {
    var k = norm(it);
    for (var i = 0; i < cats.length; i++) {
      var sec = cats[i][section] || {};
      if (ctx && Object.prototype.hasOwnProperty.call(sec, k + '@' + ctx)) return sec[k + '@' + ctx];
      if (Object.prototype.hasOwnProperty.call(sec, k)) return sec[k];
    }
    return null;
  }

  /** Screen text (constant, label, status, key text). */
  function t(it, ctx) {
    if (lang === 'it' || it == null) return it == null ? '' : String(it);
    var raw = String(it);
    var hit = lookup('text', raw, ctx) || lookup('ui', raw, ctx);
    if (hit !== null) return hit;
    var bare = norm(raw).replace(/\s*:$/, '');          // 'Semirim.:' -> 'Semirim.'
    if (bare !== norm(raw)) {
      hit = lookup('text', bare, ctx) || lookup('ui', bare, ctx);
      if (hit !== null) return hit;
    }
    var core = label(raw);
    if (core !== norm(raw)) {
      hit = lookup('text', core, ctx) || lookup('ui', core, ctx);
      if (hit !== null) return hit;
    }
    if (glossaryMap[core]) return glossaryMap[core];
    return raw;
  }
  /** UI-only text (labels the 5250 screen does not have). */
  function u(it, ctx) {
    if (lang === 'it') return it;
    var hit = lookup('ui', it, ctx) || lookup('text', it, ctx);
    return hit !== null ? hit : (glossaryMap[norm(it)] || it);
  }

  /** A number argument as the screen shows it, in the UI language. */
  function numArg(s) {
    if (lang === 'it') return s;
    if (/^-?\d{1,3}(\.\d{3})+$/.test(s)) return s.replace(/\./g, ',');
    if (/^-?\d+(\.\d{3})*,\d+$/.test(s)) return s.replace(/\./g, '\u0001').replace(',', '.').replace(/\u0001/g, ',');
    return s;
  }

  /** Message line: { text, id, args } from the view model. */
  function msg(m) {
    if (!m) return '';
    if (lang === 'it' || !m.id) return m.text;
    var tpl = lookup('messages', m.id);
    if (!tpl) return m.text;
    var out = tpl.replace(/&(\d+)/g, function (all, n) {
      var a = (m.args || [])[Number(n) - 1];
      if (a == null) return '';
      var tr = lookup('text', a);
      return tr !== null ? tr : numArg(a);
    });
    // the 5250 line shows 76 characters; the bar shows the whole text
    return out;
  }

  /** Number shown on the screen (Italian format), re-formatted for the UI language. */
  function n(text) {
    if (text == null) return '';
    var s = String(text).trim();
    return lang === 'it' ? s : numArg(s);
  }

  function fmt(value, decimals) {
    return new Intl.NumberFormat(lang === 'it' ? 'it-IT' : 'en-GB', { minimumFractionDigits: decimals || 0, maximumFractionDigits: decimals || 0 }).format(value);
  }

  function setLang(l) {
    lang = l === 'en' ? 'en' : 'it';
    try { localStorage.setItem(KEY, lang); } catch (e) { /* no storage */ }
    document.documentElement.lang = lang;
    listeners.forEach(function (f) { f(lang); });
  }

  /** Keys as norm() makes them: catalogue keys keep the screen's spacing ('1=Scegli   F12=Annulla'). */
  function normalise(cat) {
    Object.keys(cat).forEach(function (sec) {
      var v = cat[sec];
      if (!v || typeof v !== 'object' || Array.isArray(v)) return;
      Object.keys(v).forEach(function (k) {
        var at = k.lastIndexOf('@'), base = at > 0 ? k.slice(0, at) : k, nk = norm(base) + (at > 0 ? k.slice(at) : '');
        if (nk !== k && !Object.prototype.hasOwnProperty.call(v, nk)) v[nk] = v[k];
      });
    });
    return cat;
  }

  function load(url) {
    return fetch(url, { cache: 'no-store' }).then(function (r) { return r.ok ? r.json() : null; }).catch(function () { return null; });
  }

  /** opts.catalogue: false when the program has no catalogue (i18n/<program>.json) */
  function init(program, opts) {
    var own = opts && opts.catalogue === false ? Promise.resolve(null) : load('i18n/' + String(program).toLowerCase() + '.json');
    return Promise.all([load('i18n/glossary.json'), own, load('i18n/shell.json')]).then(function (r) {
      if (r[0]) {
        glossary = r[0];
        glossary.terms.forEach(function (x) { if (x.it && x.en) glossaryMap[norm(x.it)] = firstTerm(x.en); });
        Object.keys(glossary.keys || {}).forEach(function (k) { var x = glossary.keys[k]; if (x.it && x.en && !glossaryMap[x.it]) glossaryMap[x.it] = firstTerm(x.en); });
      }
      if (r[1]) cats.push(normalise(r[1]));            // the program's own texts first
      if (r[2]) cats.push(normalise(r[2]));            // then the shell's
      document.documentElement.lang = lang;
    });
  }

  /** Apply t() to elements marked data-i18n / data-i18n-title (static page text). */
  function apply(root) {
    (root || document).querySelectorAll('[data-i18n]').forEach(function (el) {
      if (!el.hasAttribute('data-i18n-it')) el.setAttribute('data-i18n-it', el.getAttribute('data-i18n'));
      el.textContent = u(el.getAttribute('data-i18n-it'));
    });
    (root || document).querySelectorAll('[data-i18n-title]').forEach(function (el) {
      el.title = u(el.getAttribute('data-i18n-title'));
    });
  }

  window.ArcoI18n = {
    init: init, t: t, u: u, msg: msg, n: n, fmt: fmt, label: label, apply: apply,
    get lang() { return lang; },
    set: setLang,
    on: function (f) { listeners.push(f); },
  };
}());
