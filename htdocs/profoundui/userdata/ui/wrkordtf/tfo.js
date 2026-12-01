/* ==========================================================================
   Work with Orders (EJS) - shared screen script for custlist / orders / order

   Rules this file follows (see the EJS gotchas for this environment):
   - The screens render completely without it. Everything here is decoration
     (count-up numbers) or convenience (live filter, chips, sort, row open).
   - It may run before the template is in the DOM, and it re-runs on every
     render. So: no load-time event binding. Templates call the functions
     below through inline handler attributes, and the count-up boot polls
     for its targets and marks them done so a re-run cannot double-animate.
   ========================================================================== */
(function () {
  "use strict";

  var tfo = window.tfo || {};
  window.tfo = tfo;

  function root(el) {
    return (el && el.closest && el.closest(".tfo")) || document.querySelector(".tfo");
  }
  function all(scope, sel) {
    return Array.prototype.slice.call((scope || document).querySelectorAll(sel));
  }

  /* ---- Program actions ------------------------------------------------ */

  // EXIT = F3, CANCEL = F12. The RPG maps these onto *IN03 / *IN12.
  tfo.act = function (action) {
    if (window.pui && pui.submit) { pui.submit({ action: action }); }
  };

  // Select one subfile record with option 5 and send it, exactly as typing
  // 5 next to it on the green screen would. Search fields are put back to
  // the values the program sent so a half-typed filter is not mistaken for
  // a new search (the program checks the search fields before options).
  tfo.open = function (el, sfl, rrn) {
    var r = root(el);
    all(r, "input[data-opt]").forEach(function (i) { i.value = ""; });
    all(r, "input[data-orig]").forEach(function (i) { i.value = i.getAttribute("data-orig"); });
    var opt = r.querySelector("input[name='" + sfl + ".sopt." + rrn + "']");
    if (!opt) { return; }
    opt.value = "5";
    try { opt.dispatchEvent(new Event("change", { bubbles: true })); } catch (e) { /* old browsers */ }
    var card = el && el.closest ? el.closest("[data-rec]") : null;
    if (card) { card.classList.add("tf-opening"); }
    tfo.act("OPEN");
  };

  tfo.key = function (el, ev, sfl, rrn) {
    if (ev.key === "Enter" || ev.key === " ") {
      ev.preventDefault();
      ev.stopPropagation();
      tfo.open(el, sfl, rrn);
    }
  };

  // Server search: Enter in a search box. Stop Profound UI also handling
  // the same Enter so exactly one request is sent.
  tfo.searchKey = function (el, ev) {
    if (ev.key === "Enter") {
      ev.preventDefault();
      ev.stopPropagation();
      tfo.act("SEARCH");
    }
  };

  /* ---- Client-side narrowing (no round trip) -------------------------- */

  // Long lists render the first data-limit records; the rest carry .tf-more
  // and are revealed by "Show all" (or by any filter, which searches all).
  function showAll(r) {
    var list = r.querySelector("[data-list]");
    if (list) { list.classList.add("is-all"); }
    var btn = r.querySelector("[data-showall]");
    if (btn) { btn.hidden = true; }
  }

  function applyFilters(r) {
    var input = r.querySelector("[data-quick]");
    var q = input ? input.value.trim().toLowerCase() : "";
    var chip = r.querySelector(".tf-chip.is-on");
    var tag = chip ? chip.getAttribute("data-chip") : "all";
    if (q || tag !== "all") { showAll(r); }
    var shown = 0;
    all(r, "[data-rec]").forEach(function (rec) {
      var hay = (rec.getAttribute("data-hay") || "").toLowerCase();
      var tags = " " + (rec.getAttribute("data-tags") || "") + " ";
      var ok = (!q || hay.indexOf(q) !== -1) && (tag === "all" || tags.indexOf(" " + tag + " ") !== -1);
      rec.hidden = !ok;
      if (ok) { shown++; }
    });
    var count = r.querySelector("[data-shown]");
    if (count) { count.textContent = String(shown); }
    var none = r.querySelector("[data-nomatch]");
    if (none) { none.hidden = shown !== 0; }
  }

  tfo.quick = function (el) { applyFilters(root(el)); };

  tfo.chip = function (el) {
    var r = root(el);
    all(r, ".tf-chip").forEach(function (c) {
      c.classList.toggle("is-on", c === el);
      c.setAttribute("aria-pressed", c === el ? "true" : "false");
    });
    applyFilters(r);
  };

  tfo.sort = function (el) {
    var r = root(el);
    var key = el.value;
    var list = r.querySelector("[data-list]");
    if (!list) { return; }
    var recs = all(list, "[data-rec]");
    recs.sort(function (a, b) {
      var av = a.getAttribute("data-s-" + key) || "";
      var bv = b.getAttribute("data-s-" + key) || "";
      var an = parseFloat(av), bn = parseFloat(bv);
      if (!isNaN(an) && !isNaN(bn)) { return bn - an; }      // numbers: high first
      return av.localeCompare(bv);                            // text: A to Z
    });
    var limit = parseInt(list.getAttribute("data-limit") || "0", 10);
    recs.forEach(function (rec, i) {
      rec.style.setProperty("--i", String(Math.min(i, 12)));
      if (limit) { rec.classList.toggle("tf-more", i >= limit); }
      list.appendChild(rec);
    });
  };

  /* ---- Count-up numbers (decoration only) ----------------------------- */
  // The template already prints the final formatted value; this replays it
  // from zero. data-count holds the number, data-fmt the format.

  function fmt(v, kind, dp) {
    if (kind === "money") {
      return (v < 0 ? "-" : "") + "$" + Math.abs(v).toLocaleString("en-US", { minimumFractionDigits: dp, maximumFractionDigits: dp });
    }
    if (kind === "pct") { return v.toFixed(dp) + "%"; }
    return v.toLocaleString("en-US", { minimumFractionDigits: dp, maximumFractionDigits: dp });
  }

  function countUp(el) {
    el.setAttribute("data-counted", "1");
    var target = parseFloat(el.getAttribute("data-count"));
    if (!isFinite(target)) { return; }
    var kind = el.getAttribute("data-fmt") || "num";
    var dp = parseInt(el.getAttribute("data-dp") || "0", 10);
    var finalText = el.textContent;
    var reduce = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    if (reduce || !window.requestAnimationFrame) { return; }
    var start = null, dur = 900;
    function step(ts) {
      if (start === null) { start = ts; }
      var p = Math.min((ts - start) / dur, 1);
      var eased = 1 - Math.pow(1 - p, 3);
      el.textContent = p < 1 ? fmt(target * eased, kind, dp) : finalText;
      if (p < 1) { window.requestAnimationFrame(step); }
    }
    window.requestAnimationFrame(step);
  }

  var tries = 0;
  function boot() {
    var targets = all(document, ".tfo [data-count]:not([data-counted])");
    if (targets.length) {
      targets.forEach(countUp);
      return;
    }
    if (++tries < 40) { window.setTimeout(boot, 50); }
  }
  boot();
})();
