#!/usr/bin/env node
/*
 * Offline renderer for the Work with Orders (EJS) screens.
 *
 * Renders a real template with the real data a live Genie session received
 * (a screen-NNN.json from the ibmi-interactive-session history), the CSS the
 * display file lists, and Genie's blanket `div` rule added LAST, the way the
 * real page can load it. Then it screenshots the page and checks it.
 *
 *   node render.js <screen.json> <out.png> [--nojs] [--width=1440]
 *                  [--eval="js run in the page before the shot"]
 *
 * --nojs renders without tfo.js: every screen must be complete without it.
 * The viewport is tall (--height=2600) on purpose: headless Chromium does not
 * repaint animated content that starts below the first viewport.
 * Exit code 1 if the page threw, overflowed sideways, or a check failed.
 */
"use strict";
const fs = require("fs");
const path = require("path");

const SKILL = "/home/coder/.claude/skills/dspf-to-ejs/node_modules";
const ejs = require(path.join(SKILL, "ejs"));
const { chromium } = require(path.join(SKILL, "playwright-core"));
const CHROME = process.env.CHROMIUM_PATH || path.join(process.env.HOME, ".cache/ms-playwright/chromium-1254/chrome-linux64/chrome");
const HTDOCS = path.resolve(__dirname, "../../htdocs");

const args = process.argv.slice(2);
const opt = (k, d) => { const a = args.find((x) => x.startsWith("--" + k + "=")); return a ? a.slice(k.length + 3) : d; };
const [screenFile, outPng] = args.filter((a) => !a.startsWith("--"));
const noJs = args.includes("--nojs");
const width = parseInt(opt("width", "1440"), 10);
const evalJs = opt("eval", "");

function templateData(screen) {
  const fmt = screen.layers[0].formats.find((f) => f.active) || screen.layers[0].formats[0];
  const data = { flags: [] };
  for (const [k, v] of Object.entries(fmt.data || {})) { data[k.toLowerCase()] = v; data[k.toUpperCase()] = v; }
  for (const [name, sfl] of Object.entries(fmt.subfiles || {})) {
    const names = sfl["field names"].map((n) => n.toLowerCase());
    data[name.toLowerCase()] = sfl.data.map((row, i) => {
      const r = { _rrn: i + 1 };
      names.forEach((n, j) => { r[n] = row[j]; r[n.toUpperCase()] = row[j]; });
      return r;
    });
  }
  return { fmt, data };
}

(async () => {
  const screen = JSON.parse(fs.readFileSync(screenFile, "utf8"));
  const { fmt, data } = templateData(screen);
  const meta = fmt.metaData.screen;
  const local = (u) => path.join(HTDOCS, u.replace(/\?.*$/, ""));
  const html = ejs.render(fs.readFileSync(local(meta["ejs template"]), "utf8"), data);
  const css = (meta["ejs css"] || []).map((u) => /^https?:/.test(u)
    ? `<link rel="stylesheet" href="${u}">`
    : `<style>${fs.readFileSync(local(u), "utf8")}</style>`).join("\n");
  const js = noJs ? "" : (meta["ejs js"] || []).map((u) => `<script>${fs.readFileSync(local(u), "utf8")}</script>`).join("\n");
  const page = `<!doctype html><html><head><meta charset="utf-8">${css}
<style>/* Genie skin rules, deliberately LAST */ div { white-space: nowrap; z-index: 10; padding: 1px; }
[id="5250"] div { white-space: nowrap; z-index: 10; }</style></head>
<body style="margin:0"><div id="5250"><div id="ejs">${html}</div></div>
<script>/* Same rule as Profound UI: snapshot every named field after render, post what differs. */
window.__snap = {}; document.querySelectorAll("#ejs [name]").forEach(function (i) { window.__snap[i.name] = i.value; });
window.pui = { submit: function (o) { window.__submitted = o || {}; var f = {}; document.querySelectorAll("#ejs [name]").forEach(function (i) { if (i.value !== window.__snap[i.name]) { f[i.name] = i.value; } }); window.__changed = f; } };</script>
${js}</body></html>`;

  const browser = await chromium.launch({ executablePath: CHROME, args: ["--no-sandbox", "--disable-dev-shm-usage"] });
  const ctx = await browser.newContext({ viewport: { width, height: parseInt(opt("height", "2600"), 10) }, deviceScaleFactor: 1 });
  const p = await ctx.newPage();
  const errors = [];
  p.on("pageerror", (e) => errors.push("pageerror: " + e.message));
  p.on("console", (m) => { if (m.type() === "error" && !/fonts\.g/.test(m.text())) { errors.push("console: " + m.text()); } });
  await p.setContent(page, { waitUntil: "load" });
  await p.waitForTimeout(2200);
  if (evalJs) { console.log("eval ->", JSON.stringify(await p.evaluate(evalJs))); await p.waitForTimeout(700); }

  const report = await p.evaluate(() => {
    const out = {};
    const de = document.documentElement;
    out.overflowX = de.scrollWidth - de.clientWidth;
    out.zeroBars = [...document.querySelectorAll(".tf-bar-fill, .tfc-col-bar, .tfo-bar")]
      .filter((e) => e.offsetParent && !(parseFloat(getComputedStyle(e).getPropertyValue("--w")) === 0) && e.getBoundingClientRect().width < 1).length;
    out.invisible = [...document.querySelectorAll(".tf-rise")].filter((e) => e.offsetParent && parseFloat(getComputedStyle(e).opacity) < 0.99).length;
    // Text spilling out of its card / chip / button
    const boxes = [...document.querySelectorAll(".tf-card, .tf-kpi, .tfc-cust, .tf-chip, .tf-btn, .tf-pill, .tfo-ord, .tfd-line")];
    out.spills = [];
    boxes.forEach((b) => {
      if (!b.offsetParent) { return; }
      const br = b.getBoundingClientRect();
      const walker = document.createTreeWalker(b, NodeFilter.SHOW_TEXT);
      let n;
      while ((n = walker.nextNode())) {
        if (!n.textContent.trim()) { continue; }
        const el = n.parentElement;
        if (!el.offsetParent) { continue; }
        const st = getComputedStyle(el);
        if (st.textOverflow === "ellipsis") { continue; }
        const r = document.createRange(); r.selectNodeContents(n);
        for (const rc of r.getClientRects()) {
          if (rc.right > br.right + 1 || rc.left < br.left - 1) { out.spills.push((b.className + " :: " + n.textContent.trim()).slice(0, 90)); break; }
        }
      }
    });
    out.title = (document.querySelector("h1") || {}).textContent;
    return out;
  });
  await p.screenshot({ path: outPng, fullPage: true });
  await browser.close();
  console.log(JSON.stringify({ format: fmt.name, width, noJs, errors, ...report }, null, 1));
  if (errors.length || report.overflowX > 0 || report.zeroBars || report.invisible || report.spills.length) { process.exit(1); }
})().catch((e) => { console.error(e); process.exit(2); });
