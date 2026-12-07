#!/usr/bin/env node
/*
 * Contrast of what the browser actually paints in preview.html, for every text element, in
 * every documented mode and state. check-contrast.js proves the token pairs; this proves the
 * page: it catches a fixed light surface left behind when night mode is on, a hover state, a
 * variant or a gradient that a curated pair list never names.
 *
 * Modes (each on a fresh load of the page):
 *   light page                       as shipped
 *   arco-night on the outer wrapper  class added to #top.arco-app (the README allows it)
 *   Genie host, light                mock Genie skin page: hostile html/body/* rules and the
 *   Genie host, arco-night wrapper   [id="5250"] div rule, wrapper inside <div id="5250">
 *   prefers-color-scheme: dark       the kit deliberately ignores the OS scheme (light page and
 *                                    night wrapper), so nothing may flip under a dark OS setting
 * All modes run with reduced motion, so no animation is caught mid-frame.
 * The preview itself also carries arco-night on inner panels (board, night panel with its own
 * copy of the states block) and an arco-header--night on a light screen, so those combinations
 * are measured in every mode too.
 *
 * In each mode it checks:
 *   1. every visible text node, form-control value and placeholder at rest;
 *   2. the same under :hover, for every element matched by a selector that has a :hover rule
 *      in theme.css (buttons of every variant, table rows, links) - the selectors are read from
 *      theme.css, not listed here, so a new :hover rule is covered automatically;
 *   3. the keyboard focus indicator of every focusable control: the pixels focus changes, around
 *      the whole perimeter, must differ from their unfocused colour by 3:1 (WCAG 1.4.11), so an
 *      unchanged border does not count as a ring;
 *   4. that each visible header logo is at least the documented 24 px high;
 *   5. that every disabled / aria-disabled button differs in computed colour from an enabled
 *      button with the same classes in the same panel;
 *   6. coverage: each component that paints its own background (data-pv-ctx in the preview:
 *      headers, band, cards, KPI, F-key bar, table wrap, every message tone; light copy and the
 *      copy inside the night panel) had a bare text child, an empty input and an empty textarea
 *      placeholder measured at rest, and all five enabled button variants measured at rest, under
 *      :hover and as a focus ring, all passing. A specimen that is missing fails, not skips.
 * SVG text drawn over a halo (paint-order: stroke, e.g. map labels) is measured glyph pixel by
 * glyph pixel against the halo actually painted under it (5th percentile of the glyph pixels).
 * Foreground: the computed colour (fill for SVG text) times ancestor opacity. Background: the
 * pixels behind the text, read from a screenshot taken with all text made transparent, sampled
 * on a grid over each line box; the worst sample counts. So gradients, translucent chips and
 * images are measured as painted. A CSS filter on the element or an ancestor fails, because it
 * changes the painted text colour without changing the computed one.
 * Thresholds: 4.5:1, or 3:1 for large text (>= 24px, or >= 18.66px bold). Text inside a
 * disabled control (disabled, aria-disabled="true") is listed as EXEMPT: WCAG 1.4.3 sets no
 * minimum for an inactive control.
 *
 *   PLAYWRIGHT_CORE=... CHROMIUM=... node tools/check-rendered.js [preview.html] [--verbose] [--only=<mode substring>]
 * Prints a summary per mode, every FAIL and EXEMPT line, and the spotlight lines (the
 * combinations a reviewer asked about); --verbose prints every measurement.
 */
'use strict';
const fs = require('fs');
const path = require('path');
const zlib = require('zlib');
const { chromium } = require(process.env.PLAYWRIGHT_CORE || 'playwright-core');

const args = process.argv.slice(2);
const VERBOSE = args.includes('--verbose');
const ONLY = (args.find(a => a.startsWith('--only=')) || '').slice(7);
const file = path.resolve(args.find(a => !a.startsWith('--')) || path.join(__dirname, '..', 'preview.html'));
const themeCss = fs.readFileSync(path.join(__dirname, '..', 'theme.css'), 'utf8');

/* ---------- selectors that have a :hover rule in theme.css */
const HOVER_TARGETS = [...new Set(themeCss.replace(/\/\*[\s\S]*?\*\//g, '')
  .split('}').map(r => r.split('{')[0]).join(',').split(',')
  .filter(sel => sel.includes(':hover')).map(sel => sel.slice(0, sel.indexOf(':hover')).trim()))];

/* ---------- mock Genie host page (same rules as the hostile-host test in VALIDATION.md) */
const HOST_CSS = `/* mock Genie host page */ html,body{font-family:"Times New Roman",serif;font-size:11px;color:#f0f;line-height:1;background:#000}
*{margin:0;padding:0;box-sizing:content-box} [id="5250"] div{z-index:10;white-space:nowrap;padding:1px} table{border-collapse:collapse} button{all:unset}
h1,h2,h3,h4{font-size:9px;color:red} a{color:lime}`;

const MODES = [
  { name: 'light page', night: false, host: false },
  { name: 'arco-night on the outer wrapper', night: true, host: false },
  { name: 'Genie host, light', night: false, host: true },
  { name: 'Genie host, arco-night on the outer wrapper', night: true, host: true },
  { name: 'prefers-color-scheme: dark, light page', night: false, host: false, scheme: 'dark' },
  { name: 'prefers-color-scheme: dark, arco-night on the outer wrapper', night: true, host: false, scheme: 'dark' },
].filter(m => !ONLY || m.name.includes(ONLY));

/* spotlight: named combinations reported explicitly in every mode */
const SPOTLIGHT = [
  ['quiet F-key cap, light F-key bar', '#top > section .arco-card--flat .arco-fkeys .arco-btn--quiet .arco-key'],
  ['quiet F-key cap, states block', '.pv-states .arco-btn--quiet:not(:disabled):not([aria-disabled="true"]) .arco-key'],
  ['quiet F-key cap, night panel', '.pv-night .arco-btn--quiet .arco-key'],
  ['hero title', '.pv-hero .arco-display'],
  ['hero copy', '.pv-hero p'],
  ['swatch captions', '.pv-sw figcaption'],
  ['icon captions', '.pv-icons figcaption'],
  ['map legend', '.pv-map .arco-legend'],
  ['page header title/sub/meta', '#top > .arco-header'],
  ['night panel header', '.pv-night-header'],
  ['arco-header--night on light screen', '.arco-header--night'],
  ['band (fixed light surface)', '.arco-band'],
  ['danger button', '.arco-btn--danger:not(:disabled):not([aria-disabled="true"])'],
  ['map labels (glyph on halo)', '.arco-map__label'],
  ['quiet action in arco-header--night', '.arco-header--night .arco-btn--quiet'],
  ['components nested in the band', '.arco-band .arco-badge, .arco-band .arco-btn, .arco-band .arco-msg'],
  ['ghost button in arco-header--night', '.arco-header--night .arco-btn--ghost:not(:disabled):not([aria-disabled="true"])'],
  ['ordinary text in arco-header--night', '.arco-header--night > span:not([class])'],
  ['empty textarea placeholder', 'textarea.arco-textarea[placeholder]'],
  ['bare text child, every component', '[data-pv-ctx] > span:not([class])'],
  ['empty field placeholders, every component', '[data-pv-ctx] [placeholder]'],
  ['buttons inside every component', '[data-pv-ctx] .arco-btn'],
];

const TRANSPARENT_TEXT = `.arco-app, .arco-app * { color: transparent !important; -webkit-text-fill-color: transparent !important; text-shadow: none !important; caret-color: transparent !important; text-decoration-color: transparent !important; }
.arco-app ::placeholder { color: transparent !important; -webkit-text-fill-color: transparent !important; }
.arco-app svg text, .arco-app svg tspan { fill: transparent !important; stroke: transparent !important; }`;

/* ---------- PNG decoder (8-bit RGB/RGBA, non-interlaced: what Chromium writes) */
function decodePNG(buf) {
  let pos = 8, w = 0, h = 0, ct = 0, bd = 0; const idat = [];
  while (pos < buf.length) {
    const len = buf.readUInt32BE(pos), type = buf.toString('ascii', pos + 4, pos + 8), data = buf.subarray(pos + 8, pos + 8 + len);
    if (type === 'IHDR') { w = data.readUInt32BE(0); h = data.readUInt32BE(4); bd = data[8]; ct = data[9]; if (data[12]) throw new Error('interlaced PNG'); }
    else if (type === 'IDAT') idat.push(data);
    else if (type === 'IEND') break;
    pos += 12 + len;
  }
  if (bd !== 8 || (ct !== 2 && ct !== 6)) throw new Error(`unsupported PNG (bit depth ${bd}, colour type ${ct})`);
  const bpp = ct === 6 ? 4 : 3, stride = w * bpp, raw = zlib.inflateSync(Buffer.concat(idat)), px = Buffer.alloc(w * h * 3);
  let prev = Buffer.alloc(stride), cur = Buffer.alloc(stride);
  for (let y = 0; y < h; y++) {
    const f = raw[y * (stride + 1)], line = raw.subarray(y * (stride + 1) + 1, (y + 1) * (stride + 1));
    for (let x = 0; x < stride; x++) {
      const a = x >= bpp ? cur[x - bpp] : 0, b = prev[x], c = x >= bpp ? prev[x - bpp] : 0;
      let v = line[x];
      if (f === 1) v += a; else if (f === 2) v += b; else if (f === 3) v += (a + b) >> 1;
      else if (f === 4) { const p = a + b - c, pa = Math.abs(p - a), pb = Math.abs(p - b), pc = Math.abs(p - c); v += pa <= pb && pa <= pc ? a : pb <= pc ? b : c; }
      cur[x] = v & 255;
    }
    for (let x = 0; x < w; x++) { const o = (y * w + x) * 3; px[o] = cur[x * bpp]; px[o + 1] = cur[x * bpp + 1]; px[o + 2] = cur[x * bpp + 2]; }
    [prev, cur] = [cur, prev];
  }
  return { w, h, at(x, y) { x = Math.min(w - 1, Math.max(0, Math.round(x))); y = Math.min(h - 1, Math.max(0, Math.round(y))); const o = (y * w + x) * 3; return [px[o], px[o + 1], px[o + 2]]; } };
}

/* ---------- colour maths */
const lin = v => { v /= 255; return v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4; };
const lum = c => 0.2126 * lin(c[0]) + 0.7152 * lin(c[1]) + 0.0722 * lin(c[2]);
const ratio = (a, b) => { const [x, y] = [lum(a), lum(b)].sort((p, q) => q - p); return (x + 0.05) / (y + 0.05); };
const over = (fg, bg) => [0, 1, 2].map(i => fg[i] * fg[3] + bg[i] * (1 - fg[3]));
const hex = c => '#' + c.slice(0, 3).map(v => Math.round(v).toString(16).padStart(2, '0')).join('').toUpperCase();

/* worst contrast of one text item over the screenshot pixels behind its line boxes */
function measure(item, img, dx = 0, dy = 0) {
  let worst = null;
  for (const r of item.rects) {
    const w = r.r - r.l, h = r.b - r.t;
    const ix = Math.min(2, w / 4), iy = h * 0.3;
    for (let i = 0; i < 7; i++) for (let j = 0; j < 3; j++) {
      const x = r.l + ix + (w - 2 * ix) * i / 6 - dx, y = r.t + iy + (h - 2 * iy) * j / 2 - dy;
      const bg = img.at(x, y), fg = over(item.fg, bg), q = ratio(fg, bg);
      if (!worst || q < worst.r) worst = { r: q, fg: hex(fg), bg: hex(bg) };
    }
  }
  return worst;
}

/* ---------- in-page collector: text items under a root, in page or viewport coordinates */
const COLLECT = `(function (root, pageCoords, spotlight) {
  const ox = pageCoords ? scrollX : 0, oy = pageCoords ? scrollY : 0;
  const rgba = s => { const m = String(s).match(/rgba?\\(([^)]+)\\)/); if (!m) return [0, 0, 0, 0]; const p = m[1].split(/[ ,\\/]+/).filter(Boolean).map(Number); return [p[0], p[1], p[2], p.length > 3 ? p[3] : 1]; };
  const clip = (el, r) => { for (let n = el; n && n !== document.documentElement; n = n.parentElement) { const cs = getComputedStyle(n); if (cs.overflowX !== 'visible' || cs.overflowY !== 'visible') { const b = n.getBoundingClientRect(); r = { l: Math.max(r.l, b.left), t: Math.max(r.t, b.top), r: Math.min(r.r, b.right), b: Math.min(r.b, b.bottom) }; } } return r; };
  const opacity = el => { let o = 1; for (let n = el; n && n.nodeType === 1; n = n.parentElement) o *= +getComputedStyle(n).opacity; return o; };
  const filter = el => { for (let n = el; n && n.nodeType === 1; n = n.parentElement) { const f = getComputedStyle(n).filter; if (f && f !== 'none') return f; } return ''; };
  const name = el => { const c = (el.getAttribute('class') || '').split(/\\s+/).filter(Boolean); const own = el.tagName.toLowerCase() + (c.length ? '.' + c.join('.') : ''); const p = el.parentElement && el.parentElement.closest('[class]'); const pc = p && p !== el ? (p.getAttribute('class') || '').split(/\\s+/)[0] : ''; return (pc ? pc + ' > ' : '') + own; };
  const where = el => el.closest('.pv-night') ? 'night panel' : el.closest('.arco-board') ? 'board' : el.closest('.pv-states') ? 'states block' : el.closest('.pv-hero') ? 'hero' : el.closest('#top > .arco-header') ? 'page header' : (el.closest('.pv-section') && el.closest('.pv-section').querySelector('h2') ? el.closest('.pv-section').querySelector('h2').firstChild.textContent.trim() : 'page');
  const exempt = el => el.closest('button:disabled, input:disabled, select:disabled, textarea:disabled, [aria-disabled="true"], fieldset:disabled') ? 'disabled control' : '';
  const spots = el => spotlight.filter(([, s]) => el.closest(s)).map(([n]) => n);
  const ctxOf = el => { const c = el.closest('[data-pv-ctx]'); return c ? (c.closest('.pv-night') ? 'night panel' : 'states block') + ' / ' + c.dataset.pvCtx : ''; };
  const variant = el => { const b = el.closest('.arco-btn'); if (!b) return ''; const v = [...b.classList].find(c => /^arco-btn--(secondary|ghost|danger|quiet)$/.test(c)); return v ? v.slice(10) : 'primary'; };
  const items = [];
  const add = (el, text, rects, fg, kind) => {
    rects = rects.map(r => clip(el, r)).filter(r => r.r - r.l >= 2 && r.b - r.t >= 2).map(r => ({ l: r.l + ox, t: r.t + oy, r: r.r + ox, b: r.b + oy }));
    if (!rects.length) return;
    const cs = getComputedStyle(el), fs = parseFloat(cs.fontSize), fw = parseInt(cs.fontWeight, 10) || 400;
    const c = rgba(fg); c[3] *= opacity(el);
    const halo = el instanceof SVGElement && cs.stroke && cs.stroke !== 'none' && parseFloat(cs.strokeWidth) > 0 && /^stroke/.test(cs.paintOrder);
    const c0 = el.closest('[data-pv-ctx]');
    const cov = ctxOf(el) ? { ctx: ctxOf(el), bare: el.parentElement === c0 && el.tagName === 'SPAN' && !el.getAttribute('class'), field: kind === 'placeholder' ? el.tagName.toLowerCase() : '', btn: exempt(el) ? '' : variant(el) } : null;
    items.push({ text: text.slice(0, 40), el: name(el), where: where(el), fg: c, large: fs >= 24 || (fs >= 18.66 && fw >= 700), fs, exempt: exempt(el), filter: filter(el), spots: spots(el), halo, cov });
    items[items.length - 1].rects = rects;
  };
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  for (let node; (node = walker.nextNode());) {
    const text = node.nodeValue.replace(/\\s+/g, ' ').trim();
    const el = node.parentElement;
    if (!text || !el || el.closest('script, style, title, desc, noscript, option, textarea')) continue;
    const cs = getComputedStyle(el);
    if (cs.visibility !== 'visible') continue;
    const range = document.createRange(); range.selectNodeContents(node);
    add(el, text, [...range.getClientRects()].map(r => ({ l: r.left, t: r.top, r: r.right, b: r.bottom })), el instanceof SVGElement ? cs.fill : cs.color);
  }
  const ctx = document.createElement('canvas').getContext('2d');
  const controls = root.matches && root.matches('input, select, textarea') ? [root] : [...root.querySelectorAll('input:not([type=hidden]):not([type=checkbox]):not([type=radio]), select, textarea')];
  for (const el of controls) {
    const cs = getComputedStyle(el);
    if (cs.visibility !== 'visible' || cs.display === 'none') continue;
    let text = el.tagName === 'SELECT' ? (el.selectedOptions[0] || {}).text || '' : el.value, fg = cs.color, kind = 'value';
    if (!text && el.placeholder) { text = el.placeholder; fg = getComputedStyle(el, '::placeholder').color; kind = 'placeholder'; }
    if (!text) continue;
    const b = el.getBoundingClientRect(), px = k => parseFloat(cs[k]) || 0;
    const l = b.left + px('borderLeftWidth') + px('paddingLeft'), r = b.right - px('borderRightWidth') - px('paddingRight');
    const t = b.top + px('borderTopWidth') + px('paddingTop'), bt = b.bottom - px('borderBottomWidth') - px('paddingBottom');
    ctx.font = cs.font; const tw = Math.min(r - l, ctx.measureText(text.split('\\n')[0]).width);
    const x0 = cs.textAlign === 'center' ? (l + r - tw) / 2 : (cs.textAlign === 'right' || cs.textAlign === 'end') ? r - tw : l;
    const lh = Math.min(bt - t, parseFloat(cs.lineHeight) || px('fontSize') * 1.3), y0 = el.tagName === 'TEXTAREA' ? t : (t + bt - lh) / 2;
    add(el, kind + ': ' + text, [{ l: x0, t: y0, r: x0 + tw, b: y0 + lh }], fg, kind);
  }
  return items;
})`;

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.CHROMIUM || undefined, args: ['--no-sandbox', '--disable-dev-shm-usage'] });
  const out = [], summary = [], spot = [];
  let totalFails = 0;

  for (const mode of MODES) {
    const ctx = await browser.newContext({ viewport: { width: 1440, height: 900 }, reducedMotion: 'reduce', colorScheme: mode.scheme || 'light' });
    const page = await ctx.newPage();
    await page.route(/^https?:/, r => r.abort());
    await page.goto('file://' + file, { waitUntil: 'load' });
    await page.evaluate(({ night, host, css }) => {
      const top = document.getElementById('top');
      if (night) top.classList.add('arco-night');
      if (host) {
        const st = document.createElement('style'); st.textContent = css;
        document.head.insertBefore(st, document.querySelector('link[href="theme.css"]'));
        const wrap = document.createElement('div'); wrap.id = '5250'; top.parentNode.insertBefore(wrap, top); wrap.appendChild(top);
      }
    }, { night: mode.night, host: mode.host, css: HOST_CSS });
    await page.evaluate(() => document.fonts.ready);
    await page.mouse.move(0, 0);
    const rows = [];
    const record = (state, item, m, min) => {
      const pass = item.exempt ? null : (m.r >= min && !item.filter);
      rows.push({ state, item, m, min, pass });
    };

    // 1. every text item at rest, full page
    await page.evaluate(() => window.scrollTo(0, 0));
    const items = await page.evaluate(`${COLLECT}(document.getElementById('top'), true, ${JSON.stringify(SPOTLIGHT)})`);
    const style = await page.addStyleTag({ content: TRANSPARENT_TEXT });
    const full = decodePNG(await page.screenshot({ fullPage: true }));
    await style.evaluate(s => s.remove());
    for (const it of items) if (!it.halo) record('rest', it, measure(it, full), it.large ? 3 : 4.5);
    // SVG text drawn over a halo (paint-order: stroke): the glyph's background is the halo, so
    // compare a normal screenshot with one whose text fill is transparent but halo visible. The
    // pixels that differ are the glyph; the second screenshot gives what lies under each of them.
    const haloItems = items.filter(it => it.halo);
    if (haloItems.length) {
      const normal = decodePNG(await page.screenshot({ fullPage: true }));
      const st = await page.addStyleTag({ content: '.arco-app svg text, .arco-app svg tspan { fill: transparent !important; }' });
      const under = decodePNG(await page.screenshot({ fullPage: true }));
      await st.evaluate(s => s.remove());
      for (const it of haloItems) {
        const qs = []; let worst = null;
        for (const r of it.rects) for (let y = Math.floor(r.t); y <= Math.ceil(r.b); y++) for (let x = Math.floor(r.l); x <= Math.ceil(r.r); x++) {
          const a = normal.at(x, y), u = under.at(x, y);
          if (Math.abs(a[0] - u[0]) + Math.abs(a[1] - u[1]) + Math.abs(a[2] - u[2]) < 60) continue;   // not a glyph pixel
          const q = ratio(over(it.fg, u), u); qs.push([q, u]);
        }
        qs.sort((p, q) => p[0] - q[0]);
        if (qs.length) { const [q, u] = qs[Math.floor(qs.length * 0.05)]; worst = { r: q, fg: hex(over(it.fg, u)), bg: hex(u) }; }
        else { worst = { r: 1, fg: hex(it.fg), bg: 'no glyph pixels' }; }
        it.el += ` (glyph on halo, ${qs.length} px, 5th percentile)`;
        record('rest', it, worst, it.large ? 3 : 4.5);
      }
    }

    // disabled buttons must look different from their enabled twin (same classes, same panel)
    const twins = await page.evaluate(() => {
      const top = document.getElementById('top'), key = b => [...b.classList].sort().join(' '), out = [];
      const off = b => b.disabled || b.getAttribute('aria-disabled') === 'true';
      top.querySelectorAll('.arco-btn').forEach(d => {
        if (!off(d) || !d.getBoundingClientRect().width) return;
        let twin = null;
        for (let sc = d.parentElement; sc && !twin; sc = sc === top ? null : sc.parentElement) twin = [...sc.querySelectorAll('.arco-btn')].find(b => !off(b) && key(b) === key(d)) || null;
        const a = getComputedStyle(d), props = ['backgroundColor', 'color', 'borderTopColor'];
        const name = key(d) + (d.disabled ? ' :disabled' : ' [aria-disabled]') + ' "' + d.textContent.trim().replace(/\s+/g, ' ') + '"';
        const where = d.closest('.pv-night') ? 'night panel' : d.closest('.pv-states') ? 'states block' : 'page';
        if (!twin) { out.push({ name, where, twin: false }); return; }
        const b = getComputedStyle(twin);
        out.push({ name, where, twin: true, same: props.every(p => a[p] === b[p]), dis: props.map(p => a[p]).join(' / '), en: props.map(p => b[p]).join(' / ') });
      });
      return out;
    });
    for (const t of twins) rows.push({ state: 'disabled vs enabled', diff: true, item: { text: t.name, where: t.where, exempt: '', filter: '', spots: [] }, m: { r: 0, fg: '', bg: '' }, t, pass: t.twin && !t.same });

    // 2. hover: every element a theme.css :hover rule applies to
    const targetCount = await page.evaluate(sels => {
      const top = document.getElementById('top'); let n = 0;
      top.querySelectorAll(sels.join(',')).forEach(el => { const b = el.getBoundingClientRect(); if (b.width > 0 && b.height > 0 && getComputedStyle(el).visibility === 'visible') el.setAttribute('data-pv-hover', n++); });
      return n;
    }, HOVER_TARGETS);
    for (let i = 0; i < targetCount; i++) {
      const sel = `[data-pv-hover="${i}"]`;
      const box = await page.evaluate(s => { const el = document.querySelector(s); el.scrollIntoView({ block: 'center', inline: 'nearest' }); const b = el.getBoundingClientRect(); return { x: b.left + Math.min(b.width / 2, 40), y: b.top + b.height / 2 }; }, sel);
      await page.mouse.move(box.x, box.y);
      const hovered = await page.evaluate(s => document.querySelector(s).matches(':hover'), sel);
      const its = await page.evaluate(`${COLLECT}(document.querySelector('${sel}'), false, ${JSON.stringify(SPOTLIGHT)})`);
      if (!its.length) { await page.mouse.move(0, 0); continue; }
      const st = await page.addStyleTag({ content: TRANSPARENT_TEXT });
      const shot = decodePNG(await page.screenshot());
      await st.evaluate(s => s.remove());
      for (const it of its) {
        if (!hovered) it.filter = it.filter || 'hover did not apply';
        record('hover', it, measure(it, shot), it.large ? 3 : 4.5);
      }
      await page.mouse.move(0, 0);
    }

    // 3. keyboard focus rings (non-text contrast 3:1 against the surrounding pixels)
    await page.keyboard.press('Tab');   // keyboard modality, so :focus-visible matches programmatic focus
    const focusCount = await page.evaluate(() => {
      let n = 0;
      document.getElementById('top').querySelectorAll('a[href], button:not(:disabled), input:not(:disabled):not([type=hidden]), select:not(:disabled), textarea:not(:disabled)').forEach(el => {
        const b = el.getBoundingClientRect(); if (b.width > 0 && b.height > 0 && getComputedStyle(el).visibility === 'visible') el.setAttribute('data-pv-focus', n++);
      });
      return n;
    });
    // The indicator is whatever focus changes. Screenshot focused and blurred; around the
    // perimeter (3 points per side, scanning 2 px inside the border box to 6 px outside) take the
    // pixels that changed and the contrast between their focused and blurred colour. Every
    // perimeter point must reach 3:1, so an unchanged border (an invalid field) is not a ring.
    for (let i = 0; i < focusCount; i++) {
      const sel = `[data-pv-focus="${i}"]`;
      const info = await page.evaluate(([s, spot]) => {
        const el = document.querySelector(s); el.scrollIntoView({ block: 'center', inline: 'nearest' }); el.focus();
        const b = el.getBoundingClientRect();
        return { box: { l: b.left, t: b.top, r: b.right, b: b.bottom }, name: el.tagName.toLowerCase() + '.' + (el.getAttribute('class') || '').split(/\s+/).join('.'),
          text: (el.innerText || el.value || el.getAttribute('aria-label') || '').trim().replace(/\s+/g, ' ').slice(0, 30),
          where: el.closest('.pv-night') ? 'night panel' : el.closest('.pv-states') ? 'states block' : el.closest('.pv-hero') ? 'hero' : 'page',
          spots: spot.filter(([, q]) => el.closest(q)).map(([n]) => n),
          cov: el.closest('[data-pv-ctx]') ? { ctx: (el.closest('.pv-night') ? 'night panel' : 'states block') + ' / ' + el.closest('[data-pv-ctx]').dataset.pvCtx,
            btn: el.matches('.arco-btn') ? ((([...el.classList].find(c => /^arco-btn--(secondary|ghost|danger|quiet)$/.test(c))) || 'arco-btn--primary').slice(10)) : '',
            field: el.matches('[placeholder]') ? el.tagName.toLowerCase() : '' } : null };
      }, [sel, SPOTLIGHT]);
      const focused = decodePNG(await page.screenshot());
      await page.evaluate(s => document.querySelector(s).blur(), sel);
      const blurred = decodePNG(await page.screenshot());
      const { l, t, r, b } = info.box, pts = [];
      for (const f of [0.25, 0.5, 0.75]) { const x = l + (r - l) * f, y = t + (b - t) * f; pts.push([x, t, 0, -1], [x, b, 0, 1], [l, y, -1, 0], [r, y, 1, 0]); }
      let worst = null;
      for (const [x0, y0, dx, dy] of pts) {
        let best = { r: 1, fg: '', bg: '' };
        for (let o = -2; o <= 6; o++) {
          const fa = focused.at(x0 + dx * o, y0 + dy * o), bl = blurred.at(x0 + dx * o, y0 + dy * o);
          if (Math.abs(fa[0] - bl[0]) + Math.abs(fa[1] - bl[1]) + Math.abs(fa[2] - bl[2]) < 30) continue;   // unchanged by focus
          const q = ratio(fa, bl); if (q > best.r) best = { r: q, fg: hex(fa), bg: hex(bl) };
        }
        if (!best.fg) { const p = blurred.at(x0, y0); best = { r: 1, fg: 'no change', bg: hex(p) }; }
        if (!worst || best.r < worst.r) worst = best;
      }
      rows.push({ state: 'focus ring', item: { text: info.text, el: info.name, where: info.where, exempt: '', filter: '', spots: info.spots, cov: info.cov }, m: worst, min: 3, pass: worst.r >= 3 });
    }
    await page.evaluate(() => document.activeElement && document.activeElement.blur());

    // 4. header logos at least 24 px high
    const logos = await page.evaluate(() => [...document.querySelectorAll('#top .arco-header__logo')].filter(i => getComputedStyle(i).display !== 'none' && i.getBoundingClientRect().width > 0)
      .map(i => ({ src: i.getAttribute('src'), h: i.getBoundingClientRect().height, where: i.closest('.pv-night') ? 'night panel header' : i.closest('.arco-header--night') ? 'arco-header--night' : i.closest('.pv-states') ? 'states block header' : 'page header' })));
    for (const lg of logos) rows.push({ state: 'logo height', item: { text: lg.src.replace('logo/', ''), el: 'img.arco-header__logo', where: lg.where, exempt: '', filter: '', spots: [] }, m: { r: lg.h, fg: '', bg: '' }, min: 24, pass: lg.h >= 24 - 0.01, logo: true });

    // 5. coverage: every component that paints a background (data-pv-ctx, in both copies of the
    // states block) must have had, measured and passing in this mode: its bare text child at rest,
    // the placeholder of an empty input and of an empty textarea at rest, and each of the five
    // enabled button variants at rest, under :hover and as a focus ring. A missing specimen or a
    // measurement that never happened fails here, so the matrix cannot silently shrink.
    const ctxNames = await page.evaluate(() => [...document.querySelectorAll('#top [data-pv-ctx]')].map(c => (c.closest('.pv-night') ? 'night panel' : 'states block') + ' / ' + c.dataset.pvCtx));
    if (!ctxNames.length) rows.push({ state: 'coverage', cov: true, item: { text: 'no data-pv-ctx components found', where: 'page', exempt: '', filter: '', spots: [] }, m: { r: 0 }, pass: false });
    for (const cn of ctxNames) {
      const mine = rows.filter(r => r.item.cov && r.item.cov.ctx === cn);
      const has = (st, f) => { const h = mine.filter(r => r.state === st && f(r.item.cov)); return h.length > 0 && h.every(r => r.pass === true); };
      const need = [['bare text, rest', has('rest', c => c.bare)], ['input placeholder, rest', has('rest', c => c.field === 'input')], ['textarea placeholder, rest', has('rest', c => c.field === 'textarea')]];
      for (const v of ['primary', 'secondary', 'ghost', 'danger', 'quiet']) {
        need.push([v + ' rest', has('rest', c => c.btn === v)], [v + ' hover', has('hover', c => c.btn === v)], [v + ' focus', has('focus ring', c => c.btn === v)]);
      }
      need.push(['input focus', has('focus ring', c => c.field === 'input')], ['textarea focus', has('focus ring', c => c.field === 'textarea')]);
      const missing = need.filter(([, ok]) => !ok).map(([n]) => n);
      rows.push({ state: 'coverage', cov: true, item: { text: cn, where: cn.split(' / ')[0], exempt: '', filter: '', spots: [] }, m: { r: need.length - missing.length }, need: need.length, missing, pass: !missing.length });
    }

    // report
    const fails = rows.filter(r => r.pass === false), exempt = rows.filter(r => r.pass === null);
    totalFails += fails.length;
    const count = st => rows.filter(r => r.state === st).length;
    summary.push(`${mode.name}: ${rows.length} checks (${count('rest')} text at rest, ${count('hover')} under :hover on ${targetCount} targets, ${count('focus ring')} focus rings, ${count('disabled vs enabled')} disabled/enabled pairs, ${count('logo height')} logos, ${count('coverage')} components covered), ${fails.length} failing, ${exempt.length} exempt`);
    const line = r => r.cov === true
      ? `${r.pass ? 'PASS' : 'FAIL'}  ${String(r.m.r).padStart(2)}/${r.need || 0} required checks  ${mode.name} | coverage | ${r.item.text}${r.missing && r.missing.length ? ': missing or failing ' + r.missing.join(', ') : ''}`
      : r.diff
      ? `${r.pass ? 'PASS' : 'FAIL'}  ${mode.name} | disabled vs enabled | ${r.item.where} | ${r.item.text}: ${!r.t.twin ? 'no enabled twin to compare' : r.t.same ? 'IDENTICAL to enabled (' + r.t.en + ')' : 'disabled ' + r.t.dis + ' vs enabled ' + r.t.en}`
      : r.logo
      ? `${r.pass ? 'PASS' : 'FAIL'}  ${r.m.r.toFixed(1).padStart(5)}px >= 24px  ${mode.name} | ${r.item.where} | logo ${r.item.text}`
      : `${r.pass === null ? 'EXEMPT' : r.pass ? 'PASS' : 'FAIL'}  ${r.m.r.toFixed(2).padStart(5)}:1 (>= ${r.min})  ${r.m.fg} on ${r.m.bg}  ${mode.name} | ${r.state} | ${r.item.where} | ${r.item.el} "${r.item.text}"${r.item.cov ? '  [component ' + r.item.cov.ctx + ']' : ''}${r.item.filter ? '  [' + r.item.filter + ']' : ''}${r.pass === null ? ' (' + r.item.exempt + ')' : ''}`;
    for (const r of rows) if (VERBOSE || r.pass !== true || r.logo || r.diff || r.cov === true || (r.item.el || '').includes('glyph on halo')) out.push(line(r));
    for (const [nm] of SPOTLIGHT) for (const st of ['rest', 'hover', 'focus ring']) {
      const hit = rows.filter(r => r.state === st && r.pass !== null && r.item.spots && r.item.spots.includes(nm));
      if (!hit.length) continue;
      const w = hit.reduce((a, b) => (b.m.r < a.m.r ? b : a));
      spot.push(`${hit.every(h => h.pass) ? 'PASS' : 'FAIL'}  worst ${w.m.r.toFixed(2).padStart(5)}:1  ${w.m.fg} on ${w.m.bg}  ${mode.name} | ${nm}, ${st} (${hit.length} ${st === 'focus ring' ? 'focus rings, focused vs blurred, >= 3' : 'text items'})`);
    }
    await ctx.close();
  }
  await browser.close();

  console.log(out.join('\n'));
  console.log('\nSpotlight (worst text item per named combination):\n' + spot.join('\n'));
  console.log('\nHover targets read from theme.css: ' + HOVER_TARGETS.join(' | '));
  console.log('\n' + summary.join('\n'));
  console.log(`\n${totalFails} failing in total`);
  process.exit(totalFails ? 1 : 0);
})();
