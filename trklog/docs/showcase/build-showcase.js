#!/usr/bin/env node
'use strict';
/*
 * Builds the self-contained before/after showcase page
 * trklog/docs/showcase/arco-ux-before-after.html from:
 *
 *   content.js                    the words, Italian and English, scene by scene
 *   captures/rpg-path.json        the RPG's own 5250 captures of the presenter
 *                                 script (tools/run-rpg-path.py): the "before"
 *   captures/after/<shot>-it|en.webp the branded UI at the same moments
 *                                 (tools/capture-after.js): the "after"
 *   trklog/brand/                 theme tokens, Hanken Grotesk, logo
 *   nodeapps/trklog/ui/web/i18n/  the catalogue sample and its counts
 *   trklog/tlloadm.msgf, tldeptm.msgf   the Italian message texts
 *
 * Everything is inlined: CSS, JS, fonts (base64 WOFF2), logo (SVG data URI)
 * and screenshots (WebP, encoded by Chromium).  The page makes no network
 * request.  The 5250 screens are drawn as text from the captures, with the
 * colour, reverse image and underline of each field's 5250 attribute byte.
 *
 *   PLAYWRIGHT_CORE=<dir>/playwright-core [CHROME=<chrome>] \
 *   node trklog/docs/showcase/build-showcase.js [--quality 0.8] [--out <file>]
 */
const fs = require('fs');
const os = require('os');
const path = require('path');

const HERE = __dirname;
const ROOT = path.resolve(HERE, '../../..');
const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const OUT = path.resolve(opt('--out', path.join(HERE, 'arco-ux-before-after.html')));
const QUALITY = Number(opt('--quality', 0.8));
const C = require('./content.js');

function playwright() {
  for (const t of [process.env.PLAYWRIGHT_CORE, 'playwright-core', '/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core'].filter(Boolean)) {
    try { return require(t); } catch (e) { /* next */ }
  }
  throw new Error('playwright-core not found: set PLAYWRIGHT_CORE');
}
function chrome() {
  if (process.env.CHROME) return process.env.CHROME;
  const base = path.join(os.homedir(), '.cache/ms-playwright');
  const dirs = fs.existsSync(base) ? fs.readdirSync(base).filter((d) => /^chromium-\d+$/.test(d)).sort().reverse() : [];
  for (const d of dirs) { const p = path.join(base, d, 'chrome-linux64/chrome'); if (fs.existsSync(p)) return p; }
  return undefined;
}

const esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
/** Both languages of a text, the inactive one hidden by CSS (html[lang]). Text may hold trusted inline HTML. */
const bi = (t, tag) => `<${tag || 'span'} class="l-it" lang="it">${t.it}</${tag || 'span'}><${tag || 'span'} class="l-en" lang="en">${t.en}</${tag || 'span'}>`;
const attrs = (name, t) => `data-${name}-it="${esc(t.it)}" data-${name}-en="${esc(t.en)}" ${name}="${esc(t.it)}"`;
const nfIt = (n) => String(n).replace(/\B(?=(\d{3})+(?!\d))/g, '.');
const nfEn = (n) => String(n).replace(/\B(?=(\d{3})+(?!\d))/g, ',');

// ------------------------------------------------------------------ the 5250 screens
function decodeAttr(a) {
  const n = parseInt(String(a || '20'), 16);
  const low = n & 7;
  if (low === 7) return { nd: true };
  const g = n & 0x38;
  const two = (low & 2) !== 0;
  const color = g === 0x28 ? 'red' : g === 0x30 ? (two ? 'yellow' : 'turquoise') : g === 0x38 ? (two ? 'blue' : 'pink') : (two ? 'white' : 'green');
  return { color, ri: (low & 1) === 1, ul: (low & 4) === 4 };
}

/**
 * One capture -> HTML.  Characters come from the composited buffer; the
 * attribute of each cell from the fields of every layer, a window clearing
 * what it covers first.  Window fields are placed one column right of
 * layer.col + col, as Genie composes them (checked against every buffer).
 */
function grid5250(cap) {
  const rows = cap.buffer.map((l) => (l + ' '.repeat(80)).slice(0, 80).split(''));
  const at = rows.map(() => new Array(80).fill(null));
  cap.layers.forEach((lay, i) => {
    const dr = i ? lay.row : 0;
    const dc = i ? lay.col + 1 : 0;
    if (i) {
      for (let r = lay.row; r <= lay.row + lay.height + 1; r++) {
        for (let c = lay.col; c <= lay.col + lay.width + 3; c++) {
          if (r >= 1 && r <= 24 && c >= 1 && c <= 80) at[r - 1][c - 1] = null;
        }
      }
    }
    for (const f of lay.fields) {
      const a = decodeAttr(f.attr);
      const r = f.row + dr;
      for (let k = 0; k < f.size; k++) {
        const c = f.col + dc + k;
        if (r < 1 || r > 24 || c < 1 || c > 80) continue;
        at[r - 1][c - 1] = a;
        if (a.nd) rows[r - 1][c - 1] = ' ';
      }
    }
  });
  return { rows, at };
}

/** Row r (0-based) of a grid, columns c0..c1-1, as coloured spans. */
function runs(g, r, c0, c1) {
  let out = '';
  let cur;
  let run = '';
  const flush = () => {
    if (!run) return;
    const a = cur || { color: 'green' };
    const cls = a.nd ? 'c-green' : `c-${a.color}${a.ri ? ' ri' : ''}${a.ul ? ' ul' : ''}`;
    out += `<span class="${cls}">${esc(run)}</span>`;
    run = '';
  };
  for (let c = c0; c < c1; c++) {
    const a = g.at[r][c];
    const key = a ? JSON.stringify(a) : 'null';
    if (cur === undefined || key !== (cur ? JSON.stringify(cur) : 'null')) { flush(); cur = a; }
    run += g.rows[r][c];
  }
  flush();
  return out;
}

function render5250(cap, extra) {
  const g = grid5250(cap);
  const html = g.rows.map((_, r) => `<div class="t-row">${runs(g, r, 0, 80)}</div>`).join('');
  return `<div class="t5250-screen">${html}${extra || ''}</div>`;
}

/** A piece of a 5250 screen: {row, col, len, rows} or {find, row}; returns 0-based {r, c, len, rows}. */
function locate(cap, seg, where) {
  const rows = seg.rows || 1;
  if (seg.find) {
    const cand = seg.row ? [seg.row - 1] : cap.buffer.map((_, i) => i);
    for (const r of cand) {
      const c = (cap.buffer[r] || '').indexOf(seg.find);
      if (c >= 0) return { r, c, len: seg.len || seg.find.length, rows };
    }
    throw new Error(`${where}: "${seg.find}" is not on the 5250 screen${seg.row ? ' at row ' + seg.row : ''}`);
  }
  const c = (seg.col || 1) - 1;
  return { r: seg.row - 1, c, len: Math.min(seg.len || 80 - c, 80 - c), rows };
}

/** Pieces of a screen as a small terminal; a gap row between pieces that are not adjacent. */
function snippet5250(cap, segs, where) {
  const g = grid5250(cap);
  const locs = segs.map((sg) => locate(cap, sg, where));
  const width = Math.max(...locs.map((l) => l.len));
  let html = '';
  let last = null;
  for (const l of locs) {
    if (last !== null && l.r !== last + 1) html += '<div class="t-row t-gap">⋯</div>';
    for (let k = 0; k < l.rows; k++) html += `<div class="t-row">${runs(g, l.r + k, l.c, l.c + l.len)}</div>`;
    last = l.r + l.rows - 1;
  }
  return `<div class="snip" style="--n:${width}"><div class="t5250 t5250--snip">${html}</div></div>`;
}

/** Highlight boxes over a rendered 5250 screen, in character cells. */
function boxes5250(cap, segs, attr, label, where, margin) {
  return segs.map((sg, k) => {
    const l = locate(cap, sg, where);
    const n = k === 0 && label ? `<b class="hl__n">${label}</b>` : '';
    // margin: the number sits outside the 80 columns, on the box's first row, so it covers no character
    return `<span class="hl hl--b" ${attr} aria-hidden="true" style="--r:${l.r};--c:${l.c};--w:${l.len};--h:${l.rows}">${margin ? '' : n}</span>`
      + (margin && n ? `<span class="hl hl-m" ${attr} aria-hidden="true" style="--r:${l.r}">${n}</span>` : '');
  }).join('');
}

// ------------------------------------------------------------------ images
async function encodeImages(files) {
  const browser = await playwright().chromium.launch({ executablePath: chrome() });
  const page = await browser.newPage();
  const out = {};
  try {
    for (const f of files) {
      const b64 = fs.readFileSync(f).toString('base64');
      out[f] = await page.evaluate(async ({ src, q }) => {
        const img = new Image();
        img.src = src;
        await img.decode();
        const cv = document.createElement('canvas');
        cv.width = img.naturalWidth; cv.height = img.naturalHeight;
        cv.getContext('2d').drawImage(img, 0, 0);
        return { url: cv.toDataURL('image/webp', q), w: img.naturalWidth, h: img.naturalHeight };
      }, { src: 'data:image/webp;base64,' + b64, q: QUALITY });
      if (!out[f].url.startsWith('data:image/webp')) throw new Error('Chromium did not encode WebP for ' + f);
    }
  } finally { await browser.close(); }
  return out;
}

// ------------------------------------------------------------------ catalogue
function msgfTexts(file) {
  const m = {};
  const re = /addmsgd\s+msgid\((\w+)\)[^\n]*?\smsg\('((?:[^']|'')*)'\)/gi;
  let x;
  const src = fs.readFileSync(file, 'utf8');
  while ((x = re.exec(src))) m[x[1].toUpperCase()] = x[2].replace(/''/g, "'");
  return m;
}

function catalogue() {
  const dir = path.join(ROOT, 'nodeapps/trklog/ui/web/i18n');
  const files = ['glossary.json', 'shell.json', 'tlloadr.json', 'tldeptr.json'];
  const rows = files.map((f) => {
    const d = JSON.parse(fs.readFileSync(path.join(dir, f), 'utf8'));
    const n = f === 'glossary.json' ? d.terms.length + Object.keys(d.keys).length
      : ['text', 'ui', 'messages'].reduce((s, k) => s + (d[k] ? Object.keys(d[k]).length : 0), 0);
    const parts = f === 'glossary.json' ? `${d.terms.length} + ${Object.keys(d.keys).length}`
      : ['text', 'ui', 'messages'].filter((k) => d[k]).map((k) => Object.keys(d[k]).length).join(' + ');
    return { f, n, parts, d };
  });
  const G = rows[0].d;
  const L = rows[2].d;
  const D = rows[3].d;
  const terms = ['Linea', 'Viaggio', 'Semirimorchio', 'Trattore (stradale)', 'Patentino ADR', 'Posti pallet', 'Portata (utile)',
    'Piano di carico', 'Saturazione', 'Divieto di carico in comune', 'Alimentare (HACCP)', 'Vino e olio / Linea Verde',
    'Orario limite (cut-off)', 'Consegna promessa', 'Divieto di circolazione (mezzi pesanti)', 'Traghetto']
    .map((it) => {
      const t = G.terms.find((x) => x.it === it);
      if (!t) throw new Error('glossary term not found: ' + it);
      return t;
    });
  const keyTexts = [
    ['F3', 'Fine', L], ['F4', 'Richies.', L], ['F5', 'Aggiorna', L], ['F6', 'Semirim.', L], ['F9', 'Carico auto', L],
    ['F10', 'Riepilogo', L], ['F11', 'Coppie vietate', L], ['F12', 'Annulla', L],
    ['F7', 'Giorno prec.', D], ['F8', 'Giorno succ.', D], ['F9', 'Divieti', D], ['F10', 'Conferma', D], ['F11', 'Da programmare', D],
  ].map(([k, it, cat]) => {
    const en = cat.text[it] || cat.ui[it];
    if (!en) throw new Error('key text not in the catalogue: ' + it);
    return { it: k + '=' + it, en: k + '=' + en, prog: cat === L ? 'TLLOADR' : 'TLDEPTR' };
  });
  const itL = msgfTexts(path.join(ROOT, 'trklog/tlloadm.msgf'));
  const itD = msgfTexts(path.join(ROOT, 'trklog/tldeptm.msgf'));
  const msgs = ['TLL0025', 'TLL0022', 'TLL0035', 'TLL0030', 'TLL0031', 'TLL0012', 'TLD0115', 'TLD0117', 'TLD0120', 'TLD0123', 'TLD0119', 'TLD0114']
    .map((id) => {
      const it = (id.startsWith('TLL') ? itL : itD)[id];
      const en = (id.startsWith('TLL') ? L : D).messages[id];
      if (!it || !en) throw new Error('message not found: ' + id);
      const ph = (s) => (s.match(/&\d/g) || []).sort().join(',');
      if (ph(it) !== ph(en)) throw new Error('placeholders differ for ' + id);
      return { id, it, en };
    });
  return { rows: rows.map(({ f, n, parts }) => ({ f, n, parts })), total: rows.reduce((s, r) => s + r.n, 0), terms, keyTexts, msgs, msgIt: Object.assign({}, itL, itD), msgEn: Object.assign({}, L.messages, D.messages) };
}

// ------------------------------------------------------------------ brand
function brandCss() {
  const dir = path.join(ROOT, 'trklog/brand');
  let css = fs.readFileSync(path.join(dir, 'theme.css'), 'utf8');
  css = css.replace(/url\('fonts\/([\w-]+\.woff2)'\)/g, (m, f) => `url(data:font/woff2;base64,${fs.readFileSync(path.join(dir, 'fonts', f)).toString('base64')})`);
  if (/url\((?!data:)/.test(css)) throw new Error('theme.css still references an external url()');
  return css;
}
const svgUri = (f) => 'data:image/svg+xml;base64,' + fs.readFileSync(path.join(ROOT, 'trklog/brand/logo', f)).toString('base64');

// ------------------------------------------------------------------ page
async function main() {
  const rec = JSON.parse(fs.readFileSync(path.join(HERE, 'captures/rpg-path.json'), 'utf8'));
  const caps = {};
  const steps = {};
  rec.programs.forEach((p) => p.steps.forEach((s) => { if (s.shot) { caps[s.shot] = s.capture; steps[s.shot] = s; } }));
  const shots = C.scenes.map((s) => s.shot);
  for (const s of shots) if (!caps[s]) throw new Error('no RPG capture for ' + s);
  const pngs = [];
  for (const s of shots) for (const l of ['it', 'en']) {
    const f = path.join(HERE, 'captures/after', `${s}-${l}.webp`);
    if (!fs.existsSync(f)) throw new Error('missing ' + f);
    pngs.push(f);
  }
  const img = await encodeImages(pngs);
  const imgOf = (s, l) => img[path.join(HERE, 'captures/after', `${s}-${l}.webp`)];
  const cat = catalogue();
  const ui = C.ui;
  const ui2 = C.ui2;

  // ---------------------------------------------------------------- UI panels at each moment (tools/capture-after.js)
  const REG = JSON.parse(fs.readFileSync(path.join(HERE, 'captures/after/regions.json'), 'utf8'));
  const matchOk = (e, m, lang) => {
    if (!m) return true;
    const list = Array.isArray(m) ? m : [typeof m === 'object' ? m[lang] : m];
    return list.some((x) => e.text.includes(x));
  };
  /** The box (screenshot px) of the panels a glance names: union of its parts, padded, optionally a fraction of it. */
  const uiBox = (shot, lang, spec, where) => {
    const reg = REG.shots[shot] && REG.shots[shot][lang];
    if (!reg) throw new Error(`${where}: no regions recorded for ${shot} (${lang}); run tools/capture-after.js`);
    let x0 = Infinity; let y0 = Infinity; let x1 = -Infinity; let y1 = -Infinity;
    for (const p of spec.parts) {
      const e = (reg[p.sel] || []).filter((x) => matchOk(x, p.match, lang))[p.i || 0];
      if (!e) throw new Error(`${where}: no ${p.sel}${p.match ? ' containing ' + JSON.stringify(p.match) : ''} in ${shot} (${lang})`);
      if (e.cut > 0.1) throw new Error(`${where}: ${p.sel} in ${shot} (${lang}) is ${Math.round(e.cut * 100)}% off screen or scrolled out of its panel`);
      x0 = Math.min(x0, e.x); y0 = Math.min(y0, e.y); x1 = Math.max(x1, e.x + e.w); y1 = Math.max(y1, e.y + e.h);
    }
    const pd = Array.isArray(spec.pad) ? spec.pad : new Array(4).fill(spec.pad || 0);   // top right bottom left
    x0 -= pd[3]; y0 -= pd[0]; x1 += pd[1]; y1 += pd[2];
    if (spec.sub) {
      const [fx, fy, fw, fh] = spec.sub; const w = x1 - x0; const h = y1 - y0;
      x0 += fx * w; y0 += fy * h; x1 = x0 + fw * w; y1 = y0 + fh * h;
    }
    const whole = (x1 - x0) * (y1 - y0);
    x0 = Math.max(0, Math.round(x0)); y0 = Math.max(0, Math.round(y0));
    x1 = Math.min(REG.width, Math.round(x1)); y1 = Math.min(REG.height, Math.round(y1));
    if (x1 - x0 < 20 || y1 - y0 < 12) throw new Error(`${where}: the box of ${shot} (${lang}) is empty`);
    // a panel the screenshot cuts off would show the wrong thing: pick a moment where it is on screen
    if ((x1 - x0) * (y1 - y0) < whole * 0.9) throw new Error(`${where}: the box of ${shot} (${lang}) is more than 10% outside the ${REG.width}x${REG.height} screenshot`);
    return { x: x0, y: y0, w: x1 - x0, h: y1 - y0 };
  };
  const pct = (v, of) => (v / of * 100).toFixed(3) + '%';
  /** The UI panel cropped out of the scene's own screenshot (the image data is copied at load). */
  const crop = (shot, lang, b) => `<div class="crop crop--${lang}" lang="${lang}" style="aspect-ratio:${b.w} / ${b.h};width:min(100%, calc(${b.w}px * var(--crop-zoom, 1.3)), calc(var(--crop-h) * ${(b.w / b.h).toFixed(4)}))"><img data-from="#${shot} .frame__after .shot--${lang}" src="${BLANK}" alt="" style="width:${pct(REG.width, b.w)};left:${pct(-b.x, b.w)};top:${pct(-b.y, b.h)}"></div>`;
  const glancesOf = (sc) => (C.glances[sc.shot] || []);
  /** Highlight boxes of a scene's glances over its stage: character cells on the 5250, percentages on the screenshots. */
  const stageMarks = (sc) => {
    const gl = glancesOf(sc);
    const before = gl.map((g, k) => boxes5250(caps[sc.shot], g.five, `data-g="${k + 1}"`, String(k + 1), `${sc.shot} glance ${k + 1}`)).join('');
    const after = gl.map((g, k) => ['it', 'en'].map((l) => {
      const b = uiBox(sc.shot, l, g.ui, `${sc.shot} glance ${k + 1}`);
      return `<span class="hl hl--a hl--${l}" data-g="${k + 1}" aria-hidden="true" style="left:${pct(b.x, REG.width)};top:${pct(b.y, REG.height)};width:${pct(b.w, REG.width)};height:${pct(b.h, REG.height)}"><b class="hl__n">${k + 1}</b></span>`;
    }).join('')).join('');
    return { before, after };
  };
  const glancesHtml = (sc) => {
    const gl = glancesOf(sc);
    if (!gl.length) return '';
    return `
  <div class="glances">
    <h4 class="glances__h">${ICON_EYE}${bi(ui2.seen)}</h4>
    <p class="glances__lead">${bi(ui2.seenLead)}</p>
    <div class="glances__list">${gl.map((g, k) => {
      const bx = uiBox(sc.shot, 'it', g.ui, `${sc.shot} glance ${k + 1}`);
      const wide = bx.w / bx.h > 7;   // a table row: the web side goes under the 5250 one, full width
      return `
      <figure class="glance${wide ? ' glance--wide' : ''}" data-g="${k + 1}" tabindex="0">
        <figcaption class="glance__h"><b class="glance__n">${k + 1}</b> ${bi(g.title)}</figcaption>
        <div class="glance__pair">
          <div class="glance__side glance__side--b"><span class="glance__l">${bi(ui2.on5250)}</span>${snippet5250(caps[sc.shot], g.five, `${sc.shot} glance ${k + 1}`)}</div>
          <span class="glance__arrow" aria-hidden="true">${ICON_ARROW}</span>
          <div class="glance__side glance__side--a"><span class="glance__l">${bi(ui2.onWeb)}</span>${['it', 'en'].map((l) => crop(sc.shot, l, uiBox(sc.shot, l, g.ui, `${sc.shot} glance ${k + 1}`))).join('')}</div>
        </div>
        <p class="glance__t">${bi(g.text)}</p>
      </figure>`;
    }).join('')}
    </div>
  </div>`;
  };

  // message line of each scene: the 5250's own row 24, and the program's message id
  const msgLine = (s) => caps[s].buffer[23].trim();

  const stage = (sc, idx, opts) => {
    const it = imgOf(sc.shot, 'it');
    const en = imgOf(sc.shot, 'en');
    const act = C.acts.find((a) => a.id === sc.act);
    const marks = opts && opts.copy ? { before: '', after: '' } : stageMarks(sc);
    const mode = opts && opts.mode || 'compare';
    // screenshots start in Italian: the English one is hidden until the stage switches
    const hide = (layer) => ((layer === 'before' && mode === 'after') || (layer === 'it' && mode === 'before') || layer === 'en' ? ' aria-hidden="true"' : '');
    return `
<div class="stage" data-mode="${mode}" data-shot="${sc.shot}" data-screen-lang="it">
  <div class="stage__bar" role="group" ${attrs('aria-label', ui.viewMode)}>
    <div class="seg" role="radiogroup" ${attrs('aria-label', ui.viewMode)}>
      <button type="button" class="seg__b" data-set-mode="before" role="radio" aria-checked="${mode === 'before'}">${bi(ui.before)}</button>
      <button type="button" class="seg__b" data-set-mode="after" role="radio" aria-checked="${mode === 'after'}">${bi(ui.after)}</button>
      <button type="button" class="seg__b" data-set-mode="compare" role="radio" aria-checked="${mode === 'compare'}">${bi(ui.compare)}</button>
    </div>
    <span class="stage__tags"><span class="tag tag--before">${bi(ui.beforeTag)} ${act.option[0]} · ${act.program}</span><span class="tag tag--after">${bi(ui.afterTag)} ${act.option[1]}</span></span>
    <div class="arco-lang stage__lang" role="group" ${attrs('aria-label', ui.screenLang)}>
      <button type="button" data-set-screen="it" aria-pressed="true" ${attrs('title', ui.screenLang)}>IT</button>
      <button type="button" data-set-screen="en" aria-pressed="false" ${attrs('title', ui.screenLang)}>EN</button>
    </div>
  </div>
  <div class="frame" style="--pos:50%">
    <div class="frame__after">
      <img class="shot shot--it"${hide('it')} ${opts && opts.copy ? `data-from="#${sc.shot} .shot--it" src="${BLANK}"` : `src="${it.url}"`} width="${it.w}" height="${it.h}" ${attrs('alt', { it: ui.altAfter.it + ' (IT): ' + sc.title.it, en: ui.altAfter.en + ' (IT): ' + sc.title.en })} decoding="async">
      <img class="shot shot--en"${hide('en')} ${opts && opts.copy ? `data-from="#${sc.shot} .shot--en" src="${BLANK}"` : `src="${en.url}"`} width="${en.w}" height="${en.h}" ${attrs('alt', { it: ui.altAfter.it + ' (EN): ' + sc.title.it, en: ui.altAfter.en + ' (EN): ' + sc.title.en })} decoding="async">
      ${marks.after}
    </div>
    <div class="frame__before"${hide('before')} role="img" ${attrs('aria-label', { it: ui.altBefore.it + ': ' + sc.title.it, en: ui.altBefore.en + ': ' + sc.title.en })}>
      <div class="t5250">${render5250(caps[sc.shot], marks.before)}</div>
    </div>
    <div class="frame__handle" aria-hidden="true"><span></span></div>
    <input class="frame__range" type="range" min="0" max="100" value="50" ${attrs('aria-label', ui.slider)}>
  </div>
</div>`;
  };

  const principleById = Object.fromEntries(C.principles.map((p) => [p.id, p]));
  const sceneHtml = (sc, i) => {
    const n = i + 1;
    const msg = sc.msg ? `<div class="msg"><span class="msg__id">${sc.msg}</span><span class="l-it msg__t" lang="it">${esc(msgLine(sc.shot))}</span><span class="l-en msg__t" lang="en">${esc(enMessage(sc, cat, caps))}</span><span class="msg__src">${bi(ui.msgOnScreen)}</span></div>` : '';
    return `
<section class="scene slide" id="${sc.shot}" data-scene="${n}" data-screen-lang="it" aria-labelledby="${sc.shot}-h">
  <header class="scene__head">
    <span class="scene__n">${bi(ui.scene)} ${n}<span class="scene__script" ${attrs('title', ui2.scriptTitle)}> · ${bi(ui2.script)} ${sc.script}</span></span>
    <h3 id="${sc.shot}-h" class="scene__title">${bi(sc.title)}</h3>
    <p class="scene__type"><span class="scene__type-l">${bi(ui.youDo)}</span> ${bi(sc.type)}</p>
  </header>
  <div class="scene__body">
    <div class="scene__visual">${stage(sc, i)}</div>
    <aside class="scene__notes">
      <p class="scene__lead">${bi(sc.lead)}</p>
      ${msg}
      <h4 class="notes__h">${bi(ui.presenter)}</h4>
      <ul class="say">${sc.say.map((t) => `<li>${bi(t)}</li>`).join('')}</ul>
      <p class="chips"><span class="chips__l">${bi(ui.principles)}</span> ${sc.ux.map((id) => `<a class="chip" href="#p-${id}">${bi(principleById[id].title)}</a>`).join('')}</p>
    </aside>
  </div>${glancesHtml(sc)}
</section>`;
  };

  const sceneIndex = Object.fromEntries(C.scenes.map((s, i) => [s.shot, i + 1]));
  const actHtml = (a) => {
    const scenes = C.scenes.map((s, i) => [s, i]).filter(([s]) => s.act === a.id);
    return `
<section class="act" id="${a.id}" aria-labelledby="${a.id}-h">
  <div class="act__intro slide" data-slide="act">
    <p class="arco-eyebrow">${bi(a.sub)}</p>
    <h2 id="${a.id}-h" class="act__title">${bi(a.title)}</h2>
    <p class="act__lead">${bi(a.intro)}</p>
  </div>
  ${scenes.map(([s, i]) => sceneHtml(s, i)).join('')}
</section>`;
  };

  const principlesHtml = C.principles.map((p) => `
  <article class="pr" id="p-${p.id}">
    <h3 class="pr__h">${bi(p.title)}</h3>
    <p class="pr__short">${bi(p.short)}</p>
    <p class="pr__body">${bi(p.body)}</p>
    ${p.where.length ? `<p class="pr__where"><span>${bi(ui.onScreen)}</span> ${p.where.map((w) => `<a href="#${w}">${bi(ui.scene)} ${sceneIndex[w]}</a>`).join(' ')}</p>` : ''}
    <details class="pr__how"><summary>${bi(ui.howWeKnow)}</summary><p>${bi(p.how)}</p></details>
  </article>`).join('');

  const T = C.translations;
  const trPicker = C.scenes.map((s, i) => `<button type="button" class="pick" data-pick="${s.shot}" aria-pressed="${i === 3 ? 'true' : 'false'}">${i + 1}. ${bi(s.title)}</button>`).join('');
  const first = C.scenes[3];
  const trPair = `
  <div class="pair" data-pair="${first.shot}">
    <figure class="pair__f"><figcaption>Italiano</figcaption><img id="pair-it" data-from="#${first.shot} .shot--it" src="${BLANK}" width="1440" height="900" alt="IT"></figure>
    <figure class="pair__f"><figcaption>English</figcaption><img id="pair-en" data-from="#${first.shot} .shot--en" src="${BLANK}" width="1440" height="900" alt="EN"></figure>
  </div>`;
  const catRows = cat.rows.map((r) => `<tr><td><code>${r.f}</code></td><td class="num">${r.parts} = <b>${r.n}</b></td><td>${bi(T.fileWhat[r.f])}</td></tr>`).join('');
  const termRows = cat.terms.map((t) => `<tr><td lang="it">${esc(t.it)}</td><td lang="en">${esc(t.en)}</td><td><code>${esc(t.short || '')}</code></td></tr>`).join('');
  const keyRows = cat.keyTexts.map((k) => `<tr><td lang="it"><code>${esc(k.it)}</code></td><td lang="en"><code>${esc(k.en)}</code></td><td>${k.prog}</td></tr>`).join('');
  const msgRows = cat.msgs.map((m) => `<tr><td><code>${m.id}</code></td><td lang="it">${hl(m.it)}</td><td lang="en">${hl(m.en)}</td></tr>`).join('');

  const stats = C.hero.stats.map(([n, t], i) => `<div class="stat"><span class="stat__n"><span class="l-it" lang="it">${n}</span><span class="l-en" lang="en">${C.hero.statsEn[i] || n}</span></span><span class="stat__t">${bi(t)}</span></div>`).join('');

  const navHtml = C.nav.map(([id, t]) => `<a href="#${id}" data-nav="${id}">${bi(t)}</a>`).join('');

  // ---------------------------------------------------------------- the 5250 today
  const B = C.before;
  const bcap = caps[B.shot];
  const msgCount = ['trklog/tlloadm.msgf', 'trklog/tldeptm.msgf'].reduce((n, f) => n + (fs.readFileSync(path.join(ROOT, f), 'utf8').match(/^\s*addmsgd\b/gim) || []).length, 0);
  const fillN = (t) => ({ it: t.it.replace('{n}', nfIt(msgCount)), en: t.en.replace('{n}', nfEn(msgCount)) });
  const pinMarks = B.pins.map((p, i) => boxes5250(bcap, p.five, `data-p="${i + 1}"`, String(i + 1), `before pin ${i + 1}`, true)).join('');
  const ruleRows = B.rules.map((shot) => {
    const sc = C.scenes.find((x) => x.shot === shot);
    if (!sc || !sc.msg) throw new Error(`before.rules: ${shot} is not a scene with a message`);
    return `<div class="rule"><span class="rule__id">${sc.msg}</span><div class="rule__line"><div class="t5250"><div class="t-row">${runs(grid5250(caps[shot]), 23, 0, 80)}</div></div></div></div>`;
  }).join('');
  const beforeHtml = `
<section class="before" id="prima" aria-labelledby="before-h">
  <div class="before__intro slide" data-slide="before">
    <p class="arco-eyebrow">${bi(B.eyebrow)}</p>
    <h2 id="before-h" class="sec-title">${bi(B.title)}</h2>
    <p class="sec-lead">${bi(B.lead)}</p>
    <div class="before__grid">
      <figure class="bscreen">
        <div class="bscreen__frame" role="img" ${attrs('aria-label', { it: ui.altBefore.it, en: ui.altBefore.en })}><div class="t5250">${render5250(bcap, pinMarks)}</div></div>
        <figcaption>${bi(B.screenCaption)}</figcaption>
      </figure>
      <div class="before__pins">
        <h3 class="sub-h">${bi(ui2.pinsLegend)}</h3>
        <ol class="pins">${B.pins.map((p, i) => `<li data-p="${i + 1}" tabindex="0"><b class="pin__n">${i + 1}</b><span>${bi(p.text)}</span></li>`).join('')}</ol>
      </div>
    </div>
  </div>
  <div class="before__rules slide" data-slide="before-rules">
    <h3 class="sub-title">${bi(B.rulesTitle)}</h3>
    <p class="before__rl">${bi(fillN(B.rulesLead))}</p>
    <div class="rules">${ruleRows}</div>
    <div class="before__foot">
      <div class="respect"><h3 class="sub-h">${bi(B.respectTitle)}</h3><ul>${B.respect.map((t) => `<li>${bi(t)}</li>`).join('')}</ul></div>
      <p class="bridge">${ICON_EYE}<span>${bi(B.bridge)}</span></p>
    </div>
  </div>
</section>`;

  // ---------------------------------------------------------------- what we could add next (not built)
  const N = C.next;
  const MK = require('./mocks.js')(bi);
  const costLabel = { ui: ui2.costUi, pgm: ui2.costPgm, mixed: ui2.costMixed };
  const ie = (d) => `<span class="lv lv--i-${d.impact}">${bi(ui2.impact)} <b>${bi(ui2[d.impact])}</b></span><span class="lv lv--e-${d.effort}">${bi(ui2.effort)} <b>${bi(ui2[d.effort])}</b></span>`;
  const ideaHtml = (d, i) => {
    if (!MK[d.id]) throw new Error('no sketch for idea ' + d.id);
    return `
  <article class="idea slide" id="idea-${d.id}" data-slide="idea" aria-labelledby="idea-${d.id}-h">
    <div class="idea__mock"><div class="mock mock--${d.id}" role="img" ${attrs('aria-label', { it: `${ui2.concept.it}, ${ui2.notBuilt.it.toLowerCase()}: ${d.title.it}`, en: `${ui2.concept.en}, ${ui2.notBuilt.en.toLowerCase()}: ${d.title.en}` })}><span class="mock__tag">${bi(ui2.concept)}</span>${MK[d.id]}</div></div>
    <div class="idea__text">
      <p class="idea__n"><span class="nb">${bi(ui2.notBuilt)}</span><span class="idea__i">${i + 1} / ${N.ideas.length}</span></p>
      <h3 class="idea__h" id="idea-${d.id}-h">${bi(d.title)}</h3>
      <p class="idea__chips">${ie(d)}<span class="cost cost--${d.cost}">${bi(costLabel[d.cost])}</span></p>
      <dl class="idea__dl"><dt>${bi(ui2.gesture)}</dt><dd>${bi(d.gesture)}</dd><dt>${bi(ui2.posts)}</dt><dd>${bi(d.posts)}</dd><dt>${bi(ui2.equiv)}</dt><dd>${bi(d.equiv)}</dd></dl>
      <p class="idea__note">${bi(d.note)}</p>
    </div>
  </article>`;
  };
  const nextHtml = `
<section class="next" id="prossimi" aria-labelledby="next-h">
  <div class="next__head slide" data-slide="next">
    <p class="next__banner">${ICON_DRAFT}<span>${bi(N.eyebrow)}</span></p>
    <h2 id="next-h" class="sec-title">${bi(N.title)}</h2>
    <p class="sec-lead">${bi(N.lead)}</p>
    <div class="next__grid">
      <ol class="next__list">${N.ideas.map((d) => `<li><a href="#idea-${d.id}">${bi(d.title)}</a><span class="next__m">${ie(d)}<span class="cost cost--${d.cost} cost--dot" ${attrs('title', costLabel[d.cost])}></span></span></li>`).join('')}</ol>
      <div class="costs">${N.costs.map(([k, t]) => `<p class="costs__i"><span class="cost cost--${k}">${bi(costLabel[k])}</span><span>${bi(t)}</span></p>`).join('')}</div>
    </div>
  </div>
  <div class="ideas">${N.ideas.map(ideaHtml).join('')}</div>
</section>`;

  const P = C.proof;
  const hero = C.hero;
  const boardShot = C.scenes.find((s) => s.shot === 's07-board');


  const html = `<!DOCTYPE html>
<html lang="it">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; img-src data:; font-src data:; style-src 'unsafe-inline'; script-src 'unsafe-inline'; base-uri 'none'; form-action 'none'">
<title data-title-it="${esc(C.docTitle.it)}" data-title-en="${esc(C.docTitle.en)}">${esc(C.docTitle.it)}</title>
<link rel="icon" href="data:,">
<style>
${brandCss()}
${PAGE_CSS}
</style>
</head>
<body>
<div id="app" class="arco-app">
<a class="skip" href="#main">${bi(ui.skip)}</a>
<div class="accent" aria-hidden="true"></div>
<header class="arco-header top" id="top">
  <img class="arco-header__logo" src="${svgUri('logo-arco-spedizioni.svg')}" alt="Arco Spedizioni" width="132" height="30">
  <span class="arco-header__divider"></span>
  <p class="arco-header__title top__title">${bi(C.title)}<span class="arco-header__sub">TLLOADR · TLDEPTR · ${bi({ it: 'opzioni 12-15', en: 'options 12-15' })}</span></p>
  <div class="arco-header__meta top__ctl">
    <span class="top__clock"><span class="top__clock-l">${bi(hero.clock)}</span> <b>04/12/2026 18:30</b></span>
    <button type="button" class="arco-btn arco-btn--quiet arco-btn--sm" id="motion-btn" aria-pressed="false" ${attrs('title', ui.motionOn)}>${ICON_MOTION}<span>${bi(ui.motion)}</span></button>
    <div class="arco-lang" role="group" ${attrs('aria-label', ui.lang)}>
      <button type="button" data-lang="it" aria-pressed="true" lang="it">IT</button>
      <button type="button" data-lang="en" aria-pressed="false" lang="en">EN</button>
    </div>
    <button type="button" class="arco-btn arco-btn--secondary arco-btn--sm" id="present-btn" ${attrs('title', ui.presentHelp)}>${ICON_PLAY}<span>${bi(ui.present)}</span></button>
  </div>
</header>
<nav class="chapters" ${attrs('aria-label', ui.chapters)}>${navHtml}</nav>
<main id="main" tabindex="-1">

<section class="hero slide" id="prologo" aria-labelledby="hero-h" data-slide="hero">
  <div class="hero__text">
    <p class="arco-eyebrow">${bi(hero.eyebrow)}</p>
    <h1 id="hero-h" class="hero__title">${bi(hero.title)}</h1>
    <p class="hero__lead">${bi(hero.lead)}</p>
    <p class="hero__clock">${ICON_CLOCK}<span><b>${bi(hero.clock)}: 04/12/2026 18:30</b><br>${bi(hero.clockNote)}</span></p>
    <div class="ba">
      <div class="ba__c ba__c--before"><h2 class="ba__h">${bi(hero.before)}</h2><p>${bi(hero.beforeText)}</p></div>
      <div class="ba__c ba__c--after"><h2 class="ba__h">${bi(hero.after)}</h2><p>${bi(hero.afterText)}</p></div>
    </div>
    <p class="hero__how">${bi(hero.howTo)}</p>
  </div>
  <figure class="hero__visual hero__5250">
    <div class="bscreen__frame hero__frame" role="img" ${attrs('aria-label', { it: ui.altBefore.it + ': ' + boardShot.title.it, en: ui.altBefore.en + ': ' + boardShot.title.en })}><div class="t5250">${render5250(caps[boardShot.shot])}</div></div>
    <figcaption>${bi(ui2.heroCaption)}</figcaption>
  </figure>
  <div class="stats">${stats}</div>
</section>

${beforeHtml}

<section class="cmp" id="confronto" aria-labelledby="cmp-h">
  <p class="arco-eyebrow">${bi(ui2.cmpEyebrow)}</p>
  <h2 id="cmp-h" class="sec-title">${bi(ui2.cmpTitle)}</h2>
  <p class="sec-lead">${bi(ui2.cmpLead)}</p>
  ${stage(boardShot, 0, { copy: true })}
</section>

${C.acts.map(actHtml).join('')}

<section class="ux slide-group" id="ux" aria-labelledby="ux-h">
  <div class="sec-head slide" data-slide="ux">
    <h2 id="ux-h" class="sec-title">${bi(C.uxIntro.title)}</h2>
    <p class="sec-lead">${bi(C.uxIntro.lead)}</p>
    <div class="prs">${principlesHtml}</div>
  </div>
</section>

${nextHtml}

<section class="tr" id="traduzioni" aria-labelledby="tr-h">
  <div class="slide" data-slide="tr">
    <h2 id="tr-h" class="sec-title">${bi(T.title)}</h2>
    <p class="sec-lead">${bi(T.lead)}</p>
    <div class="picker" role="group" ${attrs('aria-label', T.pick)}>${trPicker}</div>
    ${trPair}
  </div>
  <div class="tr__cat">
    <h3 class="sub-title">${bi(T.catalogue)}: <span class="l-it" lang="it">${nfIt(cat.total)} voci</span><span class="l-en" lang="en">${nfEn(cat.total)} entries</span></h3>
    <p>${bi(T.catalogueLead)}</p>
    <table class="tbl"><thead><tr><th>${bi(T.file)}</th><th class="num">${bi(T.entries)}</th><th>${bi(T.what)}</th></tr></thead>
      <tbody>${catRows}</tbody><tfoot><tr><td>${bi(T.total)}</td><td class="num"><b><span class="l-it" lang="it">${nfIt(cat.total)}</span><span class="l-en" lang="en">${nfEn(cat.total)}</span></b></td><td><code>nodeapps/trklog/ui/web/i18n/</code></td></tr></tfoot></table>
    <div class="tr__grid">
      <div><h4 class="sub-h">${bi(T.glossary)}</h4>
        <table class="tbl tbl--sm"><thead><tr><th>${bi(T.termIt)}</th><th>${bi(T.termEn)}</th><th>5250</th></tr></thead><tbody>${termRows}</tbody></table></div>
      <div><h4 class="sub-h">${bi(T.keys)}</h4>
        <table class="tbl tbl--sm"><thead><tr><th>${bi(T.termIt)}</th><th>${bi(T.termEn)}</th><th></th></tr></thead><tbody>${keyRows}</tbody></table></div>
    </div>
    <h4 class="sub-h">${bi(T.messages)}</h4>
    <table class="tbl tbl--sm tbl--msg"><thead><tr><th>ID</th><th>${bi(T.termIt)}</th><th>${bi(T.termEn)}</th></tr></thead><tbody>${msgRows}</tbody></table>
  </div>
</section>

<section class="proof slide" id="prova" aria-labelledby="proof-h" data-slide="proof">
  <h2 id="proof-h" class="sec-title">${bi(P.title)}</h2>
  <p class="sec-lead">${bi(P.lead)}</p>
  <div class="proof__grid">
    <dl class="proof__list">${P.rows.map(([a, b]) => `<div><dt>${bi(a)}</dt><dd>${bi(b)}</dd></div>`).join('')}</dl>
    <div class="proof__run"><h3 class="sub-h">${bi(P.run)}</h3><p>${bi(P.runText)}</p><p class="proof__m">${bi(P.measured)}</p></div>
  </div>
</section>
</main>
<footer class="foot">
  <img src="${svgUri('logo-arco-spedizioni-footer.svg')}" alt="Arco Spedizioni" width="120" height="27">
  <p class="foot__tag">${C.footer.tagline.en}</p>
  <p class="foot__credits">${bi(C.footer.credits)}</p>
</footer>
<div class="pbar" id="pbar" hidden>
  <button type="button" class="arco-btn arco-btn--ghost arco-btn--sm" id="p-prev">${bi(ui.prev)}</button>
  <span id="p-count" aria-live="polite"></span>
  <button type="button" class="arco-btn arco-btn--secondary arco-btn--sm" id="p-next">${bi(ui.next)}</button>
  <span class="pbar__help">${bi(ui.presentHelp)}</span>
  <button type="button" class="arco-btn arco-btn--quiet arco-btn--sm" id="p-exit">${bi(ui.exit)}</button>
</div>
</div>
<script>
var UI = ${JSON.stringify({ motionOn: ui.motionOn, motionOff: ui.motionOff })};
${PAGE_JS}
</script>
</body>
</html>
`;
  if (/(?:src|href)="(?:https?:)?\/\//i.test(html) || /url\((?!data:)['"]?https?:/i.test(html)) throw new Error('the page references a network URL');
  fs.writeFileSync(OUT, html);
  const mb = (fs.statSync(OUT).size / 1048576).toFixed(2);
  console.log(`wrote ${path.relative(ROOT, OUT)}: ${mb} MB, ${C.scenes.length} scenes, ${pngs.length} screenshots, catalogue ${cat.total} entries`);
}

/** English text of the scene's program message: the catalogue's text with the RPG's arguments. */
function enMessage(sc, cat, caps) {
  const it = cat.msgIt[sc.msg];
  const en = cat.msgEn[sc.msg];
  const line = caps[sc.shot].buffer[23].trim();
  // recover the arguments by matching the Italian template against line 24
  const parts = it.split(/(&\d)/);
  let re = '^';
  const order = [];
  parts.forEach((p) => {
    if (/^&\d$/.test(p)) { re += '(.*?)'; order.push(p); } else re += p.replace(/[.*+?^${}()|[\]\\]/g, '\\$&').replace(/\s+/g, '\\s+');
  });
  re += '(?:\\s+\\+)?\\s*$';
  const m = new RegExp(re).exec(line);
  if (!m) throw new Error(`${sc.shot}: line 24 "${line}" does not match ${sc.msg} "${it}"`);
  const val = {};
  order.forEach((k, i) => { val[k] = m[i + 1].trim(); });
  // English number punctuation for numeric arguments, as the web UI shows them
  const enNum = (v) => (/^\d{1,3}(\.\d{3})+(,\d+)?$|^\d+,\d+$/.test(v) ? v.replace(/\./g, '\u0001').replace(/,/g, '.').replace(/\u0001/g, ',') : v);
  return en.replace(/&\d/g, (k) => enNum(val[k] !== undefined ? val[k] : k));
}

/** A message template with its placeholders highlighted. */
function hl(s) { return esc(s).replace(/&amp;(\d)/g, '<b class="ph">&amp;$1</b>'); }

// a 1x1 transparent GIF: the src of an image whose data is copied from a scene at load
const BLANK = 'data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7';
const ICON_MOTION = '<svg class="ic" viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12h9M4 7h13M4 17h6" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"/><circle cx="19" cy="15" r="3" fill="none" stroke="currentColor" stroke-width="2"/></svg>';
const ICON_PLAY = '<svg class="ic" viewBox="0 0 24 24" aria-hidden="true"><rect x="3" y="4" width="18" height="13" rx="2" fill="none" stroke="currentColor" stroke-width="2"/><path d="M10 8.5v5l4-2.5z" fill="currentColor"/><path d="M8 21h8M12 17v4" stroke="currentColor" stroke-width="2" stroke-linecap="round"/></svg>';
const ICON_EYE = '<svg class="ic" viewBox="0 0 24 24" aria-hidden="true"><path d="M2 12s3.6-7 10-7 10 7 10 7-3.6 7-10 7S2 12 2 12z" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/><circle cx="12" cy="12" r="3" fill="none" stroke="currentColor" stroke-width="2"/></svg>';
const ICON_ARROW = '<svg class="ic" viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12h15M13 6l6 6-6 6" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/></svg>';
const ICON_DRAFT = '<svg class="ic" viewBox="0 0 24 24" aria-hidden="true"><path d="M4 20h4L19 9l-4-4L4 16z" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"/><path d="M13 7l4 4" stroke="currentColor" stroke-width="2"/></svg>';
const ICON_CLOCK = '<svg class="ic ic--lg" viewBox="0 0 24 24" aria-hidden="true"><circle cx="12" cy="12" r="9" fill="none" stroke="currentColor" stroke-width="2"/><path d="M12 7v5l3 2" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"/></svg>';

const PAGE_CSS = fs.readFileSync(path.join(HERE, 'page.css'), 'utf8');
const PAGE_JS = fs.readFileSync(path.join(HERE, 'page.js'), 'utf8');

main().catch((e) => { console.error(e); process.exit(1); });
