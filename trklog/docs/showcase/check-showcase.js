#!/usr/bin/env node
'use strict';
/*
 * Checks the built showcase page (arco-ux-before-after.html) in headless
 * Chromium with every network request blocked, in Italian and English, at
 * 1280x720 and 1920x1080:
 *
 *   - no request leaves the file, no console error, no page error;
 *   - every image decodes (naturalWidth > 0), including the shared copies;
 *   - Italian is the default; the IT/EN switch changes <html lang>, the title
 *     and the visible text, is remembered after a reload, and ?lang= wins;
 *   - no visible text in the other language;
 *   - the Motion switch sets reduced motion and is remembered; a reader whose
 *     system asks for reduced motion gets it without touching the switch;
 *   - presenter mode: starts at the slide being read, steps 5250 -> web ->
 *     "seen, not remembered" -> next slide with the arrow keys, V toggles the
 *     seen view, Home/End, Esc leaves; every slide, in every view, fits the
 *     screen with nothing clipped;
 *   - the 5250 chapter: seven pins on a real screen, each lighting its box,
 *     eight real rejection lines; every glance pairs a 5250 snippet with a
 *     crop that has a size, and pointing at a glance lights both sides;
 *   - the next-steps chapter: ten ideas, each labelled not built, with a
 *     concept tag on its sketch, a cost label, what it posts and the 5250
 *     equivalent, in order of impact against effort;
 *   - no text overflows: no horizontal page scroll, no text outside the
 *     viewport, no text cut off by a clipping container (measured on the text
 *     itself, not on element boxes);
 *   - the opening is the 5250 alone, with no comparison control; the first
 *     comparison comes after the 5250 chapter, and whatever the reader chose
 *     there (or in any scene), the presenter's first slide is the 5250 alone;
 *   - assistive technology gets only the layers on show (Chromium's
 *     accessibility snapshot): Before the 5250, After the web screen in the
 *     chosen language, Compare both;
 *   - L in presenter mode switches the scene's glance crops with its screenshot;
 *   - the pin numbers of the 5250 chapter cover no character;
 *   - claims checked against the code: the key bar's texts (DDS text, or the
 *     program's abbreviation), the two kinds of evidence of the trust card,
 *     and the posts of the timeline concept against the recorded F4 prompt;
 *   - print: a PDF is produced (A4 landscape), one page per scene at least,
 *     in Italian and in English, with every concept card whole on one page;
 *     printing from the middle of a presentation prints the same whole page
 *     (opening and proof included) and returns to the slide.
 *
 *   PLAYWRIGHT_CORE=<dir>/playwright-core [CHROME=<chrome>] \
 *   node trklog/docs/showcase/check-showcase.js [--file arco-ux-before-after.html] [--shots DIR]
 *
 * --shots DIR also writes eight page screenshots and the two PDFs (Italian and
 * English) there.  Reading the printed pages needs pdftotext (poppler-utils).
 * Exit code 0 when every check passes.
 */
const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i >= 0 ? args[i + 1] : d; };
const HERE = __dirname;
const FILE = path.resolve(opt('--file', path.join(HERE, 'arco-ux-before-after.html')));
const SHOTS = opt('--shots', null);
const URL0 = 'file://' + FILE;
const ROOT = path.resolve(HERE, '../../..');
const read = (f) => fs.readFileSync(path.join(ROOT, f), 'utf8');
const SIZES = [[1280, 720], [1920, 1080]];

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

let pass = 0;
const fails = [];
function check(name, ok, detail) {
  if (ok) pass++; else fails.push(name + (detail ? ': ' + detail : ''));
  console.log(`${ok ? 'PASS' : 'FAIL'}  ${name}${!ok && detail ? '\n      ' + detail : ''}`);
}

/** In the page: text that overflows the viewport or is cut off by a clipping ancestor. */
function textAudit(scope) {
  const root = scope ? document.querySelector(scope) : document.body;
  const vw = document.documentElement.clientWidth;
  const out = [];
  const clipOf = (el) => {
    const boxes = [];
    for (let e = el; e && e !== document.body; e = e.parentElement) {
      const cs = getComputedStyle(e);
      if (cs.overflowX !== 'visible' || cs.overflowY !== 'visible') boxes.push(e);
    }
    return boxes;
  };
  const w = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  for (let n = w.nextNode(); n; n = w.nextNode()) {
    if (!n.nodeValue.trim()) continue;
    const el = n.parentElement;
    if (!el || el.closest('.sr-only, [hidden], .frame__range, .skip')) continue;
    const r = document.createRange(); r.selectNodeContents(n);
    const rects = [...r.getClientRects()].filter((x) => x.width > 0 && x.height > 0);
    if (!rects.length) continue;
    const cs = getComputedStyle(el);
    if (cs.visibility === 'hidden' || Number(cs.opacity) === 0) continue;
    const label = (el.className && typeof el.className === 'string' ? '.' + el.className.split(' ')[0] : el.tagName.toLowerCase()) + ' "' + n.nodeValue.trim().slice(0, 40) + '"';
    for (const x of rects) {
      if (x.right > vw + 1 || x.left < -1) { out.push('outside the viewport: ' + label); break; }
    }
    for (const c of clipOf(el)) {
      const b = c.getBoundingClientRect();
      const ccs = getComputedStyle(c);
      // a text-overflow:ellipsis box shows "..." on purpose: it counts only if it actually truncates
      if (ccs.textOverflow === 'ellipsis' && c.scrollWidth <= c.clientWidth + 1) continue;
      const bad = rects.some((x) => x.right > b.right + 1 || x.left < b.left - 1 || x.bottom > b.bottom + 1 || x.top < b.top - 1);
      if (bad) {
        out.push('cut off by .' + (c.className.split ? c.className.split(' ')[0] : c.tagName) + ': ' + label);
        break;
      }
    }
  }
  if (document.documentElement.scrollWidth > vw + 1) out.unshift('the page scrolls sideways: ' + document.documentElement.scrollWidth + ' > ' + vw);
  return [...new Set(out)];
}

(async () => {
  const html = fs.readFileSync(FILE, 'utf8');
  const mb = fs.statSync(FILE).size / 1048576;
  check('file size under 12 MB', mb < 12, mb.toFixed(2) + ' MB');
  check('no network URL in the file', !/(?:src|href)\s*=\s*["']?(?:https?:)?\/\//i.test(html) && !/url\(\s*["']?(?:https?:)?\/\//i.test(html) && !/@import/i.test(html));

  const browser = await playwright().chromium.launch({ executablePath: chrome() });
  try {
    const open = async (w, h, query = '', ctxOpt = {}) => {
      const ctx = ctxOpt.ctx || await browser.newContext({ viewport: { width: w, height: h }, ...(ctxOpt.reducedMotion ? { reducedMotion: 'reduce' } : {}) });
      const page = await ctx.newPage();
      const log = { requests: [], errors: [] };
      await page.route('**/*', (r) => {
        const u = r.request().url();
        if (u === URL0 || u.startsWith(URL0 + '?') || u.startsWith('data:')) return r.continue();
        log.requests.push(u); return r.abort();
      });
      page.on('console', (m) => { if (m.type() === 'error') log.errors.push(m.text()); });
      page.on('pageerror', (e) => log.errors.push(e.message));
      page.on('requestfailed', (q) => { if (!q.url().startsWith('data:') && !log.requests.includes(q.url())) log.requests.push(q.url()); });
      await page.goto(URL0 + query);
      await page.waitForFunction(() => window.ArcoShowcase && [...document.images].every((i) => i.complete));
      return { ctx, page, log };
    };
    const showAll = (page) => page.evaluate(() => document.querySelectorAll('.reveal').forEach((e) => e.classList.add('in')));
    const clickAt = async (page, sel) => { const b = await page.locator(sel).first().boundingBox(); await page.mouse.click(b.x + b.width / 2, b.y + b.height / 2); };

    for (const [W, H] of SIZES) {
      const tag = `${W}x${H}`;
      // ---------------------------------------------------------------- defaults, images, language
      const { ctx, page, log } = await open(W, H);
      const st0 = await page.evaluate(() => ({ lang: document.documentElement.lang, title: document.title, motion: document.documentElement.getAttribute('data-motion') }));
      check(`${tag} opens in Italian`, st0.lang === 'it' && /Prima e dopo/.test(st0.title), JSON.stringify(st0));
      check(`${tag} full motion by default`, st0.motion === null, String(st0.motion));
      // the opening shows the original interface only, with no control to change that:
      // the first comparison comes after the 5250 chapter
      const hero0 = await page.evaluate(() => {
        const h = document.getElementById('prologo');
        const f = h.querySelector('.hero__frame').getBoundingClientRect();
        const at = (fx, fy) => { const e = document.elementFromPoint(f.left + f.width * fx, f.top + f.height * fy); return e && e.closest('.hero__frame') ? '5250' : (e && e.className) || 'none'; };
        const cmp = document.getElementById('confronto');
        return {
          controls: h.querySelectorAll('.stage, .seg, [data-set-mode], [data-set-screen], .frame__range').length,
          webImages: h.querySelectorAll('img.shot, .frame__after').length,
          screen: !!h.querySelector('.t5250 .t-row'), at: [at(0.2, 0.5), at(0.8, 0.5)],
          cmpAfterBefore: !!cmp && !!(document.getElementById('prima').compareDocumentPosition(cmp) & Node.DOCUMENT_POSITION_FOLLOWING),
          cmpControl: !!(cmp && cmp.querySelector('.stage [data-set-mode="compare"]')),
        };
      });
      check(`${tag} the opening is the 5250 alone, with no comparison control; the comparison comes after the 5250 chapter`,
        hero0.controls === 0 && hero0.webImages === 0 && hero0.screen && hero0.at.every((x) => x === '5250') && hero0.cmpAfterBefore && hero0.cmpControl, JSON.stringify(hero0));
      const imgs = await page.evaluate(() => [...document.images].map((i) => ({ ok: i.complete && i.naturalWidth > 0, w: i.naturalWidth, id: i.id || i.className || i.alt })));
      const bad = imgs.filter((i) => !i.ok || i.w <= 1);
      check(`${tag} every image decodes, the glance crops included (${imgs.length})`, imgs.length >= 32 + 2 * 15 && !bad.length, JSON.stringify(bad.slice(0, 5)));
      // the page's bilingual text: one span per language; the catalogue tables show both on purpose
      const otherLang = (l) => page.evaluate((x) => [...document.querySelectorAll(`.l-${x}`)].filter((e) => e.getClientRects().length).length, l);
      check(`${tag} IT: no English text visible`, await otherLang('en') === 0);

      for (const L of ['it', 'en']) {
        if (L === 'en') {
          await clickAt(page, '.top [data-lang="en"]');
          const s = await page.evaluate(() => ({ lang: document.documentElement.lang, title: document.title, store: localStorage.getItem('arco-showcase-lang'), screens: [...document.querySelectorAll('.stage')].every((x) => x.getAttribute('data-screen-lang') === 'en') }));
          check(`${tag} the EN switch changes lang, title and screens`, s.lang === 'en' && /Before and after/.test(s.title) && s.store === 'en' && s.screens, JSON.stringify(s));
          check(`${tag} EN: no Italian text visible`, await otherLang('it') === 0);
        }
        await showAll(page);
        await page.evaluate(() => document.querySelectorAll('.stage').forEach((s) => s.setAttribute('data-mode', 'compare')));
        const audit = await page.evaluate(textAudit, null);
        check(`${tag} ${L.toUpperCase()}: no text overflows`, !audit.length, audit.slice(0, 8).join('\n      '));
        await page.evaluate(() => document.querySelectorAll('.stage').forEach((s) => window.ArcoShowcase.setMode(s, 'compare')));
        if (SHOTS && W === 1280 && L === 'it') {
          await page.evaluate(() => window.scrollTo({ top: 0, behavior: 'instant' })); await page.waitForTimeout(400);
          await page.screenshot({ path: path.join(SHOTS, 'showcase-1-opening-it-1280.png') });
          await page.evaluate(() => document.getElementById('ux').scrollIntoView({ behavior: 'instant' })); await page.waitForTimeout(400);
          await page.screenshot({ path: path.join(SHOTS, 'showcase-3-ux-case-it-1280.png') });
          await page.evaluate(() => window.scrollTo({ top: document.getElementById('confronto').getBoundingClientRect().top + scrollY - 112, behavior: 'instant' })); await page.waitForTimeout(600);
          await page.screenshot({ path: path.join(SHOTS, 'showcase-8-first-compare-it-1280.png') });
        }
        if (SHOTS && W === 1920 && L === 'en') {
          await page.evaluate(() => document.getElementById('s09-late').scrollIntoView({ behavior: 'instant' })); await page.waitForTimeout(400);
          await page.screenshot({ path: path.join(SHOTS, 'showcase-2-scene-en-1920.png') });
        }
      }
      // ---------------------------------------------------------------- the 5250 chapter, the glances, the ideas
      await clickAt(page, '.top [data-lang="it"]');
      const ch = await page.evaluate(() => {
        const vis = (e) => !!(e && e.getClientRects().length);
        const pins = [...document.querySelectorAll('.pins li[data-p]')];
        const marks = pins.map((li) => document.querySelectorAll(`.bscreen .hl[data-p="${li.getAttribute('data-p')}"]`).length);
        const glances = [...document.querySelectorAll('.glance')];
        const crops = glances.map((g) => [...g.querySelectorAll('.crop')].filter(vis).map((c) => { const r = c.getBoundingClientRect(); return [Math.round(r.width), Math.round(r.height)]; })[0] || [0, 0]);
        const ideas = [...document.querySelectorAll('.idea')];
        // the order is impact against effort: impact minus effort never goes up
        const rank = { high: 3, medium: 2, low: 1 };
        const lv = (d, k) => (d.querySelector(`.lv[class*="lv--${k}-"]`).className.match(new RegExp(`lv--${k}-(\\w+)`)) || [])[1];
        const imp = ideas.map((d) => `${lv(d, 'i')}/${lv(d, 'e')}`);
        const score = ideas.map((d) => rank[lv(d, 'i')] - rank[lv(d, 'e')]);
        return {
          nav: ['prima', 'prossimi'].every((id) => document.getElementById(id) && document.querySelector(`.chapters a[data-nav="${id}"]`)),
          pins: pins.length, marks, rules: document.querySelectorAll('.rule .t5250').length,
          glances: glances.length, snippets: glances.filter((g) => g.querySelector('.snip .t-row')).length, crops,
          ideas: ideas.length,
          notBuilt: ideas.filter((d) => vis(d.querySelector('.nb')) && vis(d.querySelector('.mock .mock__tag')) && d.querySelector('.cost') && d.querySelectorAll('.idea__dl dd').length >= 3).length,
          ordered: score.every((x, i) => i === 0 || x <= score[i - 1]) && score.every((x) => !Number.isNaN(x)), imp,
          banner: vis(document.querySelector('.next__banner')),
        };
      });
      check(`${tag} the two new chapters are in the page and in the chapter bar`, ch.nav);
      check(`${tag} the 5250 chapter: 7 pins, each with its box on the screen; 8 rejection lines`, ch.pins === 7 && ch.marks.every((n) => n >= 1) && ch.rules === 8, JSON.stringify({ pins: ch.pins, marks: ch.marks, rules: ch.rules }));
      check(`${tag} ${ch.glances} glances, each a 5250 snippet and a crop with a size`, ch.glances >= 15 && ch.snippets === ch.glances && ch.crops.every(([w, h]) => w >= 120 && h >= 24), JSON.stringify(ch.crops));
      check(`${tag} 10 ideas, each not built, with a concept tag, a cost, what it posts and the 5250 equivalent`, ch.ideas === 10 && ch.notBuilt === 10 && ch.banner, JSON.stringify({ ideas: ch.ideas, notBuilt: ch.notBuilt }));
      check(`${tag} the ideas come in order of impact against effort`, ch.ordered, ch.imp.join(' '));
      // pointing at a pin or a glance lights its boxes, on the 5250 and on the web screen
      await page.evaluate(() => document.querySelector('.pins li[data-p="3"]').scrollIntoView({ block: 'center', behavior: 'instant' }));
      await page.hover('.pins li[data-p="3"]');
      const pinLit = await page.evaluate(() => [...document.querySelectorAll('.bscreen .hl.is-on')].map((h) => h.getAttribute('data-p')));
      await page.evaluate(() => document.querySelector('#s04-autofill .glance').scrollIntoView({ block: 'center', behavior: 'instant' }));
      await page.hover('#s04-autofill .glance');
      const glLit = await page.evaluate(() => [...document.querySelectorAll('#s04-autofill .hl.is-on')].filter((h) => getComputedStyle(h).display !== 'none').map((h) => h.className));
      check(`${tag} pointing at a pin or a glance lights its boxes`, pinLit.length >= 1 && pinLit.every((x) => x === '3') && glLit.some((c) => /hl--b/.test(c)) && glLit.some((c) => /hl--a/.test(c)), JSON.stringify({ pinLit, glLit }));
      await page.mouse.move(2, 2);
      // the pin numbers stand left of column 1: no 5250 character under them
      const pinNums = await page.evaluate(() => {
        const scr = document.querySelector('.bscreen .t5250-screen').getBoundingClientRect();
        const nums = [...document.querySelectorAll('.bscreen .hl__n')];
        return { n: nums.length, inBox: document.querySelectorAll('.bscreen .hl--b .hl__n').length, over: nums.filter((b) => { const r = b.getBoundingClientRect(); return !(r.width > 0) || r.right > scr.left + 0.5; }).map((b) => b.textContent) };
      });
      check(`${tag} the 5250 chapter's pin numbers sit in the margin and cover no character`, pinNums.n === 7 && pinNums.inBox === 0 && !pinNums.over.length, JSON.stringify(pinNums));
      // every scene names its scene in the presenter script too
      const scr = await page.evaluate(() => [...document.querySelectorAll('.scene')].map((sc) => [sc.id, sc.querySelector('.scene__script').innerText.trim()]));
      check(`${tag} every scene shows its script scene number (page scene 11 = script scene 9)`, scr.length === 16 && scr.every(([, t]) => /copione \d+/.test(t)) && /copione 9$/.test(scr.find(([id]) => id === 's09-late')[1]), JSON.stringify(scr.slice(0, 3)));

      // accessibility: only the layers on show, in step with the mode and the screenshot language
      const ax = {};
      for (const sl of ['it', 'en']) {
        await page.click(`#confronto [data-set-screen="${sl}"]`);
        for (const mode of ['before', 'after', 'compare']) {
          await page.click(`#confronto [data-set-mode="${mode}"]`);
          const snap = await page.locator('#confronto .frame').ariaSnapshot();
          ax[`${mode}/${sl}`] = snap.split('\n').filter((l) => /^\s*- '?img\b/.test(l)).map((l) => /5250/.test(l) && !/\((IT|EN)\)/.test(l) ? '5250' : /\(IT\)/.test(l) ? 'web IT' : /\(EN\)/.test(l) ? 'web EN' : l.trim());
        }
      }
      const want = { 'before/it': ['5250'], 'after/it': ['web IT'], 'compare/it': ['web IT', '5250'], 'before/en': ['5250'], 'after/en': ['web EN'], 'compare/en': ['web EN', '5250'] };
      const axOk = Object.keys(want).every((k) => JSON.stringify((ax[k] || []).slice().sort()) === JSON.stringify(want[k].slice().sort()));
      check(`${tag} the accessibility tree has only the layers on show (Before: 5250; After: web in the chosen language; Compare: both)`, axOk, JSON.stringify(ax));
      await page.click('#confronto [data-set-screen="it"]');

      // claims checked against the code they describe
      const texts = await page.evaluate(() => {
        const pr = (id) => { const e = document.getElementById('p-' + id); return e ? { it: [...e.querySelectorAll('.l-it')].map((x) => x.textContent).join(' '), en: [...e.querySelectorAll('.l-en')].map((x) => x.textContent).join(' ') } : null; };
        const idea = document.getElementById('idea-timeline');
        const mk = idea.querySelector('.mk-post');
        return {
          rec: pr('recognition'), trust: pr('trust'),
          tlGesture: { it: idea.querySelector('.idea__dl dd .l-it').textContent, en: idea.querySelector('.idea__dl dd .l-en').textContent },
          tlPosts: { it: idea.querySelectorAll('.idea__dl dd')[1].querySelector('.l-it').textContent, en: idea.querySelectorAll('.idea__dl dd')[1].querySelector('.l-en').textContent },
          tlSketch: { html: mk.innerHTML },
          itAll: [...document.querySelectorAll('.l-it')].map((e) => e.textContent).join(' '),
        };
      });
      const dl = read('trklog/qddssrc/tlloadd.dspf');
      const dd = read('trklog/qddssrc/tldeptd.dspf');
      const shell = read('nodeapps/trklog/ui/web/shell.js');
      const recOk = texts.rec && /CF06\(06 'Scegli semirimorchio'\)/.test(dl) && /F4=Richies\./.test(dd) && /F7=Giorno prec\./.test(dd) && /F8=Giorno succ\./.test(dd)
        && /function keyText\(k\)[\s\S]*?keyLabels/.test(shell)
        && ['it', 'en'].every((l) => texts.rec[l].includes('F6 Scegli semirimorchio') && texts.rec[l].includes('F4 Richies.') && texts.rec[l].includes('F7 Giorno prec.'))
        && !/per esteso: F6|full names/.test(texts.rec.it + texts.rec.en);
      check(`${tag} recognition card: keys are buttons with the program's text, abbreviations kept as written (DDS and shell.js agree)`, recOk, JSON.stringify(texts.rec).slice(0, 300));
      const tlm = read('nodeapps/trklog/ui/web/views/tlloadr-model.js');
      const tlv = read('nodeapps/trklog/ui/web/views/tlloadr.js');
      const mt = read('nodeapps/trklog/ui/test/model.test.js');
      const tdv = read('nodeapps/trklog/ui/web/views/tldeptr.js');
      const bb = read('nodeapps/trklog/ui/test/browser-board.js');
      const codeOk = /function cutoffLeft\(clockText, depText, cutText\)/.test(tlm) && /M\.cutoffLeft\('04\/12\/2026 18:30', '04\/12\/2026', '19:00'\), 30\)/.test(mt)
        && /M\.cutoffLeft\(clockText, depText, cutText\)/.test(tlv) && !/\bcheck\(/.test(tlv)
        && /function check\(node, ok, what\) \{\s*node\.setAttribute\('data-check', ok \? 'pass' : 'fail'\)/.test(tdv)
        && /check\(item, share === sh\[i\] && total === share \+ today/.test(tdv) && /check\(row, M\.tripBar\(/.test(tdv)
        && /\[data-check="fail"\]/.test(bb);
      const trustOk = texts.trust && ['it', 'en'].every((l) => texts.trust[l].includes('check()') && texts.trust[l].includes('cutoffLeft()') && texts.trust[l].includes('data-check="fail"'))
        && /unit-tested/.test(texts.trust.en) && /test unitari/.test(texts.trust.it) && /driver totals and the trip bar/.test(texts.trust.en)
        && !/Derived figures \(countdown, timeline, rings\) are recomputed/.test(texts.trust.en);
      check(`${tag} trust card: the countdown's unit tests and the board's check() are two claims, each true of the code`, codeOk && trustOk, JSON.stringify({ codeOk, trustOk }));
      // the timeline concept posts what the operator posts for 1000067 at 21:00 (demo-path.json, scene 11)
      const rp = JSON.parse(fs.readFileSync(path.join(HERE, 'captures/rpg-path.json'), 'utf8'));
      const bufOf = (shot) => { for (const pg of rp.programs) for (const st of pg.steps) if (st.shot === shot) return st.capture.buffer.join('\n'); return ''; };
      const p1 = bufOf('s11-times'); const p2 = bufOf('s11-times-ban');
      const onPage = (b, t) => new RegExp(`:\\s+${t}\\s+06/12/2026`).test(b);
      const dpath = fs.readFileSync(path.join(HERE, 'demo-path.json'), 'utf8');
      const order = (h, seq) => { let i = 0; for (const x of seq) { const j = h.indexOf(x, i); if (j < 0) return false; i = j + x.length; } return true; };
      const sk = texts.tlSketch.html.replace(/<[^>]+>/g, ' ');
      const tlOk = onPage(p1, '17:00') && !onPage(p1, '21:00') && onPage(p2, '21:00') && /"cursor in Partenza, F4"[\s\S]*"key": "PageDown"/.test(dpath)
        && order(texts.tlPosts.it, ['F4', 'Pag↓', '1', 'Invio', 'Invio']) && order(texts.tlPosts.en, ['F4', 'PgDn', '1', 'Enter', 'Enter'])
        && order(texts.tlGesture.it, ['21:00', '1000067', 'F4', 'Pag↓', '1', 'Invio', 'Invio']) && order(texts.tlGesture.en, ['21:00', '1000067', 'F4', 'PgDn', '1', 'Enter', 'Enter'])
        && order(sk, ['F4', 'Pag↓', '1', 'Invio', 'Invio']) && order(sk, ['F4', 'PgDn', '1', 'Enter', 'Enter']);
      check(`${tag} timeline concept: F4, Page Down to the page with 21:00, 1 + Enter, Enter to calculate (gesture, posts and sketch, IT and EN)`, tlOk, JSON.stringify({ p1: onPage(p1, '17:00'), p2: onPage(p2, '21:00'), posts: texts.tlPosts, sk: sk.replace(/\s+/g, ' ').slice(0, 200) }));
      check(`${tag} Italian says "sulla riga 24", never "su riga 24"`, !/\bsu riga 24/.test(texts.itAll) && /sulla riga 24/.test(texts.itAll));
      if (SHOTS && W === 1280) {
        await page.evaluate(() => window.scrollTo({ top: document.getElementById('prima').getBoundingClientRect().top + scrollY - 112, behavior: 'instant' })); await page.waitForTimeout(400);
        await page.screenshot({ path: path.join(SHOTS, 'showcase-5-5250-today-it-1280.png') });
        await page.evaluate(() => window.scrollTo({ top: document.getElementById('prossimi').getBoundingClientRect().top + scrollY - 112, behavior: 'instant' })); await page.waitForTimeout(400);
        await page.screenshot({ path: path.join(SHOTS, 'showcase-7-what-next-it-1280.png') });
      }
      await clickAt(page, '.top [data-lang="en"]');   // the reader's last choice, for the persistence checks below
      check(`${tag} no request leaves the file`, !log.requests.length, log.requests.join(' '));
      check(`${tag} no console or page error`, !log.errors.length, log.errors.join(' | '));

      // ---------------------------------------------------------------- persistence and ?lang
      await page.reload();
      await page.waitForFunction(() => window.ArcoShowcase);
      check(`${tag} the English choice is remembered after a reload`, await page.evaluate(() => document.documentElement.lang) === 'en');
      await page.goto(URL0 + '?lang=it'); await page.waitForFunction(() => window.ArcoShowcase);
      check(`${tag} ?lang=it wins over the remembered choice`, await page.evaluate(() => document.documentElement.lang) === 'it');
      await page.goto(URL0); await page.waitForFunction(() => window.ArcoShowcase);
      check(`${tag} ?lang does not overwrite the remembered choice`, await page.evaluate(() => document.documentElement.lang) === 'en');
      await clickAt(page, '.top [data-lang="it"]');

      // ---------------------------------------------------------------- motion
      await clickAt(page, '#motion-btn');
      let m = await page.evaluate(() => ({ html: document.documentElement.getAttribute('data-motion'), pressed: document.getElementById('motion-btn').getAttribute('aria-pressed'), store: localStorage.getItem('arco-showcase-motion') }));
      check(`${tag} the Motion switch turns animation off`, m.html === 'reduce' && m.pressed === 'true' && m.store === 'reduce', JSON.stringify(m));
      await page.reload(); await page.waitForFunction(() => window.ArcoShowcase);
      m = await page.evaluate(() => document.documentElement.getAttribute('data-motion'));
      check(`${tag} reduced motion is remembered`, m === 'reduce', String(m));
      await clickAt(page, '#motion-btn');
      await page.close(); await ctx.close();

      const rm = await open(W, H, '', { reducedMotion: true });
      m = await rm.page.evaluate(() => document.documentElement.getAttribute('data-motion'));
      check(`${tag} the system's reduced-motion setting is honoured`, m === 'reduce', String(m));
      await rm.ctx.close();

      // ---------------------------------------------------------------- presenter mode, both languages
      for (const L of ['it', 'en']) {
        const pr = await open(W, H, '?lang=' + L);
        const p = pr.page;
        await p.evaluate(() => document.getElementById('s04-autofill').scrollIntoView({ behavior: 'instant' }));
        await p.waitForTimeout(300);
        await clickAt(p, '#present-btn');
        await p.waitForTimeout(200);
        const s1 = await p.evaluate(() => ({ on: document.documentElement.classList.contains('presenting'), count: document.getElementById('p-count').textContent, cur: document.querySelector('.slide.is-current').id, mode: document.querySelector('.slide.is-current .stage').getAttribute('data-mode'), bar: !document.getElementById('pbar').hidden }));
        check(`${tag} ${L}: presenter mode starts at the scene being read, on the 5250`, s1.on && s1.bar && s1.cur === 's04-autofill' && s1.mode === 'before', JSON.stringify(s1));
        await p.keyboard.press('ArrowRight');
        const s2 = await p.evaluate(() => ({ cur: document.querySelector('.slide.is-current').id, mode: document.querySelector('.slide.is-current .stage').getAttribute('data-mode') }));
        await p.keyboard.press('ArrowRight');
        const s3 = await p.evaluate(() => ({ cur: document.querySelector('.slide.is-current').id, seen: document.querySelector('.slide.is-current').classList.contains('is-seen') }));
        await p.keyboard.press('ArrowRight');
        const s3b = await p.evaluate(() => ({ cur: document.querySelector('.slide.is-current').id, mode: document.querySelector('.slide.is-current .stage').getAttribute('data-mode') }));
        await p.keyboard.press('ArrowLeft');
        const s4 = await p.evaluate(() => ({ cur: document.querySelector('.slide.is-current').id, seen: document.querySelector('.slide.is-current').classList.contains('is-seen') }));
        check(`${tag} ${L}: arrows step 5250 -> web -> seen, not remembered -> next scene, and back`, s2.cur === 's04-autofill' && s2.mode === 'after' && s3.cur === 's04-autofill' && s3.seen && s3b.cur === 's05-review' && s3b.mode === 'before' && s4.cur === 's04-autofill' && s4.seen, JSON.stringify([s2, s3, s3b, s4]));
        await p.keyboard.press('v');
        const v1 = await p.evaluate(() => document.querySelector('.slide.is-current').classList.contains('is-seen'));
        await p.keyboard.press('v');
        const v2 = await p.evaluate(() => document.querySelector('.slide.is-current').classList.contains('is-seen'));
        check(`${tag} ${L}: V toggles the seen view`, !v1 && v2, JSON.stringify([v1, v2]));
        // L switches the screenshot language, and with it the glance crops the seen view shows
        const cropLangs = () => p.evaluate(() => [...document.querySelectorAll('.slide.is-current .glance .crop')].filter((c) => c.getClientRects().length && getComputedStyle(c).display !== 'none').map((c) => c.getAttribute('lang')));
        const c0 = await cropLangs();
        await p.keyboard.press('l');
        const sl = await p.evaluate(() => document.querySelector('.slide.is-current .stage').getAttribute('data-screen-lang'));
        const c1 = await cropLangs();
        const other = L === 'it' ? 'en' : 'it';
        check(`${tag} ${L}: L switches the screenshot language and the glance crops on show`, sl === other && c0.length > 0 && c0.every((x) => x === L) && c1.length === c0.length && c1.every((x) => x === other), JSON.stringify({ sl, c0, c1 }));
        await p.keyboard.press('l');
        await p.keyboard.press('Home');
        const firstShown = () => p.evaluate(() => {
          const s = document.querySelector('.slide.is-current');
          const vis = (e) => e.getClientRects().length && getComputedStyle(e).display !== 'none' && Number(getComputedStyle(e).opacity) > 0;
          return { slide: s.id, web: [...s.querySelectorAll('img')].filter(vis).length, screen: !!s.querySelector('.hero__frame .t5250 .t-row'), controls: s.querySelectorAll('.stage, .seg').length };
        });
        const first = await firstShown();
        check(`${tag} ${L}: the first slide shows the 5250 alone`, first.slide === 'prologo' && first.web === 0 && first.screen && first.controls === 0, JSON.stringify(first));
        // every slide: fits between header and bar, nothing clipped, both stage modes
        // whatever the reader chose before presenting (Dopo on the first comparison, Confronto in a scene),
        // the first slide is still the 5250 alone
        await p.keyboard.press('Escape');
        await p.waitForTimeout(600);   // let the fullscreen exit land before presenting again
        await p.evaluate(() => document.getElementById('confronto').scrollIntoView({ behavior: 'instant' }));
        await clickAt(p, '#confronto [data-set-mode="after"]');
        await clickAt(p, '#confronto [data-set-screen="en"]');
        await p.evaluate(() => document.getElementById('s01-lines').scrollIntoView({ behavior: 'instant' }));
        await clickAt(p, '#s01-lines [data-set-mode="compare"]');
        await p.evaluate(() => window.scrollTo({ top: 0, behavior: 'instant' }));
        await p.waitForTimeout(200);
        await clickAt(p, '#present-btn');
        await p.waitForTimeout(200);
        const first2 = await firstShown();
        check(`${tag} ${L}: after choosing Dopo / Confronto on the page, presenting still opens on the 5250 alone`, first2.slide === 'prologo' && first2.web === 0 && first2.screen && first2.controls === 0, JSON.stringify(first2));
        const n = await p.evaluate(() => window.ArcoShowcase.slides);
        const probs = [];
        let shot = false;
        for (let i = 0; i < n; i++) {
          const modes = await p.evaluate(() => { const s = document.querySelector('.slide.is-current'); return s.querySelector('.stage') ? (s.querySelector('.glances') ? ['before', 'after', 'seen'] : ['before', 'after']) : [null]; });
          for (const mode of modes) {
            if (mode) await p.evaluate((x) => { const s = document.querySelector('.slide.is-current'); s.classList.toggle('is-seen', x === 'seen'); s.querySelector('.stage').setAttribute('data-mode', x === 'seen' ? 'after' : x); }, mode);
            await p.waitForTimeout(30);
            const r = await p.evaluate(() => {
              const s = document.querySelector('.slide.is-current');
              const b = s.getBoundingClientRect();
              const bar = document.getElementById('pbar').getBoundingClientRect();
              const head = document.querySelector('.arco-app .top').getBoundingClientRect();
              return { id: s.id || s.getAttribute('data-slide') || s.className, over: Math.round(b.bottom - bar.top), under: Math.round(head.bottom - b.top), sh: s.scrollHeight, ch: s.clientHeight };
            });
            await p.evaluate(() => { const s = document.querySelector('.slide.is-current'); s.style.animation = 'none'; });
            const t = await p.evaluate(textAudit, '.slide.is-current');
            if (r.over > 1 || r.under > 1 || r.sh > r.ch + 2 || t.length) probs.push(`${i + 1} ${r.id}${mode ? ' ' + mode : ''}: ${r.over > 1 ? 'under the bar ' + r.over + 'px ' : ''}${r.under > 1 ? 'under the header ' : ''}${r.sh > r.ch + 2 ? 'content ' + r.sh + ' > ' + r.ch + ' ' : ''}${t.slice(0, 3).join('; ')}`);
            if (SHOTS && W === 1920 && L === 'it' && !shot && mode === 'after' && r.id === 's09-late') {
              await p.keyboard.press('d'); await p.waitForTimeout(1200);   // the real key, and let the crossfade finish
              await p.screenshot({ path: path.join(SHOTS, 'showcase-4-presenter-it-1920.png') }); shot = true;
            }
            if (SHOTS && W === 1920 && L === 'en' && mode === 'seen' && r.id === 's04-autofill') {
              await p.waitForTimeout(700);
              await p.screenshot({ path: path.join(SHOTS, 'showcase-6-seen-en-1920.png') });
            }
          }
          // leave each slide from its last view, so the next arrow moves on
          if (i < n - 1) await p.evaluate(() => { const s = document.querySelector('.slide.is-current'); const st = s.querySelector('.stage'); if (st) st.setAttribute('data-mode', 'after'); if (s.querySelector('.glances')) s.classList.add('is-seen'); });
          if (i < n - 1) await p.keyboard.press('ArrowRight');
        }
        const last = await p.evaluate(() => document.getElementById('p-count').textContent);
        check(`${tag} ${L}: all ${n} slides fit the screen, nothing clipped`, !probs.length, probs.slice(0, 8).join('\n      '));
        check(`${tag} ${L}: stepping reaches the last slide`, last === `${n} / ${n}`, last);
        await p.keyboard.press('Escape');
        const off = await p.evaluate(() => ({ on: document.documentElement.classList.contains('presenting'), bar: document.getElementById('pbar').hidden }));
        check(`${tag} ${L}: Esc leaves presenter mode`, !off.on && off.bar, JSON.stringify(off));
        check(`${tag} ${L}: presenter mode, no request and no error`, !pr.log.requests.length && !pr.log.errors.length, pr.log.requests.concat(pr.log.errors).join(' | '));
        await pr.ctx.close();
      }
    }

    // ------------------------------------------------------------------ print, in both languages
    const norm = (t) => t.toLowerCase().normalize('NFKD').replace(/[^a-z0-9]+/g, '');
    let pages = 0;
    for (const L of ['it', 'en']) {
      const pp = await open(1280, 720, '?lang=' + L);
      // in print layout each concept card must fit the printable height of an A4 landscape page (188 mm)
      await pp.page.setViewportSize({ width: 1032, height: 710 });
      await pp.page.emulateMedia({ media: 'print' });
      const cards = await pp.page.evaluate(() => [...document.querySelectorAll('.idea')].map((d) => {
        const vis = (e) => e && e.getClientRects().length;
        const pick = (sel) => [...d.querySelectorAll(sel)].filter(vis).map((e) => e.textContent).join(' ');
        const l = document.documentElement.lang;
        return { id: d.id, h: Math.round(d.getBoundingClientRect().height), avoid: getComputedStyle(d).breakInside, title: pick(`.idea__h .l-${l}`), gesture: pick(`.idea__dl dd:first-of-type .l-${l}`), note: pick(`.idea__note .l-${l}`) };
      }));
      const ppx = 188 / 25.4 * 96;
      check(`print ${L}: every concept card is shorter than a printed page and asks not to be split`, cards.length === 10 && cards.every((c) => c.h < ppx && c.avoid === 'avoid'), cards.map((c) => `${c.id} ${c.h}px ${c.avoid}`).join(', '));
      await pp.page.emulateMedia({ media: null });
      await pp.page.setViewportSize({ width: 1280, height: 720 });
      const pdf = await pp.page.pdf({ preferCSSPageSize: true, printBackground: true });
      const n = (pdf.toString('latin1').match(/\/Type\s*\/Page[^s]/g) || []).length;
      const scenes = await pp.page.evaluate(() => document.querySelectorAll('.scene').length);
      check(`print ${L}: PDF produced, ${n} pages for ${scenes} scenes`, pdf.length > 100000 && n >= scenes, `${pdf.length} bytes`);
      if (L === 'it') pages = n;
      const tmp = path.join(os.tmpdir(), `arco-showcase-check-${L}.pdf`);
      fs.writeFileSync(tmp, pdf);
      if (SHOTS) fs.writeFileSync(path.join(SHOTS, L === 'it' ? 'arco-ux-before-after.pdf' : 'arco-ux-before-after-en.pdf'), pdf);
      // the printed pages themselves: each card's title and the end of its caveat are on the same page
      // (texts unique to a card: the start of its gesture and the end of its caveat; its title must be on that page
      // too; and the page carries as many sketch tags as cards, so a sketch cut off from its card shows)
      // pdftotext -bbox gives every word with its position: each half of a page is read top to bottom on its own
      let pagesW = null;
      try {
        const xml = execFileSync('pdftotext', ['-bbox', tmp, '-'], { encoding: 'utf8', maxBuffer: 64 * 1048576 });
        const ent = (t) => t.replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&#39;|&apos;/g, "'").replace(/&amp;/g, '&');
        pagesW = xml.split(/<page /).slice(1).map((pg) => {
          const w = Number((pg.match(/width="([\d.]+)"/) || [])[1]);
          return { w, words: [...pg.matchAll(/<word xMin="([\d.]+)" yMin="([\d.]+)" xMax="[\d.]+" yMax="[\d.]+">([^<]*)<\/word>/g)].map((m) => ({ x: +m[1], y: +m[2], t: ent(m[3]) })) };
        });
      } catch (e) { pagesW = null; }
      let split = ['pdftotext (poppler-utils) is needed to read the printed pages'];
      if (pagesW) {
        // words into lines (tops within 5 pt: a <kbd> sits a little lower than its line), lines top to bottom, words left to right
        const colText = (pg, left) => {
          const ws = pg.words.filter((w) => (w.x < pg.w / 2) === left).sort((a, b) => a.y - b.y);
          const lines = [];
          for (const w of ws) { const ln = lines[lines.length - 1]; if (ln && w.y - ln.y < 5) ln.w.push(w); else lines.push({ y: w.y, w: [w] }); }
          return lines.map((ln) => ln.w.sort((a, b) => a.x - b.x).map((w) => w.t).join(' ')).join(' ');
        };
        const pageText = pagesW.map((pg) => norm(colText(pg, true)) + '|' + norm(colText(pg, false)));
        const tag = L === 'it' ? 'CONCETTO' : 'CONCEPT';
        const tags = pagesW.map((pg) => pg.words.filter((w) => w.t === tag).length);
        const where = (s) => pageText.map((t, i) => (t.includes(s) ? i + 1 : 0)).filter(Boolean);
        const home = {};
        split = cards.map((c) => {
          const pg = where(norm(c.gesture).slice(0, 40)); const pz = where(norm(c.note).slice(-40));
          const ok = pg.length === 1 && pz.length === 1 && pg[0] === pz[0] && pageText[pz[0] - 1].includes(norm(c.title));
          if (ok) home[pz[0]] = (home[pz[0]] || 0) + 1;
          return ok ? null : `${c.id}: gesture on ${pg.join('/') || '-'}, caveat on ${pz.join('/') || '-'}`;
        }).filter(Boolean);
        tags.forEach((k, i) => { if (k !== (home[i + 1] || 0)) split.push(`page ${i + 1}: ${k} sketch tags for ${home[i + 1] || 0} whole cards`); });
      }
      check(`print ${L}: no concept card spans a page break (its title and caveat on the same printed page)`, !split.length, split.join('; '));
      check(`print ${L}: no request and no error`, !pp.log.requests.length && !pp.log.errors.length, pp.log.requests.concat(pp.log.errors).join(' | '));
      fs.unlinkSync(tmp);
      await pp.ctx.close();
    }

    // printing in the middle of a presentation prints the whole page, then the same slide comes back
    const pm = await open(1280, 720);
    await pm.page.evaluate(() => {
      window.__printSeen = null;
      // registered after page.js's own listener, so it sees the page as it is printed
      window.addEventListener('beforeprint', () => {
        const shown = (sel) => { const e = document.querySelector(sel); return !!e && getComputedStyle(e).display !== 'none' && e.getBoundingClientRect().height > 0; };
        window.__printSeen = { presenting: document.documentElement.classList.contains('presenting'), opening: shown('#prologo'), proof: shown('#prova'), before: shown('#prima'), next: shown('#prossimi') };
      });
      window.ArcoShowcase.present();
      const sl = [...document.querySelectorAll('.slide')];
      window.ArcoShowcase.show(sl.findIndex((e) => e.id === 's07-board'));
    });
    const midPdf = await pm.page.pdf({ preferCSSPageSize: true, printBackground: true });
    const midPages = (midPdf.toString('latin1').match(/\/Type\s*\/Page[^s]/g) || []).length;
    const seen = await pm.page.evaluate(() => window.__printSeen);
    const back = await pm.page.evaluate(() => ({ presenting: document.documentElement.classList.contains('presenting'), cur: (document.querySelector('.slide.is-current') || {}).id, bar: !document.getElementById('pbar').hidden }));
    check(`print from presenter mode (slide s07-board): whole page, ${midPages} pages, opening and proof included, then back on the slide`,
      seen && !seen.presenting && seen.opening && seen.proof && seen.before && seen.next && midPages === pages && back.presenting && back.cur === 's07-board' && back.bar,
      JSON.stringify({ seen, midPages, pages, back }));
    await pm.ctx.close();
  } finally {
    await browser.close();
  }
  console.log(`\n${pass} passed, ${fails.length} failed`);
  process.exit(fails.length ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(1); });
