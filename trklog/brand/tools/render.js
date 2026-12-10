#!/usr/bin/env node
/*
 * Headless render of a kit page to PNG, with every network request outside file:// blocked
 * (proves the kit has no CDN/runtime dependency).
 *   node tools/render.js <page.html> <out.png> [width=1440] [cssSelector] [reduce]
 * Needs playwright-core and a Chromium binary:
 *   PLAYWRIGHT_CORE=/path/to/node_modules/playwright-core CHROMIUM=/path/to/chrome node tools/render.js preview.html preview.png
 */
'use strict';
const path = require('path');
const { chromium } = require(process.env.PLAYWRIGHT_CORE || 'playwright-core');
(async () => {
  const [,, file, out, w = '1440', sel = '', rm = ''] = process.argv;
  const browser = await chromium.launch({ executablePath: process.env.CHROMIUM || undefined, args: ['--no-sandbox', '--disable-dev-shm-usage'] });
  const ctx = await browser.newContext({ viewport: { width: +w, height: 900 }, reducedMotion: rm ? 'reduce' : 'no-preference' });
  const page = await ctx.newPage();
  const errs = [];
  page.on('console', m => { if (m.type() === 'error') errs.push(m.text()); });
  page.on('pageerror', e => errs.push(e.message));
  page.on('requestfailed', r => errs.push('FAILED ' + r.url()));
  await page.route(/^https?:/, r => { errs.push('BLOCKED external ' + r.request().url()); r.abort(); });
  await page.goto('file://' + path.resolve(file), { waitUntil: 'load' });
  await page.evaluate(() => document.fonts.ready);
  await page.waitForTimeout(1200);
  if (sel) await (await page.$(sel)).screenshot({ path: out }); else await page.screenshot({ path: out, fullPage: true });
  console.log(errs.length ? 'ERRORS:\n' + errs.join('\n') : 'no console errors, no external requests');
  await browser.close();
  process.exit(errs.length ? 1 : 0);
})();
