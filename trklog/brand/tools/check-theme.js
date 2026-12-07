#!/usr/bin/env node
/*
 * Lint for theme.css: every style rule must be scoped under the wrapper class, and the
 * file must not use global or viewport constructs that break inside a Genie page.
 *   node tools/check-theme.js [theme.css]
 */
'use strict';
const fs = require('fs');
const path = require('path');
const file = process.argv[2] || path.join(__dirname, '..', 'theme.css');
const brand = JSON.parse(fs.readFileSync(path.join(__dirname, '..', 'brand.json'), 'utf8'));
const W = '.' + brand.wrapperClass;
const css = fs.readFileSync(file, 'utf8').replace(/\/\*[\s\S]*?\*\//g, '');

const problems = [];
let rules = 0, selectors = 0;
// walk the CSS, descending into @media/@supports, skipping @font-face/@keyframes bodies
function walk(src, ctx) {
  let i = 0;
  while (i < src.length) {
    const open = src.indexOf('{', i);
    if (open < 0) break;
    const prelude = src.slice(i, open).trim();
    let depth = 1, j = open + 1;
    while (j < src.length && depth) { if (src[j] === '{') depth++; else if (src[j] === '}') depth--; j++; }
    const body = src.slice(open + 1, j - 1);
    if (prelude.startsWith('@media') || prelude.startsWith('@supports') || prelude.startsWith('@container') || prelude.startsWith('@layer')) {
      walk(body, ctx + ' ' + prelude);
    } else if (prelude.startsWith('@font-face') || prelude.startsWith('@keyframes')) {
      if (prelude.startsWith('@keyframes') && !/^@keyframes\s+arco-/.test(prelude)) problems.push(`keyframes not prefixed arco-: ${prelude}`);
    } else if (prelude.startsWith('@')) {
      problems.push(`unexpected at-rule: ${prelude}`);
    } else {
      rules++;
      for (const sel of prelude.split(',').map(s => s.trim()).filter(Boolean)) {
        selectors++;
        const ok = sel === W || sel.startsWith(W + ' ') || sel.startsWith(W + '.') || sel.startsWith(W + '[') || sel.startsWith(W + ':');
        if (!ok) problems.push(`unscoped selector${ctx ? ' (in ' + ctx.trim() + ')' : ''}: ${sel}`);
        if (/(^|[\s>+~(,])(html|body|:root)\b/.test(sel)) problems.push(`global element selector: ${sel}`);
        const bare = sel.replace(/\[[^\]]*\]/g, '[]');   // ignore attribute selectors such as [class*="arco-"]
        if (/\*/.test(bare)) problems.push(`universal selector: ${sel}`);
        if (/[\s>+~]:/.test(bare)) problems.push(`implicit universal (bare pseudo-class after a combinator): ${sel}`);
      }
      if (/position\s*:\s*fixed/i.test(body)) problems.push(`position:fixed in ${prelude}`);
      if (/\b100d?vh\b|\b\d+vh\b/i.test(body)) problems.push(`viewport height unit in ${prelude}`);
    }
    i = j;
  }
}
walk(css, '');
console.log(`${file}: ${rules} style rules, ${selectors} selectors checked`);
if (problems.length) { console.log(problems.map(p => '  FAIL ' + p).join('\n')); process.exit(1); }
console.log(`  PASS every selector starts with ${W}; no universal (*) or bare-pseudo descendants; no html/body/:root, no position:fixed, no vh units; keyframes prefixed arco-`);
