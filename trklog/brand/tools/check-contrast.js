#!/usr/bin/env node
/*
 * WCAG 2.x contrast check of every pair listed in brand.json "contrastPairs"
 * (text pairs need 4.5:1, non-text UI pairs 3:1), plus a consistency check that each
 * semantic/domain token's text-on-tint and onFill-on-fill pairs pass.
 * "contrastPairs" names tokens (text.primary, surface.card, semantic.danger.fillHover ...),
 * not colours: every pair is resolved from the current brand.json values on each run, so
 * changing a token re-tests every pair that uses it. An unknown token path is an error.
 *   node tools/check-contrast.js            table to stdout, exit 1 on any failure
 *   node tools/check-contrast.js --md       markdown table
 *   node tools/check-contrast.js --self-test  sets text.primary to #FFFFFF in memory and exits 0
 *                                              only if the body-copy-on-card pair then fails
 */
'use strict';
const fs = require('fs');
const path = require('path');
const brand = JSON.parse(fs.readFileSync(path.join(__dirname, '..', 'brand.json'), 'utf8'));
const selfTest = process.argv.includes('--self-test');
if (selfTest) brand.color.text.primary.value = '#FFFFFF';   // white body copy must fail on the white card
const lin = c => (c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4);
function lum(hex) {
  const n = parseInt(hex.replace('#', ''), 16);
  return 0.2126 * lin((n >> 16 & 255) / 255) + 0.7152 * lin((n >> 8 & 255) / 255) + 0.0722 * lin((n & 255) / 255);
}
const ratio = (a, b) => { const [x, y] = [lum(a), lum(b)].sort((p, q) => q - p); return (x + 0.05) / (y + 0.05); };

// "text.primary" -> color.text.primary.value; "semantic.danger.fillHover" -> the string itself
function resolve(ref) {
  if (/^#[0-9a-f]{6}$/i.test(ref)) return ref.toUpperCase();
  let node = brand.color;
  for (const part of ref.split('.')) node = node == null ? undefined : node[part];
  if (node && typeof node === 'object') node = node.value;
  if (typeof node !== 'string' || !/^#[0-9a-f]{6}$/i.test(node)) {
    console.error(`contrastPairs: "${ref}" does not resolve to a #RRGGBB token in brand.json color`);
    process.exit(2);
  }
  return node.toUpperCase();
}
const rows = brand.contrastPairs.map(([role, fgRef, bgRef, use, min]) => {
  const fg = resolve(fgRef), bg = resolve(bgRef);
  return { role: `${role} (${fgRef} on ${bgRef})`, fg, bg, use, min, r: ratio(fg, bg) };
});
// derived pairs from the token groups, so a token edit cannot silently break a badge or fill
for (const g of ['semantic', 'domain']) for (const [k, t] of Object.entries(brand.color[g])) {
  rows.push({ role: `${k}.text/tint`, fg: t.text, bg: t.tint, use: `${g} ${k}: badge text on tint`, min: 4.5, r: ratio(t.text, t.tint) });
  rows.push({ role: `${k}.onFill/fill`, fg: t.onFill, bg: t.fill, use: `${g} ${k}: label on solid fill`, min: 4.5, r: ratio(t.onFill, t.fill) });
  if (t.fillHover) rows.push({ role: `${k}.onFill/fillHover`, fg: t.onFill, bg: t.fillHover, use: `${g} ${k}: label on solid fill, hover`, min: 4.5, r: ratio(t.onFill, t.fillHover) });
}
// night surfaces (.arco-night): text roles, field/hover surfaces, and every token's night text/tint
const C = brand.color, S = C.surface, T = C.text;
const nightBgs = [[S.night.value, 'navy'], [S.nightRaised.value, 'raised panel'], [S.nightField.value, 'field'], [S.nightHover.value, 'row hover'], [S.nightHeader.value, 'header bar']];
for (const [bg, where] of nightBgs) {
  rows.push({ role: 'night text.primary', fg: T.onNavy.value, bg, use: `night: primary text on ${where}`, min: 4.5, r: ratio(T.onNavy.value, bg) });
  rows.push({ role: 'night text.secondary', fg: T.onNavyMuted.value, bg, use: `night: secondary text on ${where}`, min: 4.5, r: ratio(T.onNavyMuted.value, bg) });
}
rows.push({ role: 'night text.link', fg: C.brand.sky.value, bg: S.nightRaised.value, use: 'night: link / focus on raised panel', min: 4.5, r: ratio(C.brand.sky.value, S.nightRaised.value) });
for (const g of ['semantic', 'domain']) for (const [k, t] of Object.entries(C[g])) {
  for (const [bg, where] of [[t.nightTint, 'its night tint (badge, message bar)'], [S.night.value, 'navy'], [S.nightRaised.value, 'raised panel']])
    rows.push({ role: `night ${k}.text`, fg: t.nightText, bg, use: `night ${g} ${k}: text on ${where}`, min: 4.5, r: ratio(t.nightText, bg) });
  rows.push({ role: `night ${k}.tint`, fg: T.onNavy.value, bg: t.nightTint, use: `night ${g} ${k}: message text on night tint`, min: 4.5, r: ratio(T.onNavy.value, t.nightTint) });
}
// key caps inside buttons: the rgba chip composited over each button fill (normal and hover)
function over(rgba, hex) {
  const m = rgba.match(/rgba\(\s*(\d+)\s*,\s*(\d+)\s*,\s*(\d+)\s*,\s*([\d.]+)\s*\)/);
  const n = parseInt(hex.slice(1), 16), b = [n >> 16 & 255, n >> 8 & 255, n & 255], a = +m[4];
  return '#' + [1, 2, 3].map((i, j) => Math.round(+m[i] * a + b[j] * (1 - a)).toString(16).padStart(2, '0')).join('').toUpperCase();
}
const K = C.keycap, D = C.derived, B = C.brand, dg = C.semantic.danger;
for (const [chip, fill, fg, use] of [
  [K.onSky, B.sky.value, T.onSky.value, 'primary button'], [K.onSky, D.skyHover.value, T.onSky.value, 'primary button, hover'],
  [K.onDark, B.navy.value, '#FFFFFF', 'secondary button'], [K.onDark, B.dark.value, '#FFFFFF', 'secondary button, hover'],
  [K.onDanger, dg.fill, dg.onFill, 'danger button'], [K.onDanger, dg.fillHover, dg.onFill, 'danger button, hover (light and night)']]) {
  const bg = over(chip, fill);
  rows.push({ role: 'keycap', fg, bg, use: `F-key cap in ${use} (${chip} over ${fill})`, min: 4.5, r: ratio(fg, bg) });
}
rows.push({ role: 'keycap', fg: '#FFFFFF', bg: B.navy.value, use: 'F-key cap in ghost button', min: 4.5, r: ratio('#FFFFFF', B.navy.value) });
// quiet button: solid cap (its button is transparent / surface.selected), light and night
rows.push({ role: 'keycap.quiet', fg: K.quietText, bg: K.quiet, use: 'F-key cap in quiet button, at rest and on hover', min: 4.5, r: ratio(K.quietText, K.quiet) });
rows.push({ role: 'night keycap.quiet', fg: K.nightQuietText, bg: K.nightQuiet, use: 'night: F-key cap in quiet button, at rest and on hover', min: 4.5, r: ratio(K.nightQuietText, K.nightQuiet) });
// every listed pair is reported; a derived pair is dropped only when it repeats a colour pair already shown
const listed = brand.contrastPairs.length;
const seen = new Set(rows.slice(0, listed).map(r => r.fg + r.bg + r.min));
const uniq = rows.filter((r, i) => { if (i < listed) return true; const k = r.fg + r.bg + r.min; if (seen.has(k)) return false; seen.add(k); return true; });
const fails = uniq.filter(r => r.r < r.min);
if (process.argv.includes('--md')) {
  console.log('| Role | Foreground | Background | Ratio | Needs | Result | Use |\n|---|---|---|---|---|---|---|');
  for (const r of uniq) console.log(`| ${r.role} | \`${r.fg}\` | \`${r.bg}\` | ${r.r.toFixed(2)}:1 | ${r.min}:1 | ${r.r >= r.min ? 'PASS' : 'FAIL'} | ${r.use} |`);
} else {
  for (const r of uniq) console.log(`${r.r >= r.min ? 'PASS' : 'FAIL'}  ${r.r.toFixed(2).padStart(5)}:1 (>= ${r.min})  ${r.fg} on ${r.bg}  ${r.role} - ${r.use}`);
}
console.log(`\n${uniq.length} pairs checked, ${fails.length} failing`);
if (selfTest) {
  const caught = fails.some(r => r.role.startsWith('text.primary (text.primary on surface.card)'));
  console.log(caught ? 'SELF-TEST PASS: white body text on the white card is reported as a failure'
                     : 'SELF-TEST FAIL: white body text on the white card was not caught');
  process.exit(caught ? 0 : 1);
}
process.exit(fails.length ? 1 : 0);
