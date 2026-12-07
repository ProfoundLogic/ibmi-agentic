#!/usr/bin/env node
/*
 * Regenerates the token block of theme.css from brand.json.
 * Only the text between the BEGIN/END TOKENS markers is rewritten; the component
 * styles below the block are hand-written and preserved.
 *   node tools/build-theme.js          rewrite theme.css
 *   node tools/build-theme.js --check  exit 1 if theme.css is out of step with brand.json
 */
'use strict';
const fs = require('fs');
const path = require('path');
const root = path.join(__dirname, '..');
const brand = JSON.parse(fs.readFileSync(path.join(root, 'brand.json'), 'utf8'));
const cssPath = path.join(root, 'theme.css');
const W = '.' + brand.wrapperClass;            // .arco-app
const P = '--' + brand.prefix + '-';          // --arco-
const kebab = s => s.replace(/([a-z0-9])([A-Z])/g, '$1-$2').toLowerCase();

function block(vars) { return vars.map(([k, v]) => `  ${P}${k}: ${v};`).join('\n'); }

const c = brand.color;
const base = [];
for (const [k, t] of Object.entries(c.brand)) base.push([kebab(k), t.value]);
for (const [k, t] of Object.entries(c.derived)) base.push([kebab(k), t.value]);
for (const [k, t] of Object.entries(c.text)) base.push(['text-' + kebab(k), t.value]);
for (const [k, t] of Object.entries(c.surface)) base.push(['surface-' + kebab(k), t.value]);
for (const group of ['semantic', 'domain']) {
  for (const [k, t] of Object.entries(c[group])) {
    base.push([k, t.base], [k + '-text', t.text], [k + '-tint', t.tint], [k + '-fill', t.fill], [k + '-on', t.onFill]);
    if (t.fillHover) base.push([k + '-fill-hover', t.fillHover]);
    if (t.night) base.push([k + '-night', t.night]);
    if (t.stroke) base.push([k + '-stroke', t.stroke]);
    if (t.plateBorder) base.push([k + '-plate-border', t.plateBorder]);
  }
}
c.categorical.light.forEach((h, i) => base.push(['cat-' + (i + 1), h]));
base.push(['cat-other', c.categorical.other.light]);
for (const [k, h] of Object.entries(c.sequential.steps)) base.push(['seq-' + k, h]);
for (const [k, h] of Object.entries(c.map)) if (typeof h === 'string') base.push(['map-' + kebab(k), h]);
for (const [k, h] of Object.entries(c.timeline)) base.push(['tl-' + kebab(k), h]);
for (const [k, v] of Object.entries(c.keycap)) if (k !== 'note' && !k.startsWith('night')) base.push(['keycap-' + kebab(k), v]);

const ty = brand.typography;
base.push(['font-sans', ty.family.sans.replace("'Hanken Grotesk'", "'Arco Hanken Grotesk'")], ['font-mono', ty.family.mono]);
for (const [k, v] of Object.entries(ty.weight)) base.push(['fw-' + k, v]);
for (const [k, v] of Object.entries(ty.size)) base.push(['fs-' + k, v]);
for (const [k, v] of Object.entries(ty.lineHeight)) base.push(['lh-' + k, v]);
for (const [k, v] of Object.entries(ty.letterSpacing)) base.push(['ls-' + k, v]);
for (const [k, v] of Object.entries(brand.space)) base.push(['space-' + k, v]);
for (const [k, v] of Object.entries(brand.radius)) if (k !== 'note') base.push(['radius-' + k, v]);
for (const [k, v] of Object.entries(brand.shadow)) if (k !== 'note') base.push(['shadow-' + k, v]);
for (const [k, v] of Object.entries(brand.motion.duration)) base.push(['dur-' + k, v]);
for (const [k, v] of Object.entries(brand.motion.easing)) base.push(['ease-' + k, v]);
for (const [k, v] of Object.entries(brand.layout)) base.push([kebab(k), v]);
for (const [k, v] of Object.entries(brand.z)) if (k !== 'note') base.push(['z-' + k, v]);

// Night surfaces (departure board, night map): swap text/surface roles and step the categorical palette.
const night = [
  ['text-primary', c.text.onNavy.value], ['text-heading', c.text.onNavy.value],
  ['text-secondary', c.text.onNavyMuted.value], ['text-strong', c.text.onNavyMuted.value],
  ['text-link', c.brand.sky.value],
  ['surface-card', c.surface.nightRaised.value], ['surface-page', c.surface.night.value],
  ['surface-sunken', c.surface.nightTile.value], ['surface-selected', c.surface.nightRaised.value],
  ['surface-field', c.surface.nightField.value], ['surface-hover', c.surface.nightHover.value],
  ['surface-header', c.surface.nightHeader.value],
  ['border', 'rgba(255,255,255,.14)'],
];
for (const group of ['semantic', 'domain']) for (const [k, t] of Object.entries(c[group])) night.push([k + '-text', t.nightText], [k + '-tint', t.nightTint]);
c.categorical.night.forEach((h, i) => night.push(['cat-' + (i + 1), h]));
night.push(['cat-other', c.categorical.other.night]);
for (const [k, h] of Object.entries(c.map.night)) night.push(['map-' + kebab(k), h]);
for (const [k, v] of Object.entries(c.keycap)) if (k.startsWith('night')) night.push(['keycap-' + kebab(k.slice(5, 6).toLowerCase() + k.slice(6)), v]);

const reduced = Object.keys(brand.motion.duration).map(k => ['dur-' + k, '0ms']);

// arco-band is a fixed light surface (sky, ramp, white). Inside .arco-night it undoes every night
// override, so components nested in a band get their light surfaces back with their own light
// foregrounds. Text directly on the gradient takes navy for every text role (6.46:1 on sky, more
// on the ramp and white), in both modes.
const baseMap = Object.fromEntries(base);
const bandText = ['text-primary', 'text-heading', 'text-secondary', 'text-strong', 'text-link'].map(k => [k, c.text.onSky.value]);
const lightReset = night.filter(([k]) => !k.startsWith('text-') && baseMap[k] !== undefined).map(([k]) => [k, baseMap[k]]);

const generated = `/* BEGIN TOKENS - generated from brand.json by tools/build-theme.js; do not edit by hand */
${W} {
  color-scheme: light;
${block(base)}
}
${W} .arco-night,
${W}.arco-night,
${W} .arco-header--night {
  color-scheme: dark;
${block(night)}
}
${W} .arco-band {
  color-scheme: light;
${block(bandText)}
}
${W} .arco-night .arco-band,
${W}.arco-night .arco-band,
${W} .arco-header--night .arco-band {
  color-scheme: light;
${block(lightReset.concat(bandText))}
}
@media (prefers-reduced-motion: reduce) {
  ${W} {
${block(reduced).replace(/^/gm, '  ')}
  }
}
${W}[data-motion="reduce"] {
${block(reduced)}
}
/* END TOKENS */`;

const css = fs.readFileSync(cssPath, 'utf8');
const re = /\/\* BEGIN TOKENS[\s\S]*?\/\* END TOKENS \*\//;
if (!re.test(css)) { console.error('token markers not found in theme.css'); process.exit(2); }
const next = css.replace(re, generated);
if (process.argv.includes('--check')) {
  if (next !== css) { console.error('theme.css is out of step with brand.json - run node tools/build-theme.js'); process.exit(1); }
  console.log('theme.css tokens match brand.json');
} else {
  fs.writeFileSync(cssPath, next);
  console.log(`theme.css: ${base.length} tokens, ${night.length} night overrides`);
}
