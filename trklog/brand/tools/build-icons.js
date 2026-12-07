#!/usr/bin/env node
/*
 * Arco brand kit icon set - original drawings for this kit (licence: icons/LICENSE.txt).
 * 24x24 grid, 1.75 stroke, round caps/joins, currentColor - they inherit text colour.
 * Writes icons/<name>.svg, the <symbol> sprite icons/arco-icons.svg and icons/icons.json.
 *   node tools/build-icons.js
 */
'use strict';
const fs = require('fs');
const path = require('path');
const out = path.join(__dirname, '..', 'icons');

// [name, Italian label, English label, inner SVG markup]
const ICONS = [
  ['truck', 'Trattore', 'Tractor unit',
    '<path d="M11 15.5V6a1 1 0 0 1 1-1h5.2l3.8 5v5.5"/><path d="M13.3 7h3.3l2.3 3h-5.6z"/><path d="M2.5 15.5H21"/><path d="M4 13h6M7 13v2.5"/><circle cx="6.5" cy="18" r="2.2"/><circle cx="17" cy="18" r="2.2"/>'],
  ['trailer', 'Semirimorchio', 'Semi-trailer',
    '<rect x="2" y="4.5" width="15.5" height="10.5" rx="1"/><path d="M17.5 13H21.5"/><path d="M14.5 15v3"/><path d="M13 18h3"/><circle cx="4.8" cy="18" r="1.9"/><circle cx="9.4" cy="18" r="1.9"/><path d="M6 7.5v5M9.75 7.5v5M13.5 7.5v5"/>'],
  ['pallet', 'Pallet', 'Pallet',
    '<rect x="6" y="3.5" width="12" height="5.5" rx=".5"/><path d="M12 3.5V6"/><path d="M2 9.5h20v2H2z"/><path d="M3.5 11.5v3h3v-3M10.5 11.5v3h3v-3M17.5 11.5v3h3v-3"/><path d="M2 14.5h20v2H2z"/>'],
  ['adr', 'Merci pericolose (ADR)', 'Dangerous goods (ADR)',
    '<path d="M12 2.5 21.5 12 12 21.5 2.5 12z"/><path d="M12 7.5v5.5"/><circle cx="12" cy="16.25" r=".9" fill="currentColor" stroke="none"/>'],
  ['adr-plate', 'Pannello arancione ADR', 'ADR orange plate',
    '<rect x="2.5" y="5" width="19" height="14" rx="1.5"/><path d="M2.5 12h19"/><path d="M8 8.5h8M8 15.5h8"/>'],
  ['food', 'Alimentare (HACCP)', 'Food (HACCP)',
    '<path d="M6.5 3v5.5a2.5 2.5 0 0 0 5 0V3"/><path d="M9 3v18"/><path d="M16.5 21V3c2.3 1.5 3.2 3.8 3.2 6.8V13h-3.2"/>'],
  ['wine', 'Vino (Linea Verde)', 'Wine (Linea Verde)',
    '<path d="M10.25 2.5h3.5"/><path d="M10.6 2.5v4.3c0 1.3-2.6 2.4-2.6 5.5v8.2a1 1 0 0 0 1 1h6a1 1 0 0 0 1-1v-8.2c0-3.1-2.6-4.2-2.6-5.5V2.5"/><path d="M8 14h8v4H8z"/>'],
  ['ferry', 'Traghetto', 'Ferry',
    '<path d="M3 14h18l-2.6 4H5.6z"/><path d="M6 14v-3.5h11.5V14"/><path d="M9 10.5V8h5.5v2.5"/><path d="M12.5 8V5.5h2V8"/><path d="M2.5 21c1.6 0 1.6-1 3.2-1s1.6 1 3.2 1 1.6-1 3.1-1 1.6 1 3.2 1 1.6-1 3.2-1 1.5 1 3.1 1"/>'],
  ['cutoff', 'Orario limite (cut-off)', 'Cut-off time',
    '<circle cx="12" cy="13.5" r="7.5"/><path d="M12 9.5v4l2.75 2.25"/><path d="M10 2.5h4M12 2.5V6"/><path d="m18.5 6 1.5-1.5"/>'],
  ['driver', 'Autista', 'Driver',
    '<circle cx="12" cy="9" r="3.2"/><path d="M8.3 6.9c.4-2.1 1.9-3.4 3.7-3.4s3.3 1.3 3.7 3.4z"/><path d="M7.3 6.9h9.4"/><path d="M5 20.5c0-3.9 3.1-7 7-7s7 3.1 7 7"/><path d="M12 13.5v3"/>'],
  ['steering', 'Guida', 'Driving time',
    '<circle cx="12" cy="12" r="9"/><circle cx="12" cy="12" r="2.2"/><path d="M12 14.2V21M9.9 11.4 3.4 10.2M14.1 11.4l6.5-1.2"/>'],
  ['ban', 'Divieto di circolazione', 'Driving ban',
    '<circle cx="12" cy="12" r="9"/><path d="m5.6 5.6 12.8 12.8"/>'],
  ['no-entry', 'Senso vietato', 'No entry',
    '<circle cx="12" cy="12" r="9"/><path d="M7 12h10"/>'],
  ['pin', 'Filiale / Hub', 'Branch / Hub',
    '<path d="M12 21.5s-6.5-5.6-6.5-11.2a6.5 6.5 0 0 1 13 0c0 5.6-6.5 11.2-6.5 11.2z"/><circle cx="12" cy="10.3" r="2.4"/>'],
  ['warning', 'Attenzione', 'Warning',
    '<path d="M10.3 4.4a2 2 0 0 1 3.4 0l7.6 13.1a2 2 0 0 1-1.7 3H4.4a2 2 0 0 1-1.7-3z"/><path d="M12 9.5v4.5"/><circle cx="12" cy="17.1" r=".9" fill="currentColor" stroke="none"/>'],
  ['express', 'Express', 'Express',
    '<path d="M13.5 2.5 5 13.5h6l-1 8 8.5-11h-6z"/>'],
  ['fix', 'Fix (data fissa)', 'Fix (fixed date)',
    '<rect x="3.5" y="5" width="17" height="15.5" rx="1.5"/><path d="M3.5 9.5h17M8 3v4M16 3v4"/><path d="m8.75 15 2.25 2.25 4.25-4.5"/>'],
  ['leaf', 'CO₂ / Sostenibilità', 'CO₂ / Sustainability',
    '<path d="M5 19.5C5 11 10 5.5 19.5 4.5c0 9.5-5.2 15-13.5 15z"/><path d="m5 19.5 7.5-7.5"/>'],
  ['weight', 'Peso (kg)', 'Weight (kg)',
    '<path d="M6.7 8.5h10.6l3 12H3.7z"/><circle cx="12" cy="6" r="2.5"/>'],
  ['route', 'Linea', 'Linehaul route',
    '<circle cx="5.5" cy="18.5" r="2.5"/><circle cx="18.5" cy="5.5" r="2.5"/><path d="M8 18.5h6.5a3.5 3.5 0 0 0 0-7h-5a3.5 3.5 0 0 1 0-7H16"/>'],
];

const ATTR = 'fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round"';
fs.mkdirSync(out, { recursive: true });
const sprite = [];
const index = {};
for (const [name, it, en, body] of ICONS) {
  fs.writeFileSync(path.join(out, name + '.svg'),
    `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="24" height="24" ${ATTR} role="img" aria-label="${it}"><title>${it}</title>${body}</svg>\n`);
  sprite.push(`<symbol id="arco-i-${name}" viewBox="0 0 24 24"><title>${it}</title><g ${ATTR}>${body}</g></symbol>`);
  index[name] = { it, en, svg: `<svg viewBox="0 0 24 24" ${ATTR} aria-hidden="true" focusable="false">${body}</svg>` };
}
fs.writeFileSync(path.join(out, 'arco-icons.svg'),
  `<svg xmlns="http://www.w3.org/2000/svg" style="display:none" aria-hidden="true">\n${sprite.join('\n')}\n</svg>\n`);
fs.writeFileSync(path.join(out, 'icons.json'), JSON.stringify(index, null, 1) + '\n');
console.log(`${ICONS.length} icons written`);
