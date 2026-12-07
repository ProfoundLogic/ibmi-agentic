#!/usr/bin/env node
/*
 * Builds preview.html from tools/preview.template.html, filling the placeholders from the
 * kit's own files (brand.json, icons/, map/), so the preview cannot drift from the kit.
 *   node tools/build-preview.js
 */
'use strict';
const fs = require('fs');
const path = require('path');
const root = path.join(__dirname, '..');
const read = f => fs.readFileSync(path.join(root, f), 'utf8');
const brand = JSON.parse(read('brand.json'));
const icons = JSON.parse(read('icons/icons.json'));
const proj = require(path.join(root, 'map', 'projection.js'));
const sites = JSON.parse(read('map/arco-sites.json')).sites;
const C = brand.color;

const lin = c => (c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4);
const lum = h => { const n = parseInt(h.slice(1), 16); return 0.2126 * lin((n >> 16 & 255) / 255) + 0.7152 * lin((n >> 8 & 255) / 255) + 0.0722 * lin((n & 255) / 255); };
const ratio = (a, b) => { const [x, y] = [lum(a), lum(b)].sort((p, q) => q - p); return (x + 0.05) / (y + 0.05); };
// label colour for a swatch: the first kit ink that reaches AA 4.5:1 (white or black always does)
const inkOn = bg => {
  const pick = ['#FFFFFF', '#161C2D', '#000000'].find(c => ratio(c, bg) >= 4.5);
  if (!pick) throw new Error('no AA label colour for ' + bg);
  return pick;
};
const esc = s => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;');

/* ---------- swatches */
function sw(hex, name, note) {
  return `<figure><div class="pv-chip" style="background:${hex};color:${inkOn(hex)}">${hex}</div><figcaption><b>${esc(name)}</b>${esc(note || '')}</figcaption></figure>`;
}
let swatches = '<h3 class="arco-eyebrow">Brand (arcospedizioni.it)</h3><div class="pv-sw">' +
  Object.entries(C.brand).map(([k, t]) => sw(t.value, k, t.from.split(';')[0])).join('') + '</div>';
swatches += '<h3 class="arco-eyebrow" style="margin-top:var(--arco-space-5)">Derivati per accessibilit&agrave;</h3><div class="pv-sw">' +
  Object.entries(C.derived).map(([k, t]) => sw(t.value, k, t.from.split(';')[0].slice(0, 60))).join('') + '</div>';
swatches += '<div class="pv-cols pv-cols--2" style="margin-top:var(--arco-space-5)"><div><h3 class="arco-eyebrow">Semantici &middot; base / testo / tinta</h3><div class="pv-sw">' +
  Object.entries(C.semantic).map(([k, t]) => sw(t.base, `${k} - ${t.it}`, `testo ${t.text} · tinta ${t.tint}`)).join('') + '</div></div>' +
  '<div><h3 class="arco-eyebrow">Dominio &middot; merce e servizio</h3><div class="pv-sw">' +
  Object.entries(C.domain).filter(([k]) => k !== 'empty').map(([k, t]) => sw(t.base, t.it, `testo ${t.text}`)).join('') + '</div></div></div>';
const cat = (arr, label) => `<div><div class="arco-small arco-muted" style="margin:var(--arco-space-3) 0 4px">${label}</div><div class="pv-cat">` +
  arr.map((h, i) => `<span style="background:${h};color:${inkOn(h)}">${i + 1} ${C.categorical.names[i]}</span>`).join('') + '</div></div>';
swatches += '<div class="pv-cols pv-cols--2" style="margin-top:var(--arco-space-5)"><div><h3 class="arco-eyebrow">Categorica linee / hub (ordine fisso)</h3>' +
  cat(C.categorical.light, 'Su chiaro (#FFFFFF / #F9FBFD)') +
  `<div class="arco-night" style="padding:0 var(--arco-space-3) var(--arco-space-3);border-radius:var(--arco-radius-md);margin-top:var(--arco-space-3)">${cat(C.categorical.night, 'Su navy #151B42 (tabellone, mappa notte)')}</div></div>` +
  '<div><h3 class="arco-eyebrow">Sequenziale utilizzo</h3><div class="pv-ramp" style="margin-top:var(--arco-space-3)">' +
  Object.entries(C.sequential.steps).map(([k, h]) => `<span style="background:${h};color:${inkOn(h)}">${k}</span>`).join('') +
  '</div><p class="arco-small arco-muted" style="margin-top:var(--arco-space-3)">Un solo tono (blu Arco), chiaro&rarr;scuro. Soglie e limiti di legge usano warning/danger con icona, mai solo un blu pi&ugrave; scuro.</p></div></div>';

/* ---------- sprite */
const sprite = read('icons/arco-icons.svg').trim();

/* ---------- icons grid */
const iconsGrid = '<div class="pv-icons">' + Object.entries(icons).map(([k, v]) =>
  `<figure>${v.svg}<figcaption><b>${k}</b>${esc(v.it)}<br>${esc(v.en)}</figcaption></figure>`).join('') + '</div>';

/* ---------- map with overlay */
const byName = n => sites.find(s => s.name === n) || (() => { throw new Error('site not found ' + n); })();
const hq = byName('Arco Monza | Headquarter');
const P = s => proj.project(s.lat, s.lng);
const lines = [
  { code: 'MZ-RM', to: 'Arco Roma', slot: 1 },
  { code: 'MZ-CT', to: 'Arco Catania', slot: 2 },
  { code: 'MZ-CA', to: 'Arco Cagliari', slot: 3 },
];
const others = ['Arco Padova', 'Arco Bologna', 'Arco Barletta', 'Arco Torino', 'Arco Firenze', 'Arco Pescara', 'Arco Caserta', 'Arco Catanzaro', 'Arco Verona', 'Arco Ancona'];
const a = P(hq);
let ov = '';
for (const n of others) ov += `<path class="arco-map__arc" style="--arco-arc-color:var(--arco-cat-other);stroke-width:1.5;opacity:.8" d="${proj.arc(a, P(byName(n)), 0.12)}"/>`;
for (const l of lines) ov += `<path class="arco-map__arc arco-map__arc--moving" style="--arco-arc-color:var(--arco-cat-${l.slot});stroke-width:4" d="${proj.arc(a, P(byName(l.to)), 0.2)}"><title>${l.code}</title></path>`;
for (const s of sites.filter(s => s.type === 'filiale')) { const p = P(s); ov += `<circle class="arco-map__branch" cx="${p.x.toFixed(1)}" cy="${p.y.toFixed(1)}" r="3"/>`; }
for (const s of sites.filter(s => s.type === 'hub')) { const p = P(s); ov += `<circle class="arco-map__hub" cx="${p.x.toFixed(1)}" cy="${p.y.toFixed(1)}" r="6.5"><title>${esc(s.name)}</title></circle>`; }
ov += `<circle class="arco-map__pulse" cx="${a.x.toFixed(1)}" cy="${a.y.toFixed(1)}" r="10"/><circle class="arco-map__hub arco-map__hub--hq" cx="${a.x.toFixed(1)}" cy="${a.y.toFixed(1)}" r="9"/>`;
const labels = [[hq, 'Monza', 14, -12], [byName('Arco Roma'), 'Roma', 12, -10], [byName('Arco Catania'), 'Catania', 12, 22], [byName('Arco Cagliari'), 'Cagliari', 12, 6]];
for (const [s, t, dx, dy] of labels) { const p = P(s); ov += `<text class="arco-map__label" x="${(p.x + dx).toFixed(1)}" y="${(p.y + dy).toFixed(1)}">${t}</text>`; }
let map = read('map/italy.svg').replace(/<\?xml[^>]*>/, '').replace('<g id="overlay"></g>', `<g id="overlay">${ov}</g>`)
  .replace('<svg ', '<svg aria-label="Linee di stanotte da Monza" ').replace(/ width="1000" height="[\d.]+"/, '');
map += `<div class="arco-legend" style="padding:var(--arco-space-3) var(--arco-space-4)">` +
  lines.map(l => `<span><span class="arco-swatch" style="--arco-swatch:var(--arco-cat-${l.slot})"></span>${l.code}</span>`).join('') +
  `<span><span class="arco-swatch" style="--arco-swatch:var(--arco-cat-other)"></span>Altre linee</span>` +
  `<span><span class="arco-swatch" style="--arco-swatch:var(--arco-map-head-office);border-radius:50%"></span>Sede Monza</span>` +
  `<span><span class="arco-swatch" style="--arco-swatch:var(--arco-map-hub);border-radius:50%"></span>Hub (22)</span>` +
  `<span><span class="arco-swatch" style="--arco-swatch:var(--arco-map-branch);border-radius:50%"></span>Filiale (96)</span></div>`;

/* ---------- trailer floor plan: 33 positions, filled front to rear */
const load = [].concat(Array(6).fill('haccp'), Array(3).fill('standard'), Array(3).fill('adr'), Array(6).fill('standard'),
  Array(4).fill('wine'), Array(9).fill('standard'), Array(2).fill('empty'));
const iconFor = { adr: 'adr', haccp: 'food', wine: 'wine' };
let n = 0;
const floor = `<div class="arco-floor" role="img" aria-label="Piano di carico: 31 posti pallet occupati su 33">` + load.map((k, i) => {
  if (k !== 'empty') n++;
  const inner = iconFor[k] ? icons[iconFor[k]].svg.replace('<svg ', '<svg class="arco-icon" ') : (k === 'standard' ? String(n) : '');
  return `<span class="arco-floor__pos arco-floor__pos--${k}${i === 30 ? ' is-new' : ''}" title="${k}">${inner}</span>`;
}).join('') + '</div><div class="arco-row arco-small arco-muted"><span>&larr; fronte (ralla)</span><span class="arco-spacer"></span><span>porte posteriori &rarr;</span></div>';

/* ---------- departure board */
const flap = (t, cls) => `<span class="arco-flap${cls ? ' ' + cls : ''}">` + [...t].map(ch => `<span class="arco-flap__c">${ch === ' ' ? '&nbsp;' : esc(ch)}</span>`).join('') + '</span>';
const rows = [
  ['MZ-CA', 3, 'CAGLIARI', '21:30', '00:16', 'is-closing', '<span class="arco-badge arco-badge--warning"><svg class="arco-icon"><use href="#arco-i-ferry"/></svg>In chiusura</span>', 'arco-flap--amber'],
  ['MZ-RM', 1, 'ROMA', '22:00', '00:46', '', '<span class="arco-badge arco-badge--ok">In orario</span>', ''],
  ['MZ-CT', 2, 'CATANIA', '22:45', '01:31', '', '<span class="arco-badge arco-badge--ok">In orario</span>', ''],
  ['MZ-PD', 0, 'PADOVA', '23:30', '02:16', '', '<span class="arco-badge arco-badge--info">Aperto</span>', ''],
  ['MZ-BA', 0, 'BARLETTA', '21:00', 'CHIUSO', 'is-closed', '<span class="arco-badge arco-badge--danger"><svg class="arco-icon"><use href="#arco-i-ban"/></svg>Partito +12&prime;</span>', ''],
];
const board = rows.map(([code, slot, dest, dep, cd, cdc, st, fc]) =>
  `<div class="arco-board__row"><span class="arco-row" style="gap:6px;font-weight:var(--arco-fw-semibold)"><span class="arco-swatch" style="--arco-swatch:var(--arco-cat-${slot || 'other'})"></span>${code}</span>` +
  `<span>${flap(dest.padEnd(9, ' '), fc)}</span><span>${flap(dep, fc)}</span><span class="arco-countdown ${cdc}">${cd}</span><span>${st}</span></div>`).join('\n');

/* ---------- every documented variant and state, generated once for the light page and once
   inside the night panel, so tools/check-rendered.js measures each one in both modes */
function states(p) {
  const ic = id => `<svg class="arco-icon"><use href="#arco-i-${id}"/></svg>`;
  const btns = [['', 'F10', 'Conferma'], ['--secondary', 'F8', 'Stampa'], ['--ghost', 'F12', 'Annulla'], ['--danger', 'F16', 'Annulla viaggio'], ['--quiet', 'F1', 'Aiuto']];
  const btnRow = (extra, attr) => btns.map(([v, k, t]) => `<button class="arco-btn${v ? ' arco-btn' + v : ''}${extra}" type="button"${attr}><kbd class="arco-key">${k}</kbd>${t}</button>`).join('');
  const tones = [['', 'Chiuso'], ['ok', 'In orario'], ['warning', 'In chiusura'], ['danger', 'In ritardo'], ['info', 'Aperto'], ['standard', 'Standard'], ['adr', 'ADR'], ['haccp', 'HACCP'], ['wine', 'Linea Verde'], ['express', 'Express'], ['fix', 'Fix']];
  const badgeRow = mod => tones.map(([t, l]) => `<span class="arco-badge${t ? ' arco-badge--' + t : ''}${mod}">${l}</span>`).join('');
  // every component that paints its own background, each holding a bare text child (no class, so
  // it can only inherit the component's own colour), an empty input and an empty textarea showing
  // their placeholders, and every enabled button variant. check-rendered.js finds them through
  // data-pv-ctx and fails if any of the three is missing or unmeasured in rest, hover and focus.
  const ctxs = [['header', 'arco-header', 'header'], ['header--night', 'arco-header arco-header--night', 'header'], ['band', 'arco-band', 'div'],
    ['card', 'arco-card', 'div'], ['card--flat', 'arco-card arco-card--flat', 'div'], ['kpi', 'arco-kpi', 'div'], ['fkeys', 'arco-fkeys', 'div'],
    ['table-wrap', 'arco-table-wrap', 'div'], ['msg', 'arco-msg', 'div'], ['msg--ok', 'arco-msg arco-msg--ok', 'div'],
    ['msg--warning', 'arco-msg arco-msg--warning', 'div'], ['msg--danger', 'arco-msg arco-msg--danger', 'div'],
    ['msg--solid --danger', 'arco-msg arco-msg--solid arco-msg--danger', 'div']];
  const matrix = ctxs.map(([n, cls, tag]) => `<${tag} class="${cls} pv-ctx" data-pv-ctx="${n}"><span>Hub Monza</span><span class="pv-ctx__name">${cls.split(' ').map(c => '.' + c).join('')}</span>
        <div class="arco-row"><input class="arco-input" aria-label="Cerca spedizione" placeholder="Cerca spedizione"><textarea class="arco-textarea" rows="1" aria-label="Nota" placeholder="Nota per l&rsquo;autista"></textarea></div>
        <div class="arco-row">${btnRow(' arco-btn--sm', '')}</div></${tag}>`).join('\n      ');
  return `<div class="pv-states">
  <div class="pv-states__group"><span class="arco-eyebrow">Pulsanti e tasti funzione &middot; normale, --sm, disabilitato, aria-disabled</span>
    <div class="arco-fkeys pv-states__bar">${btnRow('', '')}</div>
    <div class="arco-fkeys pv-states__bar">${btnRow(' arco-btn--sm', '')}</div>
    <div class="arco-fkeys pv-states__bar">${btnRow('', ' disabled')}</div>
    <div class="arco-fkeys pv-states__bar">${btnRow(' arco-btn--sm', ' aria-disabled="true"')}</div>
  </div>
  <div class="pv-states__group"><span class="arco-eyebrow">Badge &middot; tinta, --solid, --pill, --pill --solid</span>
    <div class="arco-row">${badgeRow('')}</div>
    <div class="arco-row">${badgeRow(' arco-badge--solid')}</div>
    <div class="arco-row">${badgeRow(' arco-badge--pill')}</div>
    <div class="arco-row">${badgeRow(' arco-badge--pill arco-badge--solid')}</div>
  </div>
  <div class="pv-cols pv-cols--2">
    <div class="pv-states__group"><span class="arco-eyebrow">Messaggi &middot; info, --ok, --warning, --danger, --solid --danger</span>
      <div class="arco-msg" role="status">${ic('ferry')}<span><span class="arco-msg__id">TRK0210</span> Informazione.</span></div>
      <div class="arco-msg arco-msg--ok" role="status">${ic('fix')}<span><span class="arco-msg__id">TRK0001</span> Viaggio confermato.</span></div>
      <div class="arco-msg arco-msg--warning" role="status">${ic('warning')}<span><span class="arco-msg__id">TRK0107</span> Cut-off tra 16 minuti.</span></div>
      <div class="arco-msg arco-msg--danger" role="alert">${ic('ban')}<span><span class="arco-msg__id">TRK0302</span> Portata superata.</span></div>
      <div class="arco-msg arco-msg--solid arco-msg--danger" role="alert">${ic('cutoff')}<span><span class="arco-msg__id">TRK0311</span> Orario limite superato.</span></div>
    </div>
    <div class="pv-states__group"><span class="arco-eyebrow">Campi &middot; valore, segnaposto, sola lettura, disabilitato, errore</span>
      <div class="pv-cols pv-cols--2">
        <div class="arco-field"><label class="arco-label" for="${p}-v">Linea</label><input id="${p}-v" class="arco-input arco-input--code" value="MZ-CT"><span class="arco-hint">Hub Monza</span></div>
        <div class="arco-field"><label class="arco-label" for="${p}-p">Destinatario</label><input id="${p}-p" class="arco-input" placeholder="Ragione sociale"></div>
        <div class="arco-field"><label class="arco-label" for="${p}-r">Viaggio</label><input id="${p}-r" class="arco-input arco-input--code" value="0412" readonly></div>
        <div class="arco-field"><label class="arco-label" for="${p}-d">Rimorchio</label><input id="${p}-d" class="arco-input arco-input--code" value="non disponibile" disabled></div>
        <div class="arco-field is-invalid"><label class="arco-label" for="${p}-e">Targa</label><input id="${p}-e" class="arco-input arco-input--code" value="AB 999 ZZ" aria-invalid="true" aria-describedby="${p}-ee"><span class="arco-error" id="${p}-ee">${ic('ban')}Mezzo non abilitato ADR</span></div>
        <div class="arco-field"><label class="arco-label" for="${p}-s">Autista</label><select id="${p}-s" class="arco-select"><option>ROSSI MARCO</option></select></div>
        <div class="arco-field"><label class="arco-label" for="${p}-t">Note</label><textarea id="${p}-t" class="arco-textarea" rows="2">Scarico con sponda idraulica.</textarea></div>
        <div class="arco-field"><label class="arco-label" for="${p}-te">Istruzioni</label><textarea id="${p}-te" class="arco-textarea" rows="2" placeholder="Istruzioni per lo scarico"></textarea></div>
      </div>
    </div>
  </div>
  <div class="pv-cols pv-cols--2">
    <div class="pv-states__group"><span class="arco-eyebrow">Tabella &middot; riga normale, is-selected, aria-selected, link</span>
      <div class="arco-table-wrap"><table class="arco-table"><thead><tr><th>Spedizione</th><th>Destinatario</th><th class="arco-num">Kg</th></tr></thead><tbody>
        <tr><td class="arco-code">MZ-0418871</td><td><a href="#top">Etna Colori</a></td><td class="arco-num">1.840,0</td></tr>
        <tr class="is-selected"><td class="arco-code">MZ-0418902</td><td><a href="#top">Enoteca Ionica</a></td><td class="arco-num">960,5</td></tr>
        <tr aria-selected="true"><td class="arco-code">MZ-0418915</td><td><a href="#top">Ce.Di. Sicilia</a></td><td class="arco-num">4.120,0</td></tr>
      </tbody></table></div>
      <div class="arco-table-wrap"><table class="arco-table arco-table--zebra arco-table--dense"><thead><tr><th>--zebra --dense</th><th class="arco-num">Pallet</th></tr></thead><tbody>
        <tr><td>Monza &rarr; Roma</td><td class="arco-num">31</td></tr><tr><td>Monza &rarr; Catania</td><td class="arco-num">28</td></tr><tr><td>Monza &rarr; Cagliari</td><td class="arco-num">22</td></tr><tr class="is-selected"><td>Monza &rarr; Padova</td><td class="arco-num">12</td></tr>
      </tbody></table></div>
      <div class="arco-legend"><span><span class="arco-swatch" style="--arco-swatch:var(--arco-cat-1)"></span>Linea 1</span><span><span class="arco-swatch" style="--arco-swatch:var(--arco-cat-other)"></span>Altro</span></div>
    </div>
    <div class="pv-states__group"><span class="arco-eyebrow">Fascia, card e intestazione</span>
      <div class="arco-band"><h4 style="margin:0">Fascia</h4><p style="margin:4px 0 0">Testo su fascia azzurra. <a href="#top">Orari</a></p>
        <div class="arco-row" style="margin-top:var(--arco-space-3)"><span class="arco-badge">Chiuso</span><span class="arco-badge arco-badge--ok">In orario</span><span class="arco-badge arco-badge--danger">In ritardo</span><span class="arco-badge arco-badge--solid arco-badge--adr">ADR</span><button class="arco-btn arco-btn--ghost arco-btn--sm" type="button"><kbd class="arco-key">F4</kbd>Richiesta</button><button class="arco-btn arco-btn--quiet arco-btn--sm" type="button"><kbd class="arco-key">F1</kbd>Aiuto</button></div>
        <div class="arco-msg arco-msg--warning" role="status" style="margin-top:var(--arco-space-3)">${ic('warning')}<span><span class="arco-msg__id">TRK0107</span> Messaggio dentro la fascia.</span></div></div>
      <div class="arco-card arco-card--flat"><h4 class="arco-card__title">Card --flat</h4><span class="arco-hint">testo secondario</span></div>
      <div class="arco-row"><span class="arco-chip-icon">${ic('pin')}</span><span class="arco-chip-icon arco-chip-icon--sky"><svg class="arco-icon arco-icon--lg"><use href="#arco-i-truck"/></svg></span><span class="arco-gauge arco-gauge--sm" style="--arco-value:62"><span class="arco-gauge__value">62%</span></span><span class="arco-gauge arco-gauge--sm arco-gauge--danger" style="--arco-value:98"><span class="arco-gauge__value">98%</span></span><span class="arco-flap arco-flap--sky"><span class="arco-flap__c">0</span><span class="arco-flap__c">4</span><span class="arco-flap__c">1</span><span class="arco-flap__c">2</span></span></div>
      <div class="arco-kpi"><span class="arco-kpi__label">Meter --warning / --danger</span><div class="arco-meter arco-meter--warning" style="--arco-value:94"><span class="arco-meter__fill"></span></div><div class="arco-meter arco-meter--danger" style="--arco-value:99"><span class="arco-meter__fill"></span></div><div class="arco-kpi__sub">94% &middot; 99%</div></div>
      <div class="arco-timeline" role="img" aria-label="Guida, riposo"><span class="arco-timeline__seg" style="--from:0;--to:45"></span><span class="arco-timeline__seg arco-timeline__seg--rest" style="--from:45;--to:100"></span></div>
      <header class="arco-header arco-header--night"><img class="arco-header__logo arco-header__logo--day" src="logo/logo-arco-spedizioni.svg" alt="Arco Spedizioni"><img class="arco-header__logo arco-header__logo--night" src="logo/logo-arco-spedizioni-footer.svg" alt="Arco Spedizioni"><span class="arco-header__divider" aria-hidden="true"></span><h4 class="arco-header__title">arco-header--night<span class="arco-header__sub">su schermata chiara</span></h4><span>Hub Monza</span><div class="arco-header__meta"><span>21:14</span><button class="arco-btn arco-btn--ghost arco-btn--sm" type="button"><kbd class="arco-key">F12</kbd>Annulla</button><button class="arco-btn arco-btn--quiet arco-btn--sm" type="button"><kbd class="arco-key">F1</kbd>Aiuto</button><span class="arco-lang" role="group" aria-label="Lingua / Language"><button type="button" aria-pressed="true">IT</button><button type="button" aria-pressed="false">EN</button></span></div></header>
    </div>
  </div>
  <div class="pv-states__group"><span class="arco-eyebrow">Componenti con sfondo &middot; testo semplice, campo vuoto con segnaposto, ogni variante di pulsante</span>
      ${matrix}
  </div>
</div>`;
}

let html = read('tools/preview.template.html')
  .replace('<!--SPRITE-->', sprite)
  .replace('<!--SWATCHES-->', swatches)
  .replace('<!--ICONS-->', iconsGrid)
  .replace('<!--MAP-->', map)
  .replace('<!--FLOOR-->', floor)
  .replace('<!--BOARD-->', board)
  .replace('<!--STATES-->', states('pv-st'))
  .replace('<!--STATES-NIGHT-->', states('pv-stn'));
html = html.replace('<html lang="it">', '<html lang="it">\n<!-- generated by tools/build-preview.js from tools/preview.template.html - edit the template, not this file -->');
fs.writeFileSync(path.join(root, 'preview.html'), html);
console.log('preview.html written', html.length, 'bytes');
