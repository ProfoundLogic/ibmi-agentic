'use strict';
/*
 * The concept sketches of "What we could add next".  They are drawings, not
 * screenshots: simplified shapes, a dashed frame and a "Concept" tag (added by
 * build-showcase.js).  The values in them are real ones from tonight's
 * captures (pool of MI1-RM1 after F9, the PD1-RM1 HACCP trailer, the 1000067
 * time prompt, the MI1 line window, drivers D0005 and D0011), so the ideas are
 * grounded in what the programs show.  Only the gestures are invented.
 */
module.exports = function mocks(bi) {
  const T = (it, en) => bi({ it, en });
  const cur = (x, y, cls) => `<svg class="mk-cur${cls ? ' ' + cls : ''}" style="left:${x}%;top:${y}%" viewBox="0 0 24 24" aria-hidden="true"><path d="M5 3l14 8-6 1.6-3.2 5.9z" fill="#fff" stroke="#16213e" stroke-width="1.6" stroke-linejoin="round"/></svg>`;
  const st = (s) => ({ P: `<span class="mk-st mk-st--ok">${T('Pronta', 'Ready')}</span>`, C: `<span class="mk-st mk-st--in">${T('In carico', 'In load')}</span>` })[s];
  const head = `<div class="mk-tr mk-th"><span></span><span>${T('Spediz.', 'Shipment')}</span><span>${T('Mittente', 'Sender')}</span><span>Dst</span><span class="n">Pl</span><span class="n">Kg</span><span>${T('Stato', 'Status')}</span></div>`;
  const row = (o, id, snd, dst, pl, kg, s, cls) => `<div class="mk-tr${cls ? ' ' + cls : ''}"><span class="mk-opt">${o || ''}</span><span>${id}</span><span>${snd}</span><span>${dst}</span><span class="n">${pl}</span><span class="n">${kg}</span><span>${st(s)}</span></div>`;
  const post = (h) => `<p class="mk-post"><span class="mk-post__l">${T('invia', 'posts')}</span> ${h}</p>`;
  const ring = (pct, ghost, color, ghostColor) => {
    const C = 2 * Math.PI * 26;
    const a = Math.min(pct, 100) / 100 * C;
    const g = Math.min(ghost, 100) / 100 * C;
    return `<svg class="mk-ring" viewBox="0 0 64 64" aria-hidden="true"><circle cx="32" cy="32" r="26" class="mk-ring__bg"/>`
      + `<circle cx="32" cy="32" r="26" class="mk-ring__ghost" style="stroke:${ghostColor}" stroke-dasharray="${g.toFixed(1)} ${C.toFixed(1)}" transform="rotate(-90 32 32)"/>`
      + `<circle cx="32" cy="32" r="26" style="stroke:${color}" stroke-dasharray="${a.toFixed(1)} ${C.toFixed(1)}" transform="rotate(-90 32 32)"/></svg>`;
  };

  const ENTER = T('Invio', 'Enter');
  return {
    dblclick: `
<div class="mk-table">${head}
  ${row('', '261201043', 'Mobilific', 'TR1', 2, '379', 'P')}
  ${row('', '261201044', 'Cartiera', 'RM4', 1, '538', 'P', 'is-target')}
  ${row('', '261201045', 'Elettroni', 'RM3', 1, '296', 'C')}
</div>
${cur(46, 40)}<span class="mk-ripple" style="left:46%;top:40%"></span><span class="mk-tag2" style="left:50%;top:44%">2×</span>
${post(`<code>1</code> + <kbd>${ENTER}</kbd>`)}`,

    context: `
<div class="mk-table">${head}
  ${row('', '261201043', 'Mobilific', 'TR1', 2, '379', 'P')}
  ${row('', '261201044', 'Cartiera', 'RM4', 1, '538', 'P', 'is-target')}
  ${row('', '261201045', 'Elettroni', 'RM3', 1, '296', 'C')}
</div>
<div class="mk-menu" style="left:45%;top:46%">
  <div class="mk-menu__i"><b>1</b> ${T('Aggiungi al carico', 'Add to load')}</div>
  <div class="mk-menu__i is-off"><b>4</b> ${T('Togli dal carico', 'Remove from load')}</div>
  <div class="mk-menu__i"><b>5</b> ${T('Visualizza spedizione', 'Shipment details')}</div>
</div>${cur(44, 40)}
${post(`<code>1</code> + <kbd>${ENTER}</kbd>`)}`,

    preview: `
<div class="mk-table mk-table--short">${head}
  ${row('', '261201044', 'Cartiera', 'RM4', 1, '538', 'P', 'is-target')}
</div>${cur(46, 30)}
<div class="mk-rings">
  <div class="mk-g">${ring(100, 100, 'var(--arco-warning)', 'var(--arco-danger)')}<b class="mk-g__v is-bad">34 / 33</b><span>${T('Posti pallet', 'Pallet positions')}</span><small>${T('ora 33 / 33', 'now 33 / 33')}</small></div>
  <div class="mk-g">${ring(74, 76, 'var(--arco-sky-ink)', 'rgba(27,117,187,.35)')}<b class="mk-g__v">${T('20.416 / 27.000', '20,416 / 27,000')}</b><span>${T('Peso kg', 'Weight kg')}</span><small>${T('ora 19.878', 'now 19,878')}</small></div>
</div>
${post(T('nulla, finché non si sceglie', 'nothing, until you choose'))}`,

    multi: `
<div class="mk-table">${head}
  ${row('✓', '261201043', 'Mobilific', 'TR1', 2, '379', 'P', 'is-sel')}
  ${row('', '261201044', 'Cartiera', 'RM4', 1, '538', 'P')}
  ${row('✓', '261201048', 'Plastica', 'TR1', 2, '482', 'P', 'is-sel')}
  ${row('✓', '261201050', 'Mobilific', 'RM1', 1, '146', 'P', 'is-sel')}
</div>${cur(46, 63)}<span class="mk-key" style="left:51%;top:67%">Ctrl</span>
<div class="mk-bar"><span>${T('3 selezionate', '3 selected')}</span><span class="mk-btn">${T('Aggiungi 3 al carico', 'Add 3 to load')}</span></div>
${post(`<code>1</code> ×3 + <kbd>${ENTER}</kbd>`)}`,

    keys: `
<div class="mk-dim"></div>
<div class="mk-keys">
  <p class="mk-keys__h">${T('Tasti di questo schermo', 'Keys on this screen')} <kbd>?</kbd></p>
  <div class="mk-keys__g">
    <span><kbd>${ENTER}</kbd> ${T('Esegui le opzioni', 'Carry out the options')}</span>
    <span><kbd>F3</kbd> ${T('Fine', 'Exit')}</span>
    <span><kbd>F5</kbd> ${T('Aggiorna', 'Refresh')}</span>
    <span><kbd>F6</kbd> ${T('Scegli semirimorchio', 'Choose semi-trailer')}</span>
    <span><kbd>F9</kbd> ${T('Carico automatico', 'Auto load')}</span>
    <span><kbd>F10</kbd> ${T('Riepilogo', 'Review')}</span>
    <span><kbd>F12</kbd> ${T('Annulla', 'Cancel')}</span>
    <span><kbd>${T('Pag↑', 'PgUp')}</kbd> <kbd>${T('Pag↓', 'PgDn')}</kbd> ${T('Pagina', 'Page')}</span>
  </div>
</div>
${post(T('nulla', 'nothing'))}`,

    timeline: `
<div class="mk-tl">
  <div class="mk-tl__ban" style="left:92.86%"><span>${T('Divieto 06/12 09:00-22:00', 'Ban 06/12 09:00-22:00')}</span></div>
  <div class="mk-tl__bar mk-tl__bar--ghost" style="left:5.36%;width:86.31%"></div>
  <div class="mk-tl__bar mk-tl__bar--bad" style="left:7.14%;width:86.31%"><span class="mk-tl__lbl">21:00 → 06/12 09:05</span></div>
  <div class="mk-tl__ticks"><span>20</span><span>22</span><span>00</span><span>02</span><span>04</span><span>06</span><span>08</span><span>10</span></div>
</div>${cur(9, 38, 'mk-cur--grab')}
<p class="mk-cap">${T('Ogni 15 minuti, come il prompt F4: 20:45 → 08:50 libero · 21:00 → 09:05 incrocia il divieto', 'Every 15 minutes, as the F4 prompt: 20:45 → 08:50 clear · 21:00 → 09:05 crosses the ban')}</p>
${post(`<kbd>F4</kbd> · <kbd>${T('Pag↓', 'PgDn')}</kbd> · <code>1</code> + <kbd>${ENTER}</kbd> · <kbd>${ENTER}</kbd>`)}`,

    drop: `
<div class="mk-ghost" style="left:5%;top:18%"><b>261201148</b> Caseifici · ${T('2 pallet', '2 pallets')}</div>${cur(30, 30, 'mk-cur--grab')}
<div class="mk-floor"><p class="mk-floor__h">XA820HH · <span class="mk-num">3 / 33</span> → <span class="mk-num">5 / 33</span></p>
  <div class="mk-floor__g">${Array.from({ length: 33 }, (_, i) => `<i class="${i < 3 ? 'is-n' : i < 5 ? 'is-drop' : ''}"></i>`).join('')}</div>
  <p class="mk-floor__cab">${T('cabina', 'cab')}</p>
</div>
${post(`<code>1</code> + <kbd>${ENTER}</kbd>`)}`,

    map: `
<div class="mk-map">
  <svg viewBox="0 0 100 70" aria-hidden="true">
    ${[[24, 22], [44, 26], [42, 34], [60, 34], [50, 47], [62, 55], [76, 53], [25, 60]].map(([x, y]) => `<line x1="30" y1="14" x2="${x}" y2="${y}" class="mk-map__l"/>`).join('')}
    <line x1="30" y1="14" x2="62" y2="55" class="mk-map__l is-on"/>
    ${[[24, 22], [44, 26], [42, 34], [60, 34], [50, 47], [76, 53], [25, 60]].map(([x, y]) => `<circle cx="${x}" cy="${y}" r="1.6" class="mk-map__h"/>`).join('')}
    <circle cx="62" cy="55" r="2.4" class="mk-map__h is-on"/><circle cx="30" cy="14" r="2.6" class="mk-map__o"/>
  </svg>
  <span class="mk-map__t" style="left:31%;top:12%">MI1 Carpiano</span>
  <span class="mk-map__t" style="left:45%;top:31%">BO1</span><span class="mk-map__t" style="left:51%;top:62%">RM1</span><span class="mk-map__t" style="left:43%;top:44%">FI1</span>
  <div class="mk-tip" style="left:47%;top:79%"><b>MI1-CE1 · Caserta</b> · cut-off 17:00 · 26 ${T('pronte', 'ready')}</div>
</div>${cur(62, 77)}
<p class="mk-cap">${T('Schema, non in scala', 'Schematic, not to scale')}</p>
${post('<kbd>F4</kbd> · <code>1</code>')}`,

    driver: `
<div class="mk-list">
  <div class="mk-drv is-drag"><b>D0005</b> Lombardi Nicola <small>307 ${T('min oggi', 'min today')}</small></div>
  <div class="mk-drv"><b>D0011</b> Longo Francesco <small>500 ${T('min oggi', 'min today')}</small></div>
</div>${cur(53, 27, 'mk-cur--grab')}
<div class="mk-trip"><p class="mk-trip__h">1000061 · MI1-PD1 · 22:00</p>
  <div class="mk-slot is-drop">${T('Autista 1', 'Driver 1')}</div><div class="mk-slot">${T('Autista 2', 'Driver 2')}</div></div>
${post('<kbd>F4</kbd> · <code>1</code>')}`,

    hover: `
<div class="mk-table mk-table--short">${head}
  ${row('', '261201044', 'Cartiera', 'RM4', 1, '538', 'P', 'is-target')}
</div>${cur(46, 30)}
<div class="mk-card" style="left:40%;top:36%">
  <p class="mk-card__h">${T('Spedizione', 'Shipment')} 261201044</p>
  <p><span>${T('Mittente', 'Sender')}</span><i class="mk-skel"></i></p>
  <p><span>${T('Destinatario', 'Consignee')}</span><i class="mk-skel"></i></p>
  <p><span>${T('Consegna', 'Delivery')}</span>09/12</p>
  <p><span>${T('Merce', 'Goods')}</span>${T('1 pallet · 538 kg · 1,31 m3', '1 pallet · 538 kg · 1.31 m3')}</p>
  <p class="mk-card__new">${T('dati da un servizio nuovo', 'data from a new service')}</p>
</div>
${post(T('una lettura a parte', 'a separate read'))}`,
  };
};
