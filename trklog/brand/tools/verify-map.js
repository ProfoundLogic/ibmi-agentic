#!/usr/bin/env node
/*
 * Checks map/projection.js against map/italy.svg: projects the test cities and confirms each
 * falls inside the ISTAT region it belongs to (even-odd point-in-polygon on the SVG path data).
 * Also writes map/verify.html (all test cities + every Arco hub) for a visual check.
 *   node tools/verify-map.js
 */
'use strict';
const fs = require('fs');
const path = require('path');
const dir = path.join(__dirname, '..', 'map');
const proj = require(path.join(dir, 'projection.js'));
const svg = fs.readFileSync(path.join(dir, 'italy.svg'), 'utf8');
const sites = JSON.parse(fs.readFileSync(path.join(dir, 'arco-sites.json'), 'utf8')).sites;

const tests = [
  { name: 'Monza', lat: 45.564221, lng: 9.292766, region: 'lombardia' },
  { name: 'Roma', lat: 41.9323, lng: 12.6237, region: 'lazio' },
  { name: 'Catania', lat: 37.4372, lng: 15.0375, region: 'sicilia' },
  { name: 'Cagliari', lat: 39.2417, lng: 8.9928, region: 'sardegna' },
];

function rings(id) {
  const m = svg.match(new RegExp('id="reg-' + id + '"[^>]*\\sd="([^"]+)"'));
  if (!m) throw new Error('region not found: ' + id);
  return m[1].split('Z').filter(Boolean).map(r => r.replace(/^M/, '').split('L').map(p => p.split(',').map(Number)));
}
function inside(pt, rs) {
  let c = false;
  for (const r of rs) for (let i = 0, j = r.length - 1; i < r.length; j = i++) {
    const [xi, yi] = r[i], [xj, yj] = r[j];
    if ((yi > pt.y) !== (yj > pt.y) && pt.x < (xj - xi) * (pt.y - yi) / (yj - yi) + xi) c = !c;
  }
  return c;
}
function regionOf(pt) {
  const ids = [...svg.matchAll(/id="reg-([a-z-]+)"/g)].map(m => m[1]);
  return ids.filter(id => inside(pt, rings(id)));
}

let ok = true;
console.log('city       lat        lng        x       y       region found       expected   round-trip error');
for (const t of tests) {
  const p = proj.project(t.lat, t.lng);
  const back = proj.unproject(p.x, p.y);
  const found = regionOf(p);
  const err = Math.max(Math.abs(back.lat - t.lat), Math.abs(back.lng - t.lng));
  const pass = found.length === 1 && found[0] === t.region && err < 1e-9;
  ok = ok && pass;
  t.p = p;
  console.log(`${t.name.padEnd(10)} ${t.lat.toFixed(6).padEnd(10)} ${t.lng.toFixed(6).padEnd(10)} ${p.x.toFixed(1).padStart(6)} ${p.y.toFixed(1).padStart(7)}  ${(found.join(',') || '-').padEnd(18)} ${t.region.padEnd(10)} ${err.toExponential(1)}  ${pass ? 'PASS' : 'FAIL'}`);
}
// every published Arco site should land on Italian land, inside some region
const misses = sites.filter(s => regionOf(proj.project(s.lat, s.lng)).length !== 1);
console.log(`Arco sites inside exactly one region: ${sites.length - misses.length}/${sites.length}` + (misses.length ? ' - outside: ' + misses.map(s => s.name).join(', ') : ''));

const body = svg.replace(/^<svg /, '<svg class="map" ').replace('<g id="overlay"></g>', '<g id="overlay">' +
  sites.filter(s => s.type !== 'filiale').map(s => { const p = proj.project(s.lat, s.lng); return `<circle cx="${p.x.toFixed(1)}" cy="${p.y.toFixed(1)}" r="4" fill="#4EABDD" stroke="#fff" stroke-width="1.5"><title>${s.name}</title></circle>`; }).join('') +
  sites.filter(s => s.type === 'filiale').map(s => { const p = proj.project(s.lat, s.lng); return `<circle cx="${p.x.toFixed(1)}" cy="${p.y.toFixed(1)}" r="2" fill="#869AB8"/>`; }).join('') +
  tests.map(t => `<g><circle cx="${t.p.x.toFixed(1)}" cy="${t.p.y.toFixed(1)}" r="7" fill="#F08A1C" stroke="#151B42" stroke-width="2"/>` +
    `<line x1="${t.p.x.toFixed(1)}" y1="${(t.p.y - 14).toFixed(1)}" x2="${t.p.x.toFixed(1)}" y2="${(t.p.y + 14).toFixed(1)}" stroke="#151B42" stroke-width="1"/>` +
    `<line x1="${(t.p.x - 14).toFixed(1)}" y1="${t.p.y.toFixed(1)}" x2="${(t.p.x + 14).toFixed(1)}" y2="${t.p.y.toFixed(1)}" stroke="#151B42" stroke-width="1"/>` +
    `<text x="${(t.p.x + 12).toFixed(1)}" y="${(t.p.y - 10).toFixed(1)}" font-family="Hanken Grotesk, sans-serif" font-size="22" font-weight="700" fill="#151B42" paint-order="stroke" stroke="#fff" stroke-width="4">${t.name} ${t.lat.toFixed(4)}, ${t.lng.toFixed(4)}</text></g>`).join('') + '</g>');
fs.writeFileSync(path.join(dir, 'verify.html'), `<!doctype html><meta charset="utf-8"><title>Arco map projection check</title>
<style>@font-face{font-family:'Hanken Grotesk';src:url(../fonts/HankenGrotesk-Variable.woff2) format('woff2');font-weight:100 900}
.wrap{font-family:'Hanken Grotesk',sans-serif;color:#161C2D;padding:16px;width:760px}.map{width:740px;height:auto;display:block;border:1px solid #D9E2EF}
h1{font-weight:400;font-size:22px;margin:0 0 8px}p{margin:4px 0 10px;font-size:13px;color:#506690}</style>
<div class="wrap"><h1>Projection check: Mercator, lng 6&ndash;19&deg;, lat 35.2&ndash;47.4&deg;</h1>
<p>Orange crosshairs = test coordinates; blue = Arco head office and hubs; grey = branches (arco-sites.json). Boundaries ISTAT (CC BY 4.0) / Natural Earth (PD).</p>
${body}</div>`);
console.log(ok && !misses.length ? 'ALL PASS' : 'FAILURES');
process.exit(ok && !misses.length ? 0 : 1);
